#' Price Observation Table
#'
#' \loadmathjax
#' Flags individual price quotes that fail the ratio-to-average test or the t-value test.
#'
#' The tests are calculated within the groups of `data`. Group the data by product with
#' [dplyr::group_by()] first, so that each price quote is compared with
#' other quotes of the same product. See Table 9.1a in
#' \insertCite{worldbank2013;textual}{OECDsppps}, and also
#' \insertCite{icp2021;textual}{OECDsppps} and
#' \insertCite{europeanunionEurostatOECDMethodologicalManual2024;textual}{OECDsppps}.
#'
#' **Reference quantity price:** The observed price, scaled to the quantity that *should*
#' be surveyed:
#' \mjdeqn{Reference~quantity~price = \frac{Observed~price}{Observed~quantity} \times Reference~quantity}{Reference~quantity~price = \frac{Observed~price}{Observed~quantity} \times Reference~quantity}
#' The observed quantity and the reference quantity must have the same measurement unit.
#'
#' **Ratio-to-average price test:** The ratio of an individual price observation
#' \mjseqn{i} of product \mjseqn{j}, \mjseqn{p_{ij}}, and the average
#' price of the product, \mjseqn{\mu_j}. An observed price passes this test
#' if the ratio is between 0.5 and 1.5. This simple check does not rely on the standard
#' deviation, which can itself be distorted by outliers:
#' \mjdeqn{ratio-to-average = p_{ij}/\mu_j}{ratio-to-average = p_{ij}/\mu_j}
#'
#' **T-value test:** The deviation of an individual price observation
#' from the average price of the product, divided by the standard
#' deviation of the product. An observed price passes this test if the ratio is between -2 and 2;
#' values outside this range fall outside the 95 percent confidence interval:
#' \mjdeqn{t-val = (p_{ij} - \mu_{j}) / \sigma_{j}}{t-val = (p_{ij} - \mu_{j}) / \sigma_{j}}
#' If all prices in a group are identical, the t-value is set to 0 and the price
#' quotes are not flagged.
#'
#' @param data A data frame, tibble or database table with one row per price quote, typically grouped by product.
#' @param price Name of the column with the item-level price quotes, as a string.
#' The prices should be reference quantity prices; see *Details*.
#' @param t_value Critical value of the t-value test; default is 2.
#' @param rta Lower critical value of the ratio-to-average test; default is 0.5. The upper critical
#' value is `2 - rta`, so that the default range is 0.5 to 1.5.
#' @param price_quote `r lifecycle::badge("deprecated")` Use `price`.
#'
#' @return `data` with four additional columns:
#' - `ratio_test` and `t_test`: the test statistics;
#' - `ratio_test_flag` and `t_test_flag`: `TRUE` if the price quote
#' fails the test.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_apt()] for tests of the average prices
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#' uk_cpi |>
#'   select(product, region, price) |>
#'   group_by(product) |>
#'   valid_pot()
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom dplyr mutate
#' @export
valid_pot <- function(data,
                      price = "price",
                      t_value = 2,
                      rta = 0.5,
                      price_quote = deprecated()) {
  price <- renamed_argument(price, price_quote, "valid_pot", "price", "price_quote")
  check_columns(data, price, database = TRUE)

  data |>
    # Calculate individual price outlier statistics
    mutate(
      ratio_test = .data[[price]] / mean(.data[[price]], na.rm = TRUE),
      # Identical prices have zero variance: set the t-value to 0 instead of 0/0
      t_test = ifelse(
        .data[[price]] == min(.data[[price]], na.rm = TRUE) & .data[[price]] == max(.data[[price]], na.rm = TRUE),
        0,
        (.data[[price]] - mean(.data[[price]], na.rm = TRUE)) / sd(.data[[price]], na.rm = TRUE)
      )
    ) |>
    # Add flags for selection rules
    mutate(
      ratio_test_flag = ifelse(ratio_test < rta | ratio_test > 2 - rta, TRUE, FALSE),
      t_test_flag = ifelse(t_test > t_value | t_test < -t_value, TRUE, FALSE)
    )
}

#' Average Price Table
#'
#' \loadmathjax
#' Summarises prices by group and flags groups with an unusually wide price range.
#'
#' The statistics are calculated for each group of `data`. Group the data by product (and region)
#' with [dplyr::group_by()] first. See Tables 9.2a and 9.2b in
#' \insertCite{worldbank2013;textual}{OECDsppps}, and also
#' \insertCite{icp2021;textual}{OECDsppps} and
#' \insertCite{europeanunionEurostatOECDMethodologicalManual2024;textual}{OECDsppps}.
#'
#' **Reference quantity price:** The observed price, scaled to the quantity that *should*
#' be surveyed:
#' \mjdeqn{Reference~quantity~price = \frac{Observed~price}{Observed~quantity} \times Reference~quantity}{Reference~quantity~price = \frac{Observed~price}{Observed~quantity} \times Reference~quantity}
#' The observed quantity and the reference quantity must have the same measurement unit.
#'
#' **Max-min ratio test:** The ratio between the highest and lowest observed price
#' of product \mjseqn{j}. Products with a ratio above 2 are flagged:
#' \mjdeqn{max-min~ratio = max(p_j)/min(p_j)}{max-min~ratio = max(p_j)/min(p_j)}
#'
#' **Coefficient-of-variation test:** The standard deviation \mjseqn{\sigma_{p_j}} of the prices
#' of product \mjseqn{j}, divided by the average price of the product, \mjseqn{\mu_{p_j}}. Products
#' with a coefficient of variation above 0.2 (20 percent) are flagged:
#' \mjdeqn{coefficient~of~variation = \sigma_{p_j} / \mu_{p_j}}{coefficient~of~variation = \sigma_{p_j} / \mu_{p_j}}
#'
#' **Other uses:** `valid_apt()` can also check household expenditure shares or the sPPPs
#' estimated with [estim_cpd()] for outliers. In these cases, the argument `price` takes the name of the
#' column with the expenditure shares or the sPPPs.
#'
#' @param data A data frame, tibble or database table with one row per price quote, typically grouped by product.
#' @param price Name of the column with the item-level price quotes, as a string.
#' The prices should be reference quantity prices; see *Details*.
#' @param price_quote `r lifecycle::badge("deprecated")` Use `price`.
#'
#' @return A tibble with one row per group, the grouping columns, and
#' - `n_obs`: number of price quotes that are not missing;
#' - `average_price`, `max_price`, `min_price` and `sd_price` (standard deviation);
#' - `max_min_ratio` and `variation` (coefficient of variation): the test statistics;
#' - `max_min_ratio_flag` and `variation_flag`: `TRUE` if the group fails the test.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_pot()] for tests of individual price quotes
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#' uk_cpi |>
#'   group_by(region, product) |>
#'   valid_apt()
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom dplyr mutate
#' @importFrom dplyr select
#' @importFrom dplyr summarise
#' @importFrom rlang .data
#' @export
valid_apt <- function(data,
                      price = "price",
                      price_quote = deprecated()) {
  price <- renamed_argument(price, price_quote, "valid_apt", "price", "price_quote")
  check_columns(data, price, database = TRUE)

  data |>
    ## Number of observations
    mutate(.price = .data[[price]], .observed = ifelse(is.na(.data[[price]]), 0, 1)) |>
    ## Summary stats
    summarise(
      n_obs = sum(.observed),
      average_price = mean(.price, na.rm = TRUE),
      max_price = max(.price, na.rm = TRUE),
      min_price = min(.price, na.rm = TRUE),
      sd_price = sd(.price, na.rm = TRUE)
    ) |>
    ## Calculate tests
    mutate(
      max_min_ratio = max_price / min_price,
      variation = sd_price / average_price
    ) |>
    # Add flags for selection rules
    mutate(
      max_min_ratio_flag = max_min_ratio > 2,
      variation_flag = variation > .2
    )
}


#' Exchange-Rate Ratios
#'
#' \loadmathjax
#' Compares average prices across regions after conversion with exchange rates.
#'
#' The exchange-rate ratio (XR-ratio) shows which products and regions
#' have unusually high or low prices. It is a *standardised price ratio (SPR)*:
#' the converted price of a product in a region, relative to the geometric average of
#' all regions. For product \mjseqn{1} and region \mjseqn{A}, it is
#' \mjdeqn{SPR_{1A} = \mu^*_{1A} / \left( \prod_{n = A,\dots, N} \mu^*_{1n}  \right)^{\frac{1}{N}} \times 100}{SPR_{1A} = \mu^*_{1A} / \left( \prod_{n = A,\dots, N} \mu^*_{1n}  \right)^{\frac{1}{N}} \times 100}
#' where \mjseqn{\mu^{*}_{1A}} is the *average converted price* of product \mjseqn{1} in region
#' \mjseqn{A}, and \mjseqn{N} is the number of regions.
#'
#' Ratios outside the range 80 to 125 should be checked. Group the data by product (and year) with
#' [dplyr::group_by()] first. See Table 9.3a in \insertCite{worldbank2013;textual}{OECDsppps}, and also
#' \insertCite{icp2021;textual}{OECDsppps} and
#' \insertCite{europeanunionEurostatOECDMethodologicalManual2024;textual}{OECDsppps}.
#'
#' @param data A data frame, tibble or database table with one row per region and product, grouped by product.
#' @param average_price Name of the column with the average price of each region and product, as a
#' string; see `average_price` in [valid_apt()].
#' @param exchange_rate Name of the column with the exchange rate, as a string. Prices are
#' multiplied by the exchange rate, so it is the value of one unit of the national currency in the
#' common currency, typically US dollars.
#'
#' @return `data` with the additional column `xr_ratio`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_ratio_ppp()] for ratios based on PPPs
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#'
#' # Invented prices of one product in two countries
#' prices <- tibble(
#'   region = c("UK01", "UK02", "DE01", "DE02"),
#'   product = "rice",
#'   average_price = c(1.23, 1.45, 1.44, 1.23),
#'   exchange_rate = c(1.3, 1.3, 1.1, 1.1)
#' )
#'
#' prices |>
#'   group_by(product) |>
#'   valid_ratio_xr()
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom dplyr mutate
#' @importFrom dplyr select
#' @importFrom rlang .data
#' @export
valid_ratio_xr <- function(data,
                           average_price = "average_price",
                           exchange_rate = "exchange_rate") {
  check_columns(data, c(average_price, exchange_rate), database = TRUE)

  data |>
    mutate(
      # Calculate exchange rate average price
      .converted_price = .data[[average_price]] * .data[[exchange_rate]],
      # Calculate XR-Ratio
      .geometric_mean = exp(mean(log(.converted_price))),
      # Calculate XR-ratios
      xr_ratio = .converted_price / .geometric_mean * 100
    ) |>
    # Select variables
    select(-c(.converted_price, .geometric_mean))
}


#' PPP Ratios
#'
#' \loadmathjax
#' Compares the average prices of products in a basic heading across regions, after conversion with PPPs.
#'
#' The PPP-ratio is a *standardised price ratio (SPR)*: the
#' PPP-converted price of a product in a region, relative to the geometric average of all
#' regions. For product \mjseqn{1} and region \mjseqn{A}, it is
#' \mjdeqn{SPR_{1A} = \mu^*_{1A} / \left( \prod_{n = A,\dots, N} \mu^*_{1n}  \right)^{\frac{1}{N}} \times 100}{SPR_{1A} = \mu^*_{1A} / \left( \prod_{n = A,\dots, N} \mu^*_{1n}  \right)^{\frac{1}{N}} \times 100}
#' where \mjseqn{\mu^{*}_{1A}} is the *average converted price* of product \mjseqn{1} in region
#' \mjseqn{A}, and \mjseqn{N} is the number of regions.
#'
#' The PPPs are estimated from `data` with the CPD method; see [estim_cpd()]. Prices can therefore be
#' missing for some products and regions. Ratios outside the range 80 to 125 should be checked.
#'
#' The function is meant for the products of one basic heading, because all products of a region
#' are converted with the same PPP. For several basic headings, apply it to each of them.
#'
#' The variation coefficients summarise the ratios. The coefficient of a region
#' is the standard deviation of its PPP-ratios across products, and identifies regions
#' with unusual prices. The coefficient of a product is the standard deviation of its PPP-ratios
#' across regions, and identifies products with unusual price differences.
#' See Table 9.3b in \insertCite{worldbank2013;textual}{OECDsppps}, and also
#' \insertCite{icp2021;textual}{OECDsppps} and
#' \insertCite{europeanunionEurostatOECDMethodologicalManual2024;textual}{OECDsppps}.
#'
#' @param data A data frame or tibble with one row per year, region and product.
#' @param year Name of the column that identifies the year, as a string. The PPP-ratios are
#' calculated separately for each year.
#' @param product Name of the column that identifies the product, as a string.
#' @param region Name of the column that identifies the region, as a string.
#' @param average_price Name of the column with the average price of each region and product, as a
#' string; see `average_price` in [valid_apt()]. Missing prices are left out.
#' @param product_code `r lifecycle::badge("deprecated")` Use `product`.
#'
#' @return A tibble with one row per year and product. It contains the year, the product, one
#' column with the PPP-ratios of each region, and `variation`, the variation coefficient
#' of the product. The last rows (one for each year) contain the variation coefficients of the regions.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_ratio_xr()] for ratios based on exchange rates
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#'
#' # Average prices of three types of cheese in three regions
#' uk_cpi |>
#'   filter(
#'     coicop_5d == "01.1.4.5",
#'     region %in% c("London", "Scotland", "Wales")
#'   ) |>
#'   group_by(year, product, region) |>
#'   valid_apt() |>
#'   ungroup() |>
#'   valid_ratio_ppp()
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom dplyr mutate
#' @importFrom dplyr group_by
#' @importFrom dplyr ungroup
#' @importFrom dplyr distinct
#' @importFrom dplyr select
#' @importFrom dplyr left_join
#' @importFrom dplyr filter
#' @importFrom dplyr group_modify
#' @importFrom tidyr pivot_wider
#' @importFrom rlang .data
#' @importFrom tidyselect everything
#' @importFrom tidyselect contains
#' @importFrom dplyr join_by
#' @export
valid_ratio_ppp <- function(data,
                            year = "year",
                            product = "product",
                            region = "region",
                            average_price = "average_price",
                            product_code = deprecated()) {
  product <- renamed_argument(product, product_code, "valid_ratio_ppp", "product", "product_code")
  check_columns(data, c(year, product, region, average_price))

  # Calculations
  tmp <- data |>
    ungroup() |>
    # Missing prices are not part of the comparison
    filter(!is.na(.data[[average_price]])) |>
    # Estimate the price level of each region with the CPD method; each year is treated separately.
    # Unlike a comparison with one base region, this also works if some prices are missing
    group_by(.data[[year]]) |>
    group_modify(\(prices, key) {
      levels <- suppressMessages(
        estim_cpd(prices, region = region, product = product, price = average_price)
      )
      prices$PPP_country <- unname(levels$sppp)[match(as.character(prices[[region]]), levels$region)]
      prices
    }) |>
    # Calculate PPP price relatives
    mutate(PPP_pricerel = .data[[average_price]] / PPP_country) |>
    # Calculate geometric mean
    group_by(.data[[year]], .data[[product]]) |>
    mutate(gmean = exp(mean(log(PPP_pricerel)))) |>
    ungroup() |>
    # Calculate PPP ratios
    mutate(PPP_ratio = PPP_pricerel / gmean * 100) |>
    ungroup() |>
    # Calculate variation coefficients
    select(all_of(c(year, region, product)), PPP_ratio) |>
    mutate(.vc_product = sd(PPP_ratio), .by = all_of(c(year, product))) |>
    mutate(.vc_region = sd(PPP_ratio), .by = all_of(c(year, region)))

  # Variation coefficients
  x1 <- tmp |>
    select(all_of(c(year, product)), variation = .vc_product) |>
    distinct()

  x2 <- tmp |>
    select(all_of(c(year, region)), .vc_region) |>
    distinct() |>
    pivot_wider(names_from = all_of(region), values_from = .vc_region) |>
    mutate("{product}" := "Region variation coefficients") |>
    select(all_of(c(year, product)), tidyselect::everything()) |>
    mutate(variation = NA)

  # Final table
  tmp |>
    select(-.vc_product, -.vc_region) |>
    pivot_wider(names_from = all_of(region), values_from = PPP_ratio) |>
    left_join(x1, by = c(year, product)) |>
    rbind(x2)
}

#' Expenditure Shares Table
#'
#' \loadmathjax
#' Summarises expenditure shares by group and flags unusually large or small ones.
#'
#' The statistics are calculated for each group of `data`. Group the data by basic heading
#' with [dplyr::group_by()] first. See Table 10.1 in
#' \insertCite{worldbank2013;textual}{OECDsppps}, and also
#' \insertCite{icp2021;textual}{OECDsppps} and
#' \insertCite{europeanunionEurostatOECDMethodologicalManual2024;textual}{OECDsppps}.
#'
#' **Max-median ratio test:** The ratio between the highest and the median expenditure share
#' \mjseqn{w_j} of basic heading \mjseqn{j}. Basic headings with a ratio above 25 are flagged:
#' \mjdeqn{max-median~ratio = max(w_j)/median(w_j)}{max-median~ratio = max(w_j)/median(w_j)}
#'
#' **Median-min ratio test:** The ratio between the median and the lowest expenditure share
#' \mjseqn{w_j} of basic heading \mjseqn{j}. Basic headings with a ratio above 25 are flagged:
#' \mjdeqn{median-min~ratio = median(w_j)/min(w_j)}{median-min~ratio = median(w_j)/min(w_j)}
#'
#' The limit of 25 for the max-median ratio follows \insertCite{worldbank2013;textual}{OECDsppps}, which
#' gives no limit for the median-min ratio. The same limit is used here for both.
#'
#' @param data A data frame, tibble or database table with one row per region and basic heading, typically grouped
#' by basic heading.
#' @param exp_weight Name of the column with the expenditure shares or weights, as a string.
#' @param shares `r lifecycle::badge("deprecated")` Use `exp_weight`.
#'
#' @return A tibble with one row per group, the grouping columns, and
#' - `n_obs`: number of observations;
#' - `max_weight`, `median_weight` and `min_weight`: maximum, median and minimum share;
#' - `max_median_ratio` and `median_min_ratio`: the test statistics. The latter is `NA` if the lowest
#' share is 0;
#' - `max_median_ratio_flag` and `median_min_ratio_flag`: `TRUE` if the group fails the test.
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#' uk_hhe |>
#'   group_by(coicop) |>
#'   valid_est(exp_weight = "expenditure_share")
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom dplyr mutate
#' @importFrom dplyr select
#' @importFrom dplyr summarise
#' @importFrom rlang .data
#' @export
valid_est <- function(data,
                      exp_weight = "exp_weight",
                      shares = deprecated()) {
  exp_weight <- renamed_argument(exp_weight, shares, "valid_est", "exp_weight", "shares")
  check_columns(data, exp_weight, database = TRUE)

  data |>
    mutate(.weight = .data[[exp_weight]]) |>
    ## Summary stats
    summarise(
      n_obs = n(),
      max_weight = max(.weight),
      median_weight = median(.weight),
      min_weight = min(.weight)
    ) |>
    ## Calculate tests
    mutate(
      max_median_ratio = max_weight / median_weight,
      median_min_ratio = ifelse(min_weight == 0,
        NA,
        median_weight / min_weight
      )
    ) |>
    # Add flags for selection rules
    mutate(
      max_median_ratio_flag = max_median_ratio > 25,
      median_min_ratio_flag = median_min_ratio > 25
    )
}

#' Paasche-Laspeyres Spread
#'
#' \loadmathjax
#' Calculates the ratio of the larger to the smaller of the Paasche and Laspeyres indices for
#' each pair of regions.
#'
#' The Paasche-Laspeyres spread (PLS) for regions \mjseqn{j} and \mjseqn{k} is
#' \mjdeqn{PLS_{j,k} = \frac{max(sPPP_{P}^{j,k}, sPPP_{L}^{j,k})}{min(sPPP_{P}^{j,k}, sPPP_{L}^{j,k})}}{PLS_{j,k} = \frac{max(sPPP_{P}^{j,k}, sPPP_{L}^{j,k})}{min(sPPP_{P}^{j,k}, sPPP_{L}^{j,k})}}
#' where \mjseqn{sPPP_{P}^{j,k}} and \mjseqn{sPPP_{L}^{j,k}} are the Paasche and the Laspeyres index;
#' see [index_paasche()] and [index_laspeyres()].
#'
#' A value of 1 means that both indices are equal. Large values point to outliers in either the
#' sPPPs or the expenditure weights of a pair of regions. For comparisons between countries,
#' \insertCite{worldbank2013;textual}{OECDsppps} counts the pairs with a spread above 2; differences
#' between the regions of a country are usually much smaller. See also
#' \insertCite{hillLinkingRegionsInternational2011;textual}{OECDsppps}.
#'
#' @inheritParams index_laspeyres
#'
#' @return A tibble with one row for each pair of regions and the columns `base_region`, `region`,
#' `laspeyres_index`, `paasche_index` and `paasche_laspeyres_spread`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' sppps <- data.frame(
#'   region = c("region A", "region A", "region B", "region B"),
#'   heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
#'   sppp = c(0.5, 0.7, 0.6, 0.9),
#'   exp_weight = c(0.5, 0.5, 0.6, 0.4)
#' )
#' valid_pls(sppps)
#'
#' @importFrom dplyr left_join
#' @importFrom dplyr mutate
#' @importFrom dplyr group_by
#' @export
valid_pls <- function(data,
                      region = "region",
                      heading = "heading",
                      sppp = "sppp",
                      exp_weight = "exp_weight",
                      product = deprecated(),
                      ppp_bh = deprecated(),
                      exp_wght = deprecated()) {
  heading <- renamed_argument(heading, product, "valid_pls", "heading", "product")
  sppp <- renamed_argument(sppp, ppp_bh, "valid_pls", "sppp", "ppp_bh")
  exp_weight <- renamed_argument(exp_weight, exp_wght, "valid_pls", "exp_weight", "exp_wght")

  # Laspeyres Index
  lasp_index <- index_laspeyres(
    data,
    region,
    heading,
    sppp,
    exp_weight
  )

  # Paasche Index: matrix
  paas_index <- index_paasche(
    data,
    region,
    heading,
    sppp,
    exp_weight
  )

  output_pl_spread <- lasp_index |>
    left_join(paas_index,
      by = c("base_region", "region")
    ) |>
    group_by(base_region, region) |>
    mutate(paasche_laspeyres_spread = (max(laspeyres_index, paasche_index) / min(laspeyres_index, paasche_index))) |>
    ungroup()

  return(output_pl_spread)
}

#' Outlier Plot for sPPPs
#'
#' Plots the distribution of sPPPs and highlights values outside the chosen cutoffs.
#'
#' @param data A data frame or tibble with one row per sPPP, for example the output of [estim_cpd()].
#' @param sppp Name of the column with the sPPPs, as a string.
#' @param title Title of the plot; default is `NULL` (no title).
#' @param facet_var Name of a column, as a string, to draw one panel for each of its values;
#' default is `NULL` (one panel). See [ggplot2::facet_wrap()].
#' @param facet_ncol Number of columns in which the panels are arranged. If `facet_var` is used,
#' the default is 2.
#' @param facet_scale Whether the axes of all panels are the same (`"fixed"`, the default),
#' different (`"free"`), or different in one dimension (`"free_x"` or `"free_y"`).
#' @param bins Number of bins of the histogram; default is 70.
#' @param xlim_range Limits of the x axis, as `c(lower, upper)`; default is `NULL`. See
#' [ggplot2::coord_cartesian()].
#' @param outlier_cutoffs Cutoffs outside which values are highlighted, as `c(upper, lower)`;
#' default is `c(1.5, 0.5)`.
#' @param sPPPs `r lifecycle::badge("deprecated")` Use `sppp`.
#'
#' @return A ggplot object.
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#' sampledata_prices |>
#'   group_by(heading) |>
#'   group_modify(~ estim_cpd(.x)) |>
#'   valid_outlier_plot(
#'     title = "sPPPs by basic heading",
#'     outlier_cutoffs = c(1.2, 0.8),
#'     bins = 20
#'   )
#'
#' @importFrom ggplot2 ggplot
#' @export
valid_outlier_plot <- function(data,
                               sppp = "sppp",
                               title = NULL,
                               facet_var = NULL,
                               facet_ncol = NULL,
                               facet_scale = "fixed",
                               bins = 70,
                               outlier_cutoffs = c(1.5, 0.5),
                               xlim_range = NULL,
                               sPPPs = deprecated()) {
  sppp <- renamed_argument(sppp, sPPPs, "valid_outlier_plot", "sppp", "sPPPs")
  check_columns(data, c(sppp, facet_var))

  p <- data |>
    # Identify outlier
    mutate(outlier = .data[[sppp]] > outlier_cutoffs[1] | .data[[sppp]] < outlier_cutoffs[2]) |>
    # Base plot
    ggplot(aes(x = .data[[sppp]], fill = outlier)) +
    geom_histogram(bins = bins, position = "identity", alpha = 0.6) +
    geom_vline(xintercept = 1, color = "grey20", linetype = "dashed") +
    scale_fill_manual(
      values = c("FALSE" = "#a3bbdd", "TRUE" = "#2a4691"),
      labels = c(
        "FALSE" = paste0("Within ", outlier_cutoffs[2], "-", outlier_cutoffs[1]),
        "TRUE" = paste0("Outside ", outlier_cutoffs[2], "-", outlier_cutoffs[1])
      ),
      name = ""
    ) +
    labs(
      x = "sPPPs distribution", y = "",
      title = title,
      subtitle = "Counts"
    ) +
    theme_minimal() +
    theme(legend.position = "top")

  # Add facet option
  if (!is.null(facet_var)) {
    ## Check ncol
    if (is.null(facet_ncol)) {
      facet_ncol <- 2
      message("Variable `facet_ncol` not provided: using the default `facet_ncol = 2`.")
    }
    ## Add facet
    p <- p + facet_wrap(~ .data[[facet_var]],
      ncol = facet_ncol,
      scales = facet_scale
    ) +
      labs(caption = paste0("Facetting variable: `", {{ facet_var }}, "`"))
  }

  # Add x-axis limits option
  if (!is.null(xlim_range)) {
    p <- p + coord_cartesian(xlim = xlim_range)
  }

  return(p)
}

#' Dikhanov Table
#'
#' Calculates a Dikhanov table for each selected basic heading. The table shows the sPPPs
#' and the residuals of the CPD regression by region and product.
#'
#' Dikhanov tables help to compare sPPPs across basic headings. Some variation across regions
#' is expected: for example, alcoholic beverages can be more expensive in region A than in
#' region B. The residuals show whether this variation reflects common price-level differences,
#' or is driven by single products.
#'
#' The function returns one table for each basic heading. In \insertCite{worldbank2013;textual}{OECDsppps},
#' a table for a single basic heading is called a *Quaranta table*, and a Dikhanov table covers the
#' products of many basic headings in one regression. For such a table, set `heading` to a column with
#' the same value for all products; see *Examples*.
#'
#' The function estimates the sPPPs with the default options of [estim_cpd()]. See
#' \insertCite{worldbank2013;textual}{OECDsppps} and
#' \insertCite{icp2021;textual}{OECDsppps}.
#'
#' @inheritParams estim_cpd
#' @param heading Name of the column that identifies the basic heading of each price quote,
#' as a string; for example, the 4-digit COICOP code.
#' @param select_headings Basic headings for which the tables are calculated, as a
#' character vector; default is `"all"`.
#' @param product_heading,product_heading_comparison `r lifecycle::badge("deprecated")` Use `heading` and
#' `select_headings`.
#'
#' @return A named list with one tibble for each basic heading. Each tibble contains
#' - the rows `sppp` (estimated sPPP), `sd_region` (standard deviation of the residuals of the region)
#' and `n_products` (number of products with a price), identified by the column `variable`;
#' - one row with the CPD residuals of each product, identified by the column `product`;
#' - one column for each region, and the columns `sd_product` (standard deviation of the residuals of
#' the product) and `n_regions` (number of regions in which the product is priced).
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' # Two basic headings of the sample data
#' valid_dikhanov(sampledata_prices, select_headings = c("heading_1", "heading_3"))
#'
#' # One table for all basic headings together
#' sampledata_prices |>
#'   dplyr::mutate(all_headings = "Total") |>
#'   valid_dikhanov(heading = "all_headings")
#'
#' @importFrom dplyr filter
#' @importFrom dplyr select
#' @importFrom dplyr group_by
#' @importFrom dplyr group_map
#' @importFrom dplyr mutate
#' @importFrom dplyr bind_rows
#' @importFrom dplyr rowwise
#' @importFrom dplyr ungroup
#' @importFrom dplyr case_when
#' @importFrom dplyr pick
#' @importFrom dplyr arrange
#' @importFrom dplyr relocate
#' @importFrom dplyr c_across
#' @importFrom dplyr n_distinct
#' @importFrom tidyr pivot_wider
#' @importFrom purrr map
#' @importFrom tidyselect everything
#' @export
valid_dikhanov <- function(data,
                           region = "region",
                           product = "product",
                           price = "price",
                           heading = "heading",
                           select_headings = "all",
                           product_heading = deprecated(),
                           product_heading_comparison = deprecated()) {
  heading <- renamed_argument(heading, product_heading, "valid_dikhanov", "heading", "product_heading")
  select_headings <- renamed_argument(
    select_headings, product_heading_comparison, "valid_dikhanov",
    "select_headings", "product_heading_comparison"
  )
  check_columns(data, c(region, product, price, heading), database = TRUE)

  # Pull full list of product headings for comparison if set to 'all'
  if ("all" %in% select_headings) {
    select_headings <- data |>
      distinct(.data[[heading]]) |>
      pull(.data[[heading]])
  }

  if (is_database(data)) {
    # Load only the average prices of the selected headings
    quotes <- data |>
      ungroup() |>
      filter(.data[[heading]] %in% select_headings) |>
      collect_averages(region, product, price, heading = heading)
  } else {
    quotes <- tibble(
      heading = data[[heading]],
      region = data[[region]],
      product = data[[product]],
      price = data[[price]]
    )
  }

  data_by_heading <- quotes |>
    filter(.data$heading %in% select_headings, !is.na(.data$price)) |>
    group_by(.data$heading)

  dikhanov_table_list <- data_by_heading |>
    group_map(~ {
      # Aggregate duplicates first, so that each residual matches one product
      if (anyDuplicated(.x[, c("region", "product")]) > 0) {
        .x <- .x |>
          group_by(.data$region, .data$product) |>
          summarise(price = mean(.data$price), .groups = "drop")
      }
      output_cpd <- estim_cpd(.x, output = "Full")
      output_cpd[["residuals"]]$product <- .x$product
      output_cpd
    }) |>
    purrr::map(\(x) list(
      regression = x$regression |>
        select(region, sppp) |>
        filter(region != "Aggregate summary statistics") |>
        pivot_wider(names_from = "region", values_from = "sppp") |>
        mutate(variable = "sppp"),
      residuals = x$residuals |>
        select(region, product, .resid) |>
        pivot_wider(names_from = "region", values_from = ".resid") |>
        add_summary_row(across(-product, ~ sd(.x, na.rm = TRUE))) |>
        mutate(variable = case_when(
          !is.na(product) ~ NA,
          is.na(product) ~ "sd_region"
        )) |>
        add_summary_row(across(-c(product, variable), ~ sum(!is.na(.x)) - 1)) |>
        mutate(variable = case_when(!is.na(product) ~ NA,
          is.na(variable) & is.na(product) ~ "n_products",
          .default = variable
        )) |>
        rowwise() |>
        mutate(
          sd_product = sd(c_across(-c(product, variable)), na.rm = TRUE),
          n_regions = sum(!is.na(c_across(-c(product, variable)))) - 1
        ) |>
        ungroup() |>
        mutate(
          sd_product = case_when(variable %in% c("sppp", "n_products") ~ NA,
            variable %in% c("sd_region") ~ pick(everything()) |>
              filter(!is.na(product)) |>
              select(-variable, -product, -sd_product, -n_regions) |>
              unlist() |>
              sd(na.rm = TRUE),
            .default = sd_product
          )
        )
    )) |>
    purrr::map(bind_rows) |>
    purrr::map(~ .x |>
      relocate(variable, product) |>
      arrange(desc(variable)))

  # Name the tables in the order in which `group_map()` returns them
  names(dikhanov_table_list) <- as.character(group_keys(data_by_heading)[[1]])

  return(dikhanov_table_list)
}

#' Gap Pattern Coefficient
#'
#' Measures whether prices are missing more often for products that react strongly to the regional
#' price level.
#'
#' A coefficient of G = 0 indicates that there is no systematic relationship between the
#' sensitivity of product prices to the price level and the share of missing prices. A positive
#' coefficient indicates that prices are missing more often for products with a high sensitivity,
#' and a negative coefficient that they are missing more often for products with a low sensitivity.
#'
#' See \insertCite{auergap;textual}{OECDsppps} for more information.
#'
#' @param data A data frame or tibble with one row per region and product. Missing prices must be
#' included as `NA`. Leave out a row only if the product is not sold in the region.
#' @param price Name of the column with the prices, as a string.
#' @param sppp Name of the column with the estimated regional price levels, typically from
#' [estim_cpd()], as a string.
#' @param product Name of the column that identifies the product, as a string.
#' @param weights_sensitivity Name of a column with weights for the calculation of the sensitivity,
#' as a string; default is `NULL` (no weights).
#' @param weights_gpc Name of a column with weights for the calculation of the coefficient,
#' as a string; default is `NULL` (no weights). Typically the share of the product in the expenditure
#' on all observed products of the region. The weight of an product is its average weight in the regions
#' with a price, times its number of regions. The weight of a pair of products is the sum of both.
#' @param min_prices Minimum number of prices that an product needs for the calculation of its
#' sensitivity; default is 3. Items with fewer prices are not part of the coefficient, unless
#' they have at least two prices and all are identical.
#' @param item,price_level,sensitivity_weights,gpc_weight `r lifecycle::badge("deprecated")`
#' Use `product`, `sppp`, `weights_sensitivity` and `weights_gpc`.
#'
#' @return A list with two elements:
#' - `sensitivity`: a tibble with the price-level sensitivity of each product;
#' - `coefficient`: the coefficient, as a number. It is `NA` if it is not defined, for example because no prices are missing.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_gpt()] for the corresponding test
#'
#' @examples
#' # Remove some prices at random
#' set.seed(123)
#' prices <- sampledata_prices
#' prices$price[sample(nrow(prices), 20)] <- NA
#'
#' # Add the price levels estimated with the CPD method
#' prices <- merge(prices, estim_cpd(prices))
#'
#' valid_gpc(prices)
#'
#' @importFrom dplyr mutate
#' @importFrom dplyr group_by
#' @importFrom dplyr summarise
#' @importFrom dplyr left_join
#' @export
valid_gpc <- function(data,
                      price = "price",
                      sppp = "sppp",
                      product = "product",
                      weights_sensitivity = NULL,
                      weights_gpc = NULL,
                      min_prices = 3,
                      item = deprecated(),
                      price_level = deprecated(),
                      sensitivity_weights = deprecated(),
                      gpc_weight = deprecated()) {
  product <- renamed_argument(product, item, "valid_gpc", "product", "item")
  sppp <- renamed_argument(sppp, price_level, "valid_gpc", "sppp", "price_level")
  weights_sensitivity <- renamed_argument(
    weights_sensitivity, sensitivity_weights, "valid_gpc",
    "weights_sensitivity", "sensitivity_weights"
  )
  weights_gpc <- renamed_argument(weights_gpc, gpc_weight, "valid_gpc", "weights_gpc", "gpc_weight")

  gap_items <- gap_pattern_items(
    data, price, sppp, product, weights_sensitivity, weights_gpc, min_prices
  )

  # Output
  return(
    list(
      sensitivity = gap_items$sensitivity_index,
      coefficient = gap_items$coefficient
    )
  )
}


#' Gap Pattern Test
#'
#' \loadmathjax
#' Tests whether the gap pattern coefficient could be the result of prices missing at random.
#'
#' The test assesses how unusual the observed gap pattern coefficient is under the null hypothesis
#' that there is no systematic relationship between price-level sensitivity and missing prices;
#' see [valid_gpc()] and \insertCite{auergap;textual}{OECDsppps}.
#'
#' The test keeps the total number of missing prices, but spreads them at random over all pairs of
#' regions and products in `data`. This is repeated to obtain \mjseqn{A} replicates
#' \mjseqn{G^{(a)}} of the coefficient \mjseqn{G}. The sensitivities and weights of the products stay
#' the same. The p-value of the test is
#' \mjdeqn{p = \frac{K+1}{A+1}}{p = \frac{K+1}{A+1}}
#' where
#' \mjdeqn{K = \sum_{a=1}^{A}1(\lvert G^{(a)}\rvert \ge \lvert G \rvert)}{K = \sum_{a=1}^{A}1(\lvert G^{(a)}\rvert \ge \lvert G \rvert)}
#'
#' The smallest p-value that can be reached depends on the number of products and the
#' missingness pattern. With very few products, the test cannot reject the null
#' hypothesis. If all products have the same share of missing prices, the coefficient is not
#' defined and the function returns `NA`.
#'
#' Estimate the price levels with [estim_cpd()] rather than with GEKS: the simulations in
#' \insertCite{auergap;textual}{OECDsppps} show that the test rejects too often with GEKS price levels.
#'
#' Use [set.seed()] to obtain the same p-value each time.
#'
#' @inheritParams valid_gpc
#' @param n_iteration Number of replicates; default is 1000. Replicates without a defined
#' coefficient are left out, so that \mjseqn{A} can be smaller.
#'
#' @return A list with two numbers:
#' - `coefficient`: the observed coefficient;
#' - `p_value`: the p-value of the test.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [valid_gpc()] for the coefficient
#'
#' @examples
#' # Remove some prices at random
#' set.seed(123)
#' prices <- sampledata_prices
#' prices$price[sample(nrow(prices), 20)] <- NA
#'
#' # Add the price levels estimated with the CPD method
#' prices <- merge(prices, estim_cpd(prices))
#'
#' valid_gpt(prices)
#'
#' @export
valid_gpt <- function(data,
                      price = "price",
                      sppp = "sppp",
                      product = "product",
                      n_iteration = 1000,
                      weights_sensitivity = NULL,
                      weights_gpc = NULL,
                      min_prices = 3,
                      item = deprecated(),
                      price_level = deprecated(),
                      sensitivity_weights = deprecated(),
                      gpc_weight = deprecated()) {
  product <- renamed_argument(product, item, "valid_gpt", "product", "item")
  sppp <- renamed_argument(sppp, price_level, "valid_gpt", "sppp", "price_level")
  weights_sensitivity <- renamed_argument(
    weights_sensitivity, sensitivity_weights, "valid_gpt",
    "weights_sensitivity", "sensitivity_weights"
  )
  weights_gpc <- renamed_argument(weights_gpc, gpc_weight, "valid_gpt", "weights_gpc", "gpc_weight")

  gap_items <- gap_pattern_items(
    data, price, sppp, product, weights_sensitivity, weights_gpc, min_prices
  )
  coefficient <- gap_items$coefficient

  # The coefficient is undefined if there is no variation in missingness or
  # sensitivity: there is nothing to test
  if (is.na(coefficient)) {
    return(
      list(
        coefficient = NA_real_,
        p_value = NA_real_
      )
    )
  }

  # Replicates: the missing prices are spread at random over all region-product pairs
  n_available <- gap_items$n_available
  pair_items <- rep(seq_along(n_available), n_available)
  gpc_replicates <- vapply(seq_len(n_iteration), function(a) {
    removed <- pair_items[sample.int(length(pair_items), gap_items$n_missing)]
    share_missing <- (tabulate(removed, length(n_available)) / n_available)[gap_items$used]
    pair_kendall_b(
      gap_items$sign_sensitivity,
      sign(outer(share_missing, share_missing, "-")),
      gap_items$pair_weights
    )
  }, numeric(1))
  gpc_replicates <- gpc_replicates[!is.na(gpc_replicates)]

  if (length(gpc_replicates) == 0) {
    return(
      list(
        coefficient = coefficient,
        p_value = NA_real_
      )
    )
  }

  # The tolerance ensures that ties are not missed due to rounding
  n_extreme <- sum(abs(gpc_replicates) >= abs(coefficient) - 1e-12)

  return(
    list(
      coefficient = coefficient,
      p_value = (n_extreme + 1) / (length(gpc_replicates) + 1)
    )
  )
}
