#' Estimate Subnational PPPs with the CPD Method
#'
#' \loadmathjax
#' Estimates subnational Purchasing Power Parities (sPPPs) from item-level prices with the
#' Country-Product-Dummy (CPD) regression.
#'
#' The CPD method \insertCite{summers1973international}{OECDsppps} is a regression-based
#' approach for estimating price parities; see
#' \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#' It is a fixed-effects model, in which the region effects
#' yield estimates of sPPPs, while the commodity-specific effects capture the average price
#' of each product across regions. All explanatory variables are dummy indicators for each
#' region and commodity:
#'
#' \mjdeqn{ln p_{ij}  = \alpha_1 D_1 + ... + \alpha_j D_j + ... +\alpha_R D_R + \\ \eta_1 \mathcal{D}_1 + ... + \eta_i \mathcal{D}_i + ... + \eta_N \mathcal{D}_N + \varepsilon_{ij}}{ln p_{ij}  = \alpha_1 D_1 + ... + \alpha_j D_j + ... +\alpha_R D_R + \\ \eta_1 \mathcal{D}_1 + ... + \eta_i \mathcal{D}_i + ... + \eta_N \mathcal{D}_N + \varepsilon_{ij}}
#'
#' where \mjseqn{\alpha_j} is the (log) price level of region \mjseqn{j} relative
#' to all other regions in the comparison. The sPPP of region \mjseqn{j} is
#' \mjseqn{\hat{PPP}_j = exp(\hat{\alpha}_j)}. It can also be expressed relative to a
#' base region or to the national price level; see argument `base_region`.
#'
#' With `base_region = "national"`, each price is divided by the national average
#' price of the product before the model is estimated. The national average price
#' is the mean of the prices used in the regression, pooled over regions. By default,
#' these are the average prices of each region-product pair, so that every region
#' with an observed price counts equally. With `weights = "raw"`, every price quote
#' counts equally, so that regions with more price quotes have a larger influence
#' on the national price level.
#'
#' The choice of `base_region` rescales all sPPPs by the same factor and does
#' not change the relative price levels between regions.
#'
#' @param data A data frame, tibble or database table with one row per price quote. For a
#' database table, the average prices are calculated in the database, and only the averages are
#' loaded; see the vignette on
#' [DuckDB](https://amannj.github.io/OECDsppps/articles/DuckDB.html).
#' @param region Name of the column that identifies the region, as a string.
#' @param product Name of the column that identifies the product, as a string.
#' @param price Name of the column with the item-level price quotes, as a string.
#' Prices must be positive; missing prices are removed.
#' @param weights Controls how duplicate region-product pairs are aggregated:
#' - `NULL` (default): the unweighted mean of the price quotes is used.
#' - Name of a column with weights, as a string: the weighted mean of the price
#' quotes is used; see [stats::weighted.mean()].
#' - `"raw"`: the price quotes are not aggregated.
#' @param weights_cpd Name of a column with weights for the CPD regression, as a string.
#' With `NULL` (default), the model is estimated with ordinary least squares. Otherwise,
#' weighted least squares is used, with weights \mjseqn{w} provided by `weights_cpd`, to
#' minimise \mjseqn{\sum(w \times e^2)}; see [stats::lm()].
#' @param base_region The price level to which the sPPPs refer:
#' - `NULL` (default): the unweighted average of the regions with observed prices.
#' - Name of a region, as a string: this region has a value of 1.
#' - `"national"`: the national price level, that is, the average price of each
#' product, pooled over all regions in `data`; see *Details*. If a region is itself
#' called "national", this region is used as the base region.
#' @param output Either `"sPPP"` (default), which returns the sPPPs, or `"Full"`, which
#' also returns the regression output and the residuals.
#' @param base.region `r lifecycle::badge("deprecated")` Use `base_region`.
#'
#' @return With `output = "sPPP"`, a tibble with one row per region and the columns
#' `region` and `sppp`.
#'
#' With `output = "Full"`, a list with two tibbles:
#' - `regression`: `region`, `sppp`, the regression coefficients (`estimate`,
#' `std.error`, `statistic`, `p.value`), the number of products (`n_products`), and one
#' additional row with the summary statistics of the model. For the region that is not
#' estimated directly, only the sPPP is available and all coefficients are `NA`. For all
#' other regions, `sppp = exp(estimate)`.
#' - `residuals`: the region, fitted values (`.fitted`), residuals (`.resid`) and
#' standardised residuals (`.std.resid`) of each observation.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [estim_index_link()] for the next step of the calculation
#'
#' @examples
#' prices <- data.frame(
#'   region = factor(c("A", "B", "A", "B")),
#'   product = factor(c("rice", "rice", "milk", "milk")),
#'   price = c(25, 28, 23, 26)
#' )
#'
#' estim_cpd(prices)
#'
#' # Relative to region A
#' estim_cpd(prices, base_region = "A")
#'
#' # Regression output and residuals
#' estim_cpd(prices, output = "Full")
#'
#' @importFrom Rdpack reprompt
#' @importFrom mathjaxr preview_rd
#' @importFrom rlang :=
#' @importFrom broom tidy
#' @importFrom broom glance
#' @importFrom stringr str_remove_all
#' @importFrom rlang .data
#' @importFrom rlang sym
#' @importFrom stats weighted.mean
#' @importFrom stats contrasts
#' @importFrom dplyr tibble
#' @importFrom dplyr rename
#' @importFrom dplyr full_join
#' @importFrom dplyr tally
#' @importFrom dplyr mutate
#' @importFrom dplyr group_by
#' @importFrom dplyr ungroup
#' @importFrom dplyr distinct
#' @importFrom dplyr select
#' @importFrom dplyr left_join
#' @importFrom dplyr row_number
#' @importFrom dplyr summarise
#' @importFrom stats dummy.coef
#' @export
estim_cpd <- function(data,
                      region = "region",
                      product = "product",
                      price = "price",
                      weights = NULL,
                      weights_cpd = NULL,
                      base_region = NULL,
                      output = "sPPP",
                      base.region = deprecated()) {
  base_region <- renamed_argument(base_region, base.region, "estim_cpd", "base_region", "base.region")

  # Checks
  if (output %not.in% c("sPPP", "Full")) stop("Field `output` incorrectly specified. Please choose either 'sPPP' or 'Full'.")
  use_raw <- identical(weights, "raw")
  check_columns(data, c(region, product, price, if (!use_raw) weights, weights_cpd), database = TRUE)

  # Database tables: load the average prices, or all quotes if no averages are used
  resid_region <- region
  if (is_database(data)) {
    if (use_raw) {
      data <- data |>
        ungroup() |>
        select(all_of(unique(c(region, product, price, weights_cpd)))) |>
        collect()
    } else {
      data <- collect_averages(data, region, product, price, weights, weights_cpd)
      region <- "region"
      product <- "product"
      price <- "price"
      weights <- NULL
      if (!is.null(weights_cpd)) weights_cpd <- ".weights_cpd"
    }
  }
  if (!is.numeric(data[[price]])) stop("Column `", price, "` must be numeric.")

  # Internal data set with fixed column names, so that any input name can be used
  cpd_data <- tibble(
    region = data[[region]],
    product = data[[product]],
    price = data[[price]]
  )
  if (!is.null(weights) && !use_raw) cpd_data$.weights <- data[[weights]]
  if (!is.null(weights_cpd)) cpd_data$.weights_cpd <- data[[weights_cpd]]

  ## Change regions/products to factors
  if (!is.factor(cpd_data$region)) {
    cpd_data$region <- as.factor(cpd_data$region)
    message("Variable `region` encoded to factor.")
  }
  if (!is.factor(cpd_data$product)) {
    cpd_data$product <- as.factor(cpd_data$product)
    message("Variable `product` encoded to factor.")
  }

  ## Remove missing prices; prices need to be positive to take logs
  cpd_data <- cpd_data[!is.na(cpd_data$price), ]
  if (any(cpd_data$price <= 0)) stop("Column `", price, "` contains zero or negative prices.")

  ## Check for duplicates and aggregate
  has_duplicates <- anyDuplicated(cpd_data[, c("region", "product")]) > 0
  if (has_duplicates && use_raw) {
    message("Duplicate region-product pairs found in data and `weights == 'raw'`: Raw data is used with no additional aggregation to region-product pairs.")
  }
  if (has_duplicates && !use_raw) {
    cpd_data <- cpd_data |> group_by(.data$region, .data$product)

    ### `weights_cpd` need to be unique within each region-product pair
    if (!is.null(weights_cpd)) {
      cpd_weights <- cpd_data |>
        summarise(
          n_weights = n_distinct(.data$.weights_cpd),
          .weights_cpd = .data$.weights_cpd[1],
          .groups = "drop"
        )
      if (any(cpd_weights$n_weights > 1)) {
        stop("`weights_cpd` differs within duplicate region-product pairs. Use `weights = 'raw'` to estimate the model without aggregation.")
      }
    }

    if (is.null(weights)) {
      cpd_data <- cpd_data |> summarise(price = mean(.data$price), .groups = "drop")
      message("Duplicate region-product pairs found in data and no weights provided: Data is aggregated to region-product pairs using unweighted means.")
    } else {
      cpd_data <- cpd_data |>
        summarise(price = weighted.mean(.data$price, w = .data$.weights), .groups = "drop")
      message("Duplicate region-product pairs found in data and weights provided: Data is aggregated to region-product pairs using weighted means, with weights provided in `weights`.")
    }

    if (!is.null(weights_cpd)) cpd_data$.weights_cpd <- cpd_weights$.weights_cpd
  }

  ## Regions and products without prices are not part of the regression
  cpd_data$region <- droplevels(cpd_data$region)
  cpd_data$product <- droplevels(cpd_data$product)
  regions <- levels(cpd_data$region)
  if (length(regions) < 2) {
    stop("At least two regions with prices are needed for a regional comparison.")
  }

  # Set contrasts: regional average, national price level or base region
  use_national <- identical(as.character(base_region), "national") && "national" %not.in% regions
  if (use_national) {
    # Prices relative to the national average price of the product, pooled over regions
    cpd_data$price <- cpd_data$price / stats::ave(cpd_data$price, cpd_data$product)
    if (nlevels(cpd_data$product) > 1) {
      contrasts(cpd_data$product) <- stats::contr.sum(levels(cpd_data$product))
    }
  }
  if (is.null(base_region) || use_national) {
    region_contrasts <- stats::contr.sum(regions)
    colnames(region_contrasts) <- regions[-length(regions)]
  } else {
    base_region <- as.character(base_region)
    if (length(base_region) != 1 || base_region %not.in% regions) {
      stop("`base_region` must be 'national' or one of the regions in column `", resid_region, "`.")
    }
    region_contrasts <- stats::contr.treatment(regions, base = match(base_region, regions))
  }
  contrasts(cpd_data$region) <- region_contrasts

  # CPD regression formula
  if (use_national) {
    # Product effects average to zero, so that region effects are relative to the national price level
    formula <- if (nlevels(cpd_data$product) > 1) log(price) ~ region + product - 1 else log(price) ~ region - 1
  } else if (nlevels(cpd_data$product) > 1) {
    formula <- log(price) ~ product + region - 1
  } else {
    formula <- log(price) ~ region + 1
  }

  # Estimate
  if (is.null(weights_cpd)) {
    est_out <- stats::lm(formula = formula, data = cpd_data, singular.ok = FALSE)
  } else {
    est_out <- stats::lm(formula = formula, data = cpd_data, weights = .weights_cpd, singular.ok = FALSE)
  }

  # Output
  region_effects <- dummy.coef(est_out)[["region"]]
  reg_out <- tibble(region = names(region_effects), sppp = exp(region_effects))
  if (output == "sPPP") {
    return(reg_out)
  }

  ## Observations by region
  reg_nobs <- cpd_data |>
    group_by(.data$region) |>
    tally(name = "nobs")

  ## Regression output
  m <- summary(est_out)
  out <- rbind(
    broom::tidy(m) |>
      filter(grepl("^region", .data$term)) |>
      mutate(
        term = sub("^region", "", .data$term),
        r.squared = NA, adj.r.squared = NA, sigma = NA, df = NA, df.residual = NA
      ) |>
      left_join(reg_nobs, by = c("term" = "region")),
    broom::glance(m) |>
      mutate(
        term = "Aggregate summary statistics",
        estimate = NA, std.error = NA, statistic = NA, p.value = NA
      )
  ) |>
    rename("region" = "term", "n_products" = "nobs")

  ## Residuals
  resids <- broom::augment(est_out) |>
    select(all_of(c("region", ".fitted", ".resid", ".std.resid")))
  names(resids)[1] <- resid_region

  list(
    regression = reg_out |> full_join(out, by = "region"),
    residuals = resids
  )
}


#' Prepare CPD Estimates for Index Calculation
#'
#' Joins basic-heading sPPPs with expenditure weights and, if requested, fills in missing
#' sPPPs. The result can be used directly as input for the index functions.
#'
#' The index functions need an sPPP for each region and basic heading. An sPPP can be
#' missing because no prices were observed, or because a product costs the same in all
#' regions and is not part of the price data. `complete_sppp` replaces all missing
#' sPPPs with the same value.
#'
#' Imputing 1 means that the price level of the region is assumed to be equal to the
#' reference price level of this basic heading. If the sPPPs were estimated with the default options of
#' [estim_cpd()], this is the average of the regions with observed prices. If prices are missing
#' although they differ between regions, the sPPPs of a similar basic heading are a better
#' replacement; add them to `data_sppps` first.
#'
#' @param data_sppps A data frame or tibble with one row per region and basic heading,
#' containing the sPPPs.
#' @param data_weights A data frame or tibble with one row per region and basic heading,
#' containing the expenditure weights.
#' @param heading Name of the column that identifies the basic heading, as a string.
#' The column must have the same name in `data_sppps` and `data_weights`.
#' @param region Name of the column that identifies the region, as a string.
#' The column must have the same name in `data_sppps` and `data_weights`.
#' @param sppp Name of the column with the basic-heading sPPPs, as a string.
#' @param exp_weight Name of the column with the expenditure weights, as a string.
#' @param complete_sppp Value used to replace missing sPPPs. With `NA` (default), missing
#' sPPPs are not replaced.
#' @param complete_sppp_message Either `"short"` (default), which warns that some sPPPs were
#' imputed, or `"full"`, which also lists all imputed region/heading pairs.
#' @param product_heading,sPPP,weights `r lifecycle::badge("deprecated")` Use `heading`,
#' `sppp` and `exp_weight`.
#'
#' @return A tibble with one row per region and basic heading and the columns
#' `heading` (basic heading), `region`, `sppp` (basic-heading sPPP) and
#' `exp_weight` (expenditure weight).
#'
#' @seealso [estim_cpd()] for the previous step of the calculation; [index_geks()] for the next step
#'
#' @examples
#' library(dplyr, warn.conflicts = FALSE)
#'
#' # Estimate sPPPs for each basic heading
#' sppps <- sampledata_prices |>
#'   group_by(heading) |>
#'   group_modify(~ estim_cpd(.x)) |>
#'   ungroup()
#'
#' # Add expenditure weights and calculate the GEKS index
#' estim_index_link(sppps, sampledata_weights) |>
#'   index_geks()
#'
#' # Impute missing sPPPs with 1; this returns a warning
#' sppps |>
#'   filter(!(heading == "heading_1" & region == "region_1")) |>
#'   estim_index_link(sampledata_weights, complete_sppp = 1)
#'
#' @importFrom tidyr unnest
#' @importFrom tidyr replace_na
#' @importFrom tidyr pivot_wider
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr select
#' @importFrom dplyr rename
#' @importFrom dplyr filter
#' @export
estim_index_link <- function(data_sppps,
                             data_weights,
                             heading = "heading",
                             region = "region",
                             sppp = "sppp",
                             exp_weight = "exp_weight",
                             complete_sppp = NA,
                             complete_sppp_message = "short",
                             product_heading = deprecated(),
                             sPPP = deprecated(),
                             weights = deprecated()) {
  heading <- renamed_argument(heading, product_heading, "estim_index_link", "heading", "product_heading")
  sppp <- renamed_argument(sppp, sPPP, "estim_index_link", "sppp", "sPPP")
  exp_weight <- renamed_argument(exp_weight, weights, "estim_index_link", "exp_weight", "weights")

  check_columns(data_sppps, c(heading, region, sppp))
  check_columns(data_weights, c(heading, region, exp_weight))

  if (complete_sppp_message == "full") {
    old_opts <- options(warning.length = 8170)
    on.exit(options(old_opts), add = TRUE)
  }

  harmonised_data <- data_sppps |>
    full_join(data_weights, by = c(heading, region)) |>
    rename(
      heading = all_of(heading),
      sppp = all_of(sppp),
      exp_weight = all_of(exp_weight),
      region = all_of(region)
    )

  if (!is.na(complete_sppp)) {
    # Complete all region/heading pairs
    completed_data <- harmonised_data |>
      select("heading", "region", "sppp") |>
      pivot_wider(names_from = "region", values_from = "sppp") |>
      pivot_longer(!"heading", names_to = "region", values_to = "sppp")

    imputed <- completed_data |> filter(is.na(.data$sppp))
    imputed_pairs <- paste(imputed$region, imputed$heading, sep = "/")

    harmonised_data <- completed_data |>
      replace_na(list(sppp = complete_sppp)) |>
      full_join(data_weights,
        by = c("heading" = heading, "region" = region)
      ) |>
      rename(exp_weight = all_of(exp_weight))

    if (length(imputed_pairs) > 0 && complete_sppp_message == "full") {
      warning(
        "sPPP of ", complete_sppp, " was imputed to the following region/heading pairs: ",
        paste(imputed_pairs, collapse = "; "),
        call. = FALSE
      )
    }

    if (length(imputed_pairs) > 0 && complete_sppp_message == "short") {
      warning(
        "sPPP of ", complete_sppp, " was imputed for some region/heading pairs. ",
        "To see the full list, set `complete_sppp_message = \"full\"`.",
        call. = FALSE
      )
    }
  }

  return(harmonised_data)
}
