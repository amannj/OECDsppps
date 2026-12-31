#' Laspeyres Price Index
#'
#' \loadmathjax
#' Calculates the Laspeyres index for all pairs of regions.
#'
#' The Laspeyres index is a bilateral price index. For regions \mjseqn{j} and \mjseqn{k}, it is
#' \mjdeqn{sPPP_L^{j,k} = \sum_{n=1}^N  w_n^j \times sPPP_n^{j,k}}{sPPP_L^{j,k} = \sum_{n=1}^N  w_n^j \times sPPP_n^{j,k}}
#' that is, the weighted average of the sPPPs of region \mjseqn{k} relative to
#' region \mjseqn{j} across the \mjseqn{N} basic headings, using the weights of region \mjseqn{j}.
#'
#' See \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#'
#' @param data A data frame or tibble with one row per region and basic heading. Duplicate pairs,
#' non-positive sPPPs and invalid weights return an error.
#' @param region Name of the column that identifies the region, as a string.
#' @param heading Name of the column that identifies the basic heading, as a string.
#' @param sppp Name of the column with the basic-heading sPPPs, as a string.
#' @param exp_weight Name of the column with the expenditure weights, as a string. Weights add up
#' to 1 within each region.
#' @param data_check_output Either `"truncated"` (default), which shortens the list of problem
#' pairs in error messages, or `"full"`, which lists all of them.
#' @param product,ppp_bh,exp_wght `r lifecycle::badge("deprecated")` Use `heading`, `sppp` and
#' `exp_weight`.
#'
#' @return A tibble with one row for each pair of regions and the columns
#' - `base_region`: the base region \mjseqn{j};
#' - `region`: the region \mjseqn{k} that is compared with the base region;
#' - `laspeyres_index`: the Laspeyres index of `region` relative to `base_region`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso The other index functions: [index_paasche()], [index_fisher()], [index_geks()], [index_geks_jevons()];
#' [estim_index_link()] to prepare the input data
#'
#' @examples
#' sppps <- data.frame(
#'   region = c("region A", "region A", "region B", "region B"),
#'   heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
#'   sppp = c(0.5, 0.7, 0.6, 0.9),
#'   exp_weight = c(0.5, 0.5, 0.6, 0.4)
#' )
#' index_laspeyres(sppps)
#'
#' @importFrom dplyr summarise
#' @importFrom dplyr ungroup
#' @importFrom dplyr group_by
#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom tibble rownames_to_column
#' @export
index_laspeyres <- function(data,
                            region = "region",
                            heading = "heading",
                            sppp = "sppp",
                            exp_weight = "exp_weight",
                            data_check_output = "truncated",
                            product = deprecated(),
                            ppp_bh = deprecated(),
                            exp_wght = deprecated()) {
  heading <- renamed_argument(heading, product, "index_laspeyres", "heading", "product")
  sppp <- renamed_argument(sppp, ppp_bh, "index_laspeyres", "sppp", "ppp_bh")
  exp_weight <- renamed_argument(exp_weight, exp_wght, "index_laspeyres", "exp_weight", "exp_wght")

  # Checks
  valid_index_data(data, region, heading, sppp, exp_weight, data_check_output)

  # Generate matrices
  # -> weights
  exp_weights_matrix <- matrix_generator(data, region, heading, exp_weight)

  # -> ppps
  ppp_matrix <- matrix_generator(data, region, heading, sppp)

  # Get the number of regions
  n_region <- nrow(ppp_matrix)

  # Calculation
  # -> initialize list to store the results
  results_lasp <- vector("list", n_region)

  # Laspeyres index
  for (i in 1:n_region) {
    results_lasp[[i]] <- (sweep(ppp_matrix, 2, ppp_matrix[i, ], FUN = "/")) %*% exp_weights_matrix[i, ]
  }

  # Save the results
  lasp_matrix <- do.call(cbind, results_lasp)
  lasp_matrix <- t(lasp_matrix)

  rownames(lasp_matrix) <- colnames(lasp_matrix)

  lasp_df <- as.data.frame(lasp_matrix) |>
    rownames_to_column(var = "base_region") |>
    pivot_longer(!c(base_region),
      names_to = "region",
      values_to = "laspeyres_index"
    )

  return(lasp_df)
}

#' Paasche Price Index
#'
#' \loadmathjax
#' Calculates the Paasche index for all pairs of regions.
#'
#' The Paasche index is a bilateral price index. For regions \mjseqn{j} and \mjseqn{k}, it is
#' \mjdeqn{sPPP_P^{j,k} = \frac{1}{\sum_{n=1}^{N} \frac{w_n^k}{sPPP_n^{j,k}}}}{sPPP_P^{j,k} = \frac{1}{\sum_{n=1}^{N} \frac{w_n^k}{sPPP_n^{j,k}}}}
#' that is, the weighted harmonic average of the sPPPs of region \mjseqn{k} relative to
#' region \mjseqn{j} across the \mjseqn{N} basic headings, using the weights of region \mjseqn{k}.
#'
#' See \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#'
#' @inheritParams index_laspeyres
#'
#' @return A tibble with one row for each pair of regions and the columns
#' - `base_region`: the base region \mjseqn{j};
#' - `region`: the region \mjseqn{k} that is compared with the base region;
#' - `paasche_index`: the Paasche index of `region` relative to `base_region`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso The other index functions: [index_laspeyres()], [index_fisher()], [index_geks()], [index_geks_jevons()];
#' [estim_index_link()] to prepare the input data
#'
#' @examples
#' sppps <- data.frame(
#'   region = c("region A", "region A", "region B", "region B"),
#'   heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
#'   sppp = c(0.5, 0.7, 0.6, 0.9),
#'   exp_weight = c(0.5, 0.5, 0.6, 0.4)
#' )
#' index_paasche(sppps)
#'
#' @importFrom dplyr summarise
#' @importFrom dplyr ungroup
#' @importFrom dplyr group_by
#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom tibble rownames_to_column
#' @export
index_paasche <- function(data,
                          region = "region",
                          heading = "heading",
                          sppp = "sppp",
                          exp_weight = "exp_weight",
                          data_check_output = "truncated",
                          product = deprecated(),
                          ppp_bh = deprecated(),
                          exp_wght = deprecated()) {
  heading <- renamed_argument(heading, product, "index_paasche", "heading", "product")
  sppp <- renamed_argument(sppp, ppp_bh, "index_paasche", "sppp", "ppp_bh")
  exp_weight <- renamed_argument(exp_weight, exp_wght, "index_paasche", "exp_weight", "exp_wght")

  # Checks
  valid_index_data(data, region, heading, sppp, exp_weight, data_check_output)

  # Generate matrices
  # -> weights
  exp_weights_matrix <- matrix_generator(data, region, heading, exp_weight)

  # -> ppps
  ppp_matrix <- matrix_generator(data, region, heading, sppp)

  # Get the number of regions
  n_region <- nrow(ppp_matrix)

  # Get region names
  region_names <- exp_weights_matrix |>
    rownames()

  # Calculation
  # -> initialize list to store the results
  results_paas <- vector("list", n_region)

  results_paas_v <- vector("list", n_region)

  # Paasche index
  for (i in 1:n_region) {
    normalized_matrix <- 1 / sweep(ppp_matrix, 2, ppp_matrix[i, ], FUN = "/")

    for (j in 1:n_region) {
      results_paas_v[[j]] <- sum(normalized_matrix[j, ] * exp_weights_matrix[j, ])
    }

    results_paas[[i]] <- do.call(cbind, results_paas_v)
  }

  # Save the results
  paas_matrix <- do.call(rbind, results_paas)

  paas_matrix <- (paas_matrix)^(-1)

  rownames(paas_matrix) <- region_names
  colnames(paas_matrix) <- region_names

  paas_df <- as.data.frame(paas_matrix) |>
    rownames_to_column(var = "base_region") |>
    pivot_longer(!c(base_region),
      names_to = "region",
      values_to = "paasche_index"
    )

  return(paas_df)
}

#' Fisher Price Index
#'
#' \loadmathjax
#' Calculates the Fisher index for all pairs of regions.
#'
#' The Fisher index is a bilateral price index. For regions \mjseqn{j} and \mjseqn{k}, it is
#' \mjdeqn{sPPP_F^{j,k} = \left( sPPP_L^{j,k} \times sPPP_P^{j,k} \right)^{1/2} }{ sPPP_F^{j,k} = \left( sPPP_L^{j,k} \times sPPP_P^{j,k} \right)^{1/2}}
#' that is, the geometric average of the Laspeyres and the Paasche index.
#'
#' See \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#'
#' @inheritParams index_laspeyres
#'
#' @return A tibble with one row for each pair of regions and the columns
#' - `base_region`: the base region \mjseqn{j};
#' - `region`: the region \mjseqn{k} that is compared with the base region;
#' - `fisher_index`: the Fisher index of `region` relative to `base_region`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso The other index functions: [index_laspeyres()], [index_paasche()], [index_geks()], [index_geks_jevons()];
#' [estim_index_link()] to prepare the input data
#'
#' @examples
#' sppps <- data.frame(
#'   region = c("region A", "region A", "region B", "region B"),
#'   heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
#'   sppp = c(0.5, 0.7, 0.6, 0.9),
#'   exp_weight = c(0.5, 0.5, 0.6, 0.4)
#' )
#' index_fisher(sppps)
#'
#' @importFrom dplyr summarise
#' @importFrom dplyr ungroup
#' @importFrom dplyr group_by
#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom tibble rownames_to_column
#' @export
index_fisher <- function(data,
                         region = "region",
                         heading = "heading",
                         sppp = "sppp",
                         exp_weight = "exp_weight",
                         data_check_output = "truncated",
                         product = deprecated(),
                         ppp_bh = deprecated(),
                         exp_wght = deprecated()) {
  heading <- renamed_argument(heading, product, "index_fisher", "heading", "product")
  sppp <- renamed_argument(sppp, ppp_bh, "index_fisher", "sppp", "ppp_bh")
  exp_weight <- renamed_argument(exp_weight, exp_wght, "index_fisher", "exp_weight", "exp_wght")

  # Laspeyres Index: matrix
  lasp_matrix <- index_laspeyres(
    data,
    region,
    heading,
    sppp,
    exp_weight,
    data_check_output
  ) |>
    pivot_wider(
      names_from = "region",
      values_from = "laspeyres_index"
    ) |>
    column_to_rownames(var = deparse(substitute(base_region))) |>
    as.matrix()

  # Paasche Index: matrix
  paas_matrix <- index_paasche(
    data,
    region,
    heading,
    sppp,
    exp_weight,
    data_check_output
  ) |>
    pivot_wider(
      names_from = "region",
      values_from = "paasche_index"
    ) |>
    column_to_rownames(var = deparse(substitute(base_region))) |>
    as.matrix()

  fisher_matrix <- sqrt(paas_matrix * lasp_matrix)

  fisher_df <- as.data.frame(fisher_matrix) |>
    rownames_to_column(var = "base_region") |>
    pivot_longer(!c(base_region),
      names_to = "region",
      values_to = "fisher_index"
    )

  return(fisher_df)
}

#' GEKS Price Index
#'
#' \loadmathjax
#' Calculates the Gini-Éltetö-Köves-Szulc (GEKS) index for all pairs of regions.
#'
#' The GEKS index is a multilateral price index. For regions \mjseqn{j} and \mjseqn{k}, it is
#' \mjdeqn{sPPP_G^{j,k} = \prod_{r=1}^R \left( sPPP_F^{j,r} \times sPPP_F^{r,k} \right)^{1/R}}{sPPP_G^{j,k} = \prod_{r=1}^R \left( sPPP_F^{j,r} \times sPPP_F^{r,k} \right)^{1/R}}
#' that is, the geometric average of the direct Fisher index between the two regions and
#' all indirect Fisher indices through a third region \mjseqn{r}. The index is transitive:
#' an indirect comparison of two regions gives the same result as the direct comparison.
#'
#' See \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#'
#' @inheritParams index_laspeyres
#'
#' @return A tibble with one row for each pair of regions and the columns
#' - `base_region`: the base region \mjseqn{j};
#' - `region`: the region \mjseqn{k} that is compared with the base region;
#' - `geks_index`: the GEKS index of `region` relative to `base_region`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso The other index functions: [index_laspeyres()], [index_paasche()], [index_fisher()], [index_geks_jevons()];
#' [estim_index_link()] to prepare the input data
#'
#' @examples
#' sppps <- data.frame(
#'   region = c("region A", "region A", "region B", "region B"),
#'   heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
#'   sppp = c(0.5, 0.7, 0.6, 0.9),
#'   exp_weight = c(0.5, 0.5, 0.6, 0.4)
#' )
#' index_geks(sppps)
#'
#' @importFrom dplyr summarise
#' @importFrom dplyr ungroup
#' @importFrom dplyr group_by
#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom tibble rownames_to_column
#' @export
index_geks <- function(data,
                       region = "region",
                       heading = "heading",
                       sppp = "sppp",
                       exp_weight = "exp_weight",
                       data_check_output = "truncated",
                       product = deprecated(),
                       ppp_bh = deprecated(),
                       exp_wght = deprecated()) {
  heading <- renamed_argument(heading, product, "index_geks", "heading", "product")
  sppp <- renamed_argument(sppp, ppp_bh, "index_geks", "sppp", "ppp_bh")
  exp_weight <- renamed_argument(exp_weight, exp_wght, "index_geks", "exp_weight", "exp_wght")

  # Fisher Index Matrix
  fisher_matrix <- index_fisher(
    data,
    region,
    heading,
    sppp,
    exp_weight,
    data_check_output
  ) |>
    pivot_wider(
      names_from = "region",
      values_from = "fisher_index"
    ) |>
    column_to_rownames(var = deparse(substitute(base_region))) |>
    as.matrix()

  n_region <- nrow(fisher_matrix)

  geks_results <- vector("list", n_region)

  for (i in 1:n_region) {
    geks_v <- sweep(fisher_matrix, 1, fisher_matrix[, i], FUN = "/") |>
      apply(2, prod)

    geks_results[[i]] <- geks_v^(1 / n_region)
  }

  geks_matrix <- do.call(rbind, geks_results)

  rownames(geks_matrix) <- colnames(geks_matrix)

  geks_df <- as.data.frame(geks_matrix) |>
    rownames_to_column(var = "base_region") |>
    pivot_longer(!c(base_region),
      names_to = "region",
      values_to = "geks_index"
    )

  return(geks_df)
}


#' GEKS-Jevons Price Index
#'
#' \loadmathjax
#' Calculates the GEKS-Jevons index for all pairs of regions. The index is based on
#' item-level prices and does not need expenditure weights.
#'
#' The Jevons index of two regions is the geometric average of the price ratios of all products
#' priced in both regions. The GEKS method then combines the Jevons indices of all pairs of
#' regions, so that direct and indirect comparisons give the same result.
#'
#' Each pair of regions needs at least one product priced in both regions;
#' otherwise, the function stops with an error.
#'
#' See \insertCite{worldbank2013;textual}{OECDsppps} for more information.
#'
#' @param data A data frame or tibble with one row per region and product.
#' @param region Name of the column that identifies the region, as a string.
#' @param product Name of the column that identifies the product, as a string.
#' @param price Name of the column with the average price of each region and product, as a string.
#'
#' @return A tibble with one row for each pair of regions and the columns
#' - `base_region`: the base region \mjseqn{j};
#' - `region`: the region \mjseqn{k} that is compared with the base region;
#' - `geks_jevons_index`: the GEKS-Jevons index of `region` relative to `base_region`.
#'
#' @references
#'   \insertAllCited{}
#'
#' @seealso [index_geks()] for the GEKS index with expenditure weights
#'
#' @examples
#' prices <- data.frame(
#'   product = rep(c("item_1", "item_2", "item_3"), times = 4),
#'   region = rep(c("A", "B", "C", "D"), each = 3),
#'   price = c(5, 7, 3, 5, 8, NA, NA, 8, 6, 5, NA, 8)
#' )
#' index_geks_jevons(prices)
#'
#' @importFrom dplyr select
#' @importFrom dplyr mutate
#' @importFrom dplyr across
#' @importFrom dplyr summarise
#' @importFrom dplyr bind_rows
#' @importFrom tidyr pivot_wider
#' @importFrom tidyselect everything
#' @importFrom stats setNames
#' @importFrom purrr map2
#' @export
index_geks_jevons <- function(data,
                              region = "region",
                              product = "product",
                              price = "price") {
  # Generate data frame for index calculation
  check_columns(data, c(region, product, price))
  price_data <- data |>
    select(all_of(c(region, product, price))) |>
    pivot_wider(names_from = all_of(region), values_from = all_of(price)) |>
    select(-all_of(product))

  # Calculate the Jevons index

  jevons_list <- list()

  for (i in 1:ncol(price_data)) {
    base_region <- price_data[[i]]

    price_relatives_df <- price_data |>
      mutate(across(everything(), ~ .x / base_region))

    # Regions without common products have no bilateral Jevons index
    n_common <- colSums(!is.na(price_relatives_df))
    if (any(n_common == 0)) {
      stop(
        "No common products between region `", colnames(price_data)[i],
        "` and region(s): ", paste(names(n_common)[n_common == 0], collapse = "; "),
        ". The GEKS-Jevons index requires at least one common product for each pair of regions.",
        call. = FALSE
      )
    }

    jevons_index <- purrr::map2(
      .x = price_relatives_df |>
        summarise(across(everything(), ~ prod(.x, na.rm = TRUE))),
      .y = price_relatives_df |>
        summarise(across(everything(), ~ sum(!is.na(.x)))),
      ~ .x^(1 / .y)
    ) |>
      bind_rows()

    jevons_list[[i]] <- jevons_index
  }

  jevons_matrix <- jevons_list |>
    bind_rows() |>
    as.matrix() |>
    t()

  colnames(jevons_matrix) <- rownames(jevons_matrix)

  # Calculate the GEKS index

  n_region <- nrow(jevons_matrix)

  geks_results <- vector("list", n_region)

  for (i in 1:n_region) {
    geks_v <- sweep(jevons_matrix, 1, jevons_matrix[, i], FUN = "/") |>
      apply(2, prod)

    geks_results[[i]] <- geks_v^(1 / n_region)
  }

  geks_jevons_df <- map(.x = geks_results, ~ .x |>
    as_tibble()) |>
    bind_cols(.name_repair = "unique_quiet") |>
    setNames(colnames(jevons_matrix)) |>
    mutate(base_region = rownames(jevons_matrix)) |>
    pivot_longer(!base_region, names_to = "region", values_to = "geks_jevons_index")

  return(geks_jevons_df)
}
