#' Validation of input data for index calculations
#'
#' `valid_index_data()` checks the validity of the input arguments used in the
#' Laspeyres, Paasche, Fisher (and GEKS) index calculations
#'
#' Checks for duplicate region/heading pairs, zero or negative subnational PPPs, negative expenditure weights,
#' expenditure weights above 1, and expenditure weights summing to > 1
#'
#' @param data A data frame containing at least four columns including the
#' region, basic heading, PPPs, and expenditure weights
#' @param region Column containing the region
#' @param heading Column containing the basic heading
#' @param sppp Column containing the subnational PPPs
#' @param exp_weight Column containing the expenditure weights
#' @param output Controls the length of error messages triggered by the function. Under the default "truncated",
#' error messages might not list all problematic region/heading pairs. Under "full", the function increases the
#' length of the warning message, so that all problematic region/heading pairs are printed.
#'
#' @return Returns an error message if any of the checks fail. The error message specifies the
#' reason, e.g., "Following region/heading pairs have negative weights:", and lists the problematic
#' region/heading pairs.
#'
#' @importFrom dplyr summarise
#' @importFrom dplyr ungroup
#' @importFrom dplyr group_by
#' @importFrom dplyr select
#' @importFrom dplyr filter
#' @importFrom dplyr near
#' @importFrom tidyr pivot_wider
#' @importFrom tidyr pivot_longer
#'
#' @noRd
valid_index_data <- function(data,
                             region = "region",
                             heading = "heading",
                             sppp = "sppp",
                             exp_weight = "exp_weight",
                             output = "truncated") {

  if (output == "full") {
    old_opts <- options(warning.length = 8170)
    on.exit(options(old_opts), add = TRUE)
  }

  # Columns and unique region/heading pairs
  check_columns(data, c(region, heading, sppp, exp_weight))
  if (anyDuplicated(data.frame(data[[region]], data[[heading]])) > 0) {
    stop("Input data contains duplicate region/heading pairs.")
  }

  # PPPs:
  # missing ppps
  missing_ppps <- data |>
    select(all_of(c(region, heading, sppp))) |>
    pivot_wider(
      names_from = all_of(heading),
      values_from = all_of(sppp)
    ) |>
    pivot_longer(!all_of(region),
      names_to = "heading",
      values_to = "sppp"
    ) |>
    filter(is.na(.data$sppp))

  # check: missing ppps
  missing_ppps_check <- nrow(missing_ppps) > 0

  # warning: missing ppps
  if (missing_ppps_check) {
    stop(paste(
      "Incomplete PPP matrix.\nMissing PPPs for the following region/heading combinations:\n",
      paste(
        paste(missing_ppps[[region]],
          missing_ppps[["heading"]],
          sep = "/"
        ),
        collapse = "; "
      )
    ))
  }

  # zero or negative ppps
  negative_ppps <- data[data[[sppp]] <= 0, ]

  # check: negative ppps
  negative_ppps_check <- nrow(negative_ppps) > 0

  # Expenditure weights:
  # missing weights
  missing_exp_weights <- data |>
    select(all_of(c(region, heading, exp_weight))) |>
    pivot_wider(
      names_from = all_of(heading),
      values_from = all_of(exp_weight)
    ) |>
    pivot_longer(!all_of(region),
      names_to = "heading",
      values_to = "exp_weight"
    ) |>
    filter(is.na(.data$exp_weight))

  # check: missing weights
  missing_exp_check <- nrow(missing_exp_weights) > 0

  # warning: missing weights
  if (missing_exp_check) {
    stop(paste(
      "\nIncomplete expenditure weights matrix.\nMissing weights for the following region/heading combinations:\n",
      paste(
        paste(missing_exp_weights[[region]],
              missing_exp_weights[["heading"]],
              sep = "/"
        ),
        collapse = "; "
      )
    ))
  }

  # negative weights
  negative_exp_weights <- data[data[[exp_weight]] < 0, ]

  # weights above 1
  above_one_exp_weights <- data[data[[exp_weight]] > 1, ]

  # non-unity regional sums
  non_unity_regional_sums <- data |>
    group_by(.data[[region]]) |>
    summarise(regional_sum = sum(.data[[exp_weight]])) |>
    filter(!near(regional_sum, 1))

  # check: negative weights
  negative_exp_check <- nrow(negative_exp_weights) > 0

  # check: weights above 1
  above_one_check <- nrow(above_one_exp_weights) > 0

  # check: non-unity regional sums
  unity_sum_check <- nrow(non_unity_regional_sums) > 0

  if (any(negative_ppps_check, negative_exp_check, above_one_check, unity_sum_check)) stop(
    paste("Input data unsuitable for index calculation, for the following reasons:\n",
          if(negative_ppps_check) {
            paste(
              "- Following region/heading pairs have zero or negative PPPs:\n",
              paste(
                paste(
                  negative_ppps[[region]],
                  negative_ppps[[heading]],
                  sep = "/"
                ),
                collapse = "; "
              ),
              "\n"
            )
          },
          if(negative_exp_check) {
            paste(
              "- Following region/heading pairs have negative weights:\n",
              paste(
                paste(
                  negative_exp_weights[[region]],
                  negative_exp_weights[[heading]],
                  sep = "/"
                ),
                collapse = "; "
              ),
              "\n"
            )
          },
          if(above_one_check) {
            paste(
              "- Following region/heading pairs have weights exceeding 1:\n",
              paste(
                paste(
                  above_one_exp_weights[[region]],
                  above_one_exp_weights[[heading]],
                  sep = "/"
                ),
                collapse = "; "
              ),
              "\n"
            )
          },
          if(unity_sum_check) {
            paste(
              "- Following regions' weights do not sum to 1:\n",
              paste(non_unity_regional_sums[[region]],
                    collapse = "; "
              )
            )
          },
          sep = "")
  )
}

#' Matrix generation
#'
#' `matrix_generator()` simple matrix generation function
#'
#' @return Returns a matrix object
#'
#' @importFrom tibble column_to_rownames
#' @importFrom tibble remove_rownames
#' @importFrom dplyr select
#' @importFrom dplyr pull
#' @importFrom tidyr pivot_wider
#'
#' @noRd
matrix_generator <- function(data,
                             region = "region",
                             heading = "heading",
                             values = "values") {
  # generate the matrix
  output_matrix <- data |>
    select(all_of(c(region, heading, values))) |>
    pivot_wider(
      names_from = all_of(heading),
      values_from = all_of(values)
    ) |>
    tibble::remove_rownames()

  region_names <- output_matrix |> pull(1)
  output_matrix <- output_matrix |>
    select(-all_of(region)) |>
    as.matrix()
  rownames(output_matrix) <- region_names

  return(output_matrix)
}
