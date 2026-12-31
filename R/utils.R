#' `%not.in%`: opposite of `%in%`
#'
#' `%not.in%` exclude rows with values specified in a vector.
#'
#' @param x The first vector
#' @param y The second vector
#'
#' @return Vector excluding values specified.
#' @noRd
"%not.in%" <- function(x, y) {
  !("%in%"(x, y))
}

#' Check that columns exist
#'
#' `check_columns()` returns an error listing all columns not found in the data.
#'
#' Database tables return an error, unless the function can use them.
#'
#' @noRd
check_columns <- function(data, columns, database = FALSE) {
  if (!database && is_database(data)) {
    stop("`data` is a database table. Use `dplyr::collect()` to load it first.", call. = FALSE)
  }
  if (!is.character(columns)) stop("Columns must be provided as column names.", call. = FALSE)
  missing_columns <- setdiff(columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop("Column(s) not found in the data: ", paste0("`", missing_columns, "`", collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

#' Use the value of an argument under its old name
#'
#' `renamed_argument()` returns the value of the new argument. If the old argument is
#' used, it returns the value of the old argument and warns once with the new name.
#'
#' @noRd
renamed_argument <- function(new, old, fun, new_name, old_name) {
  if (!lifecycle::is_present(old)) return(new)
  lifecycle::deprecate_warn(
    when = "0.1.0",
    what = paste0(fun, "(", old_name, ")"),
    with = paste0(fun, "(", new_name, ")"),
    env = rlang::caller_env(),
    user_env = rlang::caller_env(2)
  )
  old
}

#' Is the input a table in a database?
#'
#' @noRd
is_database <- function(data) inherits(data, "tbl_lazy")

#' Average prices in a database
#'
#' `collect_averages()` calculates the average price of each region and product in the
#' database and loads only the averages. The results and errors are the same as for data
#' in memory. The columns have fixed names in the output.
#'
#' @noRd
collect_averages <- function(data, region, product, price, weights = NULL,
                             weights_cpd = NULL, heading = NULL) {
  columns <- c(
    heading = heading, region = region, product = product, price = price,
    .weights = weights, .weights_cpd = weights_cpd
  )
  # The same column can be used twice, for example as `weights` and `weights_cpd`
  quotes <- data |>
    ungroup() |>
    transmute(!!!rlang::syms(columns))

  if (!is.numeric(pull(collect(utils::head(quotes, 1)), "price"))) {
    stop("Column `", price, "` must be numeric.", call. = FALSE)
  }

  averages <- quotes |>
    filter(!is.na(price)) |>
    group_by(across(any_of(c("heading", "region", "product")))) |>
    summarise(
      n_quotes = n(),
      min_price = min(price, na.rm = TRUE),
      average = mean(price, na.rm = TRUE),
      !!!if (!is.null(weights)) {
        rlang::exprs(
          # As in `weighted.mean()`, the average is missing if a weight is missing
          total = sum(price * .weights, na.rm = TRUE),
          total_weights = sum(.weights, na.rm = TRUE),
          no_weights = sum(ifelse(is.na(.weights), 1, 0), na.rm = TRUE)
        )
      },
      !!!if (!is.null(weights_cpd)) {
        rlang::exprs(
          n_weights = n_distinct(.weights_cpd),
          no_weights_cpd = sum(ifelse(is.na(.weights_cpd), 1, 0), na.rm = TRUE),
          .weights_cpd = min(.weights_cpd, na.rm = TRUE)
        )
      },
      .groups = "drop"
    ) |>
    collect()

  if (any(averages$min_price <= 0)) {
    stop("Column `", price, "` contains zero or negative prices.", call. = FALSE)
  }
  has_duplicates <- any(averages$n_quotes > 1)

  if (has_duplicates && !is.null(weights_cpd) &&
    any(averages$n_weights + (averages$no_weights_cpd > 0) > 1)) {
    stop("`weights_cpd` differs within duplicate region-product pairs. Use `weights = 'raw'` to estimate the model without aggregation.", call. = FALSE)
  }

  if (has_duplicates && !is.null(weights)) {
    averages$price <- ifelse(averages$no_weights > 0, NA, averages$total / averages$total_weights)
    message("Duplicate region-product pairs found in data and weights provided: Data is aggregated to region-product pairs using weighted means, with weights provided in `weights`.")
  } else {
    averages$price <- averages$average
    if (has_duplicates) {
      message("Duplicate region-product pairs found in data and no weights provided: Data is aggregated to region-product pairs using unweighted means.")
    }
  }

  averages |>
    select(any_of(c("heading", "region", "product", "price", ".weights_cpd"))) |>
    arrange(across(any_of(c("heading", "region", "product"))))
}
