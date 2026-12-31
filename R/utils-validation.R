#' Weighted std. deviation
#'
#' `safe_weighted_sd()` calculates weighted standard deviation
#'
#' @noRd
safe_weighted_sd <- function(x, w) {

  ok <- stats::complete.cases(x, w) & is.finite(w) & w > 0
  x <- x[ok]
  w <- w[ok]

  if (length(x) < 2L) return(NA_real_)

  w <- w / sum(w)
  x.bar <- sum(w * x)

  sqrt(sum(w * (x - x.bar)^2))
}

#' Kendall's concordance coefficient
#'
#' `safe_kendall_b()` calculates Kendall's concordance coefficient
#'
#' @noRd
safe_kendall_b <- function(x, y) {

  ok <- stats::complete.cases(x, y)
  x <- x[ok]
  y <- y[ok]

  if (length(x) < 2L) return(NA_real_)

  out <- suppressWarnings(stats::cor(x, y, method = "kendall"))

  if (is.nan(out)) NA_real_ else out
}

#' Pair-weighted concordance coefficient
#'
#' `safe_weighted_kendall_b()` calculates a weighted version of the concordance
#' coefficient. The weight of a pair is the sum of the two individual weights.
#'
#' @noRd
safe_weighted_kendall_b <- function(x, y, w) {

  ok <- stats::complete.cases(x, y, w) & is.finite(w) & w >= 0
  x <- x[ok]
  y <- y[ok]
  w <- w[ok]

  if (length(x) < 2L) return(NA_real_)

  pair_kendall_b(sign(outer(x, x, "-")), sign(outer(y, y, "-")), outer(w, w, "+"))
}

#' Concordance coefficient from sign and pair-weight matrices
#'
#' @noRd
pair_kendall_b <- function(sign_x, sign_y, pair_weights) {

  # Each pair enters twice, which cancels out; the diagonal is zero
  denom <- sqrt(sum(pair_weights * (sign_x != 0)) * sum(pair_weights * (sign_y != 0)))

  if (!is.finite(denom) || denom == 0) return(NA_real_)

  sum(pair_weights * sign_x * sign_y) / denom
}

#' Add a row with summary statistics
#'
#' @noRd
add_summary_row <- function(data, ...) {
  bind_rows(data, summarise(data, ...))
}

#' Item-level inputs of the gap pattern coefficient
#'
#' `gap_pattern_items()` returns the price-level sensitivity by item, the
#' gap pattern coefficient, and the inputs that the gap pattern test needs. Items
#' for which the sensitivity cannot be calculated are not part of the coefficient,
#' but their prices count for the random benchmark of the test.
#'
#' @noRd
gap_pattern_items <- function(data, price, sppp, product, weights_sensitivity, weights_gpc,
                              min_prices) {

  if (!is.numeric(min_prices) || length(min_prices) != 1 || is.na(min_prices) || min_prices < 2) {
    stop("`min_prices` must be a number of at least 2.", call. = FALSE)
  }

  check_columns(data, c(price, sppp, product, weights_sensitivity, weights_gpc))

  sensitivity_index_df <- data |>
    ungroup() |>
    mutate(
      log_price = log(.data[[price]]),
      log_price_level = log(.data[[sppp]]),
      .unit_weight = if (is.null(weights_sensitivity)) 1 else .data[[weights_sensitivity]]
    ) |>
    group_by(.data[[product]]) |>
    summarise(
      identical_prices = sum(!is.na(log_price)) > 1 && n_distinct(log_price, na.rm = TRUE) == 1,
      kendall_tau = if (is.null(weights_sensitivity)) {
        safe_kendall_b(log_price, log_price_level)
      } else {
        safe_weighted_kendall_b(log_price, log_price_level, .unit_weight)
      },
      sd_price = if (is.null(weights_sensitivity)) {
        stats::sd(log_price, na.rm = TRUE)
      } else {
        safe_weighted_sd(log_price, .unit_weight)
      },
      sensitivity_index = if (identical_prices) {
        # Items with identical prices are not sensitive to the price level
        0
      } else if (sum(!is.na(log_price)) < min_prices) {
        NA_real_
      } else {
        kendall_tau * sd_price
      }
    ) |>
    select(-"identical_prices")

  items <- data |>
    ungroup() |>
    mutate(.item_weight = if (is.null(weights_gpc)) 1 else .data[[weights_gpc]]) |>
    group_by(.data[[product]]) |>
    summarise(
      n_available = n(),
      n_missing = sum(is.na(.data[[price]])),
      # Average weight in the regions with a price, for all available regions
      item_weight = n_available * mean(.item_weight[!is.na(.data[[price]])], na.rm = TRUE)
    )
  items$sensitivity_index <- sensitivity_index_df$sensitivity_index
  n_available <- items$n_available
  n_missing <- sum(items$n_missing)
  used <- which(!is.na(items$sensitivity_index) & items$item_weight >= 0)
  items <- items[used, ]

  # Without weights, all pairs of items are equally important
  n_items <- nrow(items)
  pair_weights <- if (is.null(weights_gpc)) {
    matrix(1, n_items, n_items)
  } else {
    outer(items$item_weight, items$item_weight, "+")
  }

  sign_sensitivity <- sign(outer(items$sensitivity_index, items$sensitivity_index, "-"))
  share_missing <- items$n_missing / items$n_available
  sign_missing <- sign(outer(share_missing, share_missing, "-"))

  list(
    sensitivity_index = sensitivity_index_df,
    sign_sensitivity = sign_sensitivity,
    pair_weights = pair_weights,
    n_available = n_available,
    n_missing = n_missing,
    used = used,
    coefficient = pair_kendall_b(sign_sensitivity, sign_missing, pair_weights)
  )
}
