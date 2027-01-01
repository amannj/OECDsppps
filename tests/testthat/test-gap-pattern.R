# Three items, one missing price
three_items <- tibble::tibble(
  product = rep(c("Goods", "Services", "Housing"), each = 4),
  region = rep(c("A", "B", "C", "D"), 3),
  price = c(5, 6, NA, 5, 7, 8, 8, 9, 3, 4, 6, 8)
)
three_items$sppp <- rep(
  suppressMessages(estim_cpd(three_items))$sppp, 3
)

test_that("valid_gpt: ties count towards the p-value", {
  set.seed(1)
  out <- valid_gpt(three_items)
  expect_equal(out$coefficient, -sqrt(2 / 3))
  # The coefficient is as extreme if the price is missing for the item with the
  # highest or the lowest sensitivity: two of three items
  expect_equal(out$p_value, 2 / 3, tolerance = 0.1)
})

test_that("valid_gpt: the coefficient is not defined without missing prices", {
  complete <- dplyr::mutate(three_items, price = ifelse(is.na(price), 6, price))
  out <- valid_gpt(complete)
  expect_true(is.na(out$coefficient))
  expect_true(is.na(out$p_value))
})

test_that("valid_gpt: does not write to the global environment", {
  before <- ls(globalenv())
  valid_gpt(three_items, n_iteration = 5)
  expect_equal(ls(globalenv()), before)
})

test_that("valid_gpc: items with identical prices have zero sensitivity", {
  prices <- tibble::tibble(
    product = rep(c("a", "b"), each = 3),
    price = c(2, 2, 2, 1, 2, 3),
    sppp = rep(c(0.9, 1, 1.1), 2)
  )
  out <- valid_gpc(prices)$sensitivity
  expect_equal(out$sensitivity_index, c(0, stats::sd(log(1:3))))
})

test_that("valid_gpc: pair weights are the sum of the item weights", {
  # Sensitivity increases from a to d; missing prices: 2, 0, 1, 0
  prices <- tibble::tibble(
    product = rep(c("a", "b", "c", "d"), each = 5),
    sppp = rep(exp(1:5), 4),
    price = sppp^rep(1:4, each = 5),
    weight = rep(c(1, 2, 3, 4), each = 5)
  )
  prices$price[c(1, 5, 15)] <- NA
  s <- valid_gpc(prices, weights_gpc = "weight")
  sensitivity <- s$sensitivity$sensitivity_index
  missing_prices <- c(2, 0, 1, 0)
  pairs <- utils::combn(4, 2)
  w <- 5 * (pairs[1, ] + pairs[2, ])
  sx <- sign(sensitivity[pairs[1, ]] - sensitivity[pairs[2, ]])
  sy <- sign(missing_prices[pairs[1, ]] - missing_prices[pairs[2, ]])
  expected <- sum(w * sx * sy) / sqrt(sum(w * (sx != 0)) * sum(w * (sy != 0)))
  expect_equal(s$coefficient, expected)
})

# Reference values from the R code of von Auer (version of 21 December 2026)
gap_prices <- function() {
  set.seed(123)
  prices <- sampledata_prices |>
    dplyr::left_join(sampledata_weights, by = c("heading", "region"))
  prices$price[sample(nrow(prices), 20)] <- NA
  prices$weight <- ifelse(is.na(prices$price), NA, prices$exp_weight)
  prices <- dplyr::mutate(prices, weight = weight / sum(weight, na.rm = TRUE), .by = region)
  dplyr::left_join(prices, estim_cpd(prices), by = "region")
}

test_that("valid_gpc: agrees with the code of von Auer", {
  coefficient <- function(...) {
    valid_gpc(gap_prices(), ...)$coefficient
  }
  expect_equal(coefficient(), 0.232449491773, tolerance = 1e-10)
  expect_equal(coefficient(min_prices = 4), 0.103407014719, tolerance = 1e-10)
  expect_equal(coefficient(weights_gpc = "weight"), 0.162041486309, tolerance = 1e-10)
  expect_equal(
    coefficient(weights_gpc = "weight", weights_sensitivity = "weight"), 0.151176211016,
    tolerance = 1e-10
  )
})

test_that("valid_gpt: agrees with the code of von Auer", {
  set.seed(1)
  out <- valid_gpt(gap_prices(), n_iteration = 2000)
  # p-value from 100,000 draws
  expect_equal(out$p_value, 0.164, tolerance = 0.2)
})

test_that("valid_gpc: compares the share of missing prices", {
  # One missing price each, but item "a" is only sold in four regions
  prices <- tibble::tibble(
    product = rep(c("a", "b", "c"), c(4, 6, 6)),
    sppp = exp(c(1:4, 1:6, 1:6)),
    price = sppp^rep(c(6, 2, 1), c(4, 6, 6))
  )
  prices$price[c(4, 10, 16)] <- NA
  out <- valid_gpc(prices)
  expect_gt(out$coefficient, 0)
})

test_that("valid_gpc: min_prices leaves out items with few prices", {
  prices <- gap_prices()
  n_prices <- tapply(!is.na(prices$price), prices$product, sum)
  s <- valid_gpc(prices, min_prices = 4)$sensitivity
  expect_equal(is.na(s$sensitivity_index), as.vector(n_prices[as.character(s$product)] < 4))
  expect_error(valid_gpc(prices, min_prices = 1), "min_prices")
})
