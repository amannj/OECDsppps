# Old argument names still work and give a warning with the new name
prices <- sampledata_prices
sppps <- prices |>
  dplyr::group_by(heading) |>
  dplyr::group_modify(~ estim_cpd(.x)) |>
  dplyr::ungroup()
index_data <- estim_index_link(sppps, sampledata_weights)

# Same results with old and new names, and a warning that names the new argument
expect_renamed <- function(fun, data, old, new) {
  rlang::local_options(lifecycle_verbosity = "quiet")
  expect_equal(
    suppressMessages(do.call(fun, c(list(data), old))),
    suppressMessages(do.call(fun, c(list(data), new)))
  )
  for (i in seq_along(old)) {
    rlang::local_options(lifecycle_verbosity = "error")
    expect_error(
      suppressMessages(do.call(fun, c(list(data), old[i]))),
      paste0("`", names(old)[i], "`(.|\\n)*`", names(new)[i], "`"),
      class = "lifecycle_error_deprecated"
    )
  }
}

test_that("a warning is shown for old argument names", {
  rlang::local_options(lifecycle_verbosity = "warning")
  expect_warning(estim_cpd(prices, base.region = "region_1"), "base_region")
  expect_no_warning(estim_cpd(prices, base_region = "region_1"))
})

test_that("estimation functions accept old argument names", {
  expect_renamed("estim_cpd", prices, list(base.region = "region_2"), list(base_region = "region_2"))

  old_sppps <- dplyr::rename(sppps, h = heading, p = sppp)
  old_weights <- dplyr::rename(sampledata_weights, h = heading, w = exp_weight)
  link <- function(data, ...) estim_index_link(data, old_weights, ...)
  expect_renamed(
    link, old_sppps,
    list(product_heading = "h", sPPP = "p", weights = "w"),
    list(heading = "h", sppp = "p", exp_weight = "w")
  )
})

test_that("index functions accept old argument names", {
  old_data <- dplyr::rename(index_data, h = heading, p = sppp, w = exp_weight)
  for (fun in c("index_laspeyres", "index_paasche", "index_fisher", "index_geks", "valid_pls")) {
    expect_renamed(
      fun, old_data,
      list(product = "h", ppp_bh = "p", exp_wght = "w"),
      list(heading = "h", sppp = "p", exp_weight = "w")
    )
  }
})

test_that("validation functions accept old argument names", {
  quotes <- dplyr::group_by(dplyr::rename(prices, p = price), product)
  expect_renamed("valid_pot", quotes, list(price_quote = "p"), list(price = "p"))
  expect_renamed("valid_apt", quotes, list(price_quote = "p"), list(price = "p"))
  expect_renamed("valid_est", sampledata_weights, list(shares = "exp_weight"), list(exp_weight = "exp_weight"))

  averages <- dplyr::mutate(prices, year = 1, average_price = price, id = paste(heading, product))
  expect_renamed("valid_ratio_ppp", averages, list(product_code = "id"), list(product = "id"))
  expect_renamed(
    "valid_dikhanov", dplyr::rename(prices, h = heading),
    list(product_heading = "h", product_heading_comparison = "heading_1"),
    list(heading = "h", select_headings = "heading_1")
  )

  gaps <- dplyr::left_join(prices, sampledata_weights, by = c("heading", "region"))
  gaps$price[c(1, 7, 20)] <- NA
  gaps <- dplyr::left_join(gaps, suppressMessages(estim_cpd(gaps)), by = "region")
  gaps <- dplyr::rename(gaps, i = product, l = sppp)
  expect_renamed(
    "valid_gpc", gaps,
    list(item = "i", price_level = "l", sensitivity_weights = "exp_weight", gpc_weight = "exp_weight"),
    list(product = "i", sppp = "l", weights_sensitivity = "exp_weight", weights_gpc = "exp_weight")
  )
  seeded_test <- function(...) {
    set.seed(1)
    valid_gpt(..., n_iteration = 20)
  }
  expect_renamed(
    seeded_test, gaps,
    list(item = "i", price_level = "l", sensitivity_weights = "exp_weight", gpc_weight = "exp_weight"),
    list(product = "i", sppp = "l", weights_sensitivity = "exp_weight", weights_gpc = "exp_weight")
  )
})

test_that("valid_outlier_plot accepts the old argument name", {
  rlang::local_options(lifecycle_verbosity = "quiet")
  old <- valid_outlier_plot(dplyr::rename(sppps, p = sppp), sPPPs = "p")
  expect_equal(old$data$outlier, valid_outlier_plot(sppps)$data$outlier)
})

test_that("a column with the name of an argument is not confused with the selected column", {
  # Second set of sPPPs and weights in the columns with the default names
  data <- dplyr::mutate(index_data, sppp_2 = sppp^2, weight_2 = 1 / 5)
  renamed <- dplyr::transmute(data, region, heading, sppp = sppp_2, exp_weight = weight_2)
  expect_equal(index_geks(data, sppp = "sppp_2", exp_weight = "weight_2"), index_geks(renamed))
  # The selected column has the name of an output column
  averages <- dplyr::rename(prices, average_price = price)
  expect_equal(valid_apt(averages, price = "average_price"), valid_apt(prices))
})
