# Validate `valid_pot` ---------------
test_that("valid_pot: identical prices are not flagged", {
  out <- tibble::tibble(
    product = rep(c("a", "b"), each = 3),
    price = c(2, 2, 2, 1, 2, 3)
  ) |>
    dplyr::group_by(product) |>
    valid_pot()
  expect_equal(out$t_test, c(0, 0, 0, -1, 0, 1))
  expect_false(any(out$t_test_flag))
})

test_that("valid_pot: outliers are still flagged", {
  out <- valid_pot(tibble::tibble(price = c(rep(1, 9), 10)))
  expect_equal(which(out$t_test_flag), 10L)
})

# Validate `valid_ratio_ppp` ---------------
test_that("valid_ratio_ppp: years are calculated separately", {
  prices <- tibble::tibble(
    year = 2020,
    product = rep(1:3, each = 3),
    region = rep(c("A", "B", "C"), 3),
    average_price = c(10, 12, 9, 20, 25, 19, 5, 6, 5.5)
  )
  prices_2021 <- dplyr::mutate(prices,
    year = 2021,
    average_price = 2 * average_price
  )
  single <- valid_ratio_ppp(prices)
  both <- valid_ratio_ppp(dplyr::bind_rows(prices, prices_2021))

  expect_equal(dplyr::filter(both, year == 2020), single)
  expect_equal(
    dplyr::select(dplyr::filter(both, year == 2021), -year),
    dplyr::select(single, -year)
  )
})

test_that("valid_ratio_ppp: missing prices do not distort the ratios", {
  # Prices follow the price levels of the regions exactly, so that all ratios are 100
  prices <- tidyr::expand_grid(region = c("A", "B", "C"), product = 1:3) |>
    dplyr::mutate(
      year = 2020,
      average_price = c(10, 20, 5)[product] * c(A = 1, B = 1.2, C = 0.9)[region]
    )
  ratios <- function(data) {
    out <- valid_ratio_ppp(data)
    unlist(out[out$product %in% 1:3, c("A", "B", "C")])
  }
  expect_equal(unname(ratios(prices)), rep(100, 9))

  # The first region has no price for the first product
  without_row <- ratios(prices[-1, ])
  expect_equal(sum(is.na(without_row)), 1)
  expect_equal(unname(without_row[!is.na(without_row)]), rep(100, 8))

  # The same with a missing value
  prices$average_price[1] <- NA
  expect_equal(ratios(prices), without_row)
})

# Validate `valid_dikhanov` ---------------
test_that("valid_dikhanov: tables are named after their own heading", {
  capture.output({
    all_headings <- valid_dikhanov(sampledata_prices)
    selected <- valid_dikhanov(sampledata_prices,
      select_headings = c("heading_3", "heading_1")
    )
  })
  expect_setequal(names(selected), c("heading_1", "heading_3"))
  expect_equal(selected[["heading_1"]], all_headings[["heading_1"]])
  expect_equal(selected[["heading_3"]], all_headings[["heading_3"]])
})

test_that("valid_dikhanov: overall standard deviation uses the residuals only", {
  heading_1 <- dplyr::filter(sampledata_prices, heading == "heading_1")
  capture.output(
    out <- valid_dikhanov(heading_1)[["heading_1"]]
  )
  residuals <- estim_cpd(heading_1, output = "Full")$residuals$.resid
  expect_equal(out$sd_product[which(out$variable == "sd_region")], stats::sd(residuals))
})

test_that("valid_dikhanov: accepts missing prices, duplicates and other column names", {
  prices <- dplyr::filter(sampledata_prices, heading == "heading_1")
  prices$price[3] <- NA
  prices <- dplyr::rename(dplyr::bind_rows(prices, prices[1:5, ]), geo = region, item = product)
  out <- suppressMessages(
    valid_dikhanov(prices, region = "geo", product = "item")
  )
  expect_named(out, "heading_1")
  n_items <- out[["heading_1"]][which(out[["heading_1"]]$variable == "n_products"), ]
  expect_equal(sum(n_items[paste0("region_", 1:5)]), 24)
})

# Validate `valid_pot` and `valid_apt`: missing prices ---------------
test_that("valid_pot and valid_apt: missing prices do not affect the other prices", {
  prices <- tibble::tibble(price = c(1, 2, 3, NA))
  pot <- valid_pot(prices)
  expect_equal(pot$t_test, c(-1, 0, 1, NA))
  apt <- valid_apt(prices)
  expect_equal(apt$n_obs, 3)
  expect_equal(apt$average_price, 2)
})

test_that("valid_pot: `rta` sets the lower and upper limit", {
  prices <- tibble::tibble(price = c(1, 1, 1, 1.6))
  flag <- "ratio_test_flag"
  expect_false(any(valid_pot(prices, rta = 0.5)[[flag]]))
  expect_equal(which(valid_pot(prices, rta = 0.7)[[flag]]), 4L)
})

# Validate `valid_outlier_plot` ---------------
test_that("valid_outlier_plot: legend shows the selected cutoffs", {
  p <- valid_outlier_plot(tibble::tibble(sppp = c(0.8, 1, 1.2)), outlier_cutoffs = c(1.1, 0.9))
  labels <- unname(p$scales$get_scales("fill")$labels)
  expect_equal(labels, c("Within 0.9-1.1", "Outside 0.9-1.1"))
})

# Validate `valid_ratio_xr` ---------------
test_that("valid_ratio_xr: ratios are relative to the geometric mean in one currency", {
  prices <- tibble::tibble(
    average_price = c(1, 40, 2),
    exchange_rate = c(1, 0.1, 0.5)
  )
  out <- valid_ratio_xr(prices)
  # Prices in one currency: 1, 4 and 1; geometric mean: 4^(1/3)
  expect_equal(out$xr_ratio, c(1, 4, 1) / 4^(1 / 3) * 100)
})

# Validate `valid_est` ---------------
test_that("valid_est: ratios and flags", {
  weights <- tibble::tibble(
    heading = rep(c("a", "b", "c"), each = 3),
    exp_weight = c(0.1, 0.2, 0.3, 0.01, 0.01, 0.3, 0, 0.1, 0.1)
  )
  out <- weights |>
    dplyr::group_by(heading) |>
    valid_est()
  expect_equal(out$max_median_ratio, c(1.5, 30, 1))
  expect_equal(out$median_min_ratio, c(2, 1, NA))
  expect_equal(out$max_median_ratio_flag, c(FALSE, TRUE, FALSE))
  expect_equal(out$median_min_ratio_flag, c(FALSE, FALSE, NA))
})

# Validate `valid_pls` ---------------
test_that("valid_pls: ratio of the larger to the smaller index", {
  sppps <- tibble::tibble(
    region = rep(c("A", "B"), each = 2),
    heading = rep(c("x", "y"), 2),
    sppp = c(1, 1, 1, 2),
    exp_weight = c(0.5, 0.5, 0.2, 0.8)
  )
  out <- valid_pls(sppps)
  # A to B: Laspeyres 0.5 * 1 + 0.5 * 2, Paasche 1 / (0.2 / 1 + 0.8 / 2)
  a_to_b <- dplyr::filter(out, base_region == "A", region == "B")
  expect_equal(a_to_b$paasche_laspeyres_spread, (1 / 0.6) / 1.5)
  same_region <- dplyr::filter(out, base_region == region)
  expect_equal(same_region$paasche_laspeyres_spread, c(1, 1))
})

# Column names ---------------
test_that("validation functions name the columns that are not found", {
  prices <- tibble::tibble(x = 1:3)
  expect_error(valid_pot(prices), "`price`")
  expect_error(valid_apt(prices), "`price`")
  expect_error(valid_ratio_xr(prices), "`exchange_rate`")
  expect_error(valid_ratio_ppp(prices), "`product`")
  expect_error(valid_est(prices), "`exp_weight`")
  expect_error(valid_outlier_plot(prices), "`sppp`")
  expect_error(valid_pls(prices), "`sppp`")
  expect_error(estim_index_link(sampledata_prices, sampledata_weights), "`sppp`")
})
