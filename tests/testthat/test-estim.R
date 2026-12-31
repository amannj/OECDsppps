prices <- tibble::tibble(
  region = factor(rep(c("A", "B", "C"), each = 3)),
  product = factor(rep(1:3, 3)),
  price = c(10, 20, 30, 11, 23, 33, 9, 19, 31)
)

# Validate `estim_cpd` ---------------
test_that("estim_cpd: complete data returns relative geometric means", {
  means <- exp(tapply(log(prices$price), prices$region, mean))
  expected <- as.vector(means / exp(mean(log(means))))
  expect_equal(unname(estim_cpd(prices)$sppp), expected)
})

test_that("estim_cpd: `base_region` sets the base region to 1", {
  average <- estim_cpd(prices)$sppp
  base_b <- estim_cpd(prices, base_region = "B")
  expect_equal(base_b$region, c("A", "B", "C"))
  expect_equal(unname(base_b$sppp), unname(average / average[2]))
  expect_error(estim_cpd(prices, base_region = "Z"), "base_region")
})

test_that("estim_cpd: accepts any column name", {
  renamed <- dplyr::rename(prices, `My region` = region, `Product code` = product, `Price quote` = price)
  out <- estim_cpd(renamed,
    region = "My region", product = "Product code", price = "Price quote", output = "Full"
  )
  expected <- estim_cpd(prices, output = "Full")
  expect_equal(out$regression, expected$regression)
  expect_equal(out$residuals$.resid, expected$residuals$.resid)
  expect_equal(names(out$residuals)[1], "My region")
})

test_that("estim_cpd: regions without prices are left out of the average", {
  no_c <- dplyr::mutate(prices, price = ifelse(region == "C", NA, price))
  expect_no_warning(out <- estim_cpd(no_c))
  expect_equal(out$region, c("A", "B"))
  expect_equal(prod(out$sppp), 1)
})

test_that("estim_cpd: `weights_cpd` works with duplicates", {
  weighted <- dplyr::mutate(prices, w = rep(1:3, 3))
  duplicates <- dplyr::bind_rows(weighted, weighted)
  expect_equal(
    suppressMessages(estim_cpd(duplicates, weights_cpd = "w")),
    estim_cpd(weighted, weights_cpd = "w")
  )
  duplicates$w[1] <- 10
  expect_error(suppressMessages(estim_cpd(duplicates, weights_cpd = "w")), "weights_cpd")
})

test_that("estim_cpd: wrong input returns a clear error", {
  expect_error(estim_cpd(prices, price = "nope"), "nope")
  expect_error(estim_cpd(prices, output = "full"), "output")
  expect_error(estim_cpd(dplyr::mutate(prices, price = 0)), "zero or negative")
  expect_error(estim_cpd(dplyr::filter(prices, region == "A")), "two regions")
})

test_that("estim_cpd: `base_region = 'national'` refers to pooled average prices", {
  # Complete data: geometric mean of the prices relative to the national average
  national <- ave(prices$price, prices$product)
  expected <- as.vector(tapply(prices$price / national, prices$region, function(x) exp(mean(log(x)))))
  expect_equal(unname(estim_cpd(prices, base_region = "national")$sppp), expected)

  # More price quotes for region A: only count with `weights = "raw"`
  quotes <- dplyr::bind_rows(prices, dplyr::filter(prices, region == "A"))
  out <- suppressMessages(estim_cpd(quotes, base_region = "national"))
  expect_equal(unname(out$sppp), expected)

  national <- tapply(quotes$price, quotes$product, mean)[as.character(prices$product)]
  expected_raw <- as.vector(tapply(prices$price / national, prices$region, function(x) exp(mean(log(x)))))
  out <- suppressMessages(estim_cpd(quotes, weights = "raw", base_region = "national"))
  expect_equal(unname(out$sppp), expected_raw)
})

test_that("estim_cpd: `base_region = 'national'` keeps relative price levels and residuals", {
  gaps <- prices[-c(2, 9), ]
  average <- estim_cpd(gaps, output = "Full")
  national <- estim_cpd(gaps, base_region = "national", output = "Full")
  ratio <- national$regression$sppp / average$regression$sppp
  expect_equal(ratio[!is.na(ratio)], rep(ratio[[1]], 3), ignore_attr = TRUE)
  expect_equal(national$residuals$.resid, average$residuals$.resid)
  estimates <- national$regression[1:3, ]
  expect_equal(unname(exp(estimates$estimate)), unname(estimates$sppp))
})

test_that("estim_cpd: `base_region = 'national'` works with one product and with `weights`", {
  one <- dplyr::filter(prices, product == 1)
  expect_equal(unname(estim_cpd(one, base_region = "national")$sppp), one$price / mean(one$price))
  # Weighted average within regions, then average over regions
  quotes <- dplyr::bind_rows(dplyr::mutate(one, w = 1), dplyr::mutate(one, price = 2 * price, w = 3))
  out <- suppressMessages(estim_cpd(quotes, weights = "w", base_region = "national"))
  expect_equal(unname(out$sppp), one$price / mean(one$price))
})

# Validate `estim_index_link` ---------------
sppps <- tibble::tibble(
  heading = c("h1", "h1", "h2"),
  region = c("A", "B", "A"),
  sppp = c(0.9, 1.1, 0.8)
)
weights <- tibble::tibble(
  heading = c("h1", "h1", "h2", "h2"),
  region = c("A", "B", "A", "B"),
  exp_weight = 0.5
)

test_that("estim_index_link: default arguments work", {
  out <- estim_index_link(sppps, weights)
  expect_named(out, c("heading", "region", "sppp", "exp_weight"))
  expect_equal(sum(is.na(out$sppp)), 1)
})

test_that("estim_index_link: imputes missing sPPPs with one warning and no printed output", {
  expect_silent(
    suppressWarnings(out <- estim_index_link(sppps, weights, complete_sppp = 1))
  )
  expect_equal(out$sppp[out$heading == "h2" & out$region == "B"], 1)
  expect_warning(
    estim_index_link(sppps, weights, complete_sppp = 1, complete_sppp_message = "full"), "B/h2"
  )
})
