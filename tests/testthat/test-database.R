# Two price quotes per region-product pair, two headings
set.seed(1)
quotes <- expand.grid(
  quote = 1:2, region = c("A", "B", "C"), product = 1:6, stringsAsFactors = FALSE
)
quotes$price <- exp(rnorm(nrow(quotes), quotes$product / 2, 0.3))
quotes$quantity <- sample(1:20, nrow(quotes), replace = TRUE)
quotes$product_weight <- as.numeric(quotes$product)
quotes$heading <- ifelse(quotes$product <= 3, "H1", "H2")

local_table <- function(data, env = parent.frame()) {
  skip_if_not_installed("DBI")
  skip_if_not_installed("dbplyr")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb())
  # Close the connection at the end of the test
  do.call(
    on.exit,
    list(bquote(DBI::dbDisconnect(.(con), shutdown = TRUE)), add = TRUE),
    envir = env
  )
  DBI::dbWriteTable(con, "quotes", data)
  dplyr::tbl(con, "quotes")
}

# Validate functions with database tables ---------------
test_that("estim_cpd: database tables give the same results as data in memory", {
  db <- local_table(quotes)
  expect_equal(suppressMessages(estim_cpd(db)), suppressMessages(estim_cpd(quotes)))
  arguments <- list(
    list(weights = "quantity"),
    list(weights = "raw"),
    list(weights_cpd = "product_weight"),
    list(weights = "quantity", weights_cpd = "product_weight", base_region = "B"),
    list(base_region = "national")
  )
  for (args in arguments) {
    expect_equal(
      suppressMessages(do.call(estim_cpd, c(list(db), args))),
      suppressMessages(do.call(estim_cpd, c(list(quotes), args)))
    )
  }
})

test_that("estim_cpd: missing prices and weights in a database are treated as in memory", {
  gaps <- quotes
  gaps$price[c(1, 2, 9)] <- NA
  gaps$quantity[20] <- NA
  db <- local_table(gaps)
  expect_equal(suppressMessages(estim_cpd(db)), suppressMessages(estim_cpd(gaps)))
  expect_equal(
    suppressMessages(estim_cpd(db, weights = "quantity")),
    suppressMessages(estim_cpd(gaps, weights = "quantity"))
  )
})

test_that("estim_cpd: database tables return the same errors and messages", {
  db <- local_table(quotes)
  expect_error(estim_cpd(db, price = "x"), "`x`")
  expect_error(estim_cpd(db, price = "heading"), "must be numeric")
  expect_error(estim_cpd(db, weights_cpd = "quantity"), "differs within duplicate")
  expect_error(suppressMessages(estim_cpd(db, base_region = "Z")), "base_region")
  expect_error(estim_cpd(dplyr::mutate(db, price = price - 100)), "zero or negative")
  expect_message(estim_cpd(db), "unweighted means")
  expect_message(estim_cpd(db, weights = "quantity"), "weighted means")
})

test_that("valid_dikhanov: database tables give the same tables", {
  db <- local_table(quotes)
  expect_equal(
    suppressMessages(valid_dikhanov(db)),
    suppressMessages(valid_dikhanov(quotes))
  )
  expect_named(
    suppressMessages(valid_dikhanov(db, select_headings = "H2")),
    "H2"
  )
})

test_that("valid_pot, valid_apt: database tables give the same results", {
  db <- local_table(quotes) |> dplyr::group_by(product)
  memory <- quotes |> dplyr::group_by(product)
  expect_equal(
    valid_pot(db, "price") |> dplyr::collect() |> dplyr::arrange(product, region, quote) |> as.data.frame(),
    valid_pot(memory, "price") |> dplyr::arrange(product, region, quote) |> as.data.frame()
  )
  expect_equal(
    suppressWarnings(valid_apt(db, "price") |> dplyr::collect()) |> dplyr::arrange(product) |> as.data.frame(),
    valid_apt(memory, "price") |> as.data.frame()
  )
})

test_that("functions that need data in memory return a clear error", {
  db <- local_table(quotes)
  expect_error(index_geks_jevons(db), "collect")
  expect_error(valid_outlier_plot(db, sppp = "price"), "collect")
  expect_error(valid_gpc(db, sppp = "price"), "collect")
})
