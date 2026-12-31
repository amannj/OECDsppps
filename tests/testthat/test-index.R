# Validate `index_laspeyres` ---------------
test_that("index_laspeyres: check matrix calculations", {
  lp <- tibble::tibble(
    region = c("region A", "region A", "region B", "region B"),
    heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
    sppp = c(0.5, 0.7, 0.6, 0.9),
    exp_weight = c(0.5, 0.5, 0.6, 0.4)
  ) |>
    index_laspeyres(
      region = "region",
      heading = "heading",
      sppp = "sppp",
      exp_weight = "exp_weight"
    ) |>
    dplyr::pull(laspeyres_index)
  expect_equal(round(lp, 4), c(1.00, 1.2429, 0.8111, 1.00))
})

# Validate `index_paasche` ---------------
test_that("index_paasche: check matrix calculations", {
  pp <- tibble::tibble(
    region = c("region A", "region A", "region B", "region B"),
    heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
    sppp = c(0.5, 0.7, 0.6, 0.9),
    exp_weight = c(0.5, 0.5, 0.6, 0.4)
  ) |>
    index_paasche(
      region = "region",
      heading = "heading",
      sppp = "sppp",
      exp_weight = "exp_weight"
    ) |>
    dplyr::pull(paasche_index)
  expect_equal(round(pp, 4), c(1.00, 1.2329, 0.8046, 1.00))
})


# Validate `index_fisher` ---------------
test_that("index_fisher: check matrix calculations", {
  fp <- tibble::tibble(
    region = c("region A", "region A", "region B", "region B"),
    heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
    sppp = c(0.5, 0.7, 0.6, 0.9),
    exp_weight = c(0.5, 0.5, 0.6, 0.4)
  ) |>
    index_fisher(
      region = "region",
      heading = "heading",
      sppp = "sppp",
      exp_weight = "exp_weight"
    ) |>
    dplyr::pull(fisher_index)
  expect_equal(round(fp, 4), c(1.00, 1.2379, 0.8078, 1.00))
})

# Validate `index_geks` ---------------
test_that("index_geks: check matrix calculations", {
  gp <- tibble::tibble(
    region = c("region A", "region A", "region B", "region B"),
    heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
    sppp = c(0.5, 0.7, 0.6, 0.9),
    exp_weight = c(0.5, 0.5, 0.6, 0.4)
  ) |>
    index_geks(
      region = "region",
      heading = "heading",
      sppp = "sppp",
      exp_weight = "exp_weight"
    ) |>
    dplyr::pull(geks_index)
  expect_equal(round(gp, 4), c(1.00, 1.2379, 0.8078, 1.00))
})

# Validate `index_geks_jevons` ---------------
test_that("index_geks_jevons: matches the direct calculation with missing prices", {
  gj <- tibble::tibble(
    region = rep(c("A", "B", "C"), 2),
    product = rep(c("product 1", "product 2"), each = 3),
    price = c(1, 2, NA, 1, 2, 4)
  ) |>
    index_geks_jevons()
  expect_equal(gj$geks_jevons_index, c(1, 2, 4, 1 / 2, 1, 2, 1 / 4, 1 / 2, 1))
})

test_that("index_geks_jevons: regions without common products return an error", {
  expect_error(
    tibble::tibble(
      region = c("A", "B", "B", "C"),
      product = c("product 1", "product 1", "product 2", "product 2"),
      price = c(1, 2, 1, 3)
    ) |>
      index_geks_jevons(),
    "No common products"
  )
})
