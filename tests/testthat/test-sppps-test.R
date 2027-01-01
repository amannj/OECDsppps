# The complete workflow: from price quotes to index numbers

basic_headings <- sampledata_prices |>
  dplyr::group_by(heading) |>
  dplyr::group_modify(~ estim_cpd(.x)) |>
  dplyr::ungroup()

index_data <- estim_index_link(basic_headings, sampledata_weights)

test_that("the workflow returns one transitive GEKS index per pair of regions", {
  geks <- index_geks(index_data)
  expect_equal(nrow(geks), 25)
  expect_false(anyNA(geks$geks_index))

  geks_matrix <- xtabs(geks_index ~ base_region + region, geks)
  expect_equal(unname(diag(geks_matrix)), rep(1, 5))
  expect_equal(
    geks_matrix[["region_1", "region_2"]] * geks_matrix[["region_2", "region_3"]],
    geks_matrix[["region_1", "region_3"]]
  )
})

test_that("missing sPPPs are imputed with a warning", {
  incomplete <- basic_headings[-1, ]
  expect_warning(
    completed <- estim_index_link(
      incomplete,
      sampledata_weights,
      complete_sppp = 1
    ),
    "imputed"
  )
  expect_equal(nrow(completed), 25)
  expect_equal(sum(completed$sppp == 1), 1)
})

test_that("weights of the example data add up to 1 in each region", {
  expect_equal(
    as.vector(tapply(uk_hhe$expenditure_share, uk_hhe$region, sum)),
    rep(1, 12)
  )
  expect_setequal(uk_hhe$region, uk_cpi$region)
})
