# Prepare CPD Estimates for Index Calculation

Joins basic-heading sPPPs with expenditure weights and, if requested,
fills in missing sPPPs. The result can be used directly as input for the
index functions.

## Usage

``` r
estim_index_link(
  data_sppps,
  data_weights,
  heading = "heading",
  region = "region",
  sppp = "sppp",
  exp_weight = "exp_weight",
  complete_sppp = NA,
  complete_sppp_message = "short",
  product_heading = deprecated(),
  sPPP = deprecated(),
  weights = deprecated()
)
```

## Arguments

- data_sppps:

  A data frame or tibble with one row per region and basic heading,
  containing the sPPPs.

- data_weights:

  A data frame or tibble with one row per region and basic heading,
  containing the expenditure weights.

- heading:

  Name of the column that identifies the basic heading, as a string. The
  column must have the same name in `data_sppps` and `data_weights`.

- region:

  Name of the column that identifies the region, as a string. The column
  must have the same name in `data_sppps` and `data_weights`.

- sppp:

  Name of the column with the basic-heading sPPPs, as a string.

- exp_weight:

  Name of the column with the expenditure weights, as a string.

- complete_sppp:

  Value used to replace missing sPPPs. With `NA` (default), missing
  sPPPs are not replaced.

- complete_sppp_message:

  Either `"short"` (default), which warns that some sPPPs were imputed,
  or `"full"`, which also lists all imputed region/heading pairs.

- product_heading, sPPP, weights:

  **\[deprecated\]** Use `heading`, `sppp` and `exp_weight`.

## Value

A tibble with one row per region and basic heading and the columns
`heading` (basic heading), `region`, `sppp` (basic-heading sPPP) and
`exp_weight` (expenditure weight).

## Details

The index functions need an sPPP for each region and basic heading. An
sPPP can be missing because no prices were observed, or because a
product costs the same in all regions and is not part of the price data.
`complete_sppp` replaces all missing sPPPs with the same value.

Imputing 1 means that the price level of the region is assumed to be
equal to the reference price level of this basic heading. If the sPPPs
were estimated with the default options of
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md),
this is the average of the regions with observed prices. If prices are
missing although they differ between regions, the sPPPs of a similar
basic heading are a better replacement; add them to `data_sppps` first.

## See also

[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
for the previous step of the calculation;
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
for the next step

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)

# Estimate sPPPs for each basic heading
sppps <- sampledata_prices |>
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup()

# Add expenditure weights and calculate the GEKS index
estim_index_link(sppps, sampledata_weights) |>
  index_geks()
#> # A tibble: 25 × 3
#>    base_region region   geks_index
#>    <chr>       <chr>         <dbl>
#>  1 region_1    region_1      1    
#>  2 region_1    region_2      0.592
#>  3 region_1    region_3      0.792
#>  4 region_1    region_4      0.911
#>  5 region_1    region_5      0.412
#>  6 region_2    region_1      1.69 
#>  7 region_2    region_2      1    
#>  8 region_2    region_3      1.34 
#>  9 region_2    region_4      1.54 
#> 10 region_2    region_5      0.697
#> # ℹ 15 more rows

# Impute missing sPPPs with 1; this returns a warning
sppps |>
  filter(!(heading == "heading_1" & region == "region_1")) |>
  estim_index_link(sampledata_weights, complete_sppp = 1)
#> Warning: sPPP of 1 was imputed for some region/heading pairs. To see the full list, set `complete_sppp_message = "full"`.
#> # A tibble: 25 × 4
#>    heading   region    sppp exp_weight
#>    <fct>     <chr>    <dbl>      <dbl>
#>  1 heading_1 region_2 1.31      0.0687
#>  2 heading_1 region_3 1.01      0.0687
#>  3 heading_1 region_4 0.748     0.0631
#>  4 heading_1 region_5 0.951     0.0673
#>  5 heading_1 region_1 1         0.0738
#>  6 heading_2 region_2 0.923     0.0947
#>  7 heading_2 region_3 0.705     0.114 
#>  8 heading_2 region_4 0.918     0.0953
#>  9 heading_2 region_5 1.53      0.0925
#> 10 heading_2 region_1 1.10      0.0983
#> # ℹ 15 more rows
```
