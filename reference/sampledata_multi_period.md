# Sample Price Quotes and Expenditure Shares for Two Periods

Synthetic price quotes and expenditure shares for 2 periods, 5 regions,
5 product groups, and 5 generic products, created with the function
`rdata()` of the package pricelevels; see Weinand (2025) .

## Usage

``` r
sampledata_multi_period
```

## Format

### `sampledata_multi_period`

A data frame with 250 rows and 8 columns:

- period:

  Period

- heading:

  Basic heading, typically a code of COICOP or a related classification

- region:

  Region

- product:

  Generic product for which prices are surveyed

- price:

  Price quote

- quantity:

  Quantity of the product

- sale:

  Sales flag; missing in the second period

- exp_weight:

  Expenditure share of the basic heading in the region

## Source

R package [pricelevels: Spatial Price Level
Comparisons](https://CRAN.R-project.org/package=pricelevels)

## References

Weinand S (2025). *pricelevels: Spatial Price Level Comparisons*.
[doi:10.32614/CRAN.package.pricelevels](https://doi.org/10.32614/CRAN.package.pricelevels)
. <https://CRAN.R-project.org/package=pricelevels>.

## Examples

``` r
sampledata_multi_period |> dim()
#> [1] 250   8
sampledata_multi_period |> names()
#> [1] "period"     "heading"    "region"     "product"    "price"     
#> [6] "quantity"   "sale"       "exp_weight"
sampledata_multi_period |> head()
#> # A tibble: 6 × 8
#>   period   heading   region   product price quantity sale  exp_weight
#>   <chr>    <fct>     <fct>    <fct>   <dbl>    <dbl> <lgl>      <dbl>
#> 1 period_1 heading_1 region_1 item_01 35.6      3317 FALSE     0.0738
#> 2 period_1 heading_1 region_2 item_01 11.6      6849 FALSE     0.0687
#> 3 period_1 heading_1 region_3 item_01  6.28    25953 FALSE     0.0687
#> 4 period_1 heading_1 region_4 item_01 18.0      2765 FALSE     0.0631
#> 5 period_1 heading_1 region_5 item_01 13.9      5989 FALSE     0.0673
#> 6 period_1 heading_1 region_1 item_02 18.4      6417 FALSE     0.0738
```
