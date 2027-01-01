# Sample Expenditure Shares

Synthetic expenditure shares for 5 regions and 5 product groups, created
with the function `rdata()` of the package pricelevels; see Weinand
(2025) .

## Usage

``` r
sampledata_weights
```

## Format

### `sampledata_weights`

A data frame with 25 rows and 3 columns:

- heading:

  Basic heading, typically a code of COICOP or a related classification

- region:

  Region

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
sampledata_weights |> dim()
#> [1] 25  3
sampledata_weights |> names()
#> [1] "heading"    "region"     "exp_weight"
sampledata_weights |> head()
#> # A tibble: 6 × 3
#>   heading   region   exp_weight
#>   <fct>     <fct>         <dbl>
#> 1 heading_1 region_1     0.0738
#> 2 heading_1 region_2     0.0687
#> 3 heading_1 region_3     0.0687
#> 4 heading_1 region_4     0.0631
#> 5 heading_1 region_5     0.0673
#> 6 heading_2 region_1     0.0983
```
