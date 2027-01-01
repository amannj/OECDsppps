# UK Regional Household Expenditure Shares

Shares of 58 expenditure categories in the total household final
consumption expenditure of 12 regions in 2023, calculated from data
published by the United Kingdom Office for National Statistics (ONS).

## Usage

``` r
uk_hhe
```

## Format

### `uk_hhe`

A data frame with 696 rows and 4 columns:

- year:

  Year

- region:

  Region, with the same names as in
  [uk_cpi](https://amannj.github.io/OECDsppps/reference/uk_cpi.md)

- coicop:

  COICOP code: 4-digit where published, otherwise 3-digit

- expenditure_share:

  Share of the category in the total expenditure of the region; adds up
  to 1 in each region

## Source

[ONS Regional household final consumption
expenditure](https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions),
Table 2, 2009 to 2023 edition

## Details

The ONS publishes most categories at the 3-digit level of COICOP (for
example `02.1`), and only some at the 4-digit level (for example
`01.1.1`). `uk_hhe` contains the most detailed category available, so
that each pound is counted once. Package holidays (`09.6`) are left out
because the ONS reports no expenditure for them.

The shares are based on the national concept: they cover the spending of
the residents of a region, wherever they spend it.

## See also

[`vignette("UK-example", package = "OECDsppps")`](https://amannj.github.io/OECDsppps/articles/UK-example.md)
for a complete example.

## Examples

``` r
uk_hhe |> dim()
#> [1] 696   4
uk_hhe |> dplyr::distinct(coicop)
#> # A tibble: 58 × 1
#>    coicop
#>    <chr> 
#>  1 01.1.1
#>  2 01.1.2
#>  3 01.1.3
#>  4 01.1.4
#>  5 01.1.5
#>  6 01.1.6
#>  7 01.1.7
#>  8 01.1.8
#>  9 01.1.9
#> 10 01.2  
#> # ℹ 48 more rows
uk_hhe |> names()
#> [1] "year"              "region"            "coicop"           
#> [4] "expenditure_share"
```
