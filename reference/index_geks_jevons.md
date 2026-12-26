# The GEKS-Jevons index

`index_geks_jevons()` in OECDsppps calculates the matrix of GEKS-Jevons
indices. It returns a data frame containing the base region, region, and
the respective indices; see *Details* and World Bank (2013) , for more
information.

## Usage

``` r
index_geks_jevons(
  data,
  region = "region",
  product = "product",
  price = "price"
)
```

## Arguments

- data:

  A data frame or tibble containing at least three columns identifying
  region, product, and prices.

- region:

  Identifier for regions

- product:

  Product identifier

- price:

  Identifier for prices

## Details

The function returns a data frame containing the following variables:
'base_region', 'region', 'geks_jevons_index' (final indices).

## References

World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## Examples

``` r
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))
suppressPackageStartupMessages(library(tibble))
tibble(
  product = c("item_1", "item_2", "item_3"),
  region_1 = c(5, 7, 3),
  region_2 = c(5, 8, NA),
  region_3 = c(NA, 8, 6),
  region_4 = c(5, NA, 8)
) %>%
  pivot_longer(!product, names_to = "region", values_to = "price") %>%
  index_geks_jevons()
#> New names:
#> • `value` -> `value...1`
#> • `value` -> `value...2`
#> • `value` -> `value...3`
#> • `value` -> `value...4`
#> # A tibble: 16 × 3
#>    base_region region   geks_jevons_index
#>    <chr>       <chr>                <dbl>
#>  1 region_1    region_1             1    
#>  2 region_1    region_2             1.30 
#>  3 region_1    region_3             1.32 
#>  4 region_1    region_4             1.55 
#>  5 region_2    region_1             0.772
#>  6 region_2    region_2             1    
#>  7 region_2    region_3             1.01 
#>  8 region_2    region_4             1.19 
#>  9 region_3    region_1             0.760
#> 10 region_3    region_2             0.985
#> 11 region_3    region_3             1    
#> 12 region_3    region_4             1.18 
#> 13 region_4    region_1             0.646
#> 14 region_4    region_2             0.837
#> 15 region_4    region_3             0.849
#> 16 region_4    region_4             1    
```
