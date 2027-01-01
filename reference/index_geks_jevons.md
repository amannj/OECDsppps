# GEKS-Jevons Price Index

Calculates the GEKS-Jevons index for all pairs of regions. The index is
based on item-level prices and does not need expenditure weights.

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

  A data frame or tibble with one row per region and product.

- region:

  Name of the column that identifies the region, as a string.

- product:

  Name of the column that identifies the product, as a string.

- price:

  Name of the column with the average price of each region and product,
  as a string.

## Value

A tibble with one row for each pair of regions and the columns

- `base_region`: the base region \\j\\;

- `region`: the region \\k\\ that is compared with the base region;

- `geks_jevons_index`: the GEKS-Jevons index of `region` relative to
  `base_region`.

## Details

The Jevons index of two regions is the geometric average of the price
ratios of all products priced in both regions. The GEKS method then
combines the Jevons indices of all pairs of regions, so that direct and
indirect comparisons give the same result.

Each pair of regions needs at least one product priced in both regions;
otherwise, the function stops with an error.

See World Bank (2013) for more information.

## References

World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## See also

[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
for the GEKS index with expenditure weights

## Examples

``` r
prices <- data.frame(
  product = rep(c("item_1", "item_2", "item_3"), times = 4),
  region = rep(c("A", "B", "C", "D"), each = 3),
  price = c(5, 7, 3, 5, 8, NA, NA, 8, 6, 5, NA, 8)
)
index_geks_jevons(prices)
#> # A tibble: 16 × 3
#>    base_region region geks_jevons_index
#>    <chr>       <chr>              <dbl>
#>  1 A           A                  1    
#>  2 A           B                  1.30 
#>  3 A           C                  1.32 
#>  4 A           D                  1.55 
#>  5 B           A                  0.772
#>  6 B           B                  1    
#>  7 B           C                  1.01 
#>  8 B           D                  1.19 
#>  9 C           A                  0.760
#> 10 C           B                  0.985
#> 11 C           C                  1    
#> 12 C           D                  1.18 
#> 13 D           A                  0.646
#> 14 D           B                  0.837
#> 15 D           C                  0.849
#> 16 D           D                  1    
```
