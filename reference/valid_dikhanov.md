# Dikhanov Table

Calculates a Dikhanov table for each selected basic heading. The table
shows the sPPPs and the residuals of the CPD regression by region and
product.

## Usage

``` r
valid_dikhanov(
  data,
  region = "region",
  product = "product",
  price = "price",
  heading = "heading",
  select_headings = "all",
  product_heading = deprecated(),
  product_heading_comparison = deprecated()
)
```

## Arguments

- data:

  A data frame, tibble or database table with one row per price quote.
  For a database table, the average prices are calculated in the
  database, and only the averages are loaded; see the vignette on
  [DuckDB](https://amannj.github.io/OECDsppps/articles/DuckDB.html).

- region:

  Name of the column that identifies the region, as a string.

- product:

  Name of the column that identifies the product, as a string.

- price:

  Name of the column with the item-level price quotes, as a string.
  Prices must be positive; missing prices are removed.

- heading:

  Name of the column that identifies the basic heading of each price
  quote, as a string; for example, the 4-digit COICOP code.

- select_headings:

  Basic headings for which the tables are calculated, as a character
  vector; default is `"all"`.

- product_heading, product_heading_comparison:

  **\[deprecated\]** Use `heading` and `select_headings`.

## Value

A named list with one tibble for each basic heading. Each tibble
contains

- the rows `sppp` (estimated sPPP), `sd_region` (standard deviation of
  the residuals of the region) and `n_products` (number of products with
  a price), identified by the column `variable`;

- one row with the CPD residuals of each product, identified by the
  column `product`;

- one column for each region, and the columns `sd_product` (standard
  deviation of the residuals of the product) and `n_regions` (number of
  regions in which the product is priced).

## Details

Dikhanov tables help to compare sPPPs across basic headings. Some
variation across regions is expected: for example, alcoholic beverages
can be more expensive in region A than in region B. The residuals show
whether this variation reflects common price-level differences, or is
driven by single products.

The function returns one table for each basic heading. In World Bank
(2013) , a table for a single basic heading is called a *Quaranta
table*, and a Dikhanov table covers the products of many basic headings
in one regression. For such a table, set `heading` to a column with the
same value for all products; see *Examples*.

The function estimates the sPPPs with the default options of
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).
See World Bank (2013) and Biggeri and Rao (2021) .

## References

Biggeri L, Rao DSP (2021). “A Guide to the Compilation of Subnational
Purchasing Power Parities (PPPs).” World Bank, International Comparison
Program.
<https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf>.  
  
World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## Examples

``` r
# Two basic headings of the sample data
valid_dikhanov(sampledata_prices, select_headings = c("heading_1", "heading_3"))
#> $heading_1
#> # A tibble: 8 × 9
#>   variable   product region_1 region_2 region_3 region_4 region_5 sd_product
#>   <chr>      <fct>      <dbl>    <dbl>    <dbl>    <dbl>    <dbl>      <dbl>
#> 1 sppp       NA         1.07    1.31    1.01       0.748  0.951       NA    
#> 2 sd_region  NA         0.625   0.621   0.693      0.587  0.709        0.592
#> 3 n_products NA         5       5       5          5      5           NA    
#> 4 NA         item_01    0.830  -0.494  -0.845      0.502  0.00700      0.689
#> 5 NA         item_02   -0.122  -0.155  -0.251      0.729 -0.201        0.410
#> 6 NA         item_03   -0.221   0.0605  0.0301    -0.406  0.536        0.355
#> 7 NA         item_04    0.345  -0.447  -0.00409   -0.624  0.730        0.557
#> 8 NA         item_05   -0.831   1.04    1.07      -0.202 -1.07         1.01 
#> # ℹ 1 more variable: n_regions <dbl>
#> 
#> $heading_3
#> # A tibble: 8 × 9
#>   variable   product region_1 region_2 region_3 region_4 region_5 sd_product
#>   <chr>      <fct>      <dbl>    <dbl>    <dbl>    <dbl>    <dbl>      <dbl>
#> 1 sppp       NA         1.71     0.681    1.42     1.43     0.426     NA    
#> 2 sd_region  NA         0.789    0.924    0.488    1.12     0.668      0.754
#> 3 n_products NA         5        5        5        5        5         NA    
#> 4 NA         item_11   -0.812    0.520    0.204   -0.920    1.01       0.842
#> 5 NA         item_12    0.709    0.796   -0.194   -0.608   -0.703      0.714
#> 6 NA         item_13    0.248   -1.13     0.302    1.02    -0.448      0.818
#> 7 NA         item_14    0.719    0.687   -0.761   -0.892    0.248      0.779
#> 8 NA         item_15   -0.864   -0.876    0.449    1.40    -0.104      0.958
#> # ℹ 1 more variable: n_regions <dbl>
#> 

# One table for all basic headings together
sampledata_prices |>
  dplyr::mutate(all_headings = "Total") |>
  valid_dikhanov(heading = "all_headings")
#> $Total
#> # A tibble: 28 × 9
#>    variable   product region_1 region_2 region_3 region_4 region_5 sd_product
#>    <chr>      <fct>      <dbl>    <dbl>    <dbl>    <dbl>    <dbl>      <dbl>
#>  1 sppp       NA         1.20     1.00    0.960    1.14     0.764      NA    
#>  2 sd_region  NA         0.657    0.669   0.584    0.849    0.720       0.690
#>  3 n_products NA        25       25      25       25       25          NA    
#>  4 NA         item_01    0.716   -0.226  -0.799    0.0820   0.226       0.561
#>  5 NA         item_02   -0.236    0.113  -0.205    0.309    0.0185      0.227
#>  6 NA         item_03   -0.334    0.329   0.0761  -0.826    0.755       0.608
#>  7 NA         item_04    0.232   -0.179   0.0420  -1.04     0.950       0.721
#>  8 NA         item_05   -0.944    1.30    1.12    -0.622   -0.853       1.11 
#>  9 NA         item_06   -0.414    0.348   0.336   -0.100   -0.170       0.333
#> 10 NA         item_07    0.108   -0.481  -0.815   -0.126    1.31        0.814
#> # ℹ 18 more rows
#> # ℹ 1 more variable: n_regions <dbl>
#> 
```
