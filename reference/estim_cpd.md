# Estimate Subnational PPPs with the CPD Method

Estimates subnational Purchasing Power Parities (sPPPs) from item-level
prices with the Country-Product-Dummy (CPD) regression.

## Usage

``` r
estim_cpd(
  data,
  region = "region",
  product = "product",
  price = "price",
  weights = NULL,
  weights_cpd = NULL,
  base_region = NULL,
  output = "sPPP",
  base.region = deprecated()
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

- weights:

  Controls how duplicate region-product pairs are aggregated:

  - `NULL` (default): the unweighted mean of the price quotes is used.

  - Name of a column with weights, as a string: the weighted mean of the
    price quotes is used; see
    [`stats::weighted.mean()`](https://rdrr.io/r/stats/weighted.mean.html).

  - `"raw"`: the price quotes are not aggregated.

- weights_cpd:

  Name of a column with weights for the CPD regression, as a string.
  With `NULL` (default), the model is estimated with ordinary least
  squares. Otherwise, weighted least squares is used, with weights \\w\\
  provided by `weights_cpd`, to minimise \\\sum(w \times e^2)\\; see
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html).

- base_region:

  The price level to which the sPPPs refer:

  - `NULL` (default): the unweighted average of the regions with
    observed prices.

  - Name of a region, as a string: this region has a value of 1.

  - `"national"`: the national price level, that is, the average price
    of each product, pooled over all regions in `data`; see *Details*.
    If a region is itself called "national", this region is used as the
    base region.

- output:

  Either `"sPPP"` (default), which returns the sPPPs, or `"Full"`, which
  also returns the regression output and the residuals.

- base.region:

  **\[deprecated\]** Use `base_region`.

## Value

With `output = "sPPP"`, a tibble with one row per region and the columns
`region` and `sppp`.

With `output = "Full"`, a list with two tibbles:

- `regression`: `region`, `sppp`, the regression coefficients
  (`estimate`, `std.error`, `statistic`, `p.value`), the number of
  products (`n_products`), and one additional row with the summary
  statistics of the model. For the region that is not estimated
  directly, only the sPPP is available and all coefficients are `NA`.
  For all other regions, `sppp = exp(estimate)`.

- `residuals`: the region, fitted values (`.fitted`), residuals
  (`.resid`) and standardised residuals (`.std.resid`) of each
  observation.

## Details

The CPD method (Summers 1973) is a regression-based approach for
estimating price parities; see World Bank (2013) for more information.
It is a fixed-effects model, in which the region effects yield estimates
of sPPPs, while the commodity-specific effects capture the average price
of each product across regions. All explanatory variables are dummy
indicators for each region and commodity:

\\ln p\_{ij} = \alpha_1 D_1 + ... + \alpha_j D_j + ... +\alpha_R D_R +
\\ \eta_1 \mathcal{D}\_1 + ... + \eta_i \mathcal{D}\_i + ... + \eta_N
\mathcal{D}\_N + \varepsilon\_{ij}\\

where \\\alpha_j\\ is the (log) price level of region \\j\\ relative to
all other regions in the comparison. The sPPP of region \\j\\ is
\\\hat{PPP}\_j = exp(\hat{\alpha}\_j)\\. It can also be expressed
relative to a base region or to the national price level; see argument
`base_region`.

With `base_region = "national"`, each price is divided by the national
average price of the product before the model is estimated. The national
average price is the mean of the prices used in the regression, pooled
over regions. By default, these are the average prices of each
region-product pair, so that every region with an observed price counts
equally. With `weights = "raw"`, every price quote counts equally, so
that regions with more price quotes have a larger influence on the
national price level.

The choice of `base_region` rescales all sPPPs by the same factor and
does not change the relative price levels between regions.

## References

Summers R (1973). “International Price Comparisons Based upon Incomplete
Data.” *Review of Income and Wealth*, **19**(1), 1–16.
[doi:10.1111/j.1475-4991.1973.tb00870.x](https://doi.org/10.1111/j.1475-4991.1973.tb00870.x)
.  
  
World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## See also

[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
for the next step of the calculation

## Examples

``` r
prices <- data.frame(
  region = factor(c("A", "B", "A", "B")),
  product = factor(c("rice", "rice", "milk", "milk")),
  price = c(25, 28, 23, 26)
)

estim_cpd(prices)
#> # A tibble: 2 × 2
#>   region  sppp
#>   <chr>  <dbl>
#> 1 A      0.943
#> 2 B      1.06 

# Relative to region A
estim_cpd(prices, base_region = "A")
#> # A tibble: 2 × 2
#>   region  sppp
#>   <chr>  <dbl>
#> 1 A       1   
#> 2 B       1.13

# Regression output and residuals
estim_cpd(prices, output = "Full")
#> $regression
#> # A tibble: 3 × 12
#>   region       sppp estimate std.error statistic p.value r.squared adj.r.squared
#>   <chr>       <dbl>    <dbl>     <dbl>     <dbl>   <dbl>     <dbl>         <dbl>
#> 1 A           0.943  -0.0590   0.00232     -25.4  0.0250    NA            NA    
#> 2 B           1.06   NA       NA            NA   NA         NA            NA    
#> 3 Aggregate… NA      NA       NA            NA   NA          1.000         1.000
#> # ℹ 4 more variables: sigma <dbl>, df <dbl>, df.residual <int>,
#> #   n_products <dbl>
#> 
#> $residuals
#> # A tibble: 4 × 4
#>   region .fitted   .resid .std.resid
#>   <fct>    <dbl>    <dbl>      <dbl>
#> 1 A         3.22  0.00232          1
#> 2 B         3.33 -0.00232         -1
#> 3 A         3.14 -0.00232         -1
#> 4 B         3.26  0.00232          1
#> 
```
