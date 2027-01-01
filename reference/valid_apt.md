# Average Price Table

Summarises prices by group and flags groups with an unusually wide price
range.

## Usage

``` r
valid_apt(data, price = "price", price_quote = deprecated())
```

## Arguments

- data:

  A data frame, tibble or database table with one row per price quote,
  typically grouped by product.

- price:

  Name of the column with the item-level price quotes, as a string. The
  prices should be reference quantity prices; see *Details*.

- price_quote:

  **\[deprecated\]** Use `price`.

## Value

A tibble with one row per group, the grouping columns, and

- `n_obs`: number of price quotes that are not missing;

- `average_price`, `max_price`, `min_price` and `sd_price` (standard
  deviation);

- `max_min_ratio` and `variation` (coefficient of variation): the test
  statistics;

- `max_min_ratio_flag` and `variation_flag`: `TRUE` if the group fails
  the test.

## Details

The statistics are calculated for each group of `data`. Group the data
by product (and region) with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first. See Tables 9.2a and 9.2b in World Bank (2013) , and also Biggeri
and Rao (2021) and European Union/OECD (2024) .

**Reference quantity price:** The observed price, scaled to the quantity
that *should* be surveyed: \\Reference~quantity~price =
\frac{Observed~price}{Observed~quantity} \times Reference~quantity\\ The
observed quantity and the reference quantity must have the same
measurement unit.

**Max-min ratio test:** The ratio between the highest and lowest
observed price of product \\j\\. Products with a ratio above 2 are
flagged: \\max-min~ratio = max(p_j)/min(p_j)\\

**Coefficient-of-variation test:** The standard deviation
\\\sigma\_{p_j}\\ of the prices of product \\j\\, divided by the average
price of the product, \\\mu\_{p_j}\\. Products with a coefficient of
variation above 0.2 (20 percent) are flagged: \\coefficient~of~variation
= \sigma\_{p_j} / \mu\_{p_j}\\

**Other uses:** `valid_apt()` can also check household expenditure
shares or the sPPPs estimated with
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
for outliers. In these cases, the argument `price` takes the name of the
column with the expenditure shares or the sPPPs.

## References

Biggeri L, Rao DSP (2021). “A Guide to the Compilation of Subnational
Purchasing Power Parities (PPPs).” World Bank, International Comparison
Program.
<https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf>.  
  
European Union/OECD (2024). *Eurostat-OECD Methodological Manual on
Purchasing Power Parities (2023 Edition)*. OECD Publishing, Paris.
[doi:10.2785/384854](https://doi.org/10.2785/384854) .  
  
World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## See also

[`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
for tests of individual price quotes

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)
uk_cpi |>
  group_by(region, product) |>
  valid_apt()
#> # A tibble: 684 × 11
#> # Groups:   region [12]
#>    region product n_obs average_price max_price min_price sd_price max_min_ratio
#>    <chr>    <dbl> <dbl>         <dbl>     <dbl>     <dbl>    <dbl>         <dbl>
#>  1 East …  210106    37         1.23       2.4       0.8    0.386           3   
#>  2 East …  210111    38         1.53       2.65      0.75   0.392           3.53
#>  3 East …  210113    36         1.47       2.65      0.75   0.376           3.53
#>  4 East …  210201    43         0.839      1         0.58   0.0995          1.72
#>  5 East …  210204    50         1.11       2         0.75   0.366           2.67
#>  6 East …  211501    34         9.76      14.3       6.37   2.32            2.24
#>  7 East …  211509    31        10.00      12.3       6.37   2.04            1.93
#>  8 East …  211510    37        21.0       33        10.2    4.79            3.22
#>  9 East …  211604    43         3.85       6.3       2.5    1.11            2.52
#> 10 East …  211709    62         1.66       2.6       1.45   0.278           1.79
#> # ℹ 674 more rows
#> # ℹ 3 more variables: variation <dbl>, max_min_ratio_flag <lgl>,
#> #   variation_flag <lgl>
```
