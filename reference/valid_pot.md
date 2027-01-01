# Price Observation Table

Flags individual price quotes that fail the ratio-to-average test or the
t-value test.

## Usage

``` r
valid_pot(
  data,
  price = "price",
  t_value = 2,
  rta = 0.5,
  price_quote = deprecated()
)
```

## Arguments

- data:

  A data frame, tibble or database table with one row per price quote,
  typically grouped by product.

- price:

  Name of the column with the item-level price quotes, as a string. The
  prices should be reference quantity prices; see *Details*.

- t_value:

  Critical value of the t-value test; default is 2.

- rta:

  Lower critical value of the ratio-to-average test; default is 0.5. The
  upper critical value is `2 - rta`, so that the default range is 0.5 to
  1.5.

- price_quote:

  **\[deprecated\]** Use `price`.

## Value

`data` with four additional columns:

- `ratio_test` and `t_test`: the test statistics;

- `ratio_test_flag` and `t_test_flag`: `TRUE` if the price quote fails
  the test.

## Details

The tests are calculated within the groups of `data`. Group the data by
product with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first, so that each price quote is compared with other quotes of the
same product. See Table 9.1a in World Bank (2013) , and also Biggeri and
Rao (2021) and European Union/OECD (2024) .

**Reference quantity price:** The observed price, scaled to the quantity
that *should* be surveyed: \\Reference~quantity~price =
\frac{Observed~price}{Observed~quantity} \times Reference~quantity\\ The
observed quantity and the reference quantity must have the same
measurement unit.

**Ratio-to-average price test:** The ratio of an individual price
observation \\i\\ of product \\j\\, \\p\_{ij}\\, and the average price
of the product, \\\mu_j\\. An observed price passes this test if the
ratio is between 0.5 and 1.5. This simple check does not rely on the
standard deviation, which can itself be distorted by outliers:
\\ratio-to-average = p\_{ij}/\mu_j\\

**T-value test:** The deviation of an individual price observation from
the average price of the product, divided by the standard deviation of
the product. An observed price passes this test if the ratio is between
-2 and 2; values outside this range fall outside the 95 percent
confidence interval: \\t-val = (p\_{ij} - \mu\_{j}) / \sigma\_{j}\\ If
all prices in a group are identical, the t-value is set to 0 and the
price quotes are not flagged.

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

[`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md)
for tests of the average prices

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)
uk_cpi |>
  select(product, region, price) |>
  group_by(product) |>
  valid_pot()
#> # A tibble: 38,483 × 7
#> # Groups:   product [57]
#>    product region        price ratio_test  t_test ratio_test_flag t_test_flag
#>      <dbl> <chr>         <dbl>      <dbl>   <dbl> <lgl>           <lgl>      
#>  1  210201 East Midlands  0.69      0.781 -0.783  FALSE           FALSE      
#>  2  210201 East Midlands  0.9       1.02   0.0665 FALSE           FALSE      
#>  3  210201 East Midlands  1         1.13   0.471  FALSE           FALSE      
#>  4  210201 East Midlands  0.69      0.781 -0.783  FALSE           FALSE      
#>  5  210201 East Midlands  0.8       0.905 -0.338  FALSE           FALSE      
#>  6  210201 East Midlands  1         1.13   0.471  FALSE           FALSE      
#>  7  210201 East Midlands  0.79      0.894 -0.378  FALSE           FALSE      
#>  8  210201 East Midlands  0.58      0.656 -1.23   FALSE           FALSE      
#>  9  210201 East Midlands  0.8       0.905 -0.338  FALSE           FALSE      
#> 10  210201 East Midlands  0.75      0.849 -0.540  FALSE           FALSE      
#> # ℹ 38,473 more rows
```
