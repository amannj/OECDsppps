# Expenditure Shares Table

Summarises expenditure shares by group and flags unusually large or
small ones.

## Usage

``` r
valid_est(data, exp_weight = "exp_weight", shares = deprecated())
```

## Arguments

- data:

  A data frame, tibble or database table with one row per region and
  basic heading, typically grouped by basic heading.

- exp_weight:

  Name of the column with the expenditure shares or weights, as a
  string.

- shares:

  **\[deprecated\]** Use `exp_weight`.

## Value

A tibble with one row per group, the grouping columns, and

- `n_obs`: number of observations;

- `max_weight`, `median_weight` and `min_weight`: maximum, median and
  minimum share;

- `max_median_ratio` and `median_min_ratio`: the test statistics. The
  latter is `NA` if the lowest share is 0;

- `max_median_ratio_flag` and `median_min_ratio_flag`: `TRUE` if the
  group fails the test.

## Details

The statistics are calculated for each group of `data`. Group the data
by basic heading with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first. See Table 10.1 in World Bank (2013) , and also Biggeri and Rao
(2021) and European Union/OECD (2024) .

**Max-median ratio test:** The ratio between the highest and the median
expenditure share \\w_j\\ of basic heading \\j\\. Basic headings with a
ratio above 25 are flagged: \\max-median~ratio = max(w_j)/median(w_j)\\

**Median-min ratio test:** The ratio between the median and the lowest
expenditure share \\w_j\\ of basic heading \\j\\. Basic headings with a
ratio above 25 are flagged: \\median-min~ratio = median(w_j)/min(w_j)\\

The limit of 25 for the max-median ratio follows World Bank (2013) ,
which gives no limit for the median-min ratio. The same limit is used
here for both.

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

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)
uk_hhe |>
  group_by(coicop) |>
  valid_est(exp_weight = "expenditure_share")
#> # A tibble: 58 × 9
#>    coicop n_obs max_weight median_weight min_weight max_median_ratio
#>    <chr>  <int>      <dbl>         <dbl>      <dbl>            <dbl>
#>  1 01.1.1    12    0.0192        0.0169     0.0126              1.14
#>  2 01.1.2    12    0.0196        0.0168     0.0111              1.16
#>  3 01.1.3    12    0.00350       0.00306    0.00245             1.14
#>  4 01.1.4    12    0.0127        0.0111     0.00886             1.14
#>  5 01.1.5    12    0.00291       0.00258    0.00208             1.13
#>  6 01.1.6    12    0.00794       0.00738    0.00669             1.08
#>  7 01.1.7    12    0.0132        0.0122     0.0108              1.08
#>  8 01.1.8    12    0.0109        0.00988    0.00653             1.10
#>  9 01.1.9    12    0.00435       0.00374    0.00328             1.16
#> 10 01.2      12    0.0114        0.00994    0.00729             1.14
#> # ℹ 48 more rows
#> # ℹ 3 more variables: median_min_ratio <dbl>, max_median_ratio_flag <lgl>,
#> #   median_min_ratio_flag <lgl>
```
