# Exchange-Rate Ratios

Compares average prices across regions after conversion with exchange
rates.

## Usage

``` r
valid_ratio_xr(
  data,
  average_price = "average_price",
  exchange_rate = "exchange_rate"
)
```

## Arguments

- data:

  A data frame, tibble or database table with one row per region and
  product, grouped by product.

- average_price:

  Name of the column with the average price of each region and product,
  as a string; see `average_price` in
  [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md).

- exchange_rate:

  Name of the column with the exchange rate, as a string. Prices are
  multiplied by the exchange rate, so it is the value of one unit of the
  national currency in the common currency, typically US dollars.

## Value

`data` with the additional column `xr_ratio`.

## Details

The exchange-rate ratio (XR-ratio) shows which products and regions have
unusually high or low prices. It is a *standardised price ratio (SPR)*:
the converted price of a product in a region, relative to the geometric
average of all regions. For product \\1\\ and region \\A\\, it is
\\SPR\_{1A} = \mu^\*\_{1A} / \left( \prod\_{n = A,\dots, N} \mu^\*\_{1n}
\right)^{\frac{1}{N}} \times 100\\ where \\\mu^{\*}\_{1A}\\ is the
*average converted price* of product \\1\\ in region \\A\\, and \\N\\ is
the number of regions.

Ratios outside the range 80 to 125 should be checked. Group the data by
product (and year) with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first. See Table 9.3a in World Bank (2013) , and also Biggeri and Rao
(2021) and European Union/OECD (2024) .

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

[`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
for ratios based on PPPs

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)

# Invented prices of one product in two countries
prices <- tibble(
  region = c("UK01", "UK02", "DE01", "DE02"),
  product = "rice",
  average_price = c(1.23, 1.45, 1.44, 1.23),
  exchange_rate = c(1.3, 1.3, 1.1, 1.1)
)

prices |>
  group_by(product) |>
  valid_ratio_xr()
#> # A tibble: 4 × 5
#> # Groups:   product [1]
#>   region product average_price exchange_rate xr_ratio
#>   <chr>  <chr>           <dbl>         <dbl>    <dbl>
#> 1 UK01   rice             1.23           1.3    100. 
#> 2 UK02   rice             1.45           1.3    118. 
#> 3 DE01   rice             1.44           1.1     99.4
#> 4 DE02   rice             1.23           1.1     84.9
```
