# PPP Ratios

Compares the average prices of products in a basic heading across
regions, after conversion with PPPs.

## Usage

``` r
valid_ratio_ppp(
  data,
  year = "year",
  product = "product",
  region = "region",
  average_price = "average_price",
  product_code = deprecated()
)
```

## Arguments

- data:

  A data frame or tibble with one row per year, region and product.

- year:

  Name of the column that identifies the year, as a string. The
  PPP-ratios are calculated separately for each year.

- product:

  Name of the column that identifies the product, as a string.

- region:

  Name of the column that identifies the region, as a string.

- average_price:

  Name of the column with the average price of each region and product,
  as a string; see `average_price` in
  [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md).
  Missing prices are left out.

- product_code:

  **\[deprecated\]** Use `product`.

## Value

A tibble with one row per year and product. It contains the year, the
product, one column with the PPP-ratios of each region, and `variation`,
the variation coefficient of the product. The last rows (one for each
year) contain the variation coefficients of the regions.

## Details

The PPP-ratio is a *standardised price ratio (SPR)*: the PPP-converted
price of a product in a region, relative to the geometric average of all
regions. For product \\1\\ and region \\A\\, it is \\SPR\_{1A} =
\mu^\*\_{1A} / \left( \prod\_{n = A,\dots, N} \mu^\*\_{1n}
\right)^{\frac{1}{N}} \times 100\\ where \\\mu^{\*}\_{1A}\\ is the
*average converted price* of product \\1\\ in region \\A\\, and \\N\\ is
the number of regions.

The PPPs are estimated from `data` with the CPD method; see
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).
Prices can therefore be missing for some products and regions. Ratios
outside the range 80 to 125 should be checked.

The function is meant for the products of one basic heading, because all
products of a region are converted with the same PPP. For several basic
headings, apply it to each of them.

The variation coefficients summarise the ratios. The coefficient of a
region is the standard deviation of its PPP-ratios across products, and
identifies regions with unusual prices. The coefficient of a product is
the standard deviation of its PPP-ratios across regions, and identifies
products with unusual price differences. See Table 9.3b in World Bank
(2013) , and also Biggeri and Rao (2021) and European Union/OECD (2024)
.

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

[`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
for ratios based on exchange rates

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)

# Average prices of three types of cheese in three regions
uk_cpi |>
  filter(
    coicop_5d == "01.1.4.5",
    region %in% c("London", "Scotland", "Wales")
  ) |>
  group_by(year, product, region) |>
  valid_apt() |>
  ungroup() |>
  valid_ratio_ppp()
#> # A tibble: 4 × 6
#>   year  product                       London Scotland   Wales variation
#>   <chr> <chr>                          <dbl>    <dbl>   <dbl>     <dbl>
#> 1 2023  211501                        105.      96.0   99.5        4.40
#> 2 2023  211509                         98.7    101.   100.         1.21
#> 3 2023  211510                         96.8    103.   100.         3.18
#> 4 2023  Region variation coefficients   4.15     3.66   0.481     NA   
```
