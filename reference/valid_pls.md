# Paasche-Laspeyres Spread

Calculates the ratio of the larger to the smaller of the Paasche and
Laspeyres indices for each pair of regions.

## Usage

``` r
valid_pls(
  data,
  region = "region",
  heading = "heading",
  sppp = "sppp",
  exp_weight = "exp_weight",
  product = deprecated(),
  ppp_bh = deprecated(),
  exp_wght = deprecated()
)
```

## Arguments

- data:

  A data frame or tibble with one row per region and basic heading.
  Duplicate pairs, non-positive sPPPs and invalid weights return an
  error.

- region:

  Name of the column that identifies the region, as a string.

- heading:

  Name of the column that identifies the basic heading, as a string.

- sppp:

  Name of the column with the basic-heading sPPPs, as a string.

- exp_weight:

  Name of the column with the expenditure weights, as a string. Weights
  add up to 1 within each region.

- product, ppp_bh, exp_wght:

  **\[deprecated\]** Use `heading`, `sppp` and `exp_weight`.

## Value

A tibble with one row for each pair of regions and the columns
`base_region`, `region`, `laspeyres_index`, `paasche_index` and
`paasche_laspeyres_spread`.

## Details

The Paasche-Laspeyres spread (PLS) for regions \\j\\ and \\k\\ is
\\PLS\_{j,k} = \frac{max(sPPP\_{P}^{j,k},
sPPP\_{L}^{j,k})}{min(sPPP\_{P}^{j,k}, sPPP\_{L}^{j,k})}\\ where
\\sPPP\_{P}^{j,k}\\ and \\sPPP\_{L}^{j,k}\\ are the Paasche and the
Laspeyres index; see
[`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md)
and
[`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md).

A value of 1 means that both indices are equal. Large values point to
outliers in either the sPPPs or the expenditure weights of a pair of
regions. For comparisons between countries, World Bank (2013) counts the
pairs with a spread above 2; differences between the regions of a
country are usually much smaller. See also Hill (2011) .

## References

Hill RJ (2011). “Linking the Regions in the International Comparisons
Program at Basic Heading Level and at Higher Levels of Aggregation.”
Technical Report 90626, World Bank.
<https://documents.worldbank.org/pt/publication/documents-reports/documentdetail/860281468157762500>.  
  
World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## Examples

``` r
sppps <- data.frame(
  region = c("region A", "region A", "region B", "region B"),
  heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
  sppp = c(0.5, 0.7, 0.6, 0.9),
  exp_weight = c(0.5, 0.5, 0.6, 0.4)
)
valid_pls(sppps)
#> # A tibble: 4 × 5
#>   base_region region   laspeyres_index paasche_index paasche_laspeyres_spread
#>   <chr>       <chr>              <dbl>         <dbl>                    <dbl>
#> 1 region A    region A           1             1                         1   
#> 2 region A    region B           1.24          1.23                      1.01
#> 3 region B    region A           0.811         0.805                     1.01
#> 4 region B    region B           1             1                         1   
```
