# GEKS Price Index

Calculates the Gini-Éltetö-Köves-Szulc (GEKS) index for all pairs of
regions.

## Usage

``` r
index_geks(
  data,
  region = "region",
  heading = "heading",
  sppp = "sppp",
  exp_weight = "exp_weight",
  data_check_output = "truncated",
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

- data_check_output:

  Either `"truncated"` (default), which shortens the list of problem
  pairs in error messages, or `"full"`, which lists all of them.

- product, ppp_bh, exp_wght:

  **\[deprecated\]** Use `heading`, `sppp` and `exp_weight`.

## Value

A tibble with one row for each pair of regions and the columns

- `base_region`: the base region \\j\\;

- `region`: the region \\k\\ that is compared with the base region;

- `geks_index`: the GEKS index of `region` relative to `base_region`.

## Details

The GEKS index is a multilateral price index. For regions \\j\\ and
\\k\\, it is \\sPPP_G^{j,k} = \prod\_{r=1}^R \left( sPPP_F^{j,r} \times
sPPP_F^{r,k} \right)^{1/R}\\ that is, the geometric average of the
direct Fisher index between the two regions and all indirect Fisher
indices through a third region \\r\\. The index is transitive: an
indirect comparison of two regions gives the same result as the direct
comparison.

See World Bank (2013) for more information.

## References

World Bank (2013). *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank, Washington DC.
[doi:10.1596/978-0-8213-9728-2](https://doi.org/10.1596/978-0-8213-9728-2)
.
<https://thedocs.worldbank.org/en/doc/927971487091799574-0050022017/original/ICPBookeBookFINAL.pdf>.

## See also

The other index functions:
[`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md),
[`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md),
[`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md),
[`index_geks_jevons()`](https://amannj.github.io/OECDsppps/reference/index_geks_jevons.md);
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
to prepare the input data

## Examples

``` r
sppps <- data.frame(
  region = c("region A", "region A", "region B", "region B"),
  heading = c("heading 1", "heading 2", "heading 1", "heading 2"),
  sppp = c(0.5, 0.7, 0.6, 0.9),
  exp_weight = c(0.5, 0.5, 0.6, 0.4)
)
index_geks(sppps)
#> # A tibble: 4 × 3
#>   base_region region   geks_index
#>   <chr>       <chr>         <dbl>
#> 1 region A    region A      1    
#> 2 region A    region B      1.24 
#> 3 region B    region A      0.808
#> 4 region B    region B      1    
```
