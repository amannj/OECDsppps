# Paasche Price Index

Calculates the Paasche index for all pairs of regions.

## Usage

``` r
index_paasche(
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

- `paasche_index`: the Paasche index of `region` relative to
  `base_region`.

## Details

The Paasche index is a bilateral price index. For regions \\j\\ and
\\k\\, it is \\sPPP_P^{j,k} = \frac{1}{\sum\_{n=1}^{N}
\frac{w_n^k}{sPPP_n^{j,k}}}\\ that is, the weighted harmonic average of
the sPPPs of region \\k\\ relative to region \\j\\ across the \\N\\
basic headings, using the weights of region \\k\\.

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
[`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md),
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md),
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
index_paasche(sppps)
#> # A tibble: 4 × 3
#>   base_region region   paasche_index
#>   <chr>       <chr>            <dbl>
#> 1 region A    region A         1    
#> 2 region A    region B         1.23 
#> 3 region B    region A         0.805
#> 4 region B    region B         1    
```
