# Gap Pattern Test

`valid_gpt()` calculates the gap pattern test

## Usage

``` r
valid_gpt(
  data,
  price = "price",
  price_level = "price_level",
  item = "item",
  n_iteration = 1000,
  sensitivity_weights = NULL,
  gpc_weight = NULL
)
```

## Arguments

- data:

  Data frame, data table or tibble containing at least three columns
  identifying item, price and price level

- price:

  contains the item-level price quotes

- price_level:

  contains the estimated price level; typically the CPD estimates

- item:

  contains the item identifier; typically the product

- n_iteration:

  number of permutation replicates (A); default is 1000

- sensitivity_weights:

  optional weights to be used in the calculation of the sensitivity
  index

- gpc_weight:

  optional weights to be used in the calculation of the gap pattern
  coefficient

## Details

The gap pattern test assesses how unusual the observed value of the gap
pattern test, obtained through
[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md),
is under the null hypothesis of no systematic relationship between
price-level sensitivity and missingness. A `Gap Pattern Coefficient` of
G = 0 idicates the absence of a systematic relationship between
price-level sensitivity and missingness in the observed dataset and a
`Gap Pattern Test p-value` indicates whether the null hypothesis of G =
0 can be rejected or not; see Auer (2026) , for more information.

The test calculates A permutation replicates (\\G^{(a)}\\) of the gap
pattern coefficient (\\G\\) by permuting the observed missingness
measure across items.The p-value of the test is then obtained as \\p =
\frac{K+1}{A+1}\\ where \\K = \sum\_{a=1}^{A}1(\lvert G^{(a)}\rvert) \ge
(\lvert G \rvert)\\

See Auer (2026) for more information.

## References

Auer L (2026). *The gap Pattern Coefficient: diagnosing missing-data
bias in multilateral price level measurement*.
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

## Examples

``` r

suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tibble))
suppressPackageStartupMessages(library(purrr))
library(OECDsppps)
nrmissing_prices <- tibble(
  product = rep(c("Goods", "Services", "Housing"), each = 4),
  region = rep(c("A", "B", "C", "D"), 3),
  price = c(5, 6, NA, 5, 7, 8, 8, 9, 3, 4, 6, 8),
  weight = 1 / 3
)
# Take complete price quotes
nrmissing_gpt <- nrmissing_prices |>
  # Calculate price levels based on CPD
  left_join(estim_cpd(nrmissing_prices) |> rename("price_level" = sPPP))
#> Variable `region` encoded to factor.
#> Variable `product` encoded to factor.
#> Joining with `by = join_by(region)`

# Gap Pattern Coefficient
valid_gpt(nrmissing_gpt,
  item = "product",
  price = "price",
  price_level = "price_level"
)
#> $`Gap Pattern Coefficient`
#> [1] -0.8164966
#> 
#> $`Gap Pattern Coefficient p-value`
#> [1] 0.000999001
#> 
```
