# Gap Pattern Coefficient

`valid_gpc()` calculates the gap pattern coefficient

## Usage

``` r
valid_gpc(
  data,
  price = "price",
  price_level = "price_level",
  item = "item",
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

- sensitivity_weights:

  optional weights to be used in the calculation of the sensitivity
  index

- gpc_weight:

  optional weights to be used in the calculation of the gap pattern
  coefficient

## Details

The gap pattern coefficient is an indicator of the relationship between
item-level missingness and the sensitivity of item prices to overall
price levels. A `Gap Pattern Coefficient` of G = 0 idicates the absence
of a systematic relationship between price-level sensitivity and
missingness in the observed dataset.

See Auer (2026) for more information.

## References

Auer L (2026). *The gap Pattern Coefficient: diagnosing missing-data
bias in multilateral price level measurement*.
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

## Examples

``` r

suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tibble))
library(OECDsppps)
complete_prices <- tibble(
  product = rep(c("Goods", "Services", "Housing"), each = 4),
  region = rep(c("A", "B", "C", "D"), 3),
  price = c(5, 5, 6, 5, 7, 8, 8, 9, 3, 4, 6, 8),
  weight = 1 / 3
)
# Take complete price quotes
complete_gpt <- complete_prices |>
  # Calculate price levels based on CPD
  left_join(estim_cpd(complete_prices) |> rename("price_level" = sPPP))
#> Variable `region` encoded to factor.
#> Variable `product` encoded to factor.
#> Joining with `by = join_by(region)`

# Gap Pattern Coefficient
valid_gpc(complete_gpt,
  item = "product",
  price = "price",
  price_level = "price_level"
)
#> Joining with `by = join_by(product)`
#> $`Sensitivity Index`
#> # A tibble: 3 × 4
#>   product  kendall_tau sd_price sensitivity_index
#>   <chr>          <dbl>    <dbl>             <dbl>
#> 1 Goods          0.236   0.0912            0.0215
#> 2 Housing        1       0.433             0.433 
#> 3 Services       0.913   0.103             0.0938
#> 
#> $`Gap Pattern Coefficient`
#> [1] 0
#> 
```
