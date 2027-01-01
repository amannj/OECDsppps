# Gap Pattern Coefficient

Measures whether prices are missing more often for products that react
strongly to the regional price level.

## Usage

``` r
valid_gpc(
  data,
  price = "price",
  sppp = "sppp",
  product = "product",
  weights_sensitivity = NULL,
  weights_gpc = NULL,
  min_prices = 3,
  item = deprecated(),
  price_level = deprecated(),
  sensitivity_weights = deprecated(),
  gpc_weight = deprecated()
)
```

## Arguments

- data:

  A data frame or tibble with one row per region and product. Missing
  prices must be included as `NA`. Leave out a row only if the product
  is not sold in the region.

- price:

  Name of the column with the prices, as a string.

- sppp:

  Name of the column with the estimated regional price levels, typically
  from
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md),
  as a string.

- product:

  Name of the column that identifies the product, as a string.

- weights_sensitivity:

  Name of a column with weights for the calculation of the sensitivity,
  as a string; default is `NULL` (no weights).

- weights_gpc:

  Name of a column with weights for the calculation of the coefficient,
  as a string; default is `NULL` (no weights). Typically the share of
  the product in the expenditure on all observed products of the region.
  The weight of an product is its average weight in the regions with a
  price, times its number of regions. The weight of a pair of products
  is the sum of both.

- min_prices:

  Minimum number of prices that an product needs for the calculation of
  its sensitivity; default is 3. Items with fewer prices are not part of
  the coefficient, unless they have at least two prices and all are
  identical.

- item, price_level, sensitivity_weights, gpc_weight:

  **\[deprecated\]** Use `product`, `sppp`, `weights_sensitivity` and
  `weights_gpc`.

## Value

A list with two elements:

- `sensitivity`: a tibble with the price-level sensitivity of each
  product;

- `coefficient`: the coefficient, as a number. It is `NA` if it is not
  defined, for example because no prices are missing.

## Details

A coefficient of G = 0 indicates that there is no systematic
relationship between the sensitivity of product prices to the price
level and the share of missing prices. A positive coefficient indicates
that prices are missing more often for products with a high sensitivity,
and a negative coefficient that they are missing more often for products
with a low sensitivity.

See Auer (2026) for more information.

## References

Auer L (2026). “The Gap Pattern Coefficient: Diagnosing Missing-Data
Bias in Multilateral Price Level Measurement.” University of Trier.
Version of 16 December 2026,
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

## See also

[`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
for the corresponding test

## Examples

``` r
# Remove some prices at random
set.seed(123)
prices <- sampledata_prices
prices$price[sample(nrow(prices), 20)] <- NA

# Add the price levels estimated with the CPD method
prices <- merge(prices, estim_cpd(prices))

valid_gpc(prices)
#> $sensitivity
#> # A tibble: 25 × 4
#>    product kendall_tau sd_price sensitivity_index
#>    <fct>         <dbl>    <dbl>             <dbl>
#>  1 item_01       0.4      0.634            0.254 
#>  2 item_02       0.333    0.174            0.0581
#>  3 item_03      -1        0.288           -0.288 
#>  4 item_04      -0.2      0.612           -0.122 
#>  5 item_05      -1        1.06            -1.06  
#>  6 item_06      -0.2      0.338           -0.0677
#>  7 item_07      -0.333    0.823           -0.274 
#>  8 item_08      -0.6      0.642           -0.385 
#>  9 item_09       1        0.595            0.595 
#> 10 item_10       1        0.423            0.423 
#> # ℹ 15 more rows
#> 
#> $coefficient
#> [1] 0.2324495
#> 
```
