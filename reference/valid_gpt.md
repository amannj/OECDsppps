# Gap Pattern Test

Tests whether the gap pattern coefficient could be the result of prices
missing at random.

## Usage

``` r
valid_gpt(
  data,
  price = "price",
  sppp = "sppp",
  product = "product",
  n_iteration = 1000,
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

- n_iteration:

  Number of replicates; default is 1000. Replicates without a defined
  coefficient are left out, so that \\A\\ can be smaller.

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

A list with two numbers:

- `coefficient`: the observed coefficient;

- `p_value`: the p-value of the test.

## Details

The test assesses how unusual the observed gap pattern coefficient is
under the null hypothesis that there is no systematic relationship
between price-level sensitivity and missing prices; see
[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
and Auer (2026) .

The test keeps the total number of missing prices, but spreads them at
random over all pairs of regions and products in `data`. This is
repeated to obtain \\A\\ replicates \\G^{(a)}\\ of the coefficient
\\G\\. The sensitivities and weights of the products stay the same. The
p-value of the test is \\p = \frac{K+1}{A+1}\\ where \\K =
\sum\_{a=1}^{A}1(\lvert G^{(a)}\rvert \ge \lvert G \rvert)\\

The smallest p-value that can be reached depends on the number of
products and the missingness pattern. With very few products, the test
cannot reject the null hypothesis. If all products have the same share
of missing prices, the coefficient is not defined and the function
returns `NA`.

Estimate the price levels with
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
rather than with GEKS: the simulations in Auer (2026) show that the test
rejects too often with GEKS price levels.

Use [`set.seed()`](https://rdrr.io/r/base/Random.html) to obtain the
same p-value each time.

## References

Auer L (2026). “The Gap Pattern Coefficient: Diagnosing Missing-Data
Bias in Multilateral Price Level Measurement.” University of Trier.
Version of 16 December 2026,
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

## See also

[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
for the coefficient

## Examples

``` r
# Remove some prices at random
set.seed(123)
prices <- sampledata_prices
prices$price[sample(nrow(prices), 20)] <- NA

# Add the price levels estimated with the CPD method
prices <- merge(prices, estim_cpd(prices))

valid_gpt(prices)
#> $coefficient
#> [1] 0.2324495
#> 
#> $p_value
#> [1] 0.1738262
#> 
```
