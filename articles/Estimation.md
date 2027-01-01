# Estimation

``` r

library(dplyr)
library(tidyr)
library(gt)
library(OECDsppps)

# The comparison with `pricelevels` is only run if it is installed
has_pricelevels <- requireNamespace("pricelevels", quietly = TRUE)
```

## Overview

This vignette is for users who want to estimate subnational PPPs (sPPPs)
and understand the methods behind them. It covers
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md),
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
and the index functions; the main terms are explained in the
[Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html#sec-terms)
vignette.

**The estimation** of subnational PPPs (sPPPs) starts with the
item-level prices that are progressively aggregated to higher levels. In
addition to aggregate subnational price indices, sub-indices, for
example, at the COICOP division level, can highlight more granular
regional price level differences. This process aligns with current
recommendations; see Biggeri and Rao ([2021](#ref-icp2021)), World Bank
([2013](#ref-worldbank2013)) and European Union/OECD
([2024](#ref-europeanunionEurostatOECDMethodologicalManual2024)) for
more information.

### Estimation steps

The estimation steps are:

1.  [Estimation of basic headings using item-level prices](#sec-step1),
    where price data are aggregated up to the level of basic headings,
    generally without the use of expenditure weights (unless such
    information is available, for instance, when retail scanner data
    provide detailed transaction-level records).

2.  [Estimation of higher-level aggregates using basic heading
    indices](#sec-step2) to higher levels of the classification
    hierarchy, at which point household expenditure data are accessible
    and can be applied as weighting factors.

The function
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
connects the two steps. Section [Putting it all together](#sec-combined)
shows the complete workflow, and the [last section](#sec-pricelevels)
compares the results with the package `pricelevels`.

### Estimation methods

The choice of estimation method depends on the availability of data and
the analytical objectives of the subnational PPP exercise. When the aim
is to ensure cross-country comparability and to exploit micro-level
price information, the **Country-Product-Dummy - Gini-Éltetö-Köves-Szulc
(CPD-GEKS)** approach offers a flexible framework for estimating
basic-heading indices ([Biggeri and Rao 2021](#ref-icp2021)), where the
first estimation step to the basic-heading level is performed using the
CPD method, and further aggregation beyond the basic-heading level is
carried out using GEKS. Basic-heading aggregation with CPD is
recommended by the ICP ([Biggeri and Rao 2021](#ref-icp2021)) as it is
better-suited to handling missing price observations in the underlying
price microdata than GEKS ([Auer 2026](#ref-auergap)).[^1]

In contrast, the **Eurostat-OECD (Jevons-GEKS)** method employed at the
national level imposes more stringent data requirements. Such
requirements may be more difficult to meet in the context of deriving
subnational PPPs based on existing microdata, particularly regarding the
representativeness of individual products across all regions ([European
Union/OECD
2024](#ref-europeanunionEurostatOECDMethodologicalManual2024)).

The estimation procedure in this vignette follows the CPD-GEKS approach
and highlights its similarities and differences with the Jevons-GEKS
approach whenever instructive. For a more comprehensive discussion on
price indices see World Bank ([2013](#ref-worldbank2013)) and European
Union/OECD
([2024](#ref-europeanunionEurostatOECDMethodologicalManual2024)).

------------------------------------------------------------------------

## 1 Estimation of basic headings using item-level prices

### 1.1 Method

The CPD method is a regression-based approach for estimating price
parities. The underlying statistical model is

\\p\_{ij} = PPP_j \times p_i \times \epsilon\_{ij} \tag{1}\\

where \\PPP_j\\ is the purchasing power parity of an arbitrary region
\\j\\, (\\r = 1,...,j,...,R\\), \\p_i\\ is the average cross-regional
price of the same arbitrary commodity \\i\\, (\\n = 1, ..., i, ... N\\),
and \\\epsilon\_{ij}\\ is an independently and identically distributed
random variable.[^2] Taking logs of [Equation 1](#eq-ppp1) yields

\\\begin{aligned} ln p\_{ij} & = ln PPP_j + ln p_i + ln \epsilon\_{ij}
\\ & = \alpha_j + \gamma_i + ln \varepsilon\_{ij} \end{aligned}
\tag{2}\\

where \\\alpha_j\\ is the price level of region \\j\\ relative to all
other regions in the comparison. \\\alpha_j\\ can also be expressed
relative to a reference region, for example, the national price level.
Then, \\\alpha_j\\ represents the subnational purchasing power parity of
region \\j\\ given by \\\hat{PPP}\_j = exp(\hat{\alpha}\_j)\\.

The CPD model in [Equation 2](#eq-ppp2) may be interpreted as a
fixed-effects specification, in which the region effects yield estimates
of subnational Purchasing Power Parities, while commodity-specific
effects capture the average price of each product across regions. The
model can be written as a regression equation in which all explanatory
variables take the form of dummy indicators for each region and
commodity.

\\\begin{aligned} ln p\_{ij} = & \alpha_1 D_1 + ... + \alpha_j D_j + ...
+\alpha_R D_R + \\ & \eta_1 \mathcal{D}\_1 + ... + \eta_i
\mathcal{D}\_i + ... + \eta_N \mathcal{D}\_N + \varepsilon\_{ij}
\end{aligned} \tag{3}\\

and \\\varepsilon\_{ij}\\ are independently and identically (normally)
distributed with a zero mean and variance \\\sigma^2\\, that is,
\\\varepsilon\_{ij} \sim N(0, \sigma^2)\\. The variables of interest,
\\PPP_j\\, can be estimated through the parameters \\\hat{\alpha}\_j\\
using ordinary least squares (OLS).

### 1.2 Basic use

[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
estimates the CPD model. It needs one row for each price quote, with the
region, the product and the price. The package data `sampledata_prices`
has prices for 25 products in five regions, grouped into five basic
headings. For one basic heading:

``` r

sampledata_prices |>
  filter(heading == "heading_1") |>
  estim_cpd()
```

| region   |   sppp |
|:---------|-------:|
| region_1 | 1.0691 |
| region_2 | 1.3077 |
| region_3 | 1.0052 |
| region_4 | 0.7483 |
| region_5 | 0.9509 |

An sPPP of 1.10 means that prices are 10% above the average of the
regions.

For several basic headings, group the prices with
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) and
apply
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
to each heading with
[`group_modify()`](https://dplyr.tidyverse.org/reference/group_map.html).
The result is still grouped, so finish with
[`ungroup()`](https://dplyr.tidyverse.org/reference/group_by.html). The
next sections use this object.

``` r

basic_headings <- sampledata_prices |>
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup()

# Display result
basic_headings |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| heading   | region   | sppp   |
|-----------|----------|--------|
| heading_1 | region_1 | 1.0691 |
| heading_1 | region_2 | 1.3077 |
| heading_1 | region_3 | 1.0052 |
| heading_1 | region_4 | 0.7483 |
| heading_1 | region_5 | 0.9509 |
| heading_2 | region_1 | 1.0950 |

### 1.3 The CPD method step by step

The next two examples calculate the same results by hand and with
ordinary least squares.

#### Example 1: One product, two regions

``` r

one_product <- tibble(
  region = factor(c(1, 2, 1, 2)),
  product = factor(c(1, 1, 1, 1)),
  price = c(25, 28, 23, 26)
)

# Average price in each region
averages <- one_product |>
  summarise(price = mean(price), .by = c(region, product))
averages
```

| region | product | price |
|:-------|:--------|------:|
| 1      | 1       |    24 |
| 2      | 1       |    27 |

With one product, the sPPP is the average price in a region, divided by
the geometric mean of the average prices in all regions.

``` r

averages$price / exp(mean(log(averages$price)))
#> [1] 0.9428 1.0607

estim_cpd(one_product)
```

| region |   sppp |
|:-------|-------:|
| 1      | 0.9428 |
| 2      | 1.0607 |

#### Example 2: Two products, two regions

With more products, the sPPPs are the exponentiated region coefficients
of [Equation 3](#eq-ppp3). The contrast `contr.sum` expresses them
relative to the average of all regions.

``` r

two_products <- tibble(
  region = factor(c(1, 2, 1, 2)),
  product = factor(c(1, 1, 2, 2)),
  price = c(25, 28, 23, 26)
)

regression <- lm(
  log(price) ~ product + region - 1,
  data = two_products,
  contrasts = list(region = "contr.sum")
)
exp(dummy.coef(regression)[["region"]])
#>      1      2 
#> 0.9427 1.0608

estim_cpd(two_products)
```

| region |   sppp |
|:-------|-------:|
| 1      | 0.9427 |
| 2      | 1.0608 |

### 1.4 Options of `estim_cpd()`

#### Example 3: Weights in the regression

Argument `weights_cpd` gives some products more weight in the
regression, for example based on their expenditure shares. In the ICP,
important products have a weight of 3 and other products a weight of 1
([World Bank 2013, 110](#ref-worldbank2013)). For CPI data, Biggeri and
Rao ([2021](#ref-icp2021)) do not consider weights necessary, so the
default is a regression without weights.

``` r

sampledata_prices |>
  left_join(sampledata_weights, by = c("heading", "region")) |>
  estim_cpd(weights_cpd = "exp_weight") |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   1.4407   0.8345   1.1248   1.3042   0.5670
```

#### Example 4: Complete regression output

The function
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
also has the option to export extended regression output of the CPD
model with argument `output = "Full"`, which summarises the key
information of the estimated CPD model: It returns the tables
`regression` and `residuals`.

Information in the extended regression output is used to support the
validation of CPD-based subnational PPPs at the basic-heading level; see
[Validation](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-tobh)
vignette.

``` r

# Estimating sPPPs with `estim_cpd()`
full_est <- sampledata_prices |>
  estim_cpd(
    region = "region",
    product = "product",
    price = "price",
    output = "Full"
  )

# Display result: sPPP of each region
full_est$regression |>
  filter(region %in% sampledata_prices$region) |>
  select(region, sppp, estimate, std.error, p.value) |>
  gt() |>
  fmt_number(decimals = 2)
```

| region   | sppp | estimate | std.error | p.value |
|----------|------|----------|-----------|---------|
| region_1 | 1.20 | 0.18     | 0.14      | 0.20    |
| region_2 | 1.00 | 0.00     | 0.14      | 1.00    |
| region_3 | 0.96 | −0.04    | 0.14      | 0.77    |
| region_4 | 1.14 | 0.13     | 0.14      | 0.35    |
| region_5 | 0.76 | NA       | NA        | NA      |

``` r


# Display result: model fit
full_est$regression |>
  filter(!region %in% sampledata_prices$region) |>
  select(r.squared, adj.r.squared, sigma, df, df.residual) |>
  gt() |>
  fmt_number(decimals = 2)
```

| r.squared | adj.r.squared | sigma | df    | df.residual |
|-----------|---------------|-------|-------|-------------|
| 0.92      | 0.89          | 0.78  | 29.00 | 96.00       |

``` r


# Display result: residuals
full_est$residuals |>
  head() |>
  gt() |>
  fmt_number(decimals = 4) |>
  sub_missing(missing_text = "")
```

| region   | .fitted | .resid  | .std.resid |
|----------|---------|---------|------------|
| region_1 | 2.8573  | 0.7165  | 1.0428     |
| region_2 | 2.6774  | −0.2256 | −0.3283    |
| region_3 | 2.6365  | −0.7991 | −1.1630    |
| region_4 | 2.8078  | 0.0820  | 0.1194     |
| region_5 | 2.4079  | 0.2262  | 0.3292     |
| region_1 | 3.1495  | −0.2356 | −0.3428    |

#### Example 5: Several price quotes for the same region and product

By default,
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
first averages all price quotes for the same region and product, using
unweighted means. A message says so.

``` r

sampledata_multi_period |>
  estim_cpd() |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   0.8147   0.9488   1.0192   1.2466   1.0182
```

#### Example 6: Duplicate region-product price pairs with aggregation weights

[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
also provides the option to add aggregation weights for duplicate
region-product pairs through the `weights` argument; see
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
for more information.

``` r

# Estimating sPPPs with `estim_cpd()`, with aggregation weights 
## Equal weights: same result as in example 5
sampledata_multi_period |>
  mutate(w = 1) |>
  estim_cpd(weights = "w") |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   0.8147   0.9488   1.0192   1.2466   1.0182

## Random weights
set.seed(123)
sampledata_multi_period |>
  mutate(w = runif(n())) |>
  estim_cpd(weights = "w") |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   0.8729   0.9342   0.9468   1.2268   1.0557

## Second period counts three times as much as the first
sampledata_multi_period |>
  mutate(w = if_else(period == "period_2", 3, 1)) |>
  estim_cpd(weights = "w") |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   0.7587   0.9126   1.0108   1.2681   1.1267
```

#### Example 7: Duplicate region-product price pairs without aggregation

[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
also provides the option to run the CPD method on the raw data, that is,
keeping duplicate region-product pairs found in the raw data by setting
the `weights` argument to `'raw'`; see
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
for more information.

``` r

sampledata_multi_period |>
  estim_cpd(weights = "raw") |>
  pull("sppp")
#> region_1 region_2 region_3 region_4 region_5 
#>   0.8915   0.9237   0.9996   1.2272   0.9899
```

#### Example 8: Regional average, base region and national price level

By default,
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
expresses sPPPs relative to the unweighted average of all regions.
Argument `base_region` changes this reference:

- the name of a region expresses sPPPs relative to this region;
- `"national"` expresses sPPPs relative to the national price level,
  that is, the average price of each product, pooled over regions.
  Duplicate region-product pairs are aggregated first, so that every
  region counts equally. With `weights = 'raw'`, every price quote
  counts equally instead.

``` r

heading_1 <- sampledata_prices |>
  filter(heading == "heading_1")

tibble(
  region = estim_cpd(heading_1)$region,
  `Regional average` = estim_cpd(heading_1)$sppp,
  `Region 1` = estim_cpd(heading_1, base_region = "region_1")$sppp,
  `National price level` = estim_cpd(heading_1, base_region = "national")$sppp
)
```

| region   | Regional average | Region 1 | National price level |
|:---------|-----------------:|---------:|---------------------:|
| region_1 |           1.0691 |   1.0000 |               0.8964 |
| region_2 |           1.3077 |   1.2231 |               1.0964 |
| region_3 |           1.0052 |   0.9402 |               0.8428 |
| region_4 |           0.7483 |   0.7000 |               0.6274 |
| region_5 |           0.9509 |   0.8895 |               0.7973 |

The three columns differ only by a constant factor. The choice of
`base_region` therefore does not affect the GEKS index in the [next
step](#sec-step2): it compares regions in pairs, and the constant factor
cancels out within each basic heading.

------------------------------------------------------------------------

## 2 Estimation of higher-level aggregates using basic heading indices

### 2.1 Overview

Aggregation beyond the basic-heading level uses the
Gini-Éltetö-Köves-Szulc index (GEKS), calculated with
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md).
It is based on the Laspeyres, Paasche and Fisher indices.
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
calculates these indices itself, but they are also available separately
as
[`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md),
[`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md)
and
[`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md).
All four functions take the same arguments.

### 2.2 Add the expenditure weights

[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
joins the basic-heading sPPPs with the expenditure weights and returns
the data in the form that all index functions need.

``` r

index_data <- basic_headings |>
  estim_index_link(sampledata_weights)

# Display result
index_data |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| heading   | region   | sppp   | exp_weight |
|-----------|----------|--------|------------|
| heading_1 | region_1 | 1.0691 | 0.0738     |
| heading_1 | region_2 | 1.3077 | 0.0687     |
| heading_1 | region_3 | 1.0052 | 0.0687     |
| heading_1 | region_4 | 0.7483 | 0.0631     |
| heading_1 | region_5 | 0.9509 | 0.0673     |
| heading_2 | region_1 | 1.0950 | 0.0983     |

### 2.3 Indices

#### Laspeyres index

The Laspeyres index evaluates how much the given consumer basket in base
region \\j\\ would cost if the basket were priced at partner region
\\k\\’s prices.

The Laspeyres is calculated as

\\sPPP_L^{j,k} = \sum\_{n=1}^N w_n^j \times sPPP_n^{j,k} \tag{4}\\

The Laspeyres index is implemented using function
[`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md).

``` r

laspeyres_result <- index_data |>
  index_laspeyres()

# Display result
laspeyres_result |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | laspeyres_index |
|-------------|----------|-----------------|
| region_1    | region_1 | 1.0000          |
| region_1    | region_2 | 0.6336          |
| region_1    | region_3 | 0.8204          |
| region_1    | region_4 | 0.9404          |
| region_1    | region_5 | 0.4799          |
| region_2    | region_1 | 1.8731          |

#### Paasche index

The same logic is mirrored with the Paasche index, where region \\k\\’s
basket is evaluated and compared with region \\j\\’s price. The Paasche
index is calculated as

\\sPPP_P^{j,k} = \frac{1}{\sum\_{n=1}^{N} \frac{w_n^k}{sPPP_n^{j,k}}}
\tag{5}\\

The Paasche index is implemented using function
[`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md).

``` r

paasche_result <- index_data |>
  index_paasche()

# Display result
paasche_result |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | paasche_index |
|-------------|----------|---------------|
| region_1    | region_1 | 1.0000        |
| region_1    | region_2 | 0.5339        |
| region_1    | region_3 | 0.8028        |
| region_1    | region_4 | 0.8824        |
| region_1    | region_5 | 0.3488        |
| region_2    | region_1 | 1.5783        |

#### Fisher index

For the two arbitrary regions \\j\\ and \\k\\, the Fisher index
calculates the subnational PPPs for the geometric mean of the weighted
basic heading \\b\\, \\b = 1,\dots, B\\, of the [Laspeyres
index](#sec-laspeyres), which holds quantities in region \\j\\ constant
and allows prices to change, and the [Paasche index](#sec-paasche),
which holds quantities in region \\k\\ constant and allows prices to
change.

\\sPPP_F^{j,k} = \left( sPPP_L^{j,k} \times sPPP_P^{j,k} \right)^{1/2}
\tag{6}\\

The Fisher index is calculated based on the results estimated at the
basic heading level, where \\p\_{jk}\\ and \\e\_{jk}\\, respectively,
denote the price and associated expenditure for an arbitrary basic
heading \\b\\ and region \\r\\, and the implied quantity, \\q\_{br}\\,
is given by \\q\_{br} = \frac{e\_{br} }{ p\_{br}}\\:

\\sPPP_F^{j,k} = \left\[ \underbrace{ \frac{\sum\_{b = 1}^B
p\_{bk}q\_{bj}}{\sum\_{b = 1}^B p\_{bj}q\_{bj}} }\_{sPPP_L^{j,k}} \times
\underbrace{ \frac{\sum\_{b = 1}^B p\_{bk}q\_{bk}}{\sum\_{b = 1}^B
p\_{bj}q\_{bk}} }\_{sPPP_P^{j,k}} \right\]^{1/2}\\

The Fisher index is implemented through function
[`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md).

``` r

fisher_result <- index_data |>
  index_fisher()

# Display result
fisher_result |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | fisher_index |
|-------------|----------|--------------|
| region_1    | region_1 | 1.0000       |
| region_1    | region_2 | 0.5816       |
| region_1    | region_3 | 0.8115       |
| region_1    | region_4 | 0.9109       |
| region_1    | region_5 | 0.4092       |
| region_2    | region_1 | 1.7194       |

#### Gini-Éltetö-Köves-Szulc index (GEKS)

The Gini-Éltetö-Köves-Szulc index (GEKS) method is recommended for
aggregating above the basic-heading levels for international and
interregional comparisons, as it satisfies the necessary properties for
multilateral comparisons; see Biggeri and Rao ([2021](#ref-icp2021)),
World Bank ([2013](#ref-worldbank2013)) and European Union/OECD
([2024](#ref-europeanunionEurostatOECDMethodologicalManual2024)) for
more information.

Subnational PPPs for region \\k\\ with reference to region \\j\\ are
calculated using the GEKS as

\\sPPP\_{GEKS}^{j,k} = \prod\_{r=1}^R \left( sPPP_F^{j,r} \times
sPPP_F^{r,k} \right)^{1/R}\\

and correspond to the geometric average of the [Fisher
indices](#sec-fisher) of all direct comparisons between region \\j\\ and
region \\k\\, and indirect comparisons across all regions \\R\\
(\\r=1,\dots,j,k,\dots,R\\).

The Gini-Éltetö-Köves-Szulc index (GEKS) is implemented through function
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md).

``` r

geks_result <- index_data |>
  index_geks()

# Display result
geks_result |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | geks_index |
|-------------|----------|------------|
| region_1    | region_1 | 1.0000     |
| region_1    | region_2 | 0.5915     |
| region_1    | region_3 | 0.7921     |
| region_1    | region_4 | 0.9108     |
| region_1    | region_5 | 0.4122     |
| region_2    | region_1 | 1.6905     |

------------------------------------------------------------------------

## 3 Putting it all together

### 3.1 From item-level prices to the final index

The complete calculation has three steps:

1.  Estimate the sPPPs for each basic heading
2.  Add the expenditure weights with
    [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
3.  Calculate the index

``` r

final_index <- sampledata_prices |>
  # 1. Estimate the sPPPs for each basic heading
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup() |>
  # 2. Add the expenditure weights
  estim_index_link(sampledata_weights) |>
  # 3. Calculate the index
  index_geks()

# Display result
final_index |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | geks_index |
|-------------|----------|------------|
| region_1    | region_1 | 1.0000     |
| region_1    | region_2 | 0.5915     |
| region_1    | region_3 | 0.7921     |
| region_1    | region_4 | 0.9108     |
| region_1    | region_5 | 0.4122     |
| region_2    | region_1 | 1.6905     |

In practice, the inputs are validated before and between these steps;
see
[Validation](https://amannj.github.io/OECDsppps/articles/Validation.html).

### 3.2 Incomplete input data

The index functions need an sPPP and a weight for each basic heading in
each region. They stop with an error if a value is missing.

#### 3.2.1 Missing basic-heading sPPPs

Some products are assumed to cost the same in every region and are often
missing from CPI microdata. They need to be added before the index is
calculated, because leaving them out overstates regional price
differences; see
[Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html#sec-uniform).

In the example below, the sPPPs of `heading_1` are missing in two
regions.

``` r

incomplete_headings <- basic_headings |>
  filter(!(region %in% c("region_1", "region_2") & heading == "heading_1"))

incomplete_headings |>
  estim_index_link(sampledata_weights) |>
  index_geks()
#> Error in `valid_index_data()`:
#> ! Incomplete PPP matrix.
#> Missing PPPs for the following region/heading combinations:
#>  region_1/heading_1; region_2/heading_1
```

Argument `complete_sppp` fills all missing sPPPs with the same value.
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
finds the missing pairs itself and warns that values were filled in.

``` r

completed_index <- incomplete_headings |>
  estim_index_link(sampledata_weights, complete_sppp = 1) |>
  index_geks()
#> Warning: sPPP of 1 was imputed for some region/heading pairs. To see the full
#> list, set `complete_sppp_message = "full"`.

# Display result
completed_index |>
  head() |>
  gt() |>
  fmt_number(decimals = 4)
```

| base_region | region   | geks_index |
|-------------|----------|------------|
| region_3    | region_3 | 1.0000     |
| region_3    | region_4 | 1.1508     |
| region_3    | region_5 | 0.5205     |
| region_3    | region_1 | 1.2573     |
| region_3    | region_2 | 0.7326     |
| region_4    | region_3 | 0.8690     |

Only use this for products that really cost the same in every region. If
prices are missing for another reason, a value of 1 hides regional price
differences. The sPPPs of a similar basic heading are then a better
replacement ([World Bank 2013](#ref-worldbank2013)); add them to the
input data first.

#### 3.2.2 Missing expenditure weights

Missing weights are not filled in. They also lead to an error and need
to be completed in the input data first.

``` r

incomplete_weights <- sampledata_weights |>
  filter(!(heading == "heading_1" & region == "region_1"))

basic_headings |>
  estim_index_link(incomplete_weights) |>
  index_geks()
#> Error in `valid_index_data()`:
#> ! 
#> Incomplete expenditure weights matrix.
#> Missing weights for the following region/heading combinations:
#>  region_1/heading_1
```

------------------------------------------------------------------------

## 4 Comparison with `pricelevels`

The package `pricelevels` ([Weinand 2025](#ref-pricelevels)) provides
the same methods. The table shows the largest absolute difference
between the results of the two packages. All results agree to within
`1e-10`.

``` r

# CPD method, without and with weights
prices <- sampledata_prices |>
  left_join(sampledata_weights, by = c("heading", "region"))

cpd_difference <- function(sppps, reference) {
  max(abs(sppps$sppp - reference[as.character(sppps$region)]))
}

cpd_results <- tibble(
  method = c("CPD", "CPD with weights"),
  max_difference = c(
    cpd_difference(
      estim_cpd(prices),
      pricelevels::cpd(p = prices$price, r = prices$region, n = prices$product)
    ),
    cpd_difference(
      estim_cpd(prices, weights_cpd = "exp_weight"),
      pricelevels::cpd(
        p = prices$price, r = prices$region, n = prices$product, w = prices$exp_weight
      )
    )
  )
)

# Indices, for all pairs of regions
index_difference <- function(results, index, ...) {
  max(sapply(unique(as.character(results$base_region)), function(base) {
    reference <- index(
      p = index_data$sppp, r = index_data$region, n = index_data$heading,
      w = index_data$exp_weight, base = base, ...
    )
    base_results <- results[results$base_region == base, ]
    max(abs(base_results[[3]] - reference[as.character(base_results$region)]))
  }))
}

index_results <- tibble(
  method = c("Laspeyres", "Paasche", "Fisher", "GEKS"),
  max_difference = c(
    index_difference(index_laspeyres(index_data), pricelevels::laspeyres),
    index_difference(index_paasche(index_data), pricelevels::paasche),
    index_difference(index_fisher(index_data), pricelevels::fisher),
    index_difference(
      index_geks(index_data), pricelevels::geks,
      settings = list(method = "fisher")
    )
  )
)

comparison <- bind_rows(cpd_results, index_results)

# Display result
comparison |>
  mutate(within_tolerance = max_difference < 1e-10) |>
  gt() |>
  fmt_scientific(columns = max_difference)
```

| method           | max_difference | within_tolerance |
|------------------|----------------|------------------|
| CPD              | 0.00           | TRUE             |
| CPD with weights | 2.22 × 10⁻¹⁶   | TRUE             |
| Laspeyres        | 4.44 × 10⁻¹⁶   | TRUE             |
| Paasche          | 2.22 × 10⁻¹⁶   | TRUE             |
| Fisher           | 2.22 × 10⁻¹⁶   | TRUE             |
| GEKS             | 8.88 × 10⁻¹⁶   | TRUE             |

## References

Auer, Ludwig von. 2026. *The Gap Pattern Coefficient: Diagnosing
Missing-Data Bias in Multilateral Price Level Measurement*. University
of Trier.
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

Biggeri, Luigi, and D. S. Prasada Rao. 2021. *A Guide to the Compilation
of Subnational Purchasing Power Parities (PPPs)*. World Bank,
International Comparison Program.
<https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf>.

European Union/OECD. 2024. *Eurostat-OECD Methodological Manual on
Purchasing Power Parities (2023 Edition)*. OECD Publishing, Paris.
<https://doi.org/10.2785/384854>.

Weinand, Sebastian. 2025. *Pricelevels: Spatial Price Level
Comparisons*. <https://doi.org/10.32614/CRAN.package.pricelevels>.

World Bank. 2013. *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank. <https://doi.org/10.1596/978-0-8213-9728-2>.

[^1]: This is particularly important when deriving PPPs from existing
    price microdata, where not all products are observed in every
    region, rather than from dedicated PPP surveys based on a
    pre-specified list of comparable items. In particular, GEKS
    price-level estimates are intrinsically more sensitive to missing
    observations than those obtained through CPD and therefore
    diagnostic tools for assessing data completeness are especially
    valuable for GEKS-based price-level estimates ([Auer
    2026](#ref-auergap)).

[^2]: Model [Equation 1](#eq-ppp1) is not identified and requires
    parametrisation before it can be estimated.
