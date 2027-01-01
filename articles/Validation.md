# Validation

``` r

library(OECDsppps)
library(dplyr)
library(tidyr)
library(gt)
library(ggplot2)
```

## Overview

This vignette is for users who want to check prices, expenditure weights
and estimated subnational PPPs (sPPPs) for errors. It covers all
functions that start with `valid_`; the main terms are explained in the
[Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html#sec-terms)
vignette.

**Data validation** is carried out to confirm the validity of price
statistics at various levels of aggregation, from the initial item-level
price quotes to the basic-heading level and upwards, as well as
comparing household expenditure weights across regions. The process
aligns with current recommendations; see Biggeri and Rao
([2021](#ref-icp2021)), World Bank ([2013](#ref-worldbank2013)) and
European Union/OECD
([2024](#ref-europeanunionEurostatOECDMethodologicalManual2024)) for
more information.

**The validation steps** follow the workflow:

1.  Clean the price quotes, in two steps: [intra-regional
    validation](#sec-intraregional) analyses individual and aggregate
    price quotes within the *same region* and *across regions of the
    same country*. [Inter-regional validation](#sec-interregional)
    compares average prices *across all regions and countries*. Prices
    from other sources need [additional checks](#sec-alternative).
2.  [Check for missing prices](#sec-gappattern) with the gap pattern
    test. This comes after cleaning, because cleaning can create gaps.
3.  [Check the expenditure weights](#sec-exweights).
4.  [Check the estimates at basic-heading level](#sec-tobh).
5.  [Check the results beyond basic-heading level](#sec-beyondbh).

------------------------------------------------------------------------

## 1 Intra-regional validation

Intra-region validation establishes that price collectors within the
*same region* and *across regions of the same country* have priced
products that match the product specifications and that the prices they
have reported are correct. This is done in two stages, which correspond
to the outlier detection of (a) individual prices and (b) average price
aggregates.

### 1.1 Individual price outlier statistics

For each product, a *Price Observation Table* is obtained, containing a
characterisation of the individual product as well as two *individual
price outlier statistics*, the *ratio-to-average price test* and the
*t-value test*; see World Bank ([2013](#ref-worldbank2013)), Table 9.1a
for an extensive example.

**Ratio-to-average price test:** The ratio of an individual price
observation \\i\\, \\P\_{i}\\, of a specific product \\j\\ and the
observed average price for the product, \\\mu_j\\. An observed price
passes this test if the ratio is between 0.5 and 1.5. This simple check
flags potential outlier values without relying on standard deviation,
which can itself be distorted by outliers ([World Bank 2013,
251](#ref-worldbank2013)).

\\ratio-to-average = p\_{ij}/\mu_j\\

**T-value test:** The ratio of the deviation of an individual price
observation from the average reference quantity price for the product
and the standard deviation of the product. To pass the test, the ratio
must be 2.0 or less in absolute terms; any value greater than 2.0 is
suspect because it falls outside the 95% confidence interval.

\\t-val = (p\_{ij} - \mu\_{P_j}) / \sigma\_{P_j}\\

Individual price quotes that do not pass these tests are flagged in the
*Price Observation Table*. The *Price Observation Table* is generated
with the function
[`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md).

------------------------------------------------------------------------

**Example using UK CPI microdata**

The tests compare each price quote with other quotes in the same group.
The data is grouped by region, product and type of shop: prices are
first checked within each region ([Biggeri and Rao 2021](#ref-icp2021)),
and independent shops and chains can charge different prices.

``` r

# Price Observation Table
sample_pot <- uk_cpi |>
  select(region, product_name, shop_type, price) |>
  group_by(region, product_name, shop_type) |>
  valid_pot() |>
  ungroup()

# Display result
sample_pot |>
  head(n = 3) |>
  gt() |>
  tab_header(
    title = md("**Price Observation Table**")
  ) |>
  fmt_number(
    columns = c(ratio_test, t_test),
    decimals = 2
  )
```

| **Price Observation Table** |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|
| region | product_name | shop_type | price | ratio_test | t_test | ratio_test_flag | t_test_flag |
| East Midlands | FLOUR-SELF-RAISING-1.5KG | Multiple | 0.69 | 0.82 | −1.50 | FALSE | FALSE |
| East Midlands | FLOUR-SELF-RAISING-1.5KG | Multiple | 0.90 | 1.07 | 0.61 | FALSE | FALSE |
| East Midlands | FLOUR-SELF-RAISING-1.5KG | Multiple | 1.00 | 1.19 | 1.62 | FALSE | FALSE |

``` r


# Display the distribution of the test statistics
sample_pot |>
  select(ratio_test, t_test) |>
  rename(`Ratio-to-average price test` = ratio_test, `T-value test` = t_test) |>
  pivot_longer(everything()) |>
  mutate(
    is.outlier = case_when(name == "Ratio-to-average price test" & (value < 0.5 | value > 1.5) ~ "Test not passed",
      name == "T-value test" & ((value > 2) | (value < -2)) ~ "Test not passed",
      .default = "Test passed"
    ),
    is.outlier = factor(is.outlier, levels = c("Test passed", "Test not passed"))
  ) |>
  ggplot(aes(x = value, fill = is.outlier)) +
  facet_wrap(~name, scales = "free") +
  geom_histogram(bins = 30) +
  labs(
    title = "Individual price outlier statistics",
    x = "",
    fill = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top") +
  scale_fill_manual(values = c("#a3bbdd", "#2a4691"))
```

![Histograms of the two test statistics for about 38,000 price quotes.
Most quotes lie close to the average price and pass the tests. A small
number of quotes far above the average do not pass; the highest is about
nine times the average
price.](Validation_files/figure-html/uk_pot-1.png)

------------------------------------------------------------------------

### 1.2 Aggregate price statistics

This stage involves identifying extreme values among the average prices
of the products listed in the *Average Price Table*. An extreme value is
defined as an individual price or average price that for a given test
scores a value that falls outside a predetermined critical value and is
built on two *average price outlier statistics*, which are summarised in
the Average Price Table; see World Bank ([2013](#ref-worldbank2013)),
tables 9.2a and 9.2b for an extensive example. The two statistics
contained in this table are the *max-min ratio test* and the
*coefficient-of-variation test*.

**Max-min ratio test:** The ratio between the maximal and minimal
observed price for product \\j\\. Products where the maximal observed
price is more than twice as big as the minimum are flagged

\\max-min~ratio = max(p_j)/min(p_j)\\

**Coefficient-of-variation test:** The standard deviation for the
product expressed as a percentage of the average price for the product.
Products with a coefficient of variation greater than 20% will be
flagged.

\\coefficient~of~variation = \sigma\_{p_j} / \mu\_{p_j}\\

Aggregate price quotes that do not pass these tests are flagged in the
*Average Price Table*. The *Average Price Table* is generated with the
function
[`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md).

------------------------------------------------------------------------

**Example using UK CPI microdata**

``` r

# Average Price Table
sample_apt <- uk_cpi |>
  group_by(region, product_name, shop_type) |>
  valid_apt()

# Display result
sample_apt |>
  ungroup() |>
  head(6) |>
  gt() |>
  tab_header(
    title = md("**Average Price Table**")
  ) |>
  cols_label_with(fn = \(x) gsub("_", " ", x)) |>
  fmt_number(
    columns = -n_obs,
    decimals = 2
  )
```

| **Average Price Table** |  |  |  |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
| region | product name | shop type | n obs | average price | max price | min price | sd price | max min ratio | variation | max min ratio flag | variation flag |
| East Midlands | APPLES-DESSERT-PER KG | Independents | 14 | 2.49 | 3.25 | 1.94 | 0.42 | 1.68 | 0.17 | FALSE | FALSE |
| East Midlands | APPLES-DESSERT-PER KG | Multiple | 18 | 1.91 | 2.60 | 1.05 | 0.41 | 2.48 | 0.21 | TRUE | TRUE |
| East Midlands | APPLES-DESSERT-PER KG | NA | 38 | 2.01 | 2.90 | 0.40 | 0.63 | 7.25 | 0.31 | TRUE | TRUE |
| East Midlands | BANANAS-PER KG | Independents | 20 | 1.61 | 1.77 | 1.51 | 0.11 | 1.17 | 0.07 | FALSE | FALSE |
| East Midlands | BANANAS-PER KG | Multiple | 32 | 0.97 | 1.25 | 0.78 | 0.13 | 1.60 | 0.13 | FALSE | FALSE |
| East Midlands | BANANAS-PER KG | NA | 40 | 1.15 | 1.76 | 0.78 | 0.31 | 2.26 | 0.27 | TRUE | TRUE |

Most groups are flagged. Product definitions in a CPI are broad, and
each product covers cheaper and more expensive varieties. The flags show
where to look first; they do not prove that a price is wrong. Some do
reveal implausible prices: one quote for a one-hour exercise class is
240 pounds, about nine times the average of its group.

### 1.3 Linking validation pipelines for intra-regional validation

The extent of validation required depends on the quality of the
underlying microdata. When working with unconsolidated or raw data, more
extensive revisions may be necessary.

Using the two functions
[`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
and
[`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md),
a simple production pipeline can be set up which operates conditional on
the flags of the different tests.

The example removes price quotes that fail both tests. This is an
automatic replacement for checking each flagged price. If a flagged
price is confirmed as correct, the recommendations differ: World Bank
([2013, 252](#ref-worldbank2013)) still removes prices that fail the
t-value test, while Biggeri and Rao ([2021](#ref-icp2021)) keep correct
prices from the same population as the others.

------------------------------------------------------------------------

**Example using UK CPI microdata**

``` r

# Example for linked production pipeline
sample_irv <- uk_cpi |>
  group_by(region, product_name, shop_type) |>
  # Apply individual price outlier check
  valid_pot() |>
  # Remove price quotes that fail both tests of the Price Observation Table
  filter(!(ratio_test_flag & t_test_flag)) |>
  # Apply Average Price Table checks
  valid_apt()

# Display result
sample_irv |>
  ungroup() |>
  head(6) |>
  gt() |>
  tab_header(
    title = md("**Average Price Table**"),
    subtitle = "After removing flagged price quotes"
  ) |>
  cols_label_with(fn = \(x) gsub("_", " ", x)) |>
  fmt_number(
    columns = -n_obs,
    decimals = 2
  )
```

| **Average Price Table** |  |  |  |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
| After removing flagged price quotes |  |  |  |  |  |  |  |  |  |  |  |
| region | product name | shop type | n obs | average price | max price | min price | sd price | max min ratio | variation | max min ratio flag | variation flag |
| East Midlands | APPLES-DESSERT-PER KG | Independents | 14 | 2.49 | 3.25 | 1.94 | 0.42 | 1.68 | 0.17 | FALSE | FALSE |
| East Midlands | APPLES-DESSERT-PER KG | Multiple | 18 | 1.91 | 2.60 | 1.05 | 0.41 | 2.48 | 0.21 | TRUE | TRUE |
| East Midlands | APPLES-DESSERT-PER KG | NA | 35 | 2.15 | 2.90 | 1.49 | 0.42 | 1.95 | 0.20 | FALSE | FALSE |
| East Midlands | BANANAS-PER KG | Independents | 20 | 1.61 | 1.77 | 1.51 | 0.11 | 1.17 | 0.07 | FALSE | FALSE |
| East Midlands | BANANAS-PER KG | Multiple | 32 | 0.97 | 1.25 | 0.78 | 0.13 | 1.60 | 0.13 | FALSE | FALSE |
| East Midlands | BANANAS-PER KG | NA | 40 | 1.15 | 1.76 | 0.78 | 0.31 | 2.26 | 0.27 | TRUE | TRUE |

------------------------------------------------------------------------

## 2 Inter-regional validation

Inter-regional validation involves verifying prices across all regions
and countries to ensure that average prices are derived from comparable
products and that these products have been accurately priced.

The objective is to confirm that the average prices reflect genuine
comparability of products across countries and regions, and that pricing
accuracy has been maintained.

This is achieved by comparing the average prices of identical products
across multiple countries and identifying extreme values using the
cross-country *standardised price ratio (SPR)*.

For product \\1\\ and country–region \\A\\, the SPR is defined as:

\\SPR\_{1A} = \mu^\*\_{1A} / \left( \prod\_{n = A,\dots, N} \mu^\*\_{1n}
\right)^{\frac{1}{N}} \times 100,\\

where \\\mu^\*\_{1A}\\ represents the **average converted price** of
product \\1\\ in country–region \\A\\, and \\N\\ is the total number of
country–regions. Two conversions are applied to make country–region
prices comparable across countries: exchange rates and Purchasing Power
Parities (PPPs) ([World Bank 2013, 258](#ref-worldbank2013)):

1.  SPRs derived from exchange rate–converted prices are referred to as
    **XR-ratios**.
2.  SPRs based on PPP-converted prices are referred to as
    **PPP-ratios**.

Both types of SPRs are used for validation; however, only PPP-ratios are
employed to measure dispersion. XR-ratios are considered more reliable
during the initial stage of cross-country validation. XR- and PPP-ratios
that fall outside the 80–125 range are flagged as extreme values
requiring verification.

### 2.1 The XR-ratio

The function
[`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
computes the XR-ratio table, where a country–region’s XR price for a
given product is divided by the geometric mean of that product’s price;
see Table 9.3a in ([World Bank 2013, 257](#ref-worldbank2013)).

In the resulting table, the degree of variability can be examined to
identify products and country–region combinations with the highest XR
ratios, that is, those showing the greatest variation across countries.

------------------------------------------------------------------------

**Illustration with invented prices**

The example compares one product in two regions each of three countries.
Prices and exchange rates are invented.

``` r

# Build data
## UK data
uk_irv <- tibble(
  region = c("UK01", "UK02"),
  year = "2018",
  product = 210111,
  average_price = c(1.23, 3.45),
  exchange_rate = 1.1
)

## CZ data
cz_irv <- tibble(
  region = c("CZ01", "CZ02"),
  year = "2018",
  product = 210111,
  average_price = c(4.22, 3.88),
  exchange_rate = .4
)

## DE data
de_irv <- tibble(
  region = c("DE01", "DE02"),
  year = "2018",
  product = 210111,
  average_price = c(1.44, 1.23),
  exchange_rate = 0.9
)

## Combine data
df_xr <- rbind(uk_irv, cz_irv, de_irv)

df_xrr <- df_xr |>
  group_by(year, product) |>
  valid_ratio_xr()

# Display result
df_xrr |>
  gt() |>
  tab_header(
    title = md("**XR-ratio Table**"),
    subtitle = md("Example for one product, **UK, CZ, DE**")
  ) |>
  fmt_number(
    columns = -c(year, product),
    decimals = 1
  )
```

| **XR-ratio Table** |  |  |  |
|----|----|----|----|
| Example for one product, **UK, CZ, DE** |  |  |  |
| region | average_price | exchange_rate | xr_ratio |
| 2018 - 210111 |  |  |  |
| UK01 | 1.2 | 1.1 | 82.6 |
| UK02 | 3.5 | 1.1 | 231.7 |
| CZ01 | 4.2 | 0.4 | 103.1 |
| CZ02 | 3.9 | 0.4 | 94.8 |
| DE01 | 1.4 | 0.9 | 79.1 |
| DE02 | 1.2 | 0.9 | 67.6 |

------------------------------------------------------------------------

### 2.2 The PPP-ratio

The next stage of data validation employs Purchasing Power Parities
(PPPs) to convert national product prices into a common currency,
enabling comparison through PPP-ratios. The PPPs are estimated from the
same prices with the CPD method, so prices may be missing for some
products and regions. The table is meant for the products of one basic
heading.

This procedure is implemented using the
[`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
function, which calculates the PPP-ratio; see Table 9.3b in ([World Bank
2013, 258](#ref-worldbank2013)). The coefficient of variation is used to
assess variability across products and countries; coefficients exceeding
33% are considered extreme and may indicate the need for further
verification of the underlying data.

Within each block, PPP-ratios—computed as the PPP-converted price
divided by the geometric mean of the product price—reflect the degree of
variability both across country-regions and across products.

The country variation coefficient (row measure) represents the standard
deviation of product PPPs within country-regions, thereby identifying
countries exhibiting the greatest price variability. Conversely, the
product variation coefficient (column measure) represents the standard
deviation of PPP-ratios across country-regions, highlighting products
with the most significant cross-country variation.

------------------------------------------------------------------------

**Illustration with invented prices**

The example uses the prices from the previous example and adds a second
product with random prices.

``` r

# Add a second product with random prices
set.seed(123)
df_xr2 <- rbind(
  df_xr,
  df_xr |> mutate(
    product = product + 10,
    average_price = average_price + runif(3, 1, 2)
  )
) |>
  select(-exchange_rate)

# Calculations
df_out <- df_xr2 |>
  valid_ratio_ppp()

# Display result
df_out |>
  gt() |>
  tab_header(
    title = md("**PPP-ratio Table**"),
    subtitle = md("Example for two products, **UK, CZ, DE**")
  ) |>
  fmt_number(
    columns = -c(year, product),
    decimals = 1
  ) |>
  sub_missing(
    columns = everything(),
    rows = everything(),
    missing_text = ""
  )
```

[TABLE]

------------------------------------------------------------------------

## 3 Validation of alternative data sources

When official data required for the calculation of sPPPs are
unavailable, alternative data sources are employed. Examples include
historical price quotations obtained from private insurers’ websites and
other relevant non-official datasets.

The use of alternative data sources depends on the type and availability
of data and may vary across cases and countries. Validation of such
sources follows two main steps:

- **Plausibility validation**
- **Statistical validation**

**Plausibility validation** assesses the credibility of the identified
data source and the reasonableness of the information it contains. This
process involves cross-referencing data with additional alternative or
official sources. Once the numerically most credible source is
identified, its plausibility is further verified through expert
consultation with project counterparts, researchers, and—most
importantly—the national statistical offices (NSOs) of the respective
countries. Only data sources deemed credible by experts proceed to the
next stage of processing.

**Statistical validation** encompasses the analytical checks described
in this vignette. However, depending on the nature, structure, and
completeness of the alternative data source, the extent of statistical
validation may be limited—or, in exceptional cases, not feasible. In
such instances, greater emphasis is placed on expert-led plausibility
validation to ensure the integrity of the data used.

## 4 Gap Pattern Test

In price microdata, not every product is priced in every region. If
prices are missing at random, the estimates mainly become less precise.
If they are missing systematically, the estimated price levels can be
biased.[^1] The gap pattern test helps to tell these cases apart ([Auer
2026](#ref-auergap)).

Run the test on the cleaned prices, because removing outliers can itself
create gaps.

- [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
  calculates the *gap pattern coefficient* \\G\\. It measures whether
  prices are missing more often for products that react strongly to the
  regional price level. \\G = 0\\ means that there is no systematic
  relationship.
- [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
  tests the null hypothesis \\H_0\\ that there is no systematic
  relationship. It spreads the same number of missing prices at random
  over all products and regions many times, and compares the observed
  \\G\\ with the results.

Both functions need one row for each product and region, with `NA` for
missing prices, and a price level for each region, which is estimated
with
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).
Products with fewer than three prices are left out; argument
`min_prices` changes this limit. Weights for the products are optional
(`weights_gpc`).

------------------------------------------------------------------------

**Example using UK CPI microdata**

All products in `uk_cpi` are priced in all regions. If products are also
separated by the type of shop, some of them are no longer available
everywhere.

``` r

# Average prices by product, type of shop and region, after removing outliers
shop_prices <- uk_cpi |>
  group_by(region, product, shop_type) |>
  valid_pot() |>
  ungroup() |>
  filter(
    !(ratio_test_flag & t_test_flag),
    !is.na(shop_type)
  ) |>
  mutate(product = paste(product, shop_type)) |>
  summarise(price = mean(price), .by = c(product, region)) |>
  # A product priced in one region only cannot be compared
  filter(n() > 1, .by = product) |>
  # Add missing prices as NA
  complete(product, region)

# Add the regional price levels
shop_prices <- shop_prices |>
  left_join(estim_cpd(shop_prices), by = "region")

# Gap pattern test
set.seed(123)
gpt_result <- valid_gpt(shop_prices)

# Display result
gpt_result
#> $coefficient
#> [1] -0.01701
#> 
#> $p_value
#> [1] 0.8292
```

The coefficient is small, and the test does not reject \\H_0\\: the gaps
show no systematic pattern.

The [UK
example](https://amannj.github.io/OECDsppps/articles/UK-example.html)
also shows a case with a systematic pattern, and how it affects the
sPPPs.

With very few products, the test cannot reject \\H_0\\, even if the
pattern is systematic. See the documentation of
[`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md).

------------------------------------------------------------------------

## 5 Expenditure weights validation

In line with World Bank ([2013, 285](#ref-worldbank2013)),
within-country basic-heading expenditures and shares are reviewed for
the following:

- Completeness – ensuring that, with few exceptions, expenditures are
  recorded for every basic heading.
- Plausibility – comparing per capita values and expenditure shares
  across basic headings.
- Temporal consistency – examining the coherence of expenditure
  breakdowns across different years.

The review process includes the following checks:

- Calculating total and per capita expenditure values, deriving
  expenditure shares, and comparing these shares across countries, using
  Table 10.1 as a reference ([World Bank 2013,
  286](#ref-worldbank2013)).
- Comparing minimum, maximum, and median values at the basic-heading
  level to identify potential anomalies or inconsistencies.

Function
[`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
can be used to check for outliers in the household expenditure shares.
The function calculates the median, maximum, and minimum expenditure
shares for each basic heading across regions and identifies potential
outliers based on the max-median and median-min ratios. The limit of 25
for the max-median ratio follows World Bank ([2013,
287](#ref-worldbank2013)); using the same limit for the median-min ratio
is a choice of this package.

``` r

# Compare the expenditure shares of each basic heading across regions
est_result <- uk_hhe |>
  group_by(coicop) |>
  valid_est(exp_weight = "expenditure_share")

# Display result
est_result |>
  # Show the headings with the largest differences
  arrange(desc(max_median_ratio)) |>
  head(5) |>
  gt() |>
  tab_header(
    title = md("**Household Expenditure Validation**"),
    subtitle = md("UK regions, 2023: five categories with the highest max-median ratio")
  ) |>
  cols_label_with(fn = \(x) gsub("_", " ", x)) |>
  fmt_number(
    columns = -c(coicop, n_obs),
    decimals = 3
  )
```

| **Household Expenditure Validation** |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|
| UK regions, 2023: five categories with the highest max-median ratio |  |  |  |  |  |  |  |  |
| coicop | n obs | max weight | median weight | min weight | max median ratio | median min ratio | max median ratio flag | median min ratio flag |
| 04.5.3 | 12 | 0.009 | 0.001 | 0.000 | 12.464 | 16.540 | FALSE | FALSE |
| 04.1 | 12 | 0.131 | 0.043 | 0.026 | 3.082 | 1.614 | FALSE | FALSE |
| 10 | 12 | 0.029 | 0.013 | 0.006 | 2.295 | 2.259 | FALSE | FALSE |
| 09.2 | 12 | 0.012 | 0.006 | 0.001 | 2.014 | 6.091 | FALSE | FALSE |
| 02.2 | 12 | 0.028 | 0.014 | 0.009 | 1.977 | 1.623 | FALSE | FALSE |

## 6 Validation at basic-heading level

The validation at the basic-heading level concerns the reliability of
the CPD estimates as well as their cross-sectional comparability.

### 6.1 Dikhanov tables for validation at basic-heading level

This step ensures that prices are consistent not only within basic
headings but also at the aggregate level *across* basic headings. This
can, for example, help address cross-country measurement inconsistency.
This is done using Dikhanov tables ([World Bank 2013,
261–67](#ref-worldbank2013)), which consist of:

- Summary information (PPPs, SDs, price level) by region for the
  aggregate;
- CPD residuals and product variation coefficients for products within
  basic headings.

The Dikhanov table facilitates the comparison of PPPs across basic
headings; plausible variations in PPPs are expected across regions. Such
variations would indicate that, say, alcoholic beverages in region A are
x% higher than in region B. The CPD residuals help ensure that the
aggregate PPP variations are not driven by certain basic headings, or
isolated products therein, but are more reflective of common price-level
differences across regions. Extreme values can be identified based on
CPD residuals and PPP ratio threshold values described in
[Table 1](#tbl-thresholds); see also ([World Bank 2013,
261](#ref-worldbank2013)).

| CPD residuals | PPP-ratios | Flag |
|----|----|----|
| Between −0.25 and 0.25 | Between 78 and 128 | OK |
| Between −0.75 and −0.25 or 0.25 and 0.75 | Between 47 and 78 or 128 and 212 | *Flag 1* |
| Between −2.0 and −0.75 or 0.75 and 2.0 | Between 14 and 47 or 212 and 739 | **Flag 2** |
| Less than −2.0 or greater than 2.0 | Less than 14 or greater than 739 | ***Flag 3*** |

Table 1: Threshold values: CPD residuals and PPP-ratios

The example below produces Dikhanov tables with
[`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
for two basic headings of the sample data. Argument `heading` names the
column that contains the basic headings, and `select_headings` selects
two of them. By default, the function returns one table for each
heading.

``` r

dikhanov <- valid_dikhanov(
  data = sampledata_prices,
  region = "region",
  product = "product",
  price = "price",
  heading = "heading",
  select_headings = c("heading_1", "heading_3")
)

names(dikhanov)
#> [1] "heading_1" "heading_3"
```

The package `gt` can show all headings in one table.
[`opt_interactive()`](https://gt.rstudio.com/reference/opt_interactive.html)
makes the table interactive: select a heading to close or open it. The
format follows [Table 1](#tbl-thresholds): *Flag 1* is light and in
italics, **Flag 2** is dark and in bold, and ***Flag 3*** is dark, in
bold and in italics.

``` r

# Put both headings in one table
dikhanov_table <- dikhanov |>
  bind_rows(.id = "heading") |>
  mutate(
    Product = coalesce(variable, as.character(product)),
    is_residual = is.na(variable)
  ) |>
  select(heading, Product, is_residual, starts_with("region"), sd_product)

# Display result
dikhanov_table |>
  gt(groupname_col = "heading") |>
  cols_hide(is_residual) |>
  fmt_number(decimals = 2) |>
  fmt_integer(rows = Product == "n_products") |>
  sub_missing(missing_text = "") |>
  # Flag 1: light colour and italic
  tab_style_body(
    style = list(cell_fill("#fbd3a8"), cell_text(style = "italic")),
    columns = starts_with("region"), rows = is_residual,
    fn = \(x) abs(x) > 0.25 & abs(x) <= 0.75
  ) |>
  # Flag 2: dark colour and bold
  tab_style_body(
    style = list(cell_fill("#e88b5a"), cell_text(weight = "bold")),
    columns = starts_with("region"), rows = is_residual,
    fn = \(x) abs(x) > 0.75 & abs(x) <= 2
  ) |>
  # Flag 3: dark colour, bold and italic
  tab_style_body(
    style = list(
      cell_fill("#e88b5a"),
      cell_text(weight = "bold", style = "italic")
    ),
    columns = starts_with("region"), rows = is_residual,
    fn = \(x) abs(x) > 2
  ) |>
  # Product names in grey, so that they differ from the summary rows
  tab_style(
    style = cell_text(color = "#5c6770"),
    locations = cells_body(columns = Product, rows = is_residual)
  ) |>
  cols_label_with(fn = \(x) gsub("_", " ", x)) |>
  cols_width(Product ~ px(160), everything() ~ px(90)) |>
  opt_interactive(
    use_compact_mode = TRUE, use_sorting = FALSE, use_pagination = FALSE
  )
```

The prices of the sample data are random. This is why most residuals are
highlighted. The [UK
example](https://amannj.github.io/OECDsppps/articles/UK-example.html)
shows the tables for real prices.

In World Bank ([2013, 261–67](#ref-worldbank2013)), a table for a single
basic heading is called a *Quaranta table*, and a Dikhanov table covers
the products of many basic headings in one regression.
[`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
can also produce such a table, if `heading` names a column with the same
value for all products:

``` r

dikhanov_total <- sampledata_prices |>
  mutate(all_headings = "Total") |>
  valid_dikhanov(heading = "all_headings")

# Display result: the summary rows of the table with all 25 products
dikhanov_total[["Total"]] |>
  filter(!is.na(variable)) |>
  select(variable, starts_with("region"), sd_product) |>
  gt() |>
  cols_label_with(fn = \(x) gsub("_", " ", x)) |>
  fmt_number(decimals = 2) |>
  fmt_integer(rows = variable == "n_products") |>
  sub_missing(missing_text = "")
```

[TABLE]

### 6.2 Visual validation at basic-heading level

This section introduces visual tools to examine the basic-heading PPPs
*within* and *across* regions. This helps identify the regions or
headings which may require further review of the underlying data ([World
Bank 2013, 279](#ref-worldbank2013)).

#### 6.2.1 Within country validation

Function
[`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md)
plots the distribution of the sPPPs and highlights potential outliers.
The example below estimates sPPPs for each basic heading of the sample
data and uses narrower cutoffs than the default.

``` r

# Estimate sPPPs for each basic heading, then plot the results
sampledata_prices |>
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  valid_outlier_plot(
    title = "sPPPs by basic heading, adjusted cutoffs",
    # Adjust bins (default is 70)
    bins = 20,
    # Adjust outlier cutoffs (default is 1.5 and 0.5)
    outlier_cutoffs = c(1.2, 0.8)
  )
```

![Histogram of 25 sPPPs from five basic headings. Eleven values lie
between 0.8 and 1.2 and are shown in a light colour. The remaining
values, between about 0.4 and 2.1, are highlighted in a dark
colour.](Validation_files/figure-html/unnamed-chunk-11-1.png)

Use `facet_var` to add facets, which is particularly useful to compare
distributions of price indices by year, region, or product category. The
example below compares the distributions in two periods.

``` r

# Estimate sPPPs, then plot the results
sampledata_multi_period |>
  # Apply `estim_cpd()` to each period
  group_by(period) |>
  group_modify(~ estim_cpd(.x)) |>
  # Outlier plot
  valid_outlier_plot(
    title = "sPPPs outlier with adjusted outlier cutoffs by period",
    facet_var = "period",
    # Adjust number of facet columns (default is 2)
    facet_ncol = 2,
    # Adjust bins (default is 70)
    bins = 10,
    # Adjust outlier cutoffs (default is 1.5 and 0.5)
    outlier_cutoffs = c(1.1, 0.9)
  )
```

![Two histograms of the sPPPs of five regions, one for each period. In
both periods, most sPPPs lie outside the cutoffs 0.9 and 1.1 and are
highlighted.](Validation_files/figure-html/unnamed-chunk-12-1.png)

Function
[`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md)
can also be used to quickly check for price index changes between
periods, as shown below.

``` r

# Estimate sPPPs, then plot the changes
sampledata_multi_period |>
  # Apply `estim_cpd()` to each period
  group_by(period) |>
  group_modify(~ estim_cpd(.x)) |>
  # Pivot data and calculate the change between the periods
  pivot_wider(values_from = "sppp", names_from = "period") |>
  mutate(d_sppp = period_2 / period_1) |>
  # Outlier plot
  valid_outlier_plot(
    sppp = "d_sppp",
    title = "sPPPs outlier, intertemporal changes",
    # Adjust outlier cutoffs (default is 1.5 and 0.5)
    outlier_cutoffs = c(1.05, 0.95)
  )
```

![Histogram of the change in the sPPPs of five regions between two
periods. All changes lie outside the cutoffs 0.95 and 1.05 and are
highlighted.](Validation_files/figure-html/unnamed-chunk-13-1.png)

#### 6.2.2 Cross-country validation

Box plots should be used to visualise the Price Level Index (PLI), which
is the ratio of a purchasing power parity (PPP) conversion factor to the
corresponding market exchange rate between two countries by country and
by basic heading.

## 7 Validation beyond basic-heading level

This step of validation concerns the joint validation of PPPs and
expenditure weights ([World Bank 2013, 287](#ref-worldbank2013)). The
objective is to check whether there is a problem with the basic-headings
PPPs and expenditures, or, in case the data are valid, there is an
estimation issue.

The Paasche-Laspeyres spread (PLS) is the ratio of the larger to the
smaller of the Paasche and the Laspeyres index of two regions ([Hill
2011](#ref-hillLinkingRegionsInternational2011)). A value of 1 means
that both indices are equal. Large values point to outliers in either
the sPPPs or the expenditure weights of the two regions, and the basic
headings of these regions should be examined. For comparisons between
countries, World Bank ([2013, 289](#ref-worldbank2013)) counts the pairs
with a spread above 2. Differences between regions of the same country
are usually much smaller.

The Paasche-Laspeyres spread is calculated as

\\PLS\_{jk}^S = \frac{max(P_P^{jk}, P_L^{jk})}{min(P_P^{jk},
P_L^{jk})}\\

The PLS can be calculated using the function
[`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md)
as described below.

``` r

# Obtain CPD estimates with estim_cpd, and join weights
cpd_oecd <- sampledata_prices |>
  dplyr::select(heading, region, product, price) |>
  group_by(heading) |>
  group_modify(~ {
    estim_cpd(.x,
      region = "region",
      product = "product",
      price = "price",
      output = "sPPP"
    )
  }) |>
  ungroup() |>
  left_join(
    sampledata_weights[, c("region", "heading", "exp_weight")] |>
      distinct(region, heading, .keep_all = TRUE),
    by = c("heading", "region")
  )


# Calculate the PLS
pls_result <- valid_pls(
  data = cpd_oecd,
  region = "region",
  heading = "heading",
  sppp = "sppp",
  exp_weight = "exp_weight"
) 

# Display result
pls_result |>
  head(n = 5) |>
  gt() |>
  tab_header(
    title = md("**Paasche-Laspeyres Spread**"),
    subtitle = md("Example for sample data")
  ) |>
  fmt_number(
    decimals = 2
  ) |>
  tab_source_note(source_note = md(
    "*Note*: Only first 5 observations shown."
  ))
```

| **Paasche-Laspeyres Spread** |  |  |  |  |
|----|----|----|----|----|
| Example for sample data |  |  |  |  |
| base_region | region | laspeyres_index | paasche_index | paasche_laspeyres_spread |
| region_1 | region_1 | 1.00 | 1.00 | 1.00 |
| region_1 | region_2 | 0.63 | 0.53 | 1.19 |
| region_1 | region_3 | 0.82 | 0.80 | 1.02 |
| region_1 | region_4 | 0.94 | 0.88 | 1.07 |
| region_1 | region_5 | 0.48 | 0.35 | 1.38 |
| *Note*: Only first 5 observations shown. |  |  |  |  |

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

Hill, Robert J. 2011. *Linking the Regions in the International
Comparisons Program at Basic Heading Level and at Higher Levels of
Aggregation*. No. 90626. World Bank.
<https://documents.worldbank.org/pt/publication/documents-reports/documentdetail/860281468157762500>.

World Bank. 2013. *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank. <https://doi.org/10.1596/978-0-8213-9728-2>.

[^1]: This assessment is particularly important when deriving PPPs from
    existing price microdata, where products are not necessarily
    observed in every region, rather than from dedicated PPP surveys
    based on a predefined list of comparable items. While randomly
    missing observations primarily reduce estimation efficiency,
    systematically missing observations may bias the estimated price
    levels. GEKS estimates are also more sensitive to missing
    observations than CPD estimates, making diagnostic tools for
    assessing data completeness particularly valuable when applying the
    GEKS methodology ([Auer 2026](#ref-auergap)).
