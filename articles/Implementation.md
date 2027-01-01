# Implementation

``` r

library(OECDsppps)
library(dplyr)
```

## Overview

This vignette is the starting point for new users. It explains the main
terms, the steps from price quotes to subnational PPPs (sPPPs), and
which functions to use at each step.

The package can also be used with [Excel, Python, SAS or
Stata](https://amannj.github.io/OECDsppps/articles/altSoftware.html),
and with larger-than-memory data in a
[database](https://amannj.github.io/OECDsppps/articles/DuckDB.html).

### A first example

The example starts with synthetic price quotes for five regions and five
basic headings, and ends with one index number for each pair of regions:

``` r

sampledata_prices |>
  # Estimate sPPPs for each basic heading
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup() |>
  # Add expenditure weights
  estim_index_link(sampledata_weights) |>
  # Aggregate to one index for each pair of regions
  index_geks() |>
  filter(base_region == "region_1")
```

| base_region | region   | geks_index |
|:------------|:---------|-----------:|
| region_1    | region_1 |  1.0000000 |
| region_1    | region_2 |  0.5915305 |
| region_1    | region_3 |  0.7920511 |
| region_1    | region_4 |  0.9108145 |
| region_1    | region_5 |  0.4122347 |

An index of 0.59 for region 2 means that its price level is 59% of the
price level of region 1. For the complete workflow with official data,
continue with [Example: UK
regions](https://amannj.github.io/OECDsppps/articles/UK-example.html).

### Terms used in this package

| Term | Meaning |
|----|----|
| sPPP | Subnational purchasing power parity: the price level of a region relative to other regions of the same country |
| COICOP | International classification of household expenditure by purpose, for example `01.1.1` for bread and cereals |
| Basic heading | A group of similar products; the lowest level for which expenditure weights are available |
| CPD | Country-Product-Dummy method: a regression that estimates sPPPs from item-level prices, used within basic headings |
| GEKS | Gini-Éltetö-Köves-Szulc method: an index that combines basic headings with expenditure weights, so that direct and indirect comparisons of regions agree |

### Methodology

This vignette provides a fully documented production pipeline,
describing the data, processing, validation, aggregation and estimation
of the multiple data sources for the purpose of constructing subnational
PPPs in the testing countries. Data processing, validation, aggregation,
and estimation follow the international recommendations whenever
applicable ([World Bank 2013](#ref-worldbank2013); [European Union/OECD
2024](#ref-europeanunionEurostatOECDMethodologicalManual2024); [Biggeri
and Rao 2021](#ref-icp2021)).

In particular, the CPD-GEKS approach is recommended for producing
subnational PPPs by the ICP ([Biggeri and Rao 2021](#ref-icp2021)), and
has also been used by Istat, Italy’s National Statistical Office, that
produces experimental subnational PPP statistics ([Istat
2026](#ref-Istat)).

Upon validation of the raw data,[^1] the approach follows a two-step
procedure ([Figure 1](#fig-aggregation)):

1.  Estimation of price parities at the basic-heading level using the
    regional extension of the Country-Product-Dummy (CPD) method
    ([Summers 1973](#ref-summers1973international)). Basic-heading
    aggregation with CPD is recommended by the ICP ([Biggeri and Rao
    2021](#ref-icp2021)) as it is better-suited to handling missing
    price observations in the underlying price microdata than GEKS
    ([Auer 2026](#ref-auergap)).

2.  Aggregation of BH-level parities into higher-level indices using the
    Gini-Éltetö-Köves-Szulc (GEKS) method, a multilateral index
    construction technique that ensures transitivity, in combination
    with household final consumption expenditure data as a weighting
    structure for household final consumption PPPs ([Biggeri and Rao
    2021](#ref-icp2021)).

![Two steps. First, aggregation to basic headings with the
Country-Product-Dummy method. Second, aggregation beyond basic headings
with expenditure weights and the GEKS method, after
validation.](figures/cpd_geks.png)

Figure 1: Estimation and aggregation steps of subnational purchasing
power parities

To seamlessly combine the two estimation steps, `OECDsppps` provides the
option to impute missing basic-heading subnational PPPs. A complete
stylised workflow is described in section [Putting it all
together](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-combined).

### The complete implementation pipeline

The implementation pipeline covers the country-level data validation,
the aggregation and estimation of subnational Purchasing Power Parities
and the harmonisation of these estimates to make sPPP indicators
comparable across countries ([Table 1](#tbl-implementation)). The
individual steps are described below in more detail.

Only the raw data validation, which derives a standard structure across
all testing countries, remains country- and dataset-specific.

| Steps | Counterpart | `OECDsppps` integration |
|----|----|----|
| **1** Raw data processing | OECD or country | \- |
| **2** Raw data validation | OECD or country | [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md), [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md), [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md), [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md), [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md), [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md), [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md) |
| **3** Estimation at basic-heading level | OECD or country | [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md), [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md) |
| **4** Validation of estimation at basic-heading level | OECD or country | [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md), [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md) |
| **5** Estimation beyond the basic-heading level | OECD | [`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md), [`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md), [`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md), [`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md) |
| **6** Validation of estimation beyond the basic-heading level | OECD | [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md), [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md) |

Table 1: Implementation pipeline

  

## 1 Raw data processing

The objective of the raw data processing is to derive a standard
structure across all testing countries. Data are sourced primarily from
official CPI programmes of National Statistical Offices (NSOs) and are
country-specific. Consequently, data cleaning is country- and
data-specific, and is typically the most time-consuming part of the
initial data work, as data can be available at different levels of
granularity (spatial and product-related), content (available variables
and information), and coverage (e.g., products, types of activity,
etc.).

The data processing takes the raw (unprocessed) CPI microdata. It
ensures that product characteristics, as well as the observed quantities
and measurement units of the observed price quotes, are harmonised,
enabling a like-for-like comparison of products across regions. See
[Table 2](#tbl-example) for a stylised example based on ([Weinand and
Auer 2020](#ref-weinand2020)).

| Region | Outlet | Quantity observed | Measurement unit of observed quantity | Product characteristics | Price observed |
|----|----|----|----|----|----|
| A | Supermarket | 1 | Kilograms | “Bens, basmati, bag” | 1.69 |
| C | Supermarket | 500 | Grams | “Ben’s, basmati, bulk” | 0.79 |
| B | Supermarket | 0.5 | Kilograms | “Ben, basm., bulk” | 0.69 |

Table 2: Example of consumer price microdata based on Weinand and Auer
([2020](#ref-weinand2020))

In addition to harmonising the individual price quotes, initial data
processing also classifies the individual items or products according to
their respective COICOP subclasses. Once a common structure is
established, harmonised data processing using `OECDsppps` commences with
the data validation.

## 2 Raw data validation

Data validation is carried out to confirm the validity of price
statistics at various levels of aggregation, from the initial item-level
price quotes to the basic-heading level and upwards, as well as
comparing household expenditure weights across regions.

The raw data validation has three steps. Each is described in the
[Validation
vignette](https://amannj.github.io/OECDsppps/articles/Validation.html).

1.  **Clean the price quotes.** This step detects outliers among single
    price quotes and average prices.
    - [Intra-regional
      validation](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-intraregional)
      analyses individual and aggregate price quotes within the same
      region and across regions of the same country, with
      [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
      and
      [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md).
    - [Inter-regional
      validation](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-interregional)
      compares average prices across all regions and countries, with
      [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
      and
      [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md).
    - Prices from [alternative data
      sources](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-alternative)
      are checked at this stage, too.
2.  **Check for missing prices.** Systematically missing prices may bias
    the sPPPs. The [gap pattern
    test](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-gappattern)
    is implemented in
    [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
    and
    [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md).
    It is applied after cleaning, because removing price quotes can
    itself create gaps.
3.  **Check the expenditure weights.**
    [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
    [compares the
    weights](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-exweights)
    across regions.

## 3 Estimation at basic-heading level

The first step is the [estimation of basic headings using item-level
prices](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-step1).
There, price data are aggregated up to the level of basic headings,
generally without the use of expenditure weights.

This first estimation step is carried out using
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
with argument `output = "Full"`, which summarises the key information of
the estimated CPD model. It provides the ‘Regression output’ as well as
the individual ‘Residuals’ of the CPD regression; see [Example
4](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-example4)
in the [Estimation
vignette](https://amannj.github.io/OECDsppps/articles/Estimation.html).

## 4 Validation of estimation at basic-heading level

[Validation at the basic-heading
level](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-tobh)
concerns the reliability of the CPD estimates as well as their
cross-sectional comparability. The numerical validation is carried out
using [Dikhanov
tables](https://amannj.github.io/OECDsppps/articles/Validation.html#dikhanov-tables-for-validation-at-basic-heading-level),
and the [visual
validation](https://amannj.github.io/OECDsppps/articles/Validation.html#visual-validation-at-basic-heading-level)
is done by way of plotting.

Functions used at this stage are:
[`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md),
[`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md).

## 5 Estimation beyond the basic-heading level

### 5.1 Data preparation for index calculations

Some products, such as used cars, can be assumed to cost the same in
every region, and CPI microdata often leaves them out. Leaving them out
of the index overstates regional price differences: if 9 of 10
sub-classes have uniform prices and only the tenth is included, the
whole class appears to vary as much as that one. Add the missing
sub-classes with an sPPP of 1.

Function
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
serves as a “link” from the first CPD steps towards the second GEKS step
of the index calculation. It combines the CPD estimates with the
corresponding household expenditure weights (typically at the
basic-heading level corresponding to the 4-digit COICOP classes) and
identifies missing CPD-price-household-weight pairs. It also provides
the option to fill in missing basic-heading PPPs with a value given by
the user, thereby producing a complete CPD-price-household-weight
matrix, which is needed for the second GEKS aggregation step.[^2]

### 5.2 Index calculations

The [Gini-Éltetö-Köves-Szulc index
(GEKS)](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-geks)
method is recommended for aggregating above the basic-heading level for
international and inter-regional comparisons, as it satisfies the
necessary properties for multilateral comparisons. It corresponds to the
geometric average of the [Fisher
index](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-fisher),
which, in turn, incorporates the
[Laspeyres](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-laspeyres)
and the
[Paasche](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-paasche)
index.

Functions used at this stage are:
[`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md),
[`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md),
[`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md),
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md).

## 6 Validation of subnational PPPs beyond the basic-heading level

Two validation functions are used for validation of subnational PPPs
beyond the basic-heading level:

- [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md),
  which plots the distribution of the sPPPs and highlights potential
  outliers
- [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md),
  which calculates the Paasche-Laspeyres spread ([Hill
  2011](#ref-hillLinkingRegionsInternational2011)).

  
  

------------------------------------------------------------------------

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

Istat. 2026. *Consumer Spatial Price Indices*.
<https://www.istat.it/en/experimental-statistic/consumer-spatial-price-indices/>.

Summers, Robert. 1973. “International Price Comparisons Based Upon
Incomplete Data.” *Review of Income and Wealth* 19 (1): 1–16.
<https://doi.org/10.1111/j.1475-4991.1973.tb00870.x>.

Weinand, Sebastian, and Ludwig von Auer. 2020. “Anatomy of Regional
Price Differentials: Evidence from Micro-Price Data.” *Spatial Economic
Analysis* 15 (4): 413–40.
<https://doi.org/10.1080/17421772.2020.1729998>.

World Bank. 2013. *Measuring the Real Size of the World Economy: The
Framework, Methodology, and Results of the International Comparison
Program (ICP)*. World Bank. <https://doi.org/10.1596/978-0-8213-9728-2>.

[^1]: See section
    [Validation](https://amannj.github.io/OECDsppps/articles/Validation.html)
    of this package.

[^2]: Function
    [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
    only provides an option to impute missing CPD price estimates for
    existing household weights. The alternative scenario, where CPD
    estimates exist for categories with non-existing household weights,
    is not considered.
