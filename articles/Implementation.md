# Implementation

``` r

library(OECDsppps)
```

## Overview

### Methodology

This vignette provides a fully documented production pipeline,
describing the data, processing, validation, aggregation and estimation
of the multiple data sources for the purpose of constructing subnational
PPPs in the testing countries. Data processing, validation, aggregation,
and estimation follow the international recommendations whenever
applicable ([World Bank 2013](#ref-worldbank2013); [European Union/OECD
2024](#ref-europeanunionEurostatOECDMethodologicalManual2024); [ICP
2021](#ref-icp2021)).

In particular, the CPD-GEKS approach is recommended for producing
subnational PPPs by the ICP ([ICP 2021](#ref-icp2021)), and has also
been used by Istat, Italy’s National Statistical Office, that produces
experimental subnational PPP statistics ([Istat 2026](#ref-Istat)).

Upon validation of the raw data,[^1] the approach follows a two-step
procedure ([Figure 1](#fig-aggregation)):

1.  Estimation of price parities at the basic-heading level using the
    regional extension of the Country-Product-Dummy (CPD) method
    ([Summers 1973](#ref-summers1973international)). Basic-heading
    aggregation with CPD is recommended by the ICP ([ICP
    2021](#ref-icp2021)) as it is better-suited to handling missing
    price observations in the underlying price microdata than GEKS
    ([Auer 2026](#ref-auergap)).[^2]

2.  Aggregation of BH-level parities into higher-level indices using the
    Gini-Éltetö-Köves-Szulc (GEKS) method, a multilateral index
    construction technique that ensures transitivity, in combination
    with household final consumption expenditure data as a weighting
    structure for household final consumption PPPs ([ICP
    2021](#ref-icp2021)).

![](figures/cpd_geks.png)

Figure 1: Estimation and aggregation steps of subnational purchasing
power parities

To seamlessly combine the two estimation steps, `OECDsppps` provides the
option to impute missing basic-heading subnational PPPs. A complete
stylised workflow is described in section [Putting it all
together](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-combined).

### The complete implementation pipeline

`OECDsppps` is available in R, but section [Alternative
Software](https://amannj.github.io/OECDsppps/articles/altSoftware.html)
discusses how the package can be integrated into a Python or SAS
workflow.

The implementation pipeline covers the country-level data validation,
the aggregation and estimation of subnational Purchasing Power Parities
and the harmonisation of these estimates to make sPPP indicators
comparable across countries ([Table 1](#tbl-implementation)). The
individual steps are described below in more detail.

Only the raw data validation, which derives a standard structure across
all testing countries, remains country- and dataset-specific. The
individual stages of the production pipeline are discussed in the
subsequent paragraphs, together with the various functions used for the
calculation of the subnational price indices.

| Steps | Counterpart | `OECDsppps` integration |
|----|----|----|
| **1** Raw data processing | OECD or country | \- |
| **2** Raw data validation | OECD or country | [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md), [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md), [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md), [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md), [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md), [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md), [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md) |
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

The **first step of the raw data validation** is to assess the
completeness of the underlying item-level price microdata, as
systematically missing price quotes may bias the estimation of
subnational PPPs.[^3]

Functions used at this stage are:
[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
and `valid_cpt()`, and are described in are described in more detail in
the [Validation
vignette](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-gappattern).

The **second step of the raw data validation** covers the analysis of
item-level prices within regions and involves outlier detection of
single price quotes and average price aggregates. The two validation
steps taken at this stage are described in the [Validation
vignette](https://amannj.github.io/OECDsppps/articles/Validation.html):

- [Intra-regional
  validation](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-intraregional)
  analyses individual and aggregate price quotes within the same region
  and across regions of the same country.
- [Inter-regional
  validation](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-interregional)
  performs prices validation across all regions and countries, ensuring
  that average prices are based on comparable products in regions across
  countries and that products have been accurately priced.

In case alternative data sources are used, the correspondig raw data
[validation of alternative data
sources](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-alternative)
is also carried out at this stage.

Functions used at this stage are:
[`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md),
[`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md),
[`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md),
[`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md),
[`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md),
and are described in are described in more detail in the [Validation
vignette](https://amannj.github.io/OECDsppps/articles/Validation.html).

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
cross-sectional comparability. The *numerical validation* is carried out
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

CPI microdata typically does not contain price quotes for all COICOP
categories, including the ones for which cross-regional uniform prices
can be assumed, such as, for example, for used cars. However, removing
products that are subject to uniform prices from the estimation will
artificially inflate the price variation for any present category.
Consider the example where a generic COICOP class contains 10
sub-classes, of which 9 are subject to uniform prices while one
sub-class is subject to price variations. If the 9 uniform sub-classes
were to be removed from the sPPPs calculation, the remaining sub-class
with regional price variation would artificially inflate the price
variation of the entire class. It is therefore necessary to artificially
include uniform prices for all sub-aggregates contained within the
respective higher aggregate for which sPPPs are estimated.

Function
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
serves as a “link” from the first CPD steps towards the second GEKS step
of the index calculation. It combines the CPD estimates with the
corresponding household expenditure weights (typically at the
basic-heading level corresponding to the 4-digit COICOP classes) and
identifies missing CPD-price-household-weight pairs. It also provides
the option to fill in missing basic-heading PPPs with a value given by
the user, thereby producing a complete CPD-price-household-weight
matrix, which is needed for the second GEKS aggregation step.[^4]

### 5.2 Index calculations

The [Gini-Éltetö-Köves-Szulc index
(GEKS)](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-geks)
method is recommended for aggregating above the basic-heading level for
international and inter-regional comparisons, as it satisfies the
necessary properties for multilateral comparisons. It corresponds to the
geometric average of the [Fisher
index](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-fisher),
which, in turn, incorporates the
[Laspeyres](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-geks)
and the
[Paasche](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-geks)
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
  which produces some simple validation plots to check subnational PPP
  estimates for potential outliers
- [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md),
  which calculates the Paasche-Laspeyres spread ([Hill
  2011](#ref-hillLinkingRegionsInternational2011)).

  
  

------------------------------------------------------------------------

## References

Auer, Ludwig von. 2026. *The Gap Pattern Coefficient: Diagnosing
Missing-Data Bias in Multilateral Price Level Measurement*. (Trier).
<https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf>.

European Union/OECD. 2024. *Eurostat-OECD Methodological Manual on
Purchasing Power Parities (2023 Edition)*. OECD Publishing, Paris.
<https://doi.org/10.2785/384854>.

Hill, Robert J. 2011. *Linking the Regions in the International
Comparisons Program at Basic Heading Level and at Higher Levels of
Aggregation*. No. 90626. World Bank.
<https://documents.worldbank.org/pt/publication/documents-reports/documentdetail/860281468157762500>.

ICP. 2021. *A Guide to the Compilation of Subnational Purchasing Power
Parities (PPPs)*.
<https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf>.

Istat. 2026. *Consumer Spatial Price Indices*.
<https://www.istat.it/en/experimental-statistic/consumer-spatial-price-indices/>.

Summers, Robert. 1973. “International Price Comparisons Based Upon
Incomplete Data.” *Review of Income and Wealth* 19 (1): 1–16.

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

[^2]: This is particularly important when deriving PPPs from existing
    price microdata, where not all products are observed in every
    region, rather than from dedicated PPP surveys based on a
    pre-specified list of comparable items. In particular, GEKS
    price-level estimates are intrinsically more sensitive to missing
    observations than those obtained through CPD and therefore
    diagnostic tools for assessing data completeness are especially
    valuable for GEKS-based price-level estimates ([Auer
    2026](#ref-auergap)).

[^3]: This assessment is particularly important when deriving PPPs from
    existing price microdata, where products are not necessarily
    observed in every region, rather than from dedicated PPP surveys
    based on a predefined list of comparable items. In particular, GEKS
    estimates are inherently more sensitive to missing observations than
    CPD estimates, making diagnostic tools for assessing data
    completeness especially valuable when applying the GEKS methodology
    ([Auer 2026](#ref-auergap)).

[^4]: Function
    [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
    only provides an option to impute missing CPD price estimates for
    existing household weights. The alternative scenario, where CPD
    estimates exist for categories with non-existing household weights
    is not considered.
