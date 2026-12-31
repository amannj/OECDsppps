
# OECDsppps

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Consumer prices differ between the regions of a country. `OECDsppps` estimates these
differences as subnational Purchasing Power Parities (sPPPs), using the item-level price
microdata that statistical offices collect for the consumer price index (CPI).

These CPI microdata are typically not collected for regional price comparisons: 
prices are missing, products differ, and expenditure weights are published at 
another level of detail.

`OECDsppps` therefore covers the whole path from price quotes to regional price levels, with
checks at each stage, building and expanding on international recommendations whenever
applicable ([World Bank 2013](https://doi.org/10.1596/978-0-8213-9728-2);
[Biggeri and Rao 2021](https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf);
[European Union/OECD 2024](https://doi.org/10.2785/384854)):

1. Validate price quotes, missing-price patterns and expenditure weights
2. Estimate sPPPs for each basic heading (a group of similar granular products 
   with no corresponding expenditure weights) with the
   Country-Product-Dummy (CPD) method
3. Validate these estimates
4. Aggregate them to one price level per region with the GEKS method

The steps, methods and test limits follow the manuals of the International Comparison Program (ICP) for
subnational PPPs and for comparisons between countries. The help pages and articles say where they differ. The
gap pattern test for missing prices is an additional check.

The functions for item-level prices also work with tables in a database. Users run the same functions, and
the calculations take place in the database. Large data sets, such as scanner data, therefore do not need to
fit into memory.

The package was developed for the project
[Towards measuring purchasing power parity across OECD regions](https://www.oecd.org/en/about/projects/towards-a-better-measuring-of-subnational-consumer-prices-and-purchasing-parity.html).

## Installation

This package is under development and not yet available on CRAN.
Install the development version with [devtools](https://CRAN.R-project.org/package=devtools):

``` r
devtools::install_github("amannj/OECDsppps")
```

## Example

``` r
library(OECDsppps)
library(dplyr)

sampledata_prices |>
  # Estimate sPPPs for each basic heading
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup() |>
  # Add expenditure weights and aggregate
  estim_index_link(sampledata_weights) |>
  index_geks()
```

## Documentation

- [Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html): start here
  for an overview of all steps, the main terms and the functions
- [Validation](https://amannj.github.io/OECDsppps/articles/Validation.html): checks of prices,
  expenditure weights and sPPPs
- [Estimation](https://amannj.github.io/OECDsppps/articles/Estimation.html): estimation of sPPPs for
  basic headings, and their aggregation
- [Example: UK regions](https://amannj.github.io/OECDsppps/articles/UK-example.html): the complete
  workflow, from price quotes to sPPPs with official data
- [Alternative Software](https://amannj.github.io/OECDsppps/articles/altSoftware.html): using the package
  with Excel, Python, SAS, Stata or SDMX data
- [Larger-than-memory data](https://amannj.github.io/OECDsppps/articles/DuckDB.html): large data sets, such
  as scanner data, in a DuckDB database

## Related packages

[`pricelevels`](https://CRAN.R-project.org/package=pricelevels) provides a wide range of price index
methods for spatial comparisons. `OECDsppps` focuses on the workflow around the estimation. Where both packages
provide the same method, their results agree to within 1e-10; see the
[comparison](https://amannj.github.io/OECDsppps/articles/Estimation.html#sec-pricelevels).

[`PriceIndices`](https://CRAN.R-project.org/package=PriceIndices) provides price index methods for comparisons
over time, in particular for scanner data.

Both packages take vectors or data frames in memory (tested with `pricelevels` 1.5.0 and `PriceIndices` 0.3.2).
`OECDsppps` also accepts [database tables](https://amannj.github.io/OECDsppps/articles/DuckDB.html) for the
validation of item-level prices and the estimation of sPPPs, so it can be used with scanner data that do not fit
into memory.
