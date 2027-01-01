# Changelog

## Version `0.1.0`

#### New names

The same thing now has the same name in all functions and data sets. All
names are lower case, without spaces or dots.

Old argument names still work in this version and give a warning. Old
column names no longer work.

**Arguments** (the default is the column with the same name):

| Function | Old | New |
|----|----|----|
| [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md) | `base.region` | `base_region` |
| [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md) | `product_heading`, `sPPP`, `weights` | `heading`, `sppp`, `exp_weight` |
| [`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md), [`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md), [`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md), [`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md), [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md) | `product`, `ppp_bh`, `exp_wght` | `heading`, `sppp`, `exp_weight` |
| [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md), [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md) | `price_quote` | `price` |
| [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md) | `product_code` | `product` |
| [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md) | `shares` | `exp_weight` |
| [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md) | `product_heading`, `product_heading_comparison` | `heading`, `select_headings` |
| [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md) | `sPPPs` | `sppp` |
| [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md), [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md) | `item`, `price_level`, `sensitivity_weights`, `gpc_weight` | `product`, `sppp`, `weights_sensitivity`, `weights_gpc` |

The defaults of
[`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
and
[`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
are now `"average_price"`, `"exchange_rate"`, `"year"` and `"region"`.

**Output:**

| Function | Old | New |
|----|----|----|
| [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md) | `sPPP`, `Number of products per region` | `sppp`, `n_products` |
| [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md), list | `Regression output`, `Residuals` | `regression`, `residuals` |
| [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md) | `product`, `ppp_bh`, `exp_wght` | `heading`, `sppp`, `exp_weight` |
| [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md) | `Ratio-to-average price test`, `T-value test` | `ratio_test`, `t_test` |
| [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md) | `Number of observations`, `Average price of product`, `Maximum price of product`, `Minimum price of product`, `Standard deviation` | `n_obs`, `average_price`, `max_price`, `min_price`, `sd_price` |
| [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md) | `Max-min ratio`, `Coefficient of variation` | `max_min_ratio`, `variation` |
| [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md) | `XR-ratio` | `xr_ratio` |
| [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md) | `VC Product` | `variation` |
| [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md) | `Nobs`, `Maximum expenditure share`, `Median expenditure share`, `Minimum expenditure share` | `n_obs`, `max_weight`, `median_weight`, `min_weight` |
| [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md) | `Max-median ratio`, `Median-min ratio` | `max_median_ratio`, `median_min_ratio` |
| [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md), rows | `sPPP`, `STD 2`, `No. of items priced` | `sppp`, `sd_region`, `n_products` |
| [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md), columns | `STD 1`, `Items per region` | `sd_product`, `n_regions` |
| [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md), list | `Sensitivity Index`, `Gap Pattern Coefficient` | `sensitivity`, `coefficient` |
| [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md), list | `Gap Pattern Coefficient`, `Gap Pattern Coefficient p-value` | `coefficient`, `p_value` |

Columns that ended in `FLAG` now end in `_flag`, for example
`ratio_test_flag`.
[`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
no longer returns `Items/Countries`, which repeated `n_regions` for each
product.
[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
returns the coefficient as a number instead of a table.

**Data sets:**

| Data set | Old | New |
|----|----|----|
| `sampledata_weights`, `sampledata_multi_period` | `exp_wght` | `exp_weight` |
| `uk_cpi`, `uk_hhe` | `Year`, `Region` | `year`, `region` |
| `uk_cpi` | `Date of quote`, `Product code`, `Product description` | `date`, `product`, `product_name` |
| `uk_cpi` | `Reference quantity price`, `Reference quantity`, `Unit of reference quantity` | `price`, `reference_quantity`, `reference_unit` |
| `uk_cpi` | `Price observed`, `Quantity observed`, `Unit of observed quantity` | `observed_price`, `observed_quantity`, `observed_unit` |
| `uk_cpi` | `Shop identifier`, `Type of shop` | `shop`, `shop_type` |

#### Data and vignettes

- `uk_cpi` now contains price quotes for 57 products in 12 regions
  for 2023. Sales, flagged quotes and quotes with an end date are
  removed. Units are text instead of numbers
- `uk_hhe` now contains 58 expenditure categories for 2023.
  `expenditure_share` is the share of a category in the expenditure of a
  region. Before, it was the share of a region in UK expenditure. Column
  `coicop_4d` is renamed to `coicop` because it also contains 3-digit
  codes
- New vignette `UK-example`: from price quotes to subnational PPPs for
  the UK
- New vignette `DuckDB`: larger-than-memory data, including scanner data
  in Parquet files. The same code runs on a data frame and on a database
  table
- Alternative Software vignette: new examples for Excel, Stata, SDMX,
  and for calling the package from Python. The SAS example now reads the
  table that is described in the text
- All vignettes use the same style for tables and charts. Dikhanov
  tables are interactive and highlight large residuals; the format of
  the residuals shows the flags
- In all examples, statistics are first calculated and stored, and then
  displayed in a separate step
- Implementation vignette starts with a short example and a list of
  terms
- Validation vignette uses `uk_cpi` for the price tests, grouped by
  region, product and type of shop, and `uk_hhe` for the expenditure
  shares. Price quotes are only removed if they fail both tests, as in
  the UK example
- The gap pattern test is shown with `uk_cpi` instead of invented data:
  with real gaps, and with prices removed on purpose
- Implementation and Validation vignettes check for missing prices after
  the price quotes are cleaned
- The Estimation vignette starts with the basic use of each function and
  compares all results with `pricelevels` in one table at the end
- The Estimation vignette can be built without the package `pricelevels`

#### Databases

- [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  and
  [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
  accept database tables. The average prices are calculated in the
  database, and only the averages are loaded

#### Error messages

- All functions name the columns that are not found in the data
- Functions that need data in memory return a clear error for database
  tables

#### Documentation

- All help pages describe their arguments in the same way and list the
  returned values
- New examples for
  [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md),
  [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
  and
  [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md);
  the examples of
  [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
  and
  [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md)
  now run
- Help pages and vignettes explain where the methods follow the manuals
  of the International Comparison Program, and where they differ
- Data set pages list all columns in the same format
- Corrected column names and numbers of rows on the data set pages
- The package logo is now a hexagon.

#### Changes that affect results

- [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
  and
  [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
  follow the version of December 2026 of Auer (2026):
  - the test spreads the missing prices at random over all pairs of
    regions and items; before, missingness was permuted across items
  - replicates that are as extreme as the observed coefficient count
    towards the p-value
  - missingness is the share, not the number, of missing prices
  - new argument `min_prices`: items need at least three prices
  - the weight of an item no longer depends on its number of missing
    prices, and the weight of a pair of items or regions is the sum of
    their weights
  - items with identical prices have a sensitivity of 0
  - the result is `NA` when the coefficient is not defined
- [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  leaves regions without prices out of the regional average
- [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md):
  `rta` sets both the lower (`rta`) and the upper limit (`2 - rta`)
- [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
  and
  [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md)
  ignore missing prices

#### Bug fixes

- [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  accepts any column name, works with `weights_cpd` and duplicate
  region-product pairs, and supports `base_region`: a region, or
  `"national"` for the average price of each product pooled over regions
- [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
  accepts missing prices, duplicate price quotes and any column name,
  and no longer prints its result when it is assigned
- [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
  and
  [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
  no longer write objects to the global environment
- [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md)
  shows the selected cutoffs in the legend
- Index functions return an error for duplicate region/product pairs and
  for PPPs of zero
- All functions work without loading other packages first
- [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
  returns a t-value of 0 and no flag when all prices in a group are
  identical ([\#11](https://github.com/amannj/OECDsppps/issues/11))
- [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
  calculates the PPP-ratios separately for each year
- [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
  estimates the PPPs with
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).
  Before, ratios were distorted if prices were missing. Results for
  complete data do not change
- [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
  assigns the correct product heading to each table, and the overall
  standard deviation no longer includes the number of items
- [`index_geks_jevons()`](https://amannj.github.io/OECDsppps/reference/index_geks_jevons.md)
  returns an error when two regions have no products in common
- Fix the comparison with `pricelevels` in the Estimation vignette

------------------------------------------------------------------------

## Version `0.0.0.9`

Introducing the “Gap Pattern” tests ([Auer,
2026](https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf)).

#### Additions

- The “Gap Pattern Coefficient” and “Gap Pattern Test” ([Auer,
  2026](https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf))
  are implemented via the functions
  [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
  and
  [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md),
  respectively; a detailed discussion of the testing suit is provided in
  [Validation \>\> Gap Pattern
  Test](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-gappattern).

#### Bugs and other fixes

- Options to set cutoffs in
  [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
  ([\#15](https://github.com/amannj/OECDsppps/issues/15)), updated
  references ([\#14](https://github.com/amannj/OECDsppps/issues/14)),
  explanation on how to use
  [`group_modify()`](https://dplyr.tidyverse.org/reference/group_map.html)
  with
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  updated references
  ([\#12](https://github.com/amannj/OECDsppps/issues/12))

- Improved documentation and vignette

------------------------------------------------------------------------

## Version `0.0.0.8`

Big housekeeping: Streamline documentation, vignettes, simplify and
harmonise function names and parameters, grammar, etc.

#### Additions

- Added numbers of observations to
  [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
- Add sample data sets
  [`sampledata_prices()`](https://amannj.github.io/OECDsppps/reference/sampledata_prices.md),
  [`sampledata_weights()`](https://amannj.github.io/OECDsppps/reference/sampledata_weights.md)
  and
  [`sampledata_multi_period()`](https://amannj.github.io/OECDsppps/reference/sampledata_multi_period.md)
- Add lifecycle with experimental badge
- Improved error messages and warning/error message handling for
  [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
  and index functions
- COICOP 2018 - COICOP 1999 correspondence table
  [`correspondence_coicop18_coicop99()`](https://amannj.github.io/OECDsppps/reference/correspondence_coicop18_coicop99.md)
  and ECOICOP 2016 - COICOP 2018 correspondence table
  [`correspondence_ecoicop16_coicop18()`](https://amannj.github.io/OECDsppps/reference/correspondence_ecoicop16_coicop18.md)

#### Bug fixes

- Fix
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  in [\#8](https://github.com/amannj/OECDsppps/issues/8)

------------------------------------------------------------------------

## Version `0.0.0.7`

Complete estimation and validation pipelines and improve visualisation

#### Additions

- Add functions
  [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md),
  [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
  and
  [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
  to complete the validation and estimation pipelines
- Rename functions
  [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
  and
  [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
  and fix naming inconsistencies
- Update
  [implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html)
  to describe complete sPPPs production pipeline describing the use of
  [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
- Improve visualisation of package vignette

------------------------------------------------------------------------

## Version `0.0.0.6`

Add index calculation functions, description of using `OECDsppps` in
Python and SAS, better implementation description

#### Additions

- Add functions
  [`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md),
  [`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md),
  [`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md)
  and
  [`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
  for estimating subnational PPPs using Laspeyres, Paasche, Fischer and
  Gini-Éltetö-Köves-Szulc (GEKS) price indices
- Add
  [description](https://amannj.github.io/OECDsppps/articles/altSoftware.html)
  data on using `OECDsppps` in Python and SAS
- Update
  [implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html)
  vignette

------------------------------------------------------------------------

## Version `0.0.0.5`

Validate household expenditure data and add Laspeyres, Paasche, Fisher
and GEKS index calculation

#### Additions

- Add function to validate household expenditure data
  [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
- Add a snippet of UK [Regional household final consumption
  expenditure](https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions)
  data

------------------------------------------------------------------------

## Version `0.0.0.4`

CPD regression update, checks for basic-heading CPD regression outputs
and household expenditure weights, add OECD Territorial correspondence
table and various bug fixes

#### Additions

- OECD Territorial correspondence table `oecd_tl`
- Option to run
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  with price-region pair duplicates in raw data using option
  `weights = 'raw'`
- Validation checks for CPD regression output and household expenditure
  weights

#### Bug fixes

- Fixed names in `ecoicop16_names`
- Fixed bugs in
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  and `valid_PPPratio()`

------------------------------------------------------------------------

## Version `0.0.0.3`

Completing estimation procedure for basic headings

#### Additions

- Add COICOP reference classification table `ecoicop16_names`
- Add option to output residuals for CPD regression
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
- Describe workflow to derive initial CPD regression results at
  basic-heading level in
  [vignettes/Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html)

#### Bug fixes

- Fixed bug(s) in
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)

------------------------------------------------------------------------

## Version `0.0.0.2`

Initial estimation and extending validation

#### Additions

- Estimation vignette section: *Estimation of item-level prices to basic
  heading level*
- Validation vignette section: *Validation at basic-heading level*
- Implementation vignette section: *Overview*

#### Improvements

- Readability of vignettes
- Fix function bindings to pass checks
- Fix `uk_cpi`: Region names; harmonise COICOP code formats

------------------------------------------------------------------------

## Version `0.0.0.1`

Initial validation

#### Additions

- Validation vignette sections: *Intra-regional validation*,
  *Inter-regional validation* and *Validation of alternative data
  sources*
