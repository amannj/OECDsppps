# OECDsppps 

Development version.

# Version `0.1.0`

### New names

The same thing now has the same name in all functions and data sets. All names are lower case,
without spaces or dots.

Old argument names still work in this version and give a warning. Old column names no longer work.

**Arguments** (the default is the column with the same name):

| Function | Old | New |
|---|---|---|
| `estim_cpd()` | `base.region` | `base_region` |
| `estim_index_link()` | `product_heading`, `sPPP`, `weights` | `heading`, `sppp`, `exp_weight` |
| `index_laspeyres()`, `index_paasche()`, `index_fisher()`, `index_geks()`, `valid_pls()` | `product`, `ppp_bh`, `exp_wght` | `heading`, `sppp`, `exp_weight` |
| `valid_pot()`, `valid_apt()` | `price_quote` | `price` |
| `valid_ratio_ppp()` | `product_code` | `product` |
| `valid_est()` | `shares` | `exp_weight` |
| `valid_dikhanov()` | `product_heading`, `product_heading_comparison` | `heading`, `select_headings` |
| `valid_outlier_plot()` | `sPPPs` | `sppp` |
| `valid_gpc()`, `valid_gpt()` | `item`, `price_level`, `sensitivity_weights`, `gpc_weight` | `product`, `sppp`, `weights_sensitivity`, `weights_gpc` |

The defaults of `valid_ratio_xr()` and `valid_ratio_ppp()` are now `"average_price"`, `"exchange_rate"`,
`"year"` and `"region"`.

**Output:**

| Function | Old | New |
|---|---|---|
| `estim_cpd()` | `sPPP`, `Number of products per region` | `sppp`, `n_products` |
| `estim_cpd()`, list | `Regression output`, `Residuals` | `regression`, `residuals` |
| `estim_index_link()` | `product`, `ppp_bh`, `exp_wght` | `heading`, `sppp`, `exp_weight` |
| `valid_pot()` | `Ratio-to-average price test`, `T-value test` | `ratio_test`, `t_test` |
| `valid_apt()` | `Number of observations`, `Average price of product`, `Maximum price of product`, `Minimum price of product`, `Standard deviation` | `n_obs`, `average_price`, `max_price`, `min_price`, `sd_price` |
| `valid_apt()` | `Max-min ratio`, `Coefficient of variation` | `max_min_ratio`, `variation` |
| `valid_ratio_xr()` | `XR-ratio` | `xr_ratio` |
| `valid_ratio_ppp()` | `VC Product` | `variation` |
| `valid_est()` | `Nobs`, `Maximum expenditure share`, `Median expenditure share`, `Minimum expenditure share` | `n_obs`, `max_weight`, `median_weight`, `min_weight` |
| `valid_est()` | `Max-median ratio`, `Median-min ratio` | `max_median_ratio`, `median_min_ratio` |
| `valid_dikhanov()`, rows | `sPPP`, `STD 2`, `No. of items priced` | `sppp`, `sd_region`, `n_products` |
| `valid_dikhanov()`, columns | `STD 1`, `Items per region` | `sd_product`, `n_regions` |
| `valid_gpc()`, list | `Sensitivity Index`, `Gap Pattern Coefficient` | `sensitivity`, `coefficient` |
| `valid_gpt()`, list | `Gap Pattern Coefficient`, `Gap Pattern Coefficient p-value` | `coefficient`, `p_value` |

Columns that ended in ` FLAG` now end in `_flag`, for example `ratio_test_flag`. `valid_dikhanov()` no longer
returns `Items/Countries`, which repeated `n_regions` for each product. `valid_gpc()` returns the coefficient as
a number instead of a table.

**Data sets:**

| Data set | Old | New |
|---|---|---|
| `sampledata_weights`, `sampledata_multi_period` | `exp_wght` | `exp_weight` |
| `uk_cpi`, `uk_hhe` | `Year`, `Region` | `year`, `region` |
| `uk_cpi` | `Date of quote`, `Product code`, `Product description` | `date`, `product`, `product_name` |
| `uk_cpi` | `Reference quantity price`, `Reference quantity`, `Unit of reference quantity` | `price`, `reference_quantity`, `reference_unit` |
| `uk_cpi` | `Price observed`, `Quantity observed`, `Unit of observed quantity` | `observed_price`, `observed_quantity`, `observed_unit` |
| `uk_cpi` | `Shop identifier`, `Type of shop` | `shop`, `shop_type` |

### Data and vignettes

- `uk_cpi` now contains price quotes for 57 products in 12 regions for 2023. Sales, flagged
quotes and quotes with an end date are removed. Units are text instead of numbers
- `uk_hhe` now contains 58 expenditure categories for 2023. `expenditure_share` is the share of
a category in the expenditure of a region. Before, it was the share of a region in UK expenditure.
Column `coicop_4d` is renamed to `coicop` because it also contains 3-digit codes
- New vignette `UK-example`: from price quotes to subnational PPPs for the UK
- New vignette `DuckDB`: larger-than-memory data, including scanner data in Parquet files. The same code runs on a
data frame and on a database table
- Alternative Software vignette: new examples for Excel, Stata, SDMX, and for calling the package from Python. The SAS
example now reads the table that is described in the text
- All vignettes use the same style for tables and charts. Dikhanov tables are
interactive and highlight large residuals; the format of the residuals shows the flags
- In all examples, statistics are first calculated and stored, and then displayed in a separate step
- Implementation vignette starts with a short example and a list of terms
- Validation vignette uses `uk_cpi` for the price tests, grouped by region, product and type of shop, and `uk_hhe` for the
expenditure shares. Price quotes are only removed if they fail both tests, as in the UK example
- The gap pattern test is shown with `uk_cpi` instead of invented data: with real gaps, and with
prices removed on purpose
- Implementation and Validation vignettes check for missing prices after the price quotes are cleaned
- The Estimation vignette starts with the basic use of each function and compares all results with
`pricelevels` in one table at the end
- The Estimation vignette can be built without the package `pricelevels`

### Databases

- `estim_cpd()` and `valid_dikhanov()` accept database tables. The average prices are calculated in
the database, and only the averages are loaded

### Error messages

- All functions name the columns that are not found in the data
- Functions that need data in memory return a clear error for database tables

### Documentation

- All help pages describe their arguments in the same way and list the returned values
- New examples for `valid_pls()`, `valid_ratio_xr()` and `valid_ratio_ppp()`; the examples of
`estim_index_link()` and `valid_outlier_plot()` now run
- Help pages and vignettes explain where the methods follow the manuals of the International Comparison Program, and
where they differ
- Data set pages list all columns in the same format
- Corrected column names and numbers of rows on the data set pages
- The package logo is now a hexagon.

### Changes that affect results

- `valid_gpc()` and `valid_gpt()` follow the version of December 2026 of Auer (2026):
    - the test spreads the missing prices at random over all pairs of regions and items; before,
    missingness was permuted across items
    - replicates that are as extreme as the observed coefficient count towards the p-value
    - missingness is the share, not the number, of missing prices
    - new argument `min_prices`: items need at least three prices
    - the weight of an item no longer depends on its number of missing prices, and the weight of a
    pair of items or regions is the sum of their weights
    - items with identical prices have a sensitivity of 0
    - the result is `NA` when the coefficient is not defined
- `estim_cpd()` leaves regions without prices out of the regional average
- `valid_pot()`: `rta` sets both the lower (`rta`) and the upper limit (`2 - rta`)
- `valid_pot()` and `valid_apt()` ignore missing prices

### Bug fixes

- `estim_cpd()` accepts any column name, works with `weights_cpd` and duplicate region-product
pairs, and supports `base_region`: a region, or `"national"` for the average
price of each product pooled over regions
- `valid_dikhanov()` accepts missing prices, duplicate price quotes and any column name, and
no longer prints its result when it is assigned
- `estim_index_link()` and `valid_gpt()` no longer write objects to the global environment
- `valid_outlier_plot()` shows the selected cutoffs in the legend
- Index functions return an error for duplicate region/product pairs and for PPPs of zero
- All functions work without loading other packages first
- `valid_pot()` returns a t-value of 0 and no flag when all prices in a group are identical
([#11](https://github.com/amannj/OECDsppps/issues/11))
- `valid_ratio_ppp()` calculates the PPP-ratios separately for each year
- `valid_ratio_ppp()` estimates the PPPs with `estim_cpd()`. Before, ratios were distorted if prices were missing. Results
for complete data do not change
- `valid_dikhanov()` assigns the correct product heading to each table, and the
overall standard deviation no longer includes the number of items
- `index_geks_jevons()` returns an error when two regions have no products in common
- Fix the comparison with `pricelevels` in the Estimation vignette

------------

# Version `0.0.0.9`

Introducing the "Gap Pattern" tests ([Auer, 2026](https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf)).

### Additions

- The "Gap Pattern Coefficient" and "Gap Pattern Test" ([Auer, 2026](https://www.uni-trier.de/fileadmin/fb4/prof/VWL/EWF/Research_Papers/2026-09.pdf)) 
are implemented via the functions `valid_gpc()` and `valid_gpt()`, respectively;
a detailed discussion of the testing suit is provided in [Validation >> Gap Pattern Test](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-gappattern).

### Bugs and other fixes

- Options to set cutoffs in `valid_pot()` ([#15](https://github.com/amannj/OECDsppps/issues/15)),
updated references ([#14](https://github.com/amannj/OECDsppps/issues/14)), explanation on
how to use `group_modify()` with `estim_cpd()` updated references ([#12](https://github.com/amannj/OECDsppps/issues/12))

- Improved documentation and vignette

------------

# Version `0.0.0.8`

Big housekeeping: Streamline documentation, vignettes, simplify and harmonise function names and parameters, grammar, etc.

### Additions

- Added numbers of observations to `valid_est()`
- Add sample data sets `sampledata_prices()`, `sampledata_weights()` and `sampledata_multi_period()`
- Add lifecycle with experimental badge
- Improved error messages and warning/error message handling for `estim_index_link()` and index functions
- COICOP 2018 - COICOP 1999 correspondence table `correspondence_coicop18_coicop99()` 
and ECOICOP 2016 - COICOP 2018 correspondence table `correspondence_ecoicop16_coicop18()`

### Bug fixes

- Fix `estim_cpd()` in [#8](https://github.com/amannj/OECDsppps/issues/8)

------------

# Version `0.0.0.7`

Complete estimation and validation pipelines and improve visualisation 

### Additions

- Add  functions `valid_outlier_plot()`, `valid_dikhanov()` and `estim_index_link()` to complete the 
validation and estimation pipelines
- Rename functions `valid_ratio_ppp()` and `valid_ratio_xr()` and fix naming inconsistencies
- Update [implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html) to describe 
complete sPPPs production pipeline describing the use of `estim_index_link()`
- Improve visualisation of package vignette

------------

# Version `0.0.0.6`

Add index calculation functions, description of using `OECDsppps` in Python and SAS, 
better implementation description

### Additions

- Add functions `index_laspeyres()`, `index_paasche()`, `index_fisher()` 
and `index_geks()` for estimating subnational PPPs using Laspeyres, Paasche, 
Fischer and Gini-Éltetö-Köves-Szulc (GEKS) price indices 
- Add [description](https://amannj.github.io/OECDsppps/articles/altSoftware.html) data
 on using `OECDsppps` in Python and SAS
- Update [implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html) vignette

------------

# Version `0.0.0.5`

Validate household expenditure data and add Laspeyres, Paasche, Fisher and GEKS index calculation

### Additions

- Add function to validate household expenditure data `valid_est()`
- Add a snippet of UK [Regional household final consumption expenditure](https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions) data

------------

# Version `0.0.0.4`

CPD regression update, checks for basic-heading CPD regression outputs and household 
expenditure weights, add OECD Territorial correspondence table and various bug fixes

### Additions

- OECD Territorial correspondence table  `oecd_tl`
- Option to run `estim_cpd()` with price-region pair duplicates in raw data 
using option `weights = 'raw'`
- Validation checks for CPD regression output and household expenditure 
weights 

### Bug fixes

- Fixed names in `ecoicop16_names`
- Fixed bugs in `estim_cpd()` and `valid_PPPratio()`

------------

# Version `0.0.0.3`

Completing estimation procedure for basic headings

### Additions

- Add COICOP reference classification table `ecoicop16_names`
- Add option to output residuals for CPD regression `estim_cpd()`
- Describe workflow to derive initial CPD regression results at basic-heading level in [vignettes/Implementation](https://amannj.github.io/OECDsppps/articles/Implementation.html)

### Bug fixes

- Fixed bug(s) in `estim_cpd()`


------------

# Version `0.0.0.2`

Initial estimation and extending validation

### Additions

- Estimation vignette section: *Estimation of item-level prices to basic heading level*
- Validation vignette section: *Validation at basic-heading level*
- Implementation vignette section: *Overview*

### Improvements

  - Readability of vignettes
  - Fix function bindings to pass checks
  - Fix `uk_cpi`: Region names; harmonise COICOP code formats  
    

------------

# Version `0.0.0.1`

Initial validation

### Additions

  - Validation vignette sections: 
  *Intra-regional validation*,
  *Inter-regional validation* and
  *Validation of alternative data sources*
  














