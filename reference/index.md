# Package index

## Validation

Functions for validating data and price estimates and indices

- [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md)
  : The "Average Price Table"
- [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
  : Dikhanov Table
- [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
  : The "Expenditure Shares Table"
- [`valid_pls()`](https://amannj.github.io/OECDsppps/reference/valid_pls.md)
  : The Paasche-Laspeyres spread
- [`valid_outlier_plot()`](https://amannj.github.io/OECDsppps/reference/valid_outlier_plot.md)
  : sPPPs outlier plot
- [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
  : The "Price Observation Table"
- [`valid_ratio_ppp()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_ppp.md)
  : The "PPP-ratio Tables"
- [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md)
  : The "XR-ratio Tables"
- [`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
  : Gap Pattern Coefficient
- [`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
  : Gap Pattern Test

## Estimation at basic-heading level

Functions for estimating price indices at basic-heading level

- [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
  : The Country Product Dummy (CPD) regression model
- [`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
  : CPD estimation to index calculation linking function

## Estimation beyond the basic-heading level

Functions for calculating multilateral price indices following the
Gini-Éltetö-Köves-Szulc (GEKS) method

- [`index_fisher()`](https://amannj.github.io/OECDsppps/reference/index_fisher.md)
  : The Fisher price index
- [`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
  : The Gini-Éltetö-Köves-Szulc (GEKS) price index
- [`index_geks_jevons()`](https://amannj.github.io/OECDsppps/reference/index_geks_jevons.md)
  : The GEKS-Jevons index
- [`index_laspeyres()`](https://amannj.github.io/OECDsppps/reference/index_laspeyres.md)
  : The Laspeyres price index
- [`index_paasche()`](https://amannj.github.io/OECDsppps/reference/index_paasche.md)
  : The Paasche price index

## Concordance and reference tables

A selection of concordance and reference tables to facilitate the
creation of subnational PPPs

- [`correspondence_coicop18_coicop99`](https://amannj.github.io/OECDsppps/reference/correspondence_coicop18_coicop99.md)
  : COICOP 2018 - COICOP 1999 correspondence table
- [`correspondence_ecoicop16_coicop18`](https://amannj.github.io/OECDsppps/reference/correspondence_ecoicop16_coicop18.md)
  : ECOICOP 2016 - COICOP 2018 correspondence table
- [`correspondence_ecoicop_bh`](https://amannj.github.io/OECDsppps/reference/correspondence_ecoicop_bh.md)
  : ECOICOP 2016 - Eurostat PPP Basic Headings correspondence table
- [`ecoicop16_names`](https://amannj.github.io/OECDsppps/reference/ecoicop16_names.md)
  : Classification of Individual Consumption According to Purpose
  (ECOICOP 16)
- [`oecd_tl`](https://amannj.github.io/OECDsppps/reference/oecd_tl.md) :
  OECD Territorial correspondence table

## Sample data

Sample data to illustrate the functionality of OECDsppps

- [`uk_cpi`](https://amannj.github.io/OECDsppps/reference/uk_cpi.md) :
  UK CPI microdata extract
- [`uk_hhe`](https://amannj.github.io/OECDsppps/reference/uk_hhe.md) :
  UK Regional Household Final Consumption Expenditure data extract
- [`sampledata_prices`](https://amannj.github.io/OECDsppps/reference/sampledata_prices.md)
  : Sample price quotes
- [`sampledata_weights`](https://amannj.github.io/OECDsppps/reference/sampledata_weights.md)
  : Sample expenditure shares
- [`sampledata_multi_period`](https://amannj.github.io/OECDsppps/reference/sampledata_multi_period.md)
  : Sample price quotes and expenditure for a generic, multi-period
  sample
