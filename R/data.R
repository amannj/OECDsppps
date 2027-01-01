#' UK CPI Microdata Extract
#'
#' A subset of the official UK CPI microdata published by the United
#' Kingdom Office for National Statistics (ONS). It contains price quotes for 57
#' products in 12 regions, collected in February, May, August and November 2023.
#'
#' The products belong to ten expenditure categories for which the ONS publishes
#' regional expenditure; see [uk_hhe].
#'
#' Only regular prices that passed all ONS checks are included. The following price
#' quotes were removed:
#' - quotes with a price of zero, which means that no price was collected;
#' - quotes that were not validated automatically (`validity` other than 3);
#' - quotes with any entry in `indicator_box`, for example sales, recoveries from
#'   sales, and changes in the product or its weight;
#' - quotes with an end date (`end_date` other than 999999);
#' - quotes from catalogue collections, which do not belong to a region.
#'
#' The ONS file does not contain the quantity observed. It is set to the reference
#' quantity, which is taken from the product description. If the description covers a
#' range of sizes, quantity and unit are set to one pack, piece or service.
#'
#' @format ## `uk_cpi`
#' A data frame with 38,483 rows and 14 columns:
#'
#' \describe{
#'   \item{year}{Year}
#'   \item{date}{Year and month of data collection (yyyymm)}
#'   \item{coicop_5d}{COICOP 5-digit code}
#'   \item{product}{Identification of the item collected}
#'   \item{product_name}{Description of the item collected}
#'   \item{reference_quantity}{Quantity that *should* be surveyed}
#'   \item{reference_unit}{Unit of the reference quantity}
#'   \item{region}{Region; "North" is called "North East" in other ONS publications}
#'   \item{shop}{Code of the shop that the price was collected from}
#'   \item{shop_type}{Either "Multiple" (10 or more outlets) or "Independents" (fewer than 10 outlets); missing for many quotes of fresh fruit}
#'   \item{observed_quantity}{Quantity that *was* surveyed}
#'   \item{observed_unit}{Unit of the quantity observed}
#'   \item{observed_price}{Price that *was* surveyed, in pounds}
#'   \item{price}{The *reference quantity price* scales the observed price to the quantity that *should* be surveyed.
#'   It is defined as `observed_price / observed_quantity * reference_quantity` whenever `observed_unit == reference_unit`.}
#' }
#'
#' @seealso `vignette("UK-example", package = "OECDsppps")` for a complete example.
#'
#' @examples
#' uk_cpi |> dim()
#' uk_cpi |> dplyr::distinct(product_name)
#' uk_cpi |> names()
#'
#' @source [ONS Consumer price inflation consumption segment indices and price quotes](https://www.ons.gov.uk/economy/inflationandpriceindices/datasets/consumerpriceindicescpiandretailpricesindexrpiitemindicesandpricequotes)
"uk_cpi"

#' UK Regional Household Expenditure Shares
#'
#' Shares of 58 expenditure categories in the total household final consumption
#' expenditure of 12 regions in 2023, calculated from data published by the
#' United Kingdom Office for National Statistics (ONS).
#'
#' The ONS publishes most categories at the 3-digit level of COICOP (for example
#' `02.1`), and only some at the 4-digit level (for example `01.1.1`). `uk_hhe` contains
#' the most detailed category available, so that each pound is counted once.
#' Package holidays (`09.6`) are left out because the ONS reports no expenditure for
#' them.
#'
#' The shares are based on the national concept: they cover the spending of the residents
#' of a region, wherever they spend it.
#'
#' @format ## `uk_hhe`
#' A data frame with 696 rows and 4 columns:
#'
#' \describe{
#'   \item{year}{Year}
#'   \item{region}{Region, with the same names as in [uk_cpi]}
#'   \item{coicop}{COICOP code: 4-digit where published, otherwise 3-digit}
#'   \item{expenditure_share}{Share of the category in the total expenditure of the region; adds up to 1 in each region}
#' }
#'
#' @seealso `vignette("UK-example", package = "OECDsppps")` for a complete example.
#'
#' @examples
#' uk_hhe |> dim()
#' uk_hhe |> dplyr::distinct(coicop)
#' uk_hhe |> names()
#'
#' @source [ONS Regional household final consumption expenditure](https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions), Table 2, 2009 to 2023 edition
"uk_hhe"

#' Correspondence Table: ECOICOP 2016 to Eurostat PPP Basic Headings
#'
#' A correspondence table to map European Classification of Individual Consumption
#' according to Purpose, version 1 (also referred to as "ECOICOP 2016" or "ECOICOP 1")
#' to Basic Headings (BH) of the Eurostat PPP list of products for consumer goods and services.
#'
#' @format ## `correspondence_ecoicop_bh`
#' A data frame with 358 rows and 5 columns that map ECOICOP codes to basic headings:
#'
#' \describe{
#'   \item{ecoicop1_code}{ECOICOP1 code}
#'   \item{ecoicop1_name}{ECOICOP1 description}
#'   \item{bh_code}{Basic headings code}
#'   \item{bh_name}{Basic headings description}
#'   \item{type}{Type of concordance:}
#'   }
#'
#' - `1:1` direct concordance between ECOICOP1 and BH
#' - `N:1` multiple ECOICOP1 onto one BH:
#'   - e.g. ECOICOP1s *02.1.1.1*-Spirits and liqueurs and *02.1.1.2*-Alcoholic
#' soft drinks onto BH *A.02.1.1.0*-Spirits
#' - `1:N` one ECOICOP1 onto multiple BHs:
#'   - e.g. ECOICOP1 *06.3*-Hospital services onto BHs *A.06.3.0.1*-General hospitals
#' *A.06.3.0.2*-Mental health and substance abuse hospitals;
#' *A.06.3.0.3*-Speciality hospitals and *A.06.3.0.4*-Nursing and residential care facilities
#' - `NA` not available: BHs go beyond household consumption
#'
#' @examples
#' correspondence_ecoicop_bh |> dim()
#' correspondence_ecoicop_bh |> names()
#' correspondence_ecoicop_bh |> dplyr::distinct(type)
#'
#' @source [European Classification of Individual Consumption according to Purpose, version 1 (ECOICOP1)](https://showvoc.op.europa.eu/#/datasets/ESTAT_European_Classification_of_Individual_Consumption_according_to_Purpose_%28ECOICOP%29/data)
#' and [Eurostat PPP list of products for consumer goods and services](https://ec.europa.eu/eurostat/web/purchasing-power-parities/methodology)
"correspondence_ecoicop_bh"


#' ECOICOP 2016 Codes and Names
#'
#' COICOP is a reference classification published by the United Nations Statistics
#' Division (UNSD) used in National accounts, Household Budget Surveys (HBS),
#' Price Statistics (HICP) and Purchasing Power Parities (PPP).
#' Eurostat introduced a harmonised revision of COICOP, yielding a single
#' harmonised COICOP classification at the five-digit (sub-class) level, referred to as “ECOICOP”
#' (or "ECOICOP 1") for COICOP 1999 standard.
#' The more recent COICOP 2018 standard is equivalent to ECOICOP 2.
#'
#'
#' @format ## `ecoicop16_names`
#' A data frame with 479 rows and 4 columns containing the code and description of the ECOICOP classification at various levels of aggregation,
#' from *division* (COICOP2, e.g., `01 Food and non-alcoholic beverages`) down to *subclasses* (COICOP5, e.g., `01.1.1.1 Rice`).
#'
#' \describe{
#'   \item{code}{ECOICOP code}
#'   \item{coicop_level}{Hierarchical level of ECOICOP classification, description}
#'   \item{coicop_level_code}{Hierarchical level of ECOICOP classification, code}
#'   \item{name}{ECOICOP description}
#'   }
#'
#'
#' @examples
#' ecoicop16_names |> dim()
#' ecoicop16_names |> names()
#'
#' @source [Classification of Individual Consumption According to Purpose 1999](https://unstats.un.org/unsd/classifications/Family/Detail/5)
#' and [Eurostat Glossary: COICOP HICP](https://ec.europa.eu/eurostat/statistics-explained/index.php?title=Glossary:COICOP_HICP)
"ecoicop16_names"


#' OECD Territorial Correspondence Table
#'
#' Names and classifications of OECD regions at all territorial levels, based on the
#' Territorial Level 2024 (TL-2024) classification.
#'
#' @format ## `oecd_tl`
#' A data frame with 3,750 rows and 17 columns:
#'
#' \describe{
#'   \item{ISO3}{Country code}
#'   \item{REG_ID}{Region code}
#'   \item{Classification}{Version of the classification (TL2024)}
#'   \item{TL}{Territorial level: 1 for countries, 2 for large regions, 3 for small regions, `NOG` for non-official grids, and `Macro-regions`}
#'   \item{TL2024 change (new)}{Marks regions that are new in TL-2024}
#'   \item{Regional name (eng)}{English name}
#'   \item{Regional name (fra)}{French name}
#'   \item{Regional name (orig)}{Name in the original language}
#'   \item{Regional name (publication-eng)}{English name used in publications}
#'   \item{Hierarchical relations}{Code of the region one level above; for macro-regions, the codes of the regions that they contain}
#'   \item{NOG parent (for TL3 Canada, France, Germany)}{Code of the non-official grid that the region belongs to}
#'   \item{Typology access to functional urban areas}{Classification by access to functional urban areas}
#'   \item{Metropolitan region code}{Code of the metropolitan region}
#'   \item{Metropolitan region name}{Name of the metropolitan region}
#'   \item{TL3 to be agregated in a Metropolitan region (when several TL3 belong to the same Metropolitan region)}{Code of the small region, if it is part of a metropolitan region}
#'   \item{Metropolitan region TL3 aggregation typology}{Classification of the metropolitan region by size: large or midsize}
#'   \item{Typology rural/urban}{Rural-urban classification}
#' }
#'
#' Rows 3654 to 3657 separate the macro-regions from the other regions in the source file and contain no region.
#'
#' @examples
#' oecd_tl |> dim()
#' oecd_tl |> names()
#'
#' @source [OECD Geographical Definitions](https://www.oecd.org/en/data/datasets/oecd-geographical-definitions.html)
"oecd_tl"

#' Sample Price Quotes
#'
#' Synthetic price quotes for 5 regions, 5 product groups, and 5 generic products
#' created with the function `rdata()` of the package \pkg{pricelevels}; see
#' \insertCite{pricelevels;textual}{OECDsppps}.
#'
#' @format ## `sampledata_prices`
#' A data frame with 125 rows and 4 columns:
#'
#' \describe{
#'   \item{heading}{Basic heading, typically a code of COICOP or a related classification}
#'   \item{region}{Region}
#'   \item{product}{Generic product for which prices are surveyed}
#'   \item{price}{Price quote}
#' }
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' sampledata_prices |> dim()
#' sampledata_prices |> names()
#' sampledata_prices |> head()
#'
#' @source R package [pricelevels: Spatial Price Level Comparisons](https://CRAN.R-project.org/package=pricelevels)
"sampledata_prices"

#' Sample Expenditure Shares
#'
#' Synthetic expenditure shares for 5 regions and 5 product groups,
#' created with the function `rdata()` of the package \pkg{pricelevels}; see
#' \insertCite{pricelevels;textual}{OECDsppps}.
#'
#' @format ## `sampledata_weights`
#' A data frame with 25 rows and 3 columns:
#'
#' \describe{
#'   \item{heading}{Basic heading, typically a code of COICOP or a related classification}
#'   \item{region}{Region}
#'   \item{exp_weight}{Expenditure share of the basic heading in the region}
#' }
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' sampledata_weights |> dim()
#' sampledata_weights |> names()
#' sampledata_weights |> head()
#'
#' @source R package [pricelevels: Spatial Price Level Comparisons](https://CRAN.R-project.org/package=pricelevels)
"sampledata_weights"

#' Sample Price Quotes and Expenditure Shares for Two Periods
#'
#' Synthetic price quotes and expenditure shares for
#' 2 periods, 5 regions, 5 product groups, and 5 generic products,
#' created with the function `rdata()` of the package \pkg{pricelevels}; see
#' \insertCite{pricelevels;textual}{OECDsppps}.
#'
#' @format ## `sampledata_multi_period`
#' A data frame with 250 rows and 8 columns:
#'
#' \describe{
#'   \item{period}{Period}
#'   \item{heading}{Basic heading, typically a code of COICOP or a related classification}
#'   \item{region}{Region}
#'   \item{product}{Generic product for which prices are surveyed}
#'   \item{price}{Price quote}
#'   \item{quantity}{Quantity of the product}
#'   \item{sale}{Sales flag; missing in the second period}
#'   \item{exp_weight}{Expenditure share of the basic heading in the region}
#' }
#'
#' @references
#'   \insertAllCited{}
#'
#' @examples
#' sampledata_multi_period |> dim()
#' sampledata_multi_period |> names()
#' sampledata_multi_period |> head()
#'
#' @source R package [pricelevels: Spatial Price Level Comparisons](https://CRAN.R-project.org/package=pricelevels)
"sampledata_multi_period"


#' Correspondence Table: COICOP 2018 to COICOP 1999
#'
#' Correspondence table between COICOP 2018 and COICOP 1999. Note that
#' COICOP 2018 corresponds to ECOICOP 2.
#'
#' @format ## `correspondence_coicop18_coicop99`
#' A data frame with 688 rows and 5 columns:
#'
#' \describe{
#'   \item{coicop18_code}{COICOP 2018 code}
#'   \item{coicop18_description}{COICOP 2018 description}
#'   \item{coicop99_code}{COICOP 1999 code}
#'   \item{coicop99_description}{COICOP 1999 description}
#'   \item{comment}{Classification comments}
#' }
#'
#' @examples
#' correspondence_coicop18_coicop99 |> dim()
#' correspondence_coicop18_coicop99 |> names()
#' correspondence_coicop18_coicop99 |> head()
#'
#' @source Statistics Lithuania for the [correspondence table](https://osp.stat.gov.lt/en_GB/individualaus-vartojimo-islaidu-pagal-paskirti-klasifikatorius-coicop),
#' and the United Nations Statistics Division for more information on
#' [COICOP 1999](https://unstats.un.org/unsd/classifications/Family/Detail/5) and
#' [COICOP 2018](https://unstats.un.org/unsd/classifications/Family/Detail/2094), respectively.
"correspondence_coicop18_coicop99"


#' Correspondence Table: ECOICOP 2016 to COICOP 2018
#'
#' Correspondence table between ECOICOP 2016 (also referred to as "ECOICOP 1")
#' and COICOP 2018.
#' Note that COICOP 2018 corresponds to ECOICOP 2.
#'
#' @format ## `correspondence_ecoicop16_coicop18`
#' A data frame with 776 rows and 5 columns:
#'
#' \describe{
#'   \item{ecoicop_code}{ECOICOP 2016 code}
#'   \item{ecoicop_description}{ECOICOP 2016 description}
#'   \item{ecoicop_comments}{ECOICOP 2016 classification comments}
#'   \item{coicop18_code}{COICOP 2018 code}
#'   \item{coicop18_description}{COICOP 2018 description}
#' }
#'
#' @examples
#' correspondence_ecoicop16_coicop18 |> dim()
#' correspondence_ecoicop16_coicop18 |> names()
#' correspondence_ecoicop16_coicop18 |> head()
#'
#' @source Statistics Lithuania for the [correspondence table](https://osp.stat.gov.lt/en_GB/individualaus-vartojimo-islaidu-pagal-paskirti-klasifikatorius-coicop),
#' and the United Nations Statistics Division for more information on
#' [ECOICOP 2016](https://data.europa.eu/data/datasets/ecoicop?locale=en) and
#' [COICOP 2018](https://unstats.un.org/unsd/classifications/Family/Detail/2094), respectively.
"correspondence_ecoicop16_coicop18"
