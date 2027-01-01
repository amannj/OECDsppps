# UK CPI Microdata Extract

A subset of the official UK CPI microdata published by the United
Kingdom Office for National Statistics (ONS). It contains price quotes
for 57 products in 12 regions, collected in February, May, August and
November 2023.

## Usage

``` r
uk_cpi
```

## Format

### `uk_cpi`

A data frame with 38,483 rows and 14 columns:

- year:

  Year

- date:

  Year and month of data collection (yyyymm)

- coicop_5d:

  COICOP 5-digit code

- product:

  Identification of the item collected

- product_name:

  Description of the item collected

- reference_quantity:

  Quantity that *should* be surveyed

- reference_unit:

  Unit of the reference quantity

- region:

  Region; "North" is called "North East" in other ONS publications

- shop:

  Code of the shop that the price was collected from

- shop_type:

  Either "Multiple" (10 or more outlets) or "Independents" (fewer than
  10 outlets); missing for many quotes of fresh fruit

- observed_quantity:

  Quantity that *was* surveyed

- observed_unit:

  Unit of the quantity observed

- observed_price:

  Price that *was* surveyed, in pounds

- price:

  The *reference quantity price* scales the observed price to the
  quantity that *should* be surveyed. It is defined as
  `observed_price / observed_quantity * reference_quantity` whenever
  `observed_unit == reference_unit`.

## Source

[ONS Consumer price inflation consumption segment indices and price
quotes](https://www.ons.gov.uk/economy/inflationandpriceindices/datasets/consumerpriceindicescpiandretailpricesindexrpiitemindicesandpricequotes)

## Details

The products belong to ten expenditure categories for which the ONS
publishes regional expenditure; see
[uk_hhe](https://amannj.github.io/OECDsppps/reference/uk_hhe.md).

Only regular prices that passed all ONS checks are included. The
following price quotes were removed:

- quotes with a price of zero, which means that no price was collected;

- quotes that were not validated automatically (`validity` other than
  3);

- quotes with any entry in `indicator_box`, for example sales,
  recoveries from sales, and changes in the product or its weight;

- quotes with an end date (`end_date` other than 999999);

- quotes from catalogue collections, which do not belong to a region.

The ONS file does not contain the quantity observed. It is set to the
reference quantity, which is taken from the product description. If the
description covers a range of sizes, quantity and unit are set to one
pack, piece or service.

## See also

[`vignette("UK-example", package = "OECDsppps")`](https://amannj.github.io/OECDsppps/articles/UK-example.md)
for a complete example.

## Examples

``` r
uk_cpi |> dim()
#> [1] 38483    14
uk_cpi |> dplyr::distinct(product_name)
#> # A tibble: 57 × 1
#>    product_name                  
#>    <chr>                         
#>  1 FLOUR-SELF-RAISING-1.5KG      
#>  2 SIX BREAD ROLLS-WHITE/BROWN   
#>  3 WHITE SLICED LOAF BRANDED 750G
#>  4 WHOLEMEAL SLICED LOAF BRANDED 
#>  5 DRY SPAGHETTI OR PASTA 500G   
#>  6 SHOP MILK-WHOLE MILK-4PT/2LTR 
#>  7 MILK SEMI-PER 2 PINTS/1.136 L 
#>  8 CHEDDAR-HOME PRODUCED PER KG  
#>  9 HARD REGIONAL CHEESE PER KG   
#> 10 PARMESAN CHEESE-PER KG        
#> # ℹ 47 more rows
uk_cpi |> names()
#>  [1] "year"               "date"               "coicop_5d"         
#>  [4] "product"            "product_name"       "reference_quantity"
#>  [7] "reference_unit"     "region"             "shop"              
#> [10] "shop_type"          "observed_quantity"  "observed_unit"     
#> [13] "observed_price"     "price"             
```
