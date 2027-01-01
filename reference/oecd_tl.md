# OECD Territorial Correspondence Table

Names and classifications of OECD regions at all territorial levels,
based on the Territorial Level 2024 (TL-2024) classification.

## Usage

``` r
oecd_tl
```

## Format

### `oecd_tl`

A data frame with 3,750 rows and 17 columns:

- ISO3:

  Country code

- REG_ID:

  Region code

- Classification:

  Version of the classification (TL2024)

- TL:

  Territorial level: 1 for countries, 2 for large regions, 3 for small
  regions, `NOG` for non-official grids, and `Macro-regions`

- TL2024 change (new):

  Marks regions that are new in TL-2024

- Regional name (eng):

  English name

- Regional name (fra):

  French name

- Regional name (orig):

  Name in the original language

- Regional name (publication-eng):

  English name used in publications

- Hierarchical relations:

  Code of the region one level above; for macro-regions, the codes of
  the regions that they contain

- NOG parent (for TL3 Canada, France, Germany):

  Code of the non-official grid that the region belongs to

- Typology access to functional urban areas:

  Classification by access to functional urban areas

- Metropolitan region code:

  Code of the metropolitan region

- Metropolitan region name:

  Name of the metropolitan region

- TL3 to be agregated in a Metropolitan region (when several TL3 belong
  to the same Metropolitan region):

  Code of the small region, if it is part of a metropolitan region

- Metropolitan region TL3 aggregation typology:

  Classification of the metropolitan region by size: large or midsize

- Typology rural/urban:

  Rural-urban classification

Rows 3654 to 3657 separate the macro-regions from the other regions in
the source file and contain no region.

## Source

[OECD Geographical
Definitions](https://www.oecd.org/en/data/datasets/oecd-geographical-definitions.html)

## Examples

``` r
oecd_tl |> dim()
#> [1] 3750   17
oecd_tl |> names()
#>  [1] "ISO3"                                                                                                  
#>  [2] "REG_ID"                                                                                                
#>  [3] "Classification"                                                                                        
#>  [4] "TL"                                                                                                    
#>  [5] "TL2024 change (new)"                                                                                   
#>  [6] "Regional name (eng)"                                                                                   
#>  [7] "Regional name (fra)"                                                                                   
#>  [8] "Regional name (orig)"                                                                                  
#>  [9] "Regional name (publication-eng)"                                                                       
#> [10] "Hierarchical relations"                                                                                
#> [11] "NOG parent (for TL3 Canada, France, Germany)"                                                          
#> [12] "Typology access to functional urban areas"                                                             
#> [13] "Metropolitan region code"                                                                              
#> [14] "Metropolitan region name"                                                                              
#> [15] "TL3 to be agregated in a Metropolitan region (when several TL3 belong to the same Metropolitan region)"
#> [16] "Metropolitan region TL3 aggregation typology"                                                          
#> [17] "Typology rural/urban"                                                                                  
```
