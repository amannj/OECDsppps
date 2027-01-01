# Example: Subnational PPPs for UK regions

This example goes from individual price quotes to one subnational PPP
(sPPP) per region, using official data for 12 UK regions in 2023. It
follows the [steps of the
workflow](https://amannj.github.io/OECDsppps/articles/Implementation.html):

1.  Match prices and expenditure
2.  Clean the price quotes
3.  Check for missing prices
4.  Check the weights
5.  Estimate and check sPPPs for each heading
6.  Aggregate to one sPPP per region, and check the result

The results illustrate the method. They cover ten expenditure categories
and four months of 2023, while Biggeri and Rao ([2021](#ref-icp2021))
recommend annual average prices. They are not official statistics.

Hearne and Bailey ([2025](#ref-hearne2025)) have previously calculated
subnational price differences for UK regions in a similar fashion.

``` r

library(OECDsppps)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
```

## 1 The data

`uk_cpi` contains a subset of the official [UK CPI
microdata](https://www.ons.gov.uk/economy/inflationandpriceindices/datasets/consumerpriceindicescpiandretailpricesindexrpiitemindicesandpricequotes)
published by the United Kingdom Office for National Statistics (ONS). It
contains price quotes for 57 products in 12 regions, collected in
February, May, August and November 2023.

`uk_hhe` contains the shares of 58 expenditure categories in the [total
household final consumption
expenditure](https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions)
of 12 regions in 2023, calculated from data published by the ONS.

``` r

uk_cpi |>
  select(region, coicop_5d, product_name, price) |>
  head(3)
```

| region        | coicop_5d | product_name             | price |
|:--------------|:----------|:-------------------------|------:|
| East Midlands | 01.1.1.2  | FLOUR-SELF-RAISING-1.5KG |  0.69 |
| East Midlands | 01.1.1.2  | FLOUR-SELF-RAISING-1.5KG |  0.90 |
| East Midlands | 01.1.1.2  | FLOUR-SELF-RAISING-1.5KG |  1.00 |

``` r


uk_hhe |>
  head(3)
```

| year | region        | coicop | expenditure_share |
|:-----|:--------------|:-------|------------------:|
| 2023 | East Midlands | 01.1.1 |             0.017 |
| 2023 | East Midlands | 01.1.2 |             0.017 |
| 2023 | East Midlands | 01.1.3 |             0.003 |

Published data usually needs cleaning before it can be used. For these
two data sets:

| Problem in the source files | What was done |
|----|----|
| A price of zero means that no price was collected | Removed |
| Sale prices and flagged prices are mixed with regular prices | Only regular prices that passed all checks were kept |
| Products linked to several COICOP codes appear several times | Products with one COICOP code were selected |
| “Catalogue collections” is listed as a region | Removed |
| Sizes are only given in the product description | Reference quantities were set by hand |
| Region names differ between the two files | Names were harmonised |
| Expenditure is published in pounds, at mixed COICOP levels | The most detailed categories were converted to shares |

The scripts are in the
[data-raw](https://github.com/amannj/OECDsppps/tree/master/data-raw)
folder of the package repository.

## 2 Match prices and expenditure

Every product has a 5-digit COICOP code. Expenditure is available at the
4-digit level for some categories, such as bread and cereals (`01.1.1`),
but only at the 3-digit level for others, such as alcoholic beverages
(`02.1`):

``` r

uk_hhe |>
  distinct(coicop) |>
  count(`COICOP level` = if_else(nchar(coicop) == 6, "4-digit", "3-digit"))
```

| COICOP level |   n |
|:-------------|----:|
| 3-digit      |  38 |
| 4-digit      |  20 |

Each product is therefore assigned to the most detailed category for
which expenditure is available. These categories are used as basic
headings.

``` r

prices <- uk_cpi |>
  mutate(
    coicop_4d = substr(coicop_5d, 1, 6),
    coicop_3d = substr(coicop_5d, 1, 4),
    heading = if_else(coicop_4d %in% uk_hhe$coicop, coicop_4d, coicop_3d)
  ) |>
  select(heading, region, product, shop_type, price)

# All headings have expenditure data
all(prices$heading %in% uk_hhe$coicop)
#> [1] TRUE

products_by_heading <- prices |>
  summarise(
    products = n_distinct(product),
    quotes = n(),
    .by = heading
  ) |>
  left_join(ecoicop16_names, by = c("heading" = "code"))

# Display result
products_by_heading |>
  select(heading, name, products, quotes) |>
  arrange(heading)
```

| heading | name | products | quotes |
|:---|:---|---:|---:|
| 01.1.1 | Bread and cereals | 5 | 2672 |
| 01.1.4 | Milk, cheese and eggs | 6 | 3241 |
| 01.1.6 | Fruit | 6 | 7392 |
| 02.1 | Alcoholic beverages | 6 | 3378 |
| 04.3 | Maintenance and repair of the dwelling | 6 | 2689 |
| 05.6 | Goods and services for routine household maintenance | 5 | 2709 |
| 07.2.3 | Maintenance and repair of personal transport equipment | 6 | 1982 |
| 09.4.1 | Recreational and sporting services | 5 | 2528 |
| 11.1 | Catering services | 6 | 7463 |
| 12.1 | Personal care | 6 | 4429 |

Using the 4-digit code for all products would leave five of the ten
headings without a weight.

## 3 Clean the price quotes

[`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md)
compares each price quote with the average price of its group. The
groups are defined by

- **region**, because prices are first checked within each region
  ([Biggeri and Rao 2021](#ref-icp2021)). Otherwise, normal prices in an
  expensive region can look like outliers, and removing them makes the
  regions look more similar than they are;
- **product**;
- **type of shop**, because independent shops and chains can charge
  different prices. Quotes without a type of shop form their own group.

Here, quotes that fail both tests are removed.

``` r

tested <- prices |>
  group_by(heading, region, product, shop_type) |>
  valid_pot() |>
  ungroup() |>
  mutate(outlier = t_test_flag & ratio_test_flag)

count(tested, outlier)
```

| outlier |     n |
|:--------|------:|
| FALSE   | 37490 |
| TRUE    |   993 |

``` r


prices_valid <- tested |>
  filter(!outlier) |>
  select(heading, region, product, price)
```

The product definitions of a CPI are broad: “red wine, 75cl bottle”
covers cheap and expensive wines. A flagged price is therefore not
always an error, and the decision to remove it should be made with
knowledge of the product. Removing quotes that fail both tests is an
automatic replacement for this check. An extreme price that is confirmed
as correct can be kept if it belongs to the same population as the other
prices ([Biggeri and Rao 2021](#ref-icp2021)).

## 4 Check for missing prices

Missing prices can bias sPPPs if they are not missing by chance. This
check comes after the outliers are removed, because cleaning can itself
create gaps.

Here, all 57 products are still priced in all 12 regions:

``` r

average_prices <- prices_valid |>
  summarise(price = mean(price), .by = c(product, region))

nrow(average_prices) == 12 * 57
#> [1] TRUE
```

There is nothing to test, and the calculation can continue with [the
weights](#sec-weights). The rest of this section shows what to do when
prices are missing.

### 4.1 Real gaps: products by type of shop

Prices are easier to compare if products are defined more narrowly, for
example by the type of shop, because independent shops and chains can
charge different prices. The downside is that fewer products are priced
in every region.

``` r

by_shop <- tested |>
  filter(!outlier, !is.na(shop_type)) |>
  mutate(product = paste(product, shop_type)) |>
  summarise(price = mean(price), .by = c(product, region)) |>
  # A product priced in one region only cannot be compared
  filter(n() > 1, .by = product) |>
  # Add missing region-product pairs with price NA
  complete(product, region)

# Display result
by_shop |>
  summarise(products = n_distinct(product), missing = mean(is.na(price)))
```

| products | missing |
|---------:|--------:|
|       99 |   0.136 |

The gap pattern test
[`valid_gpt()`](https://amannj.github.io/OECDsppps/reference/valid_gpt.md)
asks whether prices are missing more often for products that react
strongly to the regional price level. The price levels are estimated
with
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
first. Products with fewer than three prices are left out, because their
reaction to the price level cannot be measured reliably.

``` r

gap_test <- function(prices, n_iteration = 1000) {
  levels <- suppressMessages(estim_cpd(prices))
  result <- prices |>
    left_join(levels, by = "region") |>
    valid_gpt(n_iteration = n_iteration)

  tibble(
    missing = mean(is.na(prices$price)),
    coefficient = result$coefficient,
    p_value = result$p_value,
    lowest_sppp = min(levels$sppp),
    highest_sppp = max(levels$sppp)
  )
}

set.seed(123)
gap_test_shop <- gap_test(by_shop)

# Display result
gap_test_shop
```

| missing | coefficient | p_value | lowest_sppp | highest_sppp |
|--------:|------------:|--------:|------------:|-------------:|
|   0.136 |      -0.017 |   0.829 |       0.942 |         1.16 |

The coefficient is small and the p-value is above 0.05. The test finds
no systematic pattern, although about one in seven prices is missing.

### 4.2 Constructed gaps: what a systematic pattern does

The next gaps are **constructed**: prices are removed from the complete
data on purpose, because this shows what the test detects and what
happens to the results. The same number of prices is removed in two
ways:

- **Random:** every price is equally likely to be removed.
- **Systematic:** prices are more likely to be removed for products that
  react strongly to the regional price level.

[`valid_gpc()`](https://amannj.github.io/OECDsppps/reference/valid_gpc.md)
measures how strongly each product reacts to the price level.

Show the code that removes the prices

``` r

sensitivity <- average_prices |>
  left_join(estim_cpd(average_prices), by = "region") |>
  valid_gpc()

average_prices <- average_prices |>
  left_join(sensitivity$sensitivity, by = "product") |>
  mutate(rank = dense_rank(sensitivity_index)) |>
  select(product, region, price, rank)

# Remove 20% of the prices
remove_prices <- function(prices, probability) {
  removed <- sample(nrow(prices), size = 0.2 * nrow(prices), prob = probability)
  prices$price[removed] <- NA
  prices
}
```

The removed prices differ from draw to draw. Both ways are therefore
repeated 100 times.

Show the code

``` r

set.seed(123)
random <- replicate(
  100,
  gap_test(remove_prices(average_prices, rep(1, nrow(average_prices))), n_iteration = 200),
  simplify = FALSE
)
systematic <- replicate(
  100,
  gap_test(remove_prices(average_prices, average_prices$rank^4), n_iteration = 200),
  simplify = FALSE
)

gap_results <- bind_rows(
  Complete = gap_test(average_prices),
  Random = bind_rows(random),
  Systematic = bind_rows(systematic),
  .id = "gaps"
)

# Display result
gap_results |>
  summarise(
    `Test rejects` = mean(p_value < 0.05),
    `Average coefficient` = mean(coefficient),
    `Lowest sPPP` = mean(lowest_sppp),
    `Highest sPPP` = mean(highest_sppp),
    .by = gaps
  )
```

| gaps       | Test rejects | Average coefficient | Lowest sPPP | Highest sPPP |
|:-----------|-------------:|--------------------:|------------:|-------------:|
| Complete   |           NA |                  NA |       0.963 |         1.12 |
| Random     |         0.05 |              -0.016 |       0.958 |         1.12 |
| Systematic |         0.85 |               0.335 |       0.971 |         1.09 |

Without gaps, the coefficient is not defined. With random gaps, the test
rejects about as often as expected by chance (5%), and the sPPPs stay
close to the results from complete data. With systematic gaps, the test
rejects in most cases, and the regional differences are understated: the
lowest sPPP is too high and the highest is too low.

If the test rejects in your own data, find out why prices are missing.
Possible solutions are a broader product definition, or leaving out
products with many gaps.

## 5 Check and calculate the weights

[`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md)
compares the expenditure shares of each category across regions and
flags unusual values.

``` r

weights_check <- uk_hhe |>
  filter(coicop %in% prices$heading) |>
  group_by(coicop) |>
  valid_est(exp_weight = "expenditure_share")

# Display result
weights_check |>
  select(coicop, contains("ratio"))
```

| coicop | max_median_ratio | median_min_ratio | max_median_ratio_flag | median_min_ratio_flag |
|:---|---:|---:|:---|:---|
| 01.1.1 | 1.14 | 1.34 | FALSE | FALSE |
| 01.1.4 | 1.14 | 1.25 | FALSE | FALSE |
| 01.1.6 | 1.07 | 1.10 | FALSE | FALSE |
| 02.1 | 1.09 | 1.78 | FALSE | FALSE |
| 04.3 | 1.17 | 1.51 | FALSE | FALSE |
| 05.6 | 1.13 | 1.27 | FALSE | FALSE |
| 07.2.3 | 1.11 | 1.70 | FALSE | FALSE |
| 09.4.1 | 1.16 | 1.68 | FALSE | FALSE |
| 11.1 | 1.24 | 1.13 | FALSE | FALSE |
| 12.1 | 1.19 | 1.20 | FALSE | FALSE |

No category is flagged. The index needs the weights of the ten headings
to add up to 1 in each region. The shares in `uk_hhe` refer to total
expenditure, so they are rescaled.

``` r

weights <- uk_hhe |>
  filter(coicop %in% prices$heading) |>
  rename(heading = coicop) |>
  mutate(exp_weight = expenditure_share / sum(expenditure_share), .by = region)

# Share of the ten headings in total expenditure
uk_hhe |>
  filter(coicop %in% prices$heading) |>
  summarise(covered = sum(expenditure_share), .by = region) |>
  summarise(min = min(covered), max = max(covered))
```

|   min |   max |
|------:|------:|
| 0.171 | 0.221 |

The ten headings cover between 17% and 22% of household expenditure.
Rents are the most important category that is missing.

> **Note**
>
> Check what a published “share” refers to. Some tables show how the
> national expenditure for a category is distributed across regions.
> These shares add up to 1 across *regions*. Index weights need to add
> up to 1 across *categories* within a region.

## 6 Estimate sPPPs for each heading

[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
averages the quotes for each region and product and estimates one sPPP
per region. It is applied to each heading separately.

``` r

sppps <- prices_valid |>
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  ungroup()

# Display result
sppps |>
  pivot_wider(names_from = heading, values_from = sppp) |>
  gt(rowname_col = "region") |>
  tab_header("Subnational PPPs by region and basic heading") |>
  tab_stubhead("Region") |>
  tab_spanner("Basic heading (COICOP code)", columns = -region) |>
  fmt_number(decimals = 2)
```

[TABLE]

A value of 1.10 means that prices in this heading are 10% above the
average of the 12 regions. Food prices (`01.1.1`, `01.1.4`) are similar
across regions. Services, such as maintenance of the dwelling (`04.3`)
and personal care (`12.1`), differ more.

### 6.1 Which products drive the results?

[`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md)
returns one Dikhanov table for each heading. It contains the sPPPs and
the residuals of the regression. A residual shows how far the price of a
product is from the price expected for this product and region. A
residual of 0.25 means that the price is about 28% higher than expected,
and a residual of −0.25 that it is about 22% lower.

``` r

dikhanov <- valid_dikhanov(prices_valid)
```

The table is made with the package `gt`, and
[`opt_interactive()`](https://gt.rstudio.com/reference/opt_interactive.html)
makes it interactive: select a heading to close or open it. Residuals
outside −0.25 and 0.25 are highlighted, because they should be checked:
*Flag 1* is light and in italics, **Flag 2** is dark and in bold; see
the [threshold
values](https://amannj.github.io/OECDsppps/articles/Validation.html#tbl-thresholds).
The headings with the most large residuals come first.

Show the code for the table

``` r

products <- uk_cpi |>
  distinct(
    product,
    label = product_name |>
      stringr::str_replace_all("(?<=[A-Z])[-;] ?", " ") |>
      stringr::str_to_sentence()
  )

# Put all headings in one table. The headings with the most large residuals come first
dikhanov_table <- dikhanov |>
  bind_rows(.id = "heading") |>
  filter(is.na(variable) | variable == "sppp") |>
  left_join(products, by = "product") |>
  left_join(ecoicop16_names, by = c("heading" = "code")) |>
  mutate(
    Product = coalesce(label, "sPPP"),
    is_residual = is.na(variable)
  ) |>
  select(heading, name, Product, is_residual, `East Midlands`:`Yorkshire and the Humber`) |>
  mutate(
    large = sum(abs(pick(where(is.numeric))) > 0.25 & is_residual),
    .by = heading
  ) |>
  arrange(desc(large), heading) |>
  mutate(group = paste0(heading, " ", name, " (large residuals: ", large, ")")) |>
  select(group, Product, is_residual, `East Midlands`:`Yorkshire and the Humber`)

# Display result
dikhanov_table |>
  gt(groupname_col = "group") |>
  cols_hide(is_residual) |>
  fmt_number(decimals = 2) |>
  # Flag 1: light colour and italic
  tab_style_body(
    style = list(cell_fill("#fbd3a8"), cell_text(style = "italic")),
    columns = where(is.numeric), rows = is_residual,
    fn = \(x) abs(x) > 0.25 & abs(x) <= 0.75
  ) |>
  # Flag 2: dark colour and bold
  tab_style_body(
    style = list(cell_fill("#e88b5a"), cell_text(weight = "bold")),
    columns = where(is.numeric), rows = is_residual,
    fn = \(x) abs(x) > 0.75 & abs(x) <= 2
  ) |>
  # Flag 3: dark colour, bold and italic
  tab_style_body(
    style = list(
      cell_fill("#e88b5a"),
      cell_text(weight = "bold", style = "italic")
    ),
    columns = where(is.numeric), rows = is_residual,
    fn = \(x) abs(x) > 2
  ) |>
  # Product names in grey, so that they differ from the sPPPs
  tab_style(
    style = cell_text(color = "#5c6770"),
    locations = cells_body(columns = Product, rows = is_residual)
  ) |>
  cols_label(
    `East Midlands` = "East Mid.", `East of England` = "East", `North West` = "North West",
    `Northern Ireland` = "N. Ire.", Scotland = "Scot.", `West Midlands` = "West Mid.",
    `Yorkshire and the Humber` = "Yorks."
  ) |>
  cols_width(Product ~ px(130), everything() ~ px(47)) |>
  tab_options(table.font.size = px(11)) |>
  opt_interactive(
    use_compact_mode = TRUE, use_sorting = FALSE, use_pagination = FALSE, height = 520
  )
```

Most headings have no or only a few large residuals. They are
concentrated in services, such as decorators (`04.3`) and window
cleaners (`05.6`). The price of window cleaning in London is far above
what the other household products suggest. Such prices are a reason to
check whether the service is the same in all regions, not a reason to
delete them.

## 7 Aggregate with GEKS

[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
joins the sPPPs and weights, and
[`index_geks()`](https://amannj.github.io/OECDsppps/reference/index_geks.md)
calculates the index for all pairs of regions. The last step expresses
the results relative to the average of all regions: the geometric mean
of the regions is 1, as in the UK case study of the World Bank guide
([Biggeri and Rao 2021](#ref-icp2021)).

``` r

index_data <- estim_index_link(sppps, weights)

results <- index_data |>
  index_geks() |>
  summarise(sppp = exp(mean(log(geks_index))), .by = region) |>
  arrange(desc(sppp))

# Display result
results
```

| region                   |  sppp |
|:-------------------------|------:|
| London                   | 1.132 |
| Northern Ireland         | 1.045 |
| South East               | 1.041 |
| East of England          | 1.016 |
| East Midlands            | 1.001 |
| South West               | 0.999 |
| North                    | 0.984 |
| Scotland                 | 0.975 |
| West Midlands            | 0.964 |
| Yorkshire and the Humber | 0.962 |
| North West               | 0.955 |
| Wales                    | 0.940 |

``` r

ggplot(results, aes(x = sppp, y = reorder(region, sppp))) +
  geom_vline(xintercept = 1, colour = "grey60") +
  geom_point(size = 3, colour = "#2a4691") +
  labs(x = "sPPP (average of all regions = 1)", y = NULL)
```

![Dot plot of subnational PPPs for 12 UK regions, sorted by value.
London is highest at about 1.13 and Wales is lowest at about 0.94. The
other regions lie between 0.95 and
1.05.](UK-example_files/figure-html/fig-results-1.png)

Figure 1: Subnational PPPs for ten expenditure categories, 2023 (average
of all regions = 1)

The Paasche-Laspeyres spread shows whether the result depends on the
choice of weights. It compares the two indices for each pair of regions:

``` r

pls_result <- valid_pls(index_data)

# Display result
pls_result |>
  slice_max(paasche_laspeyres_spread, n = 3, with_ties = FALSE)
```

| base_region | region | laspeyres_index | paasche_index | paasche_laspeyres_spread |
|:---|:---|---:|---:|---:|
| North | Northern Ireland | 1.080 | 1.049 | 1.03 |
| Northern Ireland | North | 0.953 | 0.926 | 1.03 |
| Northern Ireland | Wales | 0.904 | 0.883 | 1.02 |

Even the largest spread is close to 1, so that the choice of weights
hardly matters here.

## 8 Add categories without price quotes

Some categories have the same price everywhere, such as postal services
(`08.1`) and telephone and internet services (`08.3`). They are often
not part of regional price data. Leaving them out overstates regional
price differences.

Adding their weights and setting `complete_sppp = 1` includes these
categories with the same price level in all regions.
[`estim_index_link()`](https://amannj.github.io/OECDsppps/reference/estim_index_link.md)
warns that values were imputed.

``` r

weights_uniform <- uk_hhe |>
  filter(coicop %in% c(prices$heading, "08.1", "08.3")) |>
  rename(heading = coicop) |>
  mutate(exp_weight = expenditure_share / sum(expenditure_share), .by = region)

results_uniform <- sppps |>
  estim_index_link(weights_uniform, complete_sppp = 1) |>
  index_geks() |>
  summarise(`With uniform prices` = exp(mean(log(geks_index))), .by = region)
#> Warning: sPPP of 1 was imputed for some region/heading pairs. To see the full
#> list, set `complete_sppp_message = "full"`.

# Display result
results |>
  rename(`Ten headings` = sppp) |>
  left_join(results_uniform, by = "region")
```

| region                   | Ten headings | With uniform prices |
|:-------------------------|-------------:|--------------------:|
| London                   |        1.132 |               1.122 |
| Northern Ireland         |        1.045 |               1.041 |
| South East               |        1.041 |               1.037 |
| East of England          |        1.016 |               1.014 |
| East Midlands            |        1.001 |               1.001 |
| South West               |        0.999 |               0.999 |
| North                    |        0.984 |               0.985 |
| Scotland                 |        0.975 |               0.977 |
| West Midlands            |        0.964 |               0.966 |
| Yorkshire and the Humber |        0.962 |               0.965 |
| North West               |        0.955 |               0.959 |
| Wales                    |        0.940 |               0.945 |

The regional differences become slightly smaller. Imputing 1 is only
suitable if prices really are uniform. It would be wrong for rents, for
example, which motivates the inclusion of alternative data sources.
These alternative data also need to be
[validated](https://amannj.github.io/OECDsppps/articles/Validation.html#sec-alternative).
In the United Kingdom, the [Price Index of Private Rents
(PIPR)](https://www.ons.gov.uk/economy/inflationandpriceindices/datasets/priceindexofprivaterentsukmonthlypricestatistics)
by the ONS covers regional rents.

## References

Biggeri, Luigi, and D. S. Prasada Rao. 2021. *A Guide to the Compilation
of Subnational Purchasing Power Parities (PPPs)*. World Bank,
International Comparison Program.
<https://thedocs.worldbank.org/en/doc/5064f2288436664bc8f9811c8a5b8c55-0050022021/original/Guide-Subnational-PPPs.pdf>.

Hearne, David, and David Bailey. 2025. “Regional Prices Reconsidered.”
*Regional Studies, Regional Science* 12 (1): 338–56.
<https://doi.org/10.1080/21681376.2025.2475115>.
