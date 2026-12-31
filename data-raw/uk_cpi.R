## code to prepare `uk_cpi` dataset
#
# Input: CPI_monthly_yrs2018-23.rds, item-level ONS CPI price quotes (one row per quote).
# Things to know about this file:
# - A price of zero means that no price was collected (validity codes 1, 2 and 9).
# - `validity`: 3 = validated, 4 = accepted manually, all others = rejected.
# - `indicator_box`: S = sale, R = recovery from sale, C/N = comparable or
#   non-comparable product change, W = change in weight, Q = query, T = temporarily
#   out of stock, M/P = missing. Empty = regular price.
# - `end_date`: 999999 = no end date, the price series is still live.
#   Codes: https://doc.ukdataservice.ac.uk/doc/7022/mrdoc/pdf/7022_cpi_microdata_metadata_2017.pdf
# - Nine items in 2023 are linked to several COICOP codes. The file repeats all
#   price quotes of these items once per COICOP code.
# - "Catalogue collections" is not a region.
# - The first digits of `coicop5` and `coicop4` disagree for some items.
# - The file does not contain the observed quantity. The quantity can only be
#   taken from the item description, and only if the description gives one size.
library(tidyverse)

# Selected products -------
# Each expenditure category published by the ONS (see `uk_hhe.R`) needs several
# products. Quantity and unit are set to one "pack" or "service" if the item
# description covers a range of sizes.
products <- tribble(
  ~item_id, ~quantity, ~unit,
  # 01.1.1 Bread and cereals
  210106, 6, "piece",
  210111, 750, "g",
  210113, 1, "pack",
  210201, 1500, "g",
  210204, 500, "g",
  # 01.1.4 Milk, cheese and eggs
  211501, 1, "kg",
  211509, 1, "kg",
  211510, 1, "kg",
  211604, 12, "piece",
  211709, 1, "pack",
  211710, 1136, "ml",
  # 01.1.6 Fruit
  212709, 1, "piece",
  212712, 1, "piece",
  212717, 1, "kg",
  212718, 1, "kg",
  212719, 1, "kg",
  212732, 1, "piece",
  # 02.1 Alcoholic beverages
  310220, 500, "ml",
  310419, 750, "ml",
  310420, 750, "ml",
  310425, 750, "ml",
  310426, 750, "ml",
  310431, 750, "ml",
  # 04.3 Maintenance and repair of the dwelling
  410508, 1, "hour",
  410509, 1, "hour",
  410517, 1, "day",
  410518, 1, "hour",
  410607, 1, "piece",
  410629, 1, "roll",
  # 05.6 Goods and services for routine household maintenance
  430529, 750, "ml",
  430533, 1, "pack",
  430538, 1, "pack",
  440101, 1, "hour",
  440113, 1, "service",
  # 07.2.3 Vehicle maintenance and repair
  610231, 1, "service",
  610232, 1, "service",
  610235, 1, "service",
  610236, 1, "service",
  610241, 1, "service",
  610242, 1, "service",
  # 09.4.1 Recreational and sporting services
  640219, 1, "service",
  640222, 1, "service",
  640224, 1, "service",
  640243, 1, "service",
  640244, 1, "service",
  # 11.1 Catering services
  220121, 1, "service",
  220128, 1, "service",
  220301, 1, "service",
  220303, 1, "piece",
  310102, 1, "pint",
  310109, 1, "pint",
  # 12.1 Personal care
  430351, 1, "piece",
  430363, 1, "piece",
  520301, 1, "service",
  520303, 1, "service",
  520311, 1, "service",
  520331, 1, "service"
)

# Read and clean data -------
uk_cpi <- read_rds("data-raw/CPI_monthly_yrs2018-23.rds") |>
  # Keep the middle month of each quarter to limit the size of the data
  filter(year == "2023", quote_date %in% c(202302, 202305, 202308, 202311)) |>
  # Keep regular prices that passed all ONS checks
  filter(
    price > 0,
    validity == 3, # validated by the ONS system
    is.na(indicator_box), # no sale, recovery from sale, product change or query
    end_date == 999999, # no end date
    region != "Catalogue collections"
  ) |>
  inner_join(products, by = "item_id") |>
  # Remove price quotes that are exact copies of another row
  distinct()

# Checks: one COICOP code and one description per product, consistent COICOP codes
stopifnot(
  setequal(uk_cpi$item_id, products$item_id),
  nrow(distinct(uk_cpi, item_id, item_desc, coicop4, coicop5)) == nrow(products),
  all(str_starts(uk_cpi$coicop5, fixed(uk_cpi$coicop4))),
  n_distinct(uk_cpi$region) == 12
)

# Reference quantity price and variable names -------
# The file does not contain the observed quantity, so it is set to the reference
# quantity. The reference quantity price is then equal to the observed price.
uk_cpi <- uk_cpi |>
  arrange(coicop5, item_id, quote_date, region, shop_code, price) |>
  select(
    year,
    date = quote_date,
    coicop_5d = coicop5,
    product = item_id,
    product_name = item_desc,
    reference_quantity = quantity,
    reference_unit = unit,
    region,
    shop = shop_code,
    shop_type,
    observed_price = price
  ) |>
  mutate(
    observed_quantity = reference_quantity,
    observed_unit = reference_unit,
    .after = shop_type
  ) |>
  mutate(price = observed_price)

usethis::use_data(uk_cpi, overwrite = TRUE, compress = "xz")
