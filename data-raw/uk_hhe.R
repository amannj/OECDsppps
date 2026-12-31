## code to prepare `uk_hhe` dataset
#
# Input: Table 2 (national concept, millions of pounds) of the ONS Regional Household
# Final Consumption Expenditure dataset, 2009 to 2023, released in February 2026:
# https://www.ons.gov.uk/economy/regionalaccounts/grossdisposablehouseholdincome/datasets/regionalhouseholdfinalconsumptionexpenditureinternationalterritoriallevel1countriesandregionsandinternationalterritoriallevel2subregions
#
# The ONS publishes most categories at the 3-digit COICOP level (e.g. 02.1) and only
# some at the 4-digit level (e.g. 01.1.1). This script keeps the most detailed
# category available, so that no expenditure is counted twice.
library(tidyverse)

uk_hhe <- readxl::read_xlsx(
  "data-raw/regionalhouseholdexpenditure2009to2023.xlsx",
  sheet = "Table 2",
  skip = 2
) |>
  filter(`ITL level` == "ITL1", `COICOP code` != "0") |>
  transmute(
    year = "2023",
    # Same region names as in `uk_cpi`
    region = case_when(
      `Region name` == "North East" ~ "North",
      `Region name` == "Yorkshire and The Humber" ~ "Yorkshire and the Humber",
      .default = `Region name`
    ),
    code = `COICOP code`,
    expenditure = as.numeric(`2023`)
  )

# Keep the most detailed categories: codes that are not the start of another code
codes <- unique(uk_hhe$code)
detailed <- codes[!map_lgl(codes, \(x) any(str_starts(codes, fixed(paste0(x, ".")))))]

# Share of each category in the total expenditure of a region
uk_hhe <- uk_hhe |>
  # The ONS reports no expenditure for package holidays (09.6)
  filter(code %in% detailed, code != "09.6") |>
  mutate(expenditure_share = expenditure / sum(expenditure), .by = region) |>
  arrange(region, code) |>
  select(year, region, coicop = code, expenditure_share)

stopifnot(n_distinct(uk_hhe$region) == 12, !anyNA(uk_hhe))

usethis::use_data(uk_hhe, overwrite = TRUE)
