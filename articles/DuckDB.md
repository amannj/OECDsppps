# Larger-than-memory data with DuckDB

Price microdata can contain millions of quotes, and scanner data even
more. With `OECDsppps`, such data do not need to fit into memory: the
functions that work with individual prices accept a table in a database
in the same way as a data frame. The functions, their arguments and the
results are the same. In the background, the calculations are translated
to SQL and run in the database, and only the results are loaded into R.
This makes it possible to run the workflow on scanner data.

This article uses [DuckDB](https://duckdb.org/):

| Function | With a database table |
|----|----|
| [`valid_pot()`](https://amannj.github.io/OECDsppps/reference/valid_pot.md), [`valid_apt()`](https://amannj.github.io/OECDsppps/reference/valid_apt.md), [`valid_est()`](https://amannj.github.io/OECDsppps/reference/valid_est.md), [`valid_ratio_xr()`](https://amannj.github.io/OECDsppps/reference/valid_ratio_xr.md) | Run in the database and return a database table. Use [`collect()`](https://dplyr.tidyverse.org/reference/compute.html) to load the result |
| [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md), [`valid_dikhanov()`](https://amannj.github.io/OECDsppps/reference/valid_dikhanov.md) | Average the prices in the database and return the final result |
| All other functions, such as the gap pattern test and the index functions | Need data in memory. They use small tables, such as average prices or sPPPs, which can be loaded with [`collect()`](https://dplyr.tidyverse.org/reference/compute.html) first |

DuckDB needs no server. The packages `duckdb` and `dbplyr` are enough.

``` r

library(OECDsppps)
library(dplyr)

# The code is only run if these packages are installed
has_duckdb <- requireNamespace("DBI", quietly = TRUE) &&
  requireNamespace("dbplyr", quietly = TRUE) &&
  requireNamespace("duckdb", quietly = TRUE)
knitr::opts_chunk$set(eval = has_duckdb)
```

## 1 Connect to the data

The example copies `uk_cpi` to a temporary DuckDB database. With your
own data, use the path of the database file in
[`duckdb::duckdb()`](https://r.duckdb.org/reference/duckdb.html).

``` r

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "uk_cpi", uk_cpi)

cpi <- tbl(con, "uk_cpi")
```

`cpi` can be used like a data frame, but the data stays in the database.

## 2 Run the same code in memory and in the database

The next function contains two steps of the workflow: it removes unusual
price quotes, as in the [UK
example](https://amannj.github.io/OECDsppps/articles/UK-example.html),
and estimates sPPPs for each basic heading. Nothing in it is specific to
databases.

``` r

estimate_headings <- function(quotes, ...) {
  headings <- quotes |>
    distinct(heading) |>
    pull(heading) |>
    sort()

  # Repeat the estimation for each heading
  lapply(headings, \(code) {
    quotes |>
      filter(heading == code) |>
      estim_cpd(...) |>
      mutate(heading = code, .before = 1)
  }) |>
    bind_rows()
}

workflow <- function(quotes) {
  quotes |>
    mutate(heading = substr(coicop_5d, 1, 4)) |>
    # Remove quotes that fail both tests
    group_by(region, product, shop_type) |>
    valid_pot() |>
    ungroup() |>
    filter(!(t_test_flag & ratio_test_flag)) |>
    # Estimate sPPPs
    estimate_headings()
}
```

It works with the data frame `uk_cpi` and with the database table `cpi`:

``` r

in_memory <- workflow(uk_cpi)
in_database <- workflow(cpi)

# Display result
head(in_database, 3)
```

| heading | region          |  sppp |
|:--------|:----------------|------:|
| 01.1    | East Midlands   | 1.014 |
| 01.1    | East of England | 0.982 |
| 01.1    | London          | 1.007 |

The results are the same. The largest difference is due to rounding:

``` r

in_database |>
  inner_join(in_memory, by = c("heading", "region")) |>
  summarise(
    comparisons = n(),
    within_tolerance = max(abs(sppp.x - sppp.y)) < 1e-10
  )
```

| comparisons | within_tolerance |
|------------:|:-----------------|
|          96 | TRUE             |

If the data is in memory, `group_by(heading)` and
`group_modify(~ estim_cpd(.x))` do the same as `estimate_headings()`,
but
[`group_modify()`](https://dplyr.tidyverse.org/reference/group_map.html)
does not work with database tables.

The validation functions return database tables. No data is loaded until
[`collect()`](https://dplyr.tidyverse.org/reference/compute.html) is
called:

``` r

cpi |>
  group_by(region, product, shop_type) |>
  valid_pot() |>
  ungroup() |>
  count(outlier = t_test_flag & ratio_test_flag) |>
  collect()
```

| outlier |     n |
|:--------|------:|
| FALSE   | 37490 |
| TRUE    |   993 |

With `weights = "raw"`, the price quotes are not averaged. All selected
quotes are then loaded.

## 3 Scanner data

Scanner data usually arrive as large files with prices or turnover and
quantities. DuckDB can read Parquet and CSV files directly, without
importing them first.

To show this, the next step writes a Parquet file with almost one
million rows. The prices are those of `uk_cpi`, and the quantities are
**invented**.

``` r

scanner_file <- tempfile(fileext = ".parquet")

DBI::dbExecute(con, paste0(
  "COPY (
    SELECT
      substr(coicop_5d, 1, 4) AS heading,
      region,
      product,
      price,
      1 + (row_number() OVER () * 7) % 10 AS quantity
    FROM uk_cpi CROSS JOIN range(25)
  ) TO '", scanner_file, "' (FORMAT parquet)"
))
#> [1] 962075
```

[`duckdb::tbl_file()`](https://r.duckdb.org/reference/backend-duckdb.html)
connects to the file:

``` r

scanner <- duckdb::tbl_file(con, scanner_file)

scanner |>
  summarise(
    rows = n(),
    products = n_distinct(product),
    turnover = sum(price * quantity, na.rm = TRUE)
  ) |>
  collect()
```

|   rows | products | turnover |
|-------:|---------:|---------:|
| 962075 |       57 | 1.14e+08 |

With scanner data, the average price of a product is usually its **unit
value**: turnover divided by quantity. This is the average price
weighted by quantity, so it is enough to set `weights = "quantity"`:

``` r

scanner_sppps <- scanner |>
  estimate_headings(weights = "quantity")

# Display result
head(scanner_sppps, 3)
```

| heading | region          |  sppp |
|:--------|:----------------|------:|
| 01.1    | East Midlands   | 0.999 |
| 01.1    | East of England | 0.994 |
| 01.1    | London          | 1.021 |

If the file contains turnover instead of prices, calculate the price
first: `mutate(price = turnover / quantity)`.

Some points to check before using scanner data:

- **Products:** the same product needs the same code in all regions, and
  packages of different sizes need a price for the same reference
  quantity.
- **Returns:** remove rows with zero or negative quantities or prices.
- **Regions:** each shop needs to be assigned to a region.

``` r

DBI::dbDisconnect(con, shutdown = TRUE)
```

The [UK
example](https://amannj.github.io/OECDsppps/articles/UK-example.html)
shows the next steps: expenditure weights and the GEKS index.
