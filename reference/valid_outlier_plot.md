# Outlier Plot for sPPPs

Plots the distribution of sPPPs and highlights values outside the chosen
cutoffs.

## Usage

``` r
valid_outlier_plot(
  data,
  sppp = "sppp",
  title = NULL,
  facet_var = NULL,
  facet_ncol = NULL,
  facet_scale = "fixed",
  bins = 70,
  outlier_cutoffs = c(1.5, 0.5),
  xlim_range = NULL,
  sPPPs = deprecated()
)
```

## Arguments

- data:

  A data frame or tibble with one row per sPPP, for example the output
  of
  [`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).

- sppp:

  Name of the column with the sPPPs, as a string.

- title:

  Title of the plot; default is `NULL` (no title).

- facet_var:

  Name of a column, as a string, to draw one panel for each of its
  values; default is `NULL` (one panel). See
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).

- facet_ncol:

  Number of columns in which the panels are arranged. If `facet_var` is
  used, the default is 2.

- facet_scale:

  Whether the axes of all panels are the same (`"fixed"`, the default),
  different (`"free"`), or different in one dimension (`"free_x"` or
  `"free_y"`).

- bins:

  Number of bins of the histogram; default is 70.

- outlier_cutoffs:

  Cutoffs outside which values are highlighted, as `c(upper, lower)`;
  default is `c(1.5, 0.5)`.

- xlim_range:

  Limits of the x axis, as `c(lower, upper)`; default is `NULL`. See
  [`ggplot2::coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html).

- sPPPs:

  **\[deprecated\]** Use `sppp`.

## Value

A ggplot object.

## Examples

``` r
library(dplyr, warn.conflicts = FALSE)
sampledata_prices |>
  group_by(heading) |>
  group_modify(~ estim_cpd(.x)) |>
  valid_outlier_plot(
    title = "sPPPs by basic heading",
    outlier_cutoffs = c(1.2, 0.8),
    bins = 20
  )

```
