# Alternative Software

## Overview

This article shows how to use `OECDsppps` in existing workflows with
other software:

| Software | How it works |
|----|----|
| [Excel](#sec-excel) | Read the prices from a workbook, and write the results to a new one |
| [Python](#sec-python) | Run Python code in an R project, or call `OECDsppps` from Python |
| [SAS](#sec-sas) | Run R code in a SAS programme |
| [Stata](#sec-stata) | Run R code in a Stata do-file |
| [SDMX](#sec-sdmx) | Read data that statistical offices publish in the SDMX format |

For data in a database, see [Larger-than-memory data with
DuckDB](https://amannj.github.io/OECDsppps/articles/DuckDB.html).

All examples need a table with one row for each price quote, and at
least the columns `region`, `product` and `price`. The file, table and
column names are placeholders, and the code is not run here.

## 1 Excel

The package [readxl](https://readxl.tidyverse.org/) reads Excel files,
and [writexl](https://CRAN.R-project.org/package=writexl) writes them.
Excel does not need to be installed.

In this example, the first sheet of `prices.xlsx` contains the price
quotes, with the column names in the first row. The results are written
to a new file, so the original file does not change.

```` markdown
```{r}
# In R
library(OECDsppps)

prices <- readxl::read_excel("prices.xlsx", sheet = 1)
sppps <- estim_cpd(prices)

writexl::write_xlsx(list(sPPPs = sppps), "sppps.xlsx")
```
````

If the columns have other names, use the arguments of
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md),
for example `price = "Average price"`.

## 2 Python

### 2.1 Integrating Python into an R project

An R interface to Python is provided by
[reticulate](https://rstudio.github.io/reticulate/); see the package’s
[Getting started](https://rstudio.github.io/reticulate/#getting-started)
guide for more information and the various ways to integrate Python code
into an R project.

The next section focuses on one such solution, that is, integrating
[Python in R
Markdown](https://rstudio.github.io/reticulate/#python-in-r-markdown).

#### 2.1.1 Python in R Markdown and Quarto

After successfully
[installing](https://rstudio.github.io/reticulate/#installation) and (if
necessary)
[configuring](https://rstudio.github.io/reticulate/articles/versions.html)
Python, Python and R code can be run in the same IDE (recommended are
either [RStudio](https://posit.co/downloads) or
[Positron](https://positron.posit.co/)) in an interactive session where
data can be moved between both environments interactively using either
[R Markdown](https://rmarkdown.rstudio.com/) or
[Quarto](https://quarto.org/).

In step 1, initiate a Python environment in R; the example below uses a
generic virtual environment.

```` markdown
```{r}
# In R
library(reticulate)
use_virtualenv("path_to_your_virtual_environment")
```
````

In step 2, perform computations in Python in a separate code chunk
initiated by ```` ```{python} ````. In this generic example, a data file
with price quotes is loaded and transformed to only keep the variables
relevant for the CPD calculation, which will be performed in R in the
next step.

```` markdown
```{python}
# In Python
import pandas
## Load price data
prices = pandas.read_csv("prices.csv")
## Only keep relevant variables for CPD estimation
prices_out = prices[["region", "product", "price"]]
```
````

In step 3, move data object `prices_out` from Python into R and estimate
the CPD method using function
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md)
in `OECDsppps`. Note that this data object can be accessed in R by
running `py$prices_out`.

```` markdown
```{r}
# In R
library(OECDsppps)
results_cpd <- estim_cpd(
  py$prices_out,
  region = "region",
  product = "product",
  price = "price"
)
```
````

### 2.2 Calling `OECDsppps` from Python

The Python package [rpy2](https://rpy2.github.io/) works in the other
direction: the project stays in Python, and R runs in the background. R
and `OECDsppps` need to be installed.

```` markdown
```{python}
# In Python
import pandas
from rpy2.robjects import default_converter, pandas2ri
from rpy2.robjects.packages import importr

OECDsppps = importr("OECDsppps")
prices = pandas.read_csv("prices.csv")

# Convert the data between pandas and R automatically
with (default_converter + pandas2ri.converter).context():
    sppps = OECDsppps.estim_cpd(prices)

print(sppps)
```
````

The result `sppps` is a pandas data frame. All functions of `OECDsppps`
can be called in this way.

## 3 SAS

[SAS](https://www.sas.com) users can execute R with the [R procedure
(PROC
R)](https://documentation.sas.com/doc/en/pgmsascdc/v_075/proc/p13zn8bv8gu2won1dvff9a2x9qb7.htm)
directly inside SAS, while keeping the data in the SAS ecosystem.

PROC R is available to SAS Viya users starting with the 2026.03 SAS Viya
release. With other versions, R can be called from
[SAS/IML](https://documentation.sas.com/doc/en/imlug/latest/imlug_r_sect001.htm).

A more detailed discussion on this integration can be found in the SAS
Communities Library “[Introducing PROC R: The Newest Way to Integrate R
and
SAS](https://communities.sas.com/t5/SAS-Communities-Library/Introducing-PROC-R-The-Newest-Way-to-Integrate-R-and-SAS-Part-1/ta-p/985832)”
as well as the Base SAS Procedures Guide “[What Does the R Procedure
Do?](https://documentation.sas.com/doc/en/pgmsascdc/v_075/proc/p13zn8bv8gu2won1dvff9a2x9qb7.htm)”.

> **Note:** A complete installation of R including the following R
> packages is necessary to have full PROC R functionality: `R6`,
> `arrow`, `haven`, `plotly`, `svglite`, `gt`. To run `OECDsppps`, these
> packages *as well as* all `OECDsppps` dependencies must be installed.

### 3.1 Stylised example: running R in SAS

R can be run from a SAS programme saved in a `.sas` file by running:

``` default
* SAS code;
proc r; 
    submit;
    print('This is run in R!');
    endsubmit;
run;
```

Data loaded into a SAS data set can be passed between R and SAS as
described by following these steps; a more detailed step-by-step guide
is provided in “[Introducing PROC R: The Newest Way to Integrate R and
SAS](https://communities.sas.com/t5/SAS-Communities-Library/Introducing-PROC-R-The-Newest-Way-to-Integrate-R-and-SAS-Part-1/ta-p/985832)”:

1.  Export a SAS data set to a local R data frame using `sd2df` or
    `sasdata2dataframe`.
2.  Perform calculations in R using R syntax.
3.  Transfer R data to a SAS data set using `df2sd` or
    `dataframe2sasdata`.

### 3.2 Integrating `OECDsppps` into a SAS workflow

The generic example below converts a table called `price`, stored in the
`work` library, to an R data object and estimates the
Country-Product-Dummy (CPD) method using the `OECDsppps` function
[`estim_cpd()`](https://amannj.github.io/OECDsppps/reference/estim_cpd.md).
Then, the retrieved CPD estimates are converted back to a SAS table
called `cpd`, also stored in the `work` library.

``` default
* SAS code;
proc r; 
    submit;
    library(OECDsppps)
    sas_data_to_r_data <- sd2df("work.price")
    results_cpd <- sas_data_to_r_data |>
      estim_cpd(
        region = "region",
        product = "product",
        price = "price"
      )
    df2sd(results_cpd, "work.cpd")
    endsubmit;
run;
```

## 4 Stata

The Stata package [rcall](https://github.com/haghish/rcall) runs R
commands in Stata and exchanges data between both programmes. Follow the
[installation guide](https://github.com/haghish/rcall#1-installation)
first.

In this example, `prices.dta` contains the price quotes. `st.data()`
passes the data set that is open in Stata to R, and `st.load()` loads
the results into Stata. This replaces the open data set, so save your
changes first.

``` stata
* Stata code
use prices.dta, clear

rcall: library(OECDsppps)
rcall: prices <- st.data()
rcall: sppps <- as.data.frame(estim_cpd(prices))
rcall: st.load(sppps)

list
```

## 5 SDMX

Many statistical offices and international organisations publish data in
the [SDMX](https://sdmx.org/) format, for example expenditure weights.
The package [rsdmx](https://github.com/eblondel/rsdmx) reads SDMX files
and connects to the web services of data providers such as the OECD and
Eurostat.

```` markdown
```{r}
# In R
weights <- rsdmx::readSDMX("weights.xml", isURL = FALSE) |>
  as.data.frame()
```
````

The columns have the names of the SDMX dimensions, for example
`REF_AREA` for the region and `OBS_VALUE` for the value. The arguments
of the functions accept these names, for example
`valid_est(weights, exp_weight = "OBS_VALUE")`.
