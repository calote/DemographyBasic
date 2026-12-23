# DemographyBasic

Calculate Basic Procedures Of Demography.

Functions Have Been Implemented To Calculate: Life Tables (Complete And
Abbreviated), Overall Rates, Specific Rates, Lexis Diagrams, Population
Pyramids, And Demographic Maps.

## Installation

You can install the development version of DemographyBasic like so:

``` r

# Instalar el paquete desde GitHub
install.packages("remotes")
remotes::install_github("calote/DemographyBasic", build_vignettes = TRUE)
```

When installing the package ‘DemographyBasic’, it will ask where to
install the necessary packages. In that case, it is recommended to
**install only packages from CRAN**, and when asked whether to install
them from the source code, initially select ‘no’. If there are issues
with the installation, repeat the process but select ‘yes’ for the
installation from the source code.

## Example

This is a basic example which shows you how to solve a common problem:

``` r

library(DemographyBasic)
(mx0 = 1733/441881) # TMI = D^t_0/N^t 
# Defunciones de menores de un año durante 2003: 1733
# Nacimientos en España en 2003: 441881
mx = c(mx0,0.00027, 0.00013, 0.00016, 0.00043, 0.00057, 0.00059, 0.00081,
     0.00115, 0.00174, 0.00258, 0.00376, 0.00569, 0.00818, 0.01346,
     0.02206, 0.03844, 0.06981, 0.12872, 0.21674, 0.31705, 0.48258)
tv = DemBas_tablavida_abreviada(mx)
tv
```

## Recomendation

In Quarto documents (and R Markdown), when you want to avoid messages
and warnings when loading the “DemographyBasic” package with the R
command:
[`library(DemographyBasic)`](https://github.com/calote/DemographyBasic),
it is recommended to use it by including it within the
[`suppressPackageStartupMessages()`](https://rdrr.io/r/base/message.html)
function call as shown in the following code:

``` r

suppressPackageStartupMessages(library(DemographyBasic))
(mx0 = 1733/441881) # TMI = D^t_0/N^t 
# Defunciones de menores de un año durante 2003: 1733
# Nacimientos en España en 2003: 441881
mx = c(mx0,0.00027, 0.00013, 0.00016, 0.00043, 0.00057, 0.00059, 0.00081,
     0.00115, 0.00174, 0.00258, 0.00376, 0.00569, 0.00818, 0.01346,
     0.02206, 0.03844, 0.06981, 0.12872, 0.21674, 0.31705, 0.48258)
tv = DemBas_tablavida_abreviada(mx)
tv
```

Or equivalently with the command:

``` r

suppressWarnings(suppressMessages(library(DemographyBasic)))
```

Please note that when loading the “DemographyBasic” package, the
packages declared in `Depends:` in `DESCRIPTION` (`pxR`, `kableExtra`,
`legendry`, `dplyr`, `ggplot2`, `tibble`, `stringr`, `forcats`) are
attached as usual in R; the `.onLoad` hook (`R/zzz.R`) only checks them
with [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) and
does not attach anything extra. Loading those libraries yourself before
or after may mask/conflict functions
(e.g. [`dplyr::filter`](https://dplyr.tidyverse.org/reference/filter.html)
over [`stats::filter`](https://rdrr.io/r/stats/filter.html)): it is not
recommended.

## Life table variants

There are several life-table entry points, kept for backwards
compatibility with teaching materials. Prefer the first two for new
code:

| Function | Input | Output |
|----|----|----|
| [`DemBas_tablavida_abreviada()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_abreviada.md) | quinquennial `nMx` (0, 1-4, 5-9, …, open group) | tibble with `lx, ndx, nLx, Tx, ex, Sx` |
| [`DemBas_tablavida_completa()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_completa.md) | single-age `Mx` | complete life table |
| `*_calculadora` variants | same inputs | same tables with the step-by-step calculator layout used in class |
| `*_tidyverse` variants | same inputs | same tables as tidyverse tibbles |
| [`DemBas_tablavida2()`](https://DemographyBasic.github.io/reference/DemBas_tablavida2.md), [`DemBas_tablavida_abreviada2()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_abreviada2.md) | legacy inputs | legacy formats (kept for reproducibility of old materials) |

All of them apply the midpoint death-distribution assumptions documented
with the package (`a_x` coefficients); see the mortality chapter
examples in
[`DemBas_tablavida_abreviada()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_abreviada.md).

## Tests

The package ships a `testthat` suite (`tests/testthat/`) with reference
values from Vinuesa & Puga’s exercises (crude/specific rates, synthetic
fertility index, mean age, generations, abbreviated life table
properties). Run it with:

``` r

devtools::test()
```
