# List the packages used by an R program

Finds the packages a program attaches with
[`library()`](https://rdrr.io/r/base/library.html) or
[`require()`](https://rdrr.io/r/base/library.html) and the packages it
calls with `package::function`. The program is parsed, not run, so
nothing needs to be installed and commented-out code is ignored.

## Usage

``` r
adrg_program_packages(file)
```

## Arguments

- file:

  Path to an R program.

## Value

A character vector of package names, sorted without regard to case.

## Examples

``` r
program <- tempfile(fileext = ".r")
writeLines(c("library(dplyr)", "# library(tidyr)", "haven::read_xpt('adsl.xpt')"), program)
adrg_program_packages(program)
#> [1] "dplyr" "haven"
```
