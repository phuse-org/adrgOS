# List the datasets read by an R program

Finds the data files a program reads, such as `adsl.xpt`. The program is
parsed, not run. A file counts as read when its name appears inside a
call to a function whose name suggests reading (for example `read_xpt()`
or [`readRDS()`](https://rdrr.io/r/base/readRDS.html)), and not inside
one that suggests writing. An analysis dataset named without an
extension, as in `load_adam("adsl")`, is also found when it is given
directly to such a function.

## Usage

``` r
adrg_program_inputs(file)
```

## Arguments

- file:

  Path to an R program.

## Value

A character vector of dataset names in upper case, without the file
extension. `ADSL` comes first when present, and the rest are in
alphabetical order.

## Examples

``` r
program <- tempfile(fileext = ".r")
writeLines(c(
  "adsl <- haven::read_xpt(file.path(path$adam, 'adsl.xpt'))",
  "xportr::xportr_write(adae, 'adae.xpt')"
), program)
adrg_program_inputs(program)
#> [1] "ADSL"
```
