# Core variables (ADRG Section 3.2)

Builds the Core Variables table of the ADRG: the ADSL variables that are
represented across most analysis datasets, with their labels.

## Usage

``` r
adrg_core_variables(define = NULL, min_share = 0.5)
```

## Arguments

- define:

  Path to the define.xml of the analysis (ADaM) data. `NULL` gives the
  rows of the blank template.

- min_share:

  Share of the other analysis datasets a variable must exceed to be
  listed. The default lists variables that are in more than half of
  them.

## Value

A data frame with the columns `Variable Name` and
`Variable Description`, in the order of the variables in ADSL.

## Details

A variable is listed when it is in ADSL and in more than `min_share` of
the other analysis datasets. The variables and labels are read from the
define.xml with
[`extract_variable_info_from_define()`](https://phuse-org.github.io/adrgOS/reference/extract_variable_info_from_define.md)
and
[`extract_common_adsl_variables()`](https://phuse-org.github.io/adrgOS/reference/extract_common_adsl_variables.md).
