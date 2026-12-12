# Source data used to create the analysis datasets (ADRG Section 1.4)

Lists, for each analysis dataset program, the source datasets it reads:
the data files that are not themselves analysis datasets, such as SDTM
domains. The programs are parsed, not run; see
[`adrg_program_inputs()`](https://phuse-org.github.io/adrgOS/reference/adrg_program_inputs.md).

## Usage

``` r
adrg_source_data(programs_dir = NULL, pattern = "^ad.*\\.[rR]$")
```

## Arguments

- programs_dir:

  Folder that holds the programs. `NULL` gives an empty table.

- pattern:

  Regular expression that identifies analysis dataset programs by file
  name.

## Value

A data frame with the columns `Analysis Dataset` and `Source Data Used`,
one row per analysis dataset.
