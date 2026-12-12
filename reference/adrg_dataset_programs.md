# Analysis dataset programs (ADRG Section 7.1)

Builds the table for Section 7.1 of the ADRG: one row per analysis
dataset program, with the dataset it creates and the packages it uses.
Following the completion guideline for R submissions, packages are
listed and individual functions are not.

## Usage

``` r
adrg_dataset_programs(programs_dir = NULL, pattern = "^ad.*\\.[rR]$")
```

## Arguments

- programs_dir:

  Folder that holds the programs. `NULL` gives an empty table.

- pattern:

  Regular expression that identifies analysis dataset programs by file
  name.

## Value

A data frame with the columns of the template table: `Program Name`,
`Output` and `Macro/Packages Used`.

## Details

The output dataset is the data file the program writes that has the name
of the program, such as `adsl.parquet` for `adsl.r`. When the program
writes no such file, the name is taken from the program name with the
extension `.xpt`.
