# Data dependencies between analysis datasets (ADRG Section 4.2)

Builds the table for Section 4.2 of the ADRG: for each analysis dataset,
the other analysis datasets its program reads. A dataset that reads no
other analysis dataset is left out.

## Usage

``` r
adrg_data_dependencies(programs_dir = NULL, pattern = "^ad.*\\.[rR]$")
```

## Arguments

- programs_dir:

  Folder that holds the programs. `NULL` gives an empty table.

- pattern:

  Regular expression that identifies analysis dataset programs by file
  name.

## Value

A data frame with the columns `Analysis Dataset` and
`Dependent on Following Analysis Datasets`.

## Details

The dependencies are found in the programs (see
[`adrg_program_inputs()`](https://phuse-org.github.io/adrgOS/reference/adrg_program_inputs.md)).
As in
[`adrg_dataset_programs()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_programs.md),
each program is taken to create the dataset it is named after.
