# Analysis output programs (ADRG Section 7.2)

Builds the table for Section 7.2 of the ADRG: one row per analysis
output program, with the output number, the title and the analysis
datasets the program reads.

## Usage

``` r
adrg_output_programs(
  programs_dir = NULL,
  pattern = "^tlf.*\\.[rR]$",
  outputs = list()
)
```

## Arguments

- programs_dir:

  Folder that holds the programs. `NULL` gives an empty table.

- pattern:

  Regular expression that identifies analysis output programs by file
  name.

- outputs:

  Named list of output numbers and titles; see above.

## Value

A data frame with the columns of the template table: `Program Name`,
`Output Number`, `Title` and `Input Dataset`.

## Details

The input datasets are found in the programs (see
[`adrg_program_inputs()`](https://phuse-org.github.io/adrgOS/reference/adrg_program_inputs.md)).
Output numbers and titles cannot be read from a program reliably, so
they are supplied through `outputs`: a named list with one entry per
program file name, each a list with `number` and `title`.
