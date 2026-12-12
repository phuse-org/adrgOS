# Print a data frame as an ADRG template table

Turns a data frame into a table in the style of the ADRG template, for
use in a code chunk of the Quarto template. A data frame with no rows is
printed as the empty table of the blank template, so the same chunk
serves both the blank template and a study's ADRG.

## Usage

``` r
adrg_table(
  data,
  widths = NULL,
  empty_rows = 1,
  header = TRUE,
  empty_text = NULL
)
```

## Arguments

- data:

  A data frame whose column names are the table headers.

- widths:

  Relative column widths, as percentages. `NULL` leaves the widths to
  the output format.

- empty_rows:

  Number of blank rows to print when `data` has no rows.

- header:

  Whether to print the column names as a header row. With `FALSE` the
  header row is left empty and the first column is shown in bold, as in
  the software table of Section 7.

- empty_text:

  Text to print in place of the table when `data` has no rows. `NULL`
  prints the empty table.

## Value

A character string of class `knit_asis`, which knitr writes into the
document as markdown.

## Details

A cell can hold more than one paragraph: separate them with a blank line
(`"Initial:\n\nFinal:"`).

## Examples

``` r
adrg_table(data.frame(`Program Name` = "adsl.r", Output = "adsl.xpt", check.names = FALSE))
#> [1] "\n| **Program Name** | **Output** |\n| --- | --- |\n| adsl.r | adsl.xpt |\n"
#> attr(,"class")
#> [1] "knit_asis"
#> attr(,"knit_cacheable")
#> [1] NA
```
