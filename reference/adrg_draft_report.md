# Print the completion status inside a draft ADRG

For use in a code chunk of the Quarto template. When `draft: true` is
set in `adrg.yml`, prints the result of
[`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
for the document being rendered as a section at the start of the
document. Otherwise prints nothing.

## Usage

``` r
adrg_draft_report(study, input = knitr::current_input(dir = TRUE))
```

## Arguments

- study:

  The settings returned by
  [`adrg_config()`](https://phuse-org.github.io/adrgOS/reference/adrg_config.md).

- input:

  The file being rendered.

## Value

A character string of class `knit_asis`.

## Details

In draft mode
[`adrg_table()`](https://phuse-org.github.io/adrgOS/reference/adrg_table.md)
and
[`adrg_answer()`](https://phuse-org.github.io/adrgOS/reference/adrg_answer.md)
also add a note in square brackets after each generated table and
confirmed answer, saying where the content comes from.
