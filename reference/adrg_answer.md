# Print the answer to a yes/no question of the ADRG

For use in a code chunk of the Quarto template, after a question. Prints
the confirmed answer from `adrg.yml` when there is one. Otherwise prints
the suggestion from
[`adrg_checks()`](https://phuse-org.github.io/adrgOS/reference/adrg_checks.md),
marked as a suggestion to confirm. With neither, prints the prompt of
the blank template.

## Usage

``` r
adrg_answer(checks, id)
```

## Arguments

- checks:

  The data frame returned by
  [`adrg_checks()`](https://phuse-org.github.io/adrgOS/reference/adrg_checks.md).

- id:

  The `id` of the question.

## Value

A character string of class `knit_asis`.
