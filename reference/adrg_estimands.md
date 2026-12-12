# Estimands and estimators (ADRG Section 3.1)

Builds the Estimands and Estimators table of the ADRG. No file of a
submission records the estimands in a standard form: they are defined in
the statistical analysis plan. They are therefore supplied through
`estimands`, the `estimands:` entry of `adrg.yml`.

## Usage

``` r
adrg_estimands(estimands = list())
```

## Arguments

- estimands:

  List of estimands; see above.

## Value

A data frame with the columns of the template table:
`Estimand/ Estimator ID`, `Descriptor` and `Description`. With no
estimands it has no rows, which
[`adrg_table()`](https://phuse-org.github.io/adrgOS/reference/adrg_table.md)
prints as the empty table of the blank template.

## Details

`estimands` is a list with one entry per estimand, each a list with:

- `id`: the identifier of the estimand or estimator, such as `"E1"`.

- `descriptor`: a short name, such as `"Overall survival, primary"`.

- `description`: the estimand in words. Separate paragraphs with a blank
  line.

The entries can also be named by identifier, in which case `id` is not
needed.

## Examples

``` r
adrg_estimands(list(
  list(
    id = "E1", descriptor = "Overall survival, primary",
    description = "Hazard ratio for death from any cause in all randomised subjects."
  )
))
#>   Estimand/ Estimator ID                Descriptor
#> 1                     E1 Overall survival, primary
#>                                                         Description
#> 1 Hazard ratio for death from any cause in all randomised subjects.
```
