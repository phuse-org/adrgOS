# Conformance inputs (ADRG Section 6.1)

Builds the Conformance Inputs table of the ADRG: the software and the
version of the validation rules used to check the datasets and the
define.xml. These are supplied through `conformance`, a list with the
entries `datasets` and `define`, each a list with `software` and
`rules`.

## Usage

``` r
adrg_conformance_inputs(conformance = list(), report = NULL)
```

## Arguments

- conformance:

  List of software and rule versions; see above.

- report:

  Path to the validation report, as given to
  [`adrg_issues()`](https://phuse-org.github.io/adrgOS/reference/adrg_issues.md).

## Value

A data frame with the columns `Content`, `Software Name and Version` and
`Version of Validation Rules`, and the rows `Datasets` and `Define-XML`.

## Details

When `report` is a Pinnacle 21 Excel report, the software and the rules
configuration for the datasets are read from its summary sheet. Entries
in `conformance` replace what is read.

## Examples

``` r
adrg_conformance_inputs(list(
  datasets = list(software = "Pinnacle 21 Community 4.0.2", rules = "ADaM-IG 1.1 (FDA)")
))
#>      Content   Software Name and Version Version of Validation Rules
#> 1   Datasets Pinnacle 21 Community 4.0.2           ADaM-IG 1.1 (FDA)
#> 2 Define-XML                                                        
```
