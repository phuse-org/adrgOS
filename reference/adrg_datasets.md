# Analysis dataset inventory (ADRG Section 5.2)

Builds the Analysis Datasets table of the ADRG. The datasets, their
labels and their classes are read from the define.xml. What each dataset
is used for is not recorded there and is supplied through `datasets`.

## Usage

``` r
adrg_datasets(define = NULL, datasets = list(), sections = NULL)
```

## Arguments

- define:

  Path to the define.xml of the analysis (ADaM) data. `NULL` gives the
  rows of the blank template.

- datasets:

  Named list of details per dataset; see above.

- sections:

  Identifiers of the sections in the document, used to decide which
  datasets to link. `NULL` reads them from the document being rendered;
  outside a render every dataset is linked.

## Value

A data frame with the columns of the template table.

## Details

`datasets` is a named list with one entry per dataset, each a list with
any of:

- `purpose`: `"E"`, `"S"` or `"I"` (efficacy, safety, immunogenicity),
  or a combination such as `"E/S"`.

- `baseline`, `other`, `primary`: `true` to mark the column with an X.

ADSL is marked as baseline or other participant characteristics unless
`datasets` says otherwise.

Each dataset name links to the section that describes it. Give that
section the identifier `sec-` followed by the dataset name in lower
case, for example
`### ADSL - Subject-Level Analysis Dataset {#sec-adsl}`. A dataset whose
section is not yet in the document is listed without a link, and
[`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
reports the sections that are missing.
