# Sections that describe each analysis dataset (ADRG Section 5.2)

Writes one section per analysis dataset under the Analysis Datasets
inventory: a heading that the inventory table of
[`adrg_datasets()`](https://phuse-org.github.io/adrgOS/reference/adrg_datasets.md)
links to, the structure and key variables recorded in the define.xml,
and the author's description of the dataset.

## Usage

``` r
adrg_dataset_sections(define = NULL, datasets = list(), level = 3)
```

## Arguments

- define:

  Path to the define.xml of the analysis data. `NULL` gives the sections
  of the blank template.

- datasets:

  Named list of details per dataset; see above.

- level:

  Heading level of the sections.

## Value

A character string of class `knit_asis`.

## Details

The description is not in the define.xml and is supplied through
`datasets`, the same list that
[`adrg_datasets()`](https://phuse-org.github.io/adrgOS/reference/adrg_datasets.md)
takes: each dataset's entry can hold `description`, the text of the
section, and `date_imputation`, its date imputation rules. A dataset
with no description keeps the prompt of the template.
