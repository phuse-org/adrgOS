# Read the study settings for an ADRG

Reads `adrg.yml`, the file that tells the ADRG template where the
study's programs and lockfile are and supplies the details that cannot
be derived from them. Paths in the file are taken relative to the file
itself.

## Usage

``` r
adrg_config(path = "adrg.yml")
```

## Arguments

- path:

  Path to the settings file.

## Value

A list with the elements `paths`, `programs`, `packages`, `environment`,
`outputs`, `standards`, `datasets`, `answers`, `conformance`, `issues`,
`estimands` and `protocol`, plus any other entries in the file.
`paths$programs` and `paths$lockfile` are `NULL` when they are not set.

## Details

When the file does not exist, or names no paths, the template renders as
the blank ADRG template.

`draft: true` in the file turns on draft mode for the document being
rendered: see
[`adrg_draft_report()`](https://phuse-org.github.io/adrgOS/reference/adrg_draft_report.md).
