# Write the ADRG completion guideline

Writes the PHUSE "Completion Guidelines: Open-Source (i.e., R) ADRG
Submission", version 2, aligned to ADRG Template v2.0. It explains how
to complete Section 7 and Appendix I of the ADRG when the analysis is
programmed in R.
[`adrg_prefill()`](https://phuse-org.github.io/adrgOS/reference/adrg_prefill.md)
writes the template it applies to.

## Usage

``` r
adrg_guideline(
  output = "completion-guideline.docx",
  quarto = NULL,
  overwrite = FALSE
)
```

## Arguments

- output:

  Path of the document to write. Its extension sets the format: `.docx`,
  `.pdf` or `.html`.

- quarto:

  Path to the Quarto program. `NULL` looks for it.

- overwrite:

  Whether to replace `output` when it exists.

## Value

The path of the document, invisibly.

## Details

Rendering needs Quarto, but not R packages. Quarto is found on the path,
in RStudio's or Positron's bundled Quarto, through the environment
variable `QUARTO_PATH`, or given as `quarto`.

## Examples

``` r
if (FALSE) { # \dontrun{
adrg_guideline("completion-guideline.pdf")
} # }
```
