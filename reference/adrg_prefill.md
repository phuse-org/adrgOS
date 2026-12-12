# Write a prefilled ADRG as a Word document

Builds an ADRG from the template in one step: the tables that adrgOS can
generate are filled from the study's files, the checked yes/no questions
carry a suggested answer, and every other section keeps the prompt of
the template for the author to complete in Word.

## Usage

``` r
adrg_prefill(
  output = "adrg.docx",
  programs = NULL,
  lockfile = NULL,
  define = NULL,
  sdtm_define = NULL,
  adam = NULL,
  sdtm = NULL,
  issues = NULL,
  settings = list(),
  draft = FALSE,
  quarto = NULL,
  overwrite = FALSE
)
```

## Arguments

- output:

  Path of the document to write. Its extension sets the format: `.docx`,
  `.pdf` or `.html`.

- programs:

  Folder that holds the analysis programs.

- lockfile:

  Lockfile of renv or of uvr.

- define:

  define.xml of the analysis data, or of the tabulation and the analysis
  data together.

- sdtm_define:

  define.xml of the tabulation data, when it is a separate file.

- adam, sdtm:

  Folders that hold the analysis and the tabulation datasets.

- issues:

  Validation report: a Pinnacle 21 Excel report or a CSV issue summary.

- settings:

  Further settings, as in `adrg.yml`: either the path to such a file or
  a list, for example `list(programs = list(outputs = "^t_.*[.]R$"))`.
  Paths given as arguments replace those in `settings`.

- draft:

  Whether to add the completion status and the notes that mark generated
  content; see
  [`adrg_draft_report()`](https://phuse-org.github.io/adrgOS/reference/adrg_draft_report.md).

- quarto:

  Path to the Quarto program. `NULL` looks for it.

- overwrite:

  Whether to replace `output` when it exists.

## Value

The path of the document, invisibly. The completion status of the
prefilled document is attached as the attribute `status`.

## Details

Use this when the ADRG is to be finished in Word. To keep writing in the
Quarto source instead, so that the tables can be generated again when
the study changes, start from
[`use_adrg_template()`](https://phuse-org.github.io/adrgOS/reference/use_adrg_template.md).

Rendering needs Quarto. It is found on the path, in RStudio's or
Positron's bundled Quarto, through the environment variable
`QUARTO_PATH`, or given as `quarto`.

## Examples

``` r
if (FALSE) { # \dontrun{
adrg_prefill(
  "adrg.docx",
  programs = "programs", lockfile = "renv.lock", define = "define/define.xml",
  adam = "datasets/adam", sdtm = "datasets/sdtm", issues = "p21-report.xlsx"
)
} # }
```
