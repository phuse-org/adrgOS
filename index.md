# adrgOS

adrgOS helps write the Analysis Data Reviewer’s Guide (ADRG) of a study.
It ships a Quarto version of the PHUSE ADRG template v2.0 and the PHUSE
completion guideline for R submissions. Tables are generated from the
study’s programs, lockfile, define.xml files, datasets and validation
report; ten questions get an answer or evidence suggested from the data;
the rest is written by hand.

## Get started

adrgOS renders documents with [Quarto](https://quarto.org), which must
be installed. Quarto bundled with RStudio or Positron is detected
automatically; if Quarto is installed elsewhere and not on your `PATH`,
set its path in the environment variable `QUARTO_PATH`.

``` r

# 1. Install
install.packages("remotes")
remotes::install_github("phuse-org/adrgOS")

# 2. View the completion guideline
adrgOS::adrg_guideline("completion-guideline.pdf")

# 3. View the blank template
adrgOS::adrg_prefill("adrg-template.docx")

# 4. Create the study's ADRG, prefilled from its files
adrgOS::adrg_prefill(
  "adrg.docx",
  programs = "programs", lockfile = "renv.lock", define = "define/define.xml",
  adam = "datasets/adam", sdtm = "datasets/sdtm", issues = "p21-report.xlsx"
)
```

Each document can be written as `.docx`, `.pdf` (via Quarto’s bundled
Typst, no LaTeX required) or `.html`. Give only the study’s files you
have; sections whose files are omitted keep the template prompt.

Datasets stored as `.xpt`, `.sas7bdat` or `.rds`, CSV validation
reports, and `renv.lock` or `uvr.lock` lockfiles work out of the box.
Two optional packages are needed only for other formats:

- [readxl](https://readxl.tidyverse.org) to read a Pinnacle 21 Excel
  validation report;
- [arrow](https://arrow.apache.org/docs/r/) to read datasets stored as
  Parquet.

``` r

# Install only what you need
install.packages(c("readxl", "arrow"))
```

## Keeping the ADRG in Quarto

[`adrg_prefill()`](https://phuse-org.github.io/adrgOS/reference/adrg_prefill.md)
writes a standalone document (usually Word, to be finished in Word). To
keep writing in the Quarto source instead, so that the tables can be
generated again when the study changes, copy the template into the
study:

``` r

adrgOS::use_adrg_template("my-study/adrg")       # copy the template
adrgOS::adrg_status("my-study/adrg/adrg.qmd")    # list what is left to do
```

Set the paths to the study’s files in `adrg.yml`, write the narrative in
`adrg.qmd`, and render with `quarto render my-study/adrg/adrg.qmd`.

Or fill `adrg.yml` in the browser, with the completion status beside it
(if the folder has no template yet, the app can start one for you):

``` r

install.packages(c("shiny", "bslib"))
adrgOS::adrg_app("my-study/adrg")
```

Its home screen lists what is left to do as actions: connect a file,
check what was read, confirm a suggestion, fill in a fact, write a
section. Each action opens the form that does it (or jumps to that
section in `adrg.qmd` in RStudio), and the list can be handed over as a
checklist;
[`adrgOS::adrg_actions()`](https://phuse-org.github.io/adrgOS/reference/adrg_actions.md)
gives the same list in R. The app has a form for each part of
`adrg.yml`: the study’s files, what each dataset is used for, the
answers to the checked questions, the estimands, the protocol, the
output programs and packages, conformance, and standards and software
environment details. On request, it can look up the protocol on
ClinicalTrials.gov and package titles on CRAN (sending only the NCT
number or package names and versions), and it renders the draft or final
ADRG. The narrative is still written in `adrg.qmd`.

## Learn more

- The walkthrough [Writing an ADRG from the Quarto
  template](https://phuse-org.github.io/adrgOS/articles/adrg-template.html)
  follows a study from an empty folder to a finished ADRG.
- [inst/templates/adrg-v2/README.md](https://github.com/phuse-org/adrgOS/blob/main/inst/templates/adrg-v2/README.md)
  is the reference for the template itself.
- [dev/pilot3](https://github.com/phuse-org/adrgOS/tree/main/dev/pilot3)
  holds a worked example for the R Consortium Submission Pilot 3.
