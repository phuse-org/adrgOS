
<!-- README.md is generated from README.Rmd. Please edit that file -->

# adrgOS

adrgOS helps write the Analysis Data Reviewer’s Guide (ADRG) of a study.
It ships a Quarto version of the PHUSE ADRG template v2.0 and the PHUSE
completion guideline for R submissions. Tables are generated from the
study’s programs, lockfile, define.xml files, datasets and validation
report; ten questions get an answer or evidence suggested from the data;
the rest is written by hand.

## Get started

adrgOS renders documents with [Quarto](https://quarto.org), which must
be installed. The Quarto bundled with RStudio works when its path is set
in the environment variable `QUARTO_PATH`.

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

Each document can be written as `.docx`, `.pdf` or `.html`. Give only
the study’s files you have; the sections they would fill keep the
template prompt.

Two packages are needed only for some kinds of study files:

- [readxl](https://readxl.tidyverse.org) to read a Pinnacle 21 Excel
  validation report;
- [arrow](https://arrow.apache.org/docs/r/) to read datasets stored as
  Parquet.

``` r
install.packages(c("readxl", "arrow"))
```

## Keeping the ADRG in Quarto

`adrg_prefill()` writes a Word document to be finished in Word. To keep
writing in the Quarto source instead, so that the tables can be
generated again when the study changes, copy the template into the
study:

``` r
adrgOS::use_adrg_template("my-study/adrg")       # copy the template
adrgOS::adrg_status("my-study/adrg/adrg.qmd")    # list what is left to do
```

Set the paths to the study’s files in `adrg.yml`, write the narrative in
`adrg.qmd`, and render with `quarto render adrg.qmd`.

Or fill `adrg.yml` in the browser, with the completion status beside it:

``` r
install.packages(c("shiny", "bslib"))
adrgOS::adrg_app("my-study/adrg")
```

Its home screen lists what is left to do as actions: connect a file,
check what was read, confirm a suggestion, fill in a fact, write a
section. Each action opens the form that does it, and the list can be
handed over as a checklist; `adrgOS::adrg_actions()` gives the same list
in R. The app has a form for each part of `adrg.yml`: the study’s files,
what each dataset is used for, the answers to the checked questions, the
estimands, the protocol, the output programs and packages, and
conformance. It can look up the protocol on ClinicalTrials.gov and the
package titles on CRAN, and renders the draft or final ADRG. The
narrative is still written in `adrg.qmd`.

## Learn more

- The walkthrough [Writing an ADRG from the Quarto
  template](https://phuse-org.github.io/adrgOS/articles/adrg-template.html)
  follows a study from an empty folder to a finished ADRG.
- `inst/templates/adrg-v2/README.md` is the reference for the template
  itself.
- `dev/pilot3` holds a worked example for the R Consortium Submission
  Pilot 3.
