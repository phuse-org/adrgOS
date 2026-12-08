
<!-- README.md is generated from README.Rmd. Please edit that file -->

# adrgOS

WIP : Provide tools to be able to fill in sections into the ADRG file.

## Writing an ADRG

adrgOS ships a Quarto version of the PHUSE ADRG template v2.0. Tables are
generated from the study's programs, renv lockfile, define.xml files and
validation report; ten questions get an answer or evidence suggested from the data;
the rest is written by hand.

``` r
adrgOS::use_adrg_template("my-study/adrg")       # copy the template
adrgOS::adrg_status("my-study/adrg/adrg.qmd")    # list what is left to do
```

Set the paths to the study's files in `adrg.yml`, write the narrative in
`adrg.qmd`, and render with `quarto render adrg.qmd`.

To get a prefilled Word document to finish in Word instead, one call is enough:

``` r
adrgOS::adrg_prefill(
  "adrg.docx",
  programs = "programs", lockfile = "renv.lock", define = "define/define.xml",
  adam = "datasets/adam", sdtm = "datasets/sdtm", issues = "p21-report.xlsx"
)
```

The vignette `vignette("adrg-template", package = "adrgOS")` walks through the
steps. `inst/templates/adrg-v2/README.md` is the reference for the template
itself, and `dev/pilot3` holds a worked example for the R Consortium
Submission Pilot 3.
