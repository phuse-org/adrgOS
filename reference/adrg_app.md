# Complete an ADRG in the browser

Opens an app for the study settings of an ADRG written from the Quarto
template. It shows the completion status of the document, and has a form
for each part of `adrg.yml`: the paths to the study's files, what each
dataset is used for, the answers to the checked questions, the
estimands, the protocol, the output programs and packages, conformance,
and the other details. Each form is saved to `adrg.yml`, keeping its
comments, and the status is updated. The ADRG can then be rendered as a
draft or as the final document.

## Usage

``` r
adrg_app(path = ".", launch.browser = TRUE, ...)
```

## Arguments

- path:

  Folder of the study's ADRG: the folder that holds, or will hold,
  `adrg.qmd` and `adrg.yml`. A folder without them can be started from
  the template in the app.

- launch.browser:

  Whether to open the app in the browser.

- ...:

  Passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html), for
  example `port`.

## Value

Called for its side effect: it runs until the app is closed.

## Details

The narrative text is written in `adrg.qmd`, outside the app. The status
lists the sections whose text is still to do.

Two forms can look up details that the study's files do not record: the
protocol, on ClinicalTrials.gov
([`adrg_trial()`](https://phuse-org.github.io/adrgOS/reference/adrg_trial.md)),
and the package titles at the locked versions, on CRAN
([`adrg_cran_titles()`](https://phuse-org.github.io/adrgOS/reference/adrg_cran_titles.md)).
Only the NCT number, and the package names and versions, are sent.

The app needs the shiny and bslib packages. Rendering needs Quarto and
the adrgOS package installed.

## Examples

``` r
if (FALSE) { # \dontrun{
adrg_app("my-study/adrg")
} # }
```
