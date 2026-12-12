# To do on adrg-v2-template

The aim: a user installs the package, views the template and the
completion guideline, and creates the ADRG of their study.

Tested on 2026-12-08 by installing from GitHub into a clean library.

## What works

- Install with
  `remotes::install_github("phuse-org/adrgOS@adrg-v2-template")`.
- View the blank template: `adrg_prefill("blank.docx")` with no study
  paths.
- Create the study’s ADRG:
  [`adrg_prefill()`](https://phuse-org.github.io/adrgOS/reference/adrg_prefill.md)
  in one call, or
  [`use_adrg_template()`](https://phuse-org.github.io/adrgOS/reference/use_adrg_template.md),
  fill `adrg.yml`, render.

## To do before merging

**View the completion guideline.**
[`adrg_guideline()`](https://phuse-org.github.io/adrgOS/reference/adrg_guideline.md)
writes it as Word, PDF or HTML.

**Get started in the README.** Install, view the guideline, view the
blank template, create the study’s ADRG; Quarto required, `readxl` and
`arrow` optional.

**Author details in `DESCRIPTION`.** Lovemore Gakava, author and
maintainer.

**Pull request to `main`.** Until it is merged, a plain
`install_github("phuse-org/adrgOS")` gives none of this, and the pkgdown
site does not show the vignette. `install_github()` does not install
vignettes by default, so the site is where users will read the
walkthrough.

**App designed around actions** (agreed mockup:
<https://claude.ai/artifact/HsU9CfKkMrSvh1jz1nkQmV>): action list as
home, one-at-a-time confirming, tables, unsaved changes. Look and feel
is still the neutral default; a house or PHUSE style can follow.

**App for option B.**
[`adrg_app()`](https://phuse-org.github.io/adrgOS/reference/adrg_app.md):
forms for `adrg.yml`, the status, rendering; lookups on
ClinicalTrials.gov and CRAN.

## To raise with the team in the pull request

- The app adds shiny and bslib to Suggests, and two network lookups
  (ClinicalTrials.gov, crandb.r-pkg.org) that send only an NCT number or
  package names and versions.

- [`list_adam_pgms()`](https://phuse-org.github.io/adrgOS/reference/list_adam_pgms.md)
  and
  [`list_r_packages()`](https://phuse-org.github.io/adrgOS/reference/list_r_packages.md)
  are deprecated in favour of
  [`adrg_dataset_programs()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_programs.md)
  and
  [`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md).
  [`list_adam_pgms()`](https://phuse-org.github.io/adrgOS/reference/list_adam_pgms.md)
  also lists the functions each program calls, which has no replacement
  yet.

- Issue \#25 asks which function should list package dependencies.

- Pilot 3 (`dev/pilot3`) has 10 items marked “To confirm”.

## Known limits

- A dataset read through a path held in a variable is not detected as an
  input of a program (Sections 1.4, 4.2 and 7.2).
- Package titles come from the installed packages when the lockfile does
  not record them, so they can differ from the locked version.
  [`adrg_cran_titles()`](https://phuse-org.github.io/adrgOS/reference/adrg_cran_titles.md)
  reads them at the locked version, but only on request.
- Saving `answers:` and other entries with multi-line text writes the
  entry again in a plain style: the content is kept, `>-` folding is
  not.
- The estimand questions of Sections 3.6 and 5.1 are answered by hand.
