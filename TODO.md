# To do on `adrg-v2-template`

The aim: a user installs the package, views the template and the completion
guideline, and creates the ADRG of their study.

Tested on 2026-12-08 by installing from GitHub into a clean library.

## What works

- Install with `remotes::install_github("phuse-org/adrgOS@adrg-v2-template")`.
- View the blank template: `adrg_prefill("blank.docx")` with no study paths.
- Create the study's ADRG: `adrg_prefill()` in one call, or
  `use_adrg_template()`, fill `adrg.yml`, render.

## To do before merging

- [ ] **View the completion guideline.** It ships as
      `inst/templates/adrg-v2/completion-guideline-r.qmd`, but nothing copies,
      renders or opens it. Add `adrg_guideline()`, which writes it as Word or
      PDF the way `adrg_prefill()` does for the template.
- [ ] **Get started in the README.** Four commands: install, view the
      guideline, view the blank template, create the study's ADRG. Say that
      Quarto is required, and that `readxl` (Excel validation report) and
      `arrow` (parquet datasets) are optional installs.
- [ ] **Author details in `DESCRIPTION`.** Still the placeholder "First Last".
- [ ] **Pull request to `main`.** Until it is merged, a plain
      `install_github("phuse-org/adrgOS")` gives none of this, and the pkgdown
      site does not show the vignette. `install_github()` does not install
      vignettes by default, so the site is where users will read the
      walkthrough.

## To raise with the team in the pull request

- `list_adam_pgms()` and `list_r_packages()` are deprecated in favour of
  `adrg_dataset_programs()` and `adrg_packages()`. `list_adam_pgms()` also
  lists the functions each program calls, which has no replacement yet.
- Issue #25 asks which function should list package dependencies.
- Pilot 3 (`dev/pilot3`) has 10 items marked "To confirm".

## Known limits

- A dataset read through a path held in a variable is not detected as an
  input of a program (Sections 1.4, 4.2 and 7.2).
- Package titles come from the installed packages when the lockfile does not
  record them, so they can differ from the locked version.
- The estimand questions of Sections 3.6 and 5.1 are answered by hand.
