# Changelog

## adrgOS 0.0.0.9000

- Added a Quarto version of the PHUSE ADRG template v2.0, copied into a
  study with
  [`use_adrg_template()`](https://phuse-org.github.io/adrgOS/reference/use_adrg_template.md)
  and configured through `adrg.yml`, read by
  [`adrg_config()`](https://phuse-org.github.io/adrgOS/reference/adrg_config.md).
- Added functions that generate ADRG tables from the study’s files:
  [`adrg_standards()`](https://phuse-org.github.io/adrgOS/reference/adrg_standards.md),
  [`adrg_core_variables()`](https://phuse-org.github.io/adrgOS/reference/adrg_core_variables.md),
  [`adrg_data_dependencies()`](https://phuse-org.github.io/adrgOS/reference/adrg_data_dependencies.md),
  [`adrg_datasets()`](https://phuse-org.github.io/adrgOS/reference/adrg_datasets.md),
  [`adrg_conformance_inputs()`](https://phuse-org.github.io/adrgOS/reference/adrg_conformance_inputs.md),
  [`adrg_issues()`](https://phuse-org.github.io/adrgOS/reference/adrg_issues.md),
  [`adrg_environment()`](https://phuse-org.github.io/adrgOS/reference/adrg_environment.md),
  [`adrg_dataset_programs()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_programs.md),
  [`adrg_output_programs()`](https://phuse-org.github.io/adrgOS/reference/adrg_output_programs.md)
  and
  [`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md),
  printed with
  [`adrg_table()`](https://phuse-org.github.io/adrgOS/reference/adrg_table.md).
- Added
  [`adrg_checks()`](https://phuse-org.github.io/adrgOS/reference/adrg_checks.md)
  and
  [`adrg_answer()`](https://phuse-org.github.io/adrgOS/reference/adrg_answer.md),
  which suggest answers to ten questions of the ADRG from the study’s
  data and metadata.
- Added
  [`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
  and a draft mode
  ([`adrg_draft_report()`](https://phuse-org.github.io/adrgOS/reference/adrg_draft_report.md)),
  which report what is generated, to confirm and still to do in an ADRG.
- The table functions read more kinds of study: uvr lockfiles, Parquet
  datasets, a single define.xml for tabulation and analysis data,
  Define-XML 2.1 standards, programs in subfolders, and Pinnacle 21
  Excel reports.
- Added
  [`adrg_app()`](https://phuse-org.github.io/adrgOS/reference/adrg_app.md),
  a Shiny app for completing an ADRG written from the Quarto template.
  Its home screen is the list of open actions, each opening the form
  that closes it; suggested answers are confirmed one at a time; long
  lists are edited as tables; every form shows its unsaved changes. It
  renders the draft or final ADRG. It needs the shiny and bslib
  packages.
- Added
  [`adrg_actions()`](https://phuse-org.github.io/adrgOS/reference/adrg_actions.md),
  which lists what is left to do in an ADRG as actions (connect, check,
  confirm, fill in, write), and prints them as a checklist to share out.
- Added
  [`adrg_update_config()`](https://phuse-org.github.io/adrgOS/reference/adrg_update_config.md),
  which writes entries of `adrg.yml` and keeps its comments.
- Added
  [`adrg_trial()`](https://phuse-org.github.io/adrgOS/reference/adrg_trial.md),
  which reads the protocol number and title of a study from
  ClinicalTrials.gov, and
  [`adrg_cran_titles()`](https://phuse-org.github.io/adrgOS/reference/adrg_cran_titles.md),
  which reads the titles of packages at their locked versions from CRAN.
- Text in datasets that is not valid UTF-8 is read as Windows-1252, as
  SAS transport files often are. Before, such text stopped Section 2.1.
- Added
  [`adrg_guideline()`](https://phuse-org.github.io/adrgOS/reference/adrg_guideline.md),
  which writes the PHUSE completion guideline for R submissions as Word,
  PDF or HTML.
- Added
  [`adrg_prefill()`](https://phuse-org.github.io/adrgOS/reference/adrg_prefill.md),
  which writes a prefilled ADRG as a Word document in one call, to be
  completed in Word.
- Added
  [`adrg_estimands()`](https://phuse-org.github.io/adrgOS/reference/adrg_estimands.md),
  which builds the Section 3.1 table from the `estimands:` entry of
  `adrg.yml`.
- Added
  [`adrg_protocol()`](https://phuse-org.github.io/adrgOS/reference/adrg_protocol.md)
  (Section 2.1),
  [`adrg_source_data()`](https://phuse-org.github.io/adrgOS/reference/adrg_source_data.md)
  (Section 1.4) and
  [`adrg_dataset_sections()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_sections.md)
  (one section per dataset under 5.2), which write what the define.xml,
  the TS dataset and the programs record.
- [`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md)
  fills the description of a package with its title.
- Deprecated
  [`list_adam_pgms()`](https://phuse-org.github.io/adrgOS/reference/list_adam_pgms.md)
  and
  [`list_r_packages()`](https://phuse-org.github.io/adrgOS/reference/list_r_packages.md)
  in favour of
  [`adrg_dataset_programs()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_programs.md)
  and
  [`adrg_packages()`](https://phuse-org.github.io/adrgOS/reference/adrg_packages.md).
- Added the vignette “Writing an ADRG from the Quarto template”.
- Initial R package.
