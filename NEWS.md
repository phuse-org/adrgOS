# adrgOS 0.0.0.9000

* Added a Quarto version of the PHUSE ADRG template v2.0, copied into a study
  with `use_adrg_template()` and configured through `adrg.yml`, read by
  `adrg_config()`.
* Added functions that generate ADRG tables from the study's files:
  `adrg_standards()`, `adrg_core_variables()`, `adrg_data_dependencies()`,
  `adrg_datasets()`, `adrg_conformance_inputs()`, `adrg_issues()`,
  `adrg_environment()`, `adrg_dataset_programs()`, `adrg_output_programs()` and
  `adrg_packages()`, printed with `adrg_table()`.
* Added `adrg_checks()` and `adrg_answer()`, which suggest answers to ten
  questions of the ADRG from the study's data and metadata.
* Added `adrg_status()` and a draft mode (`adrg_draft_report()`), which report
  what is generated, to confirm and still to do in an ADRG.
* The table functions read more kinds of study: uvr lockfiles, Parquet
  datasets, a single define.xml for tabulation and analysis data, Define-XML
  2.1 standards, programs in subfolders, and Pinnacle 21 Excel reports.
* Added `adrg_guideline()`, which writes the PHUSE completion guideline for R
  submissions as Word, PDF or HTML.
* Added `adrg_prefill()`, which writes a prefilled ADRG as a Word document in
  one call, to be completed in Word.
* Added `adrg_estimands()`, which builds the Section 3.1 table from the
  `estimands:` entry of `adrg.yml`.
* Added `adrg_protocol()` (Section 2.1), `adrg_source_data()` (Section 1.4) and
  `adrg_dataset_sections()` (one section per dataset under 5.2), which write
  what the define.xml, the TS dataset and the programs record.
* `adrg_packages()` fills the description of a package with its title.
* Deprecated `list_adam_pgms()` and `list_r_packages()` in favour of
  `adrg_dataset_programs()` and `adrg_packages()`.
* Added the vignette "Writing an ADRG from the Quarto template".
* Initial R package.
