# ADRG Template v2.0 (Quarto)

`adrg.qmd` is a Quarto representation of the PHUSE *ADRG Template with LDCP v2.0*
(public review version, updated 9 January 2026). The source Word file is kept in
[phuse-org/OSDocuMeta](https://github.com/phuse-org/OSDocuMeta/tree/update-proposals-readme/dev/Proposals).

The template is language-agnostic, like the Word file. Guidance for R submissions
is in the *Completion Guideline for Open-Source (R) ADRG Submission v2*, and a
worked example is in `dev/pilot3/adrg-v2.qmd`.

## Starting an ADRG for a study

``` r
adrgOS::use_adrg_template("path/to/study/adrg")
```

This copies `adrg.qmd`, `adrg.yml` and `reference.docx` into the study folder.

1.  Edit `adrg.yml`: set the paths to the study's programs folder, renv lockfile,
    define.xml files, dataset folders and validation issue summary, and add the
    details that are not in those files.
2.  Write the narrative in `adrg.qmd`, in place of the prompts.
3.  Render with `quarto render adrg.qmd`.

These tables and sections are generated from the study's files:

| Table                             | Function                   | From the files                                     | From `adrg.yml`                        |
|-----------------------------------|----------------------------|----------------------------------------------------|----------------------------------------|
| 1.3 Standards and dictionaries    | `adrg_standards()`         | Standards, Define-XML version, dictionaries        | Anything the define.xml does not list  |
| 1.4 Source data                   | `adrg_source_data()`       | Source datasets each dataset program reads         |                                        |
| 2.1 Protocol number and title     | `adrg_protocol()`          | Number (define.xml), title (TS dataset)            | Protocol versions                      |
| 3.1 Estimands and estimators      | `adrg_estimands()`         |                                                    | The estimands, from the SAP            |
| 3.2 Core variables                | `adrg_core_variables()`    | ADSL variables found in most datasets, with labels |                                        |
| 4.2 Data dependencies             | `adrg_data_dependencies()` | Analysis datasets each program reads               |                                        |
| 5.2 Analysis datasets             | `adrg_datasets()`          | Datasets, labels, classes                          | Efficacy/safety, baseline, primary     |
| 5.2 One section per dataset       | `adrg_dataset_sections()`  | Heading, structure, key variables, comment         | Description, date imputation rules     |
| 6.1 Conformance inputs            | `adrg_conformance_inputs()`|                                                    | Software and rule versions             |
| 6.2 Issues summary                | `adrg_issues()`            | Issues in the validation report (.csv or .xlsx)    | Explanation of each issue              |
| Section 7 software table          | `adrg_environment()`       | R version, package management tool                 | Operating system, other software       |
| 7.1 Analysis dataset programs     | `adrg_dataset_programs()`  | Programs, output datasets, packages                |                                        |
| 7.2 Analysis output programs      | `adrg_output_programs()`   | Programs, input datasets                           | Output numbers and titles              |
| Appendix I Packages submitted     | `adrg_packages()`          | Packages, versions, titles, dependencies, classification | Other descriptions, packages not in lockfile |

What the study's files can look like:

-   **Programs** in one folder or in subfolders of it. File name patterns in
    `adrg.yml` say which are dataset programs, output programs and, optionally,
    shared helpers that the others source.
-   **Lockfile** of renv (`renv.lock`) or of uvr (`uvr.lock`).
-   **define.xml** in Define-XML 2.0 or 2.1, as one file for the analysis data
    and one for the tabulation data, or as one file for both.
-   **Datasets** (the analysis datasets, `dm`, `ts`) as `.xpt`, `.sas7bdat`, `.rds` or, with the arrow
    package installed, `.parquet`.
-   **Validation report** as a Pinnacle 21 Excel report or a CSV issue summary.
    From the Excel report the software and rules configuration are also read
    into 6.1.

Controlled terminology versions are read from Define-XML 2.1 files; Define-XML
2.0 does not record them, so give them in `adrg.yml`.

Ten questions are checked against the study's files by `adrg_checks()`: ARM
versus TRTxxP, ACTARM versus TRTxxA, planned and actual treatment variables and
treatment grouping variables (3.3), windowing and unscheduled visits (3.5),
date imputation (3.6), intermediate datasets (4.3), screen failures and ongoing
study (5.1). Each shows a suggested answer with its evidence, marked "to
confirm". Where the files cannot settle the question, such as whether
unscheduled visits are used in an analysis, only the evidence is shown and the
prompt stays. Give the confirmed
answer under `answers:` in `adrg.yml` and it replaces the suggestion. A
suggestion only reports what the files show: the author remains responsible
for the answer. The other questions are answered by hand in `adrg.qmd`.

For 6.2, export the issue summary of the validation report to CSV, or point to
the Excel report (this needs the readxl package). Columns are matched by name;
see `?adrg_issues`.

## A prefilled Word document

`adrgOS::adrg_prefill("adrg.docx", programs = ..., lockfile = ..., define = ...)`
writes the ADRG as a Word document in one call, with the tables filled, the
checked questions answered with a suggestion, and the template prompts left in
every other section. Use it when the ADRG is to be completed in Word. The
steps above are for writing in `adrg.qmd`, which keeps the document
reproducible when the study changes.

## What is left to do

The document mixes three kinds of content: tables generated from the study's
files, answers suggested by the checks, and text written by hand.
`adrg_status()` lists every section by kind and says what is still open:

``` r
adrgOS::adrg_status("adrg.qmd")
#> ADRG completion: 42 done, 10 to confirm, 0 to do
```

| Status     | Generated table                         | Suggested answer                    | Hand-written text                  |
|------------|-----------------------------------------|-------------------------------------|------------------------------------|
| To do      | A path is not set, or cells are empty   | No answer and no suggestion         | Template prompts or empty rows remain |
| To confirm | A cell contains "To confirm"            | Suggested, not yet in `answers:`    | The text contains "To confirm"     |
| Done       | Complete                                | Answered in `adrg.yml`              | No prompts remain                  |

Write "To confirm" anywhere in the text or in `adrg.yml` to mark an open point;
the status finds it. The status shows what remains to be filled in. It does not
judge whether what has been written is correct.

Set `draft: true` in `adrg.yml` to render a draft: the document then starts
with the completion status, and a note in square brackets follows each
generated table and confirmed answer, saying where it comes from. Set it back
to `false` for the final document.

With no paths set in `adrg.yml`, the document renders as the blank template.
The remaining tables and all narrative are filled in by hand. The section for
each dataset under 5.2 needs the identifier `sec-` plus the dataset name in
lower case, for example `{#sec-adsl}`, so that the inventory table links to it.

## Files

| File                         | Purpose                                                                      |
|------------------------------|------------------------------------------------------------------------------|
| `adrg.qmd`                   | The ADRG template                                                            |
| `adrg.yml`                   | Study settings read by the template                                          |
| `reference.docx`             | Word styles, header and footer taken from the PHUSE Word template            |
| `completion-guideline-r.qmd` | The Completion Guideline for Open-Source (R) ADRG Submission v2, as Quarto   |
| `reference-guideline.docx`   | Word styles, header and footer taken from the Completion Guideline Word file |

The two reference documents are built from the PHUSE Word files with
`dev/make_adrg_reference_docx.py`. Run it again when a Word file changes.

## Rendering

``` bash
quarto render adrg.qmd              # all formats
quarto render adrg.qmd --to docx    # Word
quarto render adrg.qmd --to typst   # PDF
quarto render adrg.qmd --to html    # preview
```

Rendering `adrg.qmd` needs R with the adrgOS package installed, because the
template runs R code to build its tables. PDF output uses Typst, which is
bundled with Quarto, so no LaTeX installation is needed. The same commands
apply to `completion-guideline-r.qmd`, which needs no R.

## How the template was read

The Word file contains tracked changes and comments. The template reflects the
document with all tracked changes accepted.

## Deviations from the Word template

The headings, prompts, questions and tables match the Word file. The following
defects in the Word file are corrected here and should be reported back to the
template authors.

| Location | Word template | This template |
|---|---|---|
| Table of contents | Lists 7.3 Macro/Function Programs, 7.4 Proprietary R Packages and 7.5 Open-source R Analysis Packages, which are not in the body | Generated from the headings |
| Table of contents | Calls Appendix I "Lab Reference Ranges for Specific Populations Supporting Analysis" and lists an Appendix II | Appendix I is "Macros, Functions or Packages Submitted", as in the body; no Appendix II |
| Table of contents | Section 3.4 is "Subject Issues"; the body says "Participant Issues" | "Participant Issues" |
| Table of contents | "Adjudication Data" is missing, and 7.1 is "ADaM Programs" | Adjudication Data is 3.7; 7.1 is "Analysis Dataset Programs", as in the body |
| Section 5.2 | The Efficacy/Safety/Immunogenicity column header contains duplicated, truncated text | "Efficacy (E) / Safety (S) / Immunogenicity (I)" |
| Section 7 | Two empty tables follow the software table, and an empty table under a blank heading follows 7.2 (left over from deleted examples and the former Macro/Function Programs section) | Removed |
| Section 7.1 | Column header reads "Macro/PackagesUsed" | "Macro/Packages Used" |
| Appendix I | Heading reads "Appendix I- Macros, ..." and is followed by three empty headings | "Appendix I: Macros, ..."; empty headings removed |

Two changes follow from the move to Quarto:

-   Dataset sections under 5.2 are numbered automatically. The Word template's
    instruction to edit the header number by hand is replaced by an instruction to
    keep the section identifier in step with the inventory table link.
-   The Legacy Data Conversion Plan and Report Appendix restarts its numbering at 1
    in the Word file. Its headings are unnumbered in Quarto, with the numbers typed
    into the heading text.

## Known limitations

-   The Word page header reads "Study \<Protocol Number\>", as in the Word
    template, where it is looked up from the title page. In the rendered docx it
    is fixed text, so replace the protocol number in the header in Word after
    rendering.
