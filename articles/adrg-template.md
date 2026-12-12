# Writing an ADRG from the Quarto template

This walkthrough follows a study from an empty folder to a finished
Analysis Data Reviewer’s Guide (ADRG), using the Quarto version of the
PHUSE ADRG template v2.0 that ships with adrgOS.

The PHUSE completion guideline for R submissions explains what to write
in Section 7 and Appendix I.
[`adrg_guideline()`](https://phuse-org.github.io/adrgOS/reference/adrg_guideline.md)
writes it as Word, PDF or HTML:

``` r

adrg_guideline("completion-guideline.pdf")
```

## How it fits together

An ADRG written this way has three inputs:

| Input | What it holds | Who maintains it |
|----|----|----|
| The study’s files | Programs, renv lockfile, define.xml files, datasets, validation report | The study, as part of the submission |
| `adrg.yml` | Where those files are, plus the facts that no file records | The ADRG author |
| `adrg.qmd` | The template: headings, prompts and the code chunks that build the tables | The ADRG author, for the narrative |

Rendering `adrg.qmd` with Quarto reads the other two and writes the ADRG
as Word, PDF and HTML. The author edits only `adrg.yml`, for facts, and
`adrg.qmd`, for narrative.

The content of the document is of three kinds:

- **Generated tables**, built from the study’s files and completed from
  `adrg.yml`.
- **Suggested answers** to ten of the questions, checked against the
  study’s files and confirmed by the author.
- **Hand-written text**, for everything that only the study team knows.

## Where the hand-written text goes

“Written by hand” means typed into `adrg.qmd`, the source of the
document. It does not mean typed into the Word or PDF file. `adrg.qmd`
holds the prompts of the template and the code chunks side by side:

```` markdown
## Intermediate Datasets

(insert your text here or indicate there are no intermediate datasets)

## Analysis Datasets

```{r}
adrgOS::adrg_table(adrgOS::adrg_datasets(study$paths$define, study$datasets))
```
````

The author replaces the prompt with the study’s text and leaves the code
chunk as it is. On render, Quarto runs the chunks, puts each table
between the paragraphs around it, and writes one finished document.

### Two ways to do the hand-written part

adrgOS automates the tables and the checks; people write the rest. There
are two places to do that writing, and a team can choose either.

|  | Write in `adrg.qmd` | Write in Word |
|----|----|----|
| How | Replace the prompts in `adrg.qmd`, render as often as needed | Render once with the tables filled, then complete the Word file |
| Who it suits | Authors who work in R, Positron or RStudio | Authors and reviewers who work in Word |
| When the study changes | Render again: tables update, text stays | Tables in the Word file do not update; copy the new table in by hand, or render again and redo the edits |
| What [`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md) sees | Everything | Only the generated tables and the answers, not the text written in Word |

For the second way,
[`adrg_prefill()`](https://phuse-org.github.io/adrgOS/reference/adrg_prefill.md)
writes the prefilled Word document in one call, from the paths to the
study’s files:

``` r

adrg_prefill(
  "adrg.docx",
  programs = "programs", lockfile = "renv.lock", define = "define/define.xml",
  adam = "datasets/adam", sdtm = "datasets/sdtm", issues = "p21-report.xlsx"
)
#> Prefilled ADRG written to adrg.docx
#>   11 of 12 tables filled from the study's files (4 complete)
#>   9 of 10 checked questions have a suggested answer or evidence
#>   The other sections keep the template prompts, to complete in the document.
```

The tables are filled, the checked questions carry a suggested answer,
and every other section keeps the prompt of the template. The author
completes the document in Word, which is then the document of record.
Facts that no file records, such as what each dataset is used for, can
be given through `settings` so that they are in the tables from the
start, or typed into the Word tables.

The steps below follow the first way, which keeps the whole document
reproducible.

The two can be combined: write in `adrg.qmd` while the study is still
changing, and move to Word for the last round of review and sign-off.

## Working in the app

Steps 1 to 4 and 6 to 7 can also be done in the browser:

``` r

adrg_app("my-study/adrg")
```

The app starts the ADRG from the template when the folder has none,
shows the completion status of Step 2, has a form for each part of
`adrg.yml` (Steps 3 and 4), and renders a draft or the final document.
The forms save to `adrg.yml` and keep its comments, so the file can
still be edited by hand. Step 5, the narrative, is written in `adrg.qmd`
as below.

## Step 1: start a study

[`use_adrg_template()`](https://phuse-org.github.io/adrgOS/reference/use_adrg_template.md)
copies the template, the settings file and the Word style file into a
folder.

``` r

study_dir <- file.path(tempdir(), "my-study")
use_adrg_template(study_dir)
list.files(study_dir)
#> [1] "adrg.qmd"       "adrg.yml"       "reference.docx"
```

Rendered as it is, this gives the blank ADRG template.

## Step 2: ask what there is to do

[`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
reads the document and its settings and lists each section’s items as
done, to confirm or to do.

``` r

qmd <- file.path(study_dir, "adrg.qmd")
status <- adrg_status(qmd)
table(status$Type, status$Status)
#>                   
#>                    Done To do
#>   Generated           0    14
#>   Hand-written        5    18
#>   Suggested answer    0    10
```

Nothing is filled in yet, so almost everything is to do. Each row says
what is needed to close it:

``` r

knitr::kable(status[c(3, 5, 8, 15), ], row.names = FALSE)
```

| Section | Item | Type | Status | Detail |
|:---|:---|:---|:---|:---|
| 1.3 Study Data Standards and Dictionary Inventory | Standards and dictionary inventory | Generated | To do | Set paths.define and paths.sdtm_define in adrg.yml. |
| 1.4 Source Data Used for Analysis Dataset Creation | Text | Hand-written | To do | 1 template prompt remains. |
| 2.2 Protocol Design in Relation to ADaM Concepts | Text | Hand-written | To do | 1 template prompt remains. |
| 3.3 Treatment Variables | Are both planned and actual treatment grouping variables used in analysis? | Suggested answer | To do | Set the paths in adrg.yml for a suggestion, or answer under answers.treatment_grouping. |

Printing the status gives the same information as a list of the open
items.

## Step 3: point adrg.yml at the study’s files

The paths go under `paths:` in `adrg.yml`, relative to that file:

``` yaml
paths:
  programs: "m5/datasets/study/analysis/adam/programs"
  lockfile: "m5/datasets/study/analysis/adam/programs/renv.lock"
  define: "m5/datasets/study/analysis/adam/datasets/define.xml"
  sdtm_define: "m5/datasets/study/tabulations/sdtm/define.xml"
  adam: "m5/datasets/study/analysis/adam/datasets"
  sdtm: "m5/datasets/study/tabulations/sdtm"
  issues: "validation-issues.csv"
```

Each path feeds particular sections:

| Path | Sections |
|----|----|
| `define`, `sdtm_define` | 1.3 standards and dictionaries, 3.2 core variables, 5.2 dataset inventory, and the checks for 3.3, 3.5 and 3.6 |
| `programs` | 4.2 data dependencies, 7.1 dataset programs, 7.2 output programs, Appendix I packages |
| `lockfile` | Section 7 software table, Appendix I packages |
| `adam`, `sdtm` | The checks for 3.3 and 5.1 |
| `issues` | 6.2 issues summary |

A path that is not set leaves its tables as in the blank template, so
the paths can be added as the files become available.

For this walkthrough only the ADaM define.xml is set, to the one that
ships with adrgOS (from the R Consortium Submission Pilot 3):

``` r

define <- system.file("define.xml", package = "adrgOS")
yml <- file.path(study_dir, "adrg.yml")
yaml::write_yaml(list(paths = list(define = define)), yml)
```

The tables that depend on it can now be generated. These are the calls
the template makes, for Section 3.2:

``` r

knitr::kable(adrg_core_variables(define))
```

| Variable Name | Variable Description                |
|:--------------|:------------------------------------|
| STUDYID       | Study Identifier                    |
| USUBJID       | Unique Subject Identifier           |
| SITEID        | Study Site Identifier               |
| TRTSDT        | Date of First Exposure to Treatment |
| TRTEDT        | Date of Last Exposure to Treatment  |
| AGE           | Age                                 |
| AGEGR1        | Pooled Age Group 1                  |
| AGEGR1N       | Pooled Age Group 1 (N)              |
| RACE          | Race                                |
| RACEN         | Race (N)                            |
| SEX           | Sex                                 |
| SAFFL         | Safety Population Flag              |

and for Section 5.2:

``` r

knitr::kable(adrg_datasets(define))
```

| Dataset - Dataset Label | Class | Efficacy (E) / Safety (S) / Immunogenicity (I) | Baseline or other participant characteristics | Other | Primary Objective |
|:---|:---|:---|:---|:---|:---|
| [ADSL](#sec-adsl) - Subject-Level Analysis Dataset | ADSL |  | X |  |  |
| [ADADAS](#sec-adadas) - ADAS-Cog Analysis | BDS |  |  |  |  |
| [ADLBC](#sec-adlbc) - Analysis Dataset Lab Blood Chemistry | BDS |  |  |  |  |
| [ADTTE](#sec-adtte) - AE Time To 1st Derm. Event Analysis | BDS |  |  |  |  |
| [ADAE](#sec-adae) - Adverse Events Analysis Dataset | ADAM OTHER |  |  |  |  |

The checks give a suggested answer where the files can answer the
question:

``` r

checks <- adrg_checks(define)
knitr::kable(checks[checks$id == "windowing", c("section", "question", "answer", "evidence")], row.names = FALSE)
```

| section | question | answer | evidence |
|:---|:---|:---|:---|
| 3.5 | Was windowing used in one or more analysis datasets? | Yes | Analysis window variables are present in: ADADAS (AWRANGE, AWTARGET, AWTDIFF, AWLO, AWHI, AWU). |

In the rendered document this appears under the question as “Suggested
answer, to confirm: Yes.” followed by the evidence.

## Step 4: add the facts that no file records

The status now shows what the files could not supply:

``` r

status <- adrg_status(qmd)
open <- status[status$Type != "Hand-written" & grepl("^(3\\.2|3\\.5|5\\.2)", status$Section), ]
knitr::kable(open, row.names = FALSE)
```

| Section | Item | Type | Status | Detail |
|:---|:---|:---|:---|:---|
| 3.2 Core Variables | Core variables table | Generated | Done | 12 rows, from the ADaM define.xml. |
| 3.5 Use of Visit Windowing, Unscheduled Visits, and Record Selection | Was windowing used in one or more analysis datasets? | Suggested answer | To confirm | The files suggest: Yes. Confirm under answers.windowing in adrg.yml. |
| 3.5 Use of Visit Windowing, Unscheduled Visits, and Record Selection | Were unscheduled visits used in any analyses? | Suggested answer | To do | Set the paths in adrg.yml for a suggestion, or answer under answers.unscheduled_visits. |
| 5.2 Analysis Datasets | Analysis dataset inventory | Generated | To do | 4 of 5 rows incomplete (ADADAS, ADLBC, ADTTE, ADAE); complete them under `datasets:` in adrg.yml. |
| 5.2 Analysis Datasets | Sections that describe each dataset | Generated | To do | 5 of 5 datasets have no description (ADSL, ADADAS, ADLBC, ADTTE, ADAE); give `description:` for each under `datasets:` in adrg.yml. 5 of 5 datasets have no date imputation rules (ADSL, ADADAS, ADLBC, ADTTE, ADAE); give `date_imputation:` (or state not applicable) under `datasets:` in adrg.yml. |

The define.xml gives each dataset’s label and class but not what the
dataset is used for, and the answer on windowing is waiting for
confirmation. Both are closed in `adrg.yml`:

``` yaml
datasets:
  ADADAS:
    purpose: "E"
    primary: true
  ADLBC:
    purpose: "S"
  ADTTE:
    purpose: "S"
  ADAE:
    purpose: "S"

answers:
  windowing: "Yes. Visits in ADADAS are assigned to analysis visits by window."
```

``` r

status <- adrg_status(qmd)
open <- status[status$Type != "Hand-written" & grepl("^(3\\.2|3\\.5|5\\.2)", status$Section), ]
knitr::kable(open, row.names = FALSE)
```

| Section | Item | Type | Status | Detail |
|:---|:---|:---|:---|:---|
| 3.2 Core Variables | Core variables table | Generated | Done | 12 rows, from the ADaM define.xml. |
| 3.5 Use of Visit Windowing, Unscheduled Visits, and Record Selection | Was windowing used in one or more analysis datasets? | Suggested answer | Done | Answered in adrg.yml. |
| 3.5 Use of Visit Windowing, Unscheduled Visits, and Record Selection | Were unscheduled visits used in any analyses? | Suggested answer | To do | Set the paths in adrg.yml for a suggestion, or answer under answers.unscheduled_visits. |
| 5.2 Analysis Datasets | Analysis dataset inventory | Generated | Done | 5 rows, from the ADaM define.xml and datasets: in adrg.yml. |
| 5.2 Analysis Datasets | Sections that describe each dataset | Generated | To do | 5 of 5 datasets have no description (ADSL, ADADAS, ADLBC, ADTTE, ADAE); give `description:` for each under `datasets:` in adrg.yml. 5 of 5 datasets have no date imputation rules (ADSL, ADADAS, ADLBC, ADTTE, ADAE); give `date_imputation:` (or state not applicable) under `datasets:` in adrg.yml. |

The comments in `adrg.yml` describe every entry: `estimands`,
`standards`, `datasets`, `answers`, `conformance`, `issues`,
`environment`, `outputs` and `packages`. The estimands come from the
statistical analysis plan: no file of the submission records them, so
they are entered here.

## Step 5: write the narrative

In `adrg.qmd`, replace each prompt with the study’s text. A section such
as

``` markdown
## Intermediate Datasets

(insert your text here or indicate there are no intermediate datasets)
```

becomes

``` markdown
## Intermediate Datasets

No intermediate datasets were created.
```

The status counts the prompts that remain in each section. Where a point
is still open, write “To confirm” in the text or in `adrg.yml`: the
status reports the item as to confirm until those words are removed.

The sections that describe each dataset under 5.2 are written by
[`adrg_dataset_sections()`](https://phuse-org.github.io/adrgOS/reference/adrg_dataset_sections.md):
one per dataset in the define.xml, with its structure and key variables.
Give the text of each under `datasets:` in `adrg.yml`, as `description:`
and, if applicable, `date_imputation:`. To write these sections in
`adrg.qmd` instead, replace that chunk with your own sections, each with
the identifier `sec-` followed by the dataset name in lower case, for
example `### ADSL - Subject-Level Analysis Dataset {#sec-adsl}`, so that
the inventory table links to it.

## Step 6: review a draft

Set `draft: true` in `adrg.yml` and render:

    quarto render adrg.qmd

A draft differs from the final document in two ways:

- It starts with a section, “Draft: Completion Status”, that holds the
  result of
  [`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md).
- Each generated table and confirmed answer is followed by a note in
  square brackets that says where it comes from, such as “Draft note:
  generated by adrgOS from the ADaM define.xml and `datasets:` in
  adrg.yml.” Content with no note was written by hand.

## Step 7: finalise

The ADRG is final when nothing in it is left open:

1.  Repeat steps 4 to 6 until
    [`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
    reports nothing to do and nothing to confirm.
2.  Set `draft: false` in `adrg.yml`.
3.  Render. The PDF that this render writes is the ADRG to submit.

Keep `adrg.qmd` and `adrg.yml` under version control beside the study’s
programs: together with the study’s files they reproduce the document.

When a program, a package version or a dataset changes, render again:
the generated tables follow the files, and the narrative and `adrg.yml`
stay as they are.
[`adrg_status()`](https://phuse-org.github.io/adrgOS/reference/adrg_status.md)
reports anything new that needs input, such as a dataset with no use
recorded.

### Finishing in Word

A team that finishes in Word renders once at this point and makes its
last edits there. After that, a change to the study means either
updating the affected table in the Word file by hand, or rendering again
and repeating the Word edits.

## What the status does not tell you

The status shows what remains to be filled in. It does not judge whether
what has been written is correct or sufficient, and a suggested answer
reports only what the files show. The author remains responsible for the
content of the ADRG.

## A worked example

The adrgOS repository holds a complete example for the R Consortium
Submission Pilot 3 in `dev/pilot3`: `adrg.yml` and `adrg-v2.qmd` are the
result of steps 3 to 5 for that study.
