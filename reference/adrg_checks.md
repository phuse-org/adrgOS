# Suggested answers to the yes/no questions of the ADRG

Checks the study's data and metadata for the questions in the ADRG
template that they can answer, and returns a suggested answer with the
evidence for each. The suggestions are for the author to confirm: they
show what the files say, which is not always the whole answer.

## Usage

``` r
adrg_checks(
  define = NULL,
  adam = NULL,
  sdtm = NULL,
  answers = list(),
  programs = NULL,
  patterns = list()
)
```

## Arguments

- define:

  Path to the define.xml of the analysis (ADaM) data.

- adam:

  Folder that holds the analysis datasets (`adsl`).

- sdtm:

  Folder that holds the tabulation datasets (`dm`). Datasets are read as
  `.xpt`, `.sas7bdat`, `.rds` or, with the arrow package installed,
  `.parquet`.

- answers:

  Named list of confirmed answers, keyed by `id`. A confirmed answer
  replaces the suggestion.

- programs:

  Folder that holds the analysis programs.

- patterns:

  List with `datasets` and `outputs`: regular expressions that identify
  the dataset programs and the output programs by file name.

## Value

A data frame with one row per question and the columns `id`, `section`,
`question`, `answer` (`"Yes"`, `"No"`, `"Not applicable"` or `NA`),
`evidence`, `confirmed` (the text from `answers`, or `NA`) and `prompt`
(the text of the blank template).

## Details

The questions checked are:

|  |  |  |
|----|----|----|
| `id` | Section | Checked against |
| `arm_trtp` | 3.3 ARM versus TRTxxP | ADSL |
| `actarm_trta` | 3.3 ACTARM versus TRTxxA | ADSL, and DM for ACTARM |
| `planned_actual` | 3.3 Planned and actual treatment variables | output programs |
| `treatment_grouping` | 3.3 Treatment grouping variables | define.xml |
| `windowing` | 3.5 Windowing | define.xml |
| `unscheduled_visits` | 3.5 Unscheduled visits | analysis datasets |
| `date_imputation` | 3.6 Date imputation | define.xml |
| `intermediate_datasets` | 4.3 Intermediate datasets | dataset programs |
| `screen_failures` | 5.1 Screen failures | DM and ADSL |
| `ongoing_study` | 5.1 Ongoing study | TS |

A check whose inputs are missing gives no suggestion. For date
imputation the files can show where imputation flags exist but not
whether the rules are the same across datasets, so that check gives
evidence without an answer. The same holds for windowing when no
analysis window variables are found, since windows can be applied
without them.
