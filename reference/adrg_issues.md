# Conformance issues summary (ADRG Section 6.2)

Builds the Issues Summary table of the ADRG from the issue summary of a
validation report, and adds the sponsor's explanation of each issue.

## Usage

``` r
adrg_issues(report = NULL, explanations = list(), sheet = "Issue Summary")
```

## Arguments

- report:

  Path to the issue summary. `NULL` gives an empty table.

- explanations:

  Named list of explanations; see above.

- sheet:

  For an Excel file, the sheet that holds the issue summary.

## Value

A data frame with the columns of the template table: `Rule ID`,
`Diagnostic Message`, `Severity`, `Dataset`, `Count (Issue Rate)` and
`Explanation`.

## Details

`report` is a CSV file, or an Excel file when the readxl package is
installed. It needs one row per issue and dataset. Columns are
recognised by name, without regard to case:

|  |  |
|----|----|
| Table column | Report column names recognised |
| Rule ID | `Rule ID`, `Pinnacle 21 ID`, `Publisher ID`, `CORE-ID`, `core_id`, `ID` |
| Diagnostic Message | `Diagnostic Message`, `Message`, `Description` |
| Severity | `Severity` |
| Dataset | `Dataset`, `Source`, `Domain` |
| Count | `Count`, `Found`, `Issues`, `Records` |
| Issue Rate | `Issue Rate`, `Rate` (optional) |

`explanations` is a named list of explanations. Name an entry by rule
and dataset, such as `AD1012.ADSL`, to explain one row, or by rule
alone, such as `AD1012`, to explain the rule in every dataset.
