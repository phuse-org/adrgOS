#' Conformance inputs (ADRG Section 6.1)
#'
#' Builds the Conformance Inputs table of the ADRG: the software and the
#' version of the validation rules used to check the datasets and the
#' define.xml. These are supplied through `conformance`, a list with the
#' entries `datasets` and `define`, each a list with `software` and `rules`.
#'
#' @param conformance List of software and rule versions; see above.
#'
#' @return A data frame with the columns `Content`, `Software Name and Version`
#'   and `Version of Validation Rules`, and the rows `Datasets` and
#'   `Define-XML`.
#' @export
#' @examples
#' adrg_conformance_inputs(list(
#'   datasets = list(software = "Pinnacle 21 Community 4.0.2", rules = "ADaM-IG 1.1 (FDA)")
#' ))
adrg_conformance_inputs <- function(conformance = list()) {
  value <- function(content, field) as.character(conformance[[content]][[field]] %||% "")
  data.frame(
    Content = c("Datasets", "Define-XML"),
    `Software Name and Version` = c(value("datasets", "software"), value("define", "software")),
    `Version of Validation Rules` = c(value("datasets", "rules"), value("define", "rules")),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Conformance issues summary (ADRG Section 6.2)
#'
#' Builds the Issues Summary table of the ADRG from the issue summary of a
#' validation report, and adds the sponsor's explanation of each issue.
#'
#' `report` is a CSV file, or an Excel file when the readxl package is
#' installed. It needs one row per issue and dataset. Columns are recognised by
#' name, without regard to case:
#'
#' | Table column | Report column names recognised |
#' |---|---|
#' | Rule ID | `Rule ID`, `Pinnacle 21 ID`, `Publisher ID`, `CORE-ID`, `core_id`, `ID` |
#' | Diagnostic Message | `Diagnostic Message`, `Message`, `Description` |
#' | Severity | `Severity` |
#' | Dataset | `Dataset`, `Source`, `Domain` |
#' | Count | `Count`, `Found`, `Issues`, `Records` |
#' | Issue Rate | `Issue Rate`, `Rate` (optional) |
#'
#' `explanations` is a named list of explanations. Name an entry by rule and
#' dataset, such as `AD1012.ADSL`, to explain one row, or by rule alone, such as
#' `AD1012`, to explain the rule in every dataset.
#'
#' @param report Path to the issue summary. `NULL` gives an empty table.
#' @param explanations Named list of explanations; see above.
#' @param sheet For an Excel file, the sheet that holds the issue summary.
#'
#' @return A data frame with the columns of the template table: `Rule ID`,
#'   `Diagnostic Message`, `Severity`, `Dataset`, `Count (Issue Rate)` and
#'   `Explanation`.
#' @export
adrg_issues <- function(report = NULL, explanations = list(), sheet = "Issue Summary") {
  columns <- c(
    "Rule ID", "Diagnostic Message", "Severity", "Dataset", "Count (Issue Rate)", "Explanation"
  )
  if (is.null(report)) {
    empty <- as.data.frame(matrix(character(), ncol = length(columns)), stringsAsFactors = FALSE)
    names(empty) <- columns
    return(empty)
  }
  issues <- read_issue_report(report, sheet)

  aliases <- list(
    rule = c("rule id", "pinnacle 21 id", "publisher id", "core-id", "core_id", "id"),
    message = c("diagnostic message", "message", "description"),
    severity = "severity",
    dataset = c("dataset", "source", "domain"),
    count = c("count", "found", "issues", "records"),
    rate = c("issue rate", "rate")
  )
  pick <- function(field, required = TRUE) {
    hit <- match(aliases[[field]], tolower(trimws(names(issues))))
    hit <- hit[!is.na(hit)]
    if (!length(hit)) {
      if (required) {
        stop(
          "The issue report has no column for '", field, "'. Expected one of: ",
          paste(aliases[[field]], collapse = ", "), ".",
          call. = FALSE
        )
      }
      return(rep("", nrow(issues)))
    }
    value <- as.character(issues[[hit[1]]])
    ifelse(is.na(value), "", trimws(value))
  }

  rule <- pick("rule")
  dataset <- toupper(pick("dataset"))
  rate <- pick("rate", required = FALSE)
  explanation <- mapply(function(r, d) {
    as.character(explanations[[paste(r, d, sep = ".")]] %||% explanations[[r]] %||% "")
  }, rule, dataset)

  result <- data.frame(
    rule, pick("message"), pick("severity", required = FALSE), dataset,
    ifelse(nzchar(rate), paste0(pick("count"), " (", rate, ")"), pick("count")),
    unname(explanation),
    stringsAsFactors = FALSE
  )
  names(result) <- columns
  result[nzchar(result$`Rule ID`), , drop = FALSE]
}

read_issue_report <- function(report, sheet) {
  if (!file.exists(report)) {
    stop("Issue report not found: ", report, call. = FALSE)
  }
  if (grepl("\\.xlsx?$", report, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Reading an Excel issue report needs the readxl package.", call. = FALSE)
    }
    sheets <- readxl::excel_sheets(report)
    if (!sheet %in% sheets) {
      stop(
        "Sheet '", sheet, "' not found in ", basename(report), ". Sheets: ",
        paste(sheets, collapse = ", "), ".",
        call. = FALSE
      )
    }
    as.data.frame(readxl::read_excel(report, sheet = sheet, col_types = "text"))
  } else {
    utils::read.csv(report, check.names = FALSE, colClasses = "character", stringsAsFactors = FALSE)
  }
}
