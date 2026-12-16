#' Suggested answers to the yes/no questions of the ADRG
#'
#' Checks the study's data and metadata for the questions in the ADRG template
#' that they can answer, and returns a suggested answer with the evidence for
#' each. The suggestions are for the author to confirm: they show what the files
#' say, which is not always the whole answer.
#'
#' The questions checked are:
#'
#' | `id` | Section | Checked against |
#' |---|---|---|
#' | `arm_trtp` | 3.3 ARM versus TRTxxP | ADSL |
#' | `actarm_trta` | 3.3 ACTARM versus TRTxxA | ADSL, and DM for ACTARM |
#' | `planned_actual` | 3.3 Planned and actual treatment variables | output programs |
#' | `treatment_grouping` | 3.3 Treatment grouping variables | define.xml |
#' | `windowing` | 3.5 Windowing | define.xml |
#' | `unscheduled_visits` | 3.5 Unscheduled visits | analysis datasets |
#' | `date_imputation` | 3.6 Date imputation | define.xml |
#' | `intermediate_datasets` | 4.3 Intermediate datasets | dataset programs |
#' | `screen_failures` | 5.1 Screen failures | DM and ADSL |
#' | `ongoing_study` | 5.1 Ongoing study | TS |
#'
#' A check whose inputs are missing gives no suggestion. For date imputation
#' the files can show where imputation flags exist but not whether the rules
#' are the same across datasets, so that check gives evidence without an
#' answer. The same holds for windowing when no analysis window variables are
#' found, since windows can be applied without them.
#'
#' @param define Path to the define.xml of the analysis (ADaM) data.
#' @param adam Folder that holds the analysis datasets (`adsl`).
#' @param sdtm Folder that holds the tabulation datasets (`dm`). Datasets are
#'   read as `.xpt`, `.sas7bdat`, `.rds` or, with the arrow package installed,
#'   `.parquet`.
#' @param answers Named list of confirmed answers, keyed by `id`. A confirmed
#'   answer replaces the suggestion.
#' @param programs Folder that holds the analysis programs.
#' @param patterns List with `datasets` and `outputs`: regular expressions that
#'   identify the dataset programs and the output programs by file name.
#'
#' @return A data frame with one row per question and the columns `id`,
#'   `section`, `question`, `answer` (`"Yes"`, `"No"`, `"Not applicable"` or
#'   `NA`), `evidence`, `confirmed` (the text from `answers`, or `NA`) and
#'   `prompt` (the text of the blank template).
#' @export
adrg_checks <- function(define = NULL, adam = NULL, sdtm = NULL, answers = list(),
                        programs = NULL, patterns = list()) {
  checks <- check_questions()
  variables <- if (is.null(define)) NULL else analysis_variables(define)
  adsl <- read_dataset(adam, "adsl")
  dm <- read_dataset(sdtm, "dm")
  ts <- read_dataset(sdtm, "ts")
  patterns <- utils::modifyList(
    list(datasets = "^ad.*\\.[rR]$", outputs = "^tlf.*\\.[rR]$"),
    as.list(patterns)
  )

  results <- list(
    arm_trtp = check_arm_trtp(adsl),
    actarm_trta = check_actarm_trta(adsl, dm),
    planned_actual = check_planned_actual(programs, patterns$outputs),
    treatment_grouping = check_treatment_grouping(variables),
    windowing = check_windowing(variables),
    unscheduled_visits = check_unscheduled_visits(adam),
    date_imputation = check_date_imputation(variables),
    intermediate_datasets = check_intermediate_datasets(programs, patterns$datasets, define),
    screen_failures = check_screen_failures(adsl, dm),
    ongoing_study = check_ongoing_study(ts)
  )
  checks$answer <- vapply(checks$id, function(id) results[[id]]$answer %||% NA_character_, character(1))
  checks$evidence <- vapply(checks$id, function(id) results[[id]]$evidence %||% NA_character_, character(1))
  checks$confirmed <- vapply(checks$id, function(id) as.character(answers[[id]] %||% NA_character_), character(1))
  checks[, c("id", "section", "question", "answer", "evidence", "confirmed", "prompt")]
}

#' Print the answer to a yes/no question of the ADRG
#'
#' For use in a code chunk of the Quarto template, after a question. Prints the
#' confirmed answer from `adrg.yml` when there is one. Otherwise prints the
#' suggestion from [adrg_checks()], marked as a suggestion to confirm. With
#' neither, prints the prompt of the blank template.
#'
#' @param checks The data frame returned by [adrg_checks()].
#' @param id The `id` of the question.
#'
#' @return A character string of class `knit_asis`.
#' @export
adrg_answer <- function(checks, id) {
  check <- checks[checks$id == id, , drop = FALSE]
  if (nrow(check) != 1) {
    stop("Unknown question id: ", id, call. = FALSE)
  }
  text <- if (!is.na(check$confirmed)) {
    check$confirmed
  } else if (!is.na(check$answer)) {
    paste0("*Suggested answer, to confirm:* ", check$answer, ". ", check$evidence)
  } else if (!is.na(check$evidence)) {
    paste0(check$prompt, "\n\n*Evidence from the study files, to help answer:* ", check$evidence)
  } else {
    check$prompt
  }
  note <- if (!is.na(check$confirmed)) {
    draft_note(paste0(
      "answer confirmed in adrg.yml.",
      if (!is.na(check$answer)) paste0(" The study files suggest: ", check$answer, ".")
    ))
  } else {
    ""
  }
  knitr::asis_output(paste0("\n", text, "\n", note))
}

check_questions <- function() {
  yes_no <- "\\<Yes/No\\> (insert additional text here)"
  mapping <- "\\<Yes/No\\> (insert additional text here or a mapping table or a figure)"
  angle <- "\\<Yes/No\\> \\<insert additional text here\\>"
  questions <- list(
    c("arm_trtp", "3.3", "Are the values of ARM equivalent in meaning to values of TRTxxP?", mapping),
    c(
      "actarm_trta", "3.3",
      "If TRTxxA is used, then are the values of ACTARM equivalent in meaning to values of TRTxxA?", mapping
    ),
    c("planned_actual", "3.3", "Are both planned and actual treatment variables used in analysis?", mapping),
    c(
      "treatment_grouping", "3.3",
      "Are both planned and actual treatment grouping variables used in analysis?", mapping
    ),
    c("windowing", "3.5", "Was windowing used in one or more analysis datasets?", yes_no),
    c("unscheduled_visits", "3.5", "Were unscheduled visits used in any analyses?", yes_no),
    c(
      "date_imputation", "3.6",
      "If date imputation was performed, were the same rules used across analysis datasets?", yes_no
    ),
    c(
      "intermediate_datasets", "4.3", "Were intermediate datasets created?",
      "(insert your text here or indicate there are no intermediate datasets)"
    ),
    c(
      "screen_failures", "5.1",
      "Are data for screen failures, including data for run-in screening, included in ADaM datasets?", angle
    ),
    c("ongoing_study", "5.1", "Are data taken from an ongoing study?", angle)
  )
  questions <- as.data.frame(do.call(rbind, questions), stringsAsFactors = FALSE)
  names(questions) <- c("id", "section", "question", "prompt")
  questions
}

read_dataset <- function(dir, name, cols = NULL) {
  if (is.null(dir)) {
    return(NULL)
  }
  files <- list.files(
    dir, pattern = paste0("^", name, "\\.(xpt|sas7bdat|rds|parquet)$"), ignore.case = TRUE, full.names = TRUE
  )
  if (!length(files)) {
    return(NULL)
  }
  if (length(files) > 1) {
    warning(
      "Multiple files found for dataset '", name, "' (", paste(basename(files), collapse = ", "),
      "); reading ", basename(files[1]), ".",
      call. = FALSE
    )
  }
  file <- files[1]
  type <- tolower(tools::file_ext(file))
  if (type == "parquet" && !requireNamespace("arrow", quietly = TRUE)) {
    warning("Reading ", basename(file), " needs the arrow package; the checks that use it are skipped.", call. = FALSE)
    return(NULL)
  }
  read_haven <- function(reader) {
    if (is.null(cols)) {
      return(reader(file))
    }
    keep <- intersect(cols, names(reader(file, n_max = 0)))
    if (!length(keep)) data.frame() else reader(file, col_select = dplyr::all_of(keep))
  }
  data <- switch(type,
    xpt = read_haven(haven::read_xpt),
    sas7bdat = read_haven(haven::read_sas),
    rds = {
      d <- readRDS(file)
      if (is.null(cols)) d else d[, intersect(cols, names(d)), drop = FALSE]
    },
    parquet = if (is.null(cols)) {
      arrow::read_parquet(file)
    } else {
      arrow::read_parquet(file, col_select = dplyr::any_of(cols))
    }
  )
  data <- as.data.frame(data)
  data[] <- lapply(data, as_utf8)
  data
}

# Text that is not valid UTF-8 is taken as Windows-1252, the encoding in which
# SAS transport files are often written (for example 0x92 for an apostrophe).
as_utf8 <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "windows-1252", to = "UTF-8", sub = "?")
  }
  x
}

# Compares two treatment variables subject by subject.
compare_treatments <- function(a, b, a_name, b_name) {
  n <- length(a)
  if (identical(as.character(a), as.character(b))) {
    return(list(answer = "Yes", evidence = sprintf(
      "%s and %s have the same value for all %d subjects in ADSL.", a_name, b_name, n
    )))
  }
  pairs <- unique(data.frame(a = a, b = b, stringsAsFactors = FALSE))
  if (!anyDuplicated(pairs$a) && !anyDuplicated(pairs$b)) {
    return(list(answer = "Yes", evidence = sprintf(
      "The values of %s and %s differ in text but map one to one for all %d subjects in ADSL.",
      a_name, b_name, n
    )))
  }
  counts <- table(a, b)
  matched <- sum(apply(counts, 1, max))
  list(answer = "No", evidence = sprintf(
    "%s and %s do not correspond for %d of %d subjects in ADSL.", a_name, b_name, n - matched, n
  ))
}

check_arm_trtp <- function(adsl) {
  planned <- grep("^TRT[0-9]{2}P$", names(adsl), value = TRUE)
  if (is.null(adsl) || !"ARM" %in% names(adsl) || !length(planned)) {
    return(NULL)
  }
  if (length(planned) > 1) {
    return(list(evidence = sprintf(
      "ADSL has %d planned treatment variables (%s), so ARM cannot be compared with a single one.",
      length(planned), paste(planned, collapse = ", ")
    )))
  }
  compare_treatments(adsl$ARM, adsl[[planned]], "ARM", planned)
}

check_actarm_trta <- function(adsl, dm) {
  if (is.null(adsl)) {
    return(NULL)
  }
  actual <- grep("^TRT[0-9]{2}A$", names(adsl), value = TRUE)
  if (!length(actual)) {
    return(list(answer = "Not applicable", evidence = "ADSL has no actual treatment variable (TRTxxA)."))
  }
  if (length(actual) > 1) {
    return(list(evidence = sprintf(
      "ADSL has %d actual treatment variables (%s), so ACTARM cannot be compared with a single one.",
      length(actual), paste(actual, collapse = ", ")
    )))
  }
  source <- "ADSL"
  actarm <- adsl$ACTARM
  if (is.null(actarm)) {
    if (is.null(dm) || !all(c("USUBJID", "ACTARM") %in% names(dm))) {
      return(NULL)
    }
    source <- "DM"
    actarm <- dm$ACTARM[match(adsl$USUBJID, dm$USUBJID)]
  }
  result <- compare_treatments(actarm, adsl[[actual]], paste0(source, ".ACTARM"), actual)
  if (source == "DM") {
    result$evidence <- paste(result$evidence, "ACTARM is not in ADSL and was taken from DM.")
  }
  result
}

variables_like <- function(variables, pattern) {
  found <- variables[grepl(pattern, variables$Name), , drop = FALSE]
  by_dataset <- tapply(found$Name, found$Dataset, function(x) paste(unique(x), collapse = ", "))
  if (!length(by_dataset)) {
    return("")
  }
  paste(sprintf("%s (%s)", names(by_dataset), by_dataset), collapse = "; ")
}

check_treatment_grouping <- function(variables) {
  if (is.null(variables)) {
    return(NULL)
  }
  found <- variables_like(variables, "^TRT([0-9]{2})?[PA]G[0-9]+N?$")
  if (nzchar(found)) {
    list(evidence = paste0("Treatment grouping variables are present in: ", found, "."))
  } else {
    list(answer = "No", evidence = "No treatment grouping variables (TRTxxPGy, TRTxxAGy, TRTPGy, TRTAGy) are present in the analysis datasets.")
  }
}

check_windowing <- function(variables) {
  if (is.null(variables)) {
    return(NULL)
  }
  found <- variables_like(variables, "^AW(RANGE|TARGET|TDIFF|LO|HI|U)$")
  if (nzchar(found)) {
    list(answer = "Yes", evidence = paste0("Analysis window variables are present in: ", found, "."))
  } else {
    list(evidence = "No analysis window variables (AWRANGE, AWTARGET, AWTDIFF, AWLO, AWHI, AWU) are present in the analysis datasets. Windowing may still have been applied without them.")
  }
}

check_date_imputation <- function(variables) {
  if (is.null(variables)) {
    return(NULL)
  }
  found <- variables_like(variables, "(DTF|TMF)$")
  if (nzchar(found)) {
    list(evidence = paste0("Date or time imputation flag variables are present in: ", found, "."))
  } else {
    list(evidence = "No date or time imputation flag variables (--DTF, --TMF) are present in the analysis datasets. Imputation may still have been performed without a flag.")
  }
}

check_screen_failures <- function(adsl, dm) {
  if (is.null(adsl) || is.null(dm) || !"USUBJID" %in% names(dm)) {
    return(NULL)
  }
  codes <- intersect(c("ARMCD", "ACTARMCD"), names(dm))
  if (!length(codes)) {
    return(NULL)
  }
  not_treated <- Reduce(`|`, lapply(codes, function(v) grepl("^(SCRNFAIL|NOTASSGN)$", dm[[v]], ignore.case = TRUE)))
  in_adsl <- sum(dm$USUBJID[not_treated] %in% adsl$USUBJID)
  summary <- sprintf(
    "DM has %d subjects, of whom %d are screen failures or not assigned (%s of SCRNFAIL or NOTASSGN). ADSL has %d subjects",
    nrow(dm), sum(not_treated), paste(codes, collapse = " or "), nrow(adsl)
  )
  if (sum(not_treated) == 0) {
    list(answer = "No", evidence = paste0(summary, "."))
  } else if (in_adsl == 0) {
    list(answer = "No", evidence = paste0(summary, " and includes none of them."))
  } else {
    list(answer = "Yes", evidence = sprintf("%s and includes %d of them.", summary, in_adsl))
  }
}

# Counts the output programs that refer to planned and to actual treatment
# variables.
check_planned_actual <- function(programs, pattern) {
  files <- program_files(programs, pattern)
  if (!length(files)) {
    return(NULL)
  }
  used <- lapply(files, function(file) {
    tokens <- utils::getParseData(parse(file, keep.source = TRUE))
    text <- gsub("[\"']", "", tokens$text[tokens$token %in% c("SYMBOL", "STR_CONST", "SYMBOL_SUB")])
    unique(regmatches(text, regexpr("^TRT([0-9]{2})?[PA]N?$", text)))
  })
  summarise <- function(letter) {
    hit <- lapply(used, function(x) unique(sub("N$", "", x[grepl(paste0(letter, "N?$"), x)])))
    variables <- sort(unique(unlist(hit)))
    list(
      n = sum(lengths(hit) > 0),
      text = if (length(variables)) paste(variables, collapse = ", ") else "none"
    )
  }
  planned <- summarise("P")
  actual <- summarise("A")
  evidence <- sprintf(
    "Of %d output programs, %d refer to planned treatment variables (%s) and %d to actual treatment variables (%s).",
    length(files), planned$n, planned$text, actual$n, actual$text
  )
  if (planned$n == 0 && actual$n == 0) {
    return(list(evidence = evidence))
  }
  list(answer = if (planned$n > 0 && actual$n > 0) "Yes" else "No", evidence = evidence)
}

dataset_files <- function(dir) {
  if (is.null(dir)) {
    return(character())
  }
  list.files(dir, pattern = "\\.(xpt|sas7bdat|rds|parquet)$", ignore.case = TRUE, full.names = TRUE)
}

# Looks for records of unscheduled visits in the analysis datasets. Whether
# they are used in an analysis is for the author to say.
check_unscheduled_visits <- function(adam) {
  files <- dataset_files(adam)
  if (!length(files)) {
    return(NULL)
  }
  names <- unique(tolower(tools::file_path_sans_ext(basename(files))))
  found <- character()
  for (name in names) {
    data <- read_dataset(adam, name, cols = c("VISIT", "AVISIT"))
    columns <- intersect(c("VISIT", "AVISIT"), names(data))
    records <- Reduce(`|`, lapply(columns, function(v) grepl("unsch", data[[v]], ignore.case = TRUE)), FALSE)
    if (any(records)) {
      found <- c(found, sprintf("%s (%d records)", toupper(name), sum(records)))
    }
  }
  if (length(found)) {
    list(evidence = paste0(
      "Records of unscheduled visits (VISIT or AVISIT) are present in: ", paste(found, collapse = ", "),
      ". Whether they are used in an analysis is not shown by the data."
    ))
  } else {
    list(evidence = "No records with an unscheduled visit name (VISIT or AVISIT) were found in the analysis datasets.")
  }
}

# Data files that the dataset programs write and that are not analysis
# datasets.
check_intermediate_datasets <- function(programs, pattern, define) {
  files <- program_files(programs, pattern)
  if (!length(files)) {
    return(NULL)
  }
  final <- tolower(tools::file_path_sans_ext(basename(files)))
  if (!is.null(define)) {
    final <- union(final, tolower(analysis_datasets(read_define(define)$datasets)$name))
  }
  other <- unlist(lapply(files, function(file) {
    written <- program_written(file)
    written <- written[!tolower(tools::file_path_sans_ext(written)) %in% final]
    if (length(written)) sprintf("%s (%s)", written, basename(file)) else character()
  }))
  if (length(other)) {
    list(evidence = paste0(
      "The dataset programs also write data files that are not analysis datasets: ",
      paste(other, collapse = ", "), "."
    ))
  } else {
    list(evidence = sprintf(
      "The %d dataset programs write no data files other than the analysis datasets.", length(files)
    ))
  }
}

check_ongoing_study <- function(ts) {
  if (is.null(ts) || !all(c("TSPARMCD", "TSVAL") %in% names(ts))) {
    return(NULL)
  }
  value <- toupper(trimws(ts$TSVAL[ts$TSPARMCD %in% "ONGOSIND"]))
  value <- value[!is.na(value) & nzchar(value)]
  if (!length(value)) {
    return(list(evidence = "The trial summary (TS) dataset has no ongoing study indicator (ONGOSIND)."))
  }
  answer <- c(Y = "Yes", N = "No")[value[1]]
  list(
    answer = if (is.na(answer)) NULL else unname(answer),
    evidence = sprintf("The trial summary (TS) dataset records the ongoing study indicator ONGOSIND = %s.", value[1])
  )
}
