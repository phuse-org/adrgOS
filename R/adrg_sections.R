#' Protocol number and title (ADRG Section 2.1)
#'
#' Writes the protocol number, title and versions of Section 2.1. The protocol
#' number is the protocol name recorded in the define.xml, and the title is the
#' trial title in the trial summary (TS) dataset, parameter `TITLE`. The
#' protocol versions are in neither and are supplied through `protocol`.
#'
#' `protocol` is a list with any of `number`, `title` and `versions`; an entry
#' replaces what is read from the files.
#'
#' @param define Path to the define.xml of the analysis data.
#' @param sdtm Folder that holds the tabulation datasets (`ts`).
#' @param protocol List of values that are not in the files; see above.
#'
#' @return A character string of class `knit_asis` with the three lines of the
#'   template. A value that is not known is left empty, as in the blank
#'   template. The values are attached as the attribute `values`.
#' @export
adrg_protocol <- function(define = NULL, sdtm = NULL, protocol = list()) {
  values <- list(number = "", title = "", versions = "")
  if (!is.null(define)) {
    values$number <- read_define(define)$protocol %||% ""
  }
  ts <- read_dataset(sdtm, "ts")
  if (!is.null(ts) && all(c("TSPARMCD", "TSVAL") %in% names(ts))) {
    title <- ts$TSVAL[ts$TSPARMCD %in% "TITLE"]
    values$title <- paste(title[!is.na(title)], collapse = " ")
  }
  for (key in intersect(names(protocol), names(values))) {
    values[[key]] <- paste(unlist(protocol[[key]]), collapse = "; ")
  }
  values <- lapply(values, function(x) if (is.na(x)) "" else trimws(x))

  text <- sprintf(
    "\nProtocol Number: %s\n\nProtocol Title: %s\n\nProtocol Versions: %s\n",
    values$number, values$title, values$versions
  )
  note <- draft_note(
    if (!is.null(define) || !is.null(sdtm)) {
      "protocol number from the define.xml, title from the TS dataset, and `protocol:` in adrg.yml."
    }
  )
  result <- knitr::asis_output(paste0(gsub(": \n", ":\n", text, fixed = TRUE), note))
  attr(result, "values") <- values
  result
}

#' Source data used to create the analysis datasets (ADRG Section 1.4)
#'
#' Lists, for each analysis dataset program, the source datasets it reads: the
#' data files that are not themselves analysis datasets, such as SDTM domains.
#' The programs are parsed, not run; see [adrg_program_inputs()].
#'
#' @param programs_dir Folder that holds the programs. `NULL` gives an empty
#'   table.
#' @param pattern Regular expression that identifies analysis dataset programs
#'   by file name.
#'
#' @return A data frame with the columns `Analysis Dataset` and
#'   `Source Data Used`, one row per analysis dataset.
#' @export
adrg_source_data <- function(programs_dir = NULL, pattern = "^ad.*\\.[rR]$") {
  files <- program_files(programs_dir, pattern)
  datasets <- toupper(tools::file_path_sans_ext(basename(files)))
  sources <- vapply(files, function(f) {
    safe_parse_program(
      f,
      function(x) paste(sort(setdiff(adrg_program_inputs(x), datasets)), collapse = ", "),
      "To confirm (could not parse program)"
    )
  }, character(1))
  data.frame(
    `Analysis Dataset` = datasets,
    `Source Data Used` = unname(sources),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Sections that describe each analysis dataset (ADRG Section 5.2)
#'
#' Writes one section per analysis dataset under the Analysis Datasets
#' inventory: a heading that the inventory table of [adrg_datasets()] links to,
#' the structure and key variables recorded in the define.xml, and the
#' author's description of the dataset.
#'
#' The description is not in the define.xml and is supplied through
#' `datasets`, the same list that [adrg_datasets()] takes: each dataset's entry
#' can hold `description`, the text of the section, and `date_imputation`, its
#' date imputation rules. A dataset with no description keeps the prompt of the
#' template.
#'
#' @param define Path to the define.xml of the analysis data. `NULL` gives the
#'   sections of the blank template.
#' @param datasets Named list of details per dataset; see above.
#' @param level Heading level of the sections.
#'
#' @return A character string of class `knit_asis`.
#' @export
adrg_dataset_sections <- function(define = NULL, datasets = list(), level = 3) {
  hashes <- strrep("#", level)
  prompt <- "(insert your text here)"
  imputation <- "(insert date imputation rules if applicable)"
  if (is.null(define)) {
    return(knitr::asis_output(paste0(
      "\n", hashes, " ADSL - Subject Level Analysis Dataset {#sec-adsl}\n\n",
      prompt, "\n\n", imputation, "\n\n",
      hashes, " ADICE - Intercurrent Events Analysis Dataset \\[would be adjusted if more than one ",
      "dataset is used or if name is different\\] {#sec-adice}\n\n",
      prompt, "\n\n", imputation, "\n\n",
      hashes, " Dataset - Dataset Label {#sec-dataset}\n\n",
      "(A new section is required for each dataset that is hyperlinked in the inventory table. ",
      "This section should be copied to create a new section for each dataset.)\n"
    )))
  }

  meta <- analysis_datasets(read_define(define)$datasets)
  sections <- vapply(seq_len(nrow(meta)), function(i) {
    name <- meta$name[i]
    details <- datasets[[name]]
    facts <- c(
      if (!is.na(meta$structure[i]) && nzchar(meta$structure[i])) paste0("Structure: ", meta$structure[i], "."),
      if (nzchar(meta$keys[i])) paste0("Key variables: ", meta$keys[i], "."),
      if (nzchar(meta$comment[i])) meta$comment[i]
    )
    text_or <- function(value, fallback) {
      text <- paste(as.character(unlist(value %||% "")), collapse = "\n\n")
      if (nzchar(trimws(text))) text else fallback
    }
    paste(c(
      sprintf("%s %s - %s {#sec-%s}", hashes, name, meta$label[i], tolower(name)),
      facts,
      text_or(details$description, prompt),
      text_or(details$date_imputation, imputation)
    ), collapse = "\n\n")
  }, character(1))
  note <- draft_note("section headings, structures and key variables generated by adrgOS from the ADaM define.xml.")
  knitr::asis_output(paste0("\n", paste(sections, collapse = "\n\n"), "\n", note))
}
