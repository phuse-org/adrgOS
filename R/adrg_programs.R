#' List the packages used by an R program
#'
#' Finds the packages a program attaches with `library()` or `require()` and the
#' packages it calls with `package::function`. The program is parsed, not run,
#' so nothing needs to be installed and commented-out code is ignored.
#'
#' @param file Path to an R program.
#'
#' @return A character vector of package names, sorted without regard to case.
#' @export
#' @examples
#' program <- tempfile(fileext = ".r")
#' writeLines(c("library(dplyr)", "# library(tidyr)", "haven::read_xpt('adsl.xpt')"), program)
#' adrg_program_packages(program)
adrg_program_packages <- function(file) {
  tokens <- utils::getParseData(parse(file, keep.source = TRUE))
  tokens <- tokens[tokens$terminal, , drop = FALSE]
  tokens <- tokens[order(tokens$line1, tokens$col1), , drop = FALSE]

  namespaced <- tokens$text[tokens$token == "SYMBOL_PACKAGE"]

  attach_calls <- which(
    tokens$token == "SYMBOL_FUNCTION_CALL" & tokens$text %in% c("library", "require")
  )
  attached <- vapply(attach_calls, function(i) {
    arg <- tokens[i + 2, , drop = FALSE]
    if (i + 2 > nrow(tokens) || !arg$token %in% c("SYMBOL", "STR_CONST")) {
      return(NA_character_)
    }
    gsub("^[\"']|[\"']$", "", arg$text)
  }, character(1))

  sort_names(unique(c(namespaced, attached[!is.na(attached)])))
}

#' Analysis dataset programs (ADRG Section 7.1)
#'
#' Builds the table for Section 7.1 of the ADRG: one row per analysis dataset
#' program, with the dataset it creates and the packages it uses. Following the
#' completion guideline for R submissions, packages are listed and individual
#' functions are not.
#'
#' The output dataset name is taken from the program name, so `adsl.r` is
#' reported as creating `adsl.xpt`.
#'
#' @param programs_dir Folder that holds the programs. `NULL` gives an empty
#'   table.
#' @param pattern Regular expression that identifies analysis dataset programs
#'   by file name.
#'
#' @return A data frame with the columns of the template table: `Program Name`,
#'   `Output` and `Macro/Packages Used`.
#' @export
adrg_dataset_programs <- function(programs_dir = NULL, pattern = "^ad.*\\.[rR]$") {
  files <- program_files(programs_dir, pattern)
  packages <- vapply(files, function(f) {
    paste(adrg_program_packages(f), collapse = ", ")
  }, character(1))

  data.frame(
    `Program Name` = basename(files),
    Output = paste0(tolower(tools::file_path_sans_ext(basename(files))), rep(".xpt", length(files))),
    `Macro/Packages Used` = unname(packages),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

program_files <- function(programs_dir, pattern) {
  if (is.null(programs_dir)) {
    return(character())
  }
  if (!dir.exists(programs_dir)) {
    stop("Programs folder not found: ", programs_dir, call. = FALSE)
  }
  files <- list.files(programs_dir, pattern = pattern, full.names = TRUE)
  files[order(tolower(basename(files)))]
}

sort_names <- function(x) {
  x <- as.character(x)
  x[order(tolower(x), x)]
}
