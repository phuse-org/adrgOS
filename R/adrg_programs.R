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
  parsed <- parse(file, keep.source = TRUE)
  tokens <- utils::getParseData(parsed)
  tokens <- tokens[tokens$terminal, , drop = FALSE]
  namespaced <- tokens$text[tokens$token == "SYMBOL_PACKAGE"]

  attached <- character()
  walk <- function(expr) {
    if (!is.call(expr)) {
      return()
    }
    fn <- call_name(expr)
    if (fn %in% c("library", "require")) {
      pkg <- attached_package(expr, fn)
      if (!is.na(pkg)) {
        attached <<- c(attached, pkg)
      }
    }
    for (i in seq_along(expr)) {
      walk(expr[[i]])
    }
  }
  for (e in as.list(parsed)) walk(e)

  sort_names(unique(c(namespaced, attached)))
}

attached_package <- function(call, fn) {
  def <- if (fn == "library") base::library else base::require
  matched <- tryCatch(match.call(def, call), error = function(e) NULL)
  if (is.null(matched) || is.null(matched$package)) {
    return(NA_character_)
  }
  pkg <- matched$package
  if (is.name(pkg) && !isTRUE(matched$character.only)) {
    as.character(pkg)
  } else if (is.character(pkg) && length(pkg) == 1 && nzchar(pkg)) {
    pkg
  } else {
    NA_character_
  }
}

#' Analysis dataset programs (ADRG Section 7.1)
#'
#' Builds the table for Section 7.1 of the ADRG: one row per analysis dataset
#' program, with the dataset it creates and the packages it uses. Following the
#' completion guideline for R submissions, packages are listed and individual
#' functions are not.
#'
#' The output dataset is the data file the program writes that has the name of
#' the program, such as `adsl.parquet` for `adsl.r`. When the program writes no
#' such file, the name is taken from the program name with the extension
#' `.xpt`.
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
    safe_parse_program(
      f,
      function(x) paste(adrg_program_packages(x), collapse = ", "),
      "To confirm (could not parse program)"
    )
  }, character(1))
  outputs <- vapply(files, function(f) {
    tryCatch(
      program_output(f),
      error = function(e) paste0(tolower(tools::file_path_sans_ext(basename(f))), ".xpt")
    )
  }, character(1))

  data.frame(
    `Program Name` = program_labels(files, programs_dir),
    Output = unname(outputs),
    `Macro/Packages Used` = unname(packages),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' List the datasets read by an R program
#'
#' Finds the data files a program reads, such as `adsl.xpt`. The program is
#' parsed, not run. A file counts as read when its name appears inside a call to
#' a function whose name suggests reading (for example `read_xpt()` or
#' `readRDS()`), and not inside one that suggests writing. An analysis dataset
#' named without an extension, as in `load_adam("adsl")`, is also found when it
#' is given directly to such a function.
#'
#' @param file Path to an R program.
#'
#' @return A character vector of dataset names in upper case, without the file
#'   extension. `ADSL` comes first when present, and the rest are in
#'   alphabetical order.
#' @export
#' @examples
#' program <- tempfile(fileext = ".r")
#' writeLines(c(
#'   "adsl <- haven::read_xpt(file.path(path$adam, 'adsl.xpt'))",
#'   "xportr::xportr_write(adae, 'adae.xpt')"
#' ), program)
#' adrg_program_inputs(program)
adrg_program_inputs <- function(file) {
  tokens <- utils::getParseData(parse(file, keep.source = TRUE))
  files <- tokens[
    tokens$token == "STR_CONST" &
      grepl("\\.(xpt|sas7bdat|rds|parquet|json|csv)[\"']$", tokens$text, ignore.case = TRUE), ,
    drop = FALSE
  ]

  is_input <- vapply(seq_len(nrow(files)), function(i) {
    calls <- enclosing_calls(tokens, files$parent[i])
    any(grepl("read|load|import|open", calls, ignore.case = TRUE)) &&
      !any(grepl("write|save|export", calls, ignore.case = TRUE))
  }, logical(1))

  bare <- tokens[
    tokens$token == "STR_CONST" & grepl("^[\"']ad[a-z0-9]{1,6}[\"']$", tokens$text, ignore.case = TRUE), ,
    drop = FALSE
  ]
  is_bare_input <- vapply(seq_len(nrow(bare)), function(i) {
    call <- nearest_call(tokens, bare$parent[i])
    grepl("read|load|import|open", call, ignore.case = TRUE) &&
      !grepl("write|save|export", call, ignore.case = TRUE)
  }, logical(1))

  names <- gsub("^[\"']|[\"']$", "", c(files$text[is_input], bare$text[is_bare_input]))
  names <- unique(toupper(tools::file_path_sans_ext(basename(names))))
  c(intersect("ADSL", names), sort(setdiff(names, "ADSL")))
}

# The data file a program writes: the one named after the program when there is
# one, and otherwise the program name with the extension .xpt.
program_output <- function(file) {
  stem <- tolower(tools::file_path_sans_ext(basename(file)))
  names <- program_written(file)
  own <- names[tolower(tools::file_path_sans_ext(names)) == stem]
  if (length(own)) own[1] else paste0(stem, ".xpt")
}

# The data files a program writes.
program_written <- function(file) {
  tokens <- utils::getParseData(parse(file, keep.source = TRUE))
  files <- tokens[
    tokens$token == "STR_CONST" &
      grepl("\\.(xpt|sas7bdat|rds|parquet|json|csv)[\"']$", tokens$text, ignore.case = TRUE), ,
    drop = FALSE
  ]
  written <- vapply(seq_len(nrow(files)), function(i) {
    any(grepl("write|save|export", enclosing_calls(tokens, files$parent[i]), ignore.case = TRUE))
  }, logical(1))
  unique(basename(gsub("^[\"']|[\"']$", "", files$text[written])))
}

# Name of the function a string is given to directly, or "" when it is not an
# argument of a call.
nearest_call <- function(tokens, id) {
  id <- tokens$parent[match(id, tokens$id)]
  if (is.na(id) || id == 0) {
    return("")
  }
  children <- tokens[tokens$parent == id, , drop = FALSE]
  children <- children[order(children$line1, children$col1), , drop = FALSE]
  if (nrow(children) < 2 || children$token[2] != "'('") {
    return("")
  }
  name <- tokens$text[tokens$parent == children$id[1] & tokens$token == "SYMBOL_FUNCTION_CALL"]
  if (length(name)) name[length(name)] else ""
}

# Names of the functions whose calls enclose the expression with the given id.
enclosing_calls <- function(tokens, id) {
  calls <- character()
  while (!is.na(id) && id != 0) {
    children <- tokens[tokens$parent == id, , drop = FALSE]
    children <- children[order(children$line1, children$col1), , drop = FALSE]
    if (nrow(children) > 1 && children$token[2] == "'('") {
      first <- children[1, ]
      inside <- tokens$token == "SYMBOL_FUNCTION_CALL" &
        (tokens$line1 > first$line1 | (tokens$line1 == first$line1 & tokens$col1 >= first$col1)) &
        (tokens$line2 < first$line2 | (tokens$line2 == first$line2 & tokens$col2 <= first$col2))
      calls <- c(calls, tokens$text[inside])
    }
    id <- tokens$parent[match(id, tokens$id)]
  }
  calls
}

#' Analysis output programs (ADRG Section 7.2)
#'
#' Builds the table for Section 7.2 of the ADRG: one row per analysis output
#' program, with the output number, the title and the analysis datasets the
#' program reads.
#'
#' The input datasets are found in the programs (see [adrg_program_inputs()]).
#' Output numbers and titles cannot be read from a program reliably, so they
#' are supplied through `outputs`: a named list with one entry per program file
#' name, each a list with `number` and `title`.
#'
#' @param programs_dir Folder that holds the programs. `NULL` gives an empty
#'   table.
#' @param pattern Regular expression that identifies analysis output programs
#'   by file name.
#' @param outputs Named list of output numbers and titles; see above.
#'
#' @return A data frame with the columns of the template table: `Program Name`,
#'   `Output Number`, `Title` and `Input Dataset`.
#' @export
adrg_output_programs <- function(programs_dir = NULL, pattern = "^tlf.*\\.[rR]$",
                                 outputs = list()) {
  files <- program_files(programs_dir, pattern)
  programs <- program_labels(files, programs_dir)
  lookup <- function(p) outputs[[p]] %||% if (p == basename(p)) NULL else outputs[[basename(p)]]

  missing <- programs[vapply(programs, function(p) is.null(lookup(p)), logical(1))]
  if (length(missing)) {
    warning(
      "No output number and title in `outputs` for: ", paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  field <- function(name) {
    vapply(programs, function(p) as.character(lookup(p)[[name]] %||% ""), character(1))
  }
  inputs <- vapply(files, function(f) {
    safe_parse_program(
      f,
      function(x) paste(adrg_program_inputs(x), collapse = ", "),
      "To confirm (could not parse program)"
    )
  }, character(1))

  data.frame(
    `Program Name` = programs,
    `Output Number` = unname(field("number")),
    Title = unname(field("title")),
    `Input Dataset` = unname(inputs),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Data dependencies between analysis datasets (ADRG Section 4.2)
#'
#' Builds the table for Section 4.2 of the ADRG: for each analysis dataset, the
#' other analysis datasets its program reads. A dataset that reads no other
#' analysis dataset is left out.
#'
#' The dependencies are found in the programs (see [adrg_program_inputs()]). As
#' in [adrg_dataset_programs()], each program is taken to create the dataset it
#' is named after.
#'
#' @param programs_dir Folder that holds the programs. `NULL` gives an empty
#'   table.
#' @param pattern Regular expression that identifies analysis dataset programs
#'   by file name.
#'
#' @return A data frame with the columns `Analysis Dataset` and
#'   `Dependent on Following Analysis Datasets`.
#' @export
adrg_data_dependencies <- function(programs_dir = NULL, pattern = "^ad.*\\.[rR]$") {
  files <- program_files(programs_dir, pattern)
  datasets <- toupper(tools::file_path_sans_ext(basename(files)))

  depends <- vapply(seq_along(files), function(i) {
    inputs <- safe_parse_program(files[i], adrg_program_inputs, character())
    paste(inputs[inputs %in% setdiff(datasets, datasets[i])], collapse = ", ")
  }, character(1))

  keep <- nzchar(depends)
  data.frame(
    `Analysis Dataset` = datasets[keep],
    `Dependent on Following Analysis Datasets` = depends[keep],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

safe_parse_program <- function(file, fn, fallback) {
  tryCatch(fn(file), error = function(e) {
    warning("Could not parse ", basename(file), ": ", conditionMessage(e), call. = FALSE)
    fallback
  })
}

# Display names for program files: basenames when unique, or relative paths
# from `programs_dir` when the same file name appears in more than one folder.
program_labels <- function(files, programs_dir) {
  base <- basename(files)
  if (!length(files) || !anyDuplicated(tolower(base))) {
    return(base)
  }
  root <- sub("/+$", "", normalizePath(programs_dir, winslash = "/", mustWork = FALSE))
  norm <- normalizePath(files, winslash = "/", mustWork = FALSE)
  prefix <- paste0(root, "/")
  rel <- ifelse(startsWith(norm, prefix), substring(norm, nchar(prefix) + 1L), base)
  dups <- tolower(base) %in% tolower(base[duplicated(tolower(base))])
  ifelse(dups, rel, base)
}

program_files <- function(programs_dir, pattern) {
  if (is.null(programs_dir)) {
    return(character())
  }
  if (!dir.exists(programs_dir)) {
    stop("Programs folder not found: ", programs_dir, call. = FALSE)
  }
  files <- list.files(programs_dir, pattern = pattern, full.names = TRUE, recursive = TRUE)
  files[order(tolower(basename(files)), tolower(files))]
}

sort_names <- function(x) {
  x <- as.character(x)
  x[order(tolower(x), x)]
}
