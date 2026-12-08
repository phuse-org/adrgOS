#' Read the study settings for an ADRG
#'
#' Reads `adrg.yml`, the file that tells the ADRG template where the study's
#' programs and lockfile are and supplies the details that cannot be derived
#' from them. Paths in the file are taken relative to the file itself.
#'
#' When the file does not exist, or names no paths, the template renders as the
#' blank ADRG template.
#'
#' @param path Path to the settings file.
#'
#' @return A list with the elements `paths`, `programs`, `packages`,
#'   `environment`, `outputs`, `standards`, `datasets`, `answers`, `conformance`
#'   and `issues`, plus any other entries in the file. `paths$programs` and `paths$lockfile` are `NULL`
#'   when they are not set.
#' @export
adrg_config <- function(path = "adrg.yml") {
  config <- if (file.exists(path)) yaml::read_yaml(path) else list()
  config <- config %||% list()

  root <- dirname(normalizePath(path, winslash = "/", mustWork = FALSE))
  config$paths <- lapply(config$paths %||% list(), function(p) {
    if (is.null(p) || !nzchar(p)) {
      return(NULL)
    }
    if (grepl("^(/|[A-Za-z]:)", p)) p else file.path(root, p)
  })
  config$paths <- Filter(Negate(is.null), config$paths)

  config$programs <- utils::modifyList(
    list(datasets = "^ad.*\\.[rR]$", outputs = "^tlf.*\\.[rR]$"),
    config$programs %||% list()
  )
  config$packages <- config$packages %||% list()
  config$environment <- config$environment %||% list()
  config$outputs <- config$outputs %||% list()
  config$standards <- config$standards %||% list()
  config$datasets <- config$datasets %||% list()
  config$answers <- config$answers %||% list()
  config$conformance <- config$conformance %||% list()
  config$issues <- config$issues %||% list()
  config
}

#' Print a data frame as an ADRG template table
#'
#' Turns a data frame into a table in the style of the ADRG template, for use in
#' a code chunk of the Quarto template. A data frame with no rows is printed as
#' the empty table of the blank template, so the same chunk serves both the
#' blank template and a study's ADRG.
#'
#' A cell can hold more than one paragraph: separate them with a blank line
#' (`"Initial:\n\nFinal:"`).
#'
#' @param data A data frame whose column names are the table headers.
#' @param widths Relative column widths, as percentages. `NULL` leaves the
#'   widths to the output format.
#' @param empty_rows Number of blank rows to print when `data` has no rows.
#' @param header Whether to print the column names as a header row. With
#'   `FALSE` the header row is left empty and the first column is shown in bold,
#'   as in the software table of Section 7.
#' @param empty_text Text to print in place of the table when `data` has no
#'   rows. `NULL` prints the empty table.
#'
#' @return A character string of class `knit_asis`, which knitr writes into the
#'   document as markdown.
#' @export
#' @examples
#' adrg_table(data.frame(`Program Name` = "adsl.r", Output = "adsl.xpt", check.names = FALSE))
adrg_table <- function(data, widths = NULL, empty_rows = 1, header = TRUE, empty_text = NULL) {
  if (nrow(data) == 0 && !is.null(empty_text)) {
    return(knitr::asis_output(paste0("\n", empty_text, "\n")))
  }
  cells <- as.matrix(data.frame(lapply(data, as.character), check.names = FALSE, stringsAsFactors = FALSE))
  if (nrow(data) == 0) {
    cells <- matrix("", nrow = empty_rows, ncol = ncol(data))
  }
  cells[is.na(cells)] <- ""
  if (!header) {
    cells[, 1] <- ifelse(nzchar(cells[, 1]), paste0("**", cells[, 1], "**"), "")
  }
  head <- if (header) paste0("**", names(data), "**") else NULL

  lines <- if (any(grepl("\n", cells, fixed = TRUE))) {
    grid_table(cells, head, widths)
  } else {
    pipe_table(cells, head, widths)
  }
  knitr::asis_output(paste0("\n", paste(lines, collapse = "\n"), "\n"))
}

pipe_table <- function(cells, head, widths) {
  cells <- gsub("|", "\\|", cells, fixed = TRUE)
  row <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
  lines <- c(
    row(head %||% rep("", ncol(cells))),
    row(rep("---", ncol(cells))),
    apply(cells, 1, row)
  )
  if (!is.null(widths)) {
    lines <- c(lines, "", sprintf(": {tbl-colwidths=\"[%s]\"}", paste(widths, collapse = ",")))
  }
  lines
}

# A grid table, which unlike a pipe table can hold several paragraphs in a cell.
# Column widths in characters set the relative widths of the rendered columns.
grid_table <- function(cells, head, widths) {
  content <- rbind(head, cells)
  longest_word <- apply(content, 2, function(col) max(nchar(unlist(strsplit(col, "[[:space:]]+"))), 1))
  chars <- if (is.null(widths)) rep(40, ncol(cells)) else round(widths * 1.2)
  chars <- pmax(chars, longest_word)

  wrap <- function(text, width) {
    paragraphs <- strsplit(text, "\n", fixed = TRUE)[[1]]
    out <- unlist(lapply(paragraphs, function(p) if (nzchar(p)) strwrap(p, width) else ""))
    if (length(out)) out else ""
  }
  row <- function(x) {
    wrapped <- Map(wrap, x, chars)
    height <- max(lengths(wrapped))
    vapply(seq_len(height), function(i) {
      parts <- mapply(function(w, n) formatC(if (i <= length(w)) w[i] else "", width = -n), wrapped, chars)
      paste0("| ", paste(parts, collapse = " | "), " |")
    }, character(1))
  }
  rule <- function(char) paste0("+", paste(strrep(char, chars + 2), collapse = "+"), "+")

  lines <- rule("-")
  if (!is.null(head)) {
    lines <- c(lines, row(head), rule("="))
  }
  for (i in seq_len(nrow(cells))) {
    lines <- c(lines, row(cells[i, ]), rule("-"))
  }
  lines
}

#' Start an ADRG for a study from the template
#'
#' Copies the Quarto ADRG template into a study folder: the template document
#' (`adrg.qmd`), the study settings file (`adrg.yml`) and the Word style
#' reference (`reference.docx`). Edit `adrg.yml` to point at the study's
#' programs and lockfile, write the narrative in `adrg.qmd`, and render with
#' `quarto render adrg.qmd`.
#'
#' @param path Folder to copy the template into. It is created if needed.
#' @param version Template version.
#' @param overwrite Whether to replace files that already exist.
#'
#' @return The paths of the copied files, invisibly.
#' @export
use_adrg_template <- function(path = ".", version = "v2", overwrite = FALSE) {
  source_dir <- system.file("templates", paste0("adrg-", version), package = "adrgOS")
  if (!nzchar(source_dir)) {
    stop("No ADRG template for version '", version, "'.", call. = FALSE)
  }
  files <- c("adrg.qmd", "adrg.yml", "reference.docx")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)

  existing <- files[file.exists(file.path(path, files))]
  if (length(existing) && !overwrite) {
    stop(
      "Already in ", path, ": ", paste(existing, collapse = ", "),
      ". Use `overwrite = TRUE` to replace.",
      call. = FALSE
    )
  }
  file.copy(file.path(source_dir, files), path, overwrite = overwrite)
  invisible(file.path(path, files))
}
