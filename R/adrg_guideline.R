#' Write the ADRG completion guideline
#'
#' Writes the PHUSE "Completion Guidelines: Open-Source (i.e., R) ADRG
#' Submission", version 2, aligned to ADRG Template v2.0. It explains how to
#' complete Section 7 and Appendix I of the ADRG when the analysis is
#' programmed in R. [adrg_prefill()] writes the template it applies to.
#'
#' Rendering needs Quarto, but not R packages. Quarto is found on the path, in
#' RStudio's bundled Quarto (`RSTUDIO_QUARTO`), through the environment variable
#' `QUARTO_PATH`, or given as `quarto`.
#'
#' @param output Path of the document to write. Its extension sets the format:
#'   `.docx`, `.pdf` or `.html`.
#' @inheritParams adrg_prefill
#'
#' @return The path of the document, invisibly.
#' @export
#' @examples
#' \dontrun{
#' adrg_guideline("completion-guideline.pdf")
#' }
adrg_guideline <- function(output = "completion-guideline.docx", quarto = NULL, overwrite = FALSE) {
  check_output(output, overwrite)
  quarto <- find_quarto(quarto)

  source_dir <- system.file("templates", "adrg-v2", package = "adrgOS")
  work <- tempfile("adrg-guideline-")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  dir.create(work)
  files <- c("completion-guideline-r.qmd", "reference-guideline.docx")
  file.copy(file.path(source_dir, files), work)

  render_to(quarto, work, "completion-guideline-r.qmd", output, "the completion guideline")
  message("Completion guideline written to ", output)
  invisible(output)
}
