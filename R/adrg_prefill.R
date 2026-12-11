#' Write a prefilled ADRG as a Word document
#'
#' Builds an ADRG from the template in one step: the tables that adrgOS can
#' generate are filled from the study's files, the checked yes/no questions
#' carry a suggested answer, and every other section keeps the prompt of the
#' template for the author to complete in Word.
#'
#' Use this when the ADRG is to be finished in Word. To keep writing in the
#' Quarto source instead, so that the tables can be generated again when the
#' study changes, start from [use_adrg_template()].
#'
#' Rendering needs Quarto. It is found on the path, in RStudio's or Positron's
#' bundled Quarto, through the environment variable `QUARTO_PATH`, or given as
#' `quarto`.
#'
#' @param output Path of the document to write. Its extension sets the format:
#'   `.docx`, `.pdf` or `.html`.
#' @param programs Folder that holds the analysis programs.
#' @param lockfile Lockfile of renv or of uvr.
#' @param define define.xml of the analysis data, or of the tabulation and the
#'   analysis data together.
#' @param sdtm_define define.xml of the tabulation data, when it is a separate
#'   file.
#' @param adam,sdtm Folders that hold the analysis and the tabulation datasets.
#' @param issues Validation report: a Pinnacle 21 Excel report or a CSV issue
#'   summary.
#' @param settings Further settings, as in `adrg.yml`: either the path to such a
#'   file or a list, for example
#'   `list(programs = list(outputs = "^t_.*[.]R$"))`. Paths given as arguments
#'   replace those in `settings`.
#' @param draft Whether to add the completion status and the notes that mark
#'   generated content; see [adrg_draft_report()].
#' @param quarto Path to the Quarto program. `NULL` looks for it.
#' @param overwrite Whether to replace `output` when it exists.
#'
#' @return The path of the document, invisibly. The completion status of the
#'   prefilled document is attached as the attribute `status`.
#' @export
#' @examples
#' \dontrun{
#' adrg_prefill(
#'   "adrg.docx",
#'   programs = "programs", lockfile = "renv.lock", define = "define/define.xml",
#'   adam = "datasets/adam", sdtm = "datasets/sdtm", issues = "p21-report.xlsx"
#' )
#' }
adrg_prefill <- function(output = "adrg.docx", programs = NULL, lockfile = NULL, define = NULL,
                         sdtm_define = NULL, adam = NULL, sdtm = NULL, issues = NULL,
                         settings = list(), draft = FALSE, quarto = NULL, overwrite = FALSE) {
  check_output(output, overwrite)
  quarto <- find_quarto(quarto)

  old <- options(adrgOS.draft = getOption("adrgOS.draft"))
  on.exit(options(old), add = TRUE)
  config <- if (is.character(settings)) adrg_config(settings) else settings
  given <- list(
    programs = programs, lockfile = lockfile, define = define, sdtm_define = sdtm_define,
    adam = adam, sdtm = sdtm, issues = issues
  )
  given <- Filter(Negate(is.null), given)
  paths <- utils::modifyList(as.list(config$paths), given)
  paths <- Filter(function(p) !is.null(p) && nzchar(p), paths)
  expanded <- lapply(paths, path.expand)
  missing <- expanded[!vapply(expanded, file.exists, logical(1))]
  if (length(missing)) {
    stop("Not found: ", paste(unlist(missing), collapse = ", "), call. = FALSE)
  }
  config$paths <- lapply(expanded, normalizePath, winslash = "/")
  config$draft <- isTRUE(draft)

  work <- tempfile("adrg-")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  use_adrg_template(work)
  yaml::write_yaml(config, file.path(work, "adrg.yml"))

  render_to(quarto, work, "adrg.qmd", output, "the ADRG")

  # what is still open is reported in the message below, not as warnings
  status <- suppressWarnings(
    status_of(read_qmd(file.path(work, "adrg.qmd")), adrg_config(file.path(work, "adrg.yml")))
  )
  generated <- status[
    status$Type == "Generated" & !status$Item %in% c(
      "Protocol number, title and versions", "Sections that describe each dataset"
    ), ,
    drop = FALSE
  ]
  answers <- status[status$Type == "Suggested answer", , drop = FALSE]
  # a table is empty when its files are not given; the conformance inputs
  # table has no file of its own and is empty when both of its rows are
  empty <- startsWith(generated$Detail, "Set paths") |
    (generated$Item == "Conformance inputs table" & startsWith(generated$Detail, "2 of 2 rows")) |
    (generated$Item == "Estimands and estimators table" & startsWith(generated$Detail, "List the estimands"))
  message(sprintf(
    "Prefilled ADRG written to %s\n  %d of %d tables filled from the study's files (%d complete)\n  %d of %d checked questions have a suggested answer or evidence\n  The other sections keep the template prompts, to complete in the document.",
    output,
    sum(!empty), nrow(generated), sum(generated$Status == "Done"),
    sum(answers$Status == "To confirm" | grepl("evidence", answers$Detail)), nrow(answers)
  ))
  attr(output, "status") <- status
  invisible(output)
}

# Stops unless `output` names a format Quarto can write and may be written.
check_output <- function(output, overwrite) {
  if (!tolower(tools::file_ext(output)) %in% c("docx", "pdf", "html")) {
    stop("`output` must end in .docx, .pdf or .html.", call. = FALSE)
  }
  if (file.exists(output) && !overwrite) {
    stop(output, " exists. Use `overwrite = TRUE` to replace it.", call. = FALSE)
  }
}

# Renders `input` in the folder `work` to the format of `output`, and copies
# the result to `output`. PDF is written through Typst, bundled with Quarto.
render_to <- function(quarto, work, input, output, what) {
  ext <- tolower(tools::file_ext(output))
  format <- c(docx = "docx", pdf = "typst", html = "html")[[ext]]
  result <- system2(
    quarto, c("render", input, "--to", format),
    stdout = TRUE, stderr = TRUE, env = character()
  ) |> run_in(work)
  rendered <- file.path(work, paste0(tools::file_path_sans_ext(input), ".", ext))
  if (!file.exists(rendered)) {
    stop("Quarto could not render ", what, ":\n", paste(utils::tail(result, 15), collapse = "\n"), call. = FALSE)
  }
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  file.copy(rendered, output, overwrite = TRUE)
}

# Evaluates an expression with the working directory set to `dir`.
run_in <- function(expr, dir) {
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  expr
}

find_quarto <- function(quarto = NULL, fallback = default_quarto_paths()) {
  raw <- c(
    quarto,
    Sys.getenv("QUARTO_PATH"),
    Sys.which("quarto"),
    Sys.getenv("RSTUDIO_QUARTO"),
    Sys.getenv("POSITRON_QUARTO"),
    fallback
  )
  raw <- raw[nzchar(raw)]
  candidates <- unlist(lapply(raw, function(p) {
    if (dir.exists(p)) file.path(p, c("quarto", "quarto.exe", "quarto.cmd")) else p
  }), use.names = FALSE)
  found <- if (length(candidates)) {
    candidates[file.exists(candidates) & !dir.exists(candidates)]
  } else {
    character()
  }
  if (!length(found)) {
    stop(
      "Quarto was not found. Install it from https://quarto.org, or give its path as `quarto` ",
      "or in the environment variable QUARTO_PATH.",
      call. = FALSE
    )
  }
  unname(found[1])
}

default_quarto_paths <- function(os = .Platform$OS.type, sysname = Sys.info()[["sysname"]]) {
  if (identical(os, "windows")) {
    pf <- Sys.getenv("ProgramFiles")
    la <- Sys.getenv("LOCALAPPDATA")
    return(c(
      if (nzchar(pf)) file.path(pf, "RStudio", "resources", "app", "bin", "quarto", "bin", "quarto.exe"),
      if (nzchar(la)) file.path(la, "Programs", "Quarto", "bin", "quarto.exe"),
      if (nzchar(la)) file.path(la, "Programs", "Positron", "resources", "app", "quarto", "bin", "quarto.exe")
    ))
  }
  if (identical(sysname, "Darwin")) {
    return(c(
      "/usr/local/bin/quarto",
      "/opt/homebrew/bin/quarto",
      "/Applications/quarto/bin/quarto",
      "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
      "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto"
    ))
  }
  c(
    "/usr/local/bin/quarto",
    "/usr/bin/quarto",
    "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
    "/usr/lib/rstudio-server/bin/quarto/bin/quarto"
  )
}
