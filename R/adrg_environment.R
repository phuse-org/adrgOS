#' Software and configuration (ADRG Section 7)
#'
#' Builds the software table at the start of Section 7 of the ADRG. The R
#' version and the package management tool are read from the renv lockfile. The
#' operating system and any other software, such as the IDE, are not recorded in
#' a lockfile and are supplied through `environment`.
#'
#' `environment` is a list with any of:
#'
#' * `os`: the operating system and platform used for the analysis.
#' * `software`: other software to list after the R version, for example the
#'   IDE and RTools versions.
#' * `management_tool`: text to use in place of the one derived from the
#'   lockfile, or the tool used when there is no lockfile.
#'
#' The initial date is always 01 January 1970, the origin of dates in R.
#'
#' @param lockfile Path to the renv lockfile. `NULL` when there is none.
#' @param environment List of details that are not in the lockfile; see above.
#'
#' @return A data frame with one row per field of the template table and the
#'   columns `Field` and `Value`. With no lockfile and no `environment`, every
#'   value is empty, as in the blank template.
#' @export
adrg_environment <- function(lockfile = NULL, environment = list()) {
  fields <- c(
    "Language", "Operating System / Platform", "Software",
    "Initial Date (Time = 0) for Software", "Management Tool (if applicable)"
  )
  values <- rep("", length(fields))

  if (!is.null(lockfile) || length(environment)) {
    lock <- if (is.null(lockfile)) list() else read_lockfile_all(lockfile)
    r_version <- if (is.null(lock$R$Version)) character() else paste("R", lock$R$Version)
    values <- c(
      "R",
      environment$os %||% "",
      paste(c(r_version, unlist(environment$software)), collapse = "; "),
      "01 January 1970",
      environment$management_tool %||% lock_management_tool(lock)
    )
  }
  data.frame(Field = fields, Value = values, stringsAsFactors = FALSE)
}

read_lockfile_all <- function(lockfile) {
  if (!file.exists(lockfile)) {
    stop("Lockfile not found: ", lockfile, call. = FALSE)
  }
  jsonlite::read_json(lockfile)
}

lock_management_tool <- function(lock) {
  if (!length(lock)) {
    return("")
  }
  renv_version <- lock$Packages$renv$Version
  tool <- if (is.null(renv_version)) "renv" else paste("renv", renv_version)

  urls <- vapply(lock$R$Repositories, function(r) r$URL %||% "", character(1))
  snapshot <- regmatches(urls, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}", urls))
  if (length(snapshot) && any(grepl("packagemanager", urls))) {
    paste0(tool, ", with the Posit Package Manager snapshot dated ", snapshot[1])
  } else if (length(urls)) {
    paste0(tool, ", with packages from ", paste(urls, collapse = ", "))
  } else {
    tool
  }
}
