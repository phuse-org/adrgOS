#' Packages submitted (ADRG Appendix I)
#'
#' Builds the table for Appendix I of the ADRG: one row per package used by the
#' submitted programs, with its version, purpose, direct dependencies and
#' whether it is open-source or proprietary.
#'
#' The packages are those the programs attach or call (see
#' [adrg_program_packages()]). Versions and dependencies are read from the renv
#' lockfile. A package is classified as Open-Source when the lockfile records it
#' as coming from CRAN or Bioconductor; packages from other sources (such as
#' GitHub, local installs, or custom repositories) are marked `"To confirm"` so
#' the author can verify them under `overrides`.
#'
#' `overrides` supplies what the lockfile cannot: the description of each
#' package, and the details of packages that are not in the lockfile. It is a
#' named list with one entry per package, each a list with any of `version`,
#' `description`, `dependencies` and `classification`.
#'
#' The lockfile records the packages a package needs to be installed. This
#' includes packages it links to at compile time (such as `cpp11`) as well as
#' its Imports and Depends, so these appear in the Dependencies column.
#'
#' The description of a package is its title: taken from the lockfile when it
#' records one, and otherwise from the package as installed. Give `description`
#' in `overrides` to replace it.
#'
#' @param programs_dir Folder that holds the programs. `NULL` gives an empty
#'   table.
#' @param lockfile Path to the lockfile, of renv (JSON) or of uvr (`uvr.lock`).
#' @param pattern Regular expression that identifies the submitted programs by
#'   file name.
#' @param overrides Named list of per-package details; see above.
#'
#' @return A data frame with the columns of the template table:
#'   `Macro/Function/Package Name`, `Version (if applicable)`,
#'   `Description/Purpose`, `Dependencies` and `Proprietary/Open-Source`.
#' @export
adrg_packages <- function(programs_dir = NULL, lockfile = NULL,
                          pattern = "\\.[rR]$", overrides = list()) {
  files <- program_files(programs_dir, pattern)
  packages <- sort_names(unique(unlist(lapply(files, function(f) {
    safe_parse_program(f, adrg_program_packages, character())
  }))))
  # base packages are part of R, which the software table of Section 7 covers
  packages <- setdiff(packages, base_packages())
  locked <- read_lockfile(lockfile)

  rows <- lapply(packages, function(pkg) {
    lock <- locked[[pkg]]
    over <- overrides[[pkg]]
    if (is.null(lock) && is.null(over$version)) {
      warning(
        "Package '", pkg, "' is not in the lockfile and has no version in `overrides`.",
        call. = FALSE
      )
    }
    dependencies <- over$dependencies %||% lock_dependencies(lock)
    data.frame(
      `Macro/Function/Package Name` = pkg,
      `Version (if applicable)` = as.character(over$version %||% lock$Version %||% ""),
      `Description/Purpose` = over$description %||% package_title(pkg, lock),
      Dependencies = if (length(dependencies)) paste(sort_names(unlist(dependencies)), collapse = ", ") else "None",
      `Proprietary/Open-Source` = over$classification %||% lock_classification(lock),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })

  empty <- data.frame(
    `Macro/Function/Package Name` = character(),
    `Version (if applicable)` = character(),
    `Description/Purpose` = character(),
    Dependencies = character(),
    `Proprietary/Open-Source` = character(),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  do.call(rbind, c(list(empty), rows))
}

# The title of a package: from the lockfile when it records one, as newer renv
# lockfiles do, and otherwise from the package as installed.
package_title <- function(pkg, lock) {
  title <- lock$Title
  if (is.null(title)) {
    title <- tryCatch(
      suppressWarnings(utils::packageDescription(pkg, fields = "Title")),
      error = function(e) NA_character_
    )
  }
  if (is.null(title) || is.na(title)) {
    return("")
  }
  trimws(gsub("[[:space:]]+", " ", title))
}

read_lockfile <- function(lockfile) {
  if (is.null(lockfile)) {
    return(list())
  }
  read_lock(lockfile)$Packages
}

base_packages <- function() {
  c("R", rownames(utils::installed.packages(priority = "base")))
}

lock_dependencies <- function(lock) {
  setdiff(unlist(lock$Requirements), base_packages())
}

lock_classification <- function(lock) {
  if (is.null(lock)) {
    return("")
  }
  if (identical(lock$Source, "Bioconductor") ||
    (identical(lock$Source, "Repository") && identical(lock$Repository, "CRAN"))) {
    "Open-Source"
  } else {
    "To confirm"
  }
}
