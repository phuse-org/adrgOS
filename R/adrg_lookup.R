#' Look up a study on ClinicalTrials.gov
#'
#' Reads the registration of a study from the ClinicalTrials.gov API (version
#' 2), for the details of Sections 2.1 and 2.2 of the ADRG that the study's
#' files may not record. Only the registry identifier is sent.
#'
#' The protocol number is the sponsor's study identifier, which is usually the
#' protocol number used in the submission. Check it against the define.xml
#' before using it.
#'
#' @param id The NCT number of the study, such as `"NCT04368728"`.
#'
#' @return A list with `nct_id`, `number` (the sponsor's study identifier),
#'   `title` (the official title), `brief_title`, `sponsor`, `phase`,
#'   `study_type` and `status`. A value that is not registered is `""`.
#'   `number` and `title` can be given under `protocol:` in `adrg.yml`.
#' @export
#' @examples
#' \dontrun{
#' adrg_trial("NCT04368728")
#' }
adrg_trial <- function(id) {
  id <- toupper(trimws(id))
  if (!grepl("^NCT[0-9]{8}$", id)) {
    stop("`id` must be an NCT number such as NCT04368728.", call. = FALSE)
  }
  url <- paste0("https://clinicaltrials.gov/api/v2/studies/", id, "?format=json&fields=protocolSection")
  study <- fetch_json(url, paste("Study", id))$protocolSection
  ident <- study$identificationModule
  design <- study$designModule
  phases <- unlist(design$phases)
  list(
    nct_id = ident$nctId %||% id,
    number = ident$orgStudyIdInfo$id %||% "",
    title = ident$officialTitle %||% "",
    brief_title = ident$briefTitle %||% "",
    sponsor = study$sponsorCollaboratorsModule$leadSponsor$name %||% ident$organization$fullName %||% "",
    phase = if (length(phases)) paste(phase_label(phases), collapse = "/") else "",
    study_type = tolower(design$studyType %||% ""),
    status = tolower(gsub("_", " ", study$statusModule$overallStatus %||% ""))
  )
}

phase_label <- function(x) {
  x <- sub("^PHASE", "Phase ", x)
  x[x == "EARLY_Phase 1"] <- "Early Phase 1"
  x[x == "NA"] <- "Not applicable"
  x
}

#' Package titles from CRAN, at the versions in the lockfile
#'
#' Looks up the title of each package at the version recorded in the lockfile,
#' for the Description/Purpose column of Appendix I. [adrg_packages()] takes
#' the title from the lockfile when it records one, and otherwise from the
#' package as installed, which can be a different version. This reads it from
#' the CRAN metadata service at <https://crandb.r-pkg.org> instead.
#'
#' Only package names and versions are sent. Packages that are not from CRAN,
#' or whose version CRAN does not know, get no title.
#'
#' @param lockfile Path to the lockfile, of renv or of uvr.
#' @param packages Names of the packages to look up. `NULL` looks up every
#'   package in the lockfile; pass the packages of [adrg_packages()] to look up
#'   only those the programs use.
#'
#' @return A data frame with the columns `package`, `version` and `title`
#'   (`NA` when not found). Give the titles under `packages:` in `adrg.yml`
#'   as `description:`.
#' @export
#' @examples
#' \dontrun{
#' adrg_cran_titles("renv.lock", c("dplyr", "admiral"))
#' }
adrg_cran_titles <- function(lockfile, packages = NULL) {
  lock <- read_lockfile(lockfile)
  packages <- packages %||% names(lock)
  versions <- vapply(packages, function(p) as.character(lock[[p]]$Version %||% NA_character_), character(1))
  sources <- vapply(packages, function(p) as.character(lock[[p]]$Source %||% lock[[p]]$Repository %||% ""), character(1))
  on_cran <- !is.na(versions) & tolower(sources) %in% c("repository", "cran", "")
  titles <- rep(NA_character_, length(packages))
  for (i in which(on_cran)) {
    url <- sprintf("https://crandb.r-pkg.org/%s/%s", packages[i], versions[i])
    entry <- tryCatch(fetch_json(url, packages[i]), error = function(e) NULL)
    if (!is.null(entry$Title)) {
      titles[i] <- trimws(gsub("[[:space:]]+", " ", entry$Title))
    }
  }
  data.frame(package = unname(packages), version = unname(versions), title = titles, stringsAsFactors = FALSE)
}

fetch_json <- function(url, what) {
  old <- options(timeout = max(20, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  site <- sub("^https://([^/]+).*", "\\1", url)
  tryCatch(
    suppressWarnings(jsonlite::fromJSON(url, simplifyVector = FALSE)),
    error = function(e) {
      stop(what, " was not found on ", site, ", or ", site, " could not be reached.", call. = FALSE)
    }
  )
}
