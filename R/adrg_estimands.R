#' Estimands and estimators (ADRG Section 3.1)
#'
#' Builds the Estimands and Estimators table of the ADRG. No file of a
#' submission records the estimands in a standard form: they are defined in the
#' statistical analysis plan. They are therefore supplied through `estimands`,
#' the `estimands:` entry of `adrg.yml`.
#'
#' `estimands` is a list with one entry per estimand, each a list with:
#'
#' * `id`: the identifier of the estimand or estimator, such as `"E1"`.
#' * `descriptor`: a short name, such as `"Overall survival, primary"`.
#' * `description`: the estimand in words. Separate paragraphs with a blank
#'   line.
#'
#' The entries can also be named by identifier, in which case `id` is not
#' needed.
#'
#' @param estimands List of estimands; see above.
#'
#' @return A data frame with the columns of the template table:
#'   `Estimand/ Estimator ID`, `Descriptor` and `Description`. With no
#'   estimands it has no rows, which [adrg_table()] prints as the empty table of
#'   the blank template.
#' @export
#' @examples
#' adrg_estimands(list(
#'   list(
#'     id = "E1", descriptor = "Overall survival, primary",
#'     description = "Hazard ratio for death from any cause in all randomised subjects."
#'   )
#' ))
adrg_estimands <- function(estimands = list()) {
  if (!is.list(estimands)) {
    estimands <- list()
  }
  ids <- names(estimands) %||% rep("", length(estimands))
  field <- function(entry, name) {
    value <- if (is.list(entry)) entry[[name]] else NULL
    trimws(paste(as.character(unlist(value %||% "")), collapse = "\n\n"))
  }
  data.frame(
    `Estimand/ Estimator ID` = vapply(seq_along(estimands), function(i) {
      id <- field(estimands[[i]], "id")
      if (nzchar(id)) id else ids[i]
    }, character(1)),
    Descriptor = vapply(estimands, field, character(1), name = "descriptor", USE.NAMES = FALSE),
    Description = vapply(estimands, field, character(1), name = "description", USE.NAMES = FALSE),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}
