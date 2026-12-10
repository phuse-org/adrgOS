# Helpers shared by the screens of adrg_app().

needs_packages <- function(packages, what) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      what, " needs the package", if (length(missing) > 1) "s", " ", paste(missing, collapse = ", "),
      ". Install with install.packages(", deparse(missing), ").",
      call. = FALSE
    )
  }
}

# A reactiveVal that follows `r` but invalidates its dependents only when the
# value changes. It starts from the current value of `r`, so that it is
# complete before the first flush.
mirror <- function(r) {
  value <- shiny::reactiveVal(shiny::isolate(r()))
  shiny::observe(value(r()))
  value
}

# The text of an input, trimmed; "" when the input does not exist yet.
input_text <- function(input, id) {
  x <- input[[id]]
  if (is.null(x)) "" else trimws(paste(x, collapse = "\n"))
}

# Shown on every screen while the folder has no adrg.qmd.
no_study_card <- function() {
  bslib::card(bslib::card_body(
    "No ADRG in this folder yet. Open the folder of a study's ADRG, or start one from the template in the sidebar."
  ))
}

# Shown on a screen whose content comes from a file that is not set.
needs_file_card <- function(text) {
  bslib::card(bslib::card_body(text))
}

save_button <- function(ns, id = "save") {
  shiny::actionButton(ns(id), "Save", class = "btn-primary")
}

# Evaluates `expr`, and shows its error as a notification instead of stopping.
safely <- function(expr, default = NULL) {
  tryCatch(expr, error = function(e) {
    if (!is.null(shiny::getDefaultReactiveDomain())) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
    }
    default
  })
}

`%|NA|%` <- function(x, y) if (length(x) && !is.na(x)) x else y
