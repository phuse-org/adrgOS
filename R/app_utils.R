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

# The header of a form: its title, the number of unsaved changes, Discard and
# Save. It stays at the top of the window while the form scrolls.
form_header <- function(ns, title, subtitle = NULL, unsaved = 0) {
  shiny::div(
    class = "d-flex flex-wrap align-items-center gap-2 py-2 mb-2",
    style = "position: sticky; top: 0; z-index: 10; background: var(--bs-body-bg)",
    shiny::div(
      class = "me-auto",
      shiny::h2(class = "m-0 fs-4", title),
      if (!is.null(subtitle)) shiny::p(class = "m-0 text-muted small", subtitle)
    ),
    if (unsaved) {
      shiny::span(
        class = "fw-semibold", style = "color: #8A4A00",
        sprintf(ngettext(unsaved, "%d unsaved change", "%d unsaved changes"), unsaved)
      )
    },
    if (unsaved) shiny::actionButton(ns("discard"), "Discard", class = "btn-sm"),
    shiny::actionButton(ns("save"), "Save", class = if (unsaved) "btn-primary" else "btn-outline-secondary")
  )
}

# The number of values that differ between two entries of adrg.yml, such as
# what a form would save and what is saved. Empty values count as absent.
count_changes <- function(new, old) {
  flat <- function(x, prefix = "") {
    x <- compact(x)
    if (is.null(x) || !length(x)) {
      return(character())
    }
    if (is.list(x) && is.null(names(x)) &&
      all(vapply(x, function(e) !is.list(e) && length(e) == 1, logical(1)))) {
      x <- unlist(x, use.names = FALSE)
    }
    if (!is.list(x)) {
      vals <- trimws(as.character(x))
      if (length(vals) == 1) {
        return(stats::setNames(vals, prefix))
      }
      nms <- names(x)
      if (is.null(nms)) nms <- as.character(seq_along(vals))
      keys <- if (nzchar(prefix)) paste(prefix, nms, sep = ".") else nms
      return(stats::setNames(vals, keys))
    }
    nms <- names(x)
    if (is.null(nms)) {
      nms <- as.character(seq_along(x))
    } else {
      empty <- !nzchar(nms)
      nms[empty] <- as.character(which(empty))
    }
    parts <- Map(function(val, nm) {
      key <- if (nzchar(prefix)) paste(prefix, nm, sep = ".") else nm
      flat(val, key)
    }, x, nms)
    unlist(unname(parts), use.names = TRUE) %||% character()
  }
  a <- flat(new)
  b <- flat(old)
  keys <- union(names(a), names(b))
  sum(vapply(keys, function(k) !identical(a[k][[1]], b[k][[1]]), logical(1)))
}

# The parts of a form that every screen shares: the entries it would save,
# the number of unsaved changes, and redrawing it from adrg.yml on Discard.
# `proposed` builds the entries from the inputs; `keys` names them.
form_state <- function(input, study, keys, proposed) {
  version <- shiny::reactiveVal(0)
  shiny::observeEvent(input$discard, version(version() + 1))
  values <- shiny::reactive({
    # before the form is drawn its inputs do not exist yet
    if (is.null(input$save)) NULL else proposed()
  })
  unsaved <- shiny::reactive({
    v <- values()
    if (is.null(v)) {
      return(0)
    }
    sum(vapply(keys, function(k) count_changes(v[[k]], study$raw()[[k]]), numeric(1)))
  })
  list(version = version, values = values, unsaved = unsaved)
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
