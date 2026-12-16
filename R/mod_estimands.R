# Estimands: the estimands and estimators of Section 3.1, under `estimands:`
# in adrg.yml.

mod_estimands_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_estimands_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    fields <- c("id", "descriptor", "description")

    # the entries can also be named by identifier
    saved <- shiny::reactive({
      e <- study$cfg$estimands()
      if (!is.list(e)) {
        return(list())
      }
      if (!is.null(names(e))) {
        e <- Map(function(entry, id) {
          if (!is.list(entry)) entry <- list()
          if (!nzchar(trimws(paste(as.character(unlist(entry$id %||% "")), collapse = "")))) {
            entry$id <- id
          }
          entry
        }, e, names(e))
      }
      unname(e)
    })
    rows <- shiny::reactiveVal(1)
    shiny::observe(rows(max(1, length(saved()))))
    shiny::observeEvent(input$add, rows(rows() + 1))
    shiny::observeEvent(input$remove, rows(max(1, rows() - 1)))

    form <- form_state(input, study, "estimands", function() {
      estimands <- lapply(seq_len(rows()), function(i) {
        stats::setNames(lapply(fields, function(f) text(paste0(f, "_", i))), fields)
      })
      list(estimands = estimands)
    })
    # after Discard or Save the form is drawn from adrg.yml; adding or removing
    # a row keeps what is typed
    from_file <- shiny::reactiveVal(TRUE)
    shiny::observeEvent(input$discard, {
      rows(max(1, length(saved())))
      from_file(TRUE)
    })
    shiny::observeEvent(saved(), from_file(TRUE))

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      entries <- saved()
      reset <- shiny::isolate(from_file())
      cards <- lapply(seq_len(rows()), function(i) {
        entry <- if (i <= length(entries)) entries[[i]] else list()
        value <- function(field) {
          typed <- shiny::isolate(input[[paste0(field, "_", i)]])
          if (reset || is.null(typed)) paste(unlist(entry[[field]] %||% ""), collapse = "\n\n") else typed
        }
        bslib::card(
          bslib::layout_columns(
            col_widths = c(3, 9),
            shiny::textInput(ns(paste0("id_", i)), "ID", value("id")),
            shiny::textInput(ns(paste0("descriptor_", i)), "Descriptor", value("descriptor"), width = "100%")
          ),
          shiny::textAreaInput(ns(paste0("description_", i)), "Description", value("description"), width = "100%", rows = 3)
        )
      })
      shiny::isolate(from_file(FALSE))
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        cards,
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton(ns("add"), "Add an estimand", class = "btn-sm"),
          shiny::actionButton(ns("remove"), "Remove the last", class = "btn-sm")
        )
      )
    })
    output$header <- shiny::renderUI({
      form_header(
        ns, "Estimands and estimators",
        "Section 3.1, from the statistical analysis plan. Separate paragraphs with a blank line.",
        form$unsaved()
      )
    })

    shiny::observeEvent(input$save, study$save(form$values(), "Estimands"))
  })
}
