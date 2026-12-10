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
        e <- Map(function(entry, id) c(list(id = id), entry), e, names(e))
      }
      unname(e)
    })
    rows <- shiny::reactiveVal(1)
    shiny::observe(rows(max(1, length(saved()))))
    shiny::observeEvent(input$add, rows(rows() + 1))
    shiny::observeEvent(input$remove, rows(max(1, rows() - 1)))

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      entries <- saved()
      cards <- lapply(seq_len(rows()), function(i) {
        entry <- entries[[i]] %||% list()
        # what is typed is kept when a row is added or removed
        value <- function(field) {
          shiny::isolate(input[[paste0(field, "_", i)]]) %||% paste(unlist(entry[[field]] %||% ""), collapse = "\n\n")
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
      shiny::tagList(
        shiny::helpText("The estimands and estimators of Section 3.1, from the statistical analysis plan. Separate paragraphs with a blank line."),
        cards,
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton(ns("add"), "Add an estimand", class = "btn-sm"),
          shiny::actionButton(ns("remove"), "Remove the last", class = "btn-sm"),
          save_button(ns)
        )
      )
    })

    shiny::observeEvent(input$save, {
      estimands <- lapply(seq_len(rows()), function(i) {
        stats::setNames(lapply(fields, function(f) text(paste0(f, "_", i))), fields)
      })
      study$save(list(estimands = estimands), "Estimands")
    })
  })
}
