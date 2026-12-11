# Conformance: the inputs of Section 6.1 (`conformance:` in adrg.yml) and the
# explanations of the issues of Section 6.2 (`issues:`), the issues as a
# table.

mod_conformance_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_conformance_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    contents <- c("datasets", "define")
    fields <- c("software", "rules")

    issues <- shiny::reactive({
      report <- study$existing("issues")
      if (is.null(report)) {
        return(NULL)
      }
      safely(adrg_issues(report))
    })

    form <- form_state(input, study, c("conformance", "issues"), function() {
      conformance <- study$raw()$conformance %||% list()
      for (content in contents) {
        entry <- conformance[[content]] %||% list()
        for (name in fields) {
          entry[[name]] <- text(paste0(content, "_", name))
        }
        conformance[[content]] <- entry
      }
      explanations <- study$raw()$issues %||% list()
      found <- issues()
      for (i in seq_len(if (is.null(found)) 0 else nrow(found))) {
        rule <- found$`Rule ID`[i]
        key <- paste(rule, found$Dataset[i], sep = ".")
        value <- text(paste0("issue_", i))
        # an explanation given for the rule as a whole stays there
        if (identical(value, as.character(explanations[[rule]] %||% ""))) {
          explanations[[key]] <- NULL
          next
        }
        explanations[[key]] <- value
      }
      list(conformance = conformance, issues = explanations)
    })

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      conformance <- study$cfg$conformance() %||% list()
      field <- function(content, name, label) {
        shiny::textInput(ns(paste0(content, "_", name)), label, conformance[[content]][[name]] %||% "", width = "100%")
      }
      found <- issues()
      explanations <- study$cfg$issues() %||% list()
      issue_rows <- lapply(seq_len(if (is.null(found)) 0 else nrow(found)), function(i) {
        rule <- found$`Rule ID`[i]
        dataset <- found$Dataset[i]
        shiny::tags$tr(
          shiny::tags$td(shiny::strong(rule)),
          shiny::tags$td(dataset),
          shiny::tags$td(class = "small", found$`Diagnostic Message`[i]),
          shiny::tags$td(style = "width: 45%", shiny::textAreaInput(
            ns(paste0("issue_", i)), NULL,
            explanations[[paste(rule, dataset, sep = ".")]] %||% explanations[[rule]] %||% "",
            width = "100%", rows = 2, placeholder = "Why the issue remains"
          ))
        )
      })
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::card(
          bslib::card_header("Section 6.1: conformance inputs"),
          bslib::layout_columns(
            col_widths = c(6, 6),
            field("datasets", "software", "Datasets: software and version"),
            field("datasets", "rules", "Datasets: validation rules version"),
            field("define", "software", "define.xml: software and version"),
            field("define", "rules", "define.xml: validation rules version")
          )
        ),
        bslib::card(
          bslib::card_header("Section 6.2: issues"),
          if (length(issue_rows)) {
            shiny::div(
              class = "table-responsive",
              shiny::tags$table(
                class = "table align-middle mb-0",
                shiny::tags$thead(shiny::tags$tr(
                  shiny::tags$th("Rule"), shiny::tags$th("Dataset"), shiny::tags$th("Message"), shiny::tags$th("Explanation")
                )),
                shiny::tags$tbody(issue_rows)
              )
            )
          } else {
            shiny::p("Set the validation report under Study files to list its issues.")
          }
        )
      )
    })

    output$header <- shiny::renderUI({
      form_header(ns, "Conformance", "The validation inputs, and why each issue remains.", form$unsaved())
    })

    shiny::observeEvent(input$save, study$save(form$values(), "Conformance"))
  })
}
