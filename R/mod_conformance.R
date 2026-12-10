# Conformance: the inputs of Section 6.1 (`conformance:` in adrg.yml) and the
# explanations of the issues of Section 6.2 (`issues:`).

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

    output$panel <- shiny::renderUI({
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
        bslib::card(
          bslib::card_header(paste0(rule, " (", dataset, ")")),
          shiny::p(class = "small", found$`Diagnostic Message`[i]),
          shiny::textAreaInput(
            ns(paste0("issue_", i)), "Explanation",
            explanations[[paste(rule, dataset, sep = ".")]] %||% explanations[[rule]] %||% "",
            width = "100%", rows = 2
          )
        )
      })
      shiny::tagList(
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
          if (length(issue_rows)) issue_rows else shiny::p("Set the validation report under Study files to list its issues.")
        ),
        save_button(ns)
      )
    })

    shiny::observeEvent(input$save, {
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
        value <- text(paste0("issue_", i))
        # an explanation given for the rule as a whole stays there
        if (identical(value, as.character(explanations[[rule]] %||% ""))) next
        explanations[[paste(rule, found$Dataset[i], sep = ".")]] <- value
      }
      study$save(list(conformance = conformance, issues = explanations), "Conformance")
    })
  })
}
