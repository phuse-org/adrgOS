# Protocol: Section 2.1, under `protocol:` in adrg.yml, with a lookup on
# ClinicalTrials.gov.

mod_protocol_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_protocol_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    trial <- shiny::reactiveVal(NULL)

    # what the define.xml and the TS dataset record
    from_files <- shiny::reactive({
      values <- safely(attr(adrg_protocol(study$existing("define"), study$existing("sdtm")), "values"))
      values %||% list(number = "", title = "", versions = "")
    })

    fields <- c("number", "title", "versions")
    form <- form_state(input, study, "protocol", function() {
      protocol <- study$raw()$protocol %||% list()
      for (field in fields) {
        protocol[[field]] <- text(field)
      }
      list(protocol = protocol)
    })

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      current <- study$cfg$protocol() %||% list()
      files <- from_files()
      read_from <- function(x, where) {
        if (nzchar(x)) paste0("Read from the ", where, ": ", x) else paste0("Not in the ", where, ".")
      }
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::card(
          bslib::card_header("Section 2.1: protocol number and title"),
          shiny::helpText("A value given here replaces the one read from the study's files."),
          shiny::textInput(ns("number"), "Protocol number", current$number %||% "", width = "100%"),
          shiny::helpText(read_from(files$number, "define.xml")),
          shiny::textAreaInput(ns("title"), "Protocol title", current$title %||% "", width = "100%", rows = 2),
          shiny::helpText(read_from(files$title, "TS dataset")),
          shiny::textAreaInput(
            ns("versions"), "Protocol versions", paste(unlist(current$versions %||% ""), collapse = "; "),
            width = "100%", rows = 2
          )
        ),
        bslib::card(
          bslib::card_header("Look up the study on ClinicalTrials.gov"),
          shiny::helpText("Only the NCT number is sent."),
          bslib::layout_columns(
            col_widths = c(6, 6),
            shiny::textInput(ns("nct"), NULL, placeholder = "NCT number, such as NCT04368728"),
            shiny::actionButton(ns("lookup"), "Look up", class = "btn-sm")
          ),
          shiny::uiOutput(ns("trial"))
        )
      )
    })

    shiny::observeEvent(input$lookup, {
      trial(NULL)
      trial(safely(adrg_trial(input$nct)))
    })

    output$trial <- shiny::renderUI({
      t <- trial()
      shiny::req(t)
      shiny::tagList(
        shiny::tags$dl(
          shiny::tags$dt("Sponsor's study identifier"), shiny::tags$dd(t$number),
          shiny::tags$dt("Official title"), shiny::tags$dd(t$title),
          shiny::tags$dt("Sponsor, phase, type, status"),
          shiny::tags$dd(paste(Filter(nzchar, c(t$sponsor, t$phase, t$study_type, t$status)), collapse = "; "))
        ),
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton(ns("use_number"), "Use the identifier as protocol number", class = "btn-sm"),
          shiny::actionButton(ns("use_title"), "Use the official title", class = "btn-sm")
        ),
        shiny::helpText("Check the identifier against the define.xml, then Save.")
      )
    })
    shiny::observeEvent(input$use_number, shiny::updateTextInput(session, "number", value = trial()$number))
    shiny::observeEvent(input$use_title, shiny::updateTextAreaInput(session, "title", value = trial()$title))

    output$header <- shiny::renderUI({
      form_header(ns, "Protocol", "Section 2.1. A value given here replaces the one read from the study's files.", form$unsaved())
    })

    shiny::observeEvent(input$save, study$save(form$values(), "Protocol"))
  })
}
