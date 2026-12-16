# Other details: standards and dictionaries (Section 1.3, `standards:` in
# adrg.yml) and the software environment (Section 7, `environment:`).

app_standards <- function() {
  c(
    sdtm = "SDTM", sdtm_ct = "SDTM controlled terminology", adam = "ADaM",
    adam_ct = "ADaM controlled terminology", define = "Define-XML",
    taug = "Therapeutic area user guide", medications = "Medications dictionary",
    medical_events = "Medical events dictionary", other = "Other"
  )
}

mod_details_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_details_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    labels <- app_standards()

    form <- form_state(input, study, c("standards", "environment"), function() {
      standards <- study$raw()$standards %||% list()
      for (key in names(labels)) {
        standards[[key]] <- text(paste0("std_", key))
      }
      environment <- study$raw()$environment %||% list()
      environment$os <- text("os")
      software <- trimws(strsplit(text("software"), "\n", fixed = TRUE)[[1]])
      environment$software <- as.list(software[nzchar(software)])
      list(standards = standards, environment = environment)
    })

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      standards <- study$cfg$standards() %||% list()
      environment <- study$cfg$environment() %||% list()
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::card(
          bslib::card_header("Section 1.3: standards and dictionaries"),
          shiny::helpText("Only what the define.xml files do not record, or should be replaced."),
          do.call(bslib::layout_columns, c(
            list(col_widths = 6),
            lapply(names(labels), function(key) {
              shiny::textInput(ns(paste0("std_", key)), labels[[key]], standards[[key]] %||% "", width = "100%")
            })
          ))
        ),
        bslib::card(
          bslib::card_header("Section 7: software environment"),
          shiny::helpText("The R version and the package manager are read from the lockfile."),
          shiny::textInput(ns("os"), "Operating system", environment$os %||% "", width = "100%"),
          shiny::textAreaInput(
            ns("software"), "Other software, one per line",
            paste(unlist(environment$software %||% ""), collapse = "\n"), width = "100%", rows = 3
          )
        )
      )
    })

    output$header <- shiny::renderUI({
      form_header(ns, "Other details", "Standards and dictionaries, and the software environment.", form$unsaved())
    })

    shiny::observeEvent(input$save, study$save(form$values(), "Details"))
  })
}
