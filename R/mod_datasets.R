# Datasets: what each analysis dataset in the define.xml is used for, under
# `datasets:` in adrg.yml (Section 5.2).

mod_datasets_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_datasets_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    purposes <- c("", "E", "S", "I", "E/S", "E/I", "S/I", "E/S/I")

    datasets <- shiny::reactive({
      define <- study$existing("define")
      if (is.null(define)) {
        return(NULL)
      }
      safely(analysis_datasets(read_define(define)$datasets))
    })

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      meta <- datasets()
      if (is.null(meta) || !nrow(meta)) {
        return(needs_file_card("Set the ADaM define.xml under Study files to list the analysis datasets."))
      }
      current <- study$cfg$datasets() %||% list()
      cards <- lapply(seq_len(nrow(meta)), function(i) {
        name <- meta$name[i]
        entry <- current[[name]] %||% list()
        baseline <- entry$baseline %||% (name == "ADSL")
        field <- function(prefix) ns(paste0(prefix, i))
        bslib::card(
          bslib::card_header(paste(name, "-", meta$label[i])),
          bslib::layout_columns(
            col_widths = c(4, 8),
            shiny::selectizeInput(
              field("purpose_"), "Efficacy (E) / Safety (S) / Immunogenicity (I)",
              choices = unique(c(purposes, entry$purpose %||% "")), selected = entry$purpose %||% "",
              options = list(create = TRUE)
            ),
            shiny::div(
              shiny::checkboxInput(field("baseline_"), "Baseline or other participant characteristics", isTRUE(baseline)),
              shiny::checkboxInput(field("primary_"), "Primary objective", isTRUE(entry$primary)),
              shiny::checkboxInput(field("other_"), "Other", isTRUE(entry$other))
            )
          ),
          shiny::textAreaInput(field("description_"), "Description (the section on this dataset under 5.2)", entry$description %||% "", width = "100%", rows = 3),
          shiny::textAreaInput(field("imputation_"), "Date imputation, if applicable", entry$date_imputation %||% "", width = "100%", rows = 2)
        )
      })
      shiny::tagList(
        shiny::helpText("Names, labels and classes come from the define.xml."),
        cards,
        save_button(ns)
      )
    })

    shiny::observeEvent(input$save, {
      meta <- datasets()
      shiny::req(meta)
      values <- study$raw()$datasets %||% list()
      for (i in seq_len(nrow(meta))) {
        name <- meta$name[i]
        entry <- values[[name]] %||% list()
        entry$purpose <- text(paste0("purpose_", i))
        for (flag in c("baseline", "primary", "other")) {
          on <- isTRUE(input[[paste0(flag, "_", i)]])
          # ADSL is marked as baseline unless the file says otherwise
          entry[[flag]] <- if (on) TRUE else if (flag == "baseline" && name == "ADSL") FALSE else NULL
        }
        entry$description <- text(paste0("description_", i))
        entry$date_imputation <- text(paste0("imputation_", i))
        values[[name]] <- entry
      }
      study$save(list(datasets = values), "Datasets")
    })
  })
}
