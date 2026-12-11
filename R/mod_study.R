# Sidebar: the study folder, starting an ADRG from the template, and the
# completion counts.

mod_study_ui <- function(id, path) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::textInput(ns("folder"), "Study ADRG folder", value = path),
    shiny::actionButton(ns("open"), "Open folder", class = "btn-sm"),
    shiny::uiOutput(ns("info"))
  )
}

mod_study_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    shiny::observeEvent(input$open, {
      folder <- path.expand(trimws(input$folder))
      if (!dir.exists(folder)) {
        shiny::showNotification(paste("Folder not found:", folder), type = "error")
        return()
      }
      study$dir(normalizePath(folder, winslash = "/"))
      study$refresh()
    })

    shiny::observeEvent(input$create, {
      safely({
        use_adrg_template(study$dir())
        study$refresh()
        shiny::showNotification("Template copied: adrg.qmd, adrg.yml and reference.docx.", type = "message")
      })
    })

    shiny::observeEvent(input$refresh, study$refresh())

    output$info <- shiny::renderUI({
      if (!study$has_study()) {
        return(shiny::tagList(
          shiny::hr(),
          shiny::p("This folder has no adrg.qmd."),
          shiny::actionButton(ns("create"), "Start the ADRG here from the template", class = "btn-primary btn-sm")
        ))
      }
      s <- study$status()
      if (is.null(s)) {
        return(NULL)
      }
      badge <- function(label, class) {
        shiny::div(
          class = "d-flex justify-content-between align-items-center mb-1",
          shiny::span(label),
          shiny::span(class = paste("badge rounded-pill", class), sum(s$Status == label))
        )
      }
      shiny::tagList(
        shiny::hr(),
        shiny::strong("Completion"),
        badge("Done", "text-bg-success"),
        badge("To confirm", "text-bg-warning"),
        badge("To do", "text-bg-secondary"),
        shiny::helpText("The narrative is written in adrg.qmd. Save a form, or edit adrg.qmd and press Refresh, to update the status."),
        shiny::actionButton(ns("refresh"), "Refresh", class = "btn-sm")
      )
    })
  })
}
