# Status: the result of adrg_status(), the open items or all of them.

mod_status_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_status_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      bslib::card(
        bslib::card_header("Completion status"),
        shiny::radioButtons(ns("show"), NULL, c("Open items" = "open", "All items" = "all"), inline = TRUE),
        shiny::tableOutput(ns("table"))
      )
    })

    output$table <- shiny::renderTable({
      s <- study$status()
      shiny::req(s)
      s <- as.data.frame(s)
      if (identical(input$show, "open")) {
        s <- s[s$Status != "Done", , drop = FALSE]
      }
      s
    })
  })
}
