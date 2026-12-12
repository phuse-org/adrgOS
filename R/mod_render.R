# Render: runs Quarto on adrg.qmd in the study folder, as a draft or final
# document, and offers the result for download.

mod_render_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_render_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rendered <- shiny::reactiveVal(NULL)
    log <- shiny::reactiveVal("")

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      bslib::card(
        bslib::card_header("Render the ADRG"),
        shiny::radioButtons(
          ns("format"), "Format", c("Word" = "docx", "PDF" = "pdf", "HTML" = "html"),
          selected = shiny::isolate(input$format) %||% "docx", inline = TRUE
        ),
        shiny::checkboxInput(ns("draft"), "Draft: start with the completion status and mark the generated content", isTRUE(study$cfg$draft())),
        shiny::helpText("Rendering runs Quarto in the study folder and needs the adrgOS package installed. The draft setting is saved to adrg.yml."),
        shiny::actionButton(ns("render"), "Render", class = "btn-primary"),
        shiny::uiOutput(ns("result"))
      )
    })

    shiny::observeEvent(input$render, {
      quarto <- safely(find_quarto())
      shiny::req(quarto)
      if (!identical(isTRUE(study$raw()$draft), isTRUE(input$draft))) {
        study$save(list(draft = isTRUE(input$draft)), "Draft setting")
      }
      dir <- study$dir()
      format <- input$format
      target <- file.path(dir, paste0("adrg.", format))
      before <- if (file.exists(target)) file.mtime(target) else NA
      out <- shiny::withProgress(
        message = "Rendering the ADRG",
        system2(
          quarto, c("render", "adrg.qmd", "--to", if (format == "pdf") "typst" else format),
          stdout = TRUE, stderr = TRUE, env = character()
        ) |> run_in(dir)
      )
      ok <- file.exists(target) && (is.na(before) || file.mtime(target) > before)
      rendered(if (ok) target else NULL)
      log(paste(utils::tail(out, 20), collapse = "\n"))
      study$refresh()
    })

    output$result <- shiny::renderUI({
      shiny::req(nzchar(log()))
      file <- rendered()
      if (is.null(file)) {
        return(shiny::tagList(
          shiny::p(class = "text-danger mt-3", "Quarto could not render the ADRG."),
          shiny::pre(log())
        ))
      }
      shiny::tagList(
        shiny::p(class = "text-success mt-3", "Written to ", shiny::code(file)),
        shiny::downloadButton(ns("download"), "Download")
      )
    })

    output$download <- shiny::downloadHandler(
      filename = function() basename(rendered()),
      content = function(file) file.copy(rendered(), file)
    )
  })
}
