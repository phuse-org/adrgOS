# Programs: output numbers and titles (Section 7.2, `outputs:` in adrg.yml) and
# package descriptions (Appendix I, `packages:`), as two tables, with a lookup
# of package titles on CRAN.

mod_programs_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_programs_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)

    output_programs <- shiny::reactive({
      programs <- study$existing("programs")
      if (is.null(programs)) {
        return(character())
      }
      basename(program_files(programs, study$files()$programs$outputs))
    })

    # Appendix I as adrg_packages() writes it with no descriptions given:
    # name, version and title in the first three columns
    packages <- shiny::reactive({
      programs <- study$existing("programs")
      if (is.null(programs)) {
        return(NULL)
      }
      p <- study$files()$programs
      pattern <- paste(c(p$datasets, p$outputs, p$helpers), collapse = "|")
      safely(adrg_packages(programs, study$existing("lockfile"), pattern))
    })

    form <- form_state(input, study, c("outputs", "packages"), function() {
      outputs <- study$raw()$outputs %||% list()
      progs <- output_programs()
      for (i in seq_along(progs)) {
        entry <- outputs[[progs[i]]] %||% list()
        entry$number <- text(paste0("number_", i))
        entry$title <- text(paste0("title_", i))
        outputs[[progs[i]]] <- entry
      }
      # other details of a package, such as its version, are kept
      current <- study$raw()$packages %||% list()
      pk <- packages()
      for (i in seq_len(if (is.null(pk)) 0 else nrow(pk))) {
        name <- pk[[1]][i]
        entry <- current[[name]] %||% list()
        entry$description <- text(paste0("description_", i))
        current[[name]] <- entry
      }
      list(outputs = outputs, packages = current)
    })

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      if (is.null(study$existing("programs"))) {
        return(needs_file_card("Set the programs folder under Study files to list the programs and packages."))
      }
      outputs <- study$cfg$outputs() %||% list()
      progs <- output_programs()
      output_rows <- lapply(seq_along(progs), function(i) {
        entry <- outputs[[progs[i]]] %||% list()
        shiny::tags$tr(
          shiny::tags$td(shiny::strong(progs[i])),
          shiny::tags$td(style = "min-width: 160px", shiny::textInput(ns(paste0("number_", i)), NULL, entry$number %||% "", placeholder = "Output number", width = "100%")),
          shiny::tags$td(style = "width: 60%", shiny::textInput(ns(paste0("title_", i)), NULL, entry$title %||% "", placeholder = "Title", width = "100%"))
        )
      })
      pk <- packages()
      current <- study$cfg$packages() %||% list()
      package_rows <- lapply(seq_len(if (is.null(pk)) 0 else nrow(pk)), function(i) {
        name <- pk[[1]][i]
        shiny::tags$tr(
          shiny::tags$td(shiny::strong(name)),
          shiny::tags$td(class = "text-muted", pk[[2]][i]),
          shiny::tags$td(style = "width: 65%", shiny::textInput(
            ns(paste0("description_", i)), NULL, current[[name]]$description %||% "",
            placeholder = pk[[3]][i], width = "100%"
          ))
        )
      })
      table <- function(head, rows) {
        shiny::div(
          class = "table-responsive",
          shiny::tags$table(
            class = "table align-middle mb-0",
            shiny::tags$thead(shiny::tags$tr(lapply(head, shiny::tags$th))),
            shiny::tags$tbody(rows)
          )
        )
      }
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::card(
          bslib::card_header("Section 7.2: output programs"),
          if (length(progs)) {
            table(c("Program", "Output number", "Title"), output_rows)
          } else {
            shiny::p("No output programs match the pattern under Study files.")
          }
        ),
        bslib::card(
          bslib::card_header(
            class = "d-flex flex-wrap align-items-center gap-2",
            shiny::span(class = "me-auto", "Appendix I: packages"),
            if (!is.null(study$existing("lockfile")) && length(package_rows)) {
              shiny::actionButton(ns("lookup"), "Fill empty descriptions from CRAN", class = "btn-sm")
            }
          ),
          shiny::helpText("A description given here replaces the package title shown in grey. The lookup fills the empty fields with each package's title at its locked version on CRAN; only package names and versions are sent."),
          table(c("Package", "Version", "Description"), package_rows)
        )
      )
    })

    output$header <- shiny::renderUI({
      form_header(ns, "Programs and packages", "Output numbers and titles, and what each package is used for.", form$unsaved())
    })

    shiny::observeEvent(input$lookup, {
      pk <- packages()
      shiny::req(pk)
      titles <- shiny::withProgress(
        message = "Looking up package titles on CRAN",
        safely(adrg_cran_titles(study$existing("lockfile"), pk[[1]]))
      )
      shiny::req(titles)
      filled <- 0
      for (i in seq_len(nrow(pk))) {
        title <- titles$title[i]
        if (!is.na(title) && !nzchar(text(paste0("description_", i)))) {
          shiny::updateTextInput(session, paste0("description_", i), value = title)
          filled <- filled + 1
        }
      }
      shiny::showNotification(sprintf("%d descriptions filled from CRAN. Review them, then Save.", filled), type = "message")
    })

    shiny::observeEvent(input$save, study$save(form$values(), "Programs and packages"))
  })
}
