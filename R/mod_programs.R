# Programs: output numbers and titles (Section 7.2, `outputs:` in adrg.yml) and
# package descriptions (Appendix I, `packages:`), with a lookup on CRAN.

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

    output$panel <- shiny::renderUI({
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
        bslib::layout_columns(
          col_widths = c(3, 3, 6),
          shiny::strong(progs[i]),
          shiny::textInput(ns(paste0("number_", i)), NULL, entry$number %||% "", placeholder = "Output number"),
          shiny::textInput(ns(paste0("title_", i)), NULL, entry$title %||% "", placeholder = "Title", width = "100%")
        )
      })
      pk <- packages()
      current <- study$cfg$packages() %||% list()
      package_rows <- lapply(seq_len(if (is.null(pk)) 0 else nrow(pk)), function(i) {
        name <- pk[[1]][i]
        bslib::layout_columns(
          col_widths = c(3, 9),
          shiny::span(shiny::strong(name), " ", pk[[2]][i]),
          shiny::textInput(
            ns(paste0("description_", i)), NULL, current[[name]]$description %||% "",
            placeholder = pk[[3]][i], width = "100%"
          )
        )
      })
      shiny::tagList(
        bslib::card(
          bslib::card_header("Section 7.2: output programs"),
          if (length(progs)) output_rows else shiny::p("No output programs match the pattern under Study files.")
        ),
        bslib::card(
          bslib::card_header("Appendix I: packages"),
          shiny::helpText("A description given here replaces the package title shown in grey. The lookup fills the empty fields with each package's title at its locked version on CRAN; only package names and versions are sent."),
          if (!is.null(study$existing("lockfile")) && length(package_rows)) {
            shiny::actionButton(ns("lookup"), "Fill empty descriptions from CRAN", class = "btn-sm mb-2")
          },
          package_rows
        ),
        save_button(ns)
      )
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

    shiny::observeEvent(input$save, {
      outputs <- study$raw()$outputs %||% list()
      progs <- output_programs()
      for (i in seq_along(progs)) {
        entry <- outputs[[progs[i]]] %||% list()
        entry$number <- text(paste0("number_", i))
        entry$title <- text(paste0("title_", i))
        outputs[[progs[i]]] <- entry
      }
      values <- list(outputs = outputs)
      pk <- packages()
      if (!is.null(pk)) {
        # other details of a package, such as its version, are kept
        current <- study$raw()$packages %||% list()
        for (i in seq_len(nrow(pk))) {
          name <- pk[[1]][i]
          entry <- current[[name]] %||% list()
          entry$description <- text(paste0("description_", i))
          current[[name]] <- entry
        }
        values$packages <- current
      }
      study$save(values, "Programs and packages")
    })
  })
}
