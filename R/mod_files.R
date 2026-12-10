# Study files: the paths under `paths:` and the program patterns under
# `programs:` in adrg.yml.

# Paths of adrg.yml, with the sections each one fills.
app_paths <- function() {
  data.frame(
    key = c("define", "sdtm_define", "programs", "lockfile", "adam", "sdtm", "issues"),
    label = c(
      "ADaM define.xml", "SDTM define.xml", "Programs folder", "Lockfile",
      "ADaM datasets folder", "SDTM datasets folder", "Validation report"
    ),
    help = c(
      "Sections 1.3, 2.1, 3.2 and 5.2, and the checks of 3.3, 3.5 and 3.6.",
      "Section 1.3, when the SDTM define.xml is a separate file.",
      "Sections 1.4, 4.2, 7.1, 7.2 and Appendix I. Subfolders are searched.",
      "The Section 7 software table and Appendix I. renv.lock or uvr.lock.",
      "The checks of 3.3, 3.5 and 5.1 (adsl as xpt, parquet, rds or sas7bdat).",
      "Section 2.1 title (ts) and the checks of 3.3 and 5.1 (dm, ts).",
      "Section 6.2. A Pinnacle 21 Excel report or a CSV issue summary."
    ),
    stringsAsFactors = FALSE
  )
}

mod_files_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_files_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    text <- function(name) input_text(input, name)
    paths <- app_paths()

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      current <- study$cfg$paths() %||% list()
      programs <- study$cfg$programs() %||% list()
      fields <- lapply(seq_len(nrow(paths)), function(i) {
        key <- paths$key[i]
        shiny::div(
          shiny::textInput(ns(paste0("path_", key)), paths$label[i], value = current[[key]] %||% "", width = "100%"),
          shiny::uiOutput(ns(paste0("found_", key)), inline = TRUE),
          shiny::helpText(paths$help[i])
        )
      })
      shiny::tagList(
        bslib::card(
          bslib::card_header("Where the study's files are"),
          shiny::helpText("Paths are relative to the folder of adrg.yml, or absolute. Leave a path empty while its file is not available: its sections stay as in the blank template."),
          fields
        ),
        bslib::card(
          bslib::card_header("Which programs are which"),
          shiny::textInput(ns("pattern_datasets"), "Dataset programs (regular expression on the file name)", value = programs$datasets %||% "^ad.*\\.[rR]$"),
          shiny::textInput(ns("pattern_outputs"), "Output programs", value = programs$outputs %||% "^tlf.*\\.[rR]$"),
          shiny::textInput(ns("pattern_helpers"), "Helper programs that the others source (optional)", value = programs$helpers %||% "")
        ),
        save_button(ns)
      )
    })

    # whether each path, as typed, points to a file
    lapply(paths$key, function(key) {
      output[[paste0("found_", key)]] <- shiny::renderUI({
        p <- study$resolve(text(paste0("path_", key)))
        if (is.null(p)) {
          shiny::span(class = "text-muted small", "Not set")
        } else if (file.exists(p)) {
          shiny::span(class = "text-success small", "Found")
        } else {
          shiny::span(class = "text-danger small", "Not found: ", p)
        }
      })
    })

    shiny::observeEvent(input$save, {
      values <- stats::setNames(lapply(paths$key, function(k) text(paste0("path_", k))), paths$key)
      programs <- list(
        datasets = text("pattern_datasets"), outputs = text("pattern_outputs"), helpers = text("pattern_helpers")
      )
      invalid <- function(p) nzchar(p) && inherits(try(suppressWarnings(grepl(p, "")), silent = TRUE), "try-error")
      bad <- Filter(invalid, programs)
      if (length(bad)) {
        shiny::showNotification(paste("Not a valid regular expression:", bad[[1]]), type = "error")
        return()
      }
      study$save(list(paths = values, programs = programs), "Paths")
    })
  })
}
