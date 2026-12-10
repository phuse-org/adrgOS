#' Complete an ADRG in the browser
#'
#' Opens an app for the study settings of an ADRG written from the Quarto
#' template. It shows the completion status of the document, and has a form
#' for each part of `adrg.yml`: the paths to the study's files, what each
#' dataset is used for, the answers to the checked questions, the estimands,
#' the protocol, the output programs and packages, conformance, and the other
#' details. Each form is saved to `adrg.yml`, keeping its comments, and the
#' status is updated. The ADRG can then be rendered as a draft or as the final
#' document.
#'
#' The narrative text is written in `adrg.qmd`, outside the app. The status
#' lists the sections whose text is still to do.
#'
#' Two forms can look up details that the study's files do not record: the
#' protocol, on ClinicalTrials.gov ([adrg_trial()]), and the package titles at
#' the locked versions, on CRAN ([adrg_cran_titles()]). Only the NCT number,
#' and the package names and versions, are sent.
#'
#' The app needs the shiny and bslib packages. Rendering needs Quarto and the
#' adrgOS package installed.
#'
#' @param path Folder of the study's ADRG: the folder that holds, or will hold,
#'   `adrg.qmd` and `adrg.yml`. A folder without them can be started from the
#'   template in the app.
#' @param launch.browser Whether to open the app in the browser.
#' @param ... Passed to [shiny::runApp()], for example `port`.
#'
#' @return Called for its side effect: it runs until the app is closed.
#' @export
#' @examples
#' \dontrun{
#' adrg_app("my-study/adrg")
#' }
adrg_app <- function(path = ".", launch.browser = TRUE, ...) {
  needs_packages(c("shiny", "bslib"), "The app")
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  shiny::runApp(
    shiny::shinyApp(app_ui(path), app_server(path)),
    launch.browser = launch.browser, ...
  )
}

needs_packages <- function(packages, what) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop(
      what, " needs the package", if (length(missing) > 1) "s", " ", paste(missing, collapse = ", "),
      ". Install with install.packages(", deparse(missing), ").",
      call. = FALSE
    )
  }
}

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

app_standards <- function() {
  c(
    sdtm = "SDTM", sdtm_ct = "SDTM controlled terminology", adam = "ADaM",
    adam_ct = "ADaM controlled terminology", define = "Define-XML",
    taug = "Therapeutic area user guide", medications = "Medications dictionary",
    medical_events = "Medical events dictionary", other = "Other"
  )
}

app_ui <- function(path) {
  bslib::page_navbar(
    title = "adrgOS",
    id = "page",
    # forms are long: let pages scroll instead of fitting cards to the window
    fillable = FALSE,
    theme = bslib::bs_theme(version = 5, preset = "shiny"),
    header = shiny::tags$style(".card .btn { align-self: flex-start; }"),
    sidebar = bslib::sidebar(
      width = 320,
      shiny::textInput("folder", "Study ADRG folder", value = path),
      shiny::actionButton("open", "Open folder", class = "btn-sm"),
      shiny::uiOutput("study_info")
    ),
    bslib::nav_panel("Status", shiny::uiOutput("status_panel")),
    bslib::nav_panel("Study files", shiny::uiOutput("files_panel")),
    bslib::nav_panel("Datasets", shiny::uiOutput("datasets_panel")),
    bslib::nav_panel("Questions", shiny::uiOutput("questions_panel")),
    bslib::nav_panel("Estimands", shiny::uiOutput("estimands_panel")),
    bslib::nav_panel("Protocol", shiny::uiOutput("protocol_panel")),
    bslib::nav_panel("Programs", shiny::uiOutput("programs_panel")),
    bslib::nav_panel("Conformance", shiny::uiOutput("conformance_panel")),
    bslib::nav_panel("Other details", shiny::uiOutput("other_panel")),
    bslib::nav_panel("Render", shiny::uiOutput("render_panel"))
  )
}

app_server <- function(path) {
  function(input, output, session) {
    dir <- shiny::reactiveVal(path)
    saved <- shiny::reactiveVal(0)
    yml <- shiny::reactive(file.path(dir(), "adrg.yml"))
    qmd <- shiny::reactive(file.path(dir(), "adrg.qmd"))
    has_study <- shiny::reactive({
      saved()
      file.exists(qmd())
    })
    # adrg.yml as written, with paths as the author gave them
    raw <- shiny::reactive({
      saved()
      if (file.exists(yml())) yaml::read_yaml(yml()) %||% list() else list()
    })
    # adrg.yml as the template reads it, with paths resolved
    study <- shiny::reactive({
      saved()
      safely(adrg_config(yml()), list(paths = list()))
    })
    # A form is drawn again only when its part of adrg.yml changes, so that
    # saving one form does not reset what is typed in another. A reactiveVal
    # does not invalidate when it is set to an identical value.
    mirror <- function(r) {
      value <- shiny::reactiveVal(NULL)
      shiny::observe(value(r()))
      value
    }
    study_exists <- mirror(has_study)
    keys <- c(
      "paths", "programs", "datasets", "answers", "estimands", "protocol", "outputs",
      "packages", "conformance", "issues", "standards", "environment", "draft"
    )
    cfg <- lapply(stats::setNames(keys, keys), function(key) mirror(shiny::reactive(raw()[[key]])))
    files_in_use <- mirror(shiny::reactive(list(paths = study()$paths, programs = study()$programs)))
    resolve <- function(p) {
      if (is.null(p) || !nzchar(p)) {
        return(NULL)
      }
      if (grepl("^(/|~|[A-Za-z]:)", p)) path.expand(p) else file.path(dir(), p)
    }
    existing <- function(key) {
      p <- files_in_use()$paths[[key]]
      if (!is.null(p) && file.exists(p)) p else NULL
    }
    text <- function(id) {
      x <- input[[id]]
      if (is.null(x)) "" else trimws(paste(x, collapse = "\n"))
    }
    save <- function(values, what) {
      adrg_update_config(values, yml())
      saved(saved() + 1)
      shiny::showNotification(paste(what, "saved to adrg.yml."), type = "message")
    }
    needs_study <- function() {
      if (!isTRUE(study_exists())) {
        return(bslib::card(bslib::card_body(
          "No ADRG in this folder yet. Open the folder of a study's ADRG, or start one from the template in the sidebar."
        )))
      }
      NULL
    }

    # Study folder ------------------------------------------------------------

    shiny::observeEvent(input$open, {
      folder <- path.expand(trimws(input$folder))
      if (!dir.exists(folder)) {
        shiny::showNotification(paste("Folder not found:", folder), type = "error")
        return()
      }
      dir(normalizePath(folder, winslash = "/"))
      saved(saved() + 1)
    })
    shiny::observeEvent(input$create, {
      safely({
        use_adrg_template(dir())
        saved(saved() + 1)
        shiny::showNotification("Template copied: adrg.qmd, adrg.yml and reference.docx.", type = "message")
      })
    })

    status <- shiny::reactive({
      if (!has_study()) {
        return(NULL)
      }
      safely(suppressWarnings(adrg_status(qmd(), yml())))
    })

    output$study_info <- shiny::renderUI({
      if (!has_study()) {
        return(shiny::tagList(
          shiny::hr(),
          shiny::p("This folder has no adrg.qmd."),
          shiny::actionButton("create", "Start the ADRG here from the template", class = "btn-primary btn-sm")
        ))
      }
      s <- status()
      if (is.null(s)) {
        return(NULL)
      }
      count <- function(x) sum(s$Status == x)
      badge <- function(label, x, class) {
        shiny::div(
          class = "d-flex justify-content-between align-items-center mb-1",
          shiny::span(label), shiny::span(class = paste("badge rounded-pill", class), count(x))
        )
      }
      shiny::tagList(
        shiny::hr(),
        shiny::strong("Completion"),
        badge("Done", "Done", "text-bg-success"),
        badge("To confirm", "To confirm", "text-bg-warning"),
        badge("To do", "To do", "text-bg-secondary"),
        shiny::helpText("The narrative is written in adrg.qmd. Save a form, or edit adrg.qmd and press Refresh, to update the status."),
        shiny::actionButton("refresh", "Refresh", class = "btn-sm")
      )
    })
    shiny::observeEvent(input$refresh, saved(saved() + 1))

    # Status --------------------------------------------------------------------

    output$status_panel <- shiny::renderUI({
      needs_study() %||% bslib::card(
        bslib::card_header("Completion status"),
        shiny::radioButtons("status_show", NULL, c("Open items" = "open", "All items" = "all"), inline = TRUE),
        shiny::tableOutput("status_table")
      )
    })
    output$status_table <- shiny::renderTable({
      s <- status()
      shiny::req(s)
      s <- as.data.frame(s)
      if (identical(input$status_show, "open")) {
        s <- s[s$Status != "Done", , drop = FALSE]
      }
      s
    })

    # Study files ---------------------------------------------------------------

    output$files_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      paths <- app_paths()
      current <- cfg$paths() %||% list()
      programs <- cfg$programs() %||% list()
      fields <- lapply(seq_len(nrow(paths)), function(i) {
        key <- paths$key[i]
        shiny::div(
          shiny::textInput(paste0("path_", key), paths$label[i], value = current[[key]] %||% "", width = "100%"),
          shiny::uiOutput(paste0("found_", key), inline = TRUE),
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
          shiny::textInput("pattern_datasets", "Dataset programs (regular expression on the file name)", value = programs$datasets %||% "^ad.*\\.[rR]$"),
          shiny::textInput("pattern_outputs", "Output programs", value = programs$outputs %||% "^tlf.*\\.[rR]$"),
          shiny::textInput("pattern_helpers", "Helper programs that the others source (optional)", value = programs$helpers %||% "")
        ),
        shiny::actionButton("save_files", "Save", class = "btn-primary")
      )
    })
    for (key in app_paths()$key) {
      local({
        key <- key
        output[[paste0("found_", key)]] <- shiny::renderUI({
          p <- resolve(text(paste0("path_", key)))
          if (is.null(p)) {
            shiny::span(class = "text-muted small", "Not set")
          } else if (file.exists(p)) {
            shiny::span(class = "text-success small", "Found")
          } else {
            shiny::span(class = "text-danger small", "Not found: ", p)
          }
        })
      })
    }
    shiny::observeEvent(input$save_files, {
      paths <- stats::setNames(lapply(app_paths()$key, function(k) text(paste0("path_", k))), app_paths()$key)
      programs <- list(
        datasets = text("pattern_datasets"), outputs = text("pattern_outputs"), helpers = text("pattern_helpers")
      )
      bad <- Filter(function(p) nzchar(p) && inherits(try(suppressWarnings(grepl(p, "")), silent = TRUE), "try-error"), programs)
      if (length(bad)) {
        shiny::showNotification(paste("Not a valid regular expression:", bad[[1]]), type = "error")
        return()
      }
      save(list(paths = paths, programs = programs), "Paths")
    })

    # Datasets ------------------------------------------------------------------

    analysis <- shiny::reactive({
      define <- existing("define")
      if (is.null(define)) {
        return(NULL)
      }
      safely(analysis_datasets(read_define(define)$datasets))
    })
    output$datasets_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      meta <- analysis()
      if (is.null(meta) || !nrow(meta)) {
        return(bslib::card(bslib::card_body("Set the ADaM define.xml under Study files to list the analysis datasets.")))
      }
      current <- cfg$datasets() %||% list()
      purposes <- c("", "E", "S", "I", "E/S", "E/I", "S/I", "E/S/I")
      cards <- lapply(seq_len(nrow(meta)), function(i) {
        name <- meta$name[i]
        entry <- current[[name]] %||% list()
        baseline <- entry$baseline %||% (name == "ADSL")
        bslib::card(
          bslib::card_header(paste(name, "-", meta$label[i])),
          bslib::layout_columns(
            col_widths = c(4, 8),
            shiny::selectizeInput(
              paste0("ds_purpose_", i), "Efficacy (E) / Safety (S) / Immunogenicity (I)",
              choices = unique(c(purposes, entry$purpose %||% "")), selected = entry$purpose %||% "",
              options = list(create = TRUE)
            ),
            shiny::div(
              shiny::checkboxInput(paste0("ds_baseline_", i), "Baseline or other participant characteristics", isTRUE(baseline)),
              shiny::checkboxInput(paste0("ds_primary_", i), "Primary objective", isTRUE(entry$primary)),
              shiny::checkboxInput(paste0("ds_other_", i), "Other", isTRUE(entry$other))
            )
          ),
          shiny::textAreaInput(paste0("ds_description_", i), "Description (the section on this dataset under 5.2)", entry$description %||% "", width = "100%", rows = 3),
          shiny::textAreaInput(paste0("ds_imputation_", i), "Date imputation, if applicable", entry$date_imputation %||% "", width = "100%", rows = 2)
        )
      })
      shiny::tagList(
        shiny::helpText("Names, labels and classes come from the define.xml."),
        cards,
        shiny::actionButton("save_datasets", "Save", class = "btn-primary")
      )
    })
    shiny::observeEvent(input$save_datasets, {
      meta <- analysis()
      shiny::req(meta)
      datasets <- raw()$datasets %||% list()
      for (i in seq_len(nrow(meta))) {
        name <- meta$name[i]
        entry <- datasets[[name]] %||% list()
        entry$purpose <- text(paste0("ds_purpose_", i))
        for (flag in c("baseline", "primary", "other")) {
          on <- isTRUE(input[[paste0("ds_", flag, "_", i)]])
          # ADSL is marked as baseline unless the file says otherwise
          entry[[flag]] <- if (on) TRUE else if (flag == "baseline" && name == "ADSL") FALSE else NULL
        }
        entry$description <- text(paste0("ds_description_", i))
        entry$date_imputation <- text(paste0("ds_imputation_", i))
        datasets[[name]] <- entry
      }
      save(list(datasets = datasets), "Datasets")
    })

    # Questions -----------------------------------------------------------------

    checks <- shiny::reactive({
      safely(adrg_checks(
        existing("define"), existing("adam"), existing("sdtm"), cfg$answers() %||% list(),
        existing("programs"), files_in_use()$programs
      ), {
        q <- check_questions()
        q$answer <- q$evidence <- q$confirmed <- NA_character_
        q
      })
    })
    output$questions_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      q <- checks()
      answers <- cfg$answers() %||% list()
      cards <- lapply(seq_len(nrow(q)), function(i) {
        id <- q$id[i]
        suggestion <- if (!is.na(q$answer[i])) {
          shiny::p(shiny::strong("Suggested answer: "), q$answer[i])
        } else {
          shiny::p(class = "text-muted", "No suggested answer from the study's files.")
        }
        evidence <- if (!is.na(q$evidence[i])) shiny::p(class = "small", q$evidence[i])
        bslib::card(
          bslib::card_header(paste(q$section[i], "-", q$question[i])),
          suggestion,
          evidence,
          shiny::textAreaInput(
            paste0("answer_", id), "Confirmed answer, as it will appear in the ADRG",
            as.character(answers[[id]] %||% ""),
            width = "100%", rows = 3,
            placeholder = "Empty: the ADRG shows the suggested answer, marked to confirm."
          ),
          if (!is.na(q$answer[i])) shiny::actionButton(paste0("use_", id), "Start from the suggestion", class = "btn-sm")
        )
      })
      shiny::tagList(cards, shiny::actionButton("save_answers", "Save", class = "btn-primary"))
    })
    for (id in check_questions()$id) {
      local({
        id <- id
        shiny::observeEvent(input[[paste0("use_", id)]], {
          q <- checks()
          row <- q[q$id == id, ]
          shiny::updateTextAreaInput(session, paste0("answer_", id), value = paste0(row$answer, ". ", row$evidence %|NA|% ""))
        })
      })
    }
    shiny::observeEvent(input$save_answers, {
      answers <- raw()$answers %||% list()
      for (id in check_questions()$id) {
        answers[[id]] <- text(paste0("answer_", id))
      }
      save(list(answers = answers), "Answers")
    })

    # Estimands -----------------------------------------------------------------

    estimand_rows <- shiny::reactiveVal(1)
    saved_estimands <- shiny::reactive({
      e <- cfg$estimands()
      if (!is.list(e)) {
        return(list())
      }
      if (!is.null(names(e))) {
        e <- Map(function(entry, id) c(list(id = id), entry), e, names(e))
      }
      unname(e)
    })
    shiny::observe(estimand_rows(max(1, length(saved_estimands()))))
    shiny::observeEvent(input$add_estimand, estimand_rows(estimand_rows() + 1))
    shiny::observeEvent(input$remove_estimand, estimand_rows(max(1, estimand_rows() - 1)))
    output$estimands_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      saved_e <- saved_estimands()
      rows <- lapply(seq_len(estimand_rows()), function(i) {
        entry <- saved_e[[i]] %||% list()
        value <- function(field) {
          shiny::isolate(input[[paste0("est_", field, "_", i)]]) %||% paste(unlist(entry[[field]] %||% ""), collapse = "\n\n")
        }
        bslib::card(
          bslib::layout_columns(
            col_widths = c(3, 9),
            shiny::textInput(paste0("est_id_", i), "ID", value("id")),
            shiny::textInput(paste0("est_descriptor_", i), "Descriptor", value("descriptor"), width = "100%")
          ),
          shiny::textAreaInput(paste0("est_description_", i), "Description", value("description"), width = "100%", rows = 3)
        )
      })
      shiny::tagList(
        shiny::helpText("The estimands and estimators of Section 3.1, from the statistical analysis plan. Separate paragraphs with a blank line."),
        rows,
        shiny::div(
          class = "d-flex gap-2",
          shiny::actionButton("add_estimand", "Add an estimand", class = "btn-sm"),
          shiny::actionButton("remove_estimand", "Remove the last", class = "btn-sm"),
          shiny::actionButton("save_estimands", "Save", class = "btn-primary")
        )
      )
    })
    shiny::observeEvent(input$save_estimands, {
      estimands <- lapply(seq_len(estimand_rows()), function(i) {
        list(
          id = text(paste0("est_id_", i)),
          descriptor = text(paste0("est_descriptor_", i)),
          description = text(paste0("est_description_", i))
        )
      })
      save(list(estimands = estimands), "Estimands")
    })

    # Protocol ------------------------------------------------------------------

    from_files <- shiny::reactive({
      values <- safely(attr(adrg_protocol(existing("define"), existing("sdtm")), "values"))
      values %||% list(number = "", title = "", versions = "")
    })
    trial <- shiny::reactiveVal(NULL)
    output$protocol_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      current <- cfg$protocol() %||% list()
      files <- from_files()
      read_from <- function(x, where) {
        if (nzchar(x)) paste0("Read from the ", where, ": ", x) else paste0("Not in the ", where, ".")
      }
      shiny::tagList(
        bslib::card(
          bslib::card_header("Section 2.1: protocol number and title"),
          shiny::helpText("A value given here replaces the one read from the study's files."),
          shiny::textInput("protocol_number", "Protocol number", current$number %||% "", width = "100%"),
          shiny::helpText(read_from(files$number, "define.xml")),
          shiny::textAreaInput("protocol_title", "Protocol title", current$title %||% "", width = "100%", rows = 2),
          shiny::helpText(read_from(files$title, "TS dataset")),
          shiny::textAreaInput("protocol_versions", "Protocol versions", paste(unlist(current$versions %||% ""), collapse = "; "), width = "100%", rows = 2),
          shiny::actionButton("save_protocol", "Save", class = "btn-primary")
        ),
        bslib::card(
          bslib::card_header("Look up the study on ClinicalTrials.gov"),
          shiny::helpText("Only the NCT number is sent."),
          bslib::layout_columns(
            col_widths = c(6, 6),
            shiny::textInput("nct", NULL, placeholder = "NCT number, such as NCT04368728"),
            shiny::actionButton("fetch_trial", "Look up", class = "btn-sm")
          ),
          shiny::uiOutput("trial_result")
        )
      )
    })
    shiny::observeEvent(input$fetch_trial, {
      trial(NULL)
      trial(safely(adrg_trial(input$nct)))
    })
    output$trial_result <- shiny::renderUI({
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
          shiny::actionButton("use_trial_number", "Use the identifier as protocol number", class = "btn-sm"),
          shiny::actionButton("use_trial_title", "Use the official title", class = "btn-sm")
        ),
        shiny::helpText("Check the identifier against the define.xml, then Save.")
      )
    })
    shiny::observeEvent(input$use_trial_number, shiny::updateTextInput(session, "protocol_number", value = trial()$number))
    shiny::observeEvent(input$use_trial_title, shiny::updateTextAreaInput(session, "protocol_title", value = trial()$title))
    shiny::observeEvent(input$save_protocol, {
      protocol <- raw()$protocol %||% list()
      protocol$number <- text("protocol_number")
      protocol$title <- text("protocol_title")
      protocol$versions <- text("protocol_versions")
      save(list(protocol = protocol), "Protocol")
    })

    # Programs and packages -------------------------------------------------------

    output_programs <- shiny::reactive({
      programs <- existing("programs")
      if (is.null(programs)) {
        return(character())
      }
      basename(program_files(programs, files_in_use()$programs$outputs))
    })
    packages <- shiny::reactive({
      programs <- existing("programs")
      if (is.null(programs)) {
        return(NULL)
      }
      p <- files_in_use()$programs
      pattern <- paste(c(p$datasets, p$outputs, p$helpers), collapse = "|")
      safely(adrg_packages(programs, existing("lockfile"), pattern))
    })
    output$programs_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      if (is.null(existing("programs"))) {
        return(bslib::card(bslib::card_body("Set the programs folder under Study files to list the programs and packages.")))
      }
      outputs <- cfg$outputs() %||% list()
      progs <- output_programs()
      output_rows <- lapply(seq_along(progs), function(i) {
        entry <- outputs[[progs[i]]] %||% list()
        bslib::layout_columns(
          col_widths = c(3, 3, 6),
          shiny::strong(progs[i]),
          shiny::textInput(paste0("out_number_", i), NULL, entry$number %||% "", placeholder = "Output number"),
          shiny::textInput(paste0("out_title_", i), NULL, entry$title %||% "", placeholder = "Title", width = "100%")
        )
      })
      pk <- packages()
      current <- cfg$packages() %||% list()
      package_rows <- lapply(seq_len(if (is.null(pk)) 0 else nrow(pk)), function(i) {
        name <- pk[[1]][i]
        bslib::layout_columns(
          col_widths = c(3, 9),
          shiny::span(shiny::strong(name), " ", pk[[2]][i]),
          shiny::textInput(
            paste0("pkg_desc_", i), NULL, current[[name]]$description %||% "",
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
          if (!is.null(existing("lockfile")) && length(package_rows)) {
            shiny::actionButton("fetch_titles", "Fill empty descriptions from CRAN", class = "btn-sm mb-2")
          },
          package_rows
        ),
        shiny::actionButton("save_programs", "Save", class = "btn-primary")
      )
    })
    shiny::observeEvent(input$fetch_titles, {
      pk <- packages()
      shiny::req(pk)
      titles <- shiny::withProgress(
        message = "Looking up package titles on CRAN",
        safely(adrg_cran_titles(existing("lockfile"), pk[[1]]))
      )
      shiny::req(titles)
      filled <- 0
      for (i in seq_len(nrow(pk))) {
        title <- titles$title[i]
        if (!is.na(title) && !nzchar(text(paste0("pkg_desc_", i)))) {
          shiny::updateTextInput(session, paste0("pkg_desc_", i), value = title)
          filled <- filled + 1
        }
      }
      shiny::showNotification(sprintf("%d descriptions filled from CRAN. Review them, then Save.", filled), type = "message")
    })
    shiny::observeEvent(input$save_programs, {
      outputs <- raw()$outputs %||% list()
      progs <- output_programs()
      for (i in seq_along(progs)) {
        entry <- outputs[[progs[i]]] %||% list()
        entry$number <- text(paste0("out_number_", i))
        entry$title <- text(paste0("out_title_", i))
        outputs[[progs[i]]] <- entry
      }
      values <- list(outputs = outputs)
      pk <- packages()
      if (!is.null(pk)) {
        current <- raw()$packages %||% list()
        for (i in seq_len(nrow(pk))) {
          name <- pk[[1]][i]
          entry <- current[[name]] %||% list()
          entry$description <- text(paste0("pkg_desc_", i))
          current[[name]] <- entry
        }
        values$packages <- current
      }
      save(values, "Programs and packages")
    })

    # Conformance -----------------------------------------------------------------

    issues <- shiny::reactive({
      report <- existing("issues")
      if (is.null(report)) {
        return(NULL)
      }
      safely(adrg_issues(report))
    })
    output$conformance_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      conformance <- cfg$conformance() %||% list()
      field <- function(content, name, label) {
        shiny::textInput(paste0("conf_", content, "_", name), label, conformance[[content]][[name]] %||% "", width = "100%")
      }
      found <- issues()
      explanations <- cfg$issues() %||% list()
      issue_rows <- lapply(seq_len(if (is.null(found)) 0 else nrow(found)), function(i) {
        rule <- found$`Rule ID`[i]
        dataset <- found$Dataset[i]
        bslib::card(
          bslib::card_header(paste0(rule, " (", dataset, ")")),
          shiny::p(class = "small", found$`Diagnostic Message`[i]),
          shiny::textAreaInput(
            paste0("issue_", i), "Explanation",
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
        shiny::actionButton("save_conformance", "Save", class = "btn-primary")
      )
    })
    shiny::observeEvent(input$save_conformance, {
      conformance <- raw()$conformance %||% list()
      for (content in c("datasets", "define")) {
        entry <- conformance[[content]] %||% list()
        for (name in c("software", "rules")) {
          entry[[name]] <- text(paste0("conf_", content, "_", name))
        }
        conformance[[content]] <- entry
      }
      explanations <- raw()$issues %||% list()
      found <- issues()
      for (i in seq_len(if (is.null(found)) 0 else nrow(found))) {
        rule <- found$`Rule ID`[i]
        value <- text(paste0("issue_", i))
        # an explanation given for the rule as a whole stays there
        if (identical(value, as.character(explanations[[rule]] %||% ""))) next
        explanations[[paste(rule, found$Dataset[i], sep = ".")]] <- value
      }
      save(list(conformance = conformance, issues = explanations), "Conformance")
    })

    # Other details ---------------------------------------------------------------

    output$other_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      standards <- cfg$standards() %||% list()
      environment <- cfg$environment() %||% list()
      labels <- app_standards()
      shiny::tagList(
        bslib::card(
          bslib::card_header("Section 1.3: standards and dictionaries"),
          shiny::helpText("Only what the define.xml files do not record, or should be replaced."),
          do.call(bslib::layout_columns, c(
            list(col_widths = 6),
            lapply(names(labels), function(key) {
              shiny::textInput(paste0("std_", key), labels[[key]], standards[[key]] %||% "", width = "100%")
            })
          ))
        ),
        bslib::card(
          bslib::card_header("Section 7: software environment"),
          shiny::helpText("The R version and the package manager are read from the lockfile."),
          shiny::textInput("env_os", "Operating system", environment$os %||% "", width = "100%"),
          shiny::textAreaInput("env_software", "Other software, one per line", paste(unlist(environment$software %||% ""), collapse = "\n"), width = "100%", rows = 3)
        ),
        shiny::actionButton("save_other", "Save", class = "btn-primary")
      )
    })
    shiny::observeEvent(input$save_other, {
      standards <- raw()$standards %||% list()
      for (key in names(app_standards())) {
        standards[[key]] <- text(paste0("std_", key))
      }
      environment <- raw()$environment %||% list()
      environment$os <- text("env_os")
      software <- trimws(strsplit(text("env_software"), "\n", fixed = TRUE)[[1]])
      environment$software <- as.list(software[nzchar(software)])
      save(list(standards = standards, environment = environment), "Details")
    })

    # Render ----------------------------------------------------------------------

    rendered <- shiny::reactiveVal(NULL)
    render_log <- shiny::reactiveVal("")
    output$render_panel <- shiny::renderUI({
      if (!is.null(needs_study())) {
        return(needs_study())
      }
      bslib::card(
        bslib::card_header("Render the ADRG"),
        shiny::radioButtons(
          "render_format", "Format", c("Word" = "docx", "PDF" = "pdf", "HTML" = "html"),
          selected = shiny::isolate(input$render_format) %||% "docx", inline = TRUE
        ),
        shiny::checkboxInput("render_draft", "Draft: start with the completion status and mark the generated content", isTRUE(cfg$draft())),
        shiny::helpText("Rendering runs Quarto in the study folder and needs the adrgOS package installed. The draft setting is saved to adrg.yml."),
        shiny::actionButton("render", "Render", class = "btn-primary"),
        shiny::uiOutput("render_result")
      )
    })
    shiny::observeEvent(input$render, {
      quarto <- safely(find_quarto())
      shiny::req(quarto)
      if (!identical(isTRUE(raw()$draft), isTRUE(input$render_draft))) {
        save(list(draft = isTRUE(input$render_draft)), "Draft setting")
      }
      format <- input$render_format
      target <- file.path(dir(), paste0("adrg.", format))
      before <- if (file.exists(target)) file.mtime(target) else NA
      log <- shiny::withProgress(
        message = "Rendering the ADRG",
        system2(
          quarto, c("render", "adrg.qmd", "--to", if (format == "pdf") "typst" else format),
          stdout = TRUE, stderr = TRUE, env = character()
        ) |> run_in(dir())
      )
      ok <- file.exists(target) && (is.na(before) || file.mtime(target) > before)
      rendered(if (ok) target else NULL)
      render_log(paste(utils::tail(log, 20), collapse = "\n"))
      saved(saved() + 1)
    })
    output$render_result <- shiny::renderUI({
      log <- render_log()
      shiny::req(nzchar(log))
      file <- rendered()
      if (is.null(file)) {
        return(shiny::tagList(
          shiny::p(class = "text-danger mt-3", "Quarto could not render the ADRG."),
          shiny::pre(log)
        ))
      }
      shiny::tagList(
        shiny::p(class = "text-success mt-3", "Written to ", shiny::code(file)),
        shiny::downloadButton("download", "Download")
      )
    })
    output$download <- shiny::downloadHandler(
      filename = function() basename(rendered()),
      content = function(file) file.copy(rendered(), file)
    )
  }
}

# Evaluates `expr`, and shows its error as a notification instead of stopping.
safely <- function(expr, default = NULL) {
  tryCatch(expr, error = function(e) {
    if (!is.null(shiny::getDefaultReactiveDomain())) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
    }
    default
  })
}

`%|NA|%` <- function(x, y) if (length(x) && !is.na(x)) x else y
