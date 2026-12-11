# Datasets: what each analysis dataset in the define.xml is used for, under
# `datasets:` in adrg.yml (Section 5.2). One row per dataset; the description
# and date imputation, which are long, are written in a side panel.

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

    form <- form_state(input, study, "datasets", function() {
      meta <- datasets()
      values <- study$raw()$datasets %||% list()
      for (i in seq_len(if (is.null(meta)) 0 else nrow(meta))) {
        name <- meta$name[i]
        entry <- values[[name]] %||% list()
        entry$purpose <- text(paste0("purpose_", i))
        for (flag in c("baseline", "primary", "other")) {
          on <- isTRUE(input[[paste0(flag, "_", i)]])
          entry[[flag]] <- if (flag == "baseline" && name == "ADSL") {
            # ADSL is marked as baseline unless the file says otherwise
            if (on) {
              if (isFALSE(entry$baseline)) TRUE else entry$baseline
            } else {
              FALSE
            }
          } else if (on) {
            TRUE
          }
        }
        entry$description <- text(paste0("description_", i))
        entry$date_imputation <- text(paste0("imputation_", i))
        values[[name]] <- entry
      }
      list(datasets = values)
    })

    output$panel <- shiny::renderUI({
      form$version()
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      meta <- datasets()
      if (is.null(meta) || !nrow(meta)) {
        return(needs_file_card("Set the ADaM define.xml under Study files to list the analysis datasets."))
      }
      current <- study$cfg$datasets() %||% list()
      entry <- function(i) current[[meta$name[i]]] %||% list()
      check <- function(id, label, value) {
        shiny::tags$td(
          class = "text-center",
          shiny::tags$input(
            type = "checkbox", id = ns(id), class = "form-check-input", `aria-label` = label,
            checked = if (isTRUE(value)) NA
          )
        )
      }
      rows <- lapply(seq_len(nrow(meta)), function(i) {
        e <- entry(i)
        name <- meta$name[i]
        written <- nzchar(trimws(e$description %||% ""))
        shiny::tags$tr(
          shiny::tags$td(shiny::strong(name), shiny::div(class = "small text-muted", meta$label[i])),
          shiny::tags$td(dataset_class(meta$class[i])),
          shiny::tags$td(
            style = "min-width: 150px",
            shiny::selectizeInput(
              ns(paste0("purpose_", i)), NULL,
              choices = unique(c(purposes, e$purpose %||% "")), selected = e$purpose %||% "",
              options = list(create = TRUE, placeholder = "Choose"), width = "100%"
            )
          ),
          check(paste0("baseline_", i), paste(name, "baseline or other participant characteristics"), e$baseline %||% (name == "ADSL")),
          check(paste0("primary_", i), paste(name, "primary objective"), e$primary),
          check(paste0("other_", i), paste(name, "other"), e$other),
          shiny::tags$td(
            shiny::tags$button(
              type = "button",
              class = paste("btn btn-sm", if (written) "btn-outline-success" else "btn-outline-warning"),
              onclick = sprintf("Shiny.setInputValue('%s', %d)", ns("selected"), i),
              if (written) "Written \u00b7 edit" else "Missing \u00b7 write"
            )
          )
        )
      })
      # one panel per dataset, shown when its row is chosen, so that what is
      # typed in one is kept while another is open
      panels <- lapply(seq_len(nrow(meta)), function(i) {
        e <- entry(i)
        shiny::conditionalPanel(
          condition = sprintf("(input.selected || 1) == %d", i), ns = ns,
          shiny::h3(class = "fs-6", paste(meta$name[i], "\u00b7", meta$label[i])),
          shiny::textAreaInput(
            ns(paste0("description_", i)), "Description (the section on this dataset under 5.2)",
            e$description %||% "", width = "100%", rows = 7,
            placeholder = "What the dataset contains and how it is used. Its structure and key variables are added from the define.xml."
          ),
          shiny::textAreaInput(
            ns(paste0("imputation_", i)), "Date imputation, if applicable",
            e$date_imputation %||% "", width = "100%", rows = 3,
            placeholder = "Describe rules for partial dates, or write 'Not applicable'."
          )
        )
      })
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::layout_columns(
          col_widths = c(8, 4),
          bslib::card(
            shiny::div(
              class = "table-responsive",
              shiny::tags$table(
                class = "table align-middle mb-0",
                shiny::tags$thead(shiny::tags$tr(
                  shiny::tags$th("Dataset"), shiny::tags$th("Class"), shiny::tags$th("Used for"),
                  shiny::tags$th(class = "text-center", "Baseline"), shiny::tags$th(class = "text-center", "Primary"),
                  shiny::tags$th(class = "text-center", "Other"), shiny::tags$th("Description")
                )),
                shiny::tags$tbody(rows)
              )
            )
          ),
          bslib::card(panels)
        )
      )
    })

    output$header <- shiny::renderUI({
      values <- form$values()$datasets %||% study$cfg$datasets() %||% list()
      meta <- datasets()
      missing <- c(
        if (!is.null(meta)) {
          no_text <- meta$name[!vapply(meta$name, function(n) nzchar(trimws(values[[n]]$description %||% "")), logical(1))]
          if (length(no_text)) paste("the description of", paste(no_text, collapse = ", "))
        },
        if (!is.null(meta)) {
          no_imp <- meta$name[!vapply(meta$name, function(n) nzchar(trimws(values[[n]]$date_imputation %||% "")), logical(1))]
          if (length(no_imp)) paste("date imputation rules for", paste(no_imp, collapse = ", "))
        },
        if (!is.null(meta)) {
          no_use <- meta$name[!vapply(meta$name, function(n) nzchar(values[[n]]$purpose %||% ""), logical(1))]
          if (length(no_use)) paste("what", paste(no_use, collapse = ", "), if (length(no_use) == 1) "is used for" else "are used for")
        }
      )
      form_header(
        ns, "Analysis datasets",
        if (length(missing)) paste0("Still to fill in: ", paste(missing, collapse = "; "), ".") else "Everything here is filled in.",
        form$unsaved()
      )
    })

    shiny::observeEvent(input$save, {
      shiny::req(datasets())
      study$save(form$values(), "Datasets")
    })
  })
}
