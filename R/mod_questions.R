# Questions: the ten checked questions, one at a time. Each shows the answer
# the study files suggest and its evidence (adrg_checks()), and the answer to
# write under `answers:` in adrg.yml. A queue lists them all with their state.
# Answers are kept as drafts until Save.

mod_questions_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_questions_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ids <- check_questions()$id

    checks <- shiny::reactive({
      existing <- study$existing
      safely(adrg_checks(
        existing("define"), existing("adam"), existing("sdtm"), study$cfg$answers() %||% list(),
        existing("programs"), study$files()$programs
      ), {
        q <- check_questions()
        q$answer <- q$evidence <- q$confirmed <- NA_character_
        q
      })
    })

    # the answers in adrg.yml, and the drafts being edited
    saved <- shiny::reactive({
      answers <- study$cfg$answers() %||% list()
      stats::setNames(lapply(ids, function(id) as.character(answers[[id]] %||% "")), ids)
    })
    drafts <- shiny::reactiveVal(shiny::isolate(saved()))
    version <- shiny::reactiveVal(0)
    shiny::observe(drafts(saved()))
    unsaved <- shiny::reactive({
      d <- drafts()
      shiny::req(d)
      ids[vapply(ids, function(id) !identical(trimws(d[[id]]), trimws(saved()[[id]])), logical(1))]
    })

    # the state of a question: answered, to confirm, or open
    state <- function(i, q, answer) {
      if (nzchar(trimws(answer)) && !grepl("To confirm", answer, fixed = TRUE)) {
        "Answered"
      } else if (nzchar(trimws(answer)) || !is.na(q$answer[i])) {
        "To confirm"
      } else {
        "Open"
      }
    }
    first_open <- function() {
      q <- checks()
      open <- which(vapply(seq_along(ids), function(i) state(i, q, saved()[[ids[i]]]) != "Answered", logical(1)))
      if (length(open)) open[1] else 1L
    }
    current <- shiny::reactiveVal(NULL)
    shiny::observe({
      if (is.null(current())) current(shiny::isolate(first_open()))
    })
    # opened from an action: show that question
    shiny::observe({
      focus <- study$focus()
      if (!is.null(focus) && focus %in% ids) {
        current(match(focus, ids))
      }
    })

    set_draft <- function(id, value) {
      d <- drafts()
      d[[id]] <- value
      drafts(d)
    }
    shiny::observeEvent(input$answer, {
      shiny::req(current())
      set_draft(ids[current()], input$answer)
    })
    next_question <- function() {
      q <- checks()
      d <- drafts()
      order <- c(seq_along(ids)[-seq_len(current())], seq_len(current()))
      open <- order[vapply(order, function(i) state(i, q, d[[ids[i]]]) != "Answered", logical(1))]
      open <- setdiff(open, current())
      current(if (length(open)) open[1] else current())
    }

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      shiny::tagList(
        shiny::uiOutput(ns("header")),
        bslib::layout_columns(
          col_widths = c(8, 4),
          shiny::uiOutput(ns("question")),
          shiny::uiOutput(ns("queue"))
        )
      )
    })

    output$header <- shiny::renderUI({
      n <- length(unsaved())
      shiny::div(
        class = "d-flex flex-wrap align-items-center gap-2 mb-3",
        shiny::h2(class = "m-0 me-auto", "Questions"),
        if (n) shiny::span(class = "fw-semibold", style = "color: #8A4A00", sprintf(ngettext(n, "%d unsaved answer", "%d unsaved answers"), n)),
        if (n) shiny::actionButton(ns("discard"), "Discard", class = "btn-sm"),
        shiny::actionButton(ns("save"), "Save", class = if (n) "btn-primary" else "btn-secondary", disabled = if (!n) NA)
      )
    })

    output$question <- shiny::renderUI({
      version()
      i <- current()
      q <- checks()
      shiny::req(i)
      id <- ids[i]
      suggestion <- if (!is.na(q$answer[i])) {
        shiny::div(
          class = "rounded-3 p-3 mb-3", style = "background: #FDF6EC; border: 1px solid #F1DDBF",
          shiny::div(class = "small fw-semibold", style = "color: #8A4A00", "Suggested from the study files"),
          shiny::div(class = "fs-4 fw-bold", q$answer[i]),
          if (!is.na(q$evidence[i])) shiny::div(q$evidence[i])
        )
      } else {
        shiny::div(
          class = "rounded-3 p-3 mb-3 bg-light",
          shiny::div(class = "fw-semibold", "No suggested answer from the study's files."),
          if (!is.na(q$evidence[i])) shiny::div(class = "small", "Evidence: ", q$evidence[i])
        )
      }
      bslib::card(
        bslib::card_header(sprintf("Section %s \u00b7 %d of %d", q$section[i], i, length(ids))),
        shiny::h3(class = "fs-5", q$question[i]),
        suggestion,
        shiny::textAreaInput(
          ns("answer"), "Answer as it will appear in the ADRG",
          shiny::isolate(drafts()[[id]]),
          width = "100%", rows = 4,
          placeholder = "Empty: the ADRG shows the suggestion, marked to confirm."
        ),
        shiny::div(
          class = "d-flex flex-wrap gap-2",
          if (!is.na(q$answer[i])) shiny::actionButton(ns("accept"), "Accept and next", class = "btn-primary"),
          shiny::actionButton(ns("keep"), "Keep my edit and next"),
          shiny::actionButton(ns("skip"), "Skip for now", class = "btn-link")
        )
      )
    })

    output$queue <- shiny::renderUI({
      q <- checks()
      d <- drafts()
      shiny::req(d, current())
      items <- lapply(seq_along(ids), function(i) {
        st <- state(i, q, d[[ids[i]]])
        changed <- ids[i] %in% unsaved()
        shiny::tags$button(
          type = "button",
          class = paste("list-group-item list-group-item-action", if (i == current()) "active"),
          `aria-current` = if (i == current()) "true",
          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("open"), i),
          shiny::div(class = "small fw-semibold", sprintf("%s \u00b7 %s%s", q$section[i], st, if (changed) " \u00b7 unsaved" else "")),
          shiny::div(q$question[i])
        )
      })
      bslib::card(
        bslib::card_header("All questions"),
        shiny::div(class = "list-group list-group-flush", items)
      )
    })

    shiny::observeEvent(input$open, current(input$open))
    shiny::observeEvent(input$accept, {
      i <- current()
      q <- checks()
      text <- paste0(q$answer[i], ". ", q$evidence[i] %|NA|% "")
      set_draft(ids[i], text)
      next_question()
      # when no other question opens, show the accepted text here; sent
      # otherwise, it would reach the next question's box
      if (identical(current(), i)) {
        shiny::updateTextAreaInput(session, "answer", value = text)
      }
    })
    shiny::observeEvent(input$keep, next_question())
    shiny::observeEvent(input$skip, {
      i <- current()
      current(if (i < length(ids)) i + 1L else 1L)
    })
    shiny::observeEvent(input$discard, {
      restored <- saved()
      drafts(restored)
      version(version() + 1)
      i <- current()
      if (!is.null(i) && i >= 1L && i <= length(ids)) {
        shiny::updateTextAreaInput(session, "answer", value = restored[[ids[i]]])
      }
    })

    shiny::observeEvent(input$save, {
      answers <- study$raw()$answers %||% list()
      for (id in ids) {
        answers[[id]] <- trimws(drafts()[[id]])
      }
      study$save(list(answers = answers), "Answers")
    })
  })
}
