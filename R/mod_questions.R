# Questions: the suggested answers of adrg_checks() and the confirmed answers
# under `answers:` in adrg.yml.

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

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      q <- checks()
      answers <- study$cfg$answers() %||% list()
      cards <- lapply(seq_len(nrow(q)), function(i) {
        id <- q$id[i]
        suggestion <- if (!is.na(q$answer[i])) {
          shiny::p(shiny::strong("Suggested answer: "), q$answer[i])
        } else {
          shiny::p(class = "text-muted", "No suggested answer from the study's files.")
        }
        bslib::card(
          bslib::card_header(paste(q$section[i], "-", q$question[i])),
          suggestion,
          if (!is.na(q$evidence[i])) shiny::p(class = "small", q$evidence[i]),
          shiny::textAreaInput(
            ns(paste0("answer_", id)), "Confirmed answer, as it will appear in the ADRG",
            as.character(answers[[id]] %||% ""),
            width = "100%", rows = 3,
            placeholder = "Empty: the ADRG shows the suggested answer, marked to confirm."
          ),
          if (!is.na(q$answer[i])) {
            shiny::actionButton(ns(paste0("use_", id)), "Start from the suggestion", class = "btn-sm")
          }
        )
      })
      shiny::tagList(cards, save_button(ns))
    })

    # "Start from the suggestion" copies the suggestion and its evidence
    lapply(ids, function(id) {
      shiny::observeEvent(input[[paste0("use_", id)]], {
        row <- checks()[checks()$id == id, ]
        shiny::updateTextAreaInput(session, paste0("answer_", id), value = paste0(row$answer, ". ", row$evidence %|NA|% ""))
      })
    })

    shiny::observeEvent(input$save, {
      answers <- study$raw()$answers %||% list()
      for (id in ids) {
        answers[[id]] <- input_text(input, paste0("answer_", id))
      }
      study$save(list(answers = answers), "Answers")
    })
  })
}
