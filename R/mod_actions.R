# Actions: the home screen. The open items of the ADRG as actions, grouped by
# kind (see adrg_actions()), each opening the form that closes it. A filter
# shows one kind, and the hand-over turns the list into a checklist to share.

# How each kind of action is shown.
action_styles <- function() {
  data.frame(
    kind = c(action_kinds(), "Render"),
    noun = c("to connect", "to check", "to confirm", "to fill in", "to write", "to render"),
    help = c(
      "Point the app at a study file.",
      "Read from the files: correct it if needed.",
      "The files suggest an answer: accept it or change it.",
      "Facts that no file records.",
      "Narrative in adrg.qmd, outside the app.",
      "Produce the document."
    ),
    verb = c("Connect", "Check", "Confirm", "Fill in", "Open in RStudio", "Render"),
    fg = c("#2E3138", "#1F4FB8", "#8A4A00", "#1E5C3C", "#5B3391", "#2E3138"),
    bg = c("#ECECE6", "#E8EEFB", "#FDF1E3", "#E6F3EC", "#F1EAFA", "#ECECE6"),
    stringsAsFactors = FALSE
  )
}

# The screen that closes an action.
action_screen <- function(kind, setting) {
  if (kind %in% c("Connect", "Check")) {
    return("files")
  }
  switch(setting %|NA|% "",
    answers = "questions",
    datasets = "datasets",
    estimands = "estimands",
    protocol = "protocol",
    conformance = ,
    issues = "conformance",
    outputs = ,
    packages = "programs",
    standards = ,
    environment = "details",
    "status"
  )
}

# The detail of an action as the app shows it. The button does what the
# detail says to do in adrg.yml, so those instructions are left out, and files
# are named as on the Study files screen.
app_detail <- function(detail) {
  vapply(detail, function(d) {
    paths <- app_paths()
    if (grepl("^Set paths\\.", d)) {
      keys <- regmatches(d, gregexpr("(?<=paths\\.)[a-z_]+", d, perl = TRUE))[[1]]
      return(paste0("Needs: ", paste(paths$label[match(keys, paths$key)], collapse = ", "), "."))
    }
    if (grepl("^Set the paths in adrg.yml for a suggestion", d)) {
      return("Connect the study files for a suggestion, or answer it directly.")
    }
    if (grepl("^List the estimands", d)) {
      return("No estimands listed. List them, or replace the table with text if none are defined.")
    }
    d <- sub("\\s*Set paths\\..*$", "", d)
    d <- sub("; (complete them|give `[a-z_]+:` for each) under `[a-z_]+:` in adrg\\.yml\\.$", ".", d)
    d <- sub("\\s*(Confirm|Answer) under answers\\.[a-z_]+ in adrg\\.yml\\.$", "", d)
    d
  }, character(1), USE.NAMES = FALSE)
}

# Opens a file at a line in RStudio, or says where to find it.
open_in_editor <- function(file, line) {
  line <- line %|NA|% 1L
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::navigateToFile(file, line = line)
  } else {
    shiny::showNotification(sprintf("Edit %s at line %d.", file, line), type = "message", duration = 15)
  }
}

mod_actions_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "panel"))
}

mod_actions_server <- function(id, study) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    styles <- action_styles()
    style_of <- function(kind) styles[styles$kind == kind, ]
    handover <- shiny::reactiveVal(FALSE)

    actions <- shiny::reactive({
      a <- study$actions()
      if (is.null(a)) {
        return(NULL)
      }
      a <- as.data.frame(a)
      a$kind <- as.character(a$kind)
      # rendering is always open: it is how a draft is reviewed
      render <- data.frame(
        kind = "Render", section = "Draft", title = "Render a draft for review",
        detail = "Starts with the completion status and marks what adrgOS generated.",
        status = "To do", setting = NA_character_, question = NA_character_, line = NA_integer_,
        stringsAsFactors = FALSE
      )
      rbind(a, render)
    })
    filter <- shiny::reactive(input$filter %||% "all")
    shown <- shiny::reactive({
      a <- actions()
      shiny::req(a)
      if (filter() == "all") a else a[a$kind == filter(), , drop = FALSE]
    })

    checklist <- shiny::reactive({
      a <- shown()
      a <- a[a$kind != "Render", , drop = FALSE]
      a$kind <- factor(a$kind, levels = action_kinds())
      class(a) <- c("adrg_actions", "data.frame")
      c(sprintf("ADRG: open actions (%s)", basename(study$dir())), "", format(a))
    })

    output$panel <- shiny::renderUI({
      if (!isTRUE(study$exists())) {
        return(no_study_card())
      }
      a <- actions()
      shiny::req(a)
      status <- study$status()
      open <- sum(a$kind != "Render")
      done <- sum(status$Status == "Done")
      share <- if (nrow(status)) round(100 * done / nrow(status)) else 0

      chip <- function(kind, label, count) {
        on <- identical(filter(), kind)
        st <- if (kind == "all") list(fg = "#1B1D21", bg = "#ECECE6") else style_of(kind)
        shiny::tags$button(
          type = "button", class = "btn btn-sm rounded-pill",
          `aria-pressed` = tolower(on),
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("filter"), kind),
          style = sprintf(
            "font-weight: 600; min-height: 38px; border: 1px solid %s; background: %s; color: %s",
            if (on) st$fg else "#CFCFC8", if (on) st$bg else "#FFFFFF", if (on) st$fg else "#2E3138"
          ),
          label, shiny::span(style = "opacity: 0.75", count)
        )
      }
      kinds <- c(action_kinds(), "Render")
      counts <- table(factor(a$kind, levels = kinds))
      chips <- c(
        list(chip("all", "All", open)),
        lapply(kinds[kinds != "Render"], function(k) chip(k, k, counts[[k]]))
      )

      groups <- lapply(kinds, function(kind) {
        rows <- which(a$kind == kind)
        if (!length(rows) || !(filter() %in% c("all", kind))) {
          return(NULL)
        }
        st <- style_of(kind)
        items <- lapply(rows, function(i) {
          shiny::tags$li(
            class = "d-flex flex-wrap align-items-center gap-3 px-3 py-2 border-top",
            shiny::span(style = "flex: 0 0 82px; font-size: 13px; font-weight: 600; color: #5B5E66", a$section[i]),
            shiny::div(
              style = "flex: 1 1 320px; min-width: 0",
              shiny::div(style = "font-weight: 500", a$title[i]),
              shiny::div(style = "font-size: 13px; color: #5B5E66", app_detail(a$detail[i]))
            ),
            shiny::tags$button(
              type = "button", class = "btn btn-sm",
              style = "font-weight: 600; min-height: 38px; background: #F1F4FB; color: #163A8A",
              onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("go"), i),
              st$verb
            )
          )
        })
        bslib::card(
          bslib::card_header(
            class = "d-flex flex-wrap align-items-baseline gap-2",
            shiny::span(
              style = sprintf(
                "font-size: 12px; font-weight: 700; letter-spacing: 0.04em; text-transform: uppercase; padding: 3px 9px; border-radius: 999px; color: %s; background: %s",
                st$fg, st$bg
              ),
              kind
            ),
            shiny::strong(paste(length(rows), st$noun)),
            shiny::span(style = "color: #5B5E66; font-size: 14px", st$help)
          ),
          shiny::tags$ul(class = "list-unstyled m-0", items)
        )
      })

      shiny::tagList(
        shiny::div(
          class = "d-flex flex-wrap align-items-end justify-content-between gap-3 mb-3",
          shiny::div(
            shiny::h2(class = "m-0", sprintf("%d actions open", open)),
            shiny::p(class = "m-0 text-muted", sprintf("%d of %d items in the ADRG are done. Anyone can take any action.", done, nrow(status)))
          ),
          shiny::div(
            style = "flex: 0 1 280px",
            shiny::div(
              class = "progress", role = "progressbar", `aria-label` = "Completion",
              `aria-valuenow` = share, `aria-valuemin` = 0, `aria-valuemax` = 100,
              shiny::div(class = "progress-bar bg-success", style = sprintf("width: %d%%", share))
            ),
            shiny::div(class = "small text-muted mt-1", sprintf("%d%% complete", share))
          )
        ),
        shiny::div(
          class = "d-flex flex-wrap align-items-center gap-2 mb-3",
          chips,
          shiny::div(class = "flex-grow-1"),
          shiny::actionButton(ns("handover"), if (handover()) "Close hand-over" else "Hand over\u2026", class = "btn-sm")
        ),
        if (handover()) {
          bslib::card(
            bslib::card_header(
              class = "d-flex flex-wrap align-items-center gap-2",
              shiny::strong(paste("Hand over:", if (filter() == "all") "all actions" else filter())),
              shiny::div(class = "flex-grow-1"),
              shiny::tags$button(
                type = "button", class = "btn btn-sm btn-outline-secondary",
                onclick = sprintf("navigator.clipboard.writeText(document.getElementById('%s').innerText)", ns("checklist")),
                "Copy as checklist"
              ),
              shiny::downloadButton(ns("download"), "Download .md", class = "btn-sm btn-outline-secondary")
            ),
            shiny::p(class = "small text-muted", "The open items of the current filter, to paste into an email, a ticket or meeting notes."),
            shiny::tags$pre(id = ns("checklist"), class = "p-3 bg-light rounded", style = "white-space: pre-wrap", paste(checklist(), collapse = "\n"))
          )
        },
        if (counts[["Connect"]] == 0 && filter() %in% c("all", "Connect")) {
          shiny::div(
            class = "alert alert-success py-2",
            shiny::strong("Connect:"), " every study file the ADRG needs is set. Change them under Study files."
          )
        },
        groups
      )
    })

    shiny::observeEvent(input$handover, handover(!handover()))

    output$download <- shiny::downloadHandler(
      filename = function() "adrg-actions.md",
      content = function(file) writeLines(checklist(), file)
    )

    shiny::observeEvent(input$go, {
      a <- actions()
      i <- input$go
      shiny::req(a, i >= 1, i <= nrow(a))
      action <- a[i, ]
      if (action$kind == "Write") {
        open_in_editor(study$qmd(), action$line)
      } else if (action$kind == "Render") {
        study$go("render")
      } else {
        study$go(action_screen(action$kind, action$setting), focus = action$question %|NA|% NULL)
      }
    })
  })
}
