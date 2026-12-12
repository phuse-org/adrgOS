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

# The screens of the app. Each is a module in its own file, R/mod_<id>.R.
# "main" screens are in the navigation bar; "settings" screens are under the
# All settings menu, where every form can be reached directly.
app_screens <- function() {
  screen <- function(title, ui, server, place = "settings") {
    list(title = title, ui = ui, server = server, place = place)
  }
  list(
    actions = screen("Actions", mod_actions_ui, mod_actions_server, "main"),
    files = screen("Study files", mod_files_ui, mod_files_server),
    datasets = screen("Datasets", mod_datasets_ui, mod_datasets_server),
    questions = screen("Questions", mod_questions_ui, mod_questions_server),
    estimands = screen("Estimands", mod_estimands_ui, mod_estimands_server),
    protocol = screen("Protocol", mod_protocol_ui, mod_protocol_server),
    programs = screen("Programs and packages", mod_programs_ui, mod_programs_server),
    conformance = screen("Conformance", mod_conformance_ui, mod_conformance_server),
    details = screen("Other details", mod_details_ui, mod_details_server),
    status = screen("Completion status", mod_status_ui, mod_status_server),
    render = screen("Render", mod_render_ui, mod_render_server, "main")
  )
}

app_ui <- function(path) {
  screens <- app_screens()
  panel <- function(id) bslib::nav_panel(screens[[id]]$title, screens[[id]]$ui(id), value = id)
  place <- vapply(screens, `[[`, "", "place")
  main <- names(screens)[place == "main"]
  settings <- do.call(bslib::nav_menu, c(list("All settings", value = "settings"), lapply(names(screens)[place == "settings"], panel)))
  do.call(bslib::page_navbar, c(
    list(
      title = "adrgOS",
      id = "page",
      # forms are long: let pages scroll instead of fitting cards to the window
      fillable = FALSE,
      theme = bslib::bs_theme(version = 5, preset = "shiny"),
      header = shiny::tagList(
        shiny::tags$style(".card .btn { align-self: flex-start; }"),
        # a screen opened from an action leaves the All settings menu open
        shiny::tags$script(shiny::HTML(
          "document.addEventListener('shown.bs.tab', function () {",
          "  document.querySelectorAll('.navbar .dropdown-menu.show').forEach(function (menu) {",
          "    bootstrap.Dropdown.getOrCreateInstance(menu.previousElementSibling).hide();",
          "  });",
          "});"
        ))
      ),
      sidebar = bslib::sidebar(width = 320, mod_study_ui("study", path))
    ),
    list(panel(main[1]), settings),
    lapply(main[-1], panel)
  ))
}

app_server <- function(path) {
  function(input, output, session) {
    study <- app_study(path)
    # opens a screen; `focus` tells it which item to show, such as a question
    study$go <- function(id, focus = NULL) {
      study$focus(focus)
      bslib::nav_select("page", selected = id, session = session)
    }
    mod_study_server("study", study)
    screens <- app_screens()
    for (id in names(screens)) {
      screens[[id]]$server(id, study)
    }
  }
}

# The state that the screens share: the study folder, adrg.yml as written and
# as read, and saving.
#
# A form is drawn again only when its own part of adrg.yml changes, so that
# saving one form does not reset what is typed in another. Each part is
# therefore kept in a reactiveVal, which does not invalidate when it is set to
# an identical value.
app_study <- function(path) {
  dir <- shiny::reactiveVal(path)
  saved <- shiny::reactiveVal(0)
  refresh <- function() saved(shiny::isolate(saved()) + 1)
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
  config <- shiny::reactive({
    saved()
    old <- options(adrgOS.draft = getOption("adrgOS.draft"))
    on.exit(options(old), add = TRUE)
    safely(adrg_config(yml()), list(paths = list(), programs = list()))
  })
  keys <- c(
    "paths", "programs", "datasets", "answers", "estimands", "protocol", "outputs",
    "packages", "conformance", "issues", "standards", "environment", "draft"
  )
  cfg <- lapply(stats::setNames(keys, keys), function(key) mirror(shiny::reactive(raw()[[key]])))
  files <- mirror(shiny::reactive(list(paths = config()$paths, programs = config()$programs)))
  status <- shiny::reactive({
    if (!has_study()) {
      return(NULL)
    }
    safely(suppressWarnings(adrg_status(qmd(), yml())))
  })

  list(
    dir = dir,
    yml = yml,
    qmd = qmd,
    refresh = refresh,
    has_study = has_study,
    exists = mirror(has_study),
    raw = raw,
    cfg = cfg,
    files = files,
    # path of one of the study's files, when it is set and exists
    existing = function(key) {
      p <- files()$paths[[key]]
      if (!is.null(p) && file.exists(p)) p else NULL
    },
    # a path as typed in a form, resolved against the folder of adrg.yml
    resolve = function(p) {
      if (is.null(p) || !nzchar(p)) {
        return(NULL)
      }
      if (grepl("^(/|~|\\\\\\\\|[A-Za-z]:)", p)) path.expand(p) else file.path(dir(), p)
    },
    save = function(values, what) {
      adrg_update_config(values, shiny::isolate(yml()))
      refresh()
      shiny::showNotification(paste(what, "saved to adrg.yml."), type = "message")
    },
    status = status,
    # the open items of the status, as actions; see adrg_actions()
    actions = shiny::reactive({
      s <- status()
      if (is.null(s)) {
        return(NULL)
      }
      actions_of(s, readLines(qmd(), encoding = "UTF-8", warn = FALSE))
    }),
    # the item a screen was opened for, set by go() in app_server()
    focus = shiny::reactiveVal(NULL),
    go = function(id, focus = NULL) NULL
  )
}
