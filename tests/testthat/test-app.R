test_that("adrg_app says which packages it needs", {
  expect_error(needs_packages("nosuchpackage", "The app"), "install.packages\\(\"nosuchpackage\"\\)")
})

test_that("the app has a screen for each module", {
  skip_if_no_app()
  screens <- app_screens()
  expect_named(screens, c(
    "actions", "files", "datasets", "questions", "estimands", "protocol", "programs",
    "conformance", "details", "status", "render"
  ))
  place <- vapply(screens, `[[`, "", "place")
  expect_equal(names(screens)[place == "main"], c("actions", "render"))
  html <- as.character(app_ui(tempdir()))
  for (id in names(screens)) {
    expect_match(html, paste0("id=\"", id, "-panel\""), fixed = TRUE)
  }
})

test_that("the sidebar starts an ADRG from the template", {
  skip_if_no_app()
  dir <- withr::local_tempdir()
  study <- app_study(dir)
  shiny::testServer(mod_study_server, args = list(study = study), {
    expect_false(study$has_study())
    session$setInputs(create = 1)
    expect_true(study$has_study())
    expect_true(file.exists(file.path(dir, "adrg.yml")))
    expect_s3_class(study$status(), "adrg_status")

    session$setInputs(folder = file.path(dir, "no-such-folder"), open = 1)
    expect_equal(study$dir(), dir)
  })
})

test_that("a form is drawn again only when its part of adrg.yml changes", {
  skip_if_no_app()
  dir <- local_study()
  # the shared state is created inside the session, as app_server() does
  server <- function(input, output, session) {
    study <- app_study(dir)
  }
  shiny::testServer(server, {
    seen <- list(answers = 0, datasets = 0)
    shiny::observe({
      study$cfg$answers()
      seen$answers <<- seen$answers + 1
    })
    shiny::observe({
      study$cfg$datasets()
      seen$datasets <<- seen$datasets + 1
    })
    session$flushReact()
    study$save(list(answers = list(windowing = "Yes.")), "Answers")
    session$flushReact()
    expect_equal(seen, list(answers = 2, datasets = 1))
    expect_equal(study$cfg$answers(), list(windowing = "Yes."))
  })
})

test_that("the app wires the screens to the shared state", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(app_server(dir), {
    session$setInputs(`questions-open` = match("windowing", check_questions()$id))
    session$setInputs(`questions-answer` = "Yes.")
    session$setInputs(`questions-save` = 1)
    expect_equal(read_settings(dir)$answers, list(windowing = "Yes."))
    expect_equal(study$cfg$answers(), list(windowing = "Yes."))
  })
})

test_that("every screen draws without error", {
  skip_if_no_app()
  for (programs in c(FALSE, TRUE)) {
    dir <- local_study(programs = programs)
    shiny::testServer(app_server(dir), {
      for (id in names(app_screens())) {
        # the fixture programs use a package that is not in the lockfile
        html <- suppressWarnings(expect_no_error(output[[paste0(id, "-panel")]], message = id))
        expect_false(grepl("shiny-output-error", as.character(html$html)), label = id)
      }
    })
  }
})

test_that("app_study preserves Windows UNC paths and does not leak adrgOS.draft", {
  skip_if_no_app()
  withr::local_options(adrgOS.draft = NULL)
  dir <- local_study()
  adrg_update_config(list(draft = TRUE), file.path(dir, "adrg.yml"))
  server <- function(input, output, session) {
    study <- app_study(dir)
  }
  shiny::testServer(server, {
    expect_equal(study$resolve("\\\\server\\share\\programs"), "\\\\server\\share\\programs")
    study$files()
    expect_null(getOption("adrgOS.draft"))
  })
})
