test_that("Estimands adds rows and saves them", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_estimands_server, args = list(study = app_study(dir)), {
    session$flushReact()
    expect_equal(rows(), 1)
    session$setInputs(id_1 = "E1", descriptor_1 = "Primary", description_1 = "A.\n\nB.", add = 1)
    expect_equal(rows(), 2)
    session$setInputs(id_2 = "E2", descriptor_2 = "Secondary", description_2 = "C.", save = 1)
    estimands <- read_settings(dir)$estimands
    expect_length(estimands, 2)
    expect_equal(estimands[[1]]$description, "A.\n\nB.")
    expect_equal(estimands[[2]]$id, "E2")
  })
})

test_that("Estimands draws an empty form when none are saved", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_estimands_server, args = list(study = app_study(dir)), {
    expect_match(as.character(output$panel$html), "Add an estimand")
  })
})

test_that("Estimands tracks unsaved changes in subsequent rows and keeps explicit ids", {
  skip_if_no_app()
  dir <- local_study()
  adrg_update_config(list(estimands = list(
    list(id = "E1", descriptor = "Primary", description = "First."),
    list(id = "E2", descriptor = "Secondary", description = "Second.")
  )), file.path(dir, "adrg.yml"))
  shiny::testServer(mod_estimands_server, args = list(study = app_study(dir)), {
    session$flushReact()
    session$setInputs(
      id_1 = "E1", descriptor_1 = "Primary", description_1 = "First.",
      id_2 = "E2", descriptor_2 = "Secondary", description_2 = "Second.",
      save = 0
    )
    expect_equal(form$unsaved(), 0)
    session$setInputs(description_2 = "Second edited.")
    expect_equal(form$unsaved(), 1)
  })

  adrg_update_config(list(estimands = list(
    E9 = list(id = "E1a", descriptor = "Primary", description = "First.")
  )), file.path(dir, "adrg.yml"))
  shiny::testServer(mod_estimands_server, args = list(study = app_study(dir)), {
    session$flushReact()
    expect_equal(saved()[[1]]$id, "E1a")
  })
})
