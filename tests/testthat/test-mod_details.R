test_that("Other details saves standards and the software environment", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_details_server, args = list(study = app_study(dir)), {
    session$setInputs(std_taug = "Not applicable", os = "Linux", software = "RStudio\n\nQuarto 1.6")
    session$setInputs(save = 1)
    settings <- read_settings(dir)
    expect_equal(settings$standards, list(taug = "Not applicable"))
    expect_equal(settings$environment, list(os = "Linux", software = c("RStudio", "Quarto 1.6")))
  })
})

test_that("a form counts its unsaved changes and discards them", {
  skip_if_no_app()
  dir <- local_study()
  adrg_update_config(list(environment = list(os = "Linux")), file.path(dir, "adrg.yml"))
  shiny::testServer(mod_details_server, args = list(study = app_study(dir)), {
    # before the form is drawn nothing is unsaved
    expect_equal(form$unsaved(), 0)
    inputs <- c(list(save = 0, os = "Linux", software = ""), stats::setNames(as.list(rep("", 9)), paste0("std_", names(app_standards()))))
    do.call(session$setInputs, inputs)
    expect_equal(form$unsaved(), 0)
    session$setInputs(os = "macOS", std_taug = "Not applicable")
    expect_equal(form$unsaved(), 2)
    session$setInputs(discard = 1)
    expect_equal(form$version(), 1)
  })
})

test_that("count_changes compares entries leaf by leaf, ignoring empty values", {
  expect_equal(count_changes(list(a = "x", b = ""), list(a = "x")), 0)
  expect_equal(count_changes(list(a = "y", b = list(c = TRUE)), list(a = "x")), 2)
  expect_equal(count_changes(list(a = "x "), list(a = "x")), 0)
})
