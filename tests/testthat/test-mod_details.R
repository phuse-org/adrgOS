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
