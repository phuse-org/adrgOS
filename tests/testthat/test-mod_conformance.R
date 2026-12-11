test_that("Conformance saves the inputs and the issue explanations", {
  skip_if_no_app()
  dir <- local_study()
  report <- file.path(dir, "issues.csv")
  utils::write.csv(data.frame(
    `Rule ID` = c("AD1012", "AD0258"), Message = c("Secondary variable", "Missing value"),
    Severity = "Warning", Dataset = c("ADSL", "ADAE"), Count = c(1, 2), check.names = FALSE
  ), report, row.names = FALSE)
  adrg_update_config(list(
    paths = list(define = "define.xml", issues = "issues.csv"),
    issues = list(AD0258 = "Explained for every dataset.")
  ), file.path(dir, "adrg.yml"))

  shiny::testServer(mod_conformance_server, args = list(study = app_study(dir)), {
    expect_equal(nrow(issues()), 2)
    session$setInputs(
      datasets_software = "Pinnacle 21 4.0", datasets_rules = "", define_software = "", define_rules = "",
      issue_1 = "A sponsor extension.", issue_2 = "Explained for every dataset."
    )
    session$setInputs(save = 1)
    settings <- read_settings(dir)
    expect_equal(settings$conformance, list(datasets = list(software = "Pinnacle 21 4.0")))
    expect_equal(settings$issues, list(AD0258 = "Explained for every dataset.", AD1012.ADSL = "A sponsor extension."))
  })
})

test_that("Conformance removes a dataset override when reverted to the rule explanation", {
  skip_if_no_app()
  dir <- local_study()
  report <- file.path(dir, "issues.csv")
  utils::write.csv(data.frame(
    `Rule ID` = "AD0258", Message = "Missing value",
    Severity = "Warning", Dataset = "ADAE", Count = 2, check.names = FALSE
  ), report, row.names = FALSE)
  adrg_update_config(list(
    paths = list(define = "define.xml", issues = "issues.csv"),
    issues = list(AD0258 = "General explanation.", AD0258.ADAE = "Dataset override.")
  ), file.path(dir, "adrg.yml"))

  shiny::testServer(mod_conformance_server, args = list(study = app_study(dir)), {
    session$setInputs(
      datasets_software = "", datasets_rules = "", define_software = "", define_rules = "",
      issue_1 = "Dataset override.", save = 0
    )
    expect_equal(form$unsaved(), 0)
    session$setInputs(issue_1 = "General explanation.")
    expect_equal(form$unsaved(), 1)
    session$setInputs(save = 1)
    expect_equal(read_settings(dir)$issues, list(AD0258 = "General explanation."))
  })
})
