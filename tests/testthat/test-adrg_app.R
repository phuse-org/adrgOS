test_that("adrg_app says which packages it needs", {
  expect_error(needs_packages("nosuchpackage", "The app"), "install.packages\\(\"nosuchpackage\"\\)")
})

test_that("the app starts an ADRG and saves its forms to adrg.yml", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  dir <- withr::local_tempdir()
  file.copy(system.file("define.xml", package = "adrgOS"), file.path(dir, "define.xml"))
  settings_file <- file.path(dir, "adrg.yml")

  shiny::testServer(app_server(dir), {
    expect_false(has_study())
    session$setInputs(create = 1)
    expect_true(has_study())
    expect_true(file.exists(settings_file))
    expect_s3_class(status(), "adrg_status")

    # study files: a relative path, and an invalid pattern refused
    session$setInputs(
      path_define = "define.xml", path_sdtm_define = "", path_programs = "", path_lockfile = "",
      path_adam = "", path_sdtm = "", path_issues = "",
      pattern_datasets = "^ad.*\\.[rR]$", pattern_outputs = "[", pattern_helpers = ""
    )
    session$setInputs(save_files = 1)
    expect_null(yaml::read_yaml(settings_file)$paths$define)
    session$setInputs(pattern_outputs = "^tlf.*\\.[rR]$", save_files = 2)
    expect_equal(yaml::read_yaml(settings_file)$paths$define, "define.xml")
    expect_true(any(grepl("^  lockfile: +# lockfile of renv", readLines(settings_file))))

    # datasets, listed from the define.xml
    meta <- analysis()
    i <- match("ADAE", meta$name)
    expect_false(is.na(i))
    do.call(session$setInputs, stats::setNames(list("S", FALSE), paste0(c("ds_purpose_", "ds_primary_"), i)))
    session$setInputs(save_datasets = 1)
    expect_equal(yaml::read_yaml(settings_file)$datasets$ADAE$purpose, "S")

    # answers: an empty answer is not written
    session$setInputs(answer_windowing = "Yes. By window.", answer_screen_failures = "")
    session$setInputs(save_answers = 1)
    answers <- yaml::read_yaml(settings_file)$answers
    expect_equal(answers, list(windowing = "Yes. By window."))
    expect_equal(checks()$confirmed[checks()$id == "windowing"], "Yes. By window.")

    # estimands
    session$setInputs(est_id_1 = "E1", est_descriptor_1 = "Primary", est_description_1 = "A.\n\nB.")
    session$setInputs(save_estimands = 1)
    expect_equal(yaml::read_yaml(settings_file)$estimands[[1]]$description, "A.\n\nB.")

    # protocol and other details
    session$setInputs(protocol_number = "", protocol_title = "My title", protocol_versions = "V1")
    session$setInputs(save_protocol = 1)
    expect_equal(yaml::read_yaml(settings_file)$protocol, list(title = "My title", versions = "V1"))
    session$setInputs(std_taug = "Not applicable", env_os = "Linux", env_software = "RStudio\n\nQuarto 1.6")
    session$setInputs(save_other = 1)
    config <- yaml::read_yaml(settings_file)
    expect_equal(config$standards, list(taug = "Not applicable"))
    expect_equal(config$environment$software, c("RStudio", "Quarto 1.6"))
  })
})
