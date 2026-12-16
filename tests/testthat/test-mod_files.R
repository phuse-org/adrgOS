test_that("Study files saves the paths and refuses an invalid pattern", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_files_server, args = list(study = app_study(dir)), {
    session$setInputs(
      path_define = "define.xml", path_sdtm_define = "", path_programs = "programs", path_lockfile = "",
      path_adam = "", path_sdtm = "", path_issues = "",
      pattern_datasets = "^ad.*\\.[rR]$", pattern_outputs = "[", pattern_helpers = ""
    )
    session$setInputs(save = 1)
    expect_null(read_settings(dir)$paths$programs)

    session$setInputs(pattern_outputs = "^t_.*\\.[rR]$", save = 2)
    settings <- read_settings(dir)
    expect_equal(settings$paths$programs, "programs")
    expect_equal(settings$programs$outputs, "^t_.*\\.[rR]$")
    expect_true(any(grepl("^  lockfile: +# lockfile of renv", readLines(file.path(dir, "adrg.yml")))))
    expect_match(as.character(output$found_define$html), "Found")
    expect_match(as.character(output$found_programs$html), "Not found")
  })
})
