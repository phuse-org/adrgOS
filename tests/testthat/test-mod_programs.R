test_that("Programs lists output programs and packages, and keeps package details", {
  skip_if_no_app()
  dir <- local_study(programs = TRUE)
  adrg_update_config(list(packages = list(dplyr = list(version = "9.9.9"))), file.path(dir, "adrg.yml"))
  shiny::testServer(mod_programs_server, args = list(study = app_study(dir)), {
    expect_equal(output_programs(), c("tlf-ae.r", "tlf-demog.r"))
    # the fixture programs use a package that is not in the lockfile
    expect_warning(pk <- packages(), "mylocalutils")
    expect_true("dplyr" %in% pk[[1]])
    i <- match("dplyr", pk[[1]])
    inputs <- list("Table 14-1", "Demographics", "Data manipulation.")
    names(inputs) <- c("number_2", "title_2", paste0("description_", i))
    do.call(session$setInputs, inputs)
    session$setInputs(save = 1)

    settings <- read_settings(dir)
    expect_equal(settings$outputs, list(`tlf-demog.r` = list(number = "Table 14-1", title = "Demographics")))
    expect_equal(settings$packages$dplyr, list(version = "9.9.9", description = "Data manipulation."))
  })
})
