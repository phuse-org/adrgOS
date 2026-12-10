test_that("Datasets lists the define.xml and saves what each dataset is for", {
  skip_if_no_app()
  dir <- local_study()
  adrg_update_config(list(datasets = list(ADAE = list(other = TRUE, note = "kept"))), file.path(dir, "adrg.yml"))
  shiny::testServer(mod_datasets_server, args = list(study = app_study(dir)), {
    meta <- datasets()
    i <- match(c("ADSL", "ADAE"), meta$name)
    expect_false(anyNA(i))
    inputs <- list("S", TRUE, FALSE, "Adverse events.", FALSE)
    names(inputs) <- paste0(c("purpose_", "primary_", "other_", "description_", "baseline_"), i[2])
    do.call(session$setInputs, inputs)
    do.call(session$setInputs, stats::setNames(list(FALSE), paste0("baseline_", i[1])))
    session$setInputs(save = 1)

    settings <- read_settings(dir)$datasets
    expect_equal(settings$ADAE, list(note = "kept", purpose = "S", primary = TRUE, description = "Adverse events."))
    # ADSL is baseline by default, so unticking it is written down
    expect_false(settings$ADSL$baseline)
  })
})
