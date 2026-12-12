test_that("Protocol shows what the files record and saves what is given", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_protocol_server, args = list(study = app_study(dir)), {
    expect_true(nzchar(from_files()$number))
    session$setInputs(number = "", title = "My title", versions = "V1")
    session$setInputs(save = 1)
    expect_equal(read_settings(dir)$protocol, list(title = "My title", versions = "V1"))
  })
})
