test_that("Status lists the open items or all of them", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_status_server, args = list(study = app_study(dir)), {
    status <- study$status()
    session$setInputs(show = "open")
    expect_match(output$table, "To do")
    expect_false(grepl("<td> Done </td>", output$table, fixed = TRUE))
    session$setInputs(show = "all")
    expect_match(output$table, "<td> Done </td>", fixed = TRUE)
    expect_gt(nrow(status), 10)
  })
})
