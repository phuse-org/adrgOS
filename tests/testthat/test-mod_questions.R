test_that("Questions saves the confirmed answers and drops empty ones", {
  skip_if_no_app()
  dir <- local_study()
  shiny::testServer(mod_questions_server, args = list(study = app_study(dir)), {
    expect_equal(nrow(checks()), 10)
    session$setInputs(answer_windowing = "Yes. By window.", answer_screen_failures = "")
    session$setInputs(save = 1)
    expect_equal(read_settings(dir)$answers, list(windowing = "Yes. By window."))
    session$flushReact()
    expect_equal(checks()$confirmed[checks()$id == "windowing"], "Yes. By window.")
  })
})
