test_that("Questions goes through the suggestions and saves the drafts", {
  skip_if_no_app()
  dir <- local_study()
  study <- app_study(dir)
  shiny::testServer(mod_questions_server, args = list(study = study), {
    q <- checks()
    expect_equal(nrow(q), 10)
    windowing <- match("windowing", q$id)
    expect_false(is.na(q$answer[windowing]))

    # accepting copies the suggestion and moves to the next open question
    current(windowing)
    session$setInputs(accept = 1)
    expect_match(drafts()$windowing, paste0("^", q$answer[windowing], "\\. "))
    expect_false(current() == windowing)
    expect_equal(unsaved(), "windowing")

    # an edit is kept, a skip moves on, discard goes back to what is saved
    current(match("screen_failures", q$id))
    session$setInputs(answer = "No. Not in ADSL.")
    session$setInputs(keep = 1)
    expect_setequal(unsaved(), c("windowing", "screen_failures"))
    session$setInputs(save = 1)
    expect_equal(
      read_settings(dir)$answers,
      list(windowing = drafts()$windowing, screen_failures = "No. Not in ADSL.")
    )

    session$setInputs(answer = "changed")
    session$setInputs(discard = 1)
    expect_length(unsaved(), 0)
    expect_no_match(as.character(output$question$html), "changed", fixed = TRUE)
  })
})

test_that("Questions opens at the question an action points to", {
  skip_if_no_app()
  dir <- local_study()
  study <- app_study(dir)
  shiny::testServer(mod_questions_server, args = list(study = study), {
    study$focus("ongoing_study")
    session$flushReact()
    expect_equal(current(), match("ongoing_study", check_questions()$id))
  })
})
