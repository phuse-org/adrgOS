test_that("Actions groups the open items and opens the screen that closes each", {
  skip_if_no_app()
  dir <- local_study()
  study <- app_study(dir)
  opened <- list()
  study$go <- function(id, focus = NULL) opened[[length(opened) + 1]] <<- list(id = id, focus = focus)

  shiny::testServer(mod_actions_server, args = list(study = study), {
    a <- actions()
    expect_equal(tail(a$kind, 1), "Render")
    expect_true(all(c("Connect", "Confirm", "Fill in", "Write") %in% a$kind))

    # a suggestion opens the questions at that question
    session$setInputs(go = which(a$question %in% "windowing"))
    expect_equal(opened[[1]], list(id = "questions", focus = "windowing"))
    session$setInputs(go = which(a$title == "Analysis dataset inventory"))
    expect_equal(opened[[2]]$id, "datasets")
    session$setInputs(go = nrow(a))
    expect_equal(opened[[3]]$id, "render")

    # the filter narrows the list and the hand-over checklist
    session$setInputs(filter = "Confirm")
    expect_true(all(shown()$kind == "Confirm"))
    expect_match(checklist()[1], "ADRG: open actions")
    expect_true(any(grepl("^Confirm \\(", checklist())))
    expect_false(any(grepl("^Write \\(", checklist())))
  })
})

test_that("each kind of action has a screen", {
  expect_equal(action_screen("Connect", "paths"), "files")
  expect_equal(action_screen("Fill in", "issues"), "conformance")
  expect_equal(action_screen("Fill in", "packages"), "programs")
  expect_equal(action_screen("Fill in", NA), "status")
  expect_setequal(action_styles()$kind, c(action_kinds(), "Render"))
})

test_that("the app shows details without adrg.yml instructions", {
  expect_equal(
    app_detail(c(
      "Set paths.define and paths.sdtm_define in adrg.yml.",
      "The files suggest: Yes. Confirm under answers.windowing in adrg.yml.",
      "Not known: versions. Set paths.define and paths.sdtm, or give them under `protocol:` in adrg.yml.",
      "4 of 5 rows incomplete (ADADAS, ADAE); complete them under `datasets:` in adrg.yml.",
      "5 of 5 datasets have no description (ADSL); give `description:` for each under `datasets:` in adrg.yml.",
      "2 template prompts remain."
    )),
    c(
      "Needs: ADaM define.xml, SDTM define.xml.",
      "The files suggest: Yes.",
      "Not known: versions.",
      "4 of 5 rows incomplete (ADADAS, ADAE).",
      "5 of 5 datasets have no description (ADSL).",
      "2 template prompts remain."
    )
  )
})
