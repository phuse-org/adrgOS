test_that("adrg_actions turns the blank template into Connect, Fill in and Write actions", {
  dir <- withr::local_tempdir()
  use_adrg_template(dir)
  qmd <- file.path(dir, "adrg.qmd")
  actions <- adrg_actions(qmd)

  expect_s3_class(actions, "adrg_actions")
  expect_equal(levels(actions$kind), c("Connect", "Check", "Confirm", "Fill in", "Write"))
  expect_false(is.unsorted(as.integer(actions$kind)))
  expect_equal(nrow(actions), sum(adrg_status(qmd)$Status != "Done"))
  expect_setequal(unique(as.character(actions$kind)), c("Connect", "Fill in", "Write"))

  # every question without files waits for the files
  questions <- actions[!is.na(actions$question), ]
  expect_setequal(questions$question, check_questions()$id)
  expect_true(all(questions$kind == "Connect"))
  expect_equal(actions$setting[actions$title == "Estimands and estimators table"], "estimands")

  # Write actions point at the heading of their section, appendices included
  write <- actions[actions$kind == "Write", ]
  lines <- readLines(qmd)
  expect_true(all(grepl("^#", lines[write$line[!is.na(write$line)]])))
  appendix <- write[write$section == "Appendix I", ]
  expect_match(lines[appendix$line], "^# Appendix I")
  expect_equal(write$title[write$section == "3.4"], "Participant Issues that Require Special Analysis Rules")
})

test_that("adrg_actions asks to confirm suggestions and fill in what the files lack", {
  dir <- local_study()
  adrg_update_config(list(answers = list(arm_trtp = "Yes. To confirm with the statistician.")), file.path(dir, "adrg.yml"))
  actions <- adrg_actions(file.path(dir, "adrg.qmd"))

  windowing <- actions[actions$question %in% "windowing", ]
  expect_equal(as.character(windowing$kind), "Confirm")
  expect_equal(windowing$status, "To confirm")
  expect_equal(as.character(actions$kind[actions$question %in% "arm_trtp"]), "Confirm")

  inventory <- actions[actions$title == "Analysis dataset inventory", ]
  expect_equal(as.character(inventory$kind), "Fill in")
  expect_equal(inventory$setting, "datasets")
  expect_equal(as.character(actions$kind[actions$title == "Data dependencies table"]), "Connect")
})

test_that("adrg_actions prints as a checklist grouped by kind", {
  dir <- withr::local_tempdir()
  use_adrg_template(dir)
  actions <- adrg_actions(file.path(dir, "adrg.qmd"))
  lines <- format(actions)
  expect_true(any(grepl("^Connect \\([0-9]+\\)$", lines)))
  item <- grep("^- \\[ \\] 3\\.4  Participant Issues", lines)
  expect_length(item, 1)
  expect_match(lines[item + 1], "^      [0-9]+ template prompts? remains?\\.$")
  expect_output(print(actions), "actions open \\(Connect [0-9]+, Fill in [0-9]+, Write [0-9]+\\)")
  expect_equal(format(actions[0, ]), "Nothing left to do.")
})
