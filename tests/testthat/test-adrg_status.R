template <- function() system.file("templates", "adrg-v2", "adrg.qmd", package = "adrgOS")

write_study <- function(qmd, yml = character(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  writeLines(qmd, file.path(dir, "adrg.qmd"))
  writeLines(yml, file.path(dir, "adrg.yml"))
  file.path(dir, "adrg.qmd")
}

row_of <- function(status, section, type) {
  status[grepl(section, status$Section, fixed = TRUE) & status$Type == type, , drop = FALSE]
}

test_that("adrg_status reports the blank template as to do", {
  status <- adrg_status(template(), tempfile(fileext = ".yml"))
  expect_s3_class(status, "adrg_status")
  expect_named(status, c("Section", "Item", "Type", "Status", "Detail"))
  expect_setequal(unique(status$Type), c("Generated", "Suggested answer", "Hand-written"))
  expect_false("To confirm" %in% status$Status)

  # every generated table and checked question waits for the study's files
  expect_equal(unique(status$Status[status$Type != "Hand-written"]), "To do")
  expect_equal(sum(status$Type == "Generated"), 14)
  expect_equal(sum(status$Type == "Suggested answer"), 10)

  standards <- row_of(status, "1.3 Study Data Standards", "Generated")
  expect_match(standards$Detail, "Set paths.define and paths.sdtm_define in adrg.yml.", fixed = TRUE)
  expect_match(row_of(status, "6.1 Conformance Inputs", "Generated")$Detail, "`conformance:`", fixed = TRUE)
  expect_match(row_of(status, "2.1 Protocol Number", "Generated")$Detail, "Not known: number, title, versions", fixed = TRUE)
  expect_match(row_of(status, "1.2 Acronyms", "Hand-written")$Detail, "empty rows")
  # unnumbered sections keep their title without a number
  expect_true(any(startsWith(status$Section, "Appendix I:")))
})

test_that("adrg_status numbers sections and ignores headings inside code", {
  qmd <- write_study(c(
    "---", "title: x", "---", "",
    "# One", "", "Text.", "",
    "## Sub", "", "```{r}", "# not a heading", "x <- 1", "```", "", "Written text.", "",
    "# Two {.unnumbered}", "", "(insert your text here)", "",
    "# Three", "", "<!-- (insert your text here) -->", "Done. **To confirm** the date."
  ))
  status <- adrg_status(qmd)
  expect_equal(status$Section, c("1 One", "1.1 Sub", "Two", "2 Three"))
  expect_equal(status$Status, c("Done", "Done", "To do", "To confirm"))
  expect_match(status$Detail[4], "1 point is marked")
})

test_that("adrg_status does not mistake written text for prompts", {
  qmd <- write_study(c(
    "# One", "",
    "BMIBLGR1 = \"\\<25\" in the original data.", "",
    "CDISC QS:", "", "``` r", "x <- 1", "```", "",
    "The rules are:", "", "-   first", "-   second"
  ))
  expect_equal(adrg_status(qmd)$Status, "Done")
})

test_that("adrg_status follows generated tables and answers through adrg.yml", {
  define <- gsub("\\", "/", system.file("define.xml", package = "adrgOS"), fixed = TRUE)
  qmd <- c(
    "# Standards", "",
    "```{r}",
    "adrgOS::adrg_table(adrgOS::adrg_standards(study$paths$define, NULL, study$standards))",
    "```", "",
    "# Datasets", "",
    "```{r}", "adrg_table(adrg_datasets(study$paths$define, study$datasets))", "```", "",
    "# Core", "",
    "```{r}", "adrgOS::adrg_table(adrgOS::adrg_core_variables(study$paths$define))", "```", "",
    "# Windowing", "", "Was windowing used?", "",
    "```{r}", "adrgOS::adrg_answer(checks, \"windowing\")", "```"
  )
  yml <- c("paths:", sprintf("  define: \"%s\"", define))
  status <- adrg_status(write_study(qmd, yml))

  standards <- row_of(status, "1 Standards", "Generated")
  expect_equal(standards$Status, "To do")
  # a separate SDTM define.xml is optional: the empty rows are what is reported
  expect_no_match(standards$Detail, "sdtm_define")
  expect_match(standards$Detail, "5 of 9 rows incomplete (SDTM, SDTM Controlled Terminology", fixed = TRUE)
  expect_false(grepl("Other standards", standards$Detail))

  datasets <- row_of(status, "2 Datasets", "Generated")
  expect_equal(datasets$Status, "To do")
  expect_match(datasets$Detail, "4 of 5 rows incomplete (ADADAS, ADLBC, ADTTE, ADAE)", fixed = TRUE)
  expect_match(datasets$Detail, "No section describes: ADSL, ADADAS, ADLBC, ADTTE, ADAE.", fixed = TRUE)
  expect_match(datasets$Detail, "{#sec-adsl}", fixed = TRUE)

  expect_equal(row_of(status, "3 Core", "Generated")$Status, "Done")
  windowing <- row_of(status, "4 Windowing", "Suggested answer")
  expect_equal(windowing$Status, "To confirm")
  expect_match(windowing$Detail, "The files suggest: Yes. Confirm under answers.windowing", fixed = TRUE)

  # completing adrg.yml closes the items
  yml <- c(
    yml, "standards:", "  sdtm: SDTM 1.2", "  sdtm_ct: '2022-12-16'", "  adam_ct: '**To confirm**'",
    "  taug: Not applicable", "  medications: None",
    "datasets:", "  ADADAS: {purpose: E}", "  ADLBC: {purpose: S}", "  ADTTE: {purpose: S}",
    "  ADAE: {other: true}",
    "answers:", "  windowing: Yes. Windows are defined in the SAP."
  )
  status <- adrg_status(write_study(qmd, yml))
  # the dataset sections are still missing
  expect_match(row_of(status, "2 Datasets", "Generated")$Detail, "^No section describes")
  expect_equal(row_of(status, "4 Windowing", "Suggested answer")$Status, "Done")
  standards <- row_of(status, "1 Standards", "Generated")
  expect_equal(standards$Status, "To confirm")

  sections <- sprintf("# %s {#sec-%s}", c("ADSL", "ADADAS", "ADLBC", "ADTTE", "ADAE"), c("adsl", "adadas", "adlbc", "adtte", "adae"))
  status <- adrg_status(write_study(c(qmd, "", sections), yml))
  expect_equal(row_of(status, "2 Datasets", "Generated")$Status, "Done")
})

test_that("adrg_status reads included files and prints a summary", {
  dir <- withr::local_tempdir()
  writeLines(c("# Main", "", "Text.", "", "{{< include _more.qmd >}}"), file.path(dir, "adrg.qmd"))
  writeLines(c("# More", "", "(insert your text here)"), file.path(dir, "_more.qmd"))
  status <- adrg_status(file.path(dir, "adrg.qmd"))
  expect_equal(status$Section, c("1 Main", "2 More"))
  expect_output(print(status), "ADRG completion: 1 done, 0 to confirm, 1 to do")
  expect_output(print(status), "[To do] 2 More", fixed = TRUE)
  expect_error(adrg_status(file.path(dir, "missing.qmd")), "not found")
})

test_that("adrg_status leaves the draft option as it was", {
  withr::local_options(adrgOS.draft = NULL)
  qmd <- write_study(c("# One", "", "Text."), "draft: true")
  adrg_status(qmd)
  expect_null(getOption("adrgOS.draft"))
})

test_that("draft mode adds notes to generated tables and confirmed answers", {
  define <- system.file("define.xml", package = "adrgOS")
  checks <- adrg_checks(define, answers = list(windowing = "Yes. Confirmed."))

  withr::local_options(adrgOS.draft = FALSE)
  expect_no_match(as.character(adrg_table(adrg_core_variables(define))), "Draft note")
  expect_no_match(as.character(adrg_answer(checks, "windowing")), "Draft note")

  withr::local_options(adrgOS.draft = TRUE)
  expect_match(
    as.character(adrg_table(adrgOS::adrg_standards(define))),
    "*[Draft note: generated by adrgOS from the define.xml files and `standards:` in adrg.yml.]*",
    fixed = TRUE
  )
  expect_match(as.character(adrg_table(adrg_core_variables(define))), "from the ADaM define.xml.]*", fixed = TRUE)
  expect_match(
    as.character(adrg_answer(checks, "windowing")),
    "Yes. Confirmed.\n\n*[Draft note: answer confirmed in adrg.yml. The study files suggest: Yes.]*",
    fixed = TRUE
  )
  # tables that adrgOS did not generate, and suggestions, carry no note
  expect_no_match(as.character(adrg_table(data.frame(A = "x"))), "Draft note")
  expect_no_match(as.character(adrg_answer(adrg_checks(define), "windowing")), "Draft note")
})

test_that("adrg_config turns draft mode on and off", {
  withr::local_options(adrgOS.draft = NULL)
  file <- withr::local_tempfile(fileext = ".yml")
  writeLines("draft: true", file)
  expect_true(adrg_config(file)$draft)
  expect_true(getOption("adrgOS.draft"))
  writeLines("paths:", file)
  expect_false(adrg_config(file)$draft)
  expect_false(getOption("adrgOS.draft"))
})

test_that("adrg_draft_report prints the status only in draft mode", {
  qmd <- write_study(c("# One", "", "(insert your text here)", "", "# Two", "", "Written."))
  expect_equal(as.character(adrg_draft_report(list(draft = FALSE), qmd)), "")
  expect_equal(as.character(adrg_draft_report(list(draft = TRUE), NULL)), "")

  report <- as.character(adrg_draft_report(adrg_config(tempfile()) |> utils::modifyList(list(draft = TRUE)), qmd))
  expect_match(report, "# Draft: Completion Status {.unnumbered}", fixed = TRUE)
  expect_match(report, "1 items are done, 0 are to confirm and 1 are to do", fixed = TRUE)
  expect_match(report, "**To do**", fixed = TRUE)
  expect_match(report, "| 2 Two", fixed = TRUE)
})

test_that("adrg_config expands home-directory paths and preserves Windows UNC paths", {
  file <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(
    "paths:",
    "  define: ~/study/define.xml",
    '  programs: "\\\\\\\\server\\\\share\\\\programs"'
  ), file)
  cfg <- adrg_config(file)
  expect_equal(cfg$paths$define, path.expand("~/study/define.xml"))
  expect_equal(cfg$paths$programs, "\\\\server\\share\\programs")
})

test_that("adrg_status accepts environment settings without a lockfile", {
  qmd <- c(
    "# Environment", "",
    "```{r}", "adrgOS::adrg_table(adrgOS::adrg_environment(study$paths$lockfile, study$environment))", "```"
  )
  partial <- adrg_status(write_study(qmd, c("environment:", "  os: Linux")))
  expect_equal(partial$Status, "To do")
  expect_match(partial$Detail, "2 of 5 rows incomplete", fixed = TRUE)

  complete <- adrg_status(write_study(qmd, c(
    "environment:", "  os: Linux", "  software: [R 4.4.0, RStudio 2024.04]", "  management_tool: renv 1.0.7"
  )))
  expect_equal(complete$Status, "Done")
})

test_that("adrg_status keeps empty generated sections open when empty_text is a prompt", {
  progs <- withr::local_tempdir()
  writeLines('dm <- haven::read_xpt("sdtm/dm.xpt")', file.path(progs, "adsl.R"))
  yml <- c("paths:", sprintf("  programs: \"%s\"", gsub("\\", "/", progs, fixed = TRUE)))

  prompt_qmd <- write_study(c(
    "# Data Dependencies", "",
    "```{r}",
    "adrgOS::adrg_table(adrgOS::adrg_data_dependencies(study$paths$programs, study$programs$datasets),",
    "  empty_text = \"(insert your text here or indicate there are no data dependencies)\")",
    "```"
  ), yml)
  expect_equal(adrg_status(prompt_qmd)$Status, "To do")
  expect_equal(as.character(adrg_actions(prompt_qmd)$kind), "Write")

  done_qmd <- write_study(c(
    "# Data Dependencies", "",
    "```{r}",
    "adrgOS::adrg_table(adrgOS::adrg_data_dependencies(study$paths$programs, study$programs$datasets),",
    "  empty_text = \"There are no data dependencies between analysis datasets.\")",
    "```"
  ), yml)
  expect_equal(adrg_status(done_qmd)$Status, "Done")
})

test_that("adrg_status isolates check failures so other status items remain visible", {
  sdtm <- withr::local_tempdir()
  saveRDS(data.frame(TSPARMCD = "ONGOSIND", TSVAL = "N"), file.path(sdtm, "ts.rds"))
  qmd <- write_study(c(
    "# Windowing", "",
    "```{r}", "adrgOS::adrg_answer(checks, \"windowing\")", "```", "",
    "# Ongoing", "",
    "```{r}", "adrgOS::adrg_answer(checks, \"ongoing_study\")", "```", "",
    "# Datasets", "",
    "```{r}", "adrgOS::adrg_dataset_sections(study$paths$define, study$datasets)", "```"
  ), c(
    "paths:",
    "  define: no-such-define.xml",
    sprintf("  sdtm: \"%s\"", gsub("\\", "/", sdtm, fixed = TRUE))
  ))

  status <- adrg_status(qmd)
  expect_equal(nrow(status), 3)
  expect_equal(status$Status[status$Section == "1 Windowing"], "To do")
  expect_match(status$Detail[status$Section == "1 Windowing"], "^Could not be checked:")
  expect_equal(status$Status[status$Section == "2 Ongoing"], "To confirm")
  expect_match(status$Detail[status$Section == "2 Ongoing"], "The files suggest: No")
  expect_equal(status$Status[status$Section == "3 Datasets"], "To do")
  expect_match(status$Detail[status$Section == "3 Datasets"], "^Could not be generated:")

  actions <- adrg_actions(qmd)
  expect_equal(as.character(actions$kind[actions$question %in% "windowing"]), "Check")
  expect_equal(as.character(actions$kind[actions$question %in% "ongoing_study"]), "Confirm")
})
