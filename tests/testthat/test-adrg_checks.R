pilot_define <- function() system.file("define.xml", package = "adrgOS")

write_xpt <- function(data, dir, name) {
  haven::write_xpt(data, file.path(dir, paste0(name, ".xpt")))
}

study_data <- function(adsl, dm, env = parent.frame()) {
  adam <- withr::local_tempdir(.local_envir = env)
  sdtm <- withr::local_tempdir(.local_envir = env)
  write_xpt(adsl, adam, "adsl")
  write_xpt(dm, sdtm, "dm")
  list(adam = adam, sdtm = sdtm)
}

answer_of <- function(checks, id) checks$answer[checks$id == id]

test_that("adrg_checks gives no suggestions without inputs", {
  checks <- adrg_checks()
  expect_named(checks, c("id", "section", "question", "answer", "evidence", "confirmed", "prompt"))
  expect_equal(nrow(checks), 10)
  expect_true(all(is.na(checks$answer)))
  expect_true(all(is.na(checks$evidence)))
  expect_true(all(is.na(checks$confirmed)))
})

test_that("adrg_checks compares treatment variables and counts screen failures", {
  dm <- data.frame(
    USUBJID = paste0("S", 1:6),
    ARMCD = c("A", "A", "B", "B", "SCRNFAIL", "SCRNFAIL"),
    ACTARMCD = c("A", "A", "B", "A", "SCRNFAIL", "SCRNFAIL"),
    ACTARM = c("Drug A", "Drug A", "Drug B", "Drug A", "Screen Failure", "Screen Failure"),
    stringsAsFactors = FALSE
  )
  adsl <- data.frame(
    USUBJID = paste0("S", 1:4),
    ARM = c("Drug A", "Drug A", "Drug B", "Drug B"),
    TRT01P = c("Drug A", "Drug A", "Drug B", "Drug B"),
    TRT01A = c("Drug A", "Drug A", "Drug B", "Drug B"),
    stringsAsFactors = FALSE
  )
  dirs <- study_data(adsl, dm)
  checks <- adrg_checks(adam = dirs$adam, sdtm = dirs$sdtm)

  expect_equal(answer_of(checks, "arm_trtp"), "Yes")
  # the actual arm in DM differs from TRT01A for one subject
  expect_equal(answer_of(checks, "actarm_trta"), "No")
  expect_match(checks$evidence[checks$id == "actarm_trta"], "1 of 4 subjects")
  expect_match(checks$evidence[checks$id == "actarm_trta"], "taken from DM")
  expect_equal(answer_of(checks, "screen_failures"), "No")
  expect_match(checks$evidence[checks$id == "screen_failures"], "DM has 6 subjects, of whom 2")
  # checks that need the define.xml give no suggestion
  expect_true(is.na(answer_of(checks, "windowing")))
})

test_that("adrg_checks accepts values that differ in text but map one to one", {
  adsl <- data.frame(
    USUBJID = paste0("S", 1:4),
    ARM = c("Drug A", "Drug A", "Drug B", "Drug B"),
    TRT01P = c("A", "A", "B", "B"),
    ACTARM = c("Drug A", "Drug A", "Drug B", "Drug B"),
    stringsAsFactors = FALSE
  )
  dm <- data.frame(USUBJID = paste0("S", 1:4), ARMCD = c("A", "A", "B", "B"), stringsAsFactors = FALSE)
  dirs <- study_data(adsl, dm)
  checks <- adrg_checks(adam = dirs$adam, sdtm = dirs$sdtm)

  expect_equal(answer_of(checks, "arm_trtp"), "Yes")
  expect_match(checks$evidence[checks$id == "arm_trtp"], "map one to one")
  expect_equal(answer_of(checks, "actarm_trta"), "Not applicable")
  expect_equal(answer_of(checks, "screen_failures"), "No")
})

test_that("adrg_checks reports screen failures that are in ADSL", {
  adsl <- data.frame(USUBJID = paste0("S", 1:3), ARM = c("A", "B", "Screen Failure"), TRT01P = c("A", "B", ""), stringsAsFactors = FALSE)
  dm <- data.frame(USUBJID = paste0("S", 1:3), ARMCD = c("A", "B", "SCRNFAIL"), stringsAsFactors = FALSE)
  dirs <- study_data(adsl, dm)
  checks <- adrg_checks(adam = dirs$adam, sdtm = dirs$sdtm)
  expect_equal(answer_of(checks, "screen_failures"), "Yes")
  expect_match(checks$evidence[checks$id == "screen_failures"], "includes 1 of them")
})

test_that("adrg_checks reads windowing, grouping and imputation from the define", {
  checks <- adrg_checks(define = pilot_define())
  expect_equal(answer_of(checks, "windowing"), "Yes")
  expect_match(checks$evidence[checks$id == "windowing"], "ADADAS (AWRANGE", fixed = TRUE)
  expect_equal(answer_of(checks, "treatment_grouping"), "No")
  # imputation flags are evidence only: the files cannot say the rules match
  expect_true(is.na(answer_of(checks, "date_imputation")))
  expect_match(checks$evidence[checks$id == "date_imputation"], "ADAE (ASTDTF)", fixed = TRUE)
  expect_true(is.na(answer_of(checks, "arm_trtp")))
})

test_that("adrg_checks keeps confirmed answers beside the suggestions", {
  checks <- adrg_checks(define = pilot_define(), answers = list(windowing = "Yes. Windows are in the SAP."))
  expect_equal(checks$confirmed[checks$id == "windowing"], "Yes. Windows are in the SAP.")
  expect_equal(answer_of(checks, "windowing"), "Yes")
})

test_that("adrg_answer prints the confirmed answer, the suggestion or the prompt", {
  blank <- adrg_checks()
  expect_equal(
    as.character(adrg_answer(blank, "windowing")),
    "\n\\<Yes/No\\> (insert additional text here)\n"
  )
  expect_match(as.character(adrg_answer(blank, "arm_trtp")), "mapping table or a figure", fixed = TRUE)

  checks <- adrg_checks(define = pilot_define())
  expect_match(as.character(adrg_answer(checks, "windowing")), "*Suggested answer, to confirm:* Yes. Analysis window", fixed = TRUE)
  evidence_only <- as.character(adrg_answer(checks, "date_imputation"))
  expect_match(evidence_only, "\\<Yes/No\\>", fixed = TRUE)
  expect_match(evidence_only, "*Evidence from the study files, to help answer:*", fixed = TRUE)

  confirmed <- adrg_checks(define = pilot_define(), answers = list(windowing = "Yes. Confirmed."))
  expect_equal(as.character(adrg_answer(confirmed, "windowing")), "\nYes. Confirmed.\n")
  expect_error(adrg_answer(checks, "nope"), "Unknown question id")
})

test_that("adrg_conformance_inputs builds the template rows", {
  blank <- adrg_conformance_inputs()
  expect_named(blank, c("Content", "Software Name and Version", "Version of Validation Rules"))
  expect_equal(blank$Content, c("Datasets", "Define-XML"))
  expect_equal(unique(unlist(blank[, 2:3])), "")

  filled <- adrg_conformance_inputs(list(
    datasets = list(software = "Validator 1.0", rules = "ADaM-IG 1.1"),
    define = list(software = "Validator 1.0")
  ))
  expect_equal(filled[[2]], c("Validator 1.0", "Validator 1.0"))
  expect_equal(filled[[3]], c("ADaM-IG 1.1", ""))
})

test_that("adrg_issues gives an empty table without a report", {
  result <- adrg_issues()
  expect_equal(nrow(result), 0)
  expect_named(result, c(
    "Rule ID", "Diagnostic Message", "Severity", "Dataset", "Count (Issue Rate)", "Explanation"
  ))
})

test_that("adrg_issues reads a CSV issue summary and adds explanations", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(
    "Source,Pinnacle 21 ID,Message,Severity,Found",
    "adsl,AD1012,Secondary custom variable without primary,Warning,1",
    "adae,AD1012,Secondary custom variable without primary,Warning,2",
    "adae,AD0258,\"Record key, not unique\",Error,3",
    ",,,,"
  ), file)

  result <- adrg_issues(file, list(AD1012 = "Sponsor extension.", AD0258.ADAE = "Known duplicates."))
  expect_equal(nrow(result), 3)
  expect_equal(result$`Rule ID`, c("AD1012", "AD1012", "AD0258"))
  expect_equal(result$Dataset, c("ADSL", "ADAE", "ADAE"))
  expect_equal(result$`Count (Issue Rate)`, c("1", "2", "3"))
  expect_equal(result$`Diagnostic Message`[3], "Record key, not unique")
  expect_equal(result$Explanation, c("Sponsor extension.", "Sponsor extension.", "Known duplicates."))

  # an explanation for one dataset wins over one for the rule
  specific <- adrg_issues(file, list(AD1012 = "General.", AD1012.ADSL = "Specific."))
  expect_equal(specific$Explanation, c("Specific.", "General.", ""))
})

test_that("adrg_issues shows the issue rate when the report has one", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Rule ID,Diagnostic Message,Dataset,Count,Issue Rate", "AD1,Message,ADSL,1,50.00%"), file)
  result <- adrg_issues(file)
  expect_equal(result$`Count (Issue Rate)`, "1 (50.00%)")
  expect_equal(result$Severity, "")
})

test_that("adrg_issues explains what is wrong with a report it cannot read", {
  file <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Rule ID,Dataset,Count", "AD1,ADSL,1"), file)
  expect_error(adrg_issues(file), "no column for 'message'")
  expect_error(adrg_issues(file.path(dirname(file), "missing.csv")), "not found")
})

test_that("adrg_issues reads the issue summary sheet of an Excel report", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  file <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(
    `Dataset Summary` = data.frame(Dataset = "ADSL"),
    `Issue Summary` = data.frame(
      Source = "ADSL", `Pinnacle 21 ID` = "AD1012", Message = "Message", Severity = "Warning", Found = 1,
      check.names = FALSE
    )
  ), file)
  result <- adrg_issues(file)
  expect_equal(result$`Rule ID`, "AD1012")
  expect_equal(result$`Count (Issue Rate)`, "1")
  expect_error(adrg_issues(file, sheet = "Nope"), "Sheet 'Nope' not found")
})
