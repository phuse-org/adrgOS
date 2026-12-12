fixture <- function(...) testthat::test_path("fixtures", ...)

# A small study: two dataset programs, two output programs and its datasets.
local_study <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "programs"))
  dir.create(file.path(dir, "adam"))
  dir.create(file.path(dir, "sdtm"))
  writeLines(c(
    'dm <- haven::read_xpt("sdtm/dm.xpt")',
    'ex <- haven::read_xpt("sdtm/ex.xpt")',
    'haven::write_xpt(adsl, "adam/adsl.xpt")'
  ), file.path(dir, "programs", "adsl.R"))
  writeLines(c(
    'adsl <- haven::read_xpt("adam/adsl.xpt")',
    'ae <- haven::read_xpt("sdtm/ae.xpt")',
    'saveRDS(work, "adam/ae_work.rds")',
    'haven::write_xpt(adae, "adam/adae.xpt")'
  ), file.path(dir, "programs", "adae.R"))
  writeLines(c(
    'adsl <- haven::read_xpt("adam/adsl.xpt")',
    "dplyr::count(adsl, TRT01P)"
  ), file.path(dir, "programs", "tlf-demog.R"))
  writeLines(c(
    'adae <- haven::read_xpt("adam/adae.xpt")',
    "dplyr::count(adae, TRT01A, TRTAN)"
  ), file.path(dir, "programs", "tlf-ae.R"))
  saveRDS(
    data.frame(USUBJID = c("1", "2", "3"), VISIT = c("WEEK 2", "UNSCHEDULED 2.1", "WEEK 4")),
    file.path(dir, "adam", "advs.rds")
  )
  saveRDS(data.frame(USUBJID = c("1", "2")), file.path(dir, "adam", "adsl.rds"))
  saveRDS(
    data.frame(
      TSPARMCD = c("TITLE", "ONGOSIND"),
      TSVAL = c("A Study of Drug X", "N")
    ),
    file.path(dir, "sdtm", "ts.rds")
  )
  dir
}

test_that("read_define reads the protocol, key variables and dataset comments", {
  define <- read_define(fixture("define21.xml"))
  expect_equal(define$protocol, "TEST")
  adae <- define$datasets[define$datasets$name == "ADAE", ]
  expect_equal(adae$keys, "USUBJID, AESEQ")
  expect_equal(adae$comment, "Treatment-emergent events only.")
  adsl <- define$datasets[define$datasets$name == "ADSL", ]
  expect_equal(adsl$keys, "")
  expect_equal(adsl$comment, "")
})

test_that("adrg_protocol fills what the files record", {
  blank <- adrg_protocol()
  expect_s3_class(blank, "knit_asis")
  expect_match(blank, "Protocol Number:\n\nProtocol Title:\n\nProtocol Versions:\n", fixed = TRUE)

  study <- local_study()
  filled <- adrg_protocol(fixture("define21.xml"), file.path(study, "sdtm"))
  expect_match(filled, "Protocol Number: TEST\n", fixed = TRUE)
  expect_match(filled, "Protocol Title: A Study of Drug X\n", fixed = TRUE)
  expect_equal(attr(filled, "values")$versions, "")

  given <- adrg_protocol(
    fixture("define21.xml"), file.path(study, "sdtm"),
    list(number = "ABC-123", versions = c("Version 1.0", "Amendment 1"))
  )
  expect_match(given, "Protocol Number: ABC-123\n", fixed = TRUE)
  expect_match(given, "Protocol Versions: Version 1.0; Amendment 1\n", fixed = TRUE)
})

test_that("adrg_source_data lists the source data each dataset program reads", {
  blank <- adrg_source_data()
  expect_named(blank, c("Analysis Dataset", "Source Data Used"))
  expect_equal(nrow(blank), 0)

  study <- local_study()
  result <- adrg_source_data(file.path(study, "programs"))
  expect_equal(result[[1]], c("ADAE", "ADSL"))
  # ADSL is an analysis dataset, so it is not source data of ADAE
  expect_equal(result[[2]], c("AE", "DM, EX"))
})

test_that("adrg_dataset_sections writes a section per analysis dataset", {
  blank <- adrg_dataset_sections()
  expect_match(blank, "### ADSL - Subject Level Analysis Dataset {#sec-adsl}", fixed = TRUE)
  expect_match(blank, "(insert date imputation rules if applicable)", fixed = TRUE)

  text <- adrg_dataset_sections(
    fixture("define21.xml"),
    list(ADSL = list(description = "One record for each randomised subject.", date_imputation = "None."))
  )
  expect_match(text, "### ADSL - Subject-Level Analysis Dataset {#sec-adsl}", fixed = TRUE)
  expect_match(text, "Structure: One record per subject.\n\nOne record for each randomised subject.\n\nNone.", fixed = TRUE)
  expect_match(text, "### ADAE - Adverse Events Analysis Dataset {#sec-adae}", fixed = TRUE)
  expect_match(
    text,
    "Key variables: USUBJID, AESEQ.\n\nTreatment-emergent events only.\n\n(insert your text here)",
    fixed = TRUE
  )
  expect_match(adrg_dataset_sections(fixture("define21.xml"), level = 2), "\n## ADSL - ", fixed = TRUE)
})

test_that("adrg_checks reads the programs, the datasets and the TS dataset", {
  study <- local_study()
  checks <- adrg_checks(
    adam = file.path(study, "adam"), sdtm = file.path(study, "sdtm"),
    programs = file.path(study, "programs")
  )
  row <- function(id) checks[checks$id == id, ]

  expect_equal(row("planned_actual")$answer, "Yes")
  expect_match(
    row("planned_actual")$evidence,
    "Of 2 output programs, 1 refer to planned treatment variables (TRT01P) and 1 to actual treatment variables (TRT01A, TRTA).",
    fixed = TRUE
  )
  # evidence only: the files do not show whether the records are analysed
  expect_true(is.na(row("unscheduled_visits")$answer))
  expect_match(row("unscheduled_visits")$evidence, "ADVS (1 records)", fixed = TRUE)
  expect_true(is.na(row("intermediate_datasets")$answer))
  expect_match(row("intermediate_datasets")$evidence, "ae_work.rds (adae.R)", fixed = TRUE)
  expect_equal(row("ongoing_study")$answer, "No")
  expect_match(row("ongoing_study")$evidence, "ONGOSIND = N", fixed = TRUE)
})

test_that("the new checks say when nothing is found", {
  dir <- withr::local_tempdir()
  writeLines('haven::write_xpt(adsl, "adsl.xpt")', file.path(dir, "adsl.R"))
  writeLines("summary(adsl$AGE)", file.path(dir, "tlf-age.R"))
  saveRDS(data.frame(USUBJID = "1", AVISIT = "Week 2"), file.path(dir, "advs.rds"))
  saveRDS(data.frame(TSPARMCD = "TITLE", TSVAL = "A Study"), file.path(dir, "ts.rds"))
  checks <- adrg_checks(adam = dir, sdtm = dir, programs = dir)
  row <- function(id) checks[checks$id == id, ]

  expect_true(is.na(row("planned_actual")$answer))
  expect_match(row("unscheduled_visits")$evidence, "No records with an unscheduled visit name", fixed = TRUE)
  expect_match(row("intermediate_datasets")$evidence, "write no data files other than", fixed = TRUE)
  expect_true(is.na(row("ongoing_study")$answer))
  expect_match(row("ongoing_study")$evidence, "no ongoing study indicator", fixed = TRUE)
})

test_that("package descriptions come from the lockfile or the installed package", {
  expect_equal(package_title("anything", list(Title = "A  title\n  on two lines")), "A title on two lines")
  expect_equal(package_title("stats", list()), "The R Stats Package")
  expect_equal(package_title("notapackagethatexists", list()), "")
})

test_that("adrg_status reports the protocol and the dataset sections", {
  study <- local_study()
  qmd <- file.path(study, "adrg.qmd")
  writeLines(c(
    "# Protocol", "", "```{r}",
    "adrgOS::adrg_protocol(study$paths$define, study$paths$sdtm, study$protocol)", "```", "",
    "# Datasets", "", "```{r}",
    "adrgOS::adrg_table(adrgOS::adrg_datasets(study$paths$define, study$datasets))", "```", "", "```{r}",
    "adrgOS::adrg_dataset_sections(study$paths$define, study$datasets)", "```"
  ), qmd)
  file.copy(fixture("define21.xml"), file.path(study, "define.xml"))
  yml <- c("paths:", "  define: define.xml", "  sdtm: sdtm")
  writeLines(yml, file.path(study, "adrg.yml"))

  status <- adrg_status(qmd)
  item <- function(name) status[status$Item == name, ]
  expect_equal(item("Protocol number, title and versions")$Status, "To do")
  expect_match(item("Protocol number, title and versions")$Detail, "Not known: versions.", fixed = TRUE)
  expect_equal(item("Sections that describe each dataset")$Status, "To do")
  expect_match(item("Sections that describe each dataset")$Detail, "2 of 2 datasets have no description", fixed = TRUE)
  # the generated sections exist, so the inventory table does not ask for them
  expect_false(any(grepl("no section", status$Detail)))

  writeLines(c(
    yml, "protocol:", "  versions: Version 1.0", "datasets:",
    "  ADSL:", "    description: Subjects.", "    primary: true", "    efficacy: true", "    safety: true",
    "  ADAE:", "    description: Events.", "    safety: true"
  ), file.path(study, "adrg.yml"))
  status <- adrg_status(qmd)
  status_of_item <- function(name) status$Status[status$Item == name]
  expect_equal(status_of_item("Protocol number, title and versions"), "Done")
  # missing date_imputation still renders a template prompt, so sections stay open
  expect_equal(status_of_item("Sections that describe each dataset"), "To do")
  expect_match(status$Detail[status$Item == "Sections that describe each dataset"], "date imputation rules")
  actions <- adrg_actions(qmd)
  expect_equal(actions$setting[actions$title == "Sections that describe each dataset"], "datasets")

  writeLines(c(
    yml, "protocol:", "  versions: Version 1.0", "datasets:",
    "  ADSL:", "    description: Subjects.", "    date_imputation: Not applicable.",
    "    primary: true", "    efficacy: true", "    safety: true",
    "  ADAE:", "    description: Events.", "    date_imputation: Partial start dates imputed to day 01.",
    "    safety: true"
  ), file.path(study, "adrg.yml"))
  status <- adrg_status(qmd)
  expect_equal(status$Status[status$Item == "Sections that describe each dataset"], "Done")
})

test_that("text in Windows-1252 is read as UTF-8", {
  sdtm <- withr::local_tempdir()
  title <- paste0("Mild to Moderate Alzheimer", rawToChar(as.raw(0x92)), "s Disease")
  saveRDS(data.frame(TSPARMCD = "TITLE", TSVAL = title), file.path(sdtm, "ts.rds"))
  values <- attr(adrg_protocol(sdtm = sdtm), "values")
  expect_equal(values$title, "Mild to Moderate Alzheimer’s Disease")
  expect_true(validUTF8(values$title))
})

test_that("read_dataset selects requested columns on xpt and warns on duplicate formats", {
  adam <- withr::local_tempdir()
  haven::write_xpt(data.frame(USUBJID = "1", EXTRA = "x"), file.path(adam, "adsl.xpt"))
  haven::write_xpt(
    data.frame(USUBJID = c("1", "2"), VISIT = c("WEEK 1", "UNSCHEDULED 1"), EXTRA = c("a", "b")),
    file.path(adam, "advs.xpt")
  )
  saveRDS(data.frame(USUBJID = "1", VISIT = "UNSCHEDULED 1"), file.path(adam, "advs.rds"))

  expect_equal(ncol(read_dataset(adam, "adsl", cols = c("VISIT", "AVISIT"))), 0)
  expect_warning(
    advs <- read_dataset(adam, "advs", cols = c("VISIT", "AVISIT")),
    "Multiple files found for dataset 'advs'"
  )
  expect_equal(names(advs), "VISIT")

  expect_warning(check <- check_unscheduled_visits(adam), "Multiple files found for dataset 'advs'")
  # ADVS is reported once even though both .rds and .xpt exist
  expect_equal(length(gregexpr("ADVS", check$evidence, fixed = TRUE)[[1]]), 1)
})
