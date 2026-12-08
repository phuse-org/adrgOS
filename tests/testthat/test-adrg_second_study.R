# Behaviour added after running adrgOS on a second study: a uvr lockfile,
# Parquet datasets, one define.xml for tabulation and analysis data, programs
# in subfolders and a Pinnacle 21 Excel report.

fixture <- function(...) testthat::test_path("fixtures", ...)

write_uvr_lock <- function(env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".lock", .local_envir = env)
  writeLines(c(
    "[r]", "version = \"4.5.1\"", "",
    "[[package]]", "name = \"dplyr\"", "version = \"1.1.4\"", "source = \"cran\"",
    "requires = [", "    \"rlang\",", "    \"rlang\",", "    \"utils\",", "]", "",
    "[[package]]", "name = \"rlang\"", "version = \"1.1.6\"", "source = \"cran\"", "",
    "[[package]]", "name = \"inhouse\"", "version = \"0.1.0\"", "source = \"github\"", "requires = [\"dplyr\"]"
  ), file)
  file
}

test_that("a uvr lockfile is read like an renv lockfile", {
  lock <- read_lock(write_uvr_lock())
  expect_equal(lock$Tool, "uvr")
  expect_equal(lock$R$Version, "4.5.1")
  expect_named(lock$Packages, c("dplyr", "rlang", "inhouse"))
  expect_equal(lock$Packages$dplyr$Version, "1.1.4")
  expect_equal(unlist(lock$Packages$dplyr$Requirements), c("rlang", "utils"))
  expect_equal(unlist(lock$Packages$inhouse$Requirements), "dplyr")
  expect_null(lock$Packages$rlang$Requirements[1][[1]])

  expect_equal(read_lock(fixture("renv.lock"))$Tool, "renv")
  bad <- withr::local_tempfile()
  writeLines("not a lockfile", bad)
  expect_error(read_lock(bad), "format not recognised")
})

test_that("the software and package tables are built from a uvr lockfile", {
  lock <- write_uvr_lock()
  environment <- adrg_environment(lock)
  expect_equal(environment$Value[3], "R 4.5.1")
  expect_equal(environment$Value[5], "uvr")

  dir <- withr::local_tempdir()
  writeLines(c("library(dplyr)", "inhouse::f()", "utils::head(x)"), file.path(dir, "adsl.R"))
  packages <- adrg_packages(dir, lock)
  # base packages such as utils are not listed
  expect_equal(packages[[1]], c("dplyr", "inhouse"))
  expect_equal(packages[[2]], c("1.1.4", "0.1.0"))
  expect_equal(packages$Dependencies, c("rlang", "dplyr"))
  expect_equal(packages[[5]], c("Open-Source", "Proprietary"))
})

test_that("programs are found in subfolders and their written dataset is reported", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "adam"))
  dir.create(file.path(dir, "tfl"))
  writeLines(
    c("dm <- arrow::read_parquet(file.path(SDTM, 'dm.parquet'))", "arrow::write_parquet(adsl, file.path(ADAM, 'adsl.parquet'))"),
    file.path(dir, "adam", "adsl.R")
  )
  writeLines(
    c("adsl <- arrow::read_parquet('adsl.parquet')", "write.csv(log, 'log.csv')", "haven::write_xpt(adae, 'adae.xpt')"),
    file.path(dir, "adam", "adae.R")
  )
  writeLines("adsl <- haven::read_xpt('adsl.xpt')", file.path(dir, "adam", "advs.R"))
  writeLines(
    c("adsl <- load_adam(\"adsl\") |> dplyr::filter(SEX == \"F\")", "adae <- load_adam('adae')", "save_output(x, \"adtte\")"),
    file.path(dir, "tfl", "t_ae_01.R")
  )

  programs <- adrg_dataset_programs(dir)
  expect_equal(programs$`Program Name`, c("adae.R", "adsl.R", "advs.R"))
  # the file named after the program; .xpt when the program writes none
  expect_equal(programs$Output, c("adae.xpt", "adsl.parquet", "advs.xpt"))

  # a dataset named without an extension counts when given straight to a reader
  expect_equal(adrg_program_inputs(file.path(dir, "tfl", "t_ae_01.R")), c("ADSL", "ADAE"))
  outputs <- suppressWarnings(adrg_output_programs(dir, "^t_.*[.]R$"))
  expect_equal(outputs$`Input Dataset`, "ADSL, ADAE")
  expect_equal(adrg_data_dependencies(dir)$`Analysis Dataset`, c("ADAE", "ADVS"))
})

test_that("a define.xml for both tabulation and analysis data is read for its analysis part", {
  define <- withr::local_tempfile(fileext = ".xml")
  xml <- readLines(fixture("define21.xml"))
  xml <- sub("Purpose=\"Analysis\" def:Structure=\"One record per event\"", "Purpose=\"Tabulation\" def:Structure=\"One record per event\"", xml, fixed = TRUE)
  xml <- sub("Name=\"ADAE\" Repeating", "Name=\"AE\" Repeating", xml, fixed = TRUE)
  xml <- sub(
    "<def:Standard OID=\"STD.1\"",
    "<def:Standard OID=\"STD.0\" Name=\"SDTMIG\" Type=\"IG\" PublishingSet=\"SDTM\" Version=\"3.4\" Status=\"Final\"/>\n<def:Standard OID=\"STD.1\" PublishingSet=\"ADaM\"",
    xml, fixed = TRUE
  )
  writeLines(xml, define)

  datasets <- adrg_datasets(define)
  expect_equal(nrow(datasets), 1)
  expect_match(datasets[[1]], "ADSL", fixed = TRUE)

  standards <- adrg_standards(define)
  values <- stats::setNames(standards$`Versions Used`, standards$`Standard or Dictionary`)
  # Define-XML 2.1 lists the standards; one file can give both
  expect_equal(values[["SDTM"]], "SDTMIG 3.4")
  expect_equal(values[["ADaM"]], "ADaMIG 1.3")
  expect_equal(values[["SDTM Controlled Terminology"]], "CDISC/NCI 2023-06-30")
})

test_that("dataset links follow the sections that exist", {
  define <- system.file("define.xml", package = "adrgOS")
  linked <- adrg_datasets(define, sections = c("sec-adsl", "sec-adae"))[[1]]
  expect_match(linked[grepl("ADSL", linked)], "[ADSL](#sec-adsl) - ", fixed = TRUE)
  expect_match(linked[grepl("ADLBC", linked)], "^ADLBC - ")
  # outside a render every dataset is linked
  expect_true(all(grepl("^\\[", adrg_datasets(define)[[1]])))
})

test_that("checks read Parquet datasets and give no answer on windowing without evidence", {
  skip_if_not_installed("arrow")
  adam <- withr::local_tempdir()
  sdtm <- withr::local_tempdir()
  arrow::write_parquet(
    data.frame(USUBJID = c("1", "2"), ARM = c("A", "B"), TRT01P = c("A", "B"), stringsAsFactors = FALSE),
    file.path(adam, "adsl.parquet")
  )
  arrow::write_parquet(
    data.frame(USUBJID = c("1", "2"), ARMCD = c("A", "B"), stringsAsFactors = FALSE),
    file.path(sdtm, "dm.parquet")
  )
  checks <- adrg_checks(define = fixture("define21.xml"), adam = adam, sdtm = sdtm)
  expect_equal(checks$answer[checks$id == "arm_trtp"], "Yes")
  expect_equal(checks$answer[checks$id == "screen_failures"], "No")
  # no analysis window variables is not proof that no windowing was done
  expect_true(is.na(checks$answer[checks$id == "windowing"]))
  expect_match(checks$evidence[checks$id == "windowing"], "may still have been applied")
})

test_that("a Pinnacle 21 Excel report is read below its title rows", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  report <- withr::local_tempfile(fileext = ".xlsx")
  summary <- data.frame(a = c(
    "Pinnacle 21 Validator Report", NA,
    "Configuration: C:\\configs\\2508.1\\ADaM-IG 1.3 (FDA).xml", "Software Version: 1.0.8",
    "Validation Engine Name: FDA 2508.1"
  ))
  issues <- data.frame(
    a = c("Pinnacle 21 Validator Report", NA, "Issue Summary", "Source", "ADSL", NA, NA, "ADAE", NA),
    b = c(NA, NA, NA, "Pinnacle 21 ID", NA, "AD0001", "AD0002", NA, "AD0001"),
    c = c(NA, NA, NA, "Message", NA, "First message", "Second message", NA, "First message"),
    d = c(NA, NA, NA, "Severity", NA, "Warning", "Error", NA, "Warning"),
    e = c(NA, NA, NA, "Found", NA, "1.0", "12.0", NA, "3.0")
  )
  writexl::write_xlsx(list(`Validation Summary` = summary, `Issue Summary` = issues), report, col_names = FALSE)

  result <- adrg_issues(report, list(AD0001.ADAE = "Explained."))
  expect_equal(result$`Rule ID`, c("AD0001", "AD0002", "AD0001"))
  # the dataset is named once, on a row above its issues
  expect_equal(result$Dataset, c("ADSL", "ADSL", "ADAE"))
  expect_equal(result$`Count (Issue Rate)`, c("1", "12", "3"))
  expect_equal(result$Explanation, c("", "", "Explained."))

  inputs <- adrg_conformance_inputs(report = report)
  expect_equal(inputs[[2]], c("Pinnacle 21 Validator, version 1.0.8, validation engine FDA 2508.1", ""))
  expect_equal(inputs[[3]], c("ADaM-IG 1.3 (FDA)", ""))
  # settings replace what the report says
  inputs <- adrg_conformance_inputs(list(datasets = list(rules = "Other")), report)
  expect_equal(inputs[[3]], c("Other", ""))
  # a CSV issue summary has no summary sheet
  expect_equal(adrg_conformance_inputs(report = fixture("renv.lock"))[[2]], c("", ""))
})

test_that("adrg_estimands builds the Section 3.1 table from settings", {
  blank <- adrg_estimands()
  expect_named(blank, c("Estimand/ Estimator ID", "Descriptor", "Description"))
  expect_equal(nrow(blank), 0)
  expect_equal(nrow(adrg_estimands(NULL)), 0)

  listed <- adrg_estimands(list(
    list(id = "E1", descriptor = "OS, primary", description = c("Population: ITT", "Variable: death")),
    list(id = "E2", descriptor = "PFS")
  ))
  expect_equal(listed[[1]], c("E1", "E2"))
  expect_equal(listed$Descriptor, c("OS, primary", "PFS"))
  # several lines become paragraphs of one cell
  expect_equal(listed$Description, c("Population: ITT\n\nVariable: death", ""))
  expect_match(as.character(adrg_table(listed)), "| Variable: death", fixed = TRUE)

  named <- adrg_estimands(list(E1 = list(descriptor = "OS"), E9 = list(id = "E1a", descriptor = "RMST")))
  expect_equal(named[[1]], c("E1", "E1a"))
})

test_that("adrg_status asks for the estimands until they are listed", {
  dir <- withr::local_tempdir()
  qmd <- file.path(dir, "adrg.qmd")
  writeLines(c("# Estimands", "", "```{r}", "adrgOS::adrg_table(adrgOS::adrg_estimands(study$estimands))", "```"), qmd)
  writeLines("estimands:", file.path(dir, "adrg.yml"))
  status <- adrg_status(qmd)
  expect_equal(status$Status, "To do")
  expect_match(status$Detail, "List the estimands under `estimands:`", fixed = TRUE)

  writeLines(c("estimands:", "  - id: E1", "    descriptor: OS", "  - id: E2", "    descriptor: PFS", "    description: Hazard ratio"), file.path(dir, "adrg.yml"))
  status <- adrg_status(qmd)
  expect_equal(status$Status, "To do")
  expect_match(status$Detail, "1 of 2 rows incomplete (E1)", fixed = TRUE)

  writeLines(c("estimands:", "  - id: E1", "    descriptor: OS", "    description: Hazard ratio"), file.path(dir, "adrg.yml"))
  expect_equal(adrg_status(qmd)$Status, "Done")
})

test_that("the functions the template replaced are deprecated", {
  expect_warning(try(list_r_packages(), silent = TRUE), "adrg_packages", class = "deprecatedWarning")
  dir <- withr::local_tempdir()
  writeLines("adsl <- dplyr::mutate(dm, AGE = 1)", file.path(dir, "adsl.R"))
  expect_warning(
    try(utils::capture.output(list_adam_pgms(dir)), silent = TRUE),
    "adrg_dataset_programs",
    class = "deprecatedWarning"
  )
})
