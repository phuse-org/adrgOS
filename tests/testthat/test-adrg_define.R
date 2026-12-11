fixture <- function(...) testthat::test_path("fixtures", ...)
pilot_define <- function() system.file("define.xml", package = "adrgOS")

test_that("adrg_standards gives the blank template rows without inputs", {
  result <- adrg_standards()
  expect_named(result, c("Standard or Dictionary", "Versions Used"))
  expect_equal(nrow(result), 9)
  expect_equal(result$`Versions Used`[8], "Initial:\n\nFinal:")
  expect_equal(unique(result$`Versions Used`[-8]), "")
})

test_that("adrg_standards reads a Define-XML 2.0 file", {
  result <- adrg_standards(pilot_define())
  values <- stats::setNames(result$`Versions Used`, result$`Standard or Dictionary`)
  expect_equal(values[["ADaM"]], "ADaM-IG 1.1")
  expect_equal(values[["Data Definitions"]], "Define-XML 2.0.0")
  expect_equal(values[["Medical Events Dictionary"]], "MedDRA 8.0")
  # Define-XML 2.0 does not record controlled terminology versions
  expect_equal(values[["ADaM Controlled Terminology"]], "")
  expect_equal(values[["SDTM"]], "")
})

test_that("adrg_standards reads controlled terminology and dictionaries from Define-XML 2.1", {
  result <- adrg_standards(fixture("define21.xml"), fixture("define21.xml"))
  values <- stats::setNames(result$`Versions Used`, result$`Standard or Dictionary`)
  expect_equal(values[["ADaM"]], "ADaMIG 1.3")
  expect_equal(values[["SDTM"]], "")
  expect_equal(values[["ADaM Controlled Terminology"]], "CDISC/NCI 2023-03-31")
  expect_equal(values[["SDTM Controlled Terminology"]], "CDISC/NCI 2023-06-30")
  expect_equal(values[["Data Definitions"]], "Define-XML 2.1.0")
  expect_equal(values[["Medications Dictionary"]], "WHODrug GLOBAL B3 March 2023")
  # the same dictionary in both files is listed once
  expect_equal(values[["Medical Events Dictionary"]], "MedDRA 26.0")
})

test_that("adrg_standards lets settings fill and replace rows", {
  result <- adrg_standards(
    pilot_define(),
    standards = list(adam = "ADaM-IG v1.1; ADaM v2.1", taug = "Not applicable", unknown = "x")
  )
  values <- stats::setNames(result$`Versions Used`, result$`Standard or Dictionary`)
  expect_equal(values[["ADaM"]], "ADaM-IG v1.1; ADaM v2.1")
  expect_equal(values[["TAUG (if applicable)"]], "Not applicable")
  expect_equal(nrow(result), 9)
  expect_error(adrg_standards(fixture("missing.xml")), "not found")
})

test_that("adrg_core_variables gives the blank template rows without a define", {
  result <- adrg_core_variables()
  expect_named(result, c("Variable Name", "Variable Description"))
  expect_equal(result$`Variable Name`[1:2], c("STUDYID", "USUBJID"))
  expect_equal(nrow(result), 4)
})

test_that("adrg_core_variables lists ADSL variables found in most datasets", {
  result <- adrg_core_variables(pilot_define())
  expect_equal(result$`Variable Name`, c(
    "STUDYID", "USUBJID", "SITEID", "TRTSDT", "TRTEDT", "AGE",
    "AGEGR1", "AGEGR1N", "RACE", "RACEN", "SEX", "SAFFL"
  ))
  expect_equal(result$`Variable Description`[2], "Unique Subject Identifier")

  # a lower threshold lists more variables, a higher one fewer
  expect_gt(nrow(adrg_core_variables(pilot_define(), min_share = 0)), nrow(result))
  expect_lt(nrow(adrg_core_variables(pilot_define(), min_share = 0.75)), nrow(result))
})

test_that("adrg_datasets gives the blank template rows without a define", {
  result <- adrg_datasets()
  expect_equal(ncol(result), 6)
  expect_equal(result$Class, c("ADSL", "OCCDS", ""))
  expect_match(result[[1]][1], "[ADSL](#sec-adsl) - Subject Level Analysis Dataset", fixed = TRUE)
  expect_equal(result[[1]][3], "")
})

test_that("adrg_datasets reads datasets, labels and classes from the define", {
  result <- adrg_datasets(
    pilot_define(),
    list(ADADAS = list(purpose = "E", primary = TRUE), ADAE = list(purpose = "S", other = TRUE))
  )
  rownames(result) <- sub("^\\[([A-Z]+)\\].*", "\\1", result[[1]])
  expect_setequal(rownames(result), c("ADSL", "ADADAS", "ADLBC", "ADTTE", "ADAE"))
  expect_equal(result["ADSL", "Class"], "ADSL")
  expect_equal(result["ADADAS", "Class"], "BDS")
  expect_equal(result["ADSL", "Baseline or other participant characteristics"], "X")
  expect_equal(result["ADADAS", "Efficacy (E) / Safety (S) / Immunogenicity (I)"], "E")
  expect_equal(result["ADADAS", "Primary Objective"], "X")
  expect_equal(result["ADAE", "Other"], "X")
  expect_equal(result["ADLBC", "Primary Objective"], "")
  expect_match(result["ADTTE", 1], "(#sec-adtte) - AE Time To 1st Derm. Event Analysis", fixed = TRUE)
})

test_that("adrg_datasets reads the class element of Define-XML 2.1", {
  result <- adrg_datasets(fixture("define21.xml"))
  expect_equal(result$Class, c("ADSL", "OCCDS"))
})

test_that("adrg_data_dependencies lists the analysis datasets each program reads", {
  dir <- withr::local_tempdir()
  writeLines("dm <- haven::read_xpt('dm.xpt')", file.path(dir, "adsl.r"))
  writeLines(c("adsl <- haven::read_xpt('adsl.xpt')", "ae <- haven::read_xpt('ae.xpt')"), file.path(dir, "adae.r"))
  writeLines(
    c("adae <- haven::read_xpt('adae.xpt')", "adsl <- haven::read_xpt('adsl.xpt')", "x <- readRDS('adtte.rds')"),
    file.path(dir, "adtte.r")
  )
  writeLines("adsl <- haven::read_xpt('adsl.xpt')", file.path(dir, "tlf-demog.r"))

  result <- adrg_data_dependencies(dir)
  expect_named(result, c("Analysis Dataset", "Dependent on Following Analysis Datasets"))
  # ADSL reads no analysis dataset, and a dataset does not depend on itself
  expect_equal(result$`Analysis Dataset`, c("ADAE", "ADTTE"))
  expect_equal(result$`Dependent on Following Analysis Datasets`, c("ADSL", "ADSL, ADAE"))
  expect_equal(nrow(adrg_data_dependencies(NULL)), 0)
})

test_that("adrg_table prints text in place of an empty table when asked", {
  empty <- adrg_table(adrg_data_dependencies(NULL), empty_text = "(insert your text here)")
  expect_equal(as.character(empty), "\n(insert your text here)\n")
})

test_that("adrg_table uses a grid table for cells with several paragraphs", {
  table <- adrg_table(adrg_standards(), widths = c(40, 60))
  lines <- strsplit(table, "\n", fixed = TRUE)[[1]]
  expect_true(any(grepl("^\\+=+\\+=+\\+$", lines)))
  expect_true(any(grepl("| Initial:", lines, fixed = TRUE)))
  expect_true(any(grepl("| Final:", lines, fixed = TRUE)))
  # every line of the table has the same width
  expect_length(unique(nchar(lines[nzchar(lines)])), 1)

  wrapped <- adrg_table(
    data.frame(A = "one two three four five six seven eight nine ten\n\nsecond", B = "x"),
    widths = c(20, 80)
  )
  expect_gt(length(strsplit(wrapped, "\n", fixed = TRUE)[[1]]), 8)
})
