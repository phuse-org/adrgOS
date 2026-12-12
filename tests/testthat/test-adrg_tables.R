fixture <- function(...) testthat::test_path("fixtures", ...)

test_that("adrg_program_packages finds attached and namespaced packages", {
  expect_equal(
    adrg_program_packages(fixture("programs", "adsl.r")),
    c("dplyr", "haven", "mylocalutils", "tidyr")
  )
})

test_that("adrg_program_packages ignores comments and strings", {
  packages <- adrg_program_packages(fixture("programs", "adsl.r"))
  expect_false("commentedout" %in% packages)
  expect_false("notapackage" %in% packages)
})

test_that("adrg_program_packages extracts named and reordered package arguments", {
  prog <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    'library(package = "dplyr")',
    "library(package = tidyr)",
    'require(quietly = TRUE, package = "haven")',
    'base::library(warn.conflicts = FALSE, "stringr")',
    "library(pkg_var, character.only = TRUE)"
  ), prog)
  expect_equal(adrg_program_packages(prog), c("base", "dplyr", "haven", "stringr", "tidyr"))
})

test_that("adrg_dataset_programs lists dataset programs with packages only", {
  result <- adrg_dataset_programs(fixture("programs"))
  expect_named(result, c("Program Name", "Output", "Macro/Packages Used"))
  expect_equal(result$`Program Name`, c("adae.r", "adsl.r"))
  expect_equal(result$Output, c("adae.xpt", "adsl.xpt"))
  expect_equal(result$`Macro/Packages Used`, c("dplyr, stringr", "dplyr, haven, mylocalutils, tidyr"))
})

test_that("adrg_dataset_programs returns an empty table without a folder", {
  result <- adrg_dataset_programs(NULL)
  expect_equal(nrow(result), 0)
  expect_named(result, c("Program Name", "Output", "Macro/Packages Used"))
  expect_error(adrg_dataset_programs(fixture("missing")), "not found")
})

test_that("an unparseable program warns and is marked To confirm instead of stopping the table", {
  dir <- withr::local_tempdir()
  writeLines(c("library(dplyr)", 'haven::write_xpt(adsl, "adsl.xpt")'), file.path(dir, "adsl.R"))
  writeLines("if (TRUE {", file.path(dir, "adae.R"))
  writeLines("if (TRUE {", file.path(dir, "tlf-ae.R"))

  expect_warning(progs <- adrg_dataset_programs(dir), "Could not parse adae\\.R")
  expect_equal(progs$`Program Name`, c("adae.R", "adsl.R"))
  expect_match(progs$`Macro/Packages Used`[1], "To confirm")
  expect_equal(progs$`Macro/Packages Used`[2], "dplyr, haven")

  expect_warning(
    expect_warning(pkgs <- adrg_packages(dir, fixture("renv.lock")), "Could not parse adae\\.R"),
    "Could not parse tlf-ae\\.R"
  )
  expect_equal(pkgs$`Macro/Function/Package Name`, c("dplyr", "haven"))

  expect_warning(
    outs <- adrg_output_programs(dir, outputs = list(`tlf-ae.R` = list(number = "T1", title = "AE"))),
    "Could not parse tlf-ae\\.R"
  )
  expect_match(outs$`Input Dataset`, "To confirm")

  expect_warning(src <- adrg_source_data(dir), "Could not parse adae\\.R")
  expect_match(src$`Source Data Used`[src$`Analysis Dataset` == "ADAE"], "To confirm")
})

test_that("duplicate program names across subfolders show relative paths", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "archive"))
  writeLines("library(dplyr)", file.path(dir, "adsl.R"))
  writeLines("library(tidyr)", file.path(dir, "archive", "adsl.R"))
  writeLines("library(haven)", file.path(dir, "adae.R"))

  progs <- adrg_dataset_programs(dir)
  expect_equal(progs$`Program Name`, c("adae.R", "adsl.R", "archive/adsl.R"))
})

test_that("adrg_packages reads versions and dependencies from the lockfile", {
  overrides <- list(
    dplyr = list(description = "Data manipulation."),
    mylocalutils = list(version = "0.1.0", dependencies = list("dplyr"), classification = "Proprietary")
  )
  result <- adrg_packages(fixture("programs"), fixture("renv.lock"), overrides = overrides)

  expect_named(result, c(
    "Macro/Function/Package Name", "Version (if applicable)", "Description/Purpose",
    "Dependencies", "Proprietary/Open-Source"
  ))
  expect_equal(
    result$`Macro/Function/Package Name`,
    c("dplyr", "haven", "mylocalutils", "rtables", "stringr", "tidyr")
  )
  rownames(result) <- result$`Macro/Function/Package Name`
  expect_equal(result["dplyr", "Version (if applicable)"], "1.1.0")
  expect_equal(result["dplyr", "Description/Purpose"], "Data manipulation.")
  # base packages and R itself are not dependencies
  expect_equal(result["dplyr", "Dependencies"], "cli, rlang")
  expect_equal(result["haven", "Dependencies"], "tibble")
  expect_equal(result["rtables", "Dependencies"], "None")
  expect_equal(result["mylocalutils", "Version (if applicable)"], "0.1.0")
})

test_that("adrg_packages classifies CRAN/Bioconductor as Open-Source and others as To confirm", {
  overrides <- list(mylocalutils = list(version = "0.1.0", classification = "Proprietary"))
  result <- adrg_packages(fixture("programs"), fixture("renv.lock"), overrides = overrides)
  rownames(result) <- result$`Macro/Function/Package Name`
  expect_equal(result["dplyr", "Proprietary/Open-Source"], "Open-Source")
  # non-CRAN repositories (such as RSPM) and GitHub packages wait for confirmation
  expect_equal(result["tidyr", "Proprietary/Open-Source"], "To confirm")
  expect_equal(result["rtables", "Proprietary/Open-Source"], "To confirm")
  expect_equal(result["mylocalutils", "Proprietary/Open-Source"], "Proprietary")
  expect_equal(lock_classification(list(Source = "Bioconductor")), "Open-Source")
})

test_that("adrg_packages warns about packages it cannot version", {
  expect_warning(
    adrg_packages(fixture("programs"), fixture("renv.lock")),
    "mylocalutils"
  )
})

test_that("adrg_packages restricts to programs matching the pattern", {
  result <- adrg_packages(fixture("programs"), fixture("renv.lock"), pattern = "^tlf")
  expect_equal(result$`Macro/Function/Package Name`, c("haven", "rtables"))
})

test_that("adrg_packages returns an empty table without inputs", {
  result <- adrg_packages(NULL, NULL)
  expect_equal(nrow(result), 0)
  expect_equal(ncol(result), 5)
})

test_that("adrg_table prints filled and empty tables", {
  filled <- adrg_table(data.frame(`Program Name` = "adsl.r", Output = "a|b", check.names = FALSE))
  expect_s3_class(filled, "knit_asis")
  expect_match(filled, "| **Program Name** | **Output** |", fixed = TRUE)
  expect_match(filled, "| adsl.r | a\\|b |", fixed = TRUE)

  empty <- adrg_table(adrg_dataset_programs(NULL), widths = c(30, 25, 45), empty_rows = 2)
  expect_equal(lengths(regmatches(empty, gregexpr("\n|  |  |  |", empty, fixed = TRUE))), 2)
  expect_match(empty, ": {tbl-colwidths=\"[30,25,45]\"}", fixed = TRUE)
})

test_that("adrg_config resolves paths and tolerates a missing file", {
  blank <- adrg_config(file.path(tempdir(), "no-such-adrg.yml"))
  expect_null(blank$paths$programs)
  expect_equal(blank$packages, list())

  dir <- withr::local_tempdir()
  writeLines(c(
    "paths:", "  programs: \"progs\"", "  lockfile:",
    "packages:", "  dplyr:", "    description: \"Data manipulation.\""
  ), file.path(dir, "adrg.yml"))
  config <- adrg_config(file.path(dir, "adrg.yml"))
  expect_equal(basename(config$paths$programs), "progs")
  expect_true(grepl("^(/|[A-Za-z]:)", config$paths$programs))
  expect_null(config$paths$lockfile)
  expect_equal(config$packages$dplyr$description, "Data manipulation.")
  expect_equal(config$programs$outputs, "^tlf.*\\.[rR]$")
})

test_that("use_adrg_template copies the template and refuses to overwrite", {
  dir <- withr::local_tempdir()
  files <- use_adrg_template(dir)
  expect_true(all(file.exists(files)))
  expect_setequal(basename(files), c("adrg.qmd", "adrg.yml", "reference.docx"))
  expect_error(use_adrg_template(dir), "Already in")

  # the settings file as shipped gives the blank template
  config <- adrg_config(file.path(dir, "adrg.yml"))
  expect_null(config$paths$programs)
  expect_equal(nrow(adrg_dataset_programs(config$paths$programs, config$programs$datasets)), 0)
  expect_equal(config$programs$datasets, "^ad.*\\.[rR]$")
  expect_error(use_adrg_template(dir, version = "v0"), "No ADRG template")
})
