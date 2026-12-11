
test_that("adrg_prefill checks its arguments before rendering", {
  expect_error(adrg_prefill("adrg.txt"), "must end in")
  existing <- withr::local_tempfile(fileext = ".docx")
  writeLines("x", existing)
  expect_error(adrg_prefill(existing), "exists")

  skip_if(!nzchar(quarto_path()), "Quarto is not available")
  # a path that does not exist falls back to the Quarto that is found
  expect_error(find_quarto(file.path(tempdir(), "no-quarto-here")), NA)
  output <- file.path(withr::local_tempdir(), "adrg.docx")
  expect_error(adrg_prefill(output, define = "no-such-define.xml"), "Not found: no-such-define.xml")
  expect_error(
    adrg_prefill(output, settings = list(paths = list(define = "no-such-define.xml"))),
    "Not found: no-such-define.xml"
  )
})

test_that("find_quarto reports when Quarto is missing", {
  withr::local_envvar(QUARTO_PATH = "", RSTUDIO_QUARTO = "", POSITRON_QUARTO = "", PATH = "")
  expect_error(find_quarto(fallback = character()), "Quarto was not found")
  expect_error(find_quarto(file.path(tempdir(), "no-quarto-here"), fallback = character()), "Quarto was not found")
})

test_that("find_quarto detects RSTUDIO_QUARTO and bundled fallback paths", {
  dir <- withr::local_tempdir()
  fake <- file.path(dir, "quarto")
  writeLines("#!/bin/sh", fake)

  withr::local_envvar(QUARTO_PATH = "", RSTUDIO_QUARTO = dir, POSITRON_QUARTO = "", PATH = "")
  expect_equal(find_quarto(fallback = character()), fake)

  withr::local_envvar(QUARTO_PATH = "", RSTUDIO_QUARTO = fake, POSITRON_QUARTO = "", PATH = "")
  expect_equal(find_quarto(fallback = character()), fake)

  withr::local_envvar(QUARTO_PATH = "", RSTUDIO_QUARTO = "", POSITRON_QUARTO = "", PATH = "")
  expect_equal(find_quarto(fallback = fake), fake)
})

test_that("adrg_prefill writes a Word document filled from the study's files", {
  skip_on_cran()
  skip_if(!nzchar(quarto_path()), "Quarto is not available")
  # rendering calls the installed package from a new R session
  skip_if_not_installed("adrgOS")

  output <- file.path(withr::local_tempdir(), "out", "adrg.docx")
  expect_message(
    result <- adrg_prefill(
      output,
      define = system.file("define.xml", package = "adrgOS"),
      settings = list(datasets = list(ADAE = list(purpose = "S")))
    ),
    "Prefilled ADRG written to"
  )
  expect_true(file.exists(output))
  expect_gt(file.size(output), 10000)

  status <- attr(result, "status")
  expect_equal(status$Status[status$Item == "Core variables table"], "Done")
  # sections with no input keep the template prompt
  expect_equal(status$Status[status$Item == "Packages table"], "To do")
  expect_error(adrg_prefill(output, define = system.file("define.xml", package = "adrgOS")), "exists")

  # with no study files at all, the blank template is written
  blank <- file.path(dirname(output), "blank.html")
  expect_message(adrg_prefill(blank), "0 of 12 tables filled")
  expect_true(file.exists(blank))
})

test_that("adrg_guideline checks its arguments before rendering", {
  expect_error(adrg_guideline("guideline.txt"), "must end in")
  existing <- withr::local_tempfile(fileext = ".docx")
  writeLines("x", existing)
  expect_error(adrg_guideline(existing), "exists")
})

test_that("adrg_guideline writes the completion guideline", {
  skip_on_cran()
  skip_if(!nzchar(quarto_path()), "Quarto is not available")

  dir <- withr::local_tempdir()
  for (ext in c("docx", "html")) {
    output <- file.path(dir, "out", paste0("guideline.", ext))
    expect_message(adrg_guideline(output), "Completion guideline written to")
    expect_gt(file.size(output), 10000)
  }
  html <- paste(readLines(file.path(dir, "out", "guideline.html"), warn = FALSE), collapse = "\n")
  expect_match(html, "Completion Guidelines")
  expect_error(adrg_guideline(output), "exists")
})
