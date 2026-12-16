template_yml <- function() {
  path <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  file.copy(system.file("templates", "adrg-v2", "adrg.yml", package = "adrgOS"), path)
  path
}

test_that("adrg_update_config keeps the comments of the template", {
  path <- template_yml()
  before <- readLines(path)
  adrg_update_config(list(
    paths = list(define = "define/define.xml", issues = "p21 #1.csv"),
    draft = TRUE,
    datasets = list(ADSL = list(purpose = "S", primary = TRUE)),
    estimands = list(list(id = "E1", descriptor = "OS", description = "One.\n\nTwo."))
  ), path)
  after <- readLines(path)

  expect_equal(grep("^ *#", before, value = TRUE), grep("^ *#", after, value = TRUE))
  expect_true("  lockfile:        # lockfile of renv (renv.lock) or uvr (uvr.lock)" %in% after)
  expect_true(any(grepl("^  define: define/define.xml +# define.xml of the analysis", after)))

  config <- yaml::read_yaml(path)
  expect_equal(config$paths$define, "define/define.xml")
  expect_equal(config$paths$issues, "p21 #1.csv")
  expect_null(config$paths$lockfile)
  expect_true(config$draft)
  expect_equal(config$datasets$ADSL, list(purpose = "S", primary = TRUE))
  expect_equal(config$estimands[[1]]$description, "One.\n\nTwo.")
  expect_true("draft: true" %in% after)
  # entries that were not given are as they were
  expect_equal(config$programs, yaml::read_yaml(text = paste(before, collapse = "\n"))$programs)
})

test_that("adrg_update_config leaves unchanged values as written", {
  path <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(
    "paths:",
    "  define: \"a/define.xml\"   # the define",
    "  adam: \"a/adam\"",
    "",
    "# answers",
    "answers:",
    "  windowing: >-",
    "    Yes, by",
    "    window."
  ), path)
  adrg_update_config(list(paths = list(define = "a/define.xml", adam = "b/adam", sdtm = "s")), path)
  lines <- readLines(path)
  expect_equal(lines[2], "  define: \"a/define.xml\"   # the define")
  expect_equal(lines[3], "  adam: \"b/adam\"")
  expect_equal(lines[4], "  sdtm: \"s\"")
  expect_equal(lines[6], "# answers")

  adrg_update_config(list(answers = list(windowing = "No.", screen_failures = "Yes.")), path)
  config <- yaml::read_yaml(path)
  expect_equal(config$answers, list(windowing = "No.", screen_failures = "Yes."))
  expect_equal(config$paths$adam, "b/adam")
})

test_that("adrg_update_config adds entries, empties them, and checks its input", {
  path <- withr::local_tempfile(fileext = ".yml")
  adrg_update_config(list(protocol = list(versions = "Version 1"), answers = list(windowing = "")), path)
  config <- yaml::read_yaml(path)
  expect_equal(config$protocol$versions, "Version 1")
  expect_true("answers" %in% names(config))
  expect_null(config$answers)
  expect_error(adrg_update_config(list("x"), path), "named list")
})
