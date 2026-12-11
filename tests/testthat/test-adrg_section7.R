fixture <- function(...) testthat::test_path("fixtures", ...)

test_that("adrg_program_inputs lists datasets that are read, not written", {
  expect_equal(adrg_program_inputs(fixture("programs", "tlf-ae.r")), c("ADSL", "ADAE"))
  expect_equal(adrg_program_inputs(fixture("programs", "adsl.r")), "DM")
  expect_equal(adrg_program_inputs(fixture("programs", "adae.r")), character())
})

test_that("adrg_output_programs combines inputs with numbers and titles", {
  outputs <- list(
    `tlf-ae.r` = list(number = "Table 14-5.01", title = "Adverse Events"),
    `tlf-demog.r` = list(number = "Table 14-2.01", title = "Demographics")
  )
  result <- adrg_output_programs(fixture("programs"), outputs = outputs)

  expect_named(result, c("Program Name", "Output Number", "Title", "Input Dataset"))
  expect_equal(result$`Program Name`, c("tlf-ae.r", "tlf-demog.r"))
  expect_equal(result$`Output Number`, c("Table 14-5.01", "Table 14-2.01"))
  expect_equal(result$Title, c("Adverse Events", "Demographics"))
  expect_equal(result$`Input Dataset`, c("ADSL, ADAE", "ADSL"))
})

test_that("adrg_output_programs warns when a number and title are missing", {
  outputs <- list(`tlf-ae.r` = list(number = "Table 14-5.01", title = "Adverse Events"))
  expect_warning(
    result <- adrg_output_programs(fixture("programs"), outputs = outputs),
    "tlf-demog.r"
  )
  expect_equal(result$Title, c("Adverse Events", ""))
})

test_that("adrg_output_programs returns an empty table without a folder", {
  result <- adrg_output_programs(NULL)
  expect_equal(nrow(result), 0)
  expect_named(result, c("Program Name", "Output Number", "Title", "Input Dataset"))
})

test_that("adrg_environment is empty without inputs", {
  result <- adrg_environment()
  expect_equal(result$Field, c(
    "Language", "Operating System / Platform", "Software",
    "Initial Date (Time = 0) for Software", "Management Tool (if applicable)"
  ))
  expect_equal(result$Value, rep("", 5))
})

test_that("adrg_environment reads the R version and tool from the lockfile", {
  result <- adrg_environment(
    fixture("renv.lock"),
    list(os = "Ubuntu 22.04, x86_64", software = list("RStudio 2024.04.2", "RTools 4.3"))
  )
  values <- stats::setNames(result$Value, result$Field)
  expect_equal(values[["Language"]], "R")
  expect_equal(values[["Operating System / Platform"]], "Ubuntu 22.04, x86_64")
  expect_equal(values[["Software"]], "R 4.2.3; RStudio 2024.04.2; RTools 4.3")
  expect_equal(values[["Initial Date (Time = 0) for Software"]], "01 January 1970")
  expect_equal(
    values[["Management Tool (if applicable)"]],
    "renv 0.17.0, with the Posit Package Manager snapshot dated 2023-03-15"
  )
})

test_that("adrg_environment works from settings alone and allows an override", {
  result <- adrg_environment(NULL, list(os = "Windows 11", management_tool = "None"))
  values <- stats::setNames(result$Value, result$Field)
  expect_equal(values[["Software"]], "")
  expect_equal(values[["Management Tool (if applicable)"]], "None")

  overridden <- adrg_environment(fixture("renv.lock"), list(management_tool = "Posit Package Manager"))
  expect_equal(overridden$Value[5], "Posit Package Manager")
  expect_error(adrg_environment(fixture("missing.lock")), "not found")
})

test_that("adrg_table can print a table without a header row", {
  table <- adrg_table(adrg_environment(), widths = c(45, 55), header = FALSE)
  expect_match(table, "\n|  |  |\n| --- | --- |\n| **Language** |  |", fixed = TRUE)
  expect_false(grepl("**Field**", table, fixed = TRUE))
})
