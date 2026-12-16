test_that("adrg_trial checks the NCT number", {
  expect_error(adrg_trial("12345"), "NCT number")
})

test_that("adrg_trial reads a study from ClinicalTrials.gov", {
  skip_on_cran()
  skip_if_offline("clinicaltrials.gov")
  trial <- adrg_trial("nct04368728")
  expect_equal(trial$nct_id, "NCT04368728")
  expect_equal(trial$number, "C4591001")
  expect_match(trial$title, "COVID-19")
  expect_match(trial$phase, "Phase 2")
})

test_that("adrg_cran_titles reads titles at the locked versions", {
  skip_on_cran()
  skip_if_offline("crandb.r-pkg.org")
  lock <- withr::local_tempfile(fileext = ".lock")
  jsonlite::write_json(list(
    R = list(Version = "4.2.2"),
    Packages = list(
      dplyr = list(Package = "dplyr", Version = "1.1.0", Source = "Repository"),
      mypkg = list(Package = "mypkg", Version = "0.1.0", Source = "GitHub")
    )
  ), lock, auto_unbox = TRUE)
  titles <- adrg_cran_titles(lock, c("dplyr", "mypkg"))
  expect_equal(titles$title, c("A Grammar of Data Manipulation", NA))
  expect_equal(titles$version, c("1.1.0", "0.1.0"))
})
