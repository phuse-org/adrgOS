# A study folder started from the template, with the define.xml that ships
# with adrgOS and, optionally, the fixture programs and lockfile.
local_study <- function(programs = FALSE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  use_adrg_template(dir)
  file.copy(system.file("define.xml", package = "adrgOS"), file.path(dir, "define.xml"))
  paths <- list(define = "define.xml")
  if (programs) {
    file.copy(test_path("fixtures", "programs"), dir, recursive = TRUE)
    file.copy(test_path("fixtures", "renv.lock"), dir)
    paths$programs <- "programs"
    paths$lockfile <- "renv.lock"
  }
  adrg_update_config(list(paths = paths), file.path(dir, "adrg.yml"))
  dir
}

# The screens are tested with shiny::testServer(mod_<id>_server, args =
# list(study = app_study(dir))). A study made outside a session does not
# follow later changes of adrg.yml, so what depends on that is tested through
# app_server() in test-app.R.
read_settings <- function(dir) yaml::read_yaml(file.path(dir, "adrg.yml"))

skip_if_no_app <- function() {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
}

quarto_path <- function() {
  tryCatch(find_quarto(), error = function(e) "")
}
