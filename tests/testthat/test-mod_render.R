test_that("Render saves the draft setting and renders the ADRG", {
  skip_if_no_app()
  skip_on_cran()
  skip_if(!nzchar(quarto_path()), "Quarto is not available")
  # rendering calls the installed package from a new R session
  skip_if_not_installed("adrgOS")
  dir <- local_study()
  shiny::testServer(mod_render_server, args = list(study = app_study(dir)), {
    session$setInputs(format = "html", draft = TRUE, render = 1)
    expect_true(read_settings(dir)$draft)
    expect_equal(rendered(), file.path(dir, "adrg.html"))
    expect_true(file.exists(rendered()))
  })
})
