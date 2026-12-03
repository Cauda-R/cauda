# Smoke tests for the bundled Shiny application: it must build and its server must start.

test_that("the Shiny app builds and its server starts", {
  skip_if_not_installed("shiny")
  app_dir <- system.file("shiny", package = "cauda")
  if (!nzchar(app_dir)) app_dir <- file.path("..", "..", "inst", "shiny")   # source-tree run
  skip_if_not(file.exists(file.path(app_dir, "app.R")), "app.R not found")
  app <- suppressMessages(shiny::shinyAppDir(app_dir))
  expect_s3_class(app, "shiny.appobj")
  expect_true(is.function(app$serverFuncSource()))
  shiny::testServer(app, {
    session$flushReact()
    expect_true(TRUE)                                       # server function ran without error
  })
})
