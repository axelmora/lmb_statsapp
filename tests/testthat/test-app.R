# The whole app: app.R builds and its server starts with every module wired.

test_that("app.R builds the app and the full server starts", {
  app <- withr::with_dir(project_root, source("app.R", local = new.env())$value)
  expect_s3_class(app, "shiny.appobj")
  testServer(app, {
    expect_true(is.function(session$sendCustomMessage))
  })
})

test_that("app.R shows the data error page when the snapshot is missing", {
  withr::local_envvar(LMB_GOLD_PATH = file.path(tempdir(), "missing.duckdb"))
  db_close()
  env <- new.env()
  app <- withr::with_dir(project_root, source("app.R", local = env)$value)
  expect_true(length(env$gold_problems) > 0)
  expect_match(env$gold_problems[1], "No se encontró el archivo de datos")
  db_close()
})
