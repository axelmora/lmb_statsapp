# The data layer resolves every path from the "lmb.root" option, so tests
# work regardless of the working directory testthat uses for each file.
project_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
old_opts <- options(lmb.root = project_root)
withr::defer(options(old_opts), testthat::teardown_env())

# Same packages app.R attaches
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(reactable)
  library(ggplot2)
  library(data.table)
  library(DT)
  library(gt)
  library(plotly)
  library(shinyWidgets)
  library(shinyjs)
  library(ggimage)
})

# Sourced from the project root: modules not yet migrated still read files
# with relative paths at load time.
src <- function(...) withr::with_dir(project_root, source(file.path(...), local = FALSE))
src("R/data_access.R")
src("R/helpers/theme.R")
src("R/helpers/format.R")
src("R/helpers/glossary.R")
src("R/helpers/tables.R")
src("R/helpers/views.R")
src("R/helpers/inputs.R")
src("R/helpers/url_state.R")
src("R/helpers/plotting.R")
for (f in list.files(file.path(project_root, "R/modules"), pattern = "\\.R$")) {
  src("R/modules", f)
}

withr::defer(db_close(), testthat::teardown_env())
