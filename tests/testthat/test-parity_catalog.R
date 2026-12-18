# Catalog of known v3 vs Gold differences used by scripts/parity_v3_vs_gold.R
source(file.path(project_root, "scripts", "parity_catalog.R"), local = TRUE)

write_catalog <- function(rows) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  header <- paste(PARITY_CATALOG_COLS, collapse = ",")
  writeLines(c("# comment line", header, rows), path, useBytes = TRUE)
  path
}

test_that("the shipped catalog is valid and every rule has a cause", {
  cat_df <- read_parity_catalog(file.path(project_root, "scripts", "parity_known_issues.csv"))
  expect_gt(nrow(cat_df), 0)
  expect_true(all(nzchar(cat_df$nota)))
  expect_true(all(cat_df$estado %in% c("esperado", "abierto")))
})

test_that("read_parity_catalog rejects invalid rules", {
  ok_row <- 'A,hitting,diff,*,*,*,AO,,abierto,W1,"nota"'
  expect_error(read_parity_catalog(write_catalog(c(ok_row, ok_row))), "duplicated id")
  expect_error(read_parity_catalog(write_catalog('A,hitting,changed,*,*,*,AO,,abierto,W1,"n"')), "invalid kind")
  expect_error(read_parity_catalog(write_catalog('A,hitting,diff,*,*,*,AO,,resuelto,W1,"n"')), "invalid estado")
  expect_error(read_parity_catalog(write_catalog('A,hitting,diff,*,*,*,AO,-1,abierto,W1,"n"')), "max_abs")
  expect_error(read_parity_catalog(write_catalog('A,hitting,diff,*,*,*,AO,,abierto,W1,')), "empty nota")
})

test_that("first matching rule wins and unmatched rows stay unclassified", {
  cat_df <- read_parity_catalog(write_catalog(c(
    'SPEC,hitting,diff,2012,477442,*,*,,esperado,T1,"alias"',
    'GEN,hitting,diff,2012|2016,*,*,*,8,esperado,API,"api"',
    'OPEN,hitting,diff,*,*,*,AO,,abierto,W2,"pbp"')))
  cl <- classify_parity(cat_df, "hitting", "diff",
                        season = c("2012", "2012", "2016", "2016", "2019", "2016"),
                        key    = c(477442, 1, 2, 3, 4, 5),
                        stat   = c("GP", "GP", "PA", "PA", "PA", "AO"),
                        diff   = c(7, 1, 3, 9, 1, -2))
  expect_equal(cl$catalog_id, c("SPEC", "GEN", "GEN", NA, NA, "GEN"))
  expect_equal(cl$estado[4], "sin clasificar")   # |diff| 9 > max_abs 8: a regression is not hidden
  expect_equal(cl$estado[5], "sin clasificar")   # season outside the verified list
  expect_equal(unname(attr(cl, "hits")), c(1L, 3L, 0L))
})

test_that("kind, table, position and team keys are honoured", {
  cat_df <- read_parity_catalog(write_catalog(c(
    'NA,fielding,na_vs_value,*,*,1B|SS,CS,,esperado,v3,"vacío"',
    'DH,fielding,only_v3,*,*,DH,*,,esperado,R2,"dh"',
    'T,team_hitting|team_pitching,diff,2015,Pericos de Puebla,*,GP,,esperado,O2,"431736"')))
  na <- classify_parity(cat_df, "fielding", "na_vs_value", season = "2025", key = 1, pos = c("SS", "C"), stat = "CS")
  expect_equal(na$catalog_id, c("NA", NA))
  expect_equal(classify_parity(cat_df, "fielding", "diff", season = "2025", key = 1, pos = "SS", stat = "CS", diff = 1)$estado,
               "sin clasificar")
  dh <- classify_parity(cat_df, "fielding", "only_v3", season = c("2019", "2019"), key = c(1, 2), pos = c("DH", "C"))
  expect_equal(dh$catalog_id, c("DH", NA))
  tm <- classify_parity(cat_df, "team_pitching", "diff", season = "2015", key = c("Pericos de Puebla", "Toros de Tijuana"),
                        stat = "GP", diff = 1)
  expect_equal(tm$catalog_id, c("T", NA))
  expect_equal(classify_parity(cat_df, "team_fielding", "diff", season = "2015", key = "Pericos de Puebla",
                               stat = "GP", diff = 1)$estado, "sin clasificar")
})

test_that("parity_state_counts keeps a fixed order with zeros", {
  expect_equal(parity_state_counts(c("abierto", "sin clasificar", "abierto")),
               c(esperado = 0L, abierto = 2L, "sin clasificar" = 1L))
  expect_equal(parity_state_counts(character()), c(esperado = 0L, abierto = 0L, "sin clasificar" = 0L))
})
