# Shared table builder: percentiles, reversed metrics, formats, empty data.

widget_data <- function(w) {
  d <- w$x$tag$attribs$data
  if (is.character(d) || inherits(d, "json")) d <- jsonlite::fromJSON(d)
  as.data.frame(d, check.names = FALSE)
}

widget_columns <- function(w) {
  cols <- w$x$tag$attribs$columns
  stats::setNames(cols, vapply(cols, `[[`, "", "id"))
}

test_that("percentile goes from 0 to 1 and ignores NA", {
  expect_equal(percentile(c(1, 2, 3)), c(0, 0.5, 1))
  expect_equal(percentile(c(3, NA, 1)), c(1, NA, 0))
  expect_true(all(is.na(percentile(c(NA, 5)))))
})

test_that("lower-is-better metrics get the high colour for the lowest value", {
  df <- data.frame(Name = letters[1:12], ERA = 1:12, `K%` = 1:12, check.names = FALSE)
  w <- lmb_table(df, metrics = "pitching")
  data <- widget_data(w)
  # Lowest ERA -> high percentile colour; highest K% -> high percentile colour
  expect_equal(data$.pct_ERA[1], pct_colors(1))
  expect_equal(data$`.pct_K%`[12], pct_colors(1))
  expect_false(widget_columns(w)$.pct_ERA$show)
})

test_that("small tables get no percentile colour", {
  df <- data.frame(Name = letters[1:5], OPS = seq(0.6, 1, length.out = 5))
  data <- widget_data(lmb_table(df, metrics = "hitting"))
  expect_true("OPS" %in% names(data))
  expect_false(".pct_OPS" %in% names(data))
})

test_that("identifier columns are labelled in Spanish and pinned", {
  df <- data.frame(Year = "2026", Name = "A", Team = "MEX", AVG = 0.3)
  cols <- widget_columns(lmb_table(df, sticky = c("Year", "Name")))
  expect_equal(cols$Name$name, "Jugador")
  expect_equal(cols$Year$sticky, "left")
  expect_match(cols$Name$className, "lmb-sticky-edge")
  expect_equal(cols$AVG$align, "right")
})

test_that("empty data still builds a table", {
  df <- get_player_hitting(season = "1999")
  expect_equal(nrow(df), 0)
  expect_s3_class(lmb_table(df, metrics = "hitting", outs_col = "Outs"), "reactable")
})

test_that("identifier columns are not formatted as numbers", {
  w <- widget_data(lmb_table(data.frame(PlayerId = 463512L, AVG = 0.3)))
  cols <- w$columns
  id <- cols[[which(vapply(cols, `[[`, "", "id") == "PlayerId")]]
  expect_null(id$cell)
})
