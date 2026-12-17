# Data access added for filters, leaders, search and the player profile.

test_that("normalize_text drops accents and case", {
  expect_equal(normalize_text(c("José PEÑA", "Ángel Núñez")), c("jose pena", "angel nunez"))
})

test_that("filter_by_name needs every word, accents optional", {
  df <- data.frame(Name = c("José Peña", "Jose Pena", "Luis Peña", "José Luis"))
  expect_equal(filter_by_name(df, "jose pena")$Name, c("José Peña", "Jose Pena"))
  expect_equal(nrow(filter_by_name(df, "")), 4)
  expect_equal(nrow(filter_by_name(df, "zzz")), 0)
})

test_that("min_level narrows the sample as it rises", {
  n <- vapply(c("all", "low", "mid", "high"),
              function(m) nrow(get_player_hitting(season = "2026", min_level = m)), 1L)
  expect_true(all(diff(n) <= 0))
  hi <- get_player_hitting(season = "2026", min_level = "high")
  expect_true(all(hi$PA >= MIN_LEVELS[["high"]][["player_hitting"]]))
  q <- get_player_hitting(season = "2026", min_level = "qual")
  expect_true(all(q$Qualified == "YES"))
  pit <- get_player_pitching(season = "2026", min_level = "mid")
  expect_true(all(pit$Outs >= MIN_LEVELS[["mid"]][["player_pitching"]]))
})

test_that("position filter applies to hitting", {
  ss <- get_player_hitting(season = "2026", position = "SS", min_level = "all")
  expect_gt(nrow(ss), 0)
  expect_true(all(ss$POS == "SS"))
})

test_that("leaders are ordered, finite and exclude team ids", {
  avg <- get_leaders("hitting", "AVG", "2026", n = 10)
  expect_gte(nrow(avg), 10)
  expect_false(is.unsorted(-avg$value))
  era <- get_leaders("pitching", "ERA", "2026", min_level = "mid", n = 10)
  expect_false(is.unsorted(era$value))
  for (stat in names(LEADER_STATS$pitching)) {
    l <- get_leaders("pitching", stat, "2026", min_level = "all", n = 5)
    expect_true(all(is.finite(l$value)), info = stat)
  }
  teams <- db_get("SELECT team_id FROM gold.dim_team")$team_id
  w <- get_leaders("pitching", "W", "2026", n = 20)
  expect_false(any(w$player_id %in% teams))
  expect_error(get_leaders("hitting", "DROP TABLE", "2026"), "Unknown leader")
})

test_that("leaders with 'all' still apply the low floor to rates", {
  era <- get_leaders("pitching", "ERA", "2026", min_level = "all", n = 10)
  outs <- db_get("SELECT PlayerId, Team, Outs FROM gold.player_pitching WHERE Year = '2026'")
  m <- merge(era, outs, by.x = c("player_id", "Team"), by.y = c("PlayerId", "Team"))
  expect_true(all(m$Outs >= MIN_LEVELS[["low"]][["player_pitching"]]))
})

test_that("percentiles are in 0-100 and fall back to a minimum on small pools", {
  h <- get_player_percentiles(477399, "2026", "CAM", "hitting")
  expect_true(all(h$percentile >= 0 & h$percentile <= 100, na.rm = TRUE))
  expect_equal(unique(h$basis), "qual")
  p <- get_player_pitching(season = "2026", min_level = "high")[1, ]
  pc <- get_player_percentiles(p$PlayerId, "2026", p$Team, "pitching")
  expect_equal(unique(pc$basis), "mid")
  expect_gte(min(pc$pool), PCT_MIN_POOL)
  expect_equal(nrow(get_player_percentiles(1, "2026", "XXX", "hitting")), 0)
})

test_that("trend accumulates across the season", {
  tr <- get_player_trend(477399, "2026", "hitting")
  expect_gt(nrow(tr), 50)
  expect_false(is.unsorted(tr$cum_g))
})

test_that("column views only name columns Gold has", {
  dfs <- list(player_hitting = get_player_hitting("2026"), player_pitching = get_player_pitching("2026"),
              player_fielding = get_player_fielding("2026"), team_hitting = get_team_hitting("2026"),
              team_pitching = get_team_pitching("2026"), team_fielding = get_team_fielding("2026"))
  for (k in names(COLUMN_VIEWS)) for (v in names(COLUMN_VIEWS[[k]])) {
    expect_length(setdiff(COLUMN_VIEWS[[k]][[v]], names(dfs[[k]])), 0)
  }
})
