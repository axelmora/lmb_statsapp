# Data access layer: keys, ranges, filters and empty results.

has_unique_key <- function(df, cols) !anyDuplicated(df[, cols, drop = FALSE])

# ---- Startup and metadata ----------------------------------------------------

test_that("the Gold snapshot passes startup validation", {
  expect_identical(validate_gold(), character())
})

test_that("validation reports a missing file instead of failing", {
  withr::local_envvar(LMB_GOLD_PATH = file.path(tempdir(), "nope.duckdb"))
  db_close()
  p <- validate_gold()
  expect_length(p, 1)
  expect_match(p, "No se encontró el archivo de datos")
  db_close()
})

test_that("snapshot info gives date, version and a cache key", {
  s <- snapshot_info()
  expect_s3_class(s$data_through, "Date")
  expect_true(nzchar(s$model_version))
  expect_match(s$key, "@")
})

test_that("the connection is read-only", {
  expect_error(DBI::dbExecute(db_conn(), "CREATE TABLE gold.x (a INT)"))
})

# ---- Keys --------------------------------------------------------------------

test_that("player tables are unique by season, player and team", {
  expect_true(has_unique_key(get_player_hitting(), c("Year", "PlayerId", "Team")))
  expect_true(has_unique_key(get_player_pitching(), c("Year", "PlayerId", "Team")))
  expect_true(has_unique_key(get_player_fielding(), c("Year", "PlayerId", "Team", "POS")))
})

test_that("every player and team row resolves to a team_id", {
  for (df in list(get_player_hitting(), get_player_pitching(), get_player_fielding(),
                  get_team_hitting(), get_team_pitching(), get_team_fielding())) {
    expect_false(anyNA(df$team_id))
  }
})

test_that("team tables, standings and game logs have unique keys", {
  expect_true(has_unique_key(get_team_hitting(), c("Season", "team_id")))
  expect_true(has_unique_key(get_team_pitching(), c("Season", "team_id")))
  expect_true(has_unique_key(get_team_fielding(), c("Season", "team_id")))
  expect_true(has_unique_key(get_standings("2026"), "team_id"))
  expect_true(has_unique_key(get_game_logs("2026"), "game_id"))
  expect_true(has_unique_key(get_teams("2026"), "team_id"))
  expect_true(has_unique_key(get_teams(), "team_id"))
})

test_that("ETL metadata columns are not exposed", {
  expect_false(any(GOLD_META_COLS %in% names(get_player_hitting("2026"))))
  expect_false(any(GOLD_META_COLS %in% names(get_team_pitching("2026"))))
})

# ---- Ranges and derived values --------------------------------------------------

test_that("hitting rates are within valid ranges", {
  h <- get_player_hitting()
  expect_true(all(h$AVG >= 0 & h$AVG <= 1, na.rm = TRUE))
  expect_true(all(h$OBP >= 0 & h$OBP <= 1, na.rm = TRUE))
  expect_true(all(h$SLG >= 0 & h$SLG <= 4, na.rm = TRUE))
  expect_true(all(h$PA >= h$AB))
  expect_true(all(h$H <= h$AB))
})

test_that("innings come from outs and render in baseball notation", {
  p <- get_player_pitching()
  expect_true(all(p$Outs >= 0))
  expect_equal(p$IP, p$Outs / 3, tolerance = 1e-6)
  expect_equal(format_ip(c(317, 0, 2, 3, NA)), c("105.2", "0.0", "0.2", "1.0", NA))
  tp <- get_team_pitching()
  expect_equal(format_ip(tp$O), sprintf("%.1f", tp$IP_display))
})

test_that("ERA matches 27 * ER / outs where there are outs", {
  p <- get_player_pitching("2025")
  p <- p[p$Outs > 0, ]
  expect_equal(p$ERA, round(27 * p$ER / p$Outs, 2), tolerance = 0.006)
})

test_that("standings are consistent", {
  for (scope in c("division", "league")) {
    s <- get_standings("2026", scope)
    expect_equal(nrow(s), 20)
    expect_true(all(s$pct >= 0 & s$pct <= 1))
    expect_true(all(s$w + s$l <= s$gp))
    expect_equal(s$PyW + s$PyL, s$gp)
    expect_equal(s$LuckW, s$w - s$PyW)
    expect_true(all(grepl("^[WLT][0-9]+$", s$streak)))
    expect_equal(min(s$gb), 0)
  }
  lg <- get_standings("2026", "league")
  expect_equal(lg$rank, 1:20)
})

test_that("Pythagorean exponent reproduces the v3 values (1.83)", {
  s <- get_standings("2026", "league")
  toros <- s[s$club_name == "Toros", ]
  expect_equal(toros$PyWPct, 0.664)
  expect_equal(toros$PyW, 60)
})

test_that("head-to-head matrix is symmetric", {
  m <- get_h2h_matrix("2026", get_zone_division("2026", "Norte"))
  expect_equal(nrow(m), 10)
  rec <- function(a, b) as.integer(strsplit(m[m$Team == a, b], "-")[[1]])
  expect_equal(rev(rec("AGS", "CHI")), rec("CHI", "AGS"))
})

test_that("game log records grow by one game per team per game", {
  g <- get_game_logs("2026", team_id = 5010)
  g <- g[order(g$game_date, g$game_number), ]
  rec <- ifelse(g$team_id_home == 5010, g$home_w + g$home_l, g$away_w + g$away_l)
  expect_true(all(diff(rec) %in% c(0, 1)))
})

test_that("career lines recompute rates from components", {
  id <- 477399
  seasons <- db_get("SELECT * FROM gold.player_hitting WHERE PlayerId = ?", list(id))
  car <- get_hitter_career(id)
  expect_equal(car$PA, sum(seasons$PA))
  expect_equal(car$AVG, sum(seasons$H) / sum(seasons$AB))
  expect_equal(car$OPS, car$OBP + car$SLG)
  expect_equal(car$mWAR, sum(seasons$mWAR))
})

test_that("career wOBA equals Gold's wOBA for a single-season player", {
  one <- db_get("
    SELECT PlayerId, any_value(wOBA) AS wOBA FROM gold.player_hitting
    GROUP BY PlayerId HAVING count(*) = 1 AND any_value(PA) >= 300 LIMIT 5")
  for (i in seq_len(nrow(one))) {
    expect_equal(get_hitter_career(one$PlayerId[i])$wOBA, one$wOBA[i], tolerance = 0.0006)
  }
})

test_that("career pitching uses outs, not innings notation", {
  id <- get_player_index("pitching")$player_id[200]
  seasons <- db_get("SELECT * FROM gold.player_pitching WHERE PlayerId = ?", list(id))
  car <- get_pitcher_career(id)
  expect_equal(car$Outs, sum(seasons$Outs))
  if (car$Outs > 0) expect_equal(car$ERA, 27 * sum(seasons$ER) / sum(seasons$Outs))
})

test_that("league pace is the games-weighted aggregate of venue rows", {
  v <- get_venue_pace("2026")
  l <- get_league_pace("2026")
  expect_equal(l$games, sum(v$games))
  expect_equal(l$avg_minutes, weighted.mean(v$avg_minutes, v$games))
  expect_equal(l$sec_per_pitch, 60 * l$avg_minutes / l$pitches_per_game)
})

test_that("park factors average the last 5 seasons with data", {
  pf <- get_park_factors("2026")
  expect_equal(nrow(pf), 20)
  # Recompute from the long table: per team, its 5 most recent seasons with a PF
  long <- db_get("
    SELECT t.team_id, p.season_key, p.PF
    FROM gold.park_factors p
    JOIN gold.dim_team t ON t.abbreviation = p.team_id AND t.year = CAST(left(p.season_key, 4) AS INTEGER)")
  expected <- vapply(pf$team_id, function(id) {
    x <- long[long$team_id == id, ]
    round(mean(head(x$PF[order(as.numeric(x$season_key), decreasing = TRUE)], 5)), 1)
  }, numeric(1), USE.NAMES = FALSE)
  expect_equal(pf$avg_5, expected)
})

test_that("attendance capacity comes from the static file for every 2026 team", {
  a <- get_attendance("2026")
  expect_equal(nrow(a), 20)
  expect_false(anyNA(a$capacity))
  expect_equal(a$avg_attendance, a$total_attendance / a$games_with_att)
})

# ---- Filters -----------------------------------------------------------------

test_that("season, team and qualified filters restrict the rows", {
  h <- get_player_hitting(season = "2025", team_id = 502, qualified = "YES")
  expect_gt(nrow(h), 0)
  expect_true(all(h$Year == "2025"))
  expect_true(all(h$team_id == 502))
  expect_true(all(h$Qualified == "YES"))
})

test_that("'All' and NULL mean no filter", {
  expect_equal(nrow(get_player_hitting("All", "All", "All")), nrow(get_player_hitting()))
  expect_equal(nrow(get_team_hitting(NULL, NULL)), nrow(get_team_hitting("All", "All")))
})

test_that("a team filter matches the franchise across renamed codes", {
  # Saltillo was SLT in 2025 and SLW in 2026; team_id 502 in both
  h <- get_player_hitting(team_id = 502)
  expect_setequal(unique(h$Team[h$Year %in% c("2025", "2026")]), c("SLT", "SLW"))
})

test_that("split seasons are kept apart", {
  expect_true(all(get_player_hitting("2018.1")$Year == "2018.1"))
  expect_true(all(get_player_hitting("2018.2")$Year == "2018.2"))
})

test_that("fielding filters by position", {
  f <- get_player_fielding(season = "2026", position = "SS")
  expect_gt(nrow(f), 0)
  expect_true(all(f$POS == "SS"))
})

# ---- Empty results ---------------------------------------------------------------

test_that("filters with no matches return zero rows with the same columns", {
  base <- names(get_player_hitting("2026"))
  none <- get_player_hitting(season = "2005", team_id = 6304)  # Jalisco joined later
  expect_equal(nrow(none), 0)
  expect_equal(names(none), base)
  expect_equal(nrow(get_team_hitting("1999")), 0)
  expect_equal(nrow(get_player_seasons(-1)), 0)
  expect_equal(nrow(get_h2h_matrix("2026", -1)), 0)
  expect_equal(nrow(get_game_logs("1999")), 0)
})

test_that("user values are parameters, not SQL", {
  expect_equal(nrow(get_player_hitting(season = "2026' OR '1'='1")), 0)
  expect_equal(nrow(get_team_hitting(season = "x'); DROP TABLE gold.dim_team; --")), 0)
  expect_gt(nrow(get_teams()), 0)
})

# ---- Legacy files kept by decision ------------------------------------------------

test_that("rosters and transactions map to team ids", {
  expect_false(anyNA(get_rosters()$team_id))
  tr <- get_transactions()
  # Only non-LMB clubs (e.g. MiLB affiliates) stay without a team_id
  expect_lte(sum(is.na(tr$team_id)), 5)
  expect_true(all(get_transactions(502)$team_id == 502))
})

test_that("team colors resolve to team ids, including renamed codes", {
  tc <- get_team_colors()
  expect_true(502 %in% tc$team_id)  # Saltillo, stored as SLT
  expect_true(has_unique_key(tc, "team_id"))
})
