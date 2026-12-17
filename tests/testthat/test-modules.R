# Smoke tests: each migrated module's server runs and renders without error.

# Static filter stub: list of reactives, as the filter modules return.
stub_filters <- function(...) lapply(list(...), function(v) reactive(v))

test_that("player stats renders hitting, pitching and fielding", {
  f <- stub_filters(season = "2026", team_player = "All", qualified_filter = "YES")
  testServer(server_player_stats, args = list(filters = f), {
    expect_s3_class(output$player_hit_table, "json")
    expect_s3_class(output$player_pit_table, "json")
    expect_s3_class(output$player_fie_table, "json")
  })
})

test_that("player stats handles a team filter and an empty result", {
  f <- stub_filters(season = "2005", team_player = "6304", qualified_filter = "YES")
  testServer(server_player_stats, args = list(filters = f), {
    expect_silent(output$player_hit_table)
  })
})

test_that("player filters offer Gold seasons and team ids", {
  testServer(playerFiltersServer, {
    session$setInputs(season = "2026", team_player = "All", players_qualified = "YES")
    expect_equal(session$returned$season(), "2026")
    expect_equal(session$returned$qualified_filter(), "YES")
  })
})

test_that("team stats render the three tables", {
  f <- stub_filters(season = "2026", team = "All")
  testServer(server_team_stats, args = list(filters = f), {
    expect_s3_class(output$hitting_table, "json")
    expect_s3_class(output$pitching_table, "json")
    expect_s3_class(output$fielding_table, "json")
  })
})

test_that("rosters, players used and transactions render for a team", {
  f <- stub_filters(season = "2026", team = "502")
  testServer(server_rosters, args = list(filters = f), {
    expect_s3_class(output$rosters_table, "json")
  })
  testServer(server_players_used, args = list(filters = f), {
    expect_s3_class(output$players_used_table, "json")
  })
  testServer(server_transactions, args = list(filters = f), {
    expect_s3_class(output$transactions_table, "json")
  })
})

test_that("team filters return team ids", {
  testServer(teamFiltersServer, {
    session$setInputs(season = "2026", team = "5010")
    expect_equal(session$returned$team(), "5010")
  })
})

test_that("player comparison renders season and career for hitters and pitchers", {
  testServer(playerComparisonServer, {
    # Abraham Almonte (501659) played for two teams in 2026
    session$setInputs(hitter_mode = "season", player1 = "501659", player2 = "477399",
                      season1 = "2026|CAM", season2 = "2026|LAR")
    expect_s3_class(output$hitter_comparison_table, "json")
    session$setInputs(hitter_mode = "career")
    expect_s3_class(output$hitter_comparison_table, "json")

    p <- get_player_index("pitching")$player_id[1:2]
    s1 <- get_player_seasons(p[1], "pitching")[1, ]
    s2 <- get_player_seasons(p[2], "pitching")[1, ]
    session$setInputs(pitcher_mode = "season", pitcher1 = as.character(p[1]),
                      pitcher2 = as.character(p[2]),
                      pitcher_season1 = paste(s1$season, s1$team, sep = "|"),
                      pitcher_season2 = paste(s2$season, s2$team, sep = "|"))
    expect_s3_class(output$pitcher_comparison_table, "json")
    session$setInputs(pitcher_mode = "career")
    expect_s3_class(output$pitcher_comparison_table, "json")
  })
})

test_that("team comparison builds one point per team with logo and wPct", {
  testServer(teamComparisonServer, {
    session$setInputs(season = "2026", hit_var = "OPS", pit_var = "ERA", logo_size = 0.06)
    df <- team_analyze()
    expect_equal(nrow(df), 20)
    expect_false(anyNA(df$wPct))
    expect_false(anyNA(df$logo))
    session$setInputs(season = "2010")
    expect_gt(nrow(team_analyze()), 0)
  })
})

test_that("standings, head-to-head and evolution render for the current season", {
  testServer(server_std, args = list(scope = "division"), {
    expect_type(output$standing_norte, "character")
    expect_type(output$standing_sur, "character")
  })
  testServer(server_std, args = list(scope = "league"), {
    expect_type(output$standing_lmb, "character")
  })
  testServer(server_h2h, {
    expect_equal(nrow(nte()), 10)
    expect_type(output$h2h_nte_matrix, "character")
  })
  testServer(server_std_evol, {
    expect_gt(nrow(nte()), 0)
    expect_type(output$rank_plot_nte, "character")
  })
})

test_that("game logs, pace, attendance and guts render", {
  testServer(server_game_logs, {
    expect_gt(nrow(logs()), 0)
    expect_type(output$game_logs_table, "character")
  })
  testServer(server_game_pace, {
    expect_type(output$game_pace_table, "character")
    expect_match(output$time_game, "^[0-9]+:[0-9]{2}$")
  })
  testServer(server_att, {
    expect_false(anyNA(att()$capacity))
    expect_type(output$game_att_table, "character")
  })
  testServer(server_guts, {
    expect_equal(nrow(pf()), 20)
    expect_type(output$pf_dt, "character")
    expect_type(output$woba_fip_dt, "character")
  })
})

test_that("reports filter in the data layer and build the team chart", {
  testServer(server_reports, {
    session$setInputs(data_source = "Player Stats", fields = c("Name", "Team", "PA", "OPS"),
                      filter_year = "2026", filter_team = "502",
                      sort_field = "OPS", sort_order = "desc", num_records = 10,
                      include_chart = TRUE)
    df <- filtered_data()
    expect_lte(nrow(df), 10)
    expect_true(all(df$Team %in% c("SLW")))
    expect_equal(names(df), c("Name", "Team", "PA", "OPS"))

    session$setInputs(data_source = "Team Stats", fields = c("Season", "Team", "OPS"),
                      filter_year = "2010", filter_team = "All", sort_field = "OPS")
    expect_true(all(filtered_data()$Season == "2010"))

    session$setInputs(year_filter = "2025", x_var = "OPS", y_var = "ERA", color_var = "wPct")
    td <- team_data()
    expect_equal(nrow(td), 20)
    expect_named(td, c("Team", "wPct", "ERA", "OPS"))
  })
})

test_that("assistant receives Gold tables and renders the history", {
  ds <- get_chatbot_datasets()
  expect_named(ds, c("hitting", "pitching", "fielding", "team_hitting", "team_pitching",
                     "team_fielding", "rosters", "trans", "game_logs"))
  testServer(chatbotServer, args = list(datasets = ds), {
    expect_true(!is.null(output$chat_history))
  })
})
