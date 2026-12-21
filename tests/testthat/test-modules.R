# Smoke tests: each migrated module's server runs and renders without error.

# Static filter stub: list of reactives, as the filter modules return.
stub_filters <- function(...) lapply(list(...), function(v) reactive(v))

player_stub <- function(...) {
  d <- list(season = "2026", team = "All", position = "All", min_level = "qual")
  do.call(stub_filters, utils::modifyList(d, list(...)))
}

test_that("player stats renders hitting, pitching and fielding in every view", {
  testServer(server_player_stats, args = list(filters = player_stub()), {
    session$setInputs(view = "basic", search = "")
    expect_s3_class(output$player_hit_table, "json")
    expect_s3_class(output$player_pit_table, "json")
    expect_s3_class(output$player_fie_table, "json")
    for (v in c("advanced", "value")) {
      session$setInputs(view = v)
      expect_s3_class(output$player_hit_table, "json")
      expect_s3_class(output$player_fie_table, "json")  # falls back to its advanced view
    }
  })
})

test_that("player stats search ignores accents and the CSV keeps the view", {
  testServer(server_player_stats, args = list(filters = player_stub(min_level = "all")), {
    session$setInputs(view = "basic", search = "jose", player_tabs = "hit")
    session$elapse(400)
    rows <- shown$hit()
    expect_gt(nrow(rows), 0)
    expect_true(all(grepl("jose", normalize_text(rows$Name))))
    expect_true(any(grepl("José", rows$Name)))
    f <- output$download
    csv <- utils::read.csv(f, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_equal(names(csv)[1:3], c("Temporada", "Jugador", "Equipo"))
    expect_equal(nrow(csv), nrow(rows))
  })
})

test_that("player stats handles a team filter and an empty result", {
  testServer(server_player_stats, args = list(filters = player_stub(season = "2005", team = "6304")), {
    session$setInputs(view = "basic", search = "")
    expect_silent(output$player_hit_table)
  })
})

test_that("filters share season and team, and reset restores the defaults", {
  state <- shiny::isolate(new_filter_state())
  testServer(playerFiltersServer, args = list(state = state), {
    session$setInputs(season = "2025", team = "502", position = "SS", min_level = "mid")
    expect_equal(session$returned$season(), "2025")
    expect_equal(session$returned$team(), "502")
    expect_equal(session$returned$min_level(), "mid")
    session$setInputs(reset = 1)
    expect_equal(session$returned$season(), filter_defaults()$season)
    expect_equal(session$returned$team(), "All")
    expect_equal(session$returned$min_level(), "qual")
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
  state <- shiny::isolate(new_filter_state())
  testServer(teamFiltersServer, args = list(state = state), {
    session$setInputs(season = "2026", team = "5010")
    expect_equal(session$returned$team(), "5010")
    expect_equal(shiny::isolate(state$team), "5010")
  })
})

test_that("team stats switch views and export CSV", {
  testServer(server_team_stats, args = list(filters = stub_filters(season = "2026", team = "All")), {
    session$setInputs(view = "rank", team_stat_tabs = "pitching")
    expect_s3_class(output$pitching_table, "json")
    csv <- utils::read.csv(output$download, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_true("Rk_ERA" %in% names(csv))
    expect_equal(nrow(csv), 20)
  })
})

test_that("leaders render every category and pass a player to the profile", {
  testServer(server_leaders, args = list(filters = player_stub()), {
    session$setInputs(group = "hitting", n = "5")
    expect_length(boards(), length(LEADER_STATS$hitting))
    expect_true(all(vapply(boards(), nrow, 1L) >= 5))
    session$setInputs(group = "pitching")
    expect_true(nrow(boards()$SV) >= 5)
    session$setInputs(open_profile = list(id = 477399, kind = "hitting"))
    expect_equal(session$returned()$id, 477399)
  })
})

test_that("profile shows bio, percentiles, trend and seasons", {
  req <- reactiveVal(NULL)
  testServer(server_profile, args = list(request = req), {
    session$setInputs(player = "477399", kind = "hitting", season = "2026|CAM")
    expect_match(as.character(output$bio$html), "Jesus Castillo")
    expect_match(as.character(output$percentiles$html), "calificados")
    expect_s3_class(output$seasons, "json")
    expect_type(output$trend, "character")
  })
})

test_that("player comparison renders season and career for hitters and pitchers", {
  testServer(playerComparisonServer, {
    # Abraham Almonte (501659) played for two teams in 2026
    session$setInputs(hit_mode = "season", hit_p1 = "501659", hit_p2 = "477399",
                      hit_s1 = "2026|CAM", hit_s2 = "2026|LAR")
    expect_s3_class(output$hit_table, "json")
    # Third and fourth players are optional
    session$setInputs(hit_p3 = "477399", hit_s3 = "2026|CAM")
    expect_match(as.character(output$hit_table), '"p3"')
    session$setInputs(hit_mode = "career", hit_p3 = "")
    expect_s3_class(output$hit_table, "json")

    p <- get_player_index("pitching")$player_id[1:4]
    s <- lapply(p, function(id) get_player_seasons(id, "pitching")[1, ])
    session$setInputs(pit_mode = "season",
                      pit_p1 = as.character(p[1]), pit_p2 = as.character(p[2]),
                      pit_p3 = as.character(p[3]), pit_p4 = as.character(p[4]),
                      pit_s1 = paste(s[[1]]$season, s[[1]]$team, sep = "|"),
                      pit_s2 = paste(s[[2]]$season, s[[2]]$team, sep = "|"),
                      pit_s3 = paste(s[[3]]$season, s[[3]]$team, sep = "|"),
                      pit_s4 = paste(s[[4]]$season, s[[4]]$team, sep = "|"))
    expect_s3_class(output$pit_table, "json")
    session$setInputs(pit_mode = "career")
    expect_s3_class(output$pit_table, "json")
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
    expect_type(output$standing_league, "character")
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

test_that("assistant receives Gold tables and its server starts", {
  ds <- get_chatbot_datasets()
  expect_named(ds, c("hitting", "pitching", "fielding", "team_hitting", "team_pitching",
                     "team_fielding", "rosters", "trans", "game_logs", "teams"))
  testServer(chatbotServer, args = list(datasets = ds), {
    expect_null(client)        # built lazily, on the first question
    expect_equal(asked(), 0L)
  })
})
