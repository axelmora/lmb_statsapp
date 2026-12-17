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
