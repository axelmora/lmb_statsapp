# Two leagues (docs/lmp_para_app.md): LMB and LMP snapshots share one schema;
# the session's league decides which one every get_*() reads.

skip_if_no_lmp <- function() {
  skip_if_not(file.exists(lmb_db_path("lmp")), "data/lmp_gold.duckdb is missing")
}

test_that("the league comes from with_league(), then the session, then LMB", {
  expect_equal(current_league(), "lmb")
  expect_equal(with_league("LMP", current_league()), "lmp")
  expect_equal(with_league("lmp", with_league("lmb", current_league())), "lmb")
  expect_equal(current_league(), "lmb")                # the stack unwinds
  expect_error(with_league("mlb", 1), "Unknown league")
  session <- MockShinySession$new()
  session$userData$league <- "lmp"
  expect_equal(shiny::withReactiveDomain(session, current_league()), "lmp")
})

test_that("?liga= picks an available league and falls back to LMB", {
  expect_equal(league_from_query("?liga=lmp"), "lmp")
  expect_equal(league_from_query("?tab=players&liga=LMP"), "lmp")
  expect_equal(league_from_query("?liga=xyz"), "lmb")
  expect_equal(league_from_query(""), "lmb")
  withr::defer(set_available_leagues(NULL))
  set_available_leagues("lmb")
  expect_equal(league_from_query("?liga=lmp"), "lmb")
})

test_that("winter seasons are labelled with both years; keys stay as they are", {
  expect_equal(season_label(c("2025", "2018.1"), "lmb"), c("2025", "2018.1"))
  expect_equal(season_label(c("2025", "2009", "2099"), "lmp"), c("2025-26", "2009-10", "2099-00"))
  expect_equal(season_choices(c("2026", "2025"), "lmp"), c(`2026-27` = "2026", `2025-26` = "2025"))
  expect_equal(with_league("lmp", season_label("2010")), "2010-11")
})

test_that("the LMP snapshot validates and has its own cache key", {
  skip_if_no_lmp()
  expect_length(validate_gold("lmp"), 0)
  k_lmb <- snapshot_key()
  k_lmp <- with_league("lmp", snapshot_key())
  expect_match(k_lmb, "^lmb:")
  expect_match(k_lmp, "^lmp:")
  expect_equal(with_league("lmp", get_seasons("player"))[1], "2026")
  expect_equal(utils::tail(with_league("lmp", get_seasons("player")), 1), "2010")
})

test_that("LMP standings, head-to-head and evolution work without divisions", {
  skip_if_no_lmp()
  with_league("lmp", {
    expect_false(league_info()$divisions)
    s <- get_standings("2025", "league")
    expect_equal(nrow(s), 10)
    expect_true(all(is.na(s$division_id)))
    expect_equal(s$rank, 1:10)
    expect_equal(s$gb[1], 0)
    h <- get_h2h_matrix("2025")
    expect_equal(nrow(h), 10)
    expect_equal(ncol(h), 11)
    e <- get_standings_evolution("2025")
    expect_setequal(unique(e$team_id), s$team_id)
    expect_true(all(e$rank >= 1 & e$rank <= 10))
  })
  # LMB still filters by division
  expect_equal(nrow(get_h2h_matrix("2026", get_zone_division("2026", "Norte"))), 10)
})

test_that("LMB-only files give the LMP empty tables", {
  skip_if_no_lmp()
  with_league("lmp", {
    expect_length(validate_gold(), 0)                 # no legacy files required
    expect_equal(nrow(get_rosters()), 0)
    expect_equal(nrow(get_transactions()), 0)
    expect_equal(nrow(get_team_colors()), 0)
  })
  expect_gt(nrow(get_rosters()), 0)
})

test_that("LMP park factors are measured, one row per team of the season", {
  skip_if_no_lmp()
  with_league("lmp", {
    pf <- get_park_factors("2025")
    expect_equal(nrow(pf), nrow(get_standings("2025")))
    vals <- unlist(pf[grepl("^PF ", names(pf))])
    expect_gt(length(unique(stats::na.omit(vals))), 1)   # not all 100 any more
  })
})

test_that("venue names in game logs and pace come from the venue catalogue", {
  for (lg in c("lmb", if (file.exists(lmb_db_path("lmp"))) "lmp")) with_league(lg, {
    season <- get_current_season()
    expect_false(anyNA(get_game_logs(season)$venue_name))
    v <- get_venue_pace(season)
    expect_false(anyNA(v$venue_name))
    expect_false(anyNA(v$city))
  })
})

test_that("each league has its own team logos, and every image file exists", {
  lmb <- get_logos()
  expect_equal(nrow(lmb), 20)
  expect_true(all(file.exists(lmb$logo)))
  expect_true(all(grepl("logos_lmb/", lmb$logo)))
  for (lg in names(LEAGUES)) expect_true(file.exists(lmb_path("www", LEAGUES[[lg]]$logo)))
  skip_if_no_lmp()
  with_league("lmp", {
    lmp <- get_logos()
    expect_equal(nrow(lmp), 10)
    expect_true(all(file.exists(lmp$logo)))
    # every team of the latest season has a logo
    s <- get_standings(get_seasons("team")[1], scope = "league")
    expect_true(all(s$team_id %in% lmp$team_id))
  })
})

test_that("LMP pages render: standings, head-to-head, evolution and guts", {
  skip_if_no_lmp()
  with_league("lmp", {
    testServer(server_std, args = list(scope = "league"), {
      expect_type(output$standing_league, "character")
    })
    testServer(server_h2h, {
      expect_type(output$h2h_league_matrix, "character")
    })
    testServer(server_std_evol, {
      expect_type(output$rank_plot_league, "character")
    })
    expect_match(as.character(ui_guts("g")), "g-pf_dt", fixed = TRUE)
    testServer(server_guts, {
      expect_type(output$pf_dt, "character")
    })
    expect_match(as.character(ui_h2h("h")), "h-h2h_league_matrix", fixed = TRUE)
  })
  expect_match(as.character(ui_h2h("h")), "h-h2h_nte_matrix", fixed = TRUE)
})

test_that("tables show LMP seasons with both years", {
  skip_if_no_lmp()
  tbl <- with_league("lmp", lmb_table(data.frame(Year = c("2025", "2024"), HR = 1:2)))
  expect_equal(jsonlite::fromJSON(tbl$x$tag$attribs$data)$Year, c("2025-26", "2024-25"))
})

test_that("the assistant describes the LMP and its tools stay on the LMP snapshot", {
  skip_if_no_lmp()
  ds <- with_league("lmp", get_chatbot_datasets())
  p <- with_league("lmp", chat_system_prompt(ds))
  expect_match(p, "Liga Mexicana del Pacífico (LMP)", fixed = TRUE)
  expect_match(p, "de la temporada 2010-11 a la 2026-27", fixed = TRUE)
  expect_match(p, "no tiene zonas", fixed = TRUE)
  expect_false(grepl("2018.1", p, fixed = TRUE))

  tools <- with_league("lmp", chat_tools(ds))
  tools <- setNames(tools, vapply(tools, function(t) t@name, character(1)))
  expect_s7_class(tools$standings, ellmer::ToolDef)
  # Called outside with_league (as while streaming): still the LMP
  st <- tools$standings(temporada = "2025")@value
  expect_match(st, "Tomateros", fixed = TRUE)
  expect_false(grepl("division_name", st, fixed = TRUE))
})

test_that("app.R builds the LMP interface from ?liga=lmp", {
  skip_if_no_lmp()
  env <- new.env()
  app <- withr::with_dir(project_root, source("app.R", local = env)$value)
  lmp <- with_league("lmp", as.character(env$app_ui()))
  expect_match(lmp, "PeloDatero Stats", fixed = TRUE)
  expect_match(lmp, "Liga Mexicana del Pacífico", fixed = TRUE)
  expect_match(lmp, "Datos desde 2010-11", fixed = TRUE)
  expect_false(grepl("ui_zone_std_1", lmp, fixed = TRUE))
  expect_false(grepl("ui_rosters_1", lmp, fixed = TRUE))
  expect_match(lmp, "href=\"?liga=lmb\"", fixed = TRUE)
  lmb <- as.character(env$app_ui())
  expect_match(lmb, "ui_zone_std_1", fixed = TRUE)
  expect_match(lmb, "Datos desde 2005", fixed = TRUE)
  # The request's query string chooses the league
  expect_match(as.character(env$ui(list(QUERY_STRING = "?liga=lmp"))), "Liga Mexicana del Pacífico", fixed = TRUE)
  expect_match(as.character(env$ui(list(QUERY_STRING = ""))), "Liga Mexicana de Béisbol", fixed = TRUE)
})
