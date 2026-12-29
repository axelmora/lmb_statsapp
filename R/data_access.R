# ======================================================
# LMB Analytics - Data access layer
#
# The ONLY place in the app that reads data. Modules call the get_*()
# functions below; they never contain SQL nor read files.
#
# Source of truth: the Gold snapshots of lmb_etl_v4, one per league
# (data/lmb_gold.duckdb, data/lmp_gold.duckdb), each opened read-only with
# one connection per R process. Both snapshots share one schema.
#
# League: every get_*() reads the snapshot of current_league(), which is the
# league of the Shiny session (session$userData$league, set from ?liga= when
# the session starts), or the one set by with_league(), or LMB.
#
# Rules followed here:
# - SQL is built from fixed fragments; user values only travel as `?` params.
# - Filtering/aggregation happens in DuckDB; only the result is collected.
# - Joins use player_id / team_id. Gold publishes team labels (abbreviation
#   in player_*, full name in team_*) instead of team_id; those are resolved
#   to team_id here through gold.dim_team (verified 1:1 per season).
# - Innings are handled as outs. format_ip() renders baseball notation.
# - Rates are recomputed from components when aggregating (career lines).
# - Advanced metrics published by Gold are used as-is. The only exception
#   is career wOBA (decision D3), built from weights_master per season.
# ======================================================

# ---- Configuration ----------------------------------------------------

# All paths are relative to the app root (option "lmb.root", default: the
# working directory, which is the app folder when Shiny runs it).
lmb_path <- function(...) file.path(getOption("lmb.root", "."), ...)

# ---- Leagues ---------------------------------------------------------------

# Leagues the app can show. Both Gold snapshots have the same tables and
# columns; what changes are the values (docs/lmp_para_app.md):
# - divisions: LMB has zones (Norte/Sur); LMP has none (division_id NULL).
# - legacy:    the v3 files (rosters, transactions, colors) are LMB only.
# - logo:      league logo, served from www/ (team logos: data/static/team_logos.csv).
# - winter:    LMP seasons span two years; season_key "2025" is "2025-26".
LEAGUES <- list(
  lmb = list(code = "LMB", name = "Liga Mexicana de Béisbol", env = "LMB_GOLD_PATH",
             file = "lmb_gold.duckdb", divisions = TRUE, legacy = TRUE, winter = FALSE, logo = "img/logos_lmb/lmb_logo.png"),
  lmp = list(code = "LMP", name = "Liga Mexicana del Pacífico", env = "LMP_GOLD_PATH",
             file = "lmp_gold.duckdb", divisions = FALSE, legacy = FALSE, winter = TRUE, logo = "img/logos_lmp/lmp_liga_sin_patrocinador.png")
)
DEFAULT_LEAGUE <- "lmb"

# Valid league code from user text ("LMP", "lmp"); anything else is NULL.
parse_league <- function(x) {
  x <- tolower(trimws(as.character(x %||% "")))
  if (length(x) == 1 && x %in% names(LEAGUES)) x else NULL
}

# League of the current context: with_league() > Shiny session > default.
current_league <- function() {
  stack <- .lmb_db$league_stack
  if (length(stack)) return(stack[[length(stack)]])
  domain <- shiny::getDefaultReactiveDomain()
  lg <- if (!is.null(domain)) parse_league(domain$userData$league)
  lg %||% parse_league(getOption("lmb.league")) %||% DEFAULT_LEAGUE
}

# Evaluate `expr` reading the snapshot of `league` (tests, scripts, the UI
# builder and the assistant's tools, which may run outside the session).
with_league <- function(league, expr) {
  league <- parse_league(league) %||% stop("Unknown league: ", league)
  .lmb_db$league_stack <- c(.lmb_db$league_stack, league)
  on.exit(.lmb_db$league_stack <- utils::head(.lmb_db$league_stack, -1), add = TRUE)
  force(expr)
}

league_info <- function(league = current_league()) LEAGUES[[league]]

lmb_db_path <- function(league = current_league()) {
  info <- league_info(league)
  Sys.getenv(info$env, lmb_path("data", info$file))
}

# Display label of a season key: "2025" -> "2025-26" in a winter league,
# unchanged otherwise. Keys stay as they are in every query.
season_label <- function(season, league = current_league()) {
  season <- as.character(season)
  if (!league_info(league)$winter) return(season)
  y <- suppressWarnings(as.integer(substr(season, 1, 4)))
  ifelse(is.na(y), season, sprintf("%d-%02d", y, (y + 1L) %% 100L))
}

# Named vector for selectInput(): names = label, values = season key.
season_choices <- function(seasons, league = current_league()) {
  stats::setNames(as.character(seasons), season_label(seasons, league))
}

# Legacy v3 files kept by decision (D7 transactions, D8 rosters) and static
# assets that are not ETL data (team colors, venue capacity: D9).
lmb_legacy_files <- list(
  rosters      = "data/cache/rosters.rds",
  trans        = "data/cache/trans.rds",
  colors_nte   = "data/cache/team_colors_nte.rds",
  colors_sur   = "data/cache/team_colors_sur.rds",
  capacity     = "data/static/venue_capacity.csv"
)
legacy_path <- function(name) lmb_path(lmb_legacy_files[[name]])

# Team logos of both leagues (league, team_id, team, logo); image paths are
# relative to the app root, under www/img/logos_<league>/.
TEAM_LOGOS_FILE <- "data/static/team_logos.csv"

PYTHAG_EXPONENT <- 1.83   # decision D4

# Metadata columns published by the ETL that the UI never shows.
GOLD_META_COLS <- c("source", "calculated_at", "model_version", "source_batch_id")

# Tables and columns the app needs. Checked at startup by validate_gold().
GOLD_REQUIRED <- list(
  player_hitting  = c("Year", "PlayerId", "Name", "Team", "Qualified", "PA", "AB", "H",
                      "BB", "IBB", "HBP", "SF", "1B", "2B", "3B", "HR", "wOBA", "mWAR"),
  player_pitching = c("Year", "PlayerId", "Name", "Team", "Qualified", "Outs", "ER", "H",
                      "BB", "K", "BF", "W", "L", "SV", "HLD", "mWAR"),
  player_fielding = c("Year", "PlayerId", "Name", "Team", "POS", "Qualified"),
  hitting_season_base  = c("season_key", "player_id", "team_id", "games_played",
                           "plate_appearances", "at_bats", "hits", "doubles", "triples",
                           "home_runs", "rbi", "base_on_balls", "intentional_walks",
                           "hit_by_pitch", "sac_flies", "stolen_bases", "total_bases"),
  pitching_season_base = c("season_key", "player_id", "team_id", "games_played",
                           "outs_pitched", "earned_runs", "hits", "base_on_balls",
                           "strike_outs", "batters_faced", "wins", "losses", "saves", "holds"),
  team_hitting  = c("Season", "Team"),
  team_pitching = c("Season", "Team"),
  team_fielding = c("Season", "Team"),
  dim_team   = c("team_id", "year", "full_name", "abbreviation", "club_name",
                 "division_id", "division_name", "venue_id", "venue_name"),
  dim_venue  = c("venue_id", "venue_name", "city", "state"),
  dim_player = c("player_id", "full_name", "birth_date", "birth_country", "bat_side",
                 "pitch_hand", "primary_position"),
  dim_game   = c("game_id", "season_key", "year", "game_date", "game_number", "venue_id",
                 "team_id_away", "team_id_home", "score_away", "score_home",
                 "attendance", "first_pitch", "game_minutes"),
  player_season_bio      = c("season_key", "player_id", "team_id", "age_jun30", "origen",
                             "birth_country_norm", "bat_side", "pitch_hand"),
  team_game_results      = c("season_key", "game_id", "game_date", "team_id", "result"),
  standings_current      = c("season_key", "team_id", "division_id", "division_name",
                             "gp", "w", "l", "pct", "rs", "ra", "rd", "gb", "div_rank"),
  standings_daily        = c("season_key", "game_date", "team_id", "division_id", "div_rank"),
  hth_results            = c("season_key", "team_id", "opp_team_id", "w", "l"),
  team_attendance_season = c("season_key", "team_id", "home_games", "games_with_att",
                             "total_attendance", "avg_attendance", "high_attendance",
                             "low_attendance"),
  venue_pace_season      = c("season_key", "venue_id", "venue_name", "home_team_id",
                             "games", "avg_minutes", "runs_per_game", "pitches_per_game",
                             "sec_per_pitch"),
  weights_master = c("Season", "LgwOBA", "wOBAScale", "wBB", "wHBP", "w1B", "w2B", "w3B",
                     "wHR", "R/PA", "cFIP", "runSB", "runCS", "RpW"),
  park_factors   = c("Team", "team_id", "season_key", "PF"),
  model_runs     = c("season_key", "calculated_at", "model_version")
)

# ---- Connection ---------------------------------------------------------

# Per-league state: connection, snapshot metadata and assistant datasets,
# each a list keyed by league code.
.lmb_db <- new.env(parent = emptyenv())
.lmb_db$con <- list()
.lmb_db$snapshot <- list()
.lmb_db$chat <- list()
.lmb_db$league_stack <- character()

# One read-only connection per league and process, opened lazily.
db_conn <- function(league = current_league()) {
  con <- .lmb_db$con[[league]]
  if (is.null(con) || !DBI::dbIsValid(con)) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = lmb_db_path(league), read_only = TRUE)
    .lmb_db$con[[league]] <- con
  }
  con
}

db_close <- function() {
  for (con in .lmb_db$con) {
    if (!is.null(con) && DBI::dbIsValid(con)) DBI::dbDisconnect(con, shutdown = TRUE)
  }
  .lmb_db$con <- list()
  .lmb_db$snapshot <- list()
  .lmb_db$chat <- list()
  invisible(TRUE)
}

# Run a parameterised query on the current league's snapshot.
db_get <- function(sql, params = NULL) {
  if (length(params)) {
    DBI::dbGetQuery(db_conn(), sql, params = unname(params))
  } else {
    DBI::dbGetQuery(db_conn(), sql)
  }
}

# Assemble "WHERE a AND b" from fixed clause fragments. Each element of
# `filters` is list(clause = "<sql with ?>", value = <value or NULL>);
# fragments whose value is NULL/"All"/empty are skipped.
build_where <- function(filters) {
  keep <- Filter(function(f) is_active_filter(f$value), filters)
  if (!length(keep)) return(list(sql = "", params = list()))
  list(
    sql    = paste("WHERE", paste(vapply(keep, `[[`, "", "clause"), collapse = " AND ")),
    params = lapply(keep, `[[`, "value")
  )
}

is_active_filter <- function(x) {
  !is.null(x) && length(x) == 1 && !is.na(x) && !identical(as.character(x), "All") &&
    nzchar(as.character(x))
}

# ---- Startup validation -------------------------------------------------

# Returns a character vector of problems (empty when everything is fine) for
# the snapshot of `league`. Legacy files are checked only for the league
# that uses them.
validate_gold <- function(league = current_league()) {
  with_league(league, validate_gold_current())
}

validate_gold_current <- function(path = lmb_db_path()) {
  if (!file.exists(path)) {
    return(sprintf("No se encontró el archivo de datos '%s'.", path))
  }
  problems <- character()
  cols <- tryCatch(
    db_get("SELECT table_name, column_name FROM duckdb_columns() WHERE schema_name = 'gold'"),
    error = function(e) {
      problems <<- sprintf("No se pudo abrir '%s': %s", path, conditionMessage(e))
      NULL
    }
  )
  if (is.null(cols)) return(problems)

  for (tbl in names(GOLD_REQUIRED)) {
    have <- cols$column_name[cols$table_name == tbl]
    if (!length(have)) {
      problems <- c(problems, sprintf("Falta la tabla gold.%s.", tbl))
      next
    }
    missing <- setdiff(GOLD_REQUIRED[[tbl]], have)
    if (length(missing)) {
      problems <- c(problems, sprintf("gold.%s no tiene las columnas: %s.",
                                      tbl, paste(missing, collapse = ", ")))
    }
  }

  for (nm in if (league_info()$legacy) names(lmb_legacy_files)) {
    if (!file.exists(legacy_path(nm))) {
      problems <- c(problems, sprintf("No se encontró el archivo '%s'.", lmb_legacy_files[[nm]]))
    }
  }
  problems
}

# Leagues whose snapshot passed validation at startup (set by app.R with
# set_available_leagues()); before that, every league counts as available.
available_leagues <- function() .lmb_db$available %||% names(LEAGUES)
set_available_leagues <- function(leagues) .lmb_db$available <- leagues

# League requested in a query string ("?liga=lmp"), if it is available.
league_from_query <- function(query_string) {
  q <- shiny::parseQueryString(query_string %||% "")
  lg <- parse_league(q$liga)
  if (!is.null(lg) && lg %in% available_leagues()) lg else DEFAULT_LEAGUE
}

# ---- Snapshot metadata --------------------------------------------------

# Date of the data, model version and calculation time. `key` is used as
# part of every bindCache() key so a new snapshot invalidates the cache.
snapshot_info <- function() {
  league <- current_league()
  if (!is.null(.lmb_db$snapshot[[league]])) return(.lmb_db$snapshot[[league]])
  meta <- db_get("
    SELECT
      (SELECT max(game_date) FROM gold.dim_game)                  AS data_through,
      (SELECT string_agg(DISTINCT model_version, ', ') FROM gold.model_runs) AS model_version,
      (SELECT max(calculated_at) FROM gold.model_runs)            AS calculated_at
  ")
  info <- list(
    data_through  = as.Date(meta$data_through),
    model_version = meta$model_version,
    calculated_at = meta$calculated_at,
    # The league is part of the key, so the cache never mixes snapshots
    key = paste0(league, ":", meta$model_version, "@", format(meta$calculated_at, "%Y%m%d%H%M%S"))
  )
  .lmb_db$snapshot[[league]] <- info
  info
}

snapshot_key <- function() snapshot_info()$key

# ---- Formatting helpers ----------------------------------------------------

# Baseball innings notation from outs: 317 -> "105.2". Never sum the output.
format_ip <- function(outs) {
  out <- ifelse(is.na(outs), NA_character_,
                sprintf("%d.%d", as.integer(outs %/% 3), as.integer(outs %% 3)))
  out
}

# Calendar year of a season key ("2018.1" -> 2018).
season_year <- function(season) as.integer(substr(as.character(season), 1, 4))

# ---- Lookups -------------------------------------------------------------

# Seasons available for a given area, most recent first.
get_seasons <- function(scope = c("player", "team", "games")) {
  scope <- match.arg(scope)
  sql <- switch(scope,
    player = "SELECT DISTINCT Year AS season FROM gold.player_hitting",
    team   = "SELECT DISTINCT Season AS season FROM gold.team_hitting",
    games  = "SELECT DISTINCT season_key AS season FROM gold.dim_game"
  )
  s <- db_get(sql)$season
  s[order(as.numeric(s), decreasing = TRUE)]
}

# Teams that played in a season (or every franchise when season is NULL,
# labelled with its most recent name).
get_teams <- function(season = NULL) {
  if (is_active_filter(season)) {
    db_get("
      SELECT team_id, year, full_name, abbreviation, club_name,
             division_id, division_name, venue_id, venue_name
      FROM gold.dim_team WHERE year = ? ORDER BY full_name",
      list(season_year(season)))
  } else {
    db_get("
      SELECT team_id, year, full_name, abbreviation, club_name,
             division_id, division_name, venue_id, venue_name
      FROM gold.dim_team
      QUALIFY row_number() OVER (PARTITION BY team_id ORDER BY year DESC) = 1
      ORDER BY full_name")
  }
}

# Named vector for selectInput(): names = label, values = team_id.
team_choices <- function(season = NULL) {
  t <- get_teams(season)
  stats::setNames(as.character(t$team_id), t$full_name)
}

# ---- Player season tables ---------------------------------------------

# Shared SQL for player_* tables: adds team_id resolved via dim_team and
# drops ETL metadata columns. `tbl` is a fixed internal name, never input.
player_table_sql <- function(tbl) {
  sprintf("
    SELECT p.* EXCLUDE (%s), t.team_id
    FROM gold.%s p
    LEFT JOIN gold.dim_team t
      ON t.abbreviation = p.Team AND t.year = CAST(left(p.Year, 4) AS INTEGER)",
    paste(sprintf('"%s"', GOLD_META_COLS), collapse = ", "), tbl)
}

# Minimum sample levels shared by every player view. "qual" uses Gold's own
# Qualified flag; the others are fixed thresholds per table (PA for hitting,
# outs for pitching, innings for fielding).
MIN_LEVELS <- list(
  low  = c(player_hitting = 50,  player_pitching = 45,  player_fielding = 100),
  mid  = c(player_hitting = 100, player_pitching = 90,  player_fielding = 300),
  high = c(player_hitting = 200, player_pitching = 180, player_fielding = 600)
)
MIN_COLUMN <- c(player_hitting = "PA", player_pitching = "Outs", player_fielding = "INN")

min_level_clause <- function(tbl, min_level) {
  if (!is_active_filter(min_level) || identical(min_level, "all")) return(NULL)
  if (identical(min_level, "qual")) return(list(clause = "p.Qualified = ?", value = "YES"))
  stopifnot(min_level %in% names(MIN_LEVELS))
  list(clause = sprintf('p."%s" >= ?', MIN_COLUMN[[tbl]]), value = MIN_LEVELS[[min_level]][[tbl]])
}

# Season rows of player_* tables. `qualified` ("YES"/"NO") is kept for older
# callers; `min_level` ("qual", "all", "low", "mid", "high") is the shared
# minimum-sample filter. Position applies to tables with a POS column.
get_player_table <- function(tbl, season = NULL, team_id = NULL, qualified = NULL,
                             position = NULL, min_level = NULL, player_id = NULL) {
  stopifnot(tbl %in% c("player_hitting", "player_pitching", "player_fielding"))
  w <- build_where(c(
    list(
      list(clause = "p.Year = ?",      value = if (is_active_filter(season)) as.character(season)),
      list(clause = "t.team_id = ?",   value = if (is_active_filter(team_id)) as.integer(team_id)),
      list(clause = "p.PlayerId = ?",  value = if (is_active_filter(player_id)) as.integer(player_id)),
      list(clause = "p.Qualified = ?", value = qualified),
      list(clause = "p.POS = ?",       value = position)
    ),
    Filter(Negate(is.null), list(min_level_clause(tbl, min_level)))
  ))
  db_get(paste(player_table_sql(tbl), w$sql, "ORDER BY p.Year DESC, p.Name"), w$params)
}

get_player_hitting  <- function(season = NULL, team_id = NULL, qualified = NULL,
                                position = NULL, min_level = NULL, player_id = NULL) {
  get_player_table("player_hitting", season, team_id, qualified, position, min_level, player_id)
}
get_player_pitching <- function(season = NULL, team_id = NULL, qualified = NULL,
                                min_level = NULL, player_id = NULL) {
  get_player_table("player_pitching", season, team_id, qualified, NULL, min_level, player_id)
}
get_player_fielding <- function(season = NULL, team_id = NULL, qualified = NULL,
                                position = NULL, min_level = NULL, player_id = NULL) {
  get_player_table("player_fielding", season, team_id, qualified, position, min_level, player_id)
}

# Lower-case, accent-free text for searching names ("José" matches "jose").
normalize_text <- function(x) {
  tolower(chartr("ÁÉÍÓÚÜÑáéíóúüñÀÈÌÒÙàèìòùÂÊÎÔÛâêîôûÇç", "AEIOUUNaeiouunAEIOUaeiouAEIOUaeiouCc", x))
}

# Rows whose name contains every word of the query, ignoring accents/case.
filter_by_name <- function(df, query, col = "Name") {
  words <- strsplit(trimws(normalize_text(query %||% "")), "\\s+")[[1]]
  words <- words[nzchar(words)]
  if (!length(words) || !nrow(df)) return(df)
  name <- normalize_text(df[[col]])
  keep <- Reduce(`&`, lapply(words, function(w) grepl(w, name, fixed = TRUE)))
  df[keep, , drop = FALSE]
}

# ---- Team season tables -----------------------------------------------------

team_table_sql <- function(tbl) {
  # team_* repeat the season in Season and (some) Year; keep Season only.
  drop <- c(GOLD_META_COLS, if (tbl != "team_pitching") "Year")
  sprintf("
    SELECT s.* EXCLUDE (%s), t.team_id, t.abbreviation
    FROM gold.%s s
    LEFT JOIN gold.dim_team t
      ON t.full_name = s.Team AND t.year = CAST(left(s.Season, 4) AS INTEGER)",
    paste(sprintf('"%s"', drop), collapse = ", "), tbl)
}

get_team_table <- function(tbl, season = NULL, team_id = NULL) {
  stopifnot(tbl %in% c("team_hitting", "team_pitching", "team_fielding"))
  w <- build_where(list(
    list(clause = "s.Season = ?",  value = if (is_active_filter(season)) as.character(season)),
    list(clause = "t.team_id = ?", value = if (is_active_filter(team_id)) as.integer(team_id))
  ))
  db_get(paste(team_table_sql(tbl), w$sql, "ORDER BY s.Season DESC, s.Team"), w$params)
}

get_team_hitting  <- function(season = NULL, team_id = NULL) get_team_table("team_hitting", season, team_id)
get_team_pitching <- function(season = NULL, team_id = NULL) get_team_table("team_pitching", season, team_id)
get_team_fielding <- function(season = NULL, team_id = NULL) get_team_table("team_fielding", season, team_id)

# ---- Home page -------------------------------------------------------------

get_home_stats <- function() {
  db_get("
    SELECT
      (SELECT count(DISTINCT Year)     FROM gold.player_hitting) AS years,
      (SELECT count(DISTINCT PlayerId) FROM gold.player_hitting) AS players,
      (SELECT count(*)                 FROM gold.dim_game)       AS games")
}

# ---- Standings -----------------------------------------------------------

# Standings for a season. scope = "division" keeps div_rank and GB within
# each division; "league" ranks all teams by pct and recomputes GB against
# the overall leader. Streak comes from team_game_results; the Pythagorean
# columns use PYTHAG_EXPONENT (decision D4).
get_standings <- function(season, scope = c("division", "league")) {
  scope <- match.arg(scope)
  s <- db_get("
    WITH ordered AS (
      SELECT r.team_id, r.result,
             row_number() OVER (PARTITION BY r.team_id
                                ORDER BY g.game_date DESC, g.game_number DESC, r.game_id DESC) AS rn
      FROM gold.team_game_results r
      JOIN gold.dim_game g USING (game_id)
      WHERE r.season_key = ?
    ),
    last AS (SELECT team_id, result AS last_result FROM ordered WHERE rn = 1),
    streak AS (
      SELECT o.team_id, l.last_result,
             coalesce(min(CASE WHEN o.result <> l.last_result THEN o.rn END) - 1, max(o.rn)) AS len
      FROM ordered o JOIN last l USING (team_id)
      GROUP BY o.team_id, l.last_result
    )
    SELECT s.team_id, t.club_name, t.full_name, t.abbreviation, s.division_id, s.division_name,
           s.div_rank, s.gp, s.w, s.l, s.pct, s.gb, s.rs, s.ra, s.rd,
           st.last_result || CAST(st.len AS VARCHAR) AS streak
    FROM gold.standings_current s
    JOIN gold.dim_team t ON t.team_id = s.team_id AND t.year = CAST(left(s.season_key, 4) AS INTEGER)
    LEFT JOIN streak st ON st.team_id = s.team_id
    WHERE s.season_key = ?",
    list(as.character(season), as.character(season)))

  py <- s$rs^PYTHAG_EXPONENT / (s$rs^PYTHAG_EXPONENT + s$ra^PYTHAG_EXPONENT)
  s$PyWPct <- round(py, 3)
  s$PyW    <- round(py * s$gp)
  s$PyL    <- s$gp - s$PyW
  s$LuckW  <- s$w - s$PyW

  if (scope == "league") {
    s <- s[order(-s$pct, -s$w), ]
    lead <- s[1, ]
    s$rank <- seq_len(nrow(s))
    s$gb   <- ((lead$w - s$w) + (s$l - lead$l)) / 2
  } else {
    s <- s[order(s$division_name, s$div_rank), ]
    s$rank <- s$div_rank
  }
  rownames(s) <- NULL
  s
}

# Head-to-head W-L between teams of one division (or the whole league when
# division_id is NULL, as in the LMP), as a wide matrix of "W-L" strings
# (rows = team, columns = opponent abbreviation).
get_h2h_matrix <- function(season, division_id = NULL) {
  by_div <- is_active_filter(division_id)
  h <- db_get(sprintf("
    SELECT ta.abbreviation AS team, tb.abbreviation AS opp, r.w, r.l
    FROM gold.hth_results r
    JOIN gold.dim_team ta ON ta.team_id = r.team_id     AND ta.year = CAST(left(r.season_key, 4) AS INTEGER)
    JOIN gold.dim_team tb ON tb.team_id = r.opp_team_id AND tb.year = ta.year
    WHERE r.season_key = ? %s
    ORDER BY team, opp", if (by_div) "AND ta.division_id = ? AND tb.division_id = ?" else ""),
    c(list(as.character(season)),
      if (by_div) list(as.integer(division_id), as.integer(division_id))))
  if (!nrow(h)) return(data.frame(Team = character()))
  teams <- sort(unique(c(h$team, h$opp)))
  m <- matrix("-", length(teams), length(teams), dimnames = list(teams, teams))
  m[cbind(h$team, h$opp)] <- paste0(h$w, "-", h$l)
  data.frame(Team = teams, m, check.names = FALSE, row.names = NULL)
}

# Daily division rank, for the standings-evolution chart. With division_id
# NULL (LMP, no divisions) every team is returned; there div_rank is already
# the rank in the whole league.
get_standings_evolution <- function(season, division_id = NULL) {
  by_div <- is_active_filter(division_id)
  db_get(sprintf("
    SELECT d.game_date AS date, t.abbreviation AS team, d.team_id, d.div_rank AS rank
    FROM gold.standings_daily d
    JOIN gold.dim_team t ON t.team_id = d.team_id AND t.year = CAST(left(d.season_key, 4) AS INTEGER)
    WHERE d.season_key = ? %s
    ORDER BY date, rank", if (by_div) "AND d.division_id = ?" else ""),
    c(list(as.character(season)), if (by_div) list(as.integer(division_id))))
}

# Divisions present in a season (Norte/Sur today; other names in the past).
get_divisions <- function(season) {
  db_get("
    SELECT DISTINCT division_id, division_name
    FROM gold.standings_current WHERE season_key = ? ORDER BY division_name",
    list(as.character(season)))
}

# ---- Game logs -------------------------------------------------------------

# One row per game with each team's record after that game. Venue names come
# from the venue catalogue (gold.dim_venue), which covers every venue in dim_game.
get_game_logs <- function(season, team_id = NULL) {
  team_filter <- if (is_active_filter(team_id)) "AND (g.team_id_away = ? OR g.team_id_home = ?)" else ""
  params <- c(list(as.character(season), as.character(season)),
              if (is_active_filter(team_id)) list(as.integer(team_id), as.integer(team_id)))
  db_get(sprintf("
    WITH rec AS (
      SELECT r.game_id, r.team_id,
             sum((r.result = 'W')::INT) OVER w AS wins,
             sum((r.result = 'L')::INT) OVER w AS losses
      FROM gold.team_game_results r
      JOIN gold.dim_game g USING (game_id)
      WHERE r.season_key = ?
      WINDOW w AS (PARTITION BY r.team_id ORDER BY g.game_date, g.game_number, r.game_id
                   ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)
    )
    SELECT g.game_id, g.game_date, g.game_number,
           ta.full_name AS away, ra.wins AS away_w, ra.losses AS away_l, g.score_away,
           th.full_name AS home, rh.wins AS home_w, rh.losses AS home_l, g.score_home,
           v.venue_name, g.attendance, g.first_pitch, g.game_minutes,
           g.team_id_away, g.team_id_home
    FROM gold.dim_game g
    JOIN gold.dim_team ta ON ta.team_id = g.team_id_away AND ta.year = g.year
    JOIN gold.dim_team th ON th.team_id = g.team_id_home AND th.year = g.year
    LEFT JOIN rec ra ON ra.game_id = g.game_id AND ra.team_id = g.team_id_away
    LEFT JOIN rec rh ON rh.game_id = g.game_id AND rh.team_id = g.team_id_home
    LEFT JOIN gold.dim_venue v ON v.venue_id = g.venue_id
    WHERE g.season_key = ? %s
    ORDER BY g.game_date DESC, g.game_number DESC, g.game_id DESC", team_filter),
    params)
}

# ---- Pace of play (decision D5: metrics as published by Gold) ----------------

# venue_pace_season carries the home team with the most games at the venue
# that season; dim_team.venue_id would give one venue per team and miss
# alternate parks. Name and city come from the venue catalogue (dim_venue).
get_venue_pace <- function(season) {
  db_get("
    SELECT p.venue_id, coalesce(v.venue_name, p.venue_name) AS venue_name, v.city,
           p.home_team_id, t.full_name AS home_team, p.games,
           p.avg_minutes, p.runs_per_game, p.pitches_per_game, p.sec_per_pitch
    FROM gold.venue_pace_season p
    LEFT JOIN gold.dim_venue v ON v.venue_id = p.venue_id
    LEFT JOIN gold.dim_team t ON t.team_id = p.home_team_id AND t.year = ?
    WHERE p.season_key = ?
    ORDER BY p.games DESC, p.venue_name",
    list(season_year(season), as.character(season)))
}

# League-wide pace from the same published venue rows, weighted by games:
# averages per game are exact under weighting, and seconds per pitch is the
# ratio of totals (sec_per_pitch = 60 * avg_minutes / pitches_per_game).
get_league_pace <- function(season) {
  db_get("
    SELECT sum(games) AS games,
           sum(avg_minutes * games) / sum(games)      AS avg_minutes,
           sum(runs_per_game * games) / sum(games)    AS runs_per_game,
           sum(pitches_per_game * games) / sum(games) AS pitches_per_game,
           60 * sum(avg_minutes * games) / sum(pitches_per_game * games) AS sec_per_pitch
    FROM gold.venue_pace_season WHERE season_key = ?",
    list(as.character(season)))
}

# ---- Attendance (decision D9: capacity from a static, hand-kept file) --------

get_venue_capacity <- function() {
  cap <- utils::read.csv(legacy_path("capacity"), stringsAsFactors = FALSE)
  cap[, c("venue_id", "capacity")]
}

# Venues come from venue_pace_season (home_team_id = the team): a team that
# played home games in more than one park gets all of them, most games first,
# and a capacity weighted by games there (NA if any of its parks has none).
get_attendance <- function(season) {
  a <- db_get("
    WITH away AS (
      SELECT team_id_away AS team_id, avg(attendance) AS avg_away_attendance
      FROM gold.dim_game WHERE season_key = ? AND attendance IS NOT NULL
      GROUP BY 1
    )
    SELECT a.team_id, t.full_name, a.home_games, a.games_with_att,
           a.avg_attendance, a.total_attendance, a.high_attendance, a.low_attendance,
           w.avg_away_attendance
    FROM gold.team_attendance_season a
    JOIN gold.dim_team t ON t.team_id = a.team_id AND t.year = CAST(left(a.season_key, 4) AS INTEGER)
    LEFT JOIN away w ON w.team_id = a.team_id
    WHERE a.season_key = ?
    ORDER BY a.avg_attendance DESC",
    list(as.character(season), as.character(season)))
  v <- db_get("
    SELECT p.home_team_id AS team_id, p.venue_id,
           coalesce(v.venue_name, p.venue_name) AS venue_name, p.games
    FROM gold.venue_pace_season p
    LEFT JOIN gold.dim_venue v ON v.venue_id = p.venue_id
    WHERE p.season_key = ?
    ORDER BY p.games DESC, venue_name",
    list(as.character(season)))
  cap <- get_venue_capacity()
  v$capacity <- cap$capacity[match(v$venue_id, cap$venue_id)]
  by_team <- split(v, v$team_id)
  team_venues <- function(id) by_team[[as.character(id)]]
  a$venue_name <- vapply(a$team_id, function(id) {
    x <- team_venues(id)
    if (is.null(x)) NA_character_ else paste(x$venue_name, collapse = " / ")
  }, character(1))
  a$capacity <- vapply(a$team_id, function(id) {
    x <- team_venues(id)
    if (is.null(x) || anyNA(x$capacity)) NA_real_ else sum(x$capacity * x$games) / sum(x$games)
  }, numeric(1))
  a$capacity <- round(a$capacity)
  a$capacity_pct <- round(100 * a$avg_attendance / a$capacity, 1)
  a
}

# ---- Guts and park factors -------------------------------------------------

get_guts <- function() {
  g <- db_get('
    SELECT Season, LgwOBA AS "wOBA", wOBAScale, wHBP, wBB, w1B, w2B, w3B, wHR,
           "R/PA", cFIP, runSB, runCS, RpW
    FROM gold.weights_master')
  g[order(as.numeric(g$Season), decreasing = TRUE), ]
}

# Park factors for the teams of `season`, one column per recent season plus
# a simple mean of the last 5 seasons with data (decision D6).
get_park_factors <- function(season, n_seasons = 6) {
  pf <- db_get("
    SELECT t_now.team_id, t_now.abbreviation, t_now.full_name, p.season_key, p.PF
    FROM gold.park_factors p
    JOIN gold.dim_team t_then
      ON t_then.abbreviation = p.team_id AND t_then.year = CAST(left(p.season_key, 4) AS INTEGER)
    JOIN gold.dim_team t_now
      ON t_now.team_id = t_then.team_id AND t_now.year = ?",
    list(season_year(season)))
  if (!nrow(pf)) return(pf)
  seasons <- unique(pf$season_key)
  seasons <- seasons[order(as.numeric(seasons), decreasing = TRUE)]
  shown   <- head(seasons, n_seasons)
  wide <- stats::reshape(pf[pf$season_key %in% shown,
                            c("team_id", "abbreviation", "full_name", "season_key", "PF")],
                         idvar = c("team_id", "abbreviation", "full_name"),
                         timevar = "season_key", direction = "wide")
  names(wide) <- sub("^PF\\.", "PF ", names(wide))
  wide <- wide[, c("team_id", "abbreviation", "full_name", paste("PF", shown))]
  avg5 <- vapply(wide$team_id, function(id) {
    x <- pf[pf$team_id == id, ]
    x <- x[order(as.numeric(x$season_key), decreasing = TRUE), ]
    mean(head(x$PF, 5))
  }, numeric(1), USE.NAMES = FALSE)
  wide$avg_5 <- round(avg5, 1)
  rownames(wide) <- NULL
  wide[order(wide$full_name), ]
}

# ---- Rosters, players used and transactions -----------------------------------

# v3 legacy files label teams by full name only; resolve them to team_id once
# using the team catalogue of the latest season (decisions D7/D8).
legacy_team_ids <- function(full_names) {
  t <- get_teams()
  t$team_id[match(full_names, t$full_name)]
}

# The v3 files exist only for the LMB; other leagues get empty tables with
# the same columns.
legacy_rds <- function(name) {
  df <- as.data.frame(readRDS(legacy_path(name)))
  if (league_info()$legacy) df else df[0, , drop = FALSE]
}

get_rosters <- function(team_id = NULL) {
  r <- legacy_rds("rosters")
  r$team_id <- legacy_team_ids(r$Team)
  if (is_active_filter(team_id)) r <- r[r$team_id %in% as.integer(team_id), ]
  r
}

get_transactions <- function(team_id = NULL) {
  tr <- legacy_rds("trans")
  tr$team_id <- legacy_team_ids(tr$Team)
  if (is_active_filter(team_id)) tr <- tr[tr$team_id %in% as.integer(team_id), ]
  tr[order(tr$Date, decreasing = TRUE), ]
}

# Players who appeared for a team in a season (from Gold, decision D8).
get_players_used <- function(season, team_id = NULL) {
  team_filter <- if (is_active_filter(team_id)) "AND b.team_id = ?" else ""
  params <- c(list(as.character(season)),
              if (is_active_filter(team_id)) list(as.integer(team_id)))
  db_get(sprintf("
    SELECT b.player_id, p.full_name, t.full_name AS team, b.team_id,
           p.primary_position, b.bat_side, b.pitch_hand, b.age_jun30,
           p.birth_date, b.birth_country_norm, b.origen
    FROM gold.player_season_bio b
    JOIN gold.dim_player p USING (player_id)
    JOIN gold.dim_team t ON t.team_id = b.team_id AND t.year = CAST(left(b.season_key, 4) AS INTEGER)
    WHERE b.season_key = ? %s
    ORDER BY team, p.full_name", team_filter), params)
}

# ---- Player comparison -----------------------------------------------------

# Players with at least one season of the given kind, labelled with their
# span so namesakes can be told apart. Values are player_id.
# Gold publishes some rows whose PlayerId is a team_id (decisions credited to
# a team, no player behind them); those are not selectable as players.
get_player_index <- function(kind = c("hitting", "pitching")) {
  kind <- match.arg(kind)
  tbl <- if (kind == "hitting") "player_hitting" else "player_pitching"
  db_get(sprintf("
    SELECT PlayerId AS player_id, any_value(Name) AS name,
           min(left(Year, 4)) AS first_year, max(left(Year, 4)) AS last_year
    FROM gold.%s
    WHERE PlayerId NOT IN (SELECT team_id FROM gold.dim_team)
    GROUP BY PlayerId ORDER BY name", tbl))
}

# Season rows (one per team) of a player, for the season selector.
get_player_seasons <- function(player_id, kind = c("hitting", "pitching")) {
  kind <- match.arg(kind)
  tbl <- if (kind == "hitting") "player_hitting" else "player_pitching"
  db_get(sprintf("
    SELECT Year AS season, Team AS team
    FROM gold.%s WHERE PlayerId = ?
    ORDER BY CAST(Year AS DOUBLE) DESC, Team", tbl),
    list(as.integer(player_id)))
}

# One season line (season + team) for the comparison table.
get_hitter_season_line <- function(player_id, season, team) {
  db_get('
    SELECT Name, Year, Team, mWAR, GP, PA, H, RBI, SB, HR, AVG, OBP, SLG, OPS, wOBA
    FROM gold.player_hitting WHERE PlayerId = ? AND Year = ? AND Team = ?',
    list(as.integer(player_id), as.character(season), as.character(team)))
}

get_pitcher_season_line <- function(player_id, season, team) {
  db_get('
    SELECT Name, Year, Team, mWAR, GP, Outs, ERA, W, L, SV, HLD, WHIP, "K%", FIP
    FROM gold.player_pitching WHERE PlayerId = ? AND Year = ? AND Team = ?',
    list(as.integer(player_id), as.character(season), as.character(team)))
}

# Career hitting line: counts summed, rates recomputed from components,
# mWAR summed (additive), wOBA built with each season's weights (D3).
get_hitter_career <- function(player_id) {
  db_get('
    WITH s AS (
      SELECT h.*, w.wBB, w.wHBP, w.w1B, w.w2B, w.w3B, w.wHR
      FROM gold.player_hitting h
      LEFT JOIN gold.weights_master w ON w.Season = h.Year
      WHERE h.PlayerId = ?
    )
    SELECT any_value(Name) AS Name,
           count(DISTINCT Year) AS Years,
           sum(mWAR) AS mWAR, sum(GP) AS GP, sum(PA) AS PA, sum(H) AS H, sum(RBI) AS RBI,
           sum(SB) AS SB, sum(HR) AS HR,
           sum(H) / nullif(sum(AB), 0) AS AVG,
           (sum(H) + sum(BB) + sum(HBP)) / nullif(sum(AB) + sum(BB) + sum(HBP) + sum(SF), 0) AS OBP,
           sum(TB) / nullif(sum(AB), 0) AS SLG,
           -- wOBA only over seasons that have league weights
           sum(wBB * (BB - IBB) + wHBP * HBP + w1B * "1B" + w2B * "2B" + w3B * "3B" + wHR * HR)
             / nullif(sum(CASE WHEN wBB IS NOT NULL THEN AB + BB - IBB + SF + HBP END), 0) AS wOBA
    FROM s',
    list(as.integer(player_id))) |>
    transform(OPS = OBP + SLG)
}

# Career pitching line: outs summed, ERA/WHIP/K% recomputed, mWAR summed.
get_pitcher_career <- function(player_id) {
  db_get('
    SELECT any_value(Name) AS Name,
           count(DISTINCT Year) AS Years,
           sum(mWAR) AS mWAR, sum(GP) AS GP, sum(Outs) AS Outs,
           sum(K) AS K, sum(BB) AS BB,
           27.0 * sum(ER) / nullif(sum(Outs), 0) AS ERA,
           sum(W) AS W, sum(L) AS L, sum(SV) AS SV, sum(HLD) AS HLD,
           3.0 * (sum(BB) + sum(H)) / nullif(sum(Outs), 0) AS WHIP,
           100.0 * sum(K) / nullif(sum(BF), 0) AS "K%"
    FROM gold.player_pitching WHERE PlayerId = ?',
    list(as.integer(player_id)))
}

# ---- League leaders -------------------------------------------------------

# Leader categories. `rate` categories respect the minimum-sample filter;
# counting categories rank everyone (relievers lead saves without qualifying).
# `desc = FALSE` ranks the lowest value first.
LEADER_STATS <- list(
  hitting = list(
    AVG    = list(label = "Promedio (AVG)", rate = TRUE,  desc = TRUE),
    OBP    = list(label = "Embasado (OBP)", rate = TRUE,  desc = TRUE),
    SLG    = list(label = "Slugging (SLG)", rate = TRUE,  desc = TRUE),
    OPS    = list(label = "OPS",            rate = TRUE,  desc = TRUE),
    `wRC+` = list(label = "wRC+",           rate = TRUE,  desc = TRUE),
    HR     = list(label = "Jonrones (HR)",  rate = FALSE, desc = TRUE),
    RBI    = list(label = "Producidas (RBI)", rate = FALSE, desc = TRUE),
    H      = list(label = "Hits (H)",       rate = FALSE, desc = TRUE),
    SB     = list(label = "Bases robadas (SB)", rate = FALSE, desc = TRUE),
    mWAR   = list(label = "mWAR",           rate = FALSE, desc = TRUE)
  ),
  pitching = list(
    ERA    = list(label = "Efectividad (ERA)", rate = TRUE, desc = FALSE),
    WHIP   = list(label = "WHIP",           rate = TRUE,  desc = FALSE),
    FIP    = list(label = "FIP",            rate = TRUE,  desc = FALSE),
    `K%`   = list(label = "Ponches (K%)",   rate = TRUE,  desc = TRUE),
    W      = list(label = "Ganados (W)",    rate = FALSE, desc = TRUE),
    SV     = list(label = "Salvamentos (SV)", rate = FALSE, desc = TRUE),
    K      = list(label = "Ponches (K)",    rate = FALSE, desc = TRUE),
    Outs   = list(label = "Innings (IP)",   rate = FALSE, desc = TRUE),
    mWAR   = list(label = "mWAR",           rate = FALSE, desc = TRUE)
  )
)

# Top `n` (ties included) of one category. One row per player-team (D1).
# The stat name only ever comes from LEADER_STATS, never from user input.
# Rate categories always need a sample: "all" is raised to the low minimum
# (otherwise one-inning pitchers tie at 0.00 ERA). Values that are NULL or
# not finite (Gold has NaN mWAR for some rows) never rank. Ties at the cut
# are all returned; the page decides how many to show.
get_leaders <- function(kind = c("hitting", "pitching"), stat, season, team_id = NULL,
                        min_level = "qual", position = NULL, n = 10) {
  kind <- match.arg(kind)
  if (identical(min_level, "all")) min_level <- "low"
  spec <- LEADER_STATS[[kind]][[stat]]
  if (is.null(spec)) stop("Unknown leader category: ", stat)
  tbl <- paste0("player_", kind)
  w <- build_where(c(
    list(
      list(clause = "p.Year = ?",    value = as.character(season)),
      list(clause = "t.team_id = ?", value = if (is_active_filter(team_id)) as.integer(team_id)),
      list(clause = "p.POS = ?",     value = if (kind == "hitting") position),
      list(clause = sprintf('isfinite(p."%s") AND p.PlayerId NOT IN (SELECT team_id FROM gold.dim_team) AND ?', stat),
           value = TRUE)
    ),
    if (spec$rate) Filter(Negate(is.null), list(min_level_clause(tbl, min_level)))
  ))
  dir <- if (spec$desc) "DESC" else "ASC"
  sql <- sprintf('
    SELECT * FROM (
      SELECT rank() OVER (ORDER BY p."%1$s" %2$s) AS rank,
             p.PlayerId AS player_id, p.Name, p.Team, t.team_id, p."%1$s" AS value
      FROM gold.%3$s p
      LEFT JOIN gold.dim_team t
        ON t.abbreviation = p.Team AND t.year = CAST(left(p.Year, 4) AS INTEGER)
      %4$s
    ) WHERE rank <= ? ORDER BY rank, Name', stat, dir, tbl, w$sql)
  db_get(sql, c(w$params, list(as.integer(n))))
}

# ---- Player profile ---------------------------------------------------------

get_player_bio <- function(player_id) {
  db_get("
    SELECT player_id, full_name, birth_date, birth_country_norm AS birth_country,
           height, weight, bat_side, pitch_hand, primary_position, origen,
           first_season_loaded, last_season_loaded, seasons_loaded, is_active
    FROM gold.dim_player WHERE player_id = ?", list(as.integer(player_id)))
}

# Every player in dim_player with Gold rows, for the profile search box.
get_profile_index <- function() {
  db_get("
    SELECT p.player_id, p.full_name AS name, p.primary_position AS pos,
           p.first_season_loaded AS first_year, p.last_season_loaded AS last_year
    FROM gold.dim_player p
    WHERE p.player_id IN (SELECT PlayerId FROM gold.player_hitting
                          UNION SELECT PlayerId FROM gold.player_pitching)
    ORDER BY p.full_name")
}

# Percentiles of a player-season (one team row) against the league's
# qualified players that season. Percentile = share of the pool below the
# player's value (ties count half), reversed where lower is better.
PROFILE_METRICS <- list(
  hitting  = list(high = c("AVG", "OBP", "SLG", "OPS", "wOBA", "wRC+", "ISO", "BB%", "mWAR"),
                  low  = c("K%")),
  pitching = list(high = c("K%", "K-BB%", "mWAR"),
                  low  = c("ERA", "FIP", "xFIP", "WHIP", "BB%", "HR/9"))
)

PCT_MIN_POOL <- 20

get_player_percentiles <- function(player_id, season, team, kind = c("hitting", "pitching")) {
  kind <- match.arg(kind)
  m <- PROFILE_METRICS[[kind]]
  cols <- c(m$high, m$low)
  tbl <- paste0("player_", kind)
  sel <- paste(sprintf('"%s"', cols), collapse = ", ")
  me <- db_get(sprintf('SELECT %s FROM gold.%s WHERE PlayerId = ? AND Year = ? AND Team = ?', sel, tbl),
               list(as.integer(player_id), as.character(season), as.character(team)))
  pool_basis <- "qual"
  pool <- db_get(sprintf("SELECT %s FROM gold.%s WHERE Year = ? AND Qualified = 'YES'", sel, tbl),
                 list(as.character(season)))
  if (nrow(pool) < PCT_MIN_POOL) {
    pool_basis <- "mid"
    pool <- db_get(sprintf("SELECT %s FROM gold.%s p WHERE Year = ? AND %s", sel, tbl,
                           min_level_clause(tbl, "mid")$clause),
                   list(as.character(season), min_level_clause(tbl, "mid")$value))
  }
  if (!nrow(me)) return(data.frame(metric = character(), value = numeric(), percentile = numeric(),
                                   pool = integer(), basis = character()))
  out <- lapply(cols, function(cn) {
    v <- me[[cn]][1]; x <- pool[[cn]]; x <- x[!is.na(x)]
    pct <- if (is.na(v) || !length(x)) NA_real_ else (sum(x < v) + 0.5 * sum(x == v)) / length(x)
    if (cn %in% m$low && !is.na(pct)) pct <- 1 - pct
    data.frame(metric = cn, value = v, percentile = round(100 * pct), pool = length(x),
               basis = pool_basis)
  })
  do.call(rbind, out)
}

# Running season line game by game (for the trend chart). Gold accumulates
# over the whole season, across every team the player played for.
get_player_trend <- function(player_id, season, kind = c("hitting", "pitching")) {
  kind <- match.arg(kind)
  sql <- if (kind == "hitting") "
      SELECT game_date, team_id, cum_g, cum_pa, cum_avg, cum_obp, cum_slg, cum_ops
      FROM gold.hitting_game_cumulative
      WHERE player_id = ? AND season_key = ?
      ORDER BY game_date, cum_g" else "
      SELECT game_date, team_id, cum_g, cum_outs, cum_era, cum_whip
      FROM gold.pitching_game_cumulative
      WHERE player_id = ? AND season_key = ?
      ORDER BY game_date, cum_g"
  db_get(sql, list(as.integer(player_id), as.character(season)))
}

# ---- Static assets -------------------------------------------------------

# Logos of the current league's teams. Teams without one (defunct
# franchises) are absent, so a left join leaves their logo NA.
get_logos <- function() {
  path <- lmb_path(TEAM_LOGOS_FILE)
  empty <- data.frame(team_id = integer(), logo = character())
  if (!file.exists(path)) return(empty)
  l <- utils::read.csv(path, stringsAsFactors = FALSE)
  l <- l[l$league == league_info()$code, , drop = FALSE]
  if (!nrow(l)) return(empty)
  data.frame(team_id = as.integer(l$team_id),
             logo = lmb_path(l$logo))   # image files live under the app root
}

# Team colors (static asset keyed by abbreviation) resolved to team_id. An
# abbreviation maps to the franchise that used it most recently, so a renamed
# code (SLT -> SLW) still finds its team.
get_team_colors <- function() {
  if (!league_info()$legacy) return(data.frame(team_id = integer(), color = character()))
  cols <- c(readRDS(legacy_path("colors_nte")), readRDS(legacy_path("colors_sur")))
  ids <- db_get("
    SELECT abbreviation, team_id FROM gold.dim_team
    QUALIFY row_number() OVER (PARTITION BY abbreviation ORDER BY year DESC) = 1")
  out <- data.frame(team_id = ids$team_id[match(names(cols), ids$abbreviation)],
                    color = unname(cols))
  out[!is.na(out$team_id) & !duplicated(out$team_id), ]
}

# Most recent season with games.
get_current_season <- function() get_seasons("games")[1]

# division_id of the zone whose name contains `zone` ("Norte"/"Sur").
get_zone_division <- function(season, zone) {
  d <- get_divisions(season)
  d$division_id[grepl(zone, d$division_name, fixed = TRUE)][1]
}

# ---- Assistant -------------------------------------------------------------

# Every name/abbreviation each franchise used, with its years. Abbreviations
# are reused across franchises (TIJ, LAR, VER), so the assistant filters by
# team_id and uses this to resolve what the user typed.
# ---- ETL stats glossary --------------------------------------------------

# Glossary written by lmb_etl_v4 (what each Gold column means and how v4
# computes it). Optional: the assistant falls back to the short app glossary.
STATS_GLOSSARY_FILE <- "data/static/glosario_stats.md"

# Parses the glossary once per process into
# - stats: one row per table row (section, subsection, stat, que_es, calculo,
#   and `keys`, the backticked column names of the row, for exact lookup);
# - conventions / notes / qualified: prose blocks the assistant needs always.
get_stats_glossary <- function(path = lmb_path(STATS_GLOSSARY_FILE)) {
  cache <- missing(path)                                      # only the app's own file is cached
  if (cache && !is.null(.lmb_db$stats_glossary)) return(.lmb_db$stats_glossary)
  if (!file.exists(path)) return(NULL)
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  cells <- function(x) {
    x <- gsub("\\|", "\u00a6", x, fixed = TRUE)           # escaped pipes (\|) inside cells
    x <- trimws(strsplit(sub("^\\|", "", sub("\\|\\s*$", "", x)), "|", fixed = TRUE)[[1]])
    gsub("\u00a6", "|", x, fixed = TRUE)
  }
  rows <- list(); section <- subsection <- ""; header <- NULL
  for (ln in lines) {
    if (startsWith(ln, "## ")) { section <- sub("^## ", "", ln); subsection <- ""; header <- NULL; next }
    if (startsWith(ln, "### ")) { subsection <- sub("^### ", "", ln); header <- NULL; next }
    if (!startsWith(ln, "|")) { header <- NULL; next }
    if (grepl("^\\|[-|: ]+\\|\\s*$", ln)) next            # separator row
    x <- cells(ln)
    if (is.null(header)) { header <- x; next }
    if (!header[1] %in% c("Stat", "Constante") || !nzchar(x[1])) next
    two <- length(header) == 2                                # "Stat | Cálculo" tables
    rows[[length(rows) + 1]] <- data.frame(
      section = section, subsection = subsection, stat = x[1],
      que_es = if (two) subsection else x[2],
      calculo = if (two) x[2] else (if (length(x) >= 3) x[3] else ""),
      stringsAsFactors = FALSE)
  }
  stats <- do.call(rbind, rows)
  stats$keys <- lapply(regmatches(stats$stat, gregexpr("`[^`]+`", stats$stat)),
                       function(k) gsub("`", "", k))

  block <- function(from, to) {                               # lines after `from` up to `to`
    i <- grep(from, lines)[1]
    if (is.na(i)) return("")
    j <- grep(to, lines[-(1:i)])[1]
    j <- if (is.na(j)) length(lines) else i + j - 1
    trimws(paste(lines[(i + 1):j], collapse = "\n"))
  }
  qualified <- grep("^`Qualified = ", lines, value = TRUE)
  names(qualified) <- vapply(grep("^`Qualified = ", lines), function(i) {
    tail(grep("^## ", lines[1:i], value = TRUE), 1)
  }, character(1))

  g <- list(
    stats = stats,
    conventions = block("^Convenciones generales", "^---"),
    notes = block("^## 6\\.", "^## 7\\."),
    qualified = qualified
  )
  if (cache) .lmb_db$stats_glossary <- g
  g
}

# Glossary rows for one stat: exact column name first (`K%` -> bateo and
# pitcheo), otherwise an accent-insensitive search in names and definitions.
find_stat_definition <- function(term, glossary = get_stats_glossary()) {
  if (is.null(glossary)) return(NULL)
  st <- glossary$stats
  term <- trimws(gsub("`", "", term %||% ""))
  if (!nzchar(term)) return(st[0, ])
  exact <- vapply(st$keys, function(k) tolower(term) %in% tolower(k), logical(1))
  if (any(exact)) return(st[exact, ])
  q <- normalize_text(term)
  st[grepl(q, normalize_text(st$stat), fixed = TRUE) | grepl(q, normalize_text(st$que_es), fixed = TRUE), ]
}

get_team_catalog <- function() {
  db_get("
    SELECT team_id, full_name, abbreviation,
           min(year) AS first_year, max(year) AS last_year
    FROM gold.dim_team
    GROUP BY team_id, full_name, abbreviation
    ORDER BY team_id, first_year")
}

# Tables exposed to the chat assistant. Game logs are limited to the most
# recent season to keep the prompt context small (as in v3).
get_chatbot_datasets <- function() {
  league <- current_league()
  if (!is.null(.lmb_db$chat[[league]])) return(.lmb_db$chat[[league]])   # once per process
  cur <- get_seasons("games")[1]
  .lmb_db$chat[[league]] <- list(
    hitting       = get_player_hitting(),
    pitching      = get_player_pitching(),
    fielding      = get_player_fielding(),
    team_hitting  = get_team_hitting(),
    team_pitching = get_team_pitching(),
    team_fielding = get_team_fielding(),
    rosters       = get_rosters(),
    trans         = get_transactions(),
    game_logs     = get_game_logs(cur),
    teams         = get_team_catalog()
  )
  .lmb_db$chat[[league]]
}
