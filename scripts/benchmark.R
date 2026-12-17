# ======================================================
# Startup time, memory and query times, to compare against the v3 baseline
# in docs/migration_plan.md (section 6): source("app.R") 1.07 s, 24.8 MB of
# data in memory.
#
# Run from the repo root:  Rscript scripts/benchmark.R
# Each query runs once cold (first call after connecting) and then 5 more
# times; the median of those 5 is reported as "warm".
# ======================================================

suppressPackageStartupMessages({
  t0 <- Sys.time()
  app <- source("app.R")$value
  startup_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
})

# Data held in R memory after startup (data frames and lists, not functions)
objs <- mget(ls(globalenv()), envir = globalenv())
is_data <- vapply(objs, function(x) is.data.frame(x) || (is.list(x) && !is.function(x)), logical(1))
data_mb <- sum(vapply(objs[is_data], function(x) as.numeric(utils::object.size(x)), 1)) / 1024^2

season <- get_current_season()
div <- get_divisions(season)$division_id[1]

queries <- list(
  "Jugadores: bateo, temporada actual"      = function() get_player_hitting(season = season),
  "Jugadores: bateo, todas las temporadas"  = function() get_player_hitting(),
  "Jugadores: pitcheo, mínimo 30 IP"        = function() get_player_pitching(season = season, min_level = "mid"),
  "Jugadores: fildeo, temporada actual"     = function() get_player_fielding(season = season),
  "Equipos: bateo, temporada actual"        = function() get_team_hitting(season = season),
  "Líderes: 10 categorías de bateo"         = function() lapply(names(LEADER_STATS$hitting),
                                                              function(s) get_leaders("hitting", s, season)),
  "Perfil: percentiles"                     = function() get_player_percentiles(477399, season, "CAM", "hitting"),
  "Perfil: tendencia"                       = function() get_player_trend(477399, season, "hitting"),
  "Perfil: índice de búsqueda"              = function() get_profile_index(),
  "Comparar: carrera de un bateador"        = function() get_hitter_career(477399),
  "Posiciones: por zona"                    = function() get_standings(season, "division"),
  "Posiciones: evolución"                   = function() get_standings_evolution(season, div),
  "Game logs: temporada actual"             = function() get_game_logs(season),
  "Asistencia"                              = function() get_attendance(season),
  "Guts"                                    = function() get_guts(),
  "Park factors"                            = function() get_park_factors(season),
  "Jugadores utilizados"                    = function() get_players_used(season)
)

time_ms <- function(f) {
  t <- Sys.time(); f()
  1000 * as.numeric(difftime(Sys.time(), t, units = "secs"))
}

res <- do.call(rbind, lapply(names(queries), function(q) {
  f <- queries[[q]]
  cold <- time_ms(f)
  warm <- stats::median(vapply(1:5, function(i) time_ms(f), 1))
  rows <- NROW(f())
  data.frame(consulta = q, filas = rows, frio_ms = round(cold, 1), caliente_ms = round(warm, 1))
}))

cat(sprintf("Arranque (source(\"app.R\")): %.2f s\n", startup_s))
cat(sprintf("Datos en memoria de R tras arrancar: %.1f MB\n", data_mb))
cat(sprintf("Archivo Gold: %.1f MB\n", file.size("data/lmb_gold.duckdb") / 1024^2))
cat(sprintf("duckdb %s, DBI %s, R %s\n\n", utils::packageVersion("duckdb"),
            utils::packageVersion("DBI"), getRversion()))
print(res, row.names = FALSE)

db_close()
