# ======================================================
# LMB Analytics - Main Entrypoint (interfaz compacta)
# Requiere: bslib (>= 0.7) además de los paquetes de siempre
# ======================================================

# ---- Load Required Packages ----
library(shiny)
library(bslib)
library(dplyr)
library(reactable)
library(ggplot2)
library(data.table)
library(DT)
library(gt)
library(plotly)
library(shinyWidgets)
library(shinyjs)
library(ggimage)

options(
  shiny.sanitize.errors = TRUE,
  shiny.suppressDuplicateIDs = TRUE
)

# ---- Data access (single source: data/lmb_gold.duckdb, read-only) ----
source("R/data_access.R")
gold_problems <- validate_gold()
onStop(db_close)

# ---- Legacy data (v3 .rds) - removed module by module during migration ----
team_hitting <- readRDS("data/cache/team_hitting.rds")
team_pitching <- readRDS("data/cache/team_pitching.rds")
team_fielding <- readRDS("data/cache/team_fielding.rds")
hitting <- readRDS("data/cache/hitting.rds")
pitching <- readRDS("data/cache/pitching.rds")
fielding <- readRDS("data/cache/fielding.rds")
hitting_cp <- readRDS("data/cache/hitting_cp.rds")
pitching_cp <- readRDS("data/cache/pitching_cp.rds")
rosters <- readRDS("data/cache/rosters.rds")
trans <- readRDS("data/cache/trans.rds")
game_logs <- readRDS("data/cache/game_logs.rds")
sur_matrix <- readRDS("data/cache/hth_sur_matrix.rds")
nte_matrix <- readRDS("data/cache/hth_nte_matrix.rds")
sur_std <- readRDS("data/cache/stan_sur.rds")
nte_std <- readRDS("data/cache/stan_nte.rds")
lmb_std <- readRDS("data/cache/stan_lmb.rds")
lmb_att <- readRDS("data/cache/lmb_att_24.rds")
lmb_pace <- readRDS("data/cache/lmb_pace_24.rds")
lmb_pace_venue <- readRDS("data/cache/lmb_pace_venue_24.rds")
guts <- readRDS("data/cache/woba_fipc.rds")
pf <- readRDS("data/cache/park_factors.rds")
nte_leader_long <- readRDS("data/cache/nte_leader_long.rds")
team_colors_nte <- readRDS("data/cache/team_colors_nte.rds")
sur_leader_long <- readRDS("data/cache/sur_leader_long.rds")
team_colors_sur <- readRDS("data/cache/team_colors_sur.rds")
teams_ref <- readRDS("data/cache/teams_ref.rds")
logos <- readRDS("data/cache/logos.rds")
hitting_cp_cum <- readRDS("data/cache/hitting_cp_cum.rds")
pitching_cp_cum <- readRDS("data/cache/pitching_cp_cum.rds")

# ---- Source Helpers & Modules ----
source("R/helpers/theme.R")          # primero: paleta, tema y componentes UI
source("R/helpers/data_cleaning.R")
source("R/helpers/plotting.R")
source("R/helpers/utils.R")
source("R/modules/mod_team_filters.R")
source("R/modules/mod_player_filters.R")
source("R/modules/ui_player_stats.R")
source("R/modules/server_player_stats.R")
source("R/modules/ui_team_stats.R")
source("R/modules/server_team_stats.R")
source("R/modules/ui_player_comparison.R")
source("R/modules/server_player_comparison.R")
source("R/modules/module_team_transactions.R")
source("R/modules/module_team_rosters.R")
source("R/modules/module_game_logs.R")
source("R/modules/module_standings.R")
source("R/modules/module_pace_venue.R")
source("R/modules/module_att.R")
source("R/modules/module_guts.R")
source("R/modules/module_reports.R")
source("R/modules/mod_chatbot.R")
source("R/modules/mod_team_comparison.R")

# Todas las tablas reactable heredan el estilo de la app
options(reactable.theme = lmb_reactable_theme())

# ---- Inicio: cifras rápidas (con respaldo si algo falta) ----
home_stats <- tryCatch({
  tot_years  <- dplyr::n_distinct(hitting$Year)
  cur_year   <- max(hitting$Year, na.rm = TRUE)
  cur_season <- max(team_hitting$Season, na.rm = TRUE)
  list(
    season  = cur_year,
    years = tot_years,
    players = dplyr::n_distinct(hitting$PlayerId),
    teams   = dplyr::n_distinct(team_hitting$Team[team_hitting$Season == cur_season])
  )
}, error = function(e) list(season = "-", players = "-", teams = "-"))

home_tiles <- list(
  list(id = "players",  icon = "user",           title = "Jugadores",
       sub = "Bateo, pitcheo y fildeo por temporada"),
  list(id = "teams",    icon = "people-group",   title = "Equipos",
       sub = "Estadísticas, rosters y transacciones"),
  list(id = "compare",  icon = "code-compare",   title = "Comparar",
       sub = "Jugador vs jugador y equipos bateo/pitcheo"),
  list(id = "standings", icon = "trophy",        title = "Posiciones",
       sub = "Zonas, liga, cabeza a cabeza y evolución"),
  list(id = "gamelogs", icon = "list-ul",        title = "Game Logs",
       sub = "Resultados juego por juego"),
  list(id = "assistant", icon = "robot",         title = "Asistente",
       sub = "Pregunta en lenguaje natural"),
  list(id = "reports", icon = "file-arrow-down", title = "Reportes",
       sub = "Genera y descarga reportes")
)

home_ui <- tagList(
  div(
    class = "lmb-hero",
    h1("LMB Analytics"),
    p("Estadísticas, posiciones y análisis de la Liga Mexicana de Béisbol en un solo lugar."),
    p("Datos desde 2005.")
  ),
  bslib::layout_column_wrap(
    width = "180px", fill = FALSE,
    lmb_kpi("Temporadas",       home_stats$years,  "calendar"),
    lmb_kpi("Jugadores",        home_stats$players, "user")
  ),
  div(
    class = "lmb-tiles",
    lapply(home_tiles, function(t) {
      actionLink(
        paste0("go_", t$id),
        class = "lmb-tile",
        label = tagList(
          div(class = "t-ico", icon(t$icon)),
          div(class = "t-title", t$title),
          div(class = "t-sub", t$sub)
        )
      )
    })
  )
)

# ---- App UI ----
ui <- bslib::page_navbar(
  id           = "tabs",
  title        = tags$span(
    tags$span(class = "lmb-brand-mark", icon("baseball")),
    "LMB Analytics"
  ),
  window_title = "LMB Analytics",
  theme        = lmb_theme(),
  fillable     = FALSE,
  lang         = "es",
  header       = tags$head(
    tags$link(rel = "stylesheet", href = paste0("lmb.css?v=", as.integer(Sys.time()))),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),

  # ---- Inicio ----
  bslib::nav_panel(
    title = tagList(icon("house"), "Inicio"), value = "home",
    home_ui
  ),

  # ---- Jugadores ----
  bslib::nav_panel(
    title = tagList(icon("user"), "Jugadores"), value = "players",
    lmb_page_header("Jugadores", "Estadísticas individuales por temporada"),
    playerFiltersUI("player_filters"),
    ui_player_stats("ui_player_stats_1")
  ),

  # ---- Equipos ----
  bslib::nav_panel(
    title = tagList(icon("people-group"), "Equipos"), value = "teams",
    lmb_page_header("Equipos", "Estadísticas, rosters y movimientos"),
    teamFiltersUI("team_filters", season_condition = "input.team_sub == 'stats'"),
    bslib::navset_pill(
      id = "team_sub",
      bslib::nav_panel("Estadísticas", value = "stats", ui_team_stats("ui_team_stats_1")),
      bslib::nav_panel("Rosters", value = "rosters", ui_rosters("ui_rosters_1")),
      bslib::nav_panel("Transacciones", value = "trans", ui_transactions("ui_transactions_1"))
    )
  ),

  # ---- Comparar ----
  bslib::nav_panel(
    title = tagList(icon("code-compare"), "Comparar"), value = "compare",
    lmb_page_header("Comparar", "Dos jugadores cara a cara, o equipos según bateo y pitcheo"),
    bslib::navset_pill(
      id = "compare_sub",
      bslib::nav_panel("Jugadores", playerComparisonUI("comparison")),
      bslib::nav_panel("Equipos: bateo vs pitcheo", teamComparisonUI("team_comp"))
    )
  ),

  # ---- Posiciones ----
  bslib::nav_panel(
    title = tagList(icon("trophy"), "Posiciones"), value = "standings",
    lmb_page_header("Posiciones", "Tabla por zona, liga y cabeza a cabeza"),
    bslib::navset_pill(
      id = "standings_sub",
      bslib::nav_panel("Zonas", ui_zone_std("ui_zone_std_1")),
      bslib::nav_panel("Liga", ui_lg_std("ui_lg_std_1")),
      bslib::nav_panel("Cabeza a cabeza", ui_h2h("ui_h2h_1")),
      bslib::nav_panel("Evolución", ui_std_evol("ui_std_evol_1"))
    )
  ),

  # ---- Game Logs ----
  bslib::nav_panel(
    title = tagList(icon("list-ul"), "Game Logs"), value = "gamelogs",
    lmb_page_header("Game Logs", "Resultados juego por juego"),
    ui_game_logs("ui_game_logs_1")
  ),

  # ---- Más ----
  bslib::nav_menu(
    title = "Más", icon = icon("ellipsis"),
    bslib::nav_panel(
      "Ritmo de juego", value = "pace",
      lmb_page_header("Ritmo de juego", "Velocidad y duración de los juegos"),
      ui_game_pace("ui_game_pace_1")
    ),
    bslib::nav_panel(
      "Asistencia", value = "attendance",
      lmb_page_header("Asistencia", "Entradas por equipo y estadio"),
      ui_att("ui_att_1")
    ),
    bslib::nav_panel(
      "Guts y Park Factors", value = "guts",
      lmb_page_header("Guts y Park Factors", "Constantes de la liga y factores de parque"),
      ui_guts("ui_guts_1")
    ),
    bslib::nav_panel(
      "Reportes", value = "reports",
      lmb_page_header("Reportes", "Genera tablas y gráficas a la medida"),
      ui_reports("ui_reports_1")
    )
  ),

  # ---- Asistente ----
  bslib::nav_panel(
    title = tagList(icon("robot"), "Asistente"), value = "assistant",
    lmb_page_header("Asistente LMB", "Consulta los datos en lenguaje natural"),
    chatbotUI("chatmod")
  )
)


# ---- App Server ----
server <- function(input, output, session) {

  # Accesos rápidos de la pantalla de inicio
  lapply(home_tiles, function(t) {
    observeEvent(input[[paste0("go_", t$id)]], {
      bslib::nav_select("tabs", t$id)
    })
  })

  # Filtros (ahora viven dentro de cada página)
  filters_player <- playerFiltersServer("player_filters")
  filters        <- teamFiltersServer("team_filters")

  # Jugadores
  server_player_stats("ui_player_stats_1",
                      datasets = list(
                        hit = hitting,
                        pit = pitching,
                        fie = fielding
                      ),
                      filters_player
  )

  # Equipos
  server_team_stats("ui_team_stats_1", team_hitting, team_pitching, team_fielding, filters)
  server_rosters("ui_rosters_1", rosters, filters)
  server_transactions("ui_transactions_1", trans, filters)

  # Comparar
  playerComparisonServer(
    id = "comparison",
    hit_cp = hitting_cp,
    pit_cp = pitching_cp,
    hit_cp_cum = hitting_cp_cum,
    pit_cp_cum = pitching_cp_cum
  )
  teamComparisonServer("team_comp", team_hitting, team_pitching, teams_ref, logos,
                       lmb_std, current_season = reactive(2026L))

  # Game logs
  server_game_logs("ui_game_logs_1", game_logs)

  # Posiciones
  server_std("ui_zone_std_1", datasets = list(nte = nte_std, sur = sur_std))
  server_h2h("ui_h2h_1", datasets = list(nte = nte_matrix, sur = sur_matrix))
  server_std("ui_lg_std_1", datasets = list(lmb = lmb_std))
  server_std_evol("ui_std_evol_1", datasets = list(
    nte = nte_leader_long,
    sur = sur_leader_long,
    colors_nte = team_colors_nte,
    colors_sur = team_colors_sur
  ))

  # Más
  server_game_pace("ui_game_pace_1", lmb_pace_venue, lmb_pace)
  server_att("ui_att_1", lmb_att)
  server_guts("ui_guts_1", guts, pf)
  server_reports("ui_reports_1", player_data = hitting, team_data = team_hitting)

  # Asistente
  chatbotServer(
    id = "chatmod",
    datasets = list(
      hitting = hitting,
      pitching = pitching,
      fielding = fielding,
      team_hitting = team_hitting,
      team_pitching = team_pitching,
      team_fielding = team_fielding,
      rosters = rosters,
      trans = trans,
      game_logs = game_logs
    )
  )
}

# ---- Run App ----
# If the Gold snapshot is missing or incomplete, show what is wrong instead
# of failing inside a module.
data_error_ui <- bslib::page_fillable(
  theme = lmb_theme(),
  lang  = "es",
  bslib::card(
    class = "m-4",
    bslib::card_header(tagList(icon("triangle-exclamation"), "No se pudieron cargar los datos")),
    p("La app no puede iniciar porque el archivo de datos no está completo:"),
    tags$ul(lapply(gold_problems, tags$li)),
    p(class = "text-muted", "Revisa que data/lmb_gold.duckdb sea el snapshot correcto y reinicia la app.")
  )
)

if (length(gold_problems)) {
  shinyApp(ui = data_error_ui, server = function(input, output, session) NULL)
} else {
  shinyApp(ui = ui, server = server)
}
