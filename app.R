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
library(plotly)
library(ggimage)

options(
  shiny.sanitize.errors = TRUE,
  shiny.suppressDuplicateIDs = TRUE
)

# ---- Data access (Gold snapshots in data/, read-only, one per league) ----
source("R/data_access.R")
league_problems <- lapply(stats::setNames(nm = names(LEAGUES)), validate_gold)
gold_problems <- league_problems[[DEFAULT_LEAGUE]]   # the app needs the LMB snapshot
for (lg in setdiff(names(LEAGUES), DEFAULT_LEAGUE)) {
  if (length(league_problems[[lg]])) {
    message("Liga ", LEAGUES[[lg]]$code, " no disponible: ", paste(league_problems[[lg]], collapse = " "))
  }
}
set_available_leagues(names(Filter(function(p) !length(p), league_problems)))
onStop(db_close)

# ---- Source Helpers & Modules ----
source("R/helpers/theme.R")          # primero: paleta, tema y componentes UI
source("R/helpers/format.R")
source("R/helpers/glossary.R")        # header tooltips
source("R/helpers/tables.R")          # lmb_table(): every table in the app
source("R/helpers/views.R")           # column views and CSV export
source("R/helpers/inputs.R")          # accent-insensitive player search box
source("R/helpers/url_state.R")       # shareable URL
source("R/helpers/plotting.R")
source("R/modules/mod_team_filters.R")
source("R/modules/mod_player_filters.R")
source("R/modules/ui_player_stats.R")
source("R/modules/server_player_stats.R")
source("R/modules/module_leaders.R")
source("R/modules/module_profile.R")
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
options(reactable.theme = lmb_reactable_theme(), reactable.language = lmb_reactable_lang())

# ---- Inicio: cifras rápidas de la liga (con respaldo si algo falta) ----
home_stats <- function() {
  tryCatch({
    hs <- get_home_stats()
    list(years = hs$years, players = hs$players, first = utils::tail(get_seasons("player"), 1))
  }, error = function(e) list(years = "-", players = "-", first = NA))
}

# Same ids in every league (the server wires them all); the text follows
# what the league has (no zones nor rosters in the LMP).
home_tiles <- function(info = league_info()) list(
  list(id = "players",  icon = "user",           title = "Jugadores",
       sub = "Bateo, pitcheo y fildeo por temporada"),
  list(id = "teams",    icon = "people-group",   title = "Equipos",
       sub = if (info$legacy) "Estadísticas, rosters y transacciones" else "Estadísticas y jugadores utilizados"),
  list(id = "compare",  icon = "code-compare",   title = "Comparar",
       sub = "Jugador vs jugador y equipos bateo/pitcheo"),
  list(id = "standings", icon = "trophy",        title = "Posiciones",
       sub = if (info$divisions) "Zonas, liga, cabeza a cabeza y evolución" else "Liga, cabeza a cabeza y evolución"),
  list(id = "gamelogs", icon = "list-ul",        title = "Game Logs",
       sub = "Resultados juego por juego"),
  list(id = "assistant", icon = "robot",         title = "Asistente",
       sub = "Pregunta en lenguaje natural"),
  list(id = "reports", icon = "file-arrow-down", title = "Reportes",
       sub = "Genera y descarga reportes")
)

home_ui <- function(info = league_info()) {
  hs <- home_stats()
  tagList(
  div(
    class = "lmb-hero",
    div(
      class = "lmb-hero-text",
      h1("PeloDatero Stats"),
      p(sprintf("Estadísticas, posiciones y análisis de la %s en un solo lugar.", info$name)),
      if (!is.na(hs$first)) p(sprintf("Datos desde %s%s.", season_label(hs$first),
                                      if (info$code == "LMP") ", solo temporada regular" else ""))
    ),
    tags$img(class = "lmb-hero-logo", src = info$logo, alt = info$name)
  ),
  bslib::layout_column_wrap(
    width = "180px", fill = FALSE,
    lmb_kpi("Temporadas",       hs$years,  "calendar"),
    lmb_kpi("Jugadores",        hs$players, "user")
  ),
  div(
    class = "lmb-tiles",
    lapply(home_tiles(info), function(t) {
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
}

# ---- League switch: a plain link, so the whole session reloads with the
# other snapshot (?liga=lmp). Hidden when only one league is available.
league_switch <- function(league = current_league()) {
  leagues <- available_leagues()
  if (length(leagues) < 2) return(NULL)
  bslib::nav_item(
    tags$div(
      class = "lmb-league-switch", role = "group", `aria-label` = "Liga",
      lapply(leagues, function(lg) {
        tags$a(href = paste0("?liga=", lg), class = if (lg == league) "active",
               `aria-current` = if (lg == league) "page",
               title = LEAGUES[[lg]]$name,
               tags$img(src = LEAGUES[[lg]]$logo, alt = ""), LEAGUES[[lg]]$code)
      })
    )
  )
}

# ---- Footer: snapshot the app is reading ----
lmb_footer <- function() {
  info <- tryCatch(snapshot_info(), error = function(e) NULL)
  tags$footer(
    class = "lmb-footer",
    if (!is.null(info)) tagList(
      span(icon("database"), " Datos al ", tags$b(format(info$data_through, "%d/%m/%Y"))),
      span(" · modelo ", info$model_version),
      span(" · calculado ", format(info$calculated_at, "%d/%m/%Y %H:%M"))
    ),
    tags$button(
      type = "button", class = "btn btn-link btn-sm lmb-copy-link",
      onclick = "navigator.clipboard.writeText(window.location.href).then(() => { this.textContent = 'Enlace copiado'; setTimeout(() => this.textContent = 'Copiar enlace a esta vista', 2000); });",
      "Copiar enlace a esta vista"
    )
  )
}

# ---- App UI ----
# Built per request for the league in the URL (?liga=lmp); module UIs read
# league_info() while it is built.
app_ui <- function(info = league_info()) bslib::page_navbar(
  id           = "tabs",
  title        = tags$span(
    tags$img(class = "lmb-brand-mark", src = "img/pelodatero_mark.png", alt = ""),
    "PeloDatero Stats"
  ),
  window_title = "PeloDatero Stats",
  footer       = lmb_footer(),
  theme        = lmb_theme(),
  fillable     = FALSE,
  lang         = "es",
  header       = tags$head(
    lmb_css_vars(),
    shiny::useBusyIndicators(spinners = TRUE, pulse = TRUE),
    tags$link(rel = "stylesheet", href = paste0("lmb.css?v=", as.integer(Sys.time()))),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", type = "image/png", href = "img/favicon.png"),
    tags$link(rel = "apple-touch-icon", href = "img/pelodatero_mark.png")
  ),

  # ---- Inicio ----
  bslib::nav_panel(
    title = tagList(icon("house"), "Inicio"), value = "home",
    home_ui(info)
  ),

  # ---- Jugadores ----
  bslib::nav_panel(
    title = tagList(icon("user"), "Jugadores"), value = "players",
    lmb_page_header("Jugadores", "Estadísticas, líderes y perfil de cada jugador"),
    conditionalPanel("input.player_sub != 'profile'", playerFiltersUI("player_filters")),
    bslib::navset_pill(
      id = "player_sub",
      bslib::nav_panel("Estadísticas", value = "stats", ui_player_stats("ui_player_stats_1")),
      bslib::nav_panel("Líderes", value = "leaders", ui_leaders("leaders")),
      bslib::nav_panel("Perfil", value = "profile", ui_profile("profile"))
    )
  ),

  # ---- Equipos ----
  bslib::nav_panel(
    title = tagList(icon("people-group"), "Equipos"), value = "teams",
    lmb_page_header("Equipos", if (info$legacy) "Estadísticas, rosters y movimientos"
                              else "Estadísticas y jugadores utilizados"),
    teamFiltersUI("team_filters", season_condition = "input.team_sub == 'stats' || input.team_sub == 'used'"),
    # Rosters and transactions come from LMB-only v3 files
    do.call(bslib::navset_pill, Filter(Negate(is.null), list(
      id = "team_sub",
      bslib::nav_panel("Estadísticas", value = "stats", ui_team_stats("ui_team_stats_1")),
      if (info$legacy) bslib::nav_panel("Rosters", value = "rosters", ui_rosters("ui_rosters_1")),
      bslib::nav_panel("Jugadores utilizados", value = "used", ui_players_used("ui_players_used_1")),
      if (info$legacy) bslib::nav_panel("Transacciones", value = "trans", ui_transactions("ui_transactions_1"))
    )))
  ),

  # ---- Comparar ----
  bslib::nav_panel(
    title = tagList(icon("code-compare"), "Comparar"), value = "compare",
    lmb_page_header("Comparar", "De dos a cuatro jugadores, o equipos según bateo y pitcheo"),
    bslib::navset_pill(
      id = "compare_sub",
      bslib::nav_panel("Jugadores", value = "players", playerComparisonUI("comparison")),
      bslib::nav_panel("Equipos: bateo vs pitcheo", value = "teams", teamComparisonUI("team_comp"))
    )
  ),

  # ---- Posiciones ----
  bslib::nav_panel(
    title = tagList(icon("trophy"), "Posiciones"), value = "standings",
    lmb_page_header("Posiciones", if (info$divisions) "Tabla por zona, liga y cabeza a cabeza"
                                  else "Tabla de la liga y cabeza a cabeza"),
    # A league without divisions (LMP) has no zone page
    do.call(bslib::navset_pill, Filter(Negate(is.null), list(
      id = "standings_sub",
      if (info$divisions) bslib::nav_panel("Zonas", value = "zones", ui_zone_std("ui_zone_std_1")),
      bslib::nav_panel("Liga", value = "league", ui_lg_std("ui_lg_std_1")),
      bslib::nav_panel("Cabeza a cabeza", value = "h2h", ui_h2h("ui_h2h_1")),
      bslib::nav_panel("Evolución", value = "evolution", ui_std_evol("ui_std_evol_1"))
    )))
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
    lmb_page_header(paste("Asistente", info$code), "Consulta los datos en lenguaje natural"),
    chatbotUI("chatmod")
  ),

  bslib::nav_spacer(),
  league_switch()
)

ui <- function(req) with_league(league_from_query(req$QUERY_STRING), app_ui())


# ---- App Server ----
server <- function(input, output, session) {

  # Liga de la sesión: la de la URL (?liga=lmp). Todas las lecturas de datos
  # de esta sesión usan su snapshot (current_league() en data_access.R).
  # (session$request is the websocket's request, without the page's query.)
  session$userData$league <- league_from_query(isolate(session$clientData$url_search))

  # Accesos rápidos de la pantalla de inicio
  lapply(home_tiles(), function(t) {
    observeEvent(input[[paste0("go_", t$id)]], {
      bslib::nav_select("tabs", t$id)
    })
  })

  # Filtros: un solo estado por sesión, compartido entre páginas
  state          <- new_filter_state()
  filters_player <- playerFiltersServer("player_filters", state)
  filters        <- teamFiltersServer("team_filters", state)

  # Jugadores: estadísticas, líderes y perfil
  server_player_stats("ui_player_stats_1", filters_player)
  profile_request <- reactiveVal(NULL)
  leader_pick <- server_leaders("leaders", filters_player)
  observeEvent(leader_pick(), {
    profile_request(leader_pick())
    bslib::nav_select("player_sub", "profile")
  })
  profile <- server_profile("profile", request = profile_request)

  # URL compartible (pestaña, filtros y jugador del perfil)
  url_state_server(input, session, state, profile_request, profile)

  # Equipos
  server_team_stats("ui_team_stats_1", filters)
  if (league_info()$legacy) server_rosters("ui_rosters_1", filters)
  server_players_used("ui_players_used_1", filters)
  if (league_info()$legacy) server_transactions("ui_transactions_1", filters)

  # Comparar
  playerComparisonServer("comparison")
  teamComparisonServer("team_comp")

  # Game logs
  server_game_logs("ui_game_logs_1")

  # Posiciones
  if (league_info()$divisions) server_std("ui_zone_std_1", scope = "division")
  server_h2h("ui_h2h_1")
  server_std("ui_lg_std_1", scope = "league")
  server_std_evol("ui_std_evol_1")

  # Más
  server_game_pace("ui_game_pace_1")
  server_att("ui_att_1")
  server_guts("ui_guts_1")
  server_reports("ui_reports_1")

  # Asistente
  chatbotServer(id = "chatmod", datasets = get_chatbot_datasets())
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
