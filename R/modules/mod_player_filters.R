# ======================================================
# Filtros de jugadores (barra compacta)
# ======================================================
hitting <- readRDS("data/cache/hitting.rds")
player_seasons       <- sort(unique(hitting$Year))
player_current_teams <- sort(unique(hitting$Team[hitting$Year == max(player_seasons)]))

playerFiltersUI <- function(id) {
  ns <- NS(id)
  lmb_toolbar(
    lmb_field(selectInput(ns("season"), "Temporada",
                          choices = c("All", player_seasons),
                          selected = max(player_seasons))),
    lmb_field(selectInput(ns("team_player"), "Equipo",
                          choices = c("All", player_current_teams),
                          selected = "All")),
    lmb_field(selectInput(ns("players_qualified"), "Calificados",
                          choices = c("All", "YES", "NO"),
                          selected = "YES"))
  )
}

playerFiltersServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    # Actualiza los equipos disponibles cuando cambia la temporada
    observeEvent(input$season, {
      teams_for_season <- if (input$season == "All") {
        sort(unique(hitting$Team))
      } else {
        sort(unique(hitting$Team[hitting$Year == input$season]))
      }
      updateSelectInput(session, "team_player",
                        choices = c("All", teams_for_season), selected = "All")
    })

    list(
      season           = reactive(input$season),
      team_player      = reactive(input$team_player),
      qualified_filter = reactive(input$players_qualified)
    )
  })
}
