# ======================================================
# Filtros de equipos (barra compacta)
# ======================================================
team_hitting <- readRDS("data/cache/team_hitting.rds")
team_seasons       <- sort(unique(team_hitting$Season))
team_current_teams <- sort(unique(team_hitting$Team[team_hitting$Season == max(team_seasons)]))

# season_condition: expresión JS opcional (p. ej. "input.team_sub == 'stats'")
# para mostrar el selector de temporada solo en las pestañas donde aplica.
teamFiltersUI <- function(id, season_condition = NULL) {
  ns <- NS(id)

  season_input <- selectInput(ns("season"), "Temporada",
                              choices = c("All", team_seasons),
                              selected = max(team_seasons))

  lmb_toolbar(
    if (is.null(season_condition)) {
      lmb_field(season_input)
    } else {
      conditionalPanel(condition = season_condition, lmb_field(season_input))
    },
    lmb_field(selectInput(ns("team"), "Equipo",
                          choices = c("All", team_current_teams),
                          selected = "All"))
  )
}

teamFiltersServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    observeEvent(input$season, {
      teams_for_season <- if (input$season == "All") {
        sort(unique(team_hitting$Team))
      } else {
        sort(unique(team_hitting$Team[team_hitting$Season == input$season]))
      }
      updateSelectInput(session, "team",
                        choices = c("All", teams_for_season), selected = "All")
    })

    list(
      season = reactive(input$season),
      team   = reactive(input$team)
    )
  })
}
