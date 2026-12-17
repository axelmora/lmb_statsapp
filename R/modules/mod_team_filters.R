# ======================================================
# Filtros de equipos (barra compacta)
# Data comes from the access layer; team values are team_id.
# ======================================================

# season_condition: expresión JS opcional (p. ej. "input.team_sub == 'stats'")
# para mostrar el selector de temporada solo en las pestañas donde aplica.
teamFiltersUI <- function(id, season_condition = NULL) {
  ns <- NS(id)

  season_input <- selectInput(ns("season"), "Temporada", choices = NULL)

  lmb_toolbar(
    if (is.null(season_condition)) {
      lmb_field(season_input)
    } else {
      conditionalPanel(condition = season_condition, lmb_field(season_input))
    },
    lmb_field(selectInput(ns("team"), "Equipo", choices = NULL))
  )
}

teamFiltersServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    seasons <- get_seasons("team")
    updateSelectInput(session, "season",
                      choices = c("Todas" = "All", seasons), selected = seasons[1])

    observeEvent(input$season, {
      season <- if (identical(input$season, "All")) NULL else input$season
      updateSelectInput(session, "team",
                        choices = c("Todos" = "All", team_choices(season)),
                        selected = "All")
    })

    list(
      season = reactive(input$season),
      team   = reactive(input$team)
    )
  })
}
