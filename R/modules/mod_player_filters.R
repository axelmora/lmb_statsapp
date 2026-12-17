# ======================================================
# Filtros de jugadores (barra compacta)
# Data comes from the access layer; team values are team_id.
# ======================================================

playerFiltersUI <- function(id) {
  ns <- NS(id)
  lmb_toolbar(
    lmb_field(selectInput(ns("season"), "Temporada", choices = NULL)),
    lmb_field(selectInput(ns("team_player"), "Equipo", choices = NULL)),
    lmb_field(selectInput(ns("players_qualified"), "Calificados",
                          choices = c("Todos" = "All", "Sí" = "YES", "No" = "NO"),
                          selected = "YES"))
  )
}

playerFiltersServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    seasons <- get_seasons("player")
    updateSelectInput(session, "season",
                      choices = c("Todas" = "All", seasons), selected = seasons[1])

    # Teams available for the selected season
    observeEvent(input$season, {
      season <- if (identical(input$season, "All")) NULL else input$season
      updateSelectInput(session, "team_player",
                        choices = c("Todos" = "All", team_choices(season)),
                        selected = "All")
    })

    list(
      season           = reactive(input$season),
      team_player      = reactive(input$team_player),
      qualified_filter = reactive(input$players_qualified)
    )
  })
}
