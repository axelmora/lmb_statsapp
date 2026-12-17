# R/modules/module_team_rosters.R
# Rosters: current roster from the v3 file (decision D8, Gold has no roster)
# plus "Jugadores utilizados", built from Gold.

ui_rosters <- function(id) {
  ns <- NS(id)
  lmb_card(
    NULL,
    p(class = "text-muted small mb-2",
      "Fuente: roster vigente del ETL anterior (v3). El ETL nuevo aún no publica rosters."),
    reactableOutput(ns("rosters_table"))
  )
}

server_rosters <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    data <- reactive({
      req(filters$team())
      get_rosters(team_id = filters$team())
    }) |>
      bindCache(snapshot_key(), filters$team())

    output$rosters_table <- renderReactable({
      reactable(data(),
                searchable = TRUE,
                sortable = TRUE,
                groupBy = "position_group",
                highlight      = TRUE,
                striped        = TRUE,
                compact        = TRUE,
                defaultPageSize = 25,
                columns = list(
                  Number = colDef(minWidth = 70),
                  Name = colDef(minWidth = 180),
                  Team = colDef(minWidth = 190),
                  `Birth Country` = colDef(minWidth = 160),
                  team_id = colDef(show = FALSE)
                )
      )
    })
  })
}

ui_players_used <- function(id) {
  ns <- NS(id)
  lmb_card(NULL, reactableOutput(ns("players_used_table")))
}

server_players_used <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    data <- reactive({
      req(filters$season(), filters$team())
      # "All" seasons is not meaningful here: use the most recent one
      season <- if (identical(filters$season(), "All")) get_seasons("team")[1] else filters$season()
      get_players_used(season = season, team_id = filters$team())
    }) |>
      bindCache(snapshot_key(), filters$season(), filters$team())

    output$players_used_table <- renderReactable({
      df <- data()
      reactable(
        df,
        searchable = TRUE,
        sortable = TRUE,
        highlight = TRUE,
        striped = TRUE,
        compact = TRUE,
        defaultPageSize = 25,
        columns = list(
          player_id          = colDef(show = FALSE),
          team_id            = colDef(show = FALSE),
          full_name          = colDef(name = "Jugador", minWidth = 180),
          team               = colDef(name = "Equipo", minWidth = 190),
          primary_position   = colDef(name = "Posición"),
          bat_side           = colDef(name = "Batea"),
          pitch_hand         = colDef(name = "Lanza"),
          age_jun30          = colDef(name = "Edad (30 jun)"),
          birth_date         = colDef(name = "Nacimiento", format = colFormat(date = TRUE)),
          birth_country_norm = colDef(name = "País", minWidth = 140),
          origen             = colDef(name = "Origen")
        )
      )
    })
  })
}
