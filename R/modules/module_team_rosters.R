# R/modules/module_team_rosters.R
# Rosters: current roster from the v3 file (decision D8, Gold has no roster)
# plus "Jugadores utilizados", built from Gold.

ui_rosters <- function(id) {
  ns <- NS(id)
  lmb_card(
    NULL,
    p(class = "lmb-note",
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
      df <- data()
      groups <- c(Pitchers = "Pitchers", Catchers = "Receptores", Infield = "Cuadro",
                  Outfield = "Jardineros")
      known <- df$position_group %in% names(groups)
      df$position_group[known] <- unname(groups[df$position_group[known]])
      lmb_table(
        df,
        sticky = "Name", hidden = "team_id", searchable = TRUE, page_size = 50,
        group_by = "position_group",
        labels = c(position_group = "Grupo"),
        columns = list(Team = list(minWidth = 190))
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
      lmb_table(
        data(),
        sticky = "full_name", hidden = c("player_id", "team_id"), searchable = TRUE,
        labels = c(full_name = "Jugador", team = "Equipo", primary_position = "Posición",
                   bat_side = "Batea", pitch_hand = "Lanza", age_jun30 = "Edad (30 jun)",
                   birth_date = "Nacimiento", birth_country_norm = "País", origen = "Origen"),
        columns = list(full_name = list(minWidth = 180), team = list(minWidth = 190))
      )
    })
  })
}
