# Pace of play (decision D5): the per-game metrics Gold publishes in
# venue_pace_season, plus the same metrics for the whole league.

ui_game_pace <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_column_wrap(
      width = "170px", fill = FALSE,
      lmb_kpi("Juegos",                  textOutput(ns("games")),      "calendar"),
      lmb_kpi("Duración promedio",       textOutput(ns("time_game")),  "hourglass-half"),
      lmb_kpi("Carreras por juego",      textOutput(ns("runs_game")),  "bullseye"),
      lmb_kpi("Pitcheos por juego",      textOutput(ns("pitches")),    "baseball"),
      lmb_kpi("Segundos por pitcheo",    textOutput(ns("time_pitch")), "stopwatch")
    ),
    div(style = "height: 0.7rem;"),
    lmb_card("Ritmo por estadio", DTOutput(ns("game_pace_table")))
  )
}

minutes_to_hm <- function(m) {
  m <- round(m)
  ifelse(is.na(m), NA_character_, sprintf("%d:%02d", m %/% 60, m %% 60))
}

server_game_pace <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    venues <- reactive(get_venue_pace(season)) |> bindCache(snapshot_key(), season)
    league <- reactive(get_league_pace(season)) |> bindCache(snapshot_key(), season)

    output$game_pace_table <- renderDT({
      v <- venues()
      lmb_dt(
        data.frame(
          Estadio                = ifelse(is.na(v$venue_name), "—", v$venue_name),
          Equipo                 = ifelse(is.na(v$teams), "—", v$teams),
          Juegos                 = v$games,
          `Duración (h:mm)`      = minutes_to_hm(v$avg_minutes),
          `Carreras por juego`   = round(v$runs_per_game, 1),
          `Pitcheos por juego`   = round(v$pitches_per_game, 1),
          `Segundos por pitcheo` = round(v$sec_per_pitch, 1),
          check.names = FALSE
        ),
        page_length = 25,
        scroll_x = FALSE,
        column_defs = list(
          list(targets = 0, width = "200px"),
          list(targets = 1, width = "200px"),
          list(targets = "_all", className = "dt-left")
        )
      )
    })

    output$games      <- renderText({ league()$games })
    output$time_game  <- renderText({ minutes_to_hm(league()$avg_minutes) })
    output$runs_game  <- renderText({ round(league()$runs_per_game, 1) })
    output$pitches    <- renderText({ round(league()$pitches_per_game, 1) })
    output$time_pitch <- renderText({ round(league()$sec_per_pitch, 1) })
  })
}
