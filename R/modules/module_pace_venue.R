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
    div(class = "lmb-gap"),
    lmb_card("Ritmo por estadio", reactableOutput(ns("game_pace_table")))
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

    output$game_pace_table <- renderReactable({
      v <- venues()
      lmb_table(
        data.frame(
          Estadio                = ifelse(is.na(v$venue_name), "\u2014", v$venue_name),
          Ciudad                 = ifelse(is.na(v$city), "\u2014", v$city),
          Equipo                 = ifelse(is.na(v$home_team), "\u2014", v$home_team),
          Juegos                 = v$games,
          `Duración (h:mm)`      = minutes_to_hm(v$avg_minutes),
          `Carreras por juego`   = v$runs_per_game,
          `Pitcheos por juego`   = v$pitches_per_game,
          `Segundos por pitcheo` = v$sec_per_pitch,
          check.names = FALSE
        ),
        sticky = "Estadio",
        digits = c(`Carreras por juego` = 1, `Pitcheos por juego` = 1, `Segundos por pitcheo` = 1),
        default_sorted = list(Juegos = "desc"),
        columns = list(
          Estadio = list(minWidth = 200), Ciudad = list(minWidth = 130), Equipo = list(minWidth = 170),
          `Duración (h:mm)` = list(align = "right", class = "lmb-num")
        )
      )
    })

    output$games      <- renderText({ fmt_int(league()$games) })
    output$time_game  <- renderText({ minutes_to_hm(league()$avg_minutes) })
    output$runs_game  <- renderText({ round(league()$runs_per_game, 1) })
    output$pitches    <- renderText({ round(league()$pitches_per_game, 1) })
    output$time_pitch <- renderText({ round(league()$sec_per_pitch, 1) })
  })
}
