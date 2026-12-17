ui_game_logs <- function(id) {
  ns <- NS(id)
  lmb_card(NULL, reactableOutput(ns("game_logs_table")))
}

# Game logs: team names with their record after the game, score as
# away-home, duration as h:mm and a link to the MiLB box score
# (game_id = gamePk).
game_logs_display <- function(g) {
  minutes_hm <- function(m) ifelse(is.na(m), NA_character_, sprintf("%d:%02d", m %/% 60, m %% 60))
  data.frame(
    Date       = g$game_date,
    Away       = sprintf("%s (%d-%d)", g$away, g$away_w, g$away_l),
    Score      = sprintf("%d-%d", g$score_away, g$score_home),
    Home       = sprintf("%s (%d-%d)", g$home, g$home_w, g$home_l),
    Venue      = ifelse(is.na(g$venue_name), "\u2014", g$venue_name),
    Attendance = g$attendance,
    Start      = sub("\\.$", "", g$first_pitch),
    Duration   = minutes_hm(g$game_minutes),
    Box        = sprintf('<a href="https://www.milb.com/gameday/%s/final/box" target="_blank" rel="noopener">Box score</a>',
                         g$game_id),
    check.names = FALSE
  )
}

server_game_logs <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    logs <- reactive(game_logs_display(get_game_logs(season))) |>
      bindCache(snapshot_key(), season)

    output$game_logs_table <- renderReactable({
      lmb_table(
        logs(),
        sticky = "Date",
        page_size = 30,
        labels = c(Date = "Fecha", Away = "Visitante", Score = "Marcador", Home = "Local",
                   Venue = "Estadio", Attendance = "Asistencia", Start = "Inicio",
                   Duration = "Duración", Box = ""),
        columns = list(
          Away     = list(minWidth = 250),
          Home     = list(minWidth = 250),
          Score    = list(align = "center", class = "lmb-num", minWidth = 80),
          Venue    = list(minWidth = 200),
          Start    = list(align = "right", class = "lmb-num", minWidth = 70),
          Duration = list(align = "right", class = "lmb-num", minWidth = 80),
          Box      = list(html = TRUE, sortable = FALSE, minWidth = 90)
        )
      )
    })
  })
}
