ui_game_logs <- function(id) {
  ns <- NS(id)
  lmb_card(NULL, DTOutput(ns("game_logs_table")))
}

# Game logs in the v3 layout: team names with their record after the game,
# duration as h:mm and a link to the MiLB box score (game_id = gamePk).
game_logs_display <- function(g) {
  minutes_hm <- function(m) ifelse(is.na(m), NA_character_, sprintf("%d:%02d", m %/% 60, m %% 60))
  data.frame(
    Date         = format(g$game_date),
    Away         = sprintf("%s (%d-%d)", g$away, g$away_w, g$away_l),
    `Score Away` = g$score_away,
    Home         = sprintf("%s (%d-%d)", g$home, g$home_w, g$home_l),
    `Score Home` = g$score_home,
    Venue        = ifelse(is.na(g$venue_name), "—", g$venue_name),
    Attendance   = g$attendance,
    `Start Time` = sub("\\.$", "", g$first_pitch),
    `Game Time`  = minutes_hm(g$game_minutes),
    `Box Score`  = sprintf('<a href="https://www.milb.com/gameday/%s/final/box" target="_blank">Box Score</a>',
                           g$game_id),
    check.names = FALSE
  )
}

server_game_logs <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    logs <- reactive(game_logs_display(get_game_logs(season))) |>
      bindCache(snapshot_key(), season)

    output$game_logs_table <- renderDT({
      lmb_dt(
        logs(),
        page_length = 30,
        scroll_x = FALSE,
        dom = "tip",
        escape = FALSE,
        column_defs = list(
          list(targets = 0, width = "100px"),
          list(targets = c(2, 4), width = "10px"),
          list(targets = c(2, 4, 8), className = "dt-center"),
          list(targets = c(1, 3, 5, 9), className = "dt-left"),
          list(targets = c(1, 3, 5), width = "250px"),
          list(targets = c(6, 7), width = "50px"),
          list(targets = 8, width = "50px"),
          list(targets = 9, width = "50px"),
          list(targets = "_all", className = "dt-left")
        )
      )
    })
  })
}
