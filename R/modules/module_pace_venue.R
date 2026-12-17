ui_game_pace <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_column_wrap(
      width = "170px", fill = FALSE,
      lmb_kpi("Hits por 9 innings",   textOutput(ns("hits9")),      "baseball-bat-ball"),
      lmb_kpi("Carreras por 9 innings", textOutput(ns("runs9")),    "bullseye"),
      lmb_kpi("Pitcheos por pitcher", textOutput(ns("pitches")),    "hand"),
      lmb_kpi("Tiempo por pitcheo (s)", textOutput(ns("time_pitch")), "stopwatch"),
      lmb_kpi("Tiempo por PA (s)",    textOutput(ns("time_pa")),    "clock"),
      lmb_kpi("Duración del juego",   textOutput(ns("time_game")),  "hourglass-half")
    ),
    div(style = "height: 0.7rem;"),
    lmb_card("Ritmo por estadio", DTOutput(ns("game_pace_table")))
  )
}

server_game_pace <- function(id, pace_venue_data, pace_data) {
  moduleServer(id, function(input, output, session) {
    output$game_pace_table <- renderDT({
      lmb_dt(
        pace_venue_data,
        page_length = 21,
        scroll_x = FALSE,
        escape = FALSE,
        column_defs = list(
          list(targets = 0, width = "150px"),
          list(targets = 1, width = "200px"),
          list(targets = c(2:7), width = "5px"),
          list(targets = "_all", className = "dt-left")
        )
      )
    })

    output$hits9      <- renderText({ pace_data$`Hits/9in` })
    output$runs9      <- renderText({ pace_data$`Runs/9in` })
    output$pitches    <- renderText({ pace_data$`Pitches/Pitcher` })
    output$time_pitch <- renderText({ pace_data$`Time/Pitch` })
    output$time_pa    <- renderText({ pace_data$`Time/PA` })
    output$time_game  <- renderText({ format(pace_data$`Time/9inGame`) })
  })
}
