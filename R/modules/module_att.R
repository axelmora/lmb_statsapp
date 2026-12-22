# Attendance from gold.team_attendance_season; venues from venue_pace_season
# and capacity from the hand-kept static file by venue_id (decision D9).

ui_att <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_column_wrap(
      width = "200px", fill = FALSE,
      lmb_kpi("Asistencia promedio",     textOutput(ns("lmb_att_avg")),  "users"),
      lmb_kpi("% promedio de capacidad", textOutput(ns("lmb_cap_pct")),  "percent"),
      lmb_kpi("Asistencia máxima",       textOutput(ns("lmb_max_att")),  "ranking-star")
    ),
    div(class = "lmb-gap"),
    lmb_card("Asistencia por equipo", reactableOutput(ns("game_att_table")),
             p(class = "lmb-note mt-2",
               "Juegos con asistencia: juegos en casa con dato de asistencia. ",
               "Estadio: parques donde jugó como local (el de más juegos primero). ",
               "Capacidad: archivo estático por estadio (data/static/venue_capacity.csv), ",
               "ponderada por juegos si jugó en más de un parque."))
  )
}

server_att <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    att <- reactive(get_attendance(season)) |> bindCache(snapshot_key(), season)

    output$game_att_table <- renderReactable({
      a <- att()
      lmb_table(
        data.frame(
          Team         = a$full_name,
          Estadio      = ifelse(is.na(a$venue_name), "\u2014", a$venue_name),
          games        = a$games_with_att,
          avg_home     = round(a$avg_attendance),
          total_home   = a$total_attendance,
          high_home    = a$high_attendance,
          low_home     = a$low_attendance,
          avg_away     = round(a$avg_away_attendance),
          capacity     = a$capacity,
          `capacity %` = a$capacity_pct,
          check.names = FALSE
        ),
        sticky = "Team",
        labels = c(games = "Juegos con asistencia", avg_home = "Promedio en casa",
                   total_home = "Total en casa", high_home = "Máxima", low_home = "Mínima",
                   avg_away = "Promedio de visita", capacity = "Capacidad",
                   `capacity %` = "% de capacidad"),
        default_sorted = list(avg_home = "desc"),
        columns = list(Team = list(minWidth = 220), Estadio = list(minWidth = 220), games = list(minWidth = 90),
                       avg_home = list(minWidth = 90), avg_away = list(minWidth = 90),
                       `capacity %` = list(minWidth = 90))
      )
    })

    output$lmb_att_avg <- renderText({
      a <- att()
      fmt_int(sum(a$total_attendance) / sum(a$games_with_att))
    })

    # Only when every venue has a capacity (the static file has none for most
    # LMP venues); a mean over a few venues would mislead.
    output$lmb_cap_pct <- renderText({
      a <- att()
      if (!nrow(a) || anyNA(a$capacity)) return("\u2014")
      paste0(formatC((sum(a$total_attendance) / sum(a$games_with_att)) * 100 /
                       mean(a$capacity, na.rm = TRUE), format = "f", digits = 1), "%")
    })

    output$lmb_max_att <- renderText({
      fmt_int(max(att()$high_attendance, na.rm = TRUE))
    })
  })
}
