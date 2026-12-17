# Attendance from gold.team_attendance_season; capacity from the hand-kept
# static file by venue_id (decision D9).

ui_att <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_column_wrap(
      width = "200px", fill = FALSE,
      lmb_kpi("Asistencia promedio",     textOutput(ns("lmb_att_avg")),  "users"),
      lmb_kpi("% promedio de capacidad", textOutput(ns("lmb_cap_pct")),  "percent"),
      lmb_kpi("Asistencia máxima",       textOutput(ns("lmb_max_att")),  "ranking-star")
    ),
    div(style = "height: 0.7rem;"),
    lmb_card("Asistencia por equipo", DTOutput(ns("game_att_table")))
  )
}

server_att <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    att <- reactive(get_attendance(season)) |> bindCache(snapshot_key(), season)

    output$game_att_table <- renderDT({
      a <- att()
      lmb_dt(
        data.frame(
          Team                    = a$full_name,
          `Home Openings`         = a$games_with_att,
          `Avg Away Attendance`   = round(a$avg_away_attendance),
          `High Home Attendance`  = a$high_attendance,
          `Low Home Attendance`   = a$low_attendance,
          `Avg Home Attendance`   = round(a$avg_attendance),
          `Total Home Attendance` = a$total_attendance,
          Capacity                = a$capacity,
          `Avg Capacity%`         = a$capacity_pct,
          check.names = FALSE
        ),
        page_length = 20,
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

    output$lmb_att_avg <- renderText({
      a <- att()
      round(sum(a$total_attendance) / sum(a$games_with_att), 1)
    })

    output$lmb_cap_pct <- renderText({
      a <- att()
      round((sum(a$total_attendance) / sum(a$games_with_att)) * 100 /
              mean(a$capacity, na.rm = TRUE), 1)
    })

    output$lmb_max_att <- renderText({
      max(att()$high_attendance, na.rm = TRUE)
    })
  })
}
