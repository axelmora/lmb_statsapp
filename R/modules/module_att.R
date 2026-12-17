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

server_att <- function(id, att_data) {
  moduleServer(id, function(input, output, session) {
    output$game_att_table <- renderDT({
      lmb_dt(
        att_data,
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
      round(sum(att_data$`Total Home Attendance`) /
              sum(att_data$`Home Openings`), 1)
    })

    output$lmb_cap_pct <- renderText({
      round(((sum(att_data$`Total Home Attendance`) /
                sum(att_data$`Home Openings`)) * 100) /
              mean(att_data$Capacity), 1)
    })

    output$lmb_max_att <- renderText({
      max(att_data$`High Home Attendance`)
    })
  })
}
