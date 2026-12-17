# ======================================================
# Standings, Head-to-Head y evolución
# ======================================================

ui_zone_std <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(6, 6),
    lmb_card("Zona Norte", DTOutput(ns("standing_norte"))),
    lmb_card("Zona Sur",   DTOutput(ns("standing_sur")))
  )
}

ui_lg_std <- function(id) {
  ns <- NS(id)
  lmb_card("Tabla general de la liga", DTOutput(ns("standing_lmb")))
}

ui_h2h <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(12, 12),
    lmb_card("Zona Norte", lmb_gt_wrap(gt_output(ns("h2h_nte_matrix")))),
    lmb_card("Zona Sur",   lmb_gt_wrap(gt_output(ns("h2h_sur_matrix"))))
  )
}

ui_std_evol <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("evol_tabs"),
    bslib::nav_panel("Zona Norte",
                     lmb_card(NULL, plotlyOutput(ns("rank_plot_nte"), height = "480px"))),
    bslib::nav_panel("Zona Sur",
                     lmb_card(NULL, plotlyOutput(ns("rank_plot_sur"), height = "480px")))
  )
}

server_h2h <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {

    render_matrix <- function(data) {
      data %>%
        gt(rowname_col = "Team") %>%
        tab_header(
          title = "Matriz de victorias y derrotas",
          subtitle = "Récord cabeza a cabeza por equipo"
        ) %>%
        opt_align_table_header(align = "left") %>%
        opt_table_font(font = list(gt::google_font("Public Sans"))) %>%
        cols_align(align = "center", columns = everything())
    }
    output$h2h_nte_matrix <- render_gt({
      render_matrix(datasets$nte)
    })
    output$h2h_sur_matrix <- render_gt({
      render_matrix(datasets$sur)
    })
  })
}

server_std <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {

    render_standing <- function(data) {
      lmb_dt(
        data,
        page_length = 20,
        column_defs = list(
          list(targets = 0, width = "5px"),
          list(targets = 1, width = "180px"),
          list(targets = "_all", className = "dt-left")
        )
      )
    }
    output$standing_norte <- renderDT({ render_standing(datasets$nte) })
    output$standing_sur   <- renderDT({ render_standing(datasets$sur) })
    output$standing_lmb   <- renderDT({ render_standing(datasets$lmb) })
  })
}

server_std_evol <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {

    evol_plot <- function(data, colors, title) {
      p <- ggplot(data, aes(x = date, y = rank, color = team)) +
        geom_line(linewidth = 0.9) +
        scale_y_reverse(breaks = 1:6) +
        labs(title = title, x = NULL, y = "Posición", color = NULL) +
        theme_lmb() +
        scale_color_manual(values = colors)

      ggplotly(p, tooltip = c("x", "y", "color")) %>%
        plotly::layout(
          font   = list(family = "Public Sans, sans-serif", color = lmb_pal$fg),
          legend = list(orientation = "h", y = -0.15)
        ) %>%
        plotly::config(displayModeBar = FALSE)
    }

    output$rank_plot_nte <- renderPlotly({
      evol_plot(datasets$nte, datasets$colors_nte, "Zona Norte: posiciones en el tiempo")
    })
    output$rank_plot_sur <- renderPlotly({
      evol_plot(datasets$sur, datasets$colors_sur, "Zona Sur: posiciones en el tiempo")
    })
  })
}
