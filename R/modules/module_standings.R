# ======================================================
# Standings, Head-to-Head y evolución
# Current season from Gold; zones resolved by division name.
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

# Standings in the same layout as before (v3 columns).
standings_display <- function(s) {
  data.frame(
    Rank   = s$rank,
    Team   = s$club_name,
    GP     = s$gp,
    W      = s$w,
    L      = s$l,
    wPct   = sub("^0", "", sprintf("%.3f", s$pct)),
    GB     = ifelse(s$gb == 0, "-", sprintf("%.1f", s$gb)),
    Streak = s$streak,
    RA     = s$ra,
    RS     = s$rs,
    RD     = s$rd,
    PyWPct = s$PyWPct,
    PyW    = s$PyW,
    PyL    = s$PyL,
    LuckW  = s$LuckW,
    check.names = FALSE
  )
}

server_h2h <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()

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

    matrix_for <- function(zone) {
      reactive(get_h2h_matrix(season, get_zone_division(season, zone))) |>
        bindCache(snapshot_key(), season, zone)
    }
    nte <- matrix_for("Norte")
    sur <- matrix_for("Sur")

    output$h2h_nte_matrix <- render_gt(render_matrix(nte()))
    output$h2h_sur_matrix <- render_gt(render_matrix(sur()))
  })
}

server_std <- function(id, scope = c("division", "league")) {
  scope <- match.arg(scope)
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    std <- reactive(get_standings(season, scope)) |>
      bindCache(snapshot_key(), season, scope)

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

    zone_rows <- function(zone) {
      s <- std()
      standings_display(s[grepl(zone, s$division_name, fixed = TRUE), ])
    }

    if (scope == "division") {
      output$standing_norte <- renderDT(render_standing(zone_rows("Norte")))
      output$standing_sur   <- renderDT(render_standing(zone_rows("Sur")))
    } else {
      output$standing_lmb   <- renderDT(render_standing(standings_display(std())))
    }
  })
}

server_std_evol <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    team_colors <- get_team_colors()

    evol_plot <- function(data, title) {
      # Colors are keyed by team_id; the legend shows the abbreviation
      key <- unique(data[, c("team_id", "team")])
      colors <- stats::setNames(team_colors$color[match(key$team_id, team_colors$team_id)],
                                key$team)
      colors[is.na(colors)] <- lmb_pal$muted

      p <- ggplot(data, aes(x = date, y = rank, color = team)) +
        geom_line(linewidth = 0.9) +
        scale_y_reverse(breaks = seq_len(max(data$rank))) +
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

    evol_for <- function(zone) {
      reactive(get_standings_evolution(season, get_zone_division(season, zone))) |>
        bindCache(snapshot_key(), season, zone)
    }
    nte <- evol_for("Norte")
    sur <- evol_for("Sur")

    output$rank_plot_nte <- renderPlotly({
      evol_plot(nte(), "Zona Norte: posiciones en el tiempo")
    })
    output$rank_plot_sur <- renderPlotly({
      evol_plot(sur(), "Zona Sur: posiciones en el tiempo")
    })
  })
}
