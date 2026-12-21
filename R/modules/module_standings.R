# ======================================================
# Standings, Head-to-Head y evolución
# Current season from Gold; zones resolved by division name. A league without
# divisions (LMP) has no zone page, and its head-to-head and evolution cover
# the whole league (UI and server both check league_info()$divisions).
# ======================================================

H2H_NOTE <- "Récord de la fila contra la columna (G-P)."

ui_zone_std <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, xxl = c(6, 6)),
    lmb_card("Zona Norte", reactableOutput(ns("standing_norte"))),
    lmb_card("Zona Sur",   reactableOutput(ns("standing_sur")))
  )
}

ui_lg_std <- function(id) {
  ns <- NS(id)
  lmb_card("Tabla general de la liga", reactableOutput(ns("standing_league")), standings_note())
}

ui_h2h <- function(id) {
  ns <- NS(id)
  if (!league_info()$divisions) {
    return(lmb_card("Liga", p(class = "lmb-note", H2H_NOTE), reactableOutput(ns("h2h_league_matrix"))))
  }
  bslib::layout_columns(
    col_widths = c(12, 12),
    lmb_card("Zona Norte", p(class = "lmb-note", H2H_NOTE), reactableOutput(ns("h2h_nte_matrix"))),
    lmb_card("Zona Sur", p(class = "lmb-note", H2H_NOTE), reactableOutput(ns("h2h_sur_matrix")))
  )
}

ui_std_evol <- function(id) {
  ns <- NS(id)
  if (!league_info()$divisions) {
    return(lmb_card(NULL, plotlyOutput(ns("rank_plot_league"), height = "480px")))
  }
  bslib::navset_pill(
    id = ns("evol_tabs"),
    bslib::nav_panel("Zona Norte",
                     lmb_card(NULL, plotlyOutput(ns("rank_plot_nte"), height = "480px"))),
    bslib::nav_panel("Zona Sur",
                     lmb_card(NULL, plotlyOutput(ns("rank_plot_sur"), height = "480px")))
  )
}

# Standings with numeric columns (so they sort) and Spanish headers.
standings_display <- function(s) {
  data.frame(
    Rank   = s$rank,
    Team   = s$club_name,
    GP     = s$gp,
    W      = s$w,
    L      = s$l,
    wPct   = s$pct,
    GB     = ifelse(s$gb == 0, "\u2014", sprintf("%.1f", s$gb)),
    Streak = s$streak,
    RS     = s$rs,
    RA     = s$ra,
    RD     = s$rd,
    PyWPct = s$PyWPct,
    PyW    = s$PyW,
    PyL    = s$PyL,
    LuckW  = s$LuckW,
    check.names = FALSE
  )
}

standings_labels <- c(
  Rank = "#", Team = "Equipo", GP = "JJ", W = "JG", L = "JP", wPct = "PCT", GB = "DIF",
  Streak = "Racha", RS = "CA", RA = "CP", RD = "DC", PyWPct = "PCT Pit.",
  PyW = "JG Pit.", PyL = "JP Pit.", LuckW = "Suerte"
)

standings_note <- function() {
  p(class = "lmb-note mt-2",
    "JJ juegos jugados · JG/JP ganados y perdidos · DIF juegos detrás del líder · ",
    "CA/CP carreras anotadas y permitidas · DC diferencia · Pit.: récord pitagórico (exponente 1.83) · ",
    "Suerte: JG − JG Pit.")
}

# Signed number with the sign as text (not only colour).
signed_cell_js <- reactable::JS(
  "function(ci) {
     var v = ci.value;
     if (v === null || v === undefined) return '\u2014';
     var cls = v > 0 ? 'text-success' : (v < 0 ? 'text-danger' : '');
     return '<span class=\"' + cls + '\">' + (v > 0 ? '+' : '') + v + '</span>';
   }"
)

# Zone tables leave out the Pythagorean columns (they stay in the league table).
render_standings_table <- function(data, pythag = TRUE) {
  lmb_table(
    data,
    sticky = c("Rank", "Team"),
    hidden = if (pythag) character() else c("PyWPct", "PyW", "PyL", "LuckW"),
    labels = standings_labels,
    page_size = 20,
    columns = list(
      GP = list(minWidth = 44), W = list(minWidth = 44), L = list(minWidth = 44),
      wPct = list(minWidth = 52), RS = list(minWidth = 48), RA = list(minWidth = 48),
      RD = list(cell = signed_cell_js, html = TRUE, minWidth = 50),
      Rank   = list(minWidth = 42),
      Team   = list(minWidth = 130),
      GB     = list(align = "right", class = "lmb-num"),
      Streak = list(align = "center", minWidth = 64),
      LuckW  = list(cell = signed_cell_js, html = TRUE)
    )
  )
}

# Head-to-head matrix: wins-losses of the row team against the column team,
# shaded by whether the row team has the better record (text stays readable).
render_h2h_table <- function(data) {
  rec_style <- reactable::JS(sprintf(
    "function(ri, ci) {
       var v = ri.row[ci.id];
       if (!v || v === '-') return {color: '%s'};
       var p = v.split('-').map(Number);
       if (p[0] > p[1]) return {background: '%s'};
       if (p[0] < p[1]) return {background: '%s'};
       return {};
     }", lmb_pal$line, lmb_pal$good_soft, lmb_pal$bad_soft))
  teams <- setdiff(names(data), "Team")
  cols <- stats::setNames(
    lapply(teams, function(t) list(align = "center", minWidth = 62, class = "lmb-num", style = rec_style)),
    teams
  )
  cols$Team <- list(minWidth = 70)
  lmb_table(data, sticky = "Team", columns = cols, page_size = 20)
}

server_h2h <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()

    if (!league_info()$divisions) {
      league <- reactive(get_h2h_matrix(season)) |> bindCache(snapshot_key(), season)
      output$h2h_league_matrix <- renderReactable(render_h2h_table(league()))
      return(invisible())
    }

    matrix_for <- function(zone) {
      reactive(get_h2h_matrix(season, get_zone_division(season, zone))) |>
        bindCache(snapshot_key(), season, zone)
    }
    nte <- matrix_for("Norte")
    sur <- matrix_for("Sur")

    output$h2h_nte_matrix <- renderReactable(render_h2h_table(nte()))
    output$h2h_sur_matrix <- renderReactable(render_h2h_table(sur()))
  })
}

server_std <- function(id, scope = c("division", "league")) {
  scope <- match.arg(scope)
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    std <- reactive(get_standings(season, scope)) |>
      bindCache(snapshot_key(), season, scope)

    zone_rows <- function(zone) {
      s <- std()
      standings_display(s[grepl(zone, s$division_name, fixed = TRUE), ])
    }

    if (scope == "division") {
      output$standing_norte <- renderReactable(render_standings_table(zone_rows("Norte"), pythag = FALSE))
      output$standing_sur   <- renderReactable(render_standings_table(zone_rows("Sur"), pythag = FALSE))
    } else {
      output$standing_league <- renderReactable(render_standings_table(standings_display(std())))
    }
  })
}

server_std_evol <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    team_colors <- get_team_colors()

    # One line per team: team colour plus a dash pattern and a label at the
    # end of the line, so teams can be told apart without relying on colour.
    evol_plot <- function(data, title) {
      data <- data[order(data$team, data$date), ]
      teams <- unique(data$team)
      ids <- data$team_id[match(teams, data$team)]
      colors <- team_colors$color[match(ids, team_colors$team_id)]
      # Teams without a colour (every LMP team) take one from a fixed palette
      colors[is.na(colors)] <- unname(grDevices::palette.colors(8, "Okabe-Ito"))[-1][
        (seq_len(sum(is.na(colors))) - 1) %% 7 + 1]
      dashes <- rep(c("solid", "dash", "dot", "dashdot"), length.out = length(teams))
      last <- data[!duplicated(data$team, fromLast = TRUE), ]
      # Teams tied at the end share a rank: spread their labels vertically
      last$shift <- stats::ave(last$rank, last$rank, FUN = function(r) (seq_along(r) - (length(r) + 1) / 2) * 12)

      p <- plotly::plot_ly()
      for (i in seq_along(teams)) {
        d <- data[data$team == teams[i], ]
        p <- plotly::add_lines(
          p, x = d$date, y = d$rank, name = teams[i], text = teams[i],
          line = list(color = colors[i], width = 2.2, dash = dashes[i]),
          hovertemplate = "<b>%{text}</b><br>%{x|%d %b %Y}<br>Posición: %{y}<extra></extra>"
        )
      }
      plotly::layout(
        p,
        title  = list(text = title, x = 0, xanchor = "left",
                      font = list(family = "Chivo, sans-serif", size = 16, color = lmb_pal$fg)),
        font   = list(family = "Public Sans, sans-serif", color = lmb_pal$fg, size = 12),
        xaxis  = list(title = "", showgrid = FALSE, linecolor = lmb_pal$border, tickformat = "%d %b"),
        yaxis  = list(title = "Posición", autorange = "reversed", dtick = 1, zeroline = FALSE,
                      gridcolor = lmb_pal$border),
        showlegend = FALSE,
        margin = list(r = 48, t = 48),
        hovermode = "closest",
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        annotations = lapply(seq_len(nrow(last)), function(i) list(
          x = last$date[i], y = last$rank[i], text = last$team[i], xanchor = "left",
          xshift = 4, yshift = -last$shift[i], showarrow = FALSE,
          font = list(size = 11, color = colors[match(last$team[i], teams)])
        ))
      ) |>
        plotly::config(displayModeBar = FALSE, locale = "es")
    }

    if (!league_info()$divisions) {
      league <- reactive(get_standings_evolution(season)) |> bindCache(snapshot_key(), season)
      output$rank_plot_league <- renderPlotly(
        evol_plot(league(), paste("Posiciones en el tiempo,", season_label(season))))
      return(invisible())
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
