# ======================================================
# Player profile: bio, season line, percentiles against the league and the
# season trend game by game. A player can be opened from the leaders page
# or the URL through `request` (a reactiveVal holding list(id, kind)).
# ======================================================

ui_profile <- function(id) {
  ns <- NS(id)
  tagList(
    lmb_toolbar(
      div(class = "lmb-field lmb-field-wide", player_search_input(ns("player"), "Jugador")),
      lmb_field(radioButtons(ns("kind"), "Tipo", choices = c("Bateo" = "hitting", "Pitcheo" = "pitching"),
                             selected = "hitting", inline = TRUE)),
      lmb_field(selectInput(ns("season"), "Temporada", choices = NULL))
    ),
    uiOutput(ns("bio")),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
      lmb_card("Percentiles contra la liga", uiOutput(ns("percentiles"))),
      lmb_card("Tendencia en la temporada", plotly::plotlyOutput(ns("trend"), height = "320px"),
               p(class = "lmb-note mt-2", "Acumulado juego a juego en la temporada, con todos sus equipos."))
    ),
    div(class = "lmb-gap"),
    lmb_card("Temporada por temporada", reactableOutput(ns("seasons")))
  )
}

server_profile <- function(id, request = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {

    idx <- get_profile_index()
    labels <- sprintf("%s (%s, %s–%s)", idx$name, ifelse(is.na(idx$pos), "—", idx$pos),
                      idx$first_year, idx$last_year)
    update_player_search(session, "player", labels, idx$player_id)

    # Open a player requested from elsewhere (leaders, URL)
    observeEvent(request(), {
      r <- request()
      req(r$id)
      update_player_search(session, "player", labels, idx$player_id, selected = r$id)
      if (!is.null(r$kind)) updateRadioButtons(session, "kind", selected = r$kind)
    })

    player <- reactive({
      req(input$player)
      as.integer(input$player)
    })

    seasons <- reactive(get_player_seasons(player(), input$kind)) |>
      bindCache(snapshot_key(), player(), input$kind)

    # Default kind: what the player actually has rows for (pitchers -> Pitcheo)
    observeEvent(player(), {
      has_hit <- nrow(get_player_seasons(player(), "hitting")) > 0
      has_pit <- nrow(get_player_seasons(player(), "pitching")) > 0
      bio <- get_player_bio(player())
      want <- if (has_pit && (!has_hit || identical(bio$primary_position, "P"))) "pitching" else "hitting"
      r <- isolate(request())
      if (!is.null(r$kind) && identical(as.integer(r$id), player())) want <- r$kind
      updateRadioButtons(session, "kind", selected = want)
    })

    observeEvent(seasons(), {
      s <- seasons()
      ch <- stats::setNames(paste(s$season, s$team, sep = "|"), paste(season_label(s$season), "·", s$team))
      updateSelectInput(session, "season", choices = ch, selected = if (length(ch)) ch[[1]])
    })

    season_team <- reactive({
      req(input$season)
      parts <- strsplit(input$season, "|", fixed = TRUE)[[1]]
      list(season = parts[1], team = parts[2])
    })

    output$bio <- renderUI({
      b <- get_player_bio(player())
      req(nrow(b) == 1)
      age <- if (!is.na(b$birth_date)) {
        floor(as.numeric(difftime(Sys.Date(), as.Date(b$birth_date), units = "days")) / 365.25)
      }
      item <- function(label, value) {
        if (is.null(value) || is.na(value) || !nzchar(value)) return(NULL)
        div(class = "lmb-bio-item", span(class = "lmb-bio-label", label), span(value))
      }
      div(
        class = "card lmb-card lmb-bio",
        div(class = "card-body",
            h3(b$full_name),
            div(class = "lmb-bio-grid",
                item("Posición", b$primary_position),
                item("Batea / Lanza", paste(b$bat_side, "/", b$pitch_hand)),
                item("Nacimiento", if (!is.na(b$birth_date))
                  paste0(format(as.Date(b$birth_date), "%d/%m/%Y"), if (!is.null(age) && isTRUE(b$is_active)) paste0(" (", age, " años)"))),
                item("País", b$birth_country),
                item("Estatura / Peso", if (!is.na(b$height)) paste0(b$height, " · ", b$weight, " lb")),
                item(paste("Temporadas en", league_info()$code),
                     sprintf("%s (%s–%s)", b$seasons_loaded, season_label(b$first_season_loaded),
                             season_label(b$last_season_loaded)))
            ))
      )
    })

    output$percentiles <- renderUI({
      st <- season_team()
      pc <- get_player_percentiles(player(), st$season, st$team, input$kind)
      validate(need(nrow(pc) > 0, "Sin datos para esta temporada."))
      pool <- max(pc$pool, na.rm = TRUE)
      basis <- if (identical(pc$basis[1], "mid")) {
        if (input$kind == "hitting") "jugadores con 100 PA o más" else "pitchers con 30 IP o más"
      } else {
        "calificados"
      }
      rows <- lapply(seq_len(nrow(pc)), function(i) {
        r <- pc[i, ]
        pct <- r$percentile
        div(class = "lmb-pct-row",
            div(class = "lmb-pct-metric", glossary_header(r$metric, r$metric)),
            div(class = "lmb-pct-track",
                if (!is.na(pct)) div(class = "lmb-pct-fill",
                                     style = sprintf("width:%d%%;background:%s", max(pct, 2), pct_colors(pct / 100)))),
            div(class = "lmb-pct-num lmb-num", if (is.na(pct)) "—" else pct),
            div(class = "lmb-pct-value lmb-num", format_stat(r$metric, r$value)))
      })
      tagList(
        p(class = "lmb-note", sprintf("%s · %s. Percentil frente a los %d %s de la temporada (100 = mejor).",
                                      season_label(st$season), st$team, pool, basis),
          if (identical(pc$basis[1], "mid")) " Hay menos de 20 calificados, por eso se usa ese mínimo."),
        rows
      )
    })

    output$trend <- plotly::renderPlotly({
      st <- season_team()
      tr <- get_player_trend(player(), st$season, input$kind)
      validate(need(nrow(tr) > 0, "Sin juegos registrados en esta temporada."))
      series <- if (input$kind == "hitting") {
        list(c("cum_avg", "AVG", "solid"), c("cum_obp", "OBP", "dash"), c("cum_ops", "OPS", "dot"))
      } else {
        list(c("cum_era", "ERA", "solid"), c("cum_whip", "WHIP", "dash"))
      }
      fmt <- if (input$kind == "hitting") ".3f" else ".2f"
      colors <- c(lmb_pal$primary, lmb_pal$secondary, lmb_pal$muted)
      p <- plotly::plot_ly()
      for (i in seq_along(series)) {
        s <- series[[i]]
        p <- plotly::add_trace(p, x = tr$game_date, y = tr[[s[1]]], name = s[2],
                               type = "scatter", mode = "lines+markers",
                               line = list(color = colors[i], width = 2.2, dash = s[3]),
                               marker = list(color = colors[i], size = if (nrow(tr) > 30) 3 else 6),
                               hovertemplate = paste0("%{x|%d %b}<br>", s[2], ": %{y:", fmt, "}<extra></extra>"))
      }
      # Date axis with at most ~6 labels; one per day when there are few games
      xaxis <- list(title = "", type = "date", tickformat = "%d %b", nticks = 6,
                    showgrid = FALSE, linecolor = lmb_pal$border, tickangle = 0)
      if (nrow(tr) < 6) xaxis$dtick <- 86400000
      plotly::layout(
        p,
        font = list(family = "Public Sans, sans-serif", color = lmb_pal$fg, size = 12),
        xaxis = xaxis,
        yaxis = list(title = "", gridcolor = lmb_pal$border, zeroline = FALSE,
                     tickformat = if (input$kind == "hitting") ".3f" else ".2f"),
        legend = list(orientation = "h", y = -0.15),
        margin = list(t = 10),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
      ) |>
        plotly::config(displayModeBar = FALSE, locale = "es")
    })

    output$seasons <- renderReactable({
      kind <- paste0("player_", input$kind)
      df <- if (input$kind == "hitting") get_player_hitting(player_id = player())
            else get_player_pitching(player_id = player())
      lmb_table(apply_view(df, kind, "basic"), sticky = "Year", hidden = c(SUPPORT_COLS, "Name"),
                outs_col = "Outs", page_size = 30)
    })

    list(player = reactive(input$player), kind = reactive(input$kind))
  })
}
