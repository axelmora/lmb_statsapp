# ======================================================
# League leaders by category (batting and pitching)
# Uses the shared filters: season, team, position (batting) and minimum
# sample (only for rate categories, see LEADER_STATS). One row per
# player-team, as everywhere else (D1).
# ======================================================

# Display text for a leader value: decimals from stat_digits, rates as .305,
# innings from outs in baseball notation.
format_stat <- function(stat, x) {
  if (stat == "Outs") return(format_ip(x))
  d <- digits_for(stat)
  if (is.na(d)) d <- 0
  out <- formatC(x, format = "f", digits = d, big.mark = ",")
  if (stat %in% rate_no_zero) out <- sub("^(-?)0\\.", "\\1.", out)
  out
}

ui_leaders <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "lmb-table-tools",
      radioButtons(ns("group"), NULL, choices = c("Bateo" = "hitting", "Pitcheo" = "pitching"),
                   selected = "hitting", inline = TRUE),
      radioButtons(ns("n"), NULL, choices = c("Top 5" = 5, "Top 10" = 10), selected = 5, inline = TRUE)
    ),
    uiOutput(ns("note")),
    uiOutput(ns("boards"))
  )
}

server_leaders <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    season <- reactive({
      s <- filters$season()
      req(s)
      if (identical(s, "All")) get_seasons("player")[1] else s
    })

    boards <- reactive({
      req(input$group, input$n)
      cats <- LEADER_STATS[[input$group]]
      lapply(stats::setNames(names(cats), names(cats)), function(stat) {
        get_leaders(input$group, stat, season(), team_id = filters$team(),
                    min_level = filters$min_level(), position = filters$position(),
                    n = as.integer(input$n))
      })
    }) |>
      bindCache(snapshot_key(), input$group, input$n, season(), filters$team(),
                filters$min_level(), filters$position())

    output$note <- renderUI({
      min_txt <- names(min_level_choices)[match(filters$min_level(), min_level_choices)]
      p(class = "lmb-note",
        if (identical(filters$season(), "All")) "Sin temporada elegida: se muestra la más reciente. ",
        sprintf("Temporada %s. Las tasas (AVG, ERA, K%%…) usan el mínimo “%s”; los conteos incluyen a todos.",
                season_label(season()), if (identical(filters$min_level(), "all")) names(min_level_choices)[3] else min_txt),
        if (identical(input$group, "pitching") && identical(filters$min_level(), "qual"))
          " Con el criterio de Gold califican pocos pitchers; prueba un mínimo de 30 IP.")
    })

    output$boards <- renderUI({
      b <- boards()
      cats <- LEADER_STATS[[input$group]]
      cards <- lapply(names(b), function(stat) {
        rows <- b[[stat]]
        n <- as.integer(input$n)
        extra <- max(nrow(rows) - n, 0)
        rows <- utils::head(rows, n)  # ties beyond the cut are counted, not listed
        body <- if (!nrow(rows)) {
          p(class = "lmb-note m-0", "Sin jugadores con estos filtros.")
        } else {
          tags$ol(
            class = "lmb-leaders",
            lapply(seq_len(nrow(rows)), function(i) {
              r <- rows[i, ]
              tags$li(
                span(class = "lmb-leader-rank", r$rank),
                tags$a(href = "#", class = "lmb-leader-name",
                       onclick = sprintf(
                         "Shiny.setInputValue('%s', {id: %d, kind: '%s'}, {priority: 'event'}); return false;",
                         ns("open_profile"), as.integer(r$player_id), input$group),
                       r$Name),
                span(class = "lmb-leader-team", r$Team),
                span(class = "lmb-leader-value lmb-num", format_stat(stat, r$value))
              )
            }),
            if (extra > 0) tags$li(class = "lmb-leader-more",
                                   sprintf("y %d más empatado%s", extra, if (extra > 1) "s" else ""))
          )
        }
        div(class = "card lmb-card lmb-leader-card",
            div(class = "card-header", glossary_header(cats[[stat]]$label, stat)),
            div(class = "card-body", body))
      })
      div(class = "lmb-leader-grid", cards)
    })

    # Player chosen from a board: list(id, kind), for the profile page
    reactive(input$open_profile)
  })
}
