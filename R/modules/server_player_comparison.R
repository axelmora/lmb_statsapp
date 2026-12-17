# ======================================================
# Player Comparison - Server Module
# Players are selected by player_id (names are not unique). A season choice
# is "season|team" because Gold keeps one row per team (decision D1).
# ======================================================

cmp_stats <- list(
  hit_season = c("mWAR", "GP", "PA", "H", "RBI", "SB", "HR", "AVG", "OBP", "SLG", "OPS", "wOBA"),
  hit_career = c("Years", "mWAR", "GP", "PA", "H", "RBI", "SB", "HR", "AVG", "OBP", "SLG", "OPS", "wOBA"),
  pit_season = c("mWAR", "GP", "IP", "ERA", "W-L", "SV", "HLD", "WHIP", "K%", "FIP"),
  pit_career = c("Years", "mWAR", "GP", "IP", "K", "BB", "ERA", "W-L", "SV", "HLD", "WHIP", "K%")
)

cmp_lower_is_better <- c("ERA", "WHIP", "FIP", "BB%")

cmp_highlight <- "background-color: #DCFCE7; color: #166534; font-weight: 700;"

# Numeric value (for comparing) and display text (for showing) of a stat.
cmp_stat_values <- function(df, stat) {
  if (stat == "IP") {
    list(num = df$Outs / 3, txt = format_ip(df$Outs))
  } else if (stat == "W-L") {
    games <- df$W + df$L
    list(num = ifelse(games > 0, df$W / games, NA_real_), txt = paste0(df$W, "-", df$L))
  } else {
    v <- as.numeric(df[[stat]])
    d <- digits_for(stat)
    if (is.na(d)) d <- if (all(is.na(v) | v == round(v))) 0 else 2
    list(num = v, txt = ifelse(is.na(v), "—", formatC(v, format = "f", digits = d)))
  }
}

# Two-player comparison table: player 1 | stat | player 2, with the better
# value highlighted (lower is better for ERA, WHIP, FIP, BB%).
cmp_table <- function(df, stats, labels) {
  vals <- lapply(stats, function(s) cmp_stat_values(df, s))
  num  <- do.call(rbind, lapply(vals, `[[`, "num"))
  txt  <- do.call(rbind, lapply(vals, `[[`, "txt"))
  tbl  <- data.frame(p1 = txt[, 1], Stats = stats, p2 = txt[, 2], stringsAsFactors = FALSE)

  player_col <- function(col, mine, other, header) {
    colDef(
      name = header, align = "center",
      style = function(value, index) {
        a <- num[index, mine]; b <- num[index, other]
        if (is.na(a) || is.na(b) || a == b) return("")
        better <- if (stats[index] %in% cmp_lower_is_better) a < b else a > b
        if (better) cmp_highlight else ""
      }
    )
  }

  reactable(
    tbl,
    columns = list(
      p1    = player_col("p1", 1, 2, labels[1]),
      Stats = colDef(name = "Estadística", align = "center",
                     style = list(fontWeight = 600, color = "#64748B")),
      p2    = player_col("p2", 2, 1, labels[2])
    ),
    pagination = FALSE,
    defaultColDef = colDef(align = "center"),
    bordered = TRUE,
    highlight = TRUE
  )
}

playerComparisonServer <- function(id) {

  moduleServer(id, function(input, output, session) {

    player_choices <- function(kind) {
      idx <- get_player_index(kind)
      stats::setNames(as.character(idx$player_id),
                      sprintf("%s (%s-%s)", idx$name, idx$first_year, idx$last_year))
    }

    season_choices <- function(player_id, kind) {
      if (!is_active_filter(player_id)) return(character(0))
      s <- get_player_seasons(player_id, kind)
      stats::setNames(paste(s$season, s$team, sep = "|"), paste(s$season, "·", s$team))
    }

    split_season <- function(x) strsplit(x, "|", fixed = TRUE)[[1]]

    # One comparison side (hitters or pitchers)
    setup_side <- function(kind, p_ids, s_ids, mode_id, table_id, season_fn, career_fn,
                           same_msg) {
      choices <- player_choices(kind)
      for (p in p_ids) {
        updateSelectizeInput(session, p, choices = choices, selected = "", server = TRUE)
      }

      for (i in 1:2) local({
        p <- p_ids[i]; s <- s_ids[i]
        observeEvent(input[[p]], {
          ch <- season_choices(input[[p]], kind)
          updateSelectInput(session, s, choices = ch,
                            selected = if (length(ch)) ch[[1]] else character(0))
        }, ignoreInit = TRUE)
      })

      rows <- reactive({
        req(input[[p_ids[1]]], input[[p_ids[2]]], input[[mode_id]])
        if (identical(input[[mode_id]], "career")) {
          df <- rbind(career_fn(input[[p_ids[1]]]), career_fn(input[[p_ids[2]]]))
          labels <- df$Name
        } else {
          req(input[[s_ids[1]]], input[[s_ids[2]]])
          a <- split_season(input[[s_ids[1]]]); b <- split_season(input[[s_ids[2]]])
          df <- rbind(season_fn(input[[p_ids[1]]], a[1], a[2]),
                      season_fn(input[[p_ids[2]]], b[1], b[2]))
          labels <- sprintf("%s (%s · %s)", df$Name, df$Year, df$Team)
        }
        list(df = df, labels = make.unique(labels, sep = " #"))
      }) |>
        bindCache(snapshot_key(), kind, input[[mode_id]], input[[p_ids[1]]], input[[p_ids[2]]],
                  input[[s_ids[1]]], input[[s_ids[2]]])

      output[[table_id]] <- renderReactable({
        req(input[[p_ids[1]]], input[[p_ids[2]]], input[[mode_id]])
        same_player <- identical(input[[p_ids[1]]], input[[p_ids[2]]])
        if (same_player && identical(input[[mode_id]], "career")) {
          showNotification(same_msg, type = "warning", duration = 5)
          return(NULL)
        }
        r <- rows()
        req(nrow(r$df) == 2)
        stats <- cmp_stats[[paste(if (kind == "hitting") "hit" else "pit",
                                  if (identical(input[[mode_id]], "career")) "career" else "season",
                                  sep = "_")]]
        cmp_table(r$df, stats, r$labels)
      })
    }

    setup_side("hitting", c("player1", "player2"), c("season1", "season2"),
               "hitter_mode", "hitter_comparison_table",
               get_hitter_season_line, get_hitter_career,
               "Selecciona dos jugadores distintos para comparar.")

    setup_side("pitching", c("pitcher1", "pitcher2"), c("pitcher_season1", "pitcher_season2"),
               "pitcher_mode", "pitcher_comparison_table",
               get_pitcher_season_line, get_pitcher_career,
               "Selecciona dos pitchers distintos para comparar.")
  })
}
