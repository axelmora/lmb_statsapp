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

# Comparison table: one row per stat, one column per player, with the best
# value of each row marked (lower is better for ERA, WHIP, FIP, BB%).
cmp_table <- function(df, stats, labels) {
  vals <- lapply(stats, function(s) cmp_stat_values(df, s))
  num  <- do.call(rbind, lapply(vals, `[[`, "num"))
  txt  <- do.call(rbind, lapply(vals, `[[`, "txt"))
  num  <- matrix(num, nrow = length(stats))
  txt  <- matrix(txt, nrow = length(stats))
  k <- ncol(txt)

  best <- vapply(seq_along(stats), function(i) {
    x <- num[i, ]
    if (all(is.na(x)) || length(unique(x[!is.na(x)])) < 2) return(NA_real_)
    if (stats[i] %in% cmp_lower_is_better) min(x, na.rm = TRUE) else max(x, na.rm = TRUE)
  }, numeric(1))

  tbl <- data.frame(Stats = stats, txt, stringsAsFactors = FALSE)
  names(tbl) <- c("Stats", paste0("p", seq_len(k)))

  player_col <- function(j) {
    colDef(
      name = labels[j], align = "center", minWidth = 150,
      class = function(value, index) {
        a <- num[index, j]
        if (!is.na(best[index]) && !is.na(a) && a == best[index]) "lmb-num lmb-better" else "lmb-num"
      }
    )
  }

  columns <- c(
    list(Stats = colDef(name = "Estadística", align = "left", minWidth = 110, sticky = "left",
                        header = function(value) value,
                        cell = function(value) glossary_header(value, value),
                        style = list(fontWeight = 600, color = lmb_pal$muted))),
    stats::setNames(lapply(seq_len(k), player_col), paste0("p", seq_len(k)))
  )

  reactable(
    tbl,
    columns = columns,
    pagination = FALSE,
    bordered = TRUE,
    highlight = TRUE,
    sortable = FALSE,
    class = "lmb-table"
  )
}

playerComparisonServer <- function(id) {

  moduleServer(id, function(input, output, session) {

    season_choices <- function(player_id, kind) {
      if (!is_active_filter(player_id)) return(character(0))
      s <- get_player_seasons(player_id, kind)
      stats::setNames(paste(s$season, s$team, sep = "|"), paste(season_label(s$season), "·", s$team))
    }

    split_season <- function(x) strsplit(x, "|", fixed = TRUE)[[1]]

    # One comparison side (hitters or pitchers) with CMP_SLOTS player slots
    setup_side <- function(kind, prefix, season_fn, career_fn) {
      idx <- get_player_index(kind)
      labels <- sprintf("%s (%s-%s)", idx$name, idx$first_year, idx$last_year)
      p_ids <- paste0(prefix, "_p", seq_len(CMP_SLOTS))
      s_ids <- paste0(prefix, "_s", seq_len(CMP_SLOTS))
      mode_id <- paste0(prefix, "_mode")

      for (p in p_ids) update_player_search(session, p, labels, idx$player_id)

      for (i in seq_len(CMP_SLOTS)) local({
        p <- p_ids[i]; s <- s_ids[i]
        observeEvent(input[[p]], {
          ch <- season_choices(input[[p]], kind)
          updateSelectInput(session, s, choices = ch,
                            selected = if (length(ch)) ch[[1]] else character(0))
        }, ignoreInit = TRUE)
      })

      # Filled slots: player id and, in season mode, "season|team"
      picks <- reactive({
        career <- identical(input[[mode_id]], "career")
        out <- lapply(seq_len(CMP_SLOTS), function(i) {
          pid <- input[[p_ids[i]]]
          if (!is_active_filter(pid)) return(NULL)
          if (career) return(list(id = pid, season = NULL))
          st <- input[[s_ids[i]]]
          if (!is_active_filter(st)) return(NULL)
          list(id = pid, season = st)
        })
        Filter(Negate(is.null), out)
      })

      rows <- reactive({
        pk <- picks()
        career <- identical(input[[mode_id]], "career")
        if (career) {
          df <- do.call(rbind, lapply(pk, function(x) career_fn(x$id)))
          lab <- df$Name
        } else {
          df <- do.call(rbind, lapply(pk, function(x) {
            st <- split_season(x$season)
            season_fn(x$id, st[1], st[2])
          }))
          lab <- sprintf("%s (%s · %s)", df$Name, season_label(df$Year), df$Team)
        }
        list(df = df, labels = make.unique(lab, sep = " #"))
      })

      output[[paste0(prefix, "_table")]] <- renderReactable({
        pk <- picks()
        validate(need(length(pk) >= 2, "Elige al menos dos jugadores (hasta cuatro)."))
        career <- identical(input[[mode_id]], "career")
        ids <- vapply(pk, `[[`, "", "id")
        keys <- if (career) ids else vapply(pk, `[[`, "", "season")
        validate(need(!anyDuplicated(paste(ids, keys)),
                      if (career) "Hay un jugador repetido: elige jugadores distintos."
                      else "Hay una temporada repetida: elige otra temporada o jugador."))
        r <- rows()
        req(nrow(r$df) == length(pk))
        stats <- cmp_stats[[paste(prefix, if (career) "career" else "season", sep = "_")]]
        cmp_table(r$df, stats, r$labels)
      })
    }

    setup_side("hitting",  "hit", get_hitter_season_line,  get_hitter_career)
    setup_side("pitching", "pit", get_pitcher_season_line, get_pitcher_career)
  })
}
