# =============================================================================
#  mod_team_comparison.R
#  Module: Team Stats Comparison — X (Pitching) vs Y (Hitting), colored by wPct
#  Logos are drawn via ggimage from www/img/logos_<league>/ (get_logos())
# =============================================================================

# ---------------------------------------------------------------------------
# Column lists (excludes row indices, keys, count/rank columns)
# ---------------------------------------------------------------------------
hitting_vars <- c(
  "R", 
  "BB", "HBP", "K",
  "GO", "AO", "GO/AO", "AB/HR",
  "AVG", "OBP", "SLG", "OPS", "BABIP", "ISO",
  "K%", "BB%", "wOBA", "wRAA", "wRC", "wRC+"
)

pitching_vars <- c(
  "R", "BB", "HBP",
  "K", 
  "GO", "AO", "GO/AO",
  "ERA", "WHIP", "FIP", "pFIP",
  "P/INN", "K/BB", "K/9", "W/9", "H/9", "R/9", "HR/9",
  "K%", "BB%", "K-BB%", "ERA-", "FIP-", "pFIP-"
)

# Stats where LOWER is better (used to flip axis label hints and quadrant labels)
pitching_lower_is_better <- c(
  "ERA", "WHIP", "FIP", "pFIP", "ERA-", "FIP-", "pFIP-",
  "H", "HR", "ER", "R", "BB", "HBP", "WP", "BK",
  "H/9", "R/9", "HR/9", "BB%", "W/9"
)

hitting_higher_is_better <- c(
  "PA", "AB", "H", "1B", "2B", "3B", "HR", "R", "RBI",
  "BB", "SB", "TB", "GO",          # counting stats — more is generally better
  "AVG", "OBP", "SLG", "OPS", "BABIP", "ISO",
  "BB%", "wOBA", "wRAA", "wRC", "wRC+",           # K%: lower is better for hitters
  "BaseRuns", "BaseRuns_diff", "SB%", "K/BB"
)

# =============================================================================
#  UI
# =============================================================================
teamComparisonUI <- function(id) {
  ns <- NS(id)

  tagList(
    lmb_toolbar(
      lmb_field(selectInput(ns("season"), "Temporada", choices = NULL)),
      lmb_field(selectInput(
        ns("hit_var"), "Bateo (eje Y)",
        choices = hitting_vars, selected = "OPS"
      )),
      lmb_field(selectInput(
        ns("pit_var"), "Pitcheo (eje X)",
        choices = pitching_vars, selected = "ERA"
      )),
      lmb_field(sliderInput(
        ns("logo_size"), "Tamaño de logos",
        min = 0.02, max = 0.12, value = 0.06, step = 0.01
      ))
    ),
    lmb_card(NULL, plotOutput(ns("scatter_plot"), height = "620px"), full_screen = TRUE)
  )
}

# =============================================================================
#  Server
# =============================================================================
# Push apart labels whose boxes overlap (in units relative to the axes).
# Only the y position moves, so the label stays under its team's logo.
dodge_labels <- function(x, y, x_range, y_range, w = 0.05, h = 0.045, iter = 60) {
  if (!length(y) || x_range <= 0 || y_range <= 0) return(y)
  nx <- x / x_range
  ny <- y / y_range
  for (k in seq_len(iter)) {
    moved <- FALSE
    for (i in seq_along(ny)) for (j in seq_along(ny)) {
      if (j <= i) next
      if (abs(nx[i] - nx[j]) < w && abs(ny[i] - ny[j]) < h) {
        push <- (h - abs(ny[i] - ny[j])) / 2 + 1e-4
        if (ny[i] >= ny[j]) { ny[i] <- ny[i] + push; ny[j] <- ny[j] - push }
        else                { ny[i] <- ny[i] - push; ny[j] <- ny[j] + push }
        moved <- TRUE
      }
    }
    if (!moved) break
  }
  ny * y_range
}

teamComparisonServer <- function(id) {

  moduleServer(id, function(input, output, session) {
    league <- league_info()$code

    seasons <- get_seasons("team")
    updateSelectInput(session, "season", choices = season_choices(seasons), selected = seasons[1])
    logos <- get_logos()

    # -------------------------------------------------------------------------
    # Build the analysis data frame for the selected season
    # -------------------------------------------------------------------------
    team_analyze <- reactive({
      season  <- input$season
      hit_col <- input$hit_var
      pit_col <- input$pit_var
      req(season, hit_col, pit_col)

      hit <- get_team_hitting(season)
      pit <- get_team_pitching(season)
      std <- get_standings(season, scope = "league")

      hit_sel <- hit[, c("team_id", "abbreviation", hit_col)]
      pit_sel <- pit[, c("team_id", pit_col)]
      names(hit_sel)[3] <- "hit_stat"
      names(pit_sel)[2] <- "pit_stat"

      hit_sel |>
        inner_join(pit_sel, by = "team_id") |>
        left_join(std[, c("team_id", "pct")], by = "team_id") |>
        left_join(logos, by = "team_id") |>
        rename(Team_label = abbreviation, wPct = pct) |>
        mutate(hit_stat = as.numeric(hit_stat), pit_stat = as.numeric(pit_stat)) |>
        filter(!is.na(hit_stat), !is.na(pit_stat))
    }) |>
      bindCache(snapshot_key(), input$season, input$hit_var, input$pit_var)
    
    # -------------------------------------------------------------------------
    # Quadrant label helpers
    # -------------------------------------------------------------------------
    quadrant_labels <- reactive({
      pit_col <- input$pit_var
      hit_col <- input$hit_var
      
      pit_low  <- pit_col %in% pitching_lower_is_better   # lower x = better pitching
      hit_high <- hit_col %in% hitting_higher_is_better   # higher y = better hitting
      
      if (pit_low && hit_high) {
        list(
          top_left     = list(label = "Equipos fuertes",             color = lmb_pal$good, face = "bold"),
          top_right    = list(label = "Gran ofensiva,\npitcheo débil", color = lmb_pal$accent_dark, face = "italic"),
          bot_left     = list(label = "Gran pitcheo,\nofensiva débil", color = lmb_pal$accent_dark, face = "italic"),
          bot_right    = list(label = "Equipos débiles",               color = lmb_pal$bad,       face = "bold")
        )
      } else if (!pit_low && hit_high) {
        list(
          top_left     = list(label = "Buena ofensiva,\npitcheo bajo", color = lmb_pal$accent_dark, face = "italic"),
          top_right    = list(label = "Equipos fuertes",             color = lmb_pal$good, face = "bold"),
          bot_left     = list(label = "Equipos débiles",               color = lmb_pal$bad,       face = "bold"),
          bot_right    = list(label = "Pitcheo alto,\nofensiva débil", color = lmb_pal$accent_dark, face = "italic")
        )
      } else if (pit_low && !hit_high) {
        list(
          top_left     = list(label = "Gran pitcheo,\nbateo alto",   color = lmb_pal$accent_dark, face = "italic"),
          top_right    = list(label = "Equipos débiles",               color = lmb_pal$bad,       face = "bold"),
          bot_left     = list(label = "Equipos fuertes",             color = lmb_pal$good, face = "bold"),
          bot_right    = list(label = "Gran ofensiva,\npitcheo débil",     color = lmb_pal$accent_dark, face = "italic")
        )
      } else {
        list(
          top_left     = list(label = "Equipos débiles",               color = lmb_pal$bad,       face = "bold"),
          top_right    = list(label = "Stat alta,\npitcheo débil",color = lmb_pal$accent_dark, face = "italic"),
          bot_left     = list(label = "Buen pitcheo,\nbateo bajo", color = lmb_pal$accent_dark, face = "italic"),
          bot_right    = list(label = "Equipos fuertes",             color = lmb_pal$good, face = "bold")
        )
      }
    })
    
    # -------------------------------------------------------------------------
    # Axis direction labels
    # -------------------------------------------------------------------------
    axis_labels <- reactive({
      pit_col <- input$pit_var
      hit_col <- input$hit_var
      
      x_hint <- if (pit_col %in% pitching_lower_is_better) " (menor = mejor)" else " (mayor = mejor)"
      y_hint <- if (hit_col %in% hitting_higher_is_better) " (mayor = mejor)" else " (menor = mejor)"
      
      list(
        x = paste0(pit_col, " del equipo", x_hint),
        y = paste0(hit_col, " del equipo", y_hint)
      )
    })
    
    # -------------------------------------------------------------------------
    # Render the plot
    # -------------------------------------------------------------------------
    output$scatter_plot <- renderPlot({
      df   <- team_analyze()
      req(nrow(df) > 0)

      # Scale text down on narrow screens (phones) so labels stay legible
      plot_width <- session$clientData[[paste0("output_", session$ns("scatter_plot"), "_width")]]
      k <- if (!is.null(plot_width) && plot_width < 600) 0.7 else 1
      
      ql   <- quadrant_labels()
      al   <- axis_labels()
      
      mean_x <- mean(df$pit_stat, na.rm = TRUE)
      mean_y <- mean(df$hit_stat, na.rm = TRUE)
      
      x_min <- min(df$pit_stat, na.rm = TRUE)
      x_max <- max(df$pit_stat, na.rm = TRUE)
      y_min <- min(df$hit_stat, na.rm = TRUE)
      y_max <- max(df$hit_stat, na.rm = TRUE)
      
      logo_sz <- input$logo_size
      
      # y-range used to convert logo_size (proportion of width) to data-unit offset
      y_range   <- diff(range(df$hit_stat, na.rm = TRUE))
      x_range   <- diff(range(df$pit_stat, na.rm = TRUE))
      # logo height in data units (approximate: assume square logo, width ~ logo_sz * x_range)
      logo_offset <- logo_sz * x_range * 0.05   # shifts logo centre above the text baseline
      
      # Labels sit under each logo; labels that would overlap are pushed apart
      # vertically (simple dodge, no extra package).
      df$label_y <- dodge_labels(df$pit_stat, df$hit_stat - y_range * 0.025,
                                 x_range, y_range)

      p <- ggplot(df, aes(x = pit_stat, y = hit_stat, label = Team_label)) +
        
        # Colored quadrants
        annotate("rect", xmin = -Inf, xmax = mean_x, ymin = mean_y, ymax = Inf, fill = lmb_pal$good_soft, alpha = 0.6) +
        annotate("rect", xmin = mean_x, xmax = Inf,  ymin = mean_y, ymax = Inf, fill = lmb_pal$warn_soft, alpha = 0.6) +
        annotate("rect", xmin = -Inf, xmax = mean_x, ymin = -Inf,   ymax = mean_y, fill = lmb_pal$warn_soft, alpha = 0.6) +
        annotate("rect", xmin = mean_x, xmax = Inf,  ymin = -Inf,   ymax = mean_y, fill = lmb_pal$bad_soft, alpha = 0.6) +
        
        # Team abbreviation under its logo (drawn first, at the data point)
        geom_text(aes(y = label_y), color = lmb_pal$fg,
                  size = 3.3 * k, fontface = "bold", check_overlap = FALSE) +
        
        # Team logos in original colors, centred above the abbreviation
        # (teams without a logo, e.g. defunct franchises, keep only their label)
        ggimage::geom_image(data = df[!is.na(df$logo), ],
                            aes(y = hit_stat + logo_offset, image = logo),
                            size = logo_sz, by = "width", inherit.aes = TRUE) +
        
        # Reference lines
        geom_vline(xintercept = mean_x, linetype = "dashed", color = lmb_pal$line) +
        geom_hline(yintercept = mean_y, linetype = "dashed", color = lmb_pal$line) +
        
        # Quadrant annotations
        annotate("text",
                 x = x_min, y = y_max,
                 label    = ql$top_left$label,
                 hjust = 0, vjust = 1.5,
                 fontface = ql$top_left$face,
                 color    = ql$top_left$color,
                 size = 3.5 * k) +
        annotate("text",
                 x = x_max, y = y_max,
                 label    = ql$top_right$label,
                 hjust = 1, vjust = 1.5,
                 fontface = ql$top_right$face,
                 color    = ql$top_right$color,
                 size = 3.5 * k) +
        annotate("text",
                 x = x_min, y = y_min,
                 label    = ql$bot_left$label,
                 hjust = 0, vjust = -0.5,
                 fontface = ql$bot_left$face,
                 color    = ql$bot_left$color,
                 size = 3.5 * k) +
        annotate("text",
                 x = x_max, y = y_min,
                 label    = ql$bot_right$label,
                 hjust = 1, vjust = -0.5,
                 fontface = ql$bot_right$face,
                 color    = ql$bot_right$color,
                 size = 3.5 * k) +
        
        # Labels
        labs(
          title    = if (k < 1) paste0(input$pit_var, " vs ", input$hit_var)
                     else paste0("Equipos ", league, ": ", input$pit_var, " vs ", input$hit_var),
          subtitle = "Líneas punteadas = promedio de la liga",
          x        = al$x,
          y        = al$y
        ) +
        theme_lmb(base_size = 13 * k)
      
      p
    }, bg = "transparent", res = 110)
  })
}