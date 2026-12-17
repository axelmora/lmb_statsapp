# ======================================================
# Player Comparison - UI Module
# ======================================================

# Bloque reutilizable: dos jugadores lado a lado + modo de comparación
.cmp_block <- function(ns, kind, mode_id, p1, p2, s1, s2, table_id, label) {
  mode_cond <- sprintf("input['%s'] == 'season'", ns(mode_id))

  col_for <- function(num, p_id, s_id) {
    div(
      class = "lmb-vs-col",
      h6(paste(label, num)),
      selectizeInput(
        ns(p_id), NULL, choices = NULL, width = "100%",
        options = list(placeholder = "Escribe un nombre...")
      ),
      conditionalPanel(
        condition = mode_cond,
        selectInput(ns(s_id), "Temporada", choices = NULL, width = "100%")
      )
    )
  }

  tagList(
    lmb_toolbar(
      lmb_field(
        radioButtons(
          ns(mode_id), "Modo",
          choices = c("Una temporada" = "season", "Carrera" = "career"),
          selected = "season", inline = TRUE
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      col_for(1, p1, s1),
      col_for(2, p2, s2)
    ),
    div(style = "height: 0.7rem;"),
    lmb_card(NULL, reactableOutput(ns(table_id)))
  )
}

playerComparisonUI <- function(id) {
  ns <- NS(id)

  bslib::navset_pill(
    id = ns("comparison_tabs"),

    bslib::nav_panel(
      "Bateadores",
      .cmp_block(ns, "hit", "hitter_mode", "player1", "player2",
                 "season1", "season2", "hitter_comparison_table", "Bateador")
    ),

    bslib::nav_panel(
      "Pitchers",
      .cmp_block(ns, "pit", "pitcher_mode", "pitcher1", "pitcher2",
                 "pitcher_season1", "pitcher_season2",
                 "pitcher_comparison_table", "Pitcher")
    )
  )
}
