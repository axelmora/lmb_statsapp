# ======================================================
# Player Comparison - UI Module (2 to 4 players)
# ======================================================

CMP_SLOTS <- 4

# One comparison block (hitters or pitchers): mode, up to four player slots
# (the last two optional) and the table.
.cmp_block <- function(ns, prefix, label) {
  mode_id <- paste0(prefix, "_mode")
  mode_cond <- sprintf("input['%s'] == 'season'", ns(mode_id))

  slot <- function(i) {
    div(
      class = "lmb-vs-col",
      h6(if (i <= 2) paste(label, i) else paste(label, i, "(opcional)")),
      player_search_input(ns(paste0(prefix, "_p", i))),
      conditionalPanel(
        condition = mode_cond,
        selectInput(ns(paste0(prefix, "_s", i)), "Temporada", choices = NULL, width = "100%")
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
    bslib::layout_column_wrap(width = "220px", fill = FALSE, !!!lapply(seq_len(CMP_SLOTS), slot)),
    div(class = "lmb-gap"),
    lmb_card(NULL,
             p(class = "lmb-note mb-2",
               "▲ mejor valor de la fila (en ERA, WHIP, FIP y BB% menos es mejor). ",
               "En carrera, las tasas se recalculan con los componentes de todas sus temporadas."),
             reactableOutput(ns(paste0(prefix, "_table"))))
  )
}

playerComparisonUI <- function(id) {
  ns <- NS(id)

  bslib::navset_pill(
    id = ns("comparison_tabs"),
    bslib::nav_panel("Bateadores", value = "hit", .cmp_block(ns, "hit", "Bateador")),
    bslib::nav_panel("Pitchers",   value = "pit", .cmp_block(ns, "pit", "Pitcher"))
  )
}
