# ======================================================
# Player Stats - UI
# Toolbar (view, name search, CSV) shared by the three tables.
# ======================================================
ui_player_stats <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "lmb-table-tools",
      radioButtons(ns("view"), NULL, choices = view_choices("player_hitting"),
                   selected = "basic", inline = TRUE),
      div(class = "lmb-search",
          textInput(ns("search"), NULL, placeholder = "Buscar jugador (acentos opcionales)")),
      downloadButton(ns("download"), "CSV", class = "btn-outline-primary btn-sm",
                     title = "Descargar la vista filtrada")
    ),
    bslib::navset_pill(
      id = ns("player_tabs"),
      bslib::nav_panel("Bateo",   value = "hit",
                       lmb_card(NULL, reactableOutput(ns("player_hit_table")), lmb_pct_legend())),
      bslib::nav_panel("Pitcheo", value = "pit",
                       lmb_card(NULL, reactableOutput(ns("player_pit_table")), lmb_pct_legend())),
      bslib::nav_panel("Fildeo",  value = "fie",
                       lmb_card(NULL, reactableOutput(ns("player_fie_table")),
                                p(class = "lmb-note mt-2", "Fildeo tiene vistas Básicas y Avanzadas.")))
    )
  )
}
