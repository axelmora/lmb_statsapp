# ======================================================
# Team Stats - UI
# Teams have no WPA/LI in Gold: the third view is the league ranking.
# ======================================================
ui_team_stats <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "lmb-table-tools",
      radioButtons(ns("view"), NULL, choices = view_choices("team_hitting"),
                   selected = "basic", inline = TRUE),
      downloadButton(ns("download"), "CSV", class = "btn-outline-primary btn-sm",
                     title = "Descargar la vista filtrada")
    ),
    bslib::navset_pill(
      id = ns("team_stat_tabs"),
      bslib::nav_panel("Bateo",   value = "hitting",
                       lmb_card(NULL, reactableOutput(ns("hitting_table")), lmb_pct_legend())),
      bslib::nav_panel("Pitcheo", value = "pitching",
                       lmb_card(NULL, reactableOutput(ns("pitching_table")), lmb_pct_legend())),
      bslib::nav_panel("Fildeo",  value = "fielding",
                       lmb_card(NULL, reactableOutput(ns("fielding_table")),
                                p(class = "lmb-note mt-2", "Fildeo tiene una sola vista.")))
    )
  )
}
