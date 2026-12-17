ui_team_stats <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("team_stat_tabs"),
    bslib::nav_panel("Bateo",   lmb_card(NULL, reactableOutput(ns("hitting_table")), lmb_pct_legend())),
    bslib::nav_panel("Pitcheo", lmb_card(NULL, reactableOutput(ns("pitching_table")), lmb_pct_legend())),
    bslib::nav_panel("Fildeo",  lmb_card(NULL, reactableOutput(ns("fielding_table"))))
  )
}
