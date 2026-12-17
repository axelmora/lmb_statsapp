# ======================================================
# Player Stats - UI
# ======================================================
ui_player_stats <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("player_tabs"),
    bslib::nav_panel("Bateo",   lmb_card(NULL, reactableOutput(ns("player_hit_table")), lmb_pct_legend())),
    bslib::nav_panel("Pitcheo", lmb_card(NULL, reactableOutput(ns("player_pit_table")), lmb_pct_legend())),
    bslib::nav_panel("Fildeo",  lmb_card(NULL, reactableOutput(ns("player_fie_table"))))
  )
}
