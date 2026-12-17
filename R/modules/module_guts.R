ui_guts <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("guts_tabs"),
    bslib::nav_panel("Guts (constantes)",
                     lmb_card(NULL, DTOutput(ns("woba_fip_dt")))),
    bslib::nav_panel("Park Factors",
                     lmb_card(NULL, DTOutput(ns("pf_dt"))))
  )
}

server_guts <- function(id, guts_data, pf_data) {
  moduleServer(id, function(input, output, session) {
    output$pf_dt <- renderDT({
      lmb_dt(pf_data, page_length = 20, escape = FALSE)
    })

    output$woba_fip_dt <- renderDT({
      lmb_dt(guts_data) %>%
        formatRound(columns = 2:11, digits = 3)
    })
  })
}
