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

server_guts <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    guts <- reactive(get_guts()) |> bindCache(snapshot_key())
    pf   <- reactive(get_park_factors(season)) |> bindCache(snapshot_key(), season)

    output$pf_dt <- renderDT({
      p <- pf()
      p$team_id <- NULL
      names(p)[names(p) == "abbreviation"] <- "Team"
      names(p)[names(p) == "full_name"]    <- "Team Full Name"
      names(p)[names(p) == "avg_5"]        <- "Prom. simple 5 temporadas"
      lmb_dt(p, page_length = 20, escape = FALSE)
    })

    output$woba_fip_dt <- renderDT({
      lmb_dt(guts()) %>%
        formatRound(columns = 2:11, digits = 3)
    })
  })
}
