ui_guts <- function(id) {
  ns <- NS(id)
  bslib::navset_pill(
    id = ns("guts_tabs"),
    bslib::nav_panel("Guts (constantes)",
                     lmb_card(NULL, reactableOutput(ns("woba_fip_dt")))),
    bslib::nav_panel("Park Factors", park_factors_panel(ns))
  )
}

# Park factors that Gold has not measured (LMP: all 100 by ETL decision E2)
# are not shown as if they were measured.
park_factors_panel <- function(ns) {
  if (!league_info()$park_factors_measured) {
    return(lmb_card(NULL, p(
      class = "lmb-note",
      sprintf("En la %s los factores de parque todavía no se miden: por ahora todos valen 100 (neutro). ",
              league_info()$code),
      "Las métricas ajustadas por parque (wRC+, ERA-, FIP- y similares) se calculan sin ajuste de parque.")))
  }
  lmb_card(NULL, reactableOutput(ns("pf_dt")),
           p(class = "lmb-note mt-2",
             "100 = neutral. Promedio simple de las últimas 5 temporadas con dato."))
}

server_guts <- function(id) {
  moduleServer(id, function(input, output, session) {

    season <- get_current_season()
    guts <- reactive(get_guts()) |> bindCache(snapshot_key())
    pf   <- reactive(get_park_factors(season)) |> bindCache(snapshot_key(), season)

    output$pf_dt <- renderReactable({
      p <- pf()
      lmb_table(
        p,
        sticky = c("abbreviation"),
        hidden = "team_id",
        labels = c(abbreviation = "Equipo", full_name = "Nombre",
                   avg_5 = "Prom. 5 temporadas"),
        digits = c(avg_5 = 1),
        default_sorted = list(avg_5 = "desc"),
        columns = list(abbreviation = list(minWidth = 80), full_name = list(minWidth = 220))
      )
    })

    # League constants: weights with 3 decimals
    output$woba_fip_dt <- renderReactable({
      g <- guts()
      num <- names(g)[vapply(g, is.numeric, logical(1))]
      lmb_table(g, sticky = "Season", page_size = 30,
                digits = stats::setNames(rep(3, length(num)), num),
                columns = list(Season = list(minWidth = 90)))
    })
  })
}
