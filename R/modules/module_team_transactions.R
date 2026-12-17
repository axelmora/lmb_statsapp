# Transactions: v3 file (decision D7, Gold has no transactions yet).

ui_transactions <- function(id) {
  ns <- NS(id)
  lmb_card(
    NULL,
    p(class = "lmb-note",
      "Fuente: transacciones del ETL anterior (v3). El ETL nuevo aún no las publica."),
    reactableOutput(ns("transactions_table"))
  )
}

server_transactions <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    data <- reactive({
      req(filters$team())
      get_transactions(team_id = filters$team())
    }) |>
      bindCache(snapshot_key(), filters$team())

    output$transactions_table <- renderReactable({
      lmb_table(
        data(),
        sticky = "Date", hidden = "team_id", searchable = TRUE,
        default_sorted = list(Date = "desc"),
        columns = list(
          Team = list(minWidth = 190), `Player Name` = list(minWidth = 170),
          Description = list(minWidth = 420)
        )
      )
    })
  })
}
