# Transactions: v3 file (decision D7, Gold has no transactions yet).

ui_transactions <- function(id) {
  ns <- NS(id)
  lmb_card(
    NULL,
    p(class = "text-muted small mb-2",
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
      reactable(data(), searchable = TRUE,
                sortable       = TRUE,
                highlight      = TRUE,
                striped        = TRUE,
                compact        = TRUE,
                defaultPageSize = 25,
                columns = list(
                  Date = colDef(minWidth = 90),
                  Type = colDef(minWidth = 130),
                  Team = colDef(minWidth = 190),
                  `Player Name` = colDef(minWidth = 170),
                  Description = colDef(minWidth = 400),
                  team_id = colDef(show = FALSE)
                )
      )
    })
  })
}
