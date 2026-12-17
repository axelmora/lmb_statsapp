ui_transactions <- function(id) {
  ns <- NS(id)
  lmb_card(NULL, reactableOutput(ns("transactions_table")))
}

server_transactions <- function(id, trans_data, filters) {
  moduleServer(id, function(input, output, session) {
    output$transactions_table <- renderReactable({
      req(filters$team())
      df <- trans_data
      if (filters$team() != "All") df <- df %>% filter(Team == filters$team())
      reactable(df, searchable = TRUE,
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
                  Description = colDef(minWidth = 400)
                )
      )
    })
  })
}
