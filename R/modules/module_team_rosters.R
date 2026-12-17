# R/modules/module_team_rosters.R
ui_rosters <- function(id) {
  ns <- NS(id)
  lmb_card(NULL, reactableOutput(ns("rosters_table")))
}

server_rosters <- function(id, rosters_data, filters) {
  moduleServer(id, function(input, output, session) {
    output$rosters_table <- renderReactable({
      req(filters$team())
      df <- rosters_data
      if (filters$team() != "All") df <- df %>% filter(Team == filters$team())
      reactable(df,
                searchable = TRUE,
                sortable = TRUE,
                groupBy = "position_group",
                highlight      = TRUE,
                striped        = TRUE,
                compact        = TRUE,
                defaultPageSize = 25,
                columns = list(
                  Number = colDef(minWidth = 70),
                  Name = colDef(minWidth = 180),
                  Team = colDef(minWidth = 190),
                  `Birth Country` = colDef(minWidth = 160)
                )
      )
    })
  })
}
