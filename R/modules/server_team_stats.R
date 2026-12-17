# R/modules/server_team_stats.R
server_team_stats <- function(id, filters) {
  moduleServer(id, function(input, output, session) {

    fetchers <- list(
      hitting  = get_team_hitting,
      pitching = get_team_pitching,
      fielding = get_team_fielding
    )

    hidden_cols <- c("team_id", "abbreviation", "IP_display", "Year")

    render_team_table <- function(df) {
      columns <- stat_col_defs(df)
      columns$Team <- colDef(sticky = "left",
                             style = list(borderRight = "1px solid #eee"),
                             headerStyle = list(borderRight = "1px solid #eee"),
                             width = 230)
      # Team pitching publishes outs as "O"
      if (all(c("IP", "O") %in% names(df))) columns$IP <- ip_col_def(df, outs_col = "O")
      for (col in intersect(hidden_cols, names(df))) columns[[col]] <- colDef(show = FALSE)

      reactable(df,
                sortable = TRUE,
                highlight      = TRUE,
                striped        = TRUE,
                compact        = TRUE,
                defaultPageSize = 20,
                defaultColDef  = colDef(minWidth = 65),
                columns = columns
      )
    }

    lapply(names(fetchers), function(name) {
      data <- reactive({
        req(filters$team(), filters$season())
        fetchers[[name]](season = filters$season(), team_id = filters$team())
      }) |>
        bindCache(snapshot_key(), name, filters$season(), filters$team())

      output[[paste0(name, "_table")]] <- renderReactable(render_team_table(data()))
    })
  })
}
