# R/modules/server_team_stats.R
server_team_stats <- function(id, filters) {
  moduleServer(id, function(input, output, session) {

    fetchers <- list(
      hitting  = get_team_hitting,
      pitching = get_team_pitching,
      fielding = get_team_fielding
    )

    hidden_cols <- c("team_id", "abbreviation", "IP_display", "Year")
    metrics_for <- c(hitting = "team_hitting", pitching = "team_pitching", fielding = NA)

    # Team pitching publishes outs as "O"
    render_team_table <- function(df, name) {
      lmb_table(
        df,
        sticky   = c("Season", "Team"),
        hidden   = hidden_cols,
        metrics  = if (is.na(metrics_for[[name]])) NULL else metrics_for[[name]],
        outs_col = "O",
        page_size = 50,
        columns  = list(Team = list(minWidth = 210), Season = list(minWidth = 64))
      )
    }

    lapply(names(fetchers), function(name) {
      data <- reactive({
        req(filters$team(), filters$season())
        fetchers[[name]](season = filters$season(), team_id = filters$team())
      }) |>
        bindCache(snapshot_key(), name, filters$season(), filters$team())

      output[[paste0(name, "_table")]] <- renderReactable(render_team_table(data(), name))
    })
  })
}
