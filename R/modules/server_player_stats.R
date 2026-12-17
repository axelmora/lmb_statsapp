# ======================================================
# Player Stats - Server
# ======================================================
server_player_stats <- function(id, filters) {
  moduleServer(id, function(input, output, session) {

    fetchers <- list(
      hit = get_player_hitting,
      pit = get_player_pitching,
      fie = get_player_fielding
    )

    # Columns kept for joins/formatting but never shown
    hidden_cols <- c("PlayerId", "team_id", "dRPW", "rpL", "Qualified", "cFIP", "PosAdj",
                     "Replacement", "DRS_proxy", "IP_display", "Outs")

    metrics_for <- c(hit = "hitting", pit = "pitching", fie = NA)
    sort_for    <- c(hit = "OPS", pit = "mWAR", fie = "mWAR")

    render_stats_table <- function(data, name) {
      sort_col <- sort_for[[name]]
      lmb_table(
        data,
        sticky   = c("Year", "Name"),
        hidden   = hidden_cols,
        metrics  = if (is.na(metrics_for[[name]])) NULL else metrics_for[[name]],
        outs_col = "Outs",
        default_sorted = if (sort_col %in% names(data)) stats::setNames(list("desc"), sort_col),
        columns  = list(Year = list(minWidth = 64), Team = list(minWidth = 62))
      )
    }

    lapply(names(fetchers), function(name) {
      output_id <- paste0("player_", name, "_table")

      filtered_data <- reactive({
        req(filters$season(), filters$team_player(), filters$qualified_filter())
        fetchers[[name]](
          season    = filters$season(),
          team_id   = filters$team_player(),
          qualified = filters$qualified_filter()
        )
      }) |>
        bindCache(snapshot_key(), name, filters$season(), filters$team_player(),
                  filters$qualified_filter())

      output[[output_id]] <- renderReactable({
        render_stats_table(filtered_data(), name)
      })
    })
  })
}
