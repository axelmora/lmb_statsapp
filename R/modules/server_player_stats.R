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

    sticky_border <- list(borderRight = "1px solid var(--rt-border-color, #eee)")

    render_stats_table <- function(data, sort_col = NULL) {
      default_sorted <- if (!is.null(sort_col) && sort_col %in% names(data)) {
        setNames(list("desc"), sort_col)
      } else {
        list()
      }

      columns <- stat_col_defs(data)
      columns$Name <- colDef(sticky = "left", width = 200,
                             style = sticky_border, headerStyle = sticky_border)
      columns$Team <- colDef(sticky = "left",
                             style = sticky_border, headerStyle = sticky_border)
      if (all(c("IP", "Outs") %in% names(data))) columns$IP <- ip_col_def(data)
      for (col in intersect(hidden_cols, names(data))) columns[[col]] <- colDef(show = FALSE)

      reactable(
        data,
        sortable       = TRUE,
        highlight      = TRUE,
        striped        = TRUE,
        compact        = TRUE,
        height         = 640,
        defaultPageSize = 25,
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(25, 50, 100, 200, 500),
        resizable      = TRUE,
        defaultSorted  = default_sorted,
        defaultColDef  = colDef(
          minWidth = 60,
          footer = function(values, name) {
            htmltools::div(name, style = list(fontWeight = 600))
          }
        ),
        columns = columns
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

      # OPS as default sort for hitting
      sort_col <- if (name == "hit") "OPS" else NULL

      output[[output_id]] <- renderReactable({
        render_stats_table(filtered_data(), sort_col = sort_col)
      })
    })
  })
}
