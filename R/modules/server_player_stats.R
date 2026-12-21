# ======================================================
# Player Stats - Server
# Filters come from the shared filter state; the module adds the column
# view, the accent-insensitive name search and the CSV of the shown view.
# ======================================================
server_player_stats <- function(id, filters) {
  moduleServer(id, function(input, output, session) {

    groups <- list(
      hit = list(kind = "player_hitting",  metrics = "hitting",  sort = "OPS",
                 fetch = function(f) get_player_hitting(season = f$season, team_id = f$team,
                                                        position = f$position, min_level = f$min_level)),
      pit = list(kind = "player_pitching", metrics = "pitching", sort = "mWAR",
                 fetch = function(f) get_player_pitching(season = f$season, team_id = f$team,
                                                         min_level = f$min_level)),
      fie = list(kind = "player_fielding", metrics = NULL,       sort = "INN",
                 fetch = function(f) get_player_fielding(season = f$season, team_id = f$team,
                                                         position = f$position, min_level = f$min_level))
    )

    current_filters <- reactive({
      req(filters$season(), filters$team(), filters$position(), filters$min_level())
      list(season = filters$season(), team = filters$team(),
           position = filters$position(), min_level = filters$min_level())
    })

    search <- debounce(reactive(input$search %||% ""), 300)

    # Fielding has no "Valor" view: show its advanced one instead
    view_for <- function(name) {
      v <- input$view %||% "basic"
      if (v %in% names(COLUMN_VIEWS[[groups[[name]]$kind]])) v else "advanced"
    }

    shown <- lapply(stats::setNames(names(groups), names(groups)), function(name) {
      g <- groups[[name]]
      raw <- reactive(g$fetch(current_filters())) |>
        bindCache(snapshot_key(), name, current_filters())
      reactive(apply_view(filter_by_name(raw(), search()), g$kind, view_for(name)))
    })

    lapply(names(groups), function(name) {
      g <- groups[[name]]
      output[[paste0("player_", name, "_table")]] <- renderReactable({
        data <- shown[[name]]()
        lmb_table(
          data,
          sticky   = c("Year", "Name"),
          hidden   = SUPPORT_COLS,
          metrics  = g$metrics,
          outs_col = "Outs",
          default_sorted = if (g$sort %in% names(data)) stats::setNames(list("desc"), g$sort),
          columns  = list(Year = list(minWidth = 64), Team = list(minWidth = 62))
        )
      })
    })

    output$download <- downloadHandler(
      filename = function() {
        name <- input$player_tabs %||% "hit"
        csv_name(c(hit = "bateo", pit = "pitcheo", fie = "fildeo")[[name]],
                 season_label(filters$season()), view_labels[[view_for(name)]])
      },
      content = function(file) {
        name <- input$player_tabs %||% "hit"
        write_view_csv(shown[[name]](), file, outs_col = "Outs")
      }
    )

    # Active stats group (for the shareable URL)
    reactive(input$player_tabs)
  })
}
