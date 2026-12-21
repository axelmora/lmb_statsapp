# ======================================================
# Team Stats - Server
# ======================================================
server_team_stats <- function(id, filters) {
  moduleServer(id, function(input, output, session) {

    groups <- list(
      hitting  = list(kind = "team_hitting",  metrics = "team_hitting",  fetch = get_team_hitting),
      pitching = list(kind = "team_pitching", metrics = "team_pitching", fetch = get_team_pitching),
      fielding = list(kind = "team_fielding", metrics = NULL,            fetch = get_team_fielding)
    )

    view_for <- function(name) {
      v <- input$view %||% "basic"
      if (v %in% names(COLUMN_VIEWS[[groups[[name]]$kind]])) v else "basic"
    }

    shown <- lapply(stats::setNames(names(groups), names(groups)), function(name) {
      g <- groups[[name]]
      raw <- reactive({
        req(filters$team(), filters$season())
        g$fetch(season = filters$season(), team_id = filters$team())
      }) |>
        bindCache(snapshot_key(), name, filters$season(), filters$team())
      reactive(apply_view(raw(), g$kind, view_for(name)))
    })

    lapply(names(groups), function(name) {
      g <- groups[[name]]
      output[[paste0(name, "_table")]] <- renderReactable({
        # Team pitching publishes outs as "O"
        lmb_table(
          shown[[name]](),
          sticky   = c("Season", "Team"),
          hidden   = SUPPORT_COLS,
          metrics  = g$metrics,
          outs_col = "O",
          page_size = 50,
          columns  = list(Team = list(minWidth = 210), Season = list(minWidth = 64))
        )
      })
    })

    output$download <- downloadHandler(
      filename = function() {
        name <- input$team_stat_tabs %||% "hitting"
        csv_name("equipos", c(hitting = "bateo", pitching = "pitcheo", fielding = "fildeo")[[name]],
                 season_label(filters$season()), view_labels[[view_for(name)]])
      },
      content = function(file) {
        name <- input$team_stat_tabs %||% "hitting"
        write_view_csv(shown[[name]](), file, outs_col = "O")
      }
    )
  })
}
