# ======================================================
# Team filter bar: season and team, shared with the player filters
# through the same state (see mod_player_filters.R).
# ======================================================

# season_condition: optional JS expression (e.g. "input.team_sub == 'stats'")
# to show the season selector only in the sub-pages where it applies.
teamFiltersUI <- function(id, season_condition = NULL) {
  ns <- NS(id)

  season_input <- selectInput(ns("season"), "Temporada", choices = NULL)

  lmb_toolbar(
    if (is.null(season_condition)) {
      lmb_field(season_input)
    } else {
      conditionalPanel(condition = season_condition, lmb_field(season_input))
    },
    lmb_field(selectInput(ns("team"), "Equipo", choices = NULL)),
    div(class = "lmb-toolbar-actions", reset_button(ns("reset")))
  )
}

teamFiltersServer <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    setup_season_team(input, session, state, "team")

    observeEvent(input$reset, {
      d <- filter_defaults()
      state$season <- d$season
      state$team <- d$team
    })

    list(
      season = reactive(state$season),
      team   = reactive(state$team)
    )
  })
}
