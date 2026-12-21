# ======================================================
# Shared filters (season, team, position, minimum sample)
# One state per session (new_filter_state) is shared by the player and team
# filter bars, so a season or team chosen in one page carries to the others.
# Team values are team_id; "All" means no filter.
# ======================================================

filter_defaults <- function() {
  list(season = get_seasons("player")[1], team = "All", position = "All", min_level = "qual")
}

new_filter_state <- function() do.call(shiny::reactiveValues, filter_defaults())

position_choices <- c("Todas" = "All", "C" = "C", "1B" = "1B", "2B" = "2B", "3B" = "3B",
                      "SS" = "SS", "LF" = "LF", "CF" = "CF", "RF" = "RF", "DH" = "DH")

min_level_choices <- c(
  "Calificados" = "qual",
  "Todos" = "all",
  "50 PA · 15 IP · 100 INN" = "low",
  "100 PA · 30 IP · 300 INN" = "mid",
  "200 PA · 60 IP · 600 INN" = "high"
)

# Keep an input and a state field in step (both directions).
sync_with_state <- function(input, session, state, key, input_id, update) {
  observeEvent(input[[input_id]], {
    if (!identical(input[[input_id]], state[[key]])) state[[key]] <- input[[input_id]]
  })
  observeEvent(state[[key]], {
    if (!identical(input[[input_id]], state[[key]])) update(state[[key]])
  })
}

# Seasons and teams (teams depend on the season; an unknown team falls back to "All").
setup_season_team <- function(input, session, state, scope) {
  seasons <- get_seasons(scope)
  updateSelectInput(session, "season", choices = c("Todas" = "All", season_choices(seasons)),
                    selected = isolate(state$season))
  sync_with_state(input, session, state, "season", "season",
                  function(v) updateSelectInput(session, "season", selected = v))

  observeEvent(state$season, {
    season <- if (identical(state$season, "All")) NULL else state$season
    choices <- c("Todos" = "All", team_choices(season))
    team <- if (state$team %in% choices) state$team else "All"
    if (!identical(team, state$team)) state$team <- team
    updateSelectInput(session, "team", choices = choices, selected = team)
  })
  observeEvent(input$team, {
    if (!identical(input$team, state$team)) state$team <- input$team
  })
  observeEvent(state$team, {
    if (!identical(input$team, state$team)) updateSelectInput(session, "team", selected = state$team)
  })
}

reset_button <- function(id) {
  actionButton(id, "Restablecer", icon = icon("rotate-left"),
               class = "btn-outline-primary btn-sm lmb-reset",
               title = "Volver a la temporada más reciente, todos los equipos y calificados")
}

playerFiltersUI <- function(id) {
  ns <- NS(id)
  lmb_toolbar(
    lmb_field(selectInput(ns("season"), "Temporada", choices = NULL)),
    lmb_field(selectInput(ns("team"), "Equipo", choices = NULL)),
    lmb_field(selectInput(ns("position"), "Posición", choices = position_choices)),
    lmb_field(selectInput(ns("min_level"), "Mínimo", choices = min_level_choices, selected = "qual")),
    div(class = "lmb-toolbar-actions", reset_button(ns("reset")))
  )
}

playerFiltersServer <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    setup_season_team(input, session, state, "player")
    sync_with_state(input, session, state, "position", "position",
                    function(v) updateSelectInput(session, "position", selected = v))
    sync_with_state(input, session, state, "min_level", "min_level",
                    function(v) updateSelectInput(session, "min_level", selected = v))

    observeEvent(input$reset, {
      d <- filter_defaults()
      for (k in names(d)) state[[k]] <- d[[k]]
    })

    list(
      season    = reactive(state$season),
      team      = reactive(state$team),
      position  = reactive(state$position),
      min_level = reactive(state$min_level)
    )
  })
}
