# ======================================================
# LMB Analytics - Shareable URL
# The address bar keeps the open tab, its sub-tab, the shared filters and
# the player shown in the profile, e.g.
#   ?tab=players&sub=stats&season=2025&team=502&min=mid
# Opening that URL restores the same view. Defaults are left out. `liga`
# (league other than LMB) is read once when the session starts (app.R) and
# is always written back so a shared link opens the same league.
# ======================================================

# Sub-navigation input for each main tab that has one.
URL_SUBNAV <- c(players = "player_sub", teams = "team_sub",
                standings = "standings_sub", compare = "compare_sub")

url_state_server <- function(input, session, state, profile_request, profile) {
  restored <- reactiveVal(FALSE)

  # Restore once, from the URL the session was opened with
  observeEvent(session$clientData$url_search, once = TRUE, {
    q <- shiny::parseQueryString(session$clientData$url_search)
    d <- filter_defaults()
    if (!is.null(q$season) && q$season %in% c("All", get_seasons("player"))) state$season <- q$season
    if (!is.null(q$team) && grepl("^([0-9]+|All)$", q$team)) state$team <- q$team
    if (!is.null(q$pos) && q$pos %in% position_choices) state$position <- q$pos
    if (!is.null(q$min) && q$min %in% min_level_choices) state$min_level <- q$min
    if (!is.null(q$tab)) {
      bslib::nav_select("tabs", q$tab, session = session)
      if (!is.null(q$sub) && q$tab %in% names(URL_SUBNAV)) {
        bslib::nav_select(URL_SUBNAV[[q$tab]], q$sub, session = session)
      }
    }
    if (!is.null(q$player) && grepl("^[0-9]+$", q$player)) {
      profile_request(list(id = as.integer(q$player),
                           kind = if (identical(q$kind, "pitching")) "pitching" else "hitting"))
    }
    restored(TRUE)
  })

  # Write the current view back to the address bar
  observe({
    req(restored())
    tab <- input$tabs %||% "home"
    d <- filter_defaults()
    league <- current_league()
    params <- list(liga = if (league != DEFAULT_LEAGUE) league, tab = if (tab != "home") tab)
    if (tab %in% names(URL_SUBNAV)) params$sub <- input[[URL_SUBNAV[[tab]]]]
    if (tab %in% c("players", "teams")) {
      params$season <- if (!identical(state$season, d$season)) state$season
      params$team   <- if (!identical(state$team, d$team)) state$team
    }
    if (tab == "players") {
      params$pos <- if (!identical(state$position, d$position)) state$position
      params$min <- if (!identical(state$min_level, d$min_level)) state$min_level
      if (identical(params$sub, "profile") && is_active_filter(profile$player())) {
        params$player <- profile$player()
        params$kind   <- profile$kind()
      }
    }
    params <- Filter(function(x) !is.null(x) && length(x) == 1 && nzchar(x), params)
    query <- if (length(params)) {
      paste0("?", paste(names(params), vapply(params, utils::URLencode, "", reserved = TRUE),
                        sep = "=", collapse = "&"))
    } else {
      isolate(session$clientData$url_pathname) %||% "/"
    }
    updateQueryString(query, mode = "replace", session = session)
  })
}
