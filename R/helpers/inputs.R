# ======================================================
# LMB Analytics - Player search box (server-side, accent-insensitive)
# Shiny's own server-side selectize matches with grepl, so "jose" finds
# "José" only one way. Here both the query and the names are normalised
# (normalize_text), and every typed word has to appear in the name.
# ======================================================

# selectizeInput for players; options are loaded from the server as you type.
player_search_input <- function(id, label = NULL, placeholder = "Escribe un nombre…") {
  selectizeInput(
    id, label, choices = NULL, width = "100%",
    options = list(
      placeholder = placeholder,
      maxOptions  = 50,
      # Same rule as the server, in the browser: accents and case ignored,
      # every typed word must appear. Options left from earlier searches
      # that do not match are hidden.
      score       = I("function(search) {
        var norm = function(s) { return String(s || '').normalize('NFD').replace(/[\\u0300-\\u036f]/g, '').toLowerCase(); };
        var words = norm(search).trim().split(/\\s+/).filter(Boolean);
        return function(item) {
          var key = norm(item.label);
          for (var i = 0; i < words.length; i++) if (key.indexOf(words[i]) < 0) return 0;
          return 1;
        };
      }"),
      loadThrottle = 250
    )
  )
}

# Fill a player_search_input. `labels`/`values` are the full list of players.
# With an empty query the selected player (if any) comes first, so the
# binding can select it even when it is not among the first 50 names.
update_player_search <- function(session, input_id, labels, values, selected = NULL) {
  data <- data.frame(label = labels, value = as.character(values),
                     key = normalize_text(labels), stringsAsFactors = FALSE)
  selected <- if (length(selected) && !is.na(selected) && as.character(selected) %in% data$value) {
    as.character(selected)
  } else {
    ""
  }
  url <- session$registerDataObj(
    paste0("player_search_", session$ns(input_id)), data,
    function(data, req) {
      q <- shiny::parseQueryString(req$QUERY_STRING)$query %||% ""
      words <- strsplit(trimws(normalize_text(q)), "\\s+")[[1]]
      words <- words[nzchar(words)]
      res <- if (length(words)) {
        data[Reduce(`&`, lapply(words, function(w) grepl(w, data$key, fixed = TRUE))), ]
      } else {
        rbind(data[data$value == selected, ], data[data$value != selected, ])
      }
      res <- utils::head(res[, c("label", "value")], 50)
      shiny::httpResponse(200, "application/json",
                          enc2utf8(as.character(jsonlite::toJSON(res, dataframe = "rows"))))
    }
  )
  session$sendInputMessage(input_id, list(url = url, value = selected))
}
