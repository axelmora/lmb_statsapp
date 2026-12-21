# ======================================================
# LMB Analytics - Shared table builder (reactable)
# Every table in the app goes through lmb_table() so they all share:
# - sticky header (when the table scrolls) and sticky identifier columns
# - right-aligned numbers in a monospaced font, decimals from stat_digits,
#   rates without the leading zero (.305), thousands separators, "—" for NA
# - percentile colour only on key metrics, reversed where lower is better
# - Spanish labels for identifier columns and Spanish pagination text
# ======================================================

# Identifier columns shown with a Spanish header in every table.
col_labels <- c(
  TZR_final = "TZR", mWAR_bat = "mWAR Bat.", mWAR_pit = "mWAR Pit.", PosAdj = "Aj. Pos.",
  Year = "Temp.", Season = "Temp.", Name = "Jugador", Team = "Equipo",
  POS = "Pos", Position = "Posición", Number = "#", `Player Name` = "Jugador",
  `Birth date` = "Nacimiento", `Birth Country` = "País", Bats = "Batea",
  Throws = "Lanza", Date = "Fecha", Type = "Tipo", Description = "Descripción"
)

# Key metrics coloured by percentile. "low" = lower is better (reversed).
key_metrics <- list(
  hitting  = list(high = c("OPS", "wOBA", "wRC+", "mWAR"), low = character()),
  pitching = list(high = c("K%", "mWAR"), low = c("ERA", "FIP", "WHIP", "BB%")),
  team_hitting  = list(high = c("OPS", "wOBA", "wRC+", "R"), low = character()),
  team_pitching = list(high = c("K%"), low = c("ERA", "FIP", "WHIP", "BB%"))
)

# Rates shown without the leading zero (.305): every 3-decimal stat.
rate_no_zero <- names(stat_digits)[stat_digits == 3]

# Browser-side number formatting: es-MX separators, fixed decimals, "—" for NA.
num_cell_js <- function(digits, drop_zero = FALSE) {
  reactable::JS(sprintf(
    "function(ci) {
       var v = ci.value;
       if (v === null || v === undefined || Number.isNaN(v)) return '—';
       var s = Number(v).toLocaleString('es-MX', {minimumFractionDigits: %d, maximumFractionDigits: %d});
       %s
       return s;
     }",
    digits, digits, if (drop_zero) "s = s.replace(/^(-?)0\\./, '$1.');" else ""
  ))
}

# Dates as "06 ago 2026" (UTC, so the day never shifts with the browser's zone).
date_cell_js <- reactable::JS(
  "function(ci) {
     if (!ci.value) return '\u2014';
     var d = new Date(ci.value);
     if (isNaN(d)) return ci.value;
     return d.toLocaleDateString('es-MX', {day: '2-digit', month: 'short', year: 'numeric', timeZone: 'UTC'});
   }"
)

# Innings in baseball notation from a (hidden) outs column of the same row.
ip_cell_js <- function(outs_col) {
  reactable::JS(sprintf(
    "function(ci) {
       var o = ci.row[%s];
       if (o === null || o === undefined) return '—';
       return Math.floor(o / 3) + '.' + (o %% 3);
     }",
    jsonlite::toJSON(outs_col, auto_unbox = TRUE)
  ))
}

# Background colour for a percentile in [0, 1]: blue (low) -> white -> amber (high).
pct_colors <- function(p) {
  ramp <- grDevices::colorRamp(c(lmb_pal$pct_low, lmb_pal$surface, lmb_pal$pct_high))
  out <- rep(NA_character_, length(p))
  ok <- !is.na(p)
  if (any(ok)) out[ok] <- grDevices::rgb(ramp(p[ok]), maxColorValue = 255)
  out
}

# Percentile of each value within the column (ties share the average rank).
percentile <- function(x) {
  ok <- !is.na(x)
  out <- rep(NA_real_, length(x))
  if (sum(ok) < 2) return(out)
  r <- rank(x[ok], ties.method = "average")
  out[ok] <- (r - 1) / (sum(ok) - 1)
  out
}

# Table search that ignores accents and case, and needs every word to match.
search_no_accents_js <- reactable::JS(
  "function(rows, columnIds, searchValue) {
     var norm = function(s) { return String(s).normalize('NFD').replace(/[\\u0300-\\u036f]/g, '').toLowerCase(); };
     var words = norm(searchValue).split(/\\s+/).filter(Boolean);
     return rows.filter(function(row) {
       var text = columnIds.map(function(id) { return row.values[id]; })
         .filter(function(v) { return v !== null && v !== undefined; }).map(norm).join(' ');
       return words.every(function(w) { return text.indexOf(w) >= 0; });
     });
   }"
)

# Build a reactable with the app's conventions.
#   columns     colDef overrides by column name (merged over the defaults)
#   sticky      columns pinned to the left (default: first identifier column)
#   hidden      columns kept in the data but not shown
#   metrics     one of names(key_metrics), or list(high = , low = )
#   digits      per-table overrides of stat_digits, e.g. c(wHBP = 3)
#   outs_col    if the data has IP and this outs column, IP is shown from outs
#   pct_min_rows  below this many rows no percentile colour is applied
# Identifier columns: never formatted as numbers.
ID_COLS <- c("PlayerId", "player_id", "team_id")

lmb_table <- function(data, columns = list(), sticky = NULL, hidden = character(),
                      metrics = NULL, digits = NULL, outs_col = NULL,
                      page_size = 25, height = NULL, searchable = FALSE,
                      default_sorted = NULL, group_by = NULL, pct_min_rows = 10,
                      labels = NULL, ...) {
  data <- as.data.frame(data, check.names = FALSE)
  labels <- c(labels, col_labels[setdiff(names(col_labels), names(labels))])
  # Season keys shown with the league's label ("2025" -> "2025-26" in the LMP)
  for (nm in intersect(c("Year", "Season"), names(data))) {
    if (!is.numeric(data[[nm]])) data[[nm]] <- season_label(data[[nm]])
  }

  if (is.null(sticky)) sticky <- intersect(c("Name", "Team", "Equipo", "Jugador"), names(data))[1]
  sticky <- intersect(sticky, names(data))

  # Percentile colours, precomputed per row into hidden columns
  if (is.character(metrics)) metrics <- key_metrics[[metrics]]
  pct_cols <- character()
  if (!is.null(metrics) && nrow(data) >= pct_min_rows) {
    for (m in intersect(c(metrics$high, metrics$low), names(data))) {
      if (!is.numeric(data[[m]])) next
      p <- percentile(data[[m]])
      if (m %in% metrics$low) p <- 1 - p
      key <- paste0(".pct_", m)
      data[[key]] <- pct_colors(p)
      pct_cols <- c(pct_cols, m)
      hidden <- c(hidden, key)
    }
  }

  defs <- list()
  for (nm in names(data)) {
    x <- data[[nm]]
    def <- list(name = if (nm %in% names(labels)) unname(labels[[nm]]) else nm)
    if (nm %in% ID_COLS) {
      # Identifiers: shown as written, no thousands separator
      def$align <- "right"
      def$class <- "lmb-num"
      def$minWidth <- 84
    } else if (is.numeric(x)) {
      d <- if (!is.null(digits) && nm %in% names(digits)) digits[[nm]] else digits_for(nm)
      if (is.na(d)) d <- if (all(is.na(x) | x == round(x))) 0 else 2
      def$cell <- num_cell_js(d, drop_zero = nm %in% rate_no_zero && d == 3)
      def$align <- "right"
      def$class <- "lmb-num"
      # Wide enough for the header (about 8 px per character at header size)
      def$minWidth <- max(58, 8 * nchar(def$name) + 14)
    } else if (inherits(x, "Date")) {
      def$cell <- date_cell_js
      def$minWidth <- 104
    } else {
      def$minWidth <- 90
    }
    if (nm %in% pct_cols) {
      def$style <- reactable::JS(sprintf(
        "function(ri) { var c = ri.row[%s]; return c ? {background: c} : {}; }",
        jsonlite::toJSON(paste0(".pct_", nm), auto_unbox = TRUE)
      ))
    }
    if (nm %in% sticky) {
      def$sticky <- "left"
      def$minWidth <- max(def$minWidth, if (nm %in% c("Name", "Team", "Jugador", "Equipo")) 160 else 58)
      if (nm == utils::tail(sticky, 1)) {
        def$class <- paste(c(def$class, "lmb-sticky-edge"), collapse = " ")
        def$headerClass <- "lmb-sticky-edge"
      }
    }
    if (nm %in% names(glossary)) {
      def$header <- local({ key <- nm; function(value) glossary_header(value, key) })
    }
    if (nm %in% hidden) def <- list(show = FALSE)
    defs[[nm]] <- def
  }
  if (!is.null(outs_col) && all(c("IP", outs_col) %in% names(data))) {
    defs$IP$cell <- ip_cell_js(outs_col)
  }
  for (nm in intersect(names(columns), names(data))) {
    defs[[nm]] <- utils::modifyList(defs[[nm]], unclass(columns[[nm]]))
  }
  # Two-year season labels ("2025-26") need more room than a year
  if (league_info()$winter) {
    for (nm in intersect(c("Year", "Season"), names(data))) {
      if (isFALSE(defs[[nm]]$show)) next
      defs[[nm]]$minWidth <- max(defs[[nm]]$minWidth %||% 0, 80)
    }
  }
  defs <- lapply(defs, function(d) do.call(reactable::colDef, d))

  many <- nrow(data) > page_size
  if (is.null(height) && nrow(data) > 15) height <- "70vh"

  reactable::reactable(
    data,
    columns         = defs,
    sortable        = TRUE,
    resizable       = TRUE,
    highlight       = TRUE,
    striped         = TRUE,
    compact         = TRUE,
    wrap            = FALSE,
    searchable      = searchable,
    searchMethod    = if (searchable) search_no_accents_js,
    pagination      = many || !is.null(group_by),
    defaultPageSize = page_size,
    showPageSizeOptions = many,
    pageSizeOptions = c(25, 50, 100, 200),
    height          = if (is.null(height)) "auto" else height,
    defaultSorted   = default_sorted,
    groupBy         = group_by,
    class           = "lmb-table",
    ...
  )
}

# Spanish text for reactable's controls (set globally in app.R).
lmb_reactable_lang <- function() {
  reactable::reactableLang(
    searchPlaceholder = "Buscar…",
    searchLabel       = "Buscar",
    noData            = "Sin resultados para estos filtros",
    pageNext          = "Siguiente",
    pagePrevious      = "Anterior",
    pageNumbers       = "{page} de {pages}",
    pageInfo          = "{rowStart}–{rowEnd} de {rows} filas",
    pageSizeOptions   = "Mostrar {rows}",
    pageNextLabel     = "Página siguiente",
    pagePreviousLabel = "Página anterior",
    pageNumberLabel   = "Página {page}",
    pageJumpLabel     = "Ir a la página",
    pageSizeOptionsLabel = "Filas por página",
    groupExpandLabel  = "Expandir grupo",
    detailsExpandLabel = "Expandir detalles",
    selectAllRowsLabel = "Seleccionar todas las filas",
    selectAllSubRowsLabel = "Seleccionar todas las filas del grupo",
    selectRowLabel    = "Seleccionar fila"
  )
}

# One-line legend under tables that use percentile colours.
lmb_pct_legend <- function() {
  htmltools::div(
    class = "lmb-pct-legend",
    htmltools::span(class = "lmb-pct-swatch low"), "Percentil bajo",
    htmltools::span(class = "lmb-pct-swatch high"), "Percentil alto",
    htmltools::span(class = "text-muted",
                    "· dentro de la tabla, en métricas clave; en ERA, FIP, WHIP y BB% menos es mejor")
  )
}
