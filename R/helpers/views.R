# ======================================================
# LMB Analytics - Column views and CSV export for stat tables
# A view is an ordered set of visible columns; support columns (ids, outs)
# travel with every view so joins and IP formatting keep working.
# ======================================================

view_labels <- c(basic = "Básicas", advanced = "Avanzadas", value = "Valor", rank = "Ranking")

COLUMN_VIEWS <- list(
  player_hitting = list(
    basic    = c("Year", "Name", "Team", "POS", "GP", "PA", "AB", "H", "2B", "3B", "HR", "R",
                 "RBI", "BB", "K", "SB", "CS", "AVG", "OBP", "SLG", "OPS"),
    advanced = c("Year", "Name", "Team", "POS", "PA", "AVG", "OBP", "SLG", "OPS", "ISO", "BABIP",
                 "wOBA", "wRC+", "wRAA", "wRC", "K%", "BB%", "BB/K", "GO/AO", "Swing%", "Whiff%",
                 "Contact%", "SwStr%", "CSW%", "Pull%", "Center%", "Oppo%"),
    value    = c("Year", "Name", "Team", "POS", "PA", "wRC+", "BatRuns", "BsR", "PosAdj",
                 "TZR_final", "mWAR_bat", "mWAR", "RE24", "WPA", "LI", "WPA/LI", "Clutch")
  ),
  player_pitching = list(
    basic    = c("Year", "Name", "Team", "GP", "GS", "W", "L", "SV", "HLD", "IP", "H", "R", "ER",
                 "HR", "BB", "K", "ERA", "WHIP"),
    advanced = c("Year", "Name", "Team", "GP", "IP", "ERA", "K%", "BB%", "K-BB%", "HR%", "K/9",
                 "BB/9", "HR/9", "FIP", "xFIP", "pFIP", "ERA-", "FIP-", "xFIP-", "GO/AO",
                 "Whiff%", "CSW%", "QS", "QS%"),
    value    = c("Year", "Name", "Team", "GP", "IP", "RA9", "RAA9", "mWAR", "RE24_pit", "WPA",
                 "LI", "pLI", "WPA/LI", "Clutch")
  ),
  player_fielding = list(
    basic    = c("Year", "Name", "Team", "POS", "GP", "GS", "INN", "TC", "PO", "A", "E", "DP",
                 "TP", "F%"),
    advanced = c("Year", "Name", "Team", "POS", "INN", "RF/G", "RF/9", "E/9", "CS", "SB", "CS%",
                 "PB", "CERA", "TZR", "DRS_proxy", "PosAdj")
  ),
  team_hitting = list(
    basic    = c("Season", "Team", "GP", "PA", "AB", "H", "2B", "3B", "HR", "R", "RBI", "BB",
                 "K", "SB", "CS", "AVG", "OBP", "SLG", "OPS"),
    advanced = c("Season", "Team", "PA", "AVG", "OBP", "SLG", "OPS", "ISO", "BABIP", "K%", "BB%",
                 "wOBA", "wRAA", "wRC", "wRC+", "BaseRuns", "BaseRuns_diff", "GO/AO", "Swing%",
                 "Whiff%", "Contact%", "SwStr%", "CSW%", "Pull%", "Center%", "Oppo%"),
    rank     = c("Season", "Team", "Rk_R", "Rk_HR", "Rk_AVG", "Rk_OBP", "Rk_SLG", "Rk_wRC", "Rk_wRCp")
  ),
  team_pitching = list(
    basic    = c("Season", "Team", "GP", "W", "L", "SV", "HLD", "CG", "SHO", "IP", "H", "R", "ER",
                 "HR", "BB", "K", "ERA", "WHIP"),
    advanced = c("Season", "Team", "IP", "ERA", "RA9", "K%", "BB%", "K-BB%", "K/9", "W/9", "HR/9",
                 "FIP", "pFIP", "ERA-", "RA9-", "FIP-", "pFIP-", "GO/AO", "Whiff%", "CSW%"),
    rank     = c("Season", "Team", "Rk_ERA", "Rk_RA9", "Rk_FIP", "Rk_pFIP", "Rk_K", "Rk_WHIP")
  ),
  team_fielding = list(
    basic    = c("Season", "Team", "GP", "INN", "TC", "PO", "A", "E", "TE", "DP", "TP", "PB",
                 "PK", "CS", "SB", "CS%", "CI", "F%", "RF/G", "RF/9", "Rk_Fpct", "Rk_RF9")
  )
)

# Columns that are always kept (hidden) for ids and innings formatting.
SUPPORT_COLS <- c("PlayerId", "team_id", "Outs", "O")

# Choices for a view selector, e.g. c(Básicas = "basic", Avanzadas = "advanced").
view_choices <- function(kind) {
  v <- names(COLUMN_VIEWS[[kind]])
  stats::setNames(v, view_labels[v])
}

# The data restricted to a view's columns (in the view's order) plus support columns.
apply_view <- function(df, kind, view) {
  views <- COLUMN_VIEWS[[kind]]
  cols <- views[[view]] %||% views[[1]]
  df[, intersect(c(cols, SUPPORT_COLS), names(df)), drop = FALSE]
}

# CSV of what the table shows: view columns only, innings in baseball
# notation, UTF-8 with BOM so spreadsheets read accents correctly.
write_view_csv <- function(df, file, outs_col = NULL) {
  out <- df
  if (!is.null(outs_col) && all(c("IP", outs_col) %in% names(out))) out$IP <- format_ip(out[[outs_col]])
  out <- out[, setdiff(names(out), SUPPORT_COLS), drop = FALSE]
  for (nm in intersect(c("Year", "Season"), names(out))) out[[nm]] <- season_label(out[[nm]])
  labels <- c(Year = "Temporada", Season = "Temporada", col_labels)
  labels <- labels[!duplicated(names(labels))]
  names(out) <- ifelse(names(out) %in% names(labels), labels[names(out)], names(out))
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)  # byte-order mark
  utils::write.csv(out, con, row.names = FALSE, na = "")
}

# File name like "lmb_bateo_2026_basicas.csv" (prefix: the league's code).
csv_name <- function(...) {
  parts <- normalize_text(c(league_info()$code, ...))
  paste0(gsub("[^a-z0-9]+", "_", paste(parts, collapse = "_")), ".csv")
}
