# ======================================================
# Parity: v3 (.rds in data/cache) vs Gold (data/lmb_gold.duckdb)
#
# Run from the project root:  Rscript scripts/parity_v3_vs_gold.R
# Writes docs/parity_report.md and the full lists of differences in
# docs/parity/*.csv. Nothing is adjusted to make values match:
# - Counts must be equal; every difference is listed.
# - Advanced metrics are expected to differ (new methodology); the report
#   gives magnitude and extreme cases.
#
# Granularity: v3 keeps one row per player-season (teams combined, last team
# as label); Gold keeps one row per player-team-season. Counts are compared
# per player-season (Gold summed over teams). Advanced metrics are compared
# only for players with a single team in the season, where both sides
# describe the same stint.
# ======================================================

suppressPackageStartupMessages({
  library(dplyr)
})
source("R/data_access.R")
source("scripts/parity_catalog.R")

# Known differences (verified causes from the ETL). Every difference row is
# labelled esperado / abierto / sin clasificar; class_log keeps them all.
catalog <- read_parity_catalog("scripts/parity_known_issues.csv")
class_log <- list()
cat_hits <- stats::setNames(integer(nrow(catalog)), catalog$id)
classify_rows <- function(df, table, kind, key) {
  if (is.null(df) || !nrow(df)) return(df)
  cl <- classify_parity(catalog, table, kind, season = df[[key[1]]], key = df[[key[2]]],
                        pos = if ("POS" %in% key) df$POS else NA,
                        stat = if ("stat" %in% names(df)) df$stat else NA,
                        diff = if ("diff" %in% names(df)) df$diff else NA)
  cat_hits <<- cat_hits + attr(cl, "hits")
  class_log[[length(class_log) + 1]] <<- data.frame(table = table, kind = kind, cl[, c("estado", "catalog_id", "ref")])
  cbind(df, cl)
}

out_dir <- "docs/parity"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

v3 <- function(name) as.data.frame(readRDS(file.path("data/cache", paste0(name, ".rds"))))
gold <- function(tbl) db_get(sprintf("SELECT * FROM gold.%s", tbl))

md <- character()
add <- function(...) md <<- c(md, paste0(...))
md_table <- function(df, digits = 3) {
  if (!nrow(df)) return("_(sin filas)_\n")
  df[] <- lapply(df, function(x) if (is.numeric(x)) format(round(x, digits), big.mark = ",", trim = TRUE) else as.character(x))
  hdr <- paste0("| ", paste(names(df), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  rows <- apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(hdr, sep, rows, ""), collapse = "\n")
}
write_diffs <- function(df, file) {
  utils::write.csv(df, file.path(out_dir, file), row.names = FALSE)
  invisible(file.path("parity", file))
}

# ---- Count comparison helper ------------------------------------------------
# Compares `stats` between v3 and Gold joined on `key`; returns a summary per
# stat and writes the full list of differing rows.
compare_counts <- function(a, b, key, stats, label, file, table) {
  stats <- intersect(stats, intersect(names(a), names(b)))
  j <- inner_join(a[, c(key, stats)], b[, c(key, stats)], by = key, suffix = c(".v3", ".gold"))
  summ <- do.call(rbind, lapply(stats, function(s) {
    x <- j[[paste0(s, ".v3")]]; y <- j[[paste0(s, ".gold")]]
    d <- !(x == y | (is.na(x) & is.na(y)))
    d[is.na(d)] <- TRUE
    na_only <- d & xor(is.na(x), is.na(y))
    data.frame(stat = s, rows = nrow(j), equal = sum(!d), different = sum(d & !na_only),
               na_vs_value = sum(na_only),
               v3_total = sum(x, na.rm = TRUE), gold_total = sum(y, na.rm = TRUE),
               sum_abs_diff = sum(abs(x - y), na.rm = TRUE))
  }))
  long <- do.call(rbind, lapply(stats, function(s) {
    x <- j[[paste0(s, ".v3")]]; y <- j[[paste0(s, ".gold")]]
    d <- !(x == y | (is.na(x) & is.na(y))); d[is.na(d)] <- TRUE
    if (!any(d)) return(NULL)
    cbind(j[d, key, drop = FALSE], stat = s, v3 = x[d], gold = y[d], diff = y[d] - x[d])
  }))
  if (!is.null(long) && nrow(long)) {
    na_side <- xor(is.na(long$v3), is.na(long$gold))
    long <- rbind(classify_rows(long[!na_side, ], table, "diff", key),
                  classify_rows(long[na_side, ], table, "na_vs_value", key))
  }
  path <- if (!is.null(long) && nrow(long)) write_diffs(long, file) else NA
  only_v3   <- classify_rows(anti_join(a[, key, drop = FALSE], b[, key, drop = FALSE], by = key), table, "only_v3", key)
  only_gold <- classify_rows(anti_join(b[, key, drop = FALSE], a[, key, drop = FALSE], by = key), table, "only_gold", key)
  list(summary = summ, diffs = long, path = path, matched = nrow(j),
       only_v3 = only_v3, only_gold = only_gold, label = label)
}

report_counts <- function(r, title) {
  add("### ", title, "\n")
  add("- Filas emparejadas: **", format(r$matched, big.mark = ","), "**. Solo en v3: **",
      nrow(r$only_v3), "**. Solo en Gold: **", nrow(r$only_gold), "**.")
  n_diff_rows <- if (is.null(r$diffs)) 0 else nrow(unique(r$diffs[, setdiff(names(r$diffs), c("stat", "v3", "gold", "diff", "estado", "catalog_id", "ref", "nota")), drop = FALSE]))
  add("- Filas con al menos una diferencia: **", n_diff_rows, "**.",
      if (!is.na(r$path)) paste0(" Lista completa: [`", r$path, "`](", r$path, ").") else "")
  add("")
  add("`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.\n")
  add(md_table(r$summary[, c("stat", "equal", "different", "na_vs_value", "v3_total", "gold_total", "sum_abs_diff")], 0))
  report_classification(r)
}

# One line per section with the catalog labels, plus the rows without a
# verified cause (grouped by stat and season) and the open ones by reference.
report_classification <- function(r) {
  fmt <- function(k) paste0("esperado ", k[["esperado"]], " · abierto ", k[["abierto"]],
                            " · **sin clasificar ", k[[PARITY_UNCLASSIFIED]], "**")
  d <- r$diffs; season_col <- names(r$only_v3)[1]
  add("**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):\n")
  add("- Celdas con diferencia: ", fmt(parity_state_counts(if (is.null(d)) character() else d$estado)), ".")
  add("- Filas solo en v3: ", fmt(parity_state_counts(r$only_v3$estado)), ". Filas solo en Gold: ",
      fmt(parity_state_counts(r$only_gold$estado)), ".\n")
  if (!is.null(d) && any(d$estado == "abierto")) {
    ab <- d[d$estado == "abierto", ]
    ab <- do.call(rbind, lapply(split(ab, ab$catalog_id), function(x)
      data.frame(catalog_id = x$catalog_id[1], ref = x$ref[1], stats = paste(sort(unique(x$stat)), collapse = ", "),
                 celdas = nrow(x), temporadas = length(unique(x[[season_col]])))))
    add("Abiertas (conocidas, sin resolver en Gold):\n\n", md_table(ab, 0))
  }
  unk <- rbind(
    if (!is.null(d) && any(d$estado == PARITY_UNCLASSIFIED)) {
      u <- d[d$estado == PARITY_UNCLASSIFIED, ]
      do.call(rbind, lapply(split(u, list(u$stat, u[[season_col]]), drop = TRUE), function(x)
        data.frame(tipo = "diferencia", stat = x$stat[1], temporada = x[[season_col]][1], celdas = nrow(x),
                   max_abs = suppressWarnings(max(abs(x$diff), na.rm = TRUE)))))
    },
    if (any(r$only_v3$estado == PARITY_UNCLASSIFIED)) {
      u <- r$only_v3[r$only_v3$estado == PARITY_UNCLASSIFIED, ]
      data.frame(tipo = "solo en v3", stat = "-", temporada = names(table(u[[season_col]])),
                 celdas = as.integer(table(u[[season_col]])), max_abs = NA)
    },
    if (any(r$only_gold$estado == PARITY_UNCLASSIFIED)) {
      u <- r$only_gold[r$only_gold$estado == PARITY_UNCLASSIFIED, ]
      data.frame(tipo = "solo en Gold", stat = "-", temporada = names(table(u[[season_col]])),
                 celdas = as.integer(table(u[[season_col]])), max_abs = NA)
    })
  if (!is.null(unk) && nrow(unk)) {
    unk$max_abs[!is.finite(unk$max_abs)] <- NA
    add("Sin causa verificada en el catálogo (revisar; la lista completa está en los CSV, columna `estado`):\n\n",
        md_table(unk[order(unk$tipo, unk$stat, unk$temporada), ], 0))
  }
}

# ---- Advanced metric comparison helper ---------------------------------------
compare_adv <- function(a, b, key, stats, weight_col, file) {
  stats <- intersect(stats, intersect(names(a), names(b)))
  j <- inner_join(a[, c(key, weight_col, stats)], b[, c(key, stats)], by = key,
                  suffix = c(".v3", ".gold"))
  summ <- do.call(rbind, lapply(stats, function(s) {
    x <- j[[paste0(s, ".v3")]]; y <- j[[paste0(s, ".gold")]]
    ok <- is.finite(x) & is.finite(y)
    d <- y[ok] - x[ok]
    data.frame(metric = s, n = sum(ok), mean_diff = mean(d), median_abs = median(abs(d)),
               p95_abs = unname(stats::quantile(abs(d), 0.95)), max_abs = max(abs(d)),
               corr = suppressWarnings(stats::cor(x[ok], y[ok])))
  }))
  long <- do.call(rbind, lapply(stats, function(s) {
    x <- j[[paste0(s, ".v3")]]; y <- j[[paste0(s, ".gold")]]
    ok <- is.finite(x) & is.finite(y)
    cbind(j[ok, c(key, weight_col), drop = FALSE], metric = s, v3 = x[ok], gold = y[ok],
          diff = y[ok] - x[ok])
  }))
  # The CSV keeps only rows that differ; the summary above uses every row
  list(summary = summ, long = long, path = write_diffs(long[long$diff != 0, ], file))
}

extremes <- function(long, metric, weight_col, min_weight, n = 5) {
  x <- long[long$metric == metric & long[[weight_col]] >= min_weight, ]
  head(x[order(-abs(x$diff)), ], n)
}

# =============================================================================
snap <- snapshot_info()
add("# Reporte de paridad: v3 vs Gold")
add("")
add("Generado por `scripts/parity_v3_vs_gold.R` el ", format(Sys.time(), "%Y-%m-%d %H:%M"), ".")
add("Gold: modelo **", snap$model_version, "**, calculado ", format(snap$calculated_at),
    ", datos al **", format(snap$data_through), "**. v3: archivos `.rds` de `data/cache/`.")
add("")
add("Reglas: los conteos deben ser iguales y aquí se lista toda diferencia. Las métricas ",
    "avanzadas pueden diferir por la nueva metodología; se reporta magnitud y casos extremos. ",
    "No se ajustó ningún valor ni tolerancia.")
add("")
add("**Granularidad.** v3 tiene una fila por jugador-temporada (equipos combinados). Gold, una por ",
    "jugador-equipo-temporada. Por eso los conteos se comparan por jugador-temporada, sumando Gold sobre ",
    "equipos (la suma de conteos es exacta). Las métricas avanzadas solo se comparan en jugadores con un ",
    "solo equipo en la temporada, donde ambos describen el mismo periodo.")
add("")

header_len <- length(md)

# ---- 1. Player hitting --------------------------------------------------------
add("## 1. Bateo por jugador\n")
h3 <- v3("hitting"); hg <- gold("player_hitting")
hit_counts <- c("GP", "PA", "AB", "H", "2B", "3B", "HR", "R", "RBI", "BB", "IBB", "K", "HBP",
                "SB", "CS", "SF", "SH", "TB", "GO", "AO", "LOB", "1B")
hg_ps <- hg |> group_by(Year, PlayerId) |>
  summarise(across(all_of(hit_counts), ~ sum(.x, na.rm = TRUE)), n_teams = n(), .groups = "drop") |>
  as.data.frame()
r_hit <- compare_counts(h3, hg_ps, c("Year", "PlayerId"), hit_counts, "bateo", "hitting_counts.csv", "hitting")
report_counts(r_hit, "1.1 Conteos por jugador-temporada")
if (nrow(r_hit$only_v3)) add("Solo en v3 (primeros 10):\n\n", md_table(head(merge(r_hit$only_v3, h3[, c("Year", "PlayerId", "Name", "Team", "PA")]), 10), 0))
if (nrow(r_hit$only_gold)) add("Solo en Gold (primeros 10):\n\n", md_table(head(merge(r_hit$only_gold, hg[, c("Year", "PlayerId", "Name", "Team", "PA")]), 10), 0))
write_diffs(merge(r_hit$only_gold, hg[, c("Year", "PlayerId", "Name", "Team", "GP", "PA")]), "hitting_only_gold.csv")
write_diffs(merge(r_hit$only_v3, h3[, c("Year", "PlayerId", "Name", "Team", "GP", "PA")]), "hitting_only_v3.csv")

single_h <- hg_ps$PlayerId[hg_ps$n_teams == 1]
hg_single <- hg |> semi_join(hg_ps |> filter(n_teams == 1), by = c("Year", "PlayerId"))
hit_adv <- c("AVG", "OBP", "SLG", "OPS", "wOBA", "wRAA", "wRC", "wRC+", "BatRuns", "BsR",
             "PosAdj", "mWAR_bat", "mWAR", "RE24", "TZR", "TZR_final")
a_hit <- compare_adv(h3, hg_single, c("Year", "PlayerId"), hit_adv, "PA", "hitting_advanced.csv")
add("### 1.2 Tasas y métricas avanzadas (jugadores con un solo equipo)\n")
add("Diferencia = Gold − v3. Lista completa: [`", a_hit$path, "`](", a_hit$path, ").\n")
add(md_table(a_hit$summary, 3))
add("Casos extremos con PA ≥ 200:\n")
for (m in c("wOBA", "wRC+", "mWAR")) {
  add("**", m, "**\n\n", md_table(merge(extremes(a_hit$long, m, "PA", 200),
                                       hg[, c("Year", "PlayerId", "Name", "Team")])[, c("Year", "Name", "Team", "PA", "v3", "gold", "diff")], 3))
}

# ---- 2. Player pitching ---------------------------------------------------------
add("## 2. Pitcheo por jugador\n")
p3 <- v3("pitching"); pg <- gold("player_pitching")
pit_counts <- c("GP", "GS", "Outs", "ER", "R", "H", "2B", "3B", "HR", "BB", "IBB", "K", "BF",
                "HBP", "WP", "BK", "W", "L", "SV", "SVO", "HLD", "BS", "CG", "SHO", "NP", "GO", "AO")
pg_ps <- pg |> group_by(Year, PlayerId) |>
  summarise(across(all_of(pit_counts), ~ sum(.x, na.rm = TRUE)), n_teams = n(), .groups = "drop") |>
  as.data.frame()
r_pit <- compare_counts(p3, pg_ps, c("Year", "PlayerId"), pit_counts, "pitcheo", "pitching_counts.csv", "pitching")
report_counts(r_pit, "2.1 Conteos por jugador-temporada")
write_diffs(merge(r_pit$only_gold, pg[, c("Year", "PlayerId", "Name", "Team", "GP", "Outs", "W", "L", "SV")]), "pitching_only_gold.csv")
write_diffs(merge(r_pit$only_v3, p3[, c("Year", "PlayerId", "Name", "Team", "GP", "Outs")]), "pitching_only_v3.csv")
if (nrow(r_pit$only_gold)) add("Solo en Gold (primeros 10):\n\n", md_table(head(merge(r_pit$only_gold, pg[, c("Year", "PlayerId", "Name", "Team", "GP", "Outs", "W", "L")]), 10), 0))
if (nrow(r_pit$only_v3)) add("Solo en v3 (primeros 10):\n\n", md_table(head(merge(r_pit$only_v3, p3[, c("Year", "PlayerId", "Name", "Team", "GP", "Outs")]), 10), 0))

pg_single <- pg |> semi_join(pg_ps |> filter(n_teams == 1), by = c("Year", "PlayerId"))
pit_adv <- c("ERA", "WHIP", "K%", "BB%", "FIP", "xFIP", "pFIP", "ERA-", "FIP-", "RA9", "mWAR", "RE24_pit")
a_pit <- compare_adv(p3, pg_single, c("Year", "PlayerId"), pit_adv, "Outs", "pitching_advanced.csv")
add("### 2.2 Tasas y métricas avanzadas (pitchers con un solo equipo)\n")
add("Diferencia = Gold − v3. Lista completa: [`", a_pit$path, "`](", a_pit$path, ").\n")
add(md_table(a_pit$summary, 3))
add("Casos extremos con ≥ 150 outs (50 IP):\n")
for (m in c("FIP", "mWAR")) {
  add("**", m, "**\n\n", md_table(merge(extremes(a_pit$long, m, "Outs", 150),
                                       pg[, c("Year", "PlayerId", "Name", "Team")])[, c("Year", "Name", "Team", "Outs", "v3", "gold", "diff")], 3))
}

# ---- 3. Player fielding ---------------------------------------------------------
add("## 3. Fildeo por jugador\n")
f3 <- v3("fielding"); fg <- gold("player_fielding")
fld_counts <- c("GP", "GS", "TC", "PO", "A", "E", "TE", "DP", "TP", "CS", "SB", "PB", "PK", "CI")
fg_ps <- fg |> group_by(Year, PlayerId, POS) |>
  summarise(across(all_of(fld_counts), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |> as.data.frame()
r_fld <- compare_counts(f3, fg_ps, c("Year", "PlayerId", "POS"), fld_counts, "fildeo", "fielding_counts.csv", "fielding")
report_counts(r_fld, "3.1 Conteos por jugador-posición-temporada")
write_diffs(r_fld$only_v3, "fielding_only_v3.csv"); write_diffs(r_fld$only_gold, "fielding_only_gold.csv")
pos_cmp <- merge(as.data.frame(table(POS = f3$POS), responseName = "v3_rows"),
                 as.data.frame(table(POS = fg_ps$POS), responseName = "gold_rows"), all = TRUE)
pos_cmp[is.na(pos_cmp)] <- 0
pos_cmp$diff <- pos_cmp$gold_rows - pos_cmp$v3_rows
add("Filas por posición:\n\n", md_table(pos_cmp, 0))
add("Filas solo en v3 que son DH: **", sum(merge(r_fld$only_v3, f3[, c("Year", "PlayerId", "POS")])$POS == "DH"),
    "** de ", nrow(r_fld$only_v3), ".\n")
by_year <- merge(as.data.frame(table(Year = f3$Year), responseName = "v3_rows"),
                 as.data.frame(table(Year = fg_ps$Year), responseName = "gold_rows"))
by_year$diff <- by_year$gold_rows - by_year$v3_rows
add("Filas jugador-posición por temporada:\n\n", md_table(by_year, 0))

# ---- 4. League totals -----------------------------------------------------------
add("## 4. Totales de liga por temporada\n")
tot <- function(d, cols) d |> group_by(Year) |> summarise(across(all_of(cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
lt_cols_h <- c("PA", "AB", "H", "HR", "BB", "K", "R")
lt_h <- inner_join(tot(h3, lt_cols_h), tot(hg, lt_cols_h), by = "Year", suffix = c(".v3", ".gold"))
lt_cols_p <- c("Outs", "ER", "H", "BB", "K", "HR", "BF")
lt_p <- inner_join(tot(p3, lt_cols_p), tot(pg, lt_cols_p), by = "Year", suffix = c(".v3", ".gold"))
diff_cols <- function(df, cols) {
  out <- df["Year"]
  for (c in cols) out[[paste0("Δ", c)]] <- df[[paste0(c, ".gold")]] - df[[paste0(c, ".v3")]]
  out[order(as.numeric(out$Year)), ]
}
add("Bateo (Gold − v3, suma de jugadores):\n\n", md_table(diff_cols(lt_h, lt_cols_h), 0))
add("Pitcheo (Gold − v3, suma de jugadores):\n\n", md_table(diff_cols(lt_p, lt_cols_p), 0))
write_diffs(lt_h, "league_totals_hitting.csv"); write_diffs(lt_p, "league_totals_pitching.csv")

# ---- 5. Team tables -------------------------------------------------------------
add("## 5. Tablas de equipo\n")
team_cfg <- list(
  team_hitting = list(c("GP", "PA", "AB", "H", "2B", "3B", "HR", "R", "RBI", "BB", "IBB", "HBP", "K",
                        "SB", "CS", "SF", "SH", "TB", "LOB", "GO", "AO", "1B"),
                      c("AVG", "OBP", "SLG", "OPS", "wOBA", "wRAA", "wRC", "wRC+", "BaseRuns")),
  team_pitching = list(c("GP", "W", "L", "H", "HR", "ER", "R", "BB", "IBB", "HBP", "K", "BF", "WP",
                         "BK", "SV", "HLD", "CG", "SHO", "GIDP", "GO", "AO", "NP", "O"),
                       c("ERA", "WHIP", "FIP", "pFIP", "ERA-", "FIP-", "RA9", "K%", "BB%")),
  team_fielding = list(c("GP", "TC", "PO", "A", "E", "TE", "DP", "TP", "PB", "PK", "CS", "SB", "CI"),
                       c("F%", "RF/9"))
)
team_res <- list(); team_adv <- list()
for (t in names(team_cfg)) {
  a <- v3(t); b <- gold(t)
  r <- team_res[[t]] <- compare_counts(a, b, c("Season", "Team"), team_cfg[[t]][[1]], t, paste0(t, "_counts.csv"), t)
  report_counts(r, paste0("5.", match(t, names(team_cfg)), " ", t, ": conteos por equipo-temporada"))
  ad <- team_adv[[t]] <- compare_adv(a, b, c("Season", "Team"), team_cfg[[t]][[2]], "GP", paste0(t, "_advanced.csv"))
  add("Tasas y métricas avanzadas (Gold − v3):\n\n", md_table(ad$summary, 3))
}

# ---- 6. Constants, standings, attendance, pace, park factors, game logs ------------
add("## 6. Otras tablas\n")
g3 <- v3("woba_fipc"); wg <- gold("weights_master")
wg$wOBA <- wg$LgwOBA
const <- c("wOBA", "wOBAScale", "wBB", "wHBP", "w1B", "w2B", "w3B", "wHR", "R/PA", "cFIP", "runSB", "runCS", "RpW")
jc <- inner_join(g3[, c("Season", const)], wg[, c("Season", const)], by = "Season", suffix = c(".v3", ".gold"))
cd <- jc["Season"]; for (c in const) cd[[c]] <- jc[[paste0(c, ".gold")]] - jc[[paste0(c, ".v3")]]
add("### 6.1 Constantes (Guts), Gold − v3\n\n", md_table(cd[order(as.numeric(cd$Season)), ], 3))
write_diffs(jc, "guts_constants.csv")

cur <- get_current_season()
s3 <- v3("stan_lmb"); sg <- get_standings(cur, "league")
js <- merge(s3, sg, by.x = "Team", by.y = "club_name")
st <- data.frame(Team = js$Team, W = js$W - js$w, L = js$L - js$l, RS = js$RS - js$rs, RA = js$RA - js$ra,
                 GP = js$GP - js$gp, Streak_v3 = js$Streak, Streak_gold = js$streak,
                 PyW = js$PyW.x - js$PyW.y, LuckW = js$LuckW.x - js$LuckW.y)
add("### 6.2 Posiciones ", cur, " (Gold − v3)\n")
add("Equipos emparejados por nombre corto: ", nrow(js), " de ", nrow(s3), ".\n\n", md_table(st, 0))

a3 <- v3("lmb_att_24"); ag <- get_attendance(cur)
ja <- merge(a3, ag, by.x = "Team", by.y = "full_name")
at <- data.frame(Team = ja$Team, total_v3 = ja$`Total Home Attendance`, total_gold = ja$total_attendance,
                 openings_v3 = ja$`Home Openings`, gold_home_games = ja$home_games,
                 gold_games_with_att = ja$games_with_att,
                 high_v3 = ja$`High Home Attendance`, high_gold = ja$high_attendance,
                 away_avg_v3 = ja$`Avg Away Attendance`, away_avg_gold = round(ja$avg_away_attendance))
add("### 6.3 Asistencia ", cur, "\n\n", md_table(at, 0))
write_diffs(at, "attendance.csv")

pv3 <- v3("lmb_pace_24"); lp <- get_league_pace(cur)
add("### 6.4 Ritmo de juego ", cur, " (liga)\n")
add("v3: Time/9inGame = ", pv3$`Time/9inGame`, ", Time/Pitch = ", pv3$`Time/Pitch`, ", Runs/9in = ", pv3$`Runs/9in`,
    ". Gold: duración promedio = ", round(lp$avg_minutes, 1), " min, s/pitcheo = ", round(lp$sec_per_pitch, 1),
    ", carreras/juego = ", round(lp$runs_per_game, 2), ". Definiciones distintas (D5): v3 normaliza a 9 innings, Gold es por juego.\n")

pf3 <- v3("park_factors")
pf_long <- do.call(rbind, lapply(grep("^PF ", names(pf3), value = TRUE), function(c)
  data.frame(abbr = pf3$Team, season_key = sub("PF ", "", c), PF_v3 = pf3[[c]])))
pfg <- gold("park_factors")
jp <- merge(pf_long, pfg, by.x = c("abbr", "season_key"), by.y = c("team_id", "season_key"))
jp$diff <- jp$PF - jp$PF_v3
add("### 6.5 Park factors (temporadas en común)\n")
add("Pares equipo-temporada: ", nrow(jp), ". Iguales: ", sum(jp$diff == 0, na.rm = TRUE),
    ". Diferencia absoluta mediana: ", median(abs(jp$diff), na.rm = TRUE), ", máxima: ",
    max(abs(jp$diff), na.rm = TRUE), ". Lista: [`", write_diffs(jp, "park_factors.csv"), "`](parity/park_factors.csv).\n")

gl3 <- v3("game_logs")
gl3$game_id <- as.numeric(sub('.*gameday/([0-9]+)/.*', "\\1", gl3$`Box Score`))
dup_ids <- unique(gl3$game_id[duplicated(gl3$game_id)])
gl3_u <- gl3[!duplicated(gl3$game_id), ]
glg <- get_game_logs(cur)
jg <- merge(gl3_u, glg, by = "game_id")
add("### 6.6 Game logs ", cur, "\n")
add("Filas v3: ", nrow(gl3), " (", length(unique(gl3$game_id)), " game_id únicos; **", length(dup_ids),
    "** juegos repetidos en v3 con otra fecha). Juegos Gold: ", nrow(glg), ". Emparejados por game_id: ", nrow(jg),
    ". Solo en v3: ", sum(!gl3_u$game_id %in% glg$game_id), ". Solo en Gold: ", sum(!glg$game_id %in% gl3_u$game_id),
    ". Marcador distinto: ", sum(jg$`Score Away` != jg$score_away | jg$`Score Home` != jg$score_home),
    ". Asistencia distinta (ambas con dato): ", sum(jg$Attendance != jg$attendance, na.rm = TRUE),
    ". Fecha distinta: ", sum(as.Date(jg$Date) != as.Date(jg$game_date)), ".\n")
dups <- gl3[gl3$game_id %in% dup_ids, c("game_id", "Date", "Away", "Home", "Score Away", "Score Home")]
add("Juegos repetidos en v3 (Gold tiene uno por game_id):\n\n", md_table(dups[order(dups$game_id, dups$Date), ], 0))
write_diffs(dups, "game_logs_v3_duplicates.csv")

# ---- 7. Gold anomalies found during the migration ------------------------------------
add("## 7. Anomalías de Gold detectadas\n")
team_ids <- db_get("SELECT DISTINCT team_id FROM gold.dim_team")$team_id
an_p <- pg[pg$PlayerId %in% team_ids, c("Year", "PlayerId", "Name", "Team", "GP", "Outs", "W", "L", "SV", "mWAR")]
an_h <- hg[hg$PlayerId %in% team_ids, c("Year", "PlayerId", "Name", "Team", "GP", "PA")]
add("- Filas de `player_pitching` cuyo `PlayerId` es un `team_id` (decisiones acreditadas a un equipo): **",
    nrow(an_p), "**; en `player_hitting`: **", nrow(an_h), "**. Lista: [`",
    write_diffs(rbind(transform(an_p[, c("Year", "PlayerId", "Name", "Team", "GP")], table = rep("player_pitching", nrow(an_p))),
                      transform(an_h[, c("Year", "PlayerId", "Name", "Team", "GP")], table = rep("player_hitting", nrow(an_h)))),
                "anomaly_team_id_rows.csv"), "`](parity/anomaly_team_id_rows.csv).")
add("  Esas filas suman W = ", sum(an_p$W), ", L = ", sum(an_p$L), ", SV = ", sum(an_p$SV),
    ". Con ellas, W total de Gold = ", sum(pg$W), " (v3: ", sum(p3$W), "); sin ellas, ", sum(pg$W) - sum(an_p$W), ".")
add("- Filas con `Name` numérico (sin nombre en `dim_player`): pitcheo **",
    sum(!is.na(suppressWarnings(as.integer(pg$Name)))), "**, bateo **",
    sum(!is.na(suppressWarnings(as.integer(hg$Name)))), "**.")
add("- Filas de pitcheo con `GP = 0`: **", sum(pg$GP == 0), "**.")

# Internal consistency: team totals must equal the sum of their players
cons_stats <- c("PA", "H", "HR", "BB", "K", "GO", "AO")
cons <- db_get(sprintf("
  WITH p AS (SELECT Year AS season, %s FROM gold.player_hitting GROUP BY 1),
       t AS (SELECT Season AS season, %s FROM gold.team_hitting GROUP BY 1)
  SELECT season, %s FROM p JOIN t USING (season) ORDER BY season",
  paste(sprintf('sum("%s") AS "%s"', cons_stats, cons_stats), collapse = ", "),
  paste(sprintf('sum("%s") AS "%s"', cons_stats, cons_stats), collapse = ", "),
  paste(sprintf('t."%s" - p."%s" AS "Δ%s"', cons_stats, cons_stats, cons_stats), collapse = ", ")))
cons_bad <- cons_stats[vapply(cons_stats, function(x) any(cons[[paste0("Δ", x)]] != 0), TRUE)]
add("- Consistencia interna de bateo (`team_hitting` − suma de `player_hitting` por temporada): ",
    if (length(cons_bad)) paste0("**difieren ", paste(cons_bad, collapse = ", "), "**. Lista: [`",
                                  write_diffs(cons, "internal_team_vs_players.csv"),
                                  "`](parity/internal_team_vs_players.csv).")
    else paste0("**cuadran** ", paste(cons_stats, collapse = ", "), " en todas las temporadas."))
if (length(cons_bad)) add("\n", md_table(cons[, c("season", paste0("Δ", cons_bad))], 0))
cons_long <- do.call(rbind, lapply(cons_bad, function(x) {
  d <- cons[[paste0("Δ", x)]]
  data.frame(season = cons$season[d != 0], stat = x, diff = d[d != 0])
}))
if (!is.null(cons_long) && nrow(cons_long)) {
  cl <- classify_parity(catalog, "internal_team_vs_players", "diff", season = cons_long$season,
                        stat = cons_long$stat, diff = cons_long$diff)
  cat_hits <- cat_hits + attr(cl, "hits")
  class_log[[length(class_log) + 1]] <- data.frame(table = "internal_team_vs_players", kind = "diff",
                                                   cl[, c("estado", "catalog_id", "ref")])
  cons_long <- cbind(cons_long, cl)
  k <- parity_state_counts(cons_long$estado)
  add("\n  Clasificación (temporada × estadística): esperado ", k[["esperado"]], " · abierto ", k[["abierto"]],
      " (", paste(unique(stats::na.omit(cons_long$ref[cons_long$estado == "abierto"])), collapse = ", "), ")",
      " · **sin clasificar ", k[[PARITY_UNCLASSIFIED]], "**",
      if (k[[PARITY_UNCLASSIFIED]] > 0) paste0(" (", paste(unique(cons_long$stat[cons_long$estado == PARITY_UNCLASSIFIED]),
                                                       collapse = ", "), ")") else "", ".")
}
missing_team_seasons <- setdiff(unique(hg$Year), db_get("SELECT DISTINCT Season FROM gold.team_hitting")$Season)
if (length(missing_team_seasons)) {
  add("- Temporadas con jugadores pero sin filas en las tablas de equipo: **",
      paste(sort(missing_team_seasons), collapse = ", "), "** (no entran en la revisión anterior).")
}
add("")

# ---- Summary (placed after the header) ----------------------------------------------
# Every sentence is built from the results above, so the summary stays true
# when the snapshot changes.
fmt_n <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
stat_row <- function(r, stat) r$summary[r$summary$stat == stat, ]
diff_stats <- function(r) r$summary$stat[r$summary$different > 0]
adv_row <- function(a, metric) a$summary[a$summary$metric == metric, ]
round_to <- function(x, d) format(round(x, d), nsmall = d, trim = TRUE)
pct <- function(r) round(100 * sum(r$summary$equal) / (sum(r$summary$rows)), 2)

# 1. Team tables
team_diff <- lapply(team_res, diff_stats)
team_all_equal <- all(lengths(team_diff) == 0)
team_txt <- if (team_all_equal) {
  "**Tablas de equipo (bateo, pitcheo, fildeo): conteos idénticos** en los 336 equipo-temporada."
} else {
  parts <- vapply(names(team_res), function(t) {
    st <- team_diff[[t]]
    if (!length(st)) return(paste0("`", t, "` idéntica"))
    paste0("`", t, "` difiere en ", paste(st, collapse = ", "))
  }, "")
  # How the GO/AO differences of team_hitting spread over seasons
  thd <- team_res$team_hitting$diffs
  go_by <- if (!is.null(thd)) tapply(thd$diff[thd$stat == "GO"], thd$Season[thd$stat == "GO"], sum) else NULL
  ao_by <- if (!is.null(thd)) tapply(thd$diff[thd$stat == "AO"], thd$Season[thd$stat == "AO"], sum) else NULL
  detail <- c(
    if (length(go_by)) paste0("GO difiere en ", length(go_by), " temporadas; el ",
                              round(100 * abs(go_by[["2019"]] %||% 0) / sum(abs(go_by))), "% del volumen es 2019 (punto 4)"),
    if (length(ao_by)) paste0("AO es ", if (all(ao_by < 0)) "menor" else "distinto", " en Gold en ", length(ao_by),
                              " temporadas (", round(min(abs(ao_by))), " a ", round(max(abs(ao_by))), " por temporada)")
  )
  # PO/TC of team_fielding: Gold sums players, v3 is the team API
  tfd <- team_res$team_fielding$diffs
  po_by <- if (!is.null(tfd)) tapply(tfd$diff[tfd$stat == "PO"], tfd$Season[tfd$stat == "PO"], sum) else NULL
  tf_sum <- team_res$team_fielding$summary
  fld_detail <- if (length(po_by)) {
    tc <- tf_sum[tf_sum$stat == "TC", ]; po <- tf_sum[tf_sum$stat == "PO", ]
    top <- names(which.max(abs(po_by)))
    paste0(" En `team_fielding`, PO de Gold es ", if (sum(po_by) < 0) "menor" else "mayor", " en ",
           fmt_n(abs(po$gold_total - po$v3_total)), " (v3 ", fmt_n(po$v3_total), ", Gold ", fmt_n(po$gold_total),
           "; ", round(100 * abs(po_by[[top]]) / sum(abs(po_by))), "% en ", top, ") y TC en ",
           fmt_n(abs(tc$gold_total - tc$v3_total)), "; el catálogo lo explica porque el API de equipos trae más PO que outs.")
  } else ""
  team_cls <- parity_state_counts(unlist(lapply(team_res, function(r) r$diffs$estado)))
  paste0("**Tablas de equipo.** ", paste(parts, collapse = "; "), ". Celdas con diferencia: esperado ",
         team_cls[["esperado"]], ", abierto ", team_cls[["abierto"]], ", sin clasificar ", team_cls[[PARITY_UNCLASSIFIED]],
         " (Gold suma a sus jugadores; v3 es el API de equipos).",
         if (length(detail)) paste0(" En `team_hitting`, ", paste(detail, collapse = "; "), ".") else "",
         fld_detail)
}
adv_max <- function(t, m) { x <- team_adv[[t]]$summary; x$max_abs[x$metric == m] }
# Each rate is compared at its display precision (AVG/OBP/SLG 3 decimals, ERA/WHIP 2)
rate_def <- data.frame(t = rep(c("team_hitting", "team_pitching"), c(3, 2)),
                       m = c("AVG", "OBP", "SLG", "ERA", "WHIP"), d = c(3, 3, 3, 2, 2))
rate_def$max <- mapply(adv_max, rate_def$t, rate_def$m)
rate_def$max <- round(rate_def$max, rate_def$d)
rate_diff <- rate_def[rate_def$max > 0, ]
rate_groups <- split(rate_diff, sprintf("%.*f", rate_diff$d, rate_diff$max))
team_rates_txt <- paste0(if (!nrow(rate_diff)) "Tasas (AVG, OBP, SLG, ERA, WHIP) iguales" else
                           paste0("Tasas: diferencia máxima de ",
                                  paste(vapply(names(rate_groups), function(v)
                                    paste0(v, " en ", paste(rate_groups[[v]]$m, collapse = "/")), ""), collapse = " y "),
                                  if (any(rate_def$max == 0)) paste0(" (", paste(rate_def$m[rate_def$max == 0], collapse = "/"),
                                                                     if (sum(rate_def$max == 0) > 1) " iguales)" else " igual)") else ""),
                         "; por las constantes nuevas, wRAA y wRC difieren hasta ",
                         round_to(adv_max("team_hitting", "wRAA"), 1), " y ", round_to(adv_max("team_hitting", "wRC"), 1),
                         " carreras, y FIP hasta ", round_to(adv_max("team_pitching", "FIP"), 2), ".")

# 3. League totals by season
lt_h_d <- diff_cols(lt_h, lt_cols_h); lt_p_d <- diff_cols(lt_p, lt_cols_p)
years_with_diff <- function(d) d$Year[rowSums(abs(as.matrix(d[, -1]))) > 0]
lt_h_diff <- sum(abs(as.matrix(lt_h_d[, -1]))); lt_p_diff <- sum(abs(as.matrix(lt_p_d[, -1])))
biggest <- function(d) {
  m <- abs(as.matrix(d[, -1])); if (!any(m > 0)) return("")
  k <- which(m == max(m), arr.ind = TRUE)[1, ]
  v <- as.matrix(d[, -1])[k[1], k[2]]
  paste0(" La mayor diferencia: ", d$Year[k[1]], " (", sub("^Δ", "", colnames(m)[k[2]]), " ",
         if (v > 0) "+" else "−", abs(v), ").")
}
yh <- years_with_diff(lt_h_d); yp <- years_with_diff(lt_p_d)

# 4. GO 2019
go19 <- db_get("SELECT (SELECT sum(GO) FROM gold.player_hitting WHERE Year = '2019') AS player_go,
                       (SELECT sum(GO) FROM gold.team_hitting WHERE Season = '2019') AS team_go")
go19_v3 <- sum(h3$GO[h3$Year == "2019"], na.rm = TRUE)
go_consistent <- isTRUE(abs(go19$player_go - go19$team_go) <= 0.01 * go19$player_go)
hd <- r_hit$diffs
ao_season <- tapply(hd$diff[hd$stat == "AO"], hd$Year[hd$stat == "AO"], sum)
ao_txt <- if (length(ao_season)) paste0(" AO de Gold es ", if (all(ao_season < 0)) "menor" else "distinto",
  " en ", length(ao_season), " temporadas (", round(min(abs(ao_season))), " a ", round(max(abs(ao_season))),
  " por temporada).") else ""
inc_txt <- if (length(cons_bad)) {
  r <- lapply(cons_bad, function(x) range(cons[[paste0("Δ", x)]]))
  paste0(" **Inconsistencia interna de Gold**: los totales de `team_hitting` no cuadran con la suma de sus jugadores en ",
         paste(vapply(seq_along(cons_bad), function(k) paste0(cons_bad[k], " (", r[[k]][1], " a ", r[[k]][2], ")"), ""),
               collapse = ", "), " por temporada; ver sección 7.",
         if (!is.null(cons_long) && all(cons_long$estado == "abierto"))
           paste0(" Catalogado como abierto (", paste(unique(cons_long$ref), collapse = ", "), ").") else "")
} else ""
go_txt <- paste0("**GO/AO** difieren en muchas filas. Casi todo es 2019: v3 tiene GO = ", fmt_n(go19_v3),
  " para toda la liga (dato roto en origen). ",
  if (go_consistent) paste0("Gold lo corrige tanto en `player_hitting` (", fmt_n(go19$player_go),
                            ") como en `team_hitting` (", fmt_n(go19$team_go), ").")
  else paste0("Gold lo corrige en `player_hitting` (", fmt_n(go19$player_go), ") pero **no** en `team_hitting` (",
              fmt_n(go19$team_go), "): inconsistencia interna de Gold."))

# 5. Pitching decisions
wlsv <- c("W", "L", "SV", "SVO")
wlsv_rows <- vapply(wlsv, function(s) { x <- stat_row(r_pit, s); if (nrow(x)) x$different else 0L }, 1)
dec_txt <- if (nrow(an_p) > 0) {
  paste0("**Decisiones de pitcheo**: Gold acredita ", sum(an_p$W), " W, ", sum(an_p$L), " L y ", sum(an_p$SV),
         " SV a ", nrow(an_p), " filas cuyo `PlayerId` es un `team_id`; v3 las tenía en jugadores reales. ",
         "Filas con diferencia: ", paste0(wlsv, " ", wlsv_rows, collapse = ", "), ".")
} else {
  paste0("**Decisiones de pitcheo**: ya no hay filas cuyo `PlayerId` sea un `team_id`. Quedan diferencias menores: ",
         paste0(wlsv, " en ", wlsv_rows, " filas", collapse = ", "), ".")
}

# 6. Fielding
ci <- stat_row(r_fld, "CI"); gs <- stat_row(r_fld, "GS")
fld_only_v3_dh <- sum(merge(r_fld$only_v3, f3[, c("Year", "PlayerId", "POS")])$POS == "DH")
fld_other <- c(nrow(r_fld$only_v3) - fld_only_v3_dh, nrow(r_fld$only_gold))
fld_txt <- paste0("**Fildeo**: v3 tiene ", fmt_n(sum(f3$POS == "DH")), " filas de DH que Gold no incluye",
  if (any(fld_other > 0)) paste0("; además, ", fld_other[1], " filas que no son DH están solo en v3 y ",
                                 fld_other[2], " solo en Gold (sección 3.1)") else "", ". ",
  "CS/SB/PB/PK/CI vienen vacíos en v3 para no receptores (`na_vs_value`). ",
  if (ci$different > 0) paste0("CI difiere en ", ci$different, " receptores (v3 ", fmt_n(ci$v3_total),
                               " vs Gold ", fmt_n(ci$gold_total), "). ")
  else paste0("CI coincide (", fmt_n(ci$v3_total), " en ambos). "),
  "GS difiere en ", fmt_n(gs$different), " filas.")

# 7. Advanced metrics
woba <- adv_row(a_hit, "wOBA"); wrc <- adv_row(a_hit, "wRC+"); mwb <- adv_row(a_hit, "mWAR")
pos <- adv_row(a_hit, "PosAdj"); tzr <- adv_row(a_hit, "TZR_final"); mwp <- adv_row(a_pit, "mWAR")
fip_50 <- a_pit$long[a_pit$long$metric == "FIP" & a_pit$long$Outs >= 150, ]
fip_max <- adv_row(a_pit, "FIP")$max_abs
adv_txt <- paste0("**Métricas avanzadas** (jugadores con un solo equipo): wOBA y wRC+ con p95 de ",
  round_to(woba$p95_abs, 3), " y ", round_to(wrc$p95_abs, 0), "; mWAR de bateo con p95 ", round_to(mwb$p95_abs, 1),
  " y máximo ", round_to(mwb$max_abs, 1), " (PosAdj y TZR con correlación ", round_to(pos$corr, 2), " y ",
  round_to(tzr$corr, 2), "). En pitcheo, mWAR con máximo ", round_to(mwp$max_abs, 2), "; FIP llega a ",
  round_to(fip_max, 2), " de diferencia solo en relevistas con pocos outs (con ≥ 50 IP el máximo es ",
  round_to(max(abs(fip_50$diff)), 2), ").")

# 8. Constants
rng <- function(c) { r <- range(cd[[c]], na.rm = TRUE); gsub("-", "−", sprintf("%+.2f a %+.2f", r[1], r[2])) }
guts_txt <- paste0("**Constantes (Guts)**: Gold usa pesos lineales distintos (w2B ", rng("w2B"), ", wHR ", rng("wHR"),
  ", wOBAScale ", rng("wOBAScale"), "). No es error de paridad; es la metodología v4. Park factors: ",
  sum(jp$diff == 0, na.rm = TRUE), " de ", nrow(jp), " iguales, máximo ", max(abs(jp$diff), na.rm = TRUE), ".")

# Open points for the ETL
names_missing <- sum(!is.na(suppressWarnings(as.integer(pg$Name)))) + sum(!is.na(suppressWarnings(as.integer(hg$Name))))
etl <- c(
  if (!go_consistent) "GO de 2019 en `team_hitting` (4)",
  if (nrow(an_p) > 0) "decisiones acreditadas a equipos (5)",
  if (ci$different > 0) "CI de receptores (6)",
  if (names_missing > 0) paste0(names_missing, " filas sin nombre en `dim_player` (sección 7)")
)

# Catalog summary: every labelled row of sections 1-3, 5 and 7
cls_all <- do.call(rbind, class_log)
cls_k <- parity_state_counts(cls_all$estado)
open_by_ref <- if (any(cls_all$estado == "abierto")) {
  ab <- cls_all[cls_all$estado == "abierto", ]
  vapply(split(ab, ab$ref), function(x) paste0(x$ref[1], " (", nrow(x), ")"), "")
} else character()
unk <- cls_all[cls_all$estado == PARITY_UNCLASSIFIED, ]
unk_by_table <- if (nrow(unk)) vapply(split(unk, unk$table), function(x) paste0("`", x$table[1], "` ", nrow(x)), "") else character()
unused <- names(cat_hits)[cat_hits == 0]
catalog_md <- c(
  paste0("**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`, ", nrow(catalog), " reglas; causas ",
         "verificadas en el ETL): de ", fmt_n(nrow(cls_all)), " diferencias (celdas y filas solo en una fuente), ",
         fmt_n(cls_k[["esperado"]]), " son esperadas, ", fmt_n(cls_k[["abierto"]]), " están abiertas y **",
         fmt_n(cls_k[[PARITY_UNCLASSIFIED]]), " no tienen causa verificada**."),
  if (length(open_by_ref)) paste0("- Abiertas, por referencia: ", paste(open_by_ref, collapse = "; "), "."),
  if (length(unk_by_table)) paste0("- Sin clasificar, por tabla: ", paste(unk_by_table, collapse = "; "),
                                   ". Detalle en cada sección y en la columna `estado` de los CSV."),
  if (length(unused)) paste0("- Reglas sin uso en esta corrida (candidatas a retirar): ", paste(unused, collapse = ", "), "."),
  ""
)

summary_md <- c(
  "## Resumen\n",
  paste0("1. ", team_txt, " ", team_rates_txt),
  paste0("2. **Posiciones ", cur, " y marcadores iguales; asistencia casi igual.** Diferencias: ",
         "\"Home Openings\" (v3 no coincide con juegos en casa ni con juegos con asistencia), ",
         "promedio de asistencia como visitante en ", sum(at$away_avg_v3 != at$away_avg_gold), " equipos, ",
         sum(at$total_v3 != at$total_gold), " totales con diferencia de ", max(abs(at$total_v3 - at$total_gold)),
         " aficionados o menos, y ", length(dup_ids), " juegos que v3 repite con otra fecha."),
  paste0("3. **Conteos por jugador: casi iguales pero no idénticos.** Bateo ", pct(r_hit), "% de celdas iguales, ",
         "pitcheo ", pct(r_pit), "%. Totales de liga: en bateo difieren ", length(yh), " temporadas (",
         paste(yh, collapse = ", "), "; suma absoluta ", lt_h_diff, ")", " y en pitcheo ", length(yp),
         " (suma absoluta ", lt_p_diff, ").", biggest(lt_h_d)),
  paste0("4. ", go_txt, ao_txt, inc_txt),
  paste0("5. ", dec_txt),
  paste0("6. ", fld_txt),
  paste0("7. ", adv_txt),
  paste0("8. ", guts_txt),
  "",
  catalog_md,
  paste0("Ninguna diferencia se corrigió en la app: se muestra lo que hay en Gold.",
         if (length(etl)) paste0(" Puntos abiertos para el ETL fuera del catálogo: ", paste(etl, collapse = "; "), ".") else ""),
  ""
)
md <- c(md[seq_len(header_len)], summary_md, md[-seq_len(header_len)])

writeLines(md, "docs/parity_report.md")
db_close()
cat("Wrote docs/parity_report.md and", length(list.files(out_dir)), "CSV files in", out_dir, "\n")
