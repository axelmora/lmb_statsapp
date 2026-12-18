# ======================================================
# Catalog of known v3 vs Gold differences (scripts/parity_known_issues.csv)
#
# Used by scripts/parity_v3_vs_gold.R to label every difference as
# "esperado" (documented model/source difference), "abierto" (known, not
# solved in Gold) or "sin clasificar" (no verified cause: needs review).
# Rules are tried in file order and the first match wins. A rule with
# max_abs only matches diff rows with |gold - v3| <= max_abs, so a regression
# beyond the documented size is never hidden.
# ======================================================

PARITY_CATALOG_COLS <- c("id", "table", "kind", "seasons", "keys", "pos", "stats", "max_abs",
                         "estado", "ref", "nota")
PARITY_KINDS <- c("diff", "na_vs_value", "only_v3", "only_gold")
PARITY_STATES <- c("esperado", "abierto")
PARITY_UNCLASSIFIED <- "sin clasificar"

read_parity_catalog <- function(path = "scripts/parity_known_issues.csv") {
  cat_df <- utils::read.csv(path, comment.char = "#", colClasses = "character", na.strings = "",
                            encoding = "UTF-8", check.names = FALSE)
  miss <- setdiff(PARITY_CATALOG_COLS, names(cat_df))
  if (length(miss)) stop("parity catalog: missing columns ", paste(miss, collapse = ", "), call. = FALSE)
  cat_df <- cat_df[, PARITY_CATALOG_COLS]
  bad <- function(cond, what) if (any(cond)) stop("parity catalog: ", what, ": ",
                                                   paste(cat_df$id[cond], collapse = ", "), call. = FALSE)
  bad(is.na(cat_df$id) | duplicated(cat_df$id), "empty or duplicated id")
  bad(!cat_df$kind %in% PARITY_KINDS, "invalid kind")
  bad(!cat_df$estado %in% PARITY_STATES, "invalid estado")
  for (col in c("table", "seasons", "keys", "pos", "stats", "ref", "nota")) bad(is.na(cat_df[[col]]), paste("empty", col))
  max_abs <- suppressWarnings(as.numeric(cat_df$max_abs))
  bad(!is.na(cat_df$max_abs) & (is.na(max_abs) | max_abs < 0), "max_abs must be a number >= 0")
  cat_df$max_abs <- max_abs
  cat_df
}

# "*" matches anything; otherwise a "|" list of exact values
.catalog_match <- function(rule, x) {
  if (identical(rule, "*")) return(rep(TRUE, length(x)))
  as.character(x) %in% strsplit(rule, "|", fixed = TRUE)[[1]]
}

# Labels each row. Vectors have one element per row (NA when the table has no
# such column, e.g. pos for teams or diff for only_* rows). Returns a data
# frame with estado, catalog_id, ref and nota, plus the attribute "hits"
# (rows matched per catalog id, 0 for unused rules).
classify_parity <- function(catalog, table, kind, season, key = NA, pos = NA, stat = NA, diff = NA) {
  n <- max(length(season), length(key), length(pos), length(stat), length(diff))
  rec <- function(x) {
    if (length(x) == 1L) return(rep(x, n))
    if (length(x) != n) stop("classify_parity: vectors must have length 1 or ", n, call. = FALSE)
    x
  }
  season <- rec(season); key <- rec(key); pos <- rec(pos); stat <- rec(stat); diff <- rec(diff); kind <- rec(kind)
  out <- data.frame(estado = rep(PARITY_UNCLASSIFIED, n), catalog_id = NA_character_,
                    ref = NA_character_, nota = NA_character_, stringsAsFactors = FALSE)
  hits <- stats::setNames(integer(nrow(catalog)), catalog$id)
  for (i in seq_len(nrow(catalog))) {
    r <- catalog[i, ]
    if (!table %in% strsplit(r$table, "|", fixed = TRUE)[[1]]) next
    m <- is.na(out$catalog_id) & kind == r$kind & .catalog_match(r$seasons, season) &
      .catalog_match(r$keys, key) & .catalog_match(r$stats, stat) &
      (identical(r$pos, "*") | .catalog_match(r$pos, pos))
    if (!is.na(r$max_abs)) m <- m & !is.na(diff) & abs(diff) <= r$max_abs
    m[is.na(m)] <- FALSE
    if (!any(m)) next
    out$estado[m] <- r$estado; out$catalog_id[m] <- r$id; out$ref[m] <- r$ref; out$nota[m] <- r$nota
    hits[[r$id]] <- sum(m)
  }
  attr(out, "hits") <- hits
  out
}

# Count rows per estado, always in the same order
parity_state_counts <- function(estado) {
  lv <- c(PARITY_STATES, PARITY_UNCLASSIFIED)
  stats::setNames(as.integer(table(factor(estado, levels = lv))), lv)
}
