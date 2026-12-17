# ======================================================
# LMB Analytics - Number formatting for stat tables
# Gold publishes unrounded values; display rounding lives here so every
# table shows the same number of decimals for the same metric.
# ======================================================

stat_digits <- c(
  # Rate stats shown with 3 decimals
  AVG = 3, OBP = 3, SLG = 3, OPS = 3, BABIP = 3, ISO = 3, wOBA = 3,
  `SB%` = 3, `F%` = 3, `CS%` = 3, PosFTE = 3, rpL = 3, PyWPct = 3, wPct = 3,
  # Pitching / fielding rates with 2 decimals
  ERA = 2, WHIP = 2, FIP = 2, xFIP = 2, pFIP = 2, cFIP = 2, RA9 = 2, RAA9 = 2,
  `K/9` = 2, `BB/9` = 2, `H/9` = 2, `R/9` = 2, `HR/9` = 2, `W/9` = 2,
  `K/BB` = 2, `BB/K` = 2, `GO/AO` = 2, `P/INN` = 2, `AB/HR` = 2,
  `RF/G` = 2, `RF/9` = 2, `E/9` = 2, `A/9` = 2, `PO/9` = 2, `DP/9` = 2, CERA = 2,
  WPA = 2, LI = 2, `WPA/LI` = 2, Clutch = 2, pLI = 2, dRPW = 2,
  # Run values, WAR and percentages (0-100 scale in Gold) with 1 decimal
  mWAR = 1, mWAR_bat = 1, wRAA = 1, wRC = 1, BatRuns = 1, BsR = 1, PosAdj = 1,
  Replacement = 1, RE24 = 1, RE24_pit = 1, INN = 1, DRS_proxy = 1, TZR = 1,
  TZR_final = 1, PosAdj_fld = 1, HRPCT = 1, BaseRuns = 1, BaseRuns_diff = 1,
  # Indexes (100 = league average) with no decimals
  `wRC+` = 0, `ERA-` = 0, `FIP-` = 0, `pFIP-` = 0, `xFIP-` = 0, `RA9-` = 0
)

# Decimals for a column name; percentage columns default to 1.
digits_for <- function(name) {
  if (name %in% names(stat_digits)) return(unname(stat_digits[[name]]))
  if (grepl("%$", name)) return(1)
  NA_integer_
}

# Whole number with thousands separator, for KPIs and labels.
fmt_int <- function(x) formatC(round(x), format = "d", big.mark = ",")
