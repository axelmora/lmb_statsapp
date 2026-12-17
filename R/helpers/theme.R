# ======================================================
# LMB Analytics - Theme & UI helpers
# Misma identidad visual que la app de historia de la LMB
#   bg #F4F6F9 | fg #0F172A | primary #1E293B | secondary #D97706
#   Public Sans (texto) / Chivo (títulos) / JetBrains Mono (cifras)
# ======================================================

# Single source for every colour in the app: the bslib theme, the CSS
# variables (lmb_css_vars), tables and plots all read from here.
lmb_pal <- list(
  bg          = "#F4F6F9",
  fg          = "#0F172A",
  primary     = "#1E293B",
  secondary   = "#D97706",
  accent_dark = "#B45309",
  muted       = "#64748B",
  line        = "#94A3B8",
  nav_text    = "#CBD5E1",
  border      = "#E2E8F0",
  header_bg   = "#F1F5F9",
  surface     = "#FFFFFF",
  stripe      = "#F8FAFC",
  hover       = "#FEF3C7",
  good        = "#15803D",
  good_soft   = "#DCFCE7",
  bad         = "#DC2626",
  bad_soft    = "#FEE2E2",
  warn_soft   = "#FEF3C7",
  pct_low     = "#93C5FD",
  pct_high    = "#FDBA74"
)

# The palette as CSS custom properties (--lmb-<name>), used by www/lmb.css.
lmb_css_vars <- function() {
  vars <- paste0("  --lmb-", gsub("_", "-", names(lmb_pal)), ": ", unlist(lmb_pal), ";",
                 collapse = "\n")
  htmltools::tags$style(paste0(
    ":root {\n", vars, "\n",
    "  --lmb-accent: ", lmb_pal$secondary, ";\n",
    "  --lmb-radius: 0.7rem;\n",
    "  --lmb-mono: \"JetBrains Mono\", ui-monospace, SFMono-Regular, Menlo, monospace;\n}"
  ))
}

# ---- bslib theme (Bootstrap 5) ----------------------------------------
lmb_theme <- function() {
  bslib::bs_theme(
    version        = 5,
    bg             = lmb_pal$bg,
    fg             = lmb_pal$fg,
    primary        = lmb_pal$primary,
    secondary      = lmb_pal$secondary,
    base_font      = bslib::font_google("Public Sans"),
    heading_font   = bslib::font_google("Chivo"),
    code_font      = bslib::font_google("JetBrains Mono"),
    "font-size-base"      = "0.9rem",
    "border-radius"       = "0.6rem",
    "border-radius-sm"    = "0.4rem",
    "border-radius-lg"    = "0.9rem",
    "card-border-color"   = lmb_pal$border,
    "card-cap-bg"         = "transparent",
    "input-border-color"  = lmb_pal$border,
    "input-focus-border-color" = lmb_pal$secondary
  )
}

# ---- Tema global para todas las tablas reactable -----------------------
# Se activa con options(reactable.theme = lmb_reactable_theme()) en app.R,
# así no hay que tocar cada tabla de cada módulo.
lmb_reactable_theme <- function() {
  reactable::reactableTheme(
    color             = lmb_pal$fg,
    backgroundColor   = lmb_pal$surface,
    borderColor       = lmb_pal$border,
    stripedColor      = lmb_pal$stripe,
    highlightColor    = lmb_pal$hover,
    cellPadding       = "5px 10px",
    style             = list(fontSize = "0.82rem"),
    headerStyle       = list(
      background    = lmb_pal$header_bg,
      color         = lmb_pal$primary,
      fontFamily    = "Chivo, sans-serif",
      fontWeight    = 700,
      fontSize      = "0.74rem",
      textTransform = "uppercase",
      letterSpacing = "0.03em",
      borderBottom  = paste0("2px solid ", lmb_pal$secondary),
      "&:hover[aria-sort]"  = list(background = lmb_pal$border),
      "&[aria-sort='ascending'], &[aria-sort='descending']" =
        list(background = lmb_pal$border)
    ),
    cellStyle         = list(fontVariantNumeric = "tabular-nums"),
    searchInputStyle  = list(
      width = "100%", borderRadius = "0.5rem", padding = "6px 10px",
      border = paste0("1px solid ", lmb_pal$border)
    ),
    pageButtonStyle        = list(borderRadius = "0.4rem"),
    pageButtonActiveStyle  = list(backgroundColor = lmb_pal$primary, color = lmb_pal$surface),
    pageButtonHoverStyle   = list(backgroundColor = lmb_pal$border),
    pageButtonCurrentStyle = list(backgroundColor = lmb_pal$primary, color = lmb_pal$surface)
  )
}

# ---- Componentes UI reutilizables ---------------------------------------

# Encabezado de página: título + subtítulo corto
lmb_page_header <- function(title, subtitle = NULL, ...) {
  htmltools::div(
    class = "lmb-page-header",
    htmltools::div(
      htmltools::h2(title),
      if (!is.null(subtitle)) htmltools::p(subtitle)
    ),
    htmltools::div(class = "lmb-page-header-actions", ...)
  )
}

# Tarjeta con título (reemplaza box() de bs4Dash)
lmb_card <- function(title = NULL, ..., full_screen = FALSE, class = NULL) {
  if (full_screen) {
    return(bslib::card(
      class = paste(c("lmb-card", class), collapse = " "),
      full_screen = TRUE,
      if (!is.null(title)) bslib::card_header(title),
      bslib::card_body(...)
    ))
  }
  # Tarjeta Bootstrap simple: crece con su contenido (sin comportamiento "fill")
  htmltools::div(
    class = paste(c("card", "lmb-card", "lmb-card-plain", class), collapse = " "),
    if (!is.null(title)) htmltools::div(class = "card-header", title),
    htmltools::div(class = "card-body", ...)
  )
}

# Barra de filtros compacta (los selectInput quedan en una sola fila)
lmb_toolbar <- function(...) {
  htmltools::div(class = "lmb-toolbar", ...)
}

lmb_field <- function(...) {
  htmltools::div(class = "lmb-field", ...)
}

# KPI compacto (reemplaza valueBox() de bs4Dash)
lmb_kpi <- function(title, value_output, icon_name = NULL) {
  bslib::value_box(
    title      = title,
    value      = value_output,
    showcase   = if (!is.null(icon_name)) shiny::icon(icon_name),
    class      = "lmb-kpi",
    height     = "auto"
  )
}
