# ======================================================
# LMB Analytics - Theme & UI helpers
# Misma identidad visual que la app de historia de la LMB
#   bg #F4F6F9 | fg #0F172A | primary #1E293B | secondary #D97706
#   Public Sans (texto) / Chivo (títulos) / JetBrains Mono (cifras)
# ======================================================

lmb_pal <- list(
  bg        = "#F4F6F9",
  fg        = "#0F172A",
  primary   = "#1E293B",
  secondary = "#D97706",
  muted     = "#64748B",
  border    = "#E2E8F0",
  surface   = "#FFFFFF",
  stripe    = "#F8FAFC",
  good      = "#15803D",
  bad       = "#DC2626"
)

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
    highlightColor    = "#FEF3C7",
    cellPadding       = "5px 10px",
    style             = list(fontSize = "0.82rem"),
    headerStyle       = list(
      background    = "#F1F5F9",
      color         = lmb_pal$primary,
      fontFamily    = "Chivo, sans-serif",
      fontWeight    = 700,
      fontSize      = "0.74rem",
      textTransform = "uppercase",
      letterSpacing = "0.03em",
      borderBottom  = paste0("2px solid ", lmb_pal$secondary),
      "&:hover[aria-sort]"  = list(background = "#E2E8F0"),
      "&[aria-sort='ascending'], &[aria-sort='descending']" =
        list(background = "#E2E8F0")
    ),
    cellStyle         = list(fontVariantNumeric = "tabular-nums"),
    searchInputStyle  = list(
      width = "100%", borderRadius = "0.5rem", padding = "6px 10px",
      border = paste0("1px solid ", lmb_pal$border)
    ),
    pageButtonStyle        = list(borderRadius = "0.4rem"),
    pageButtonActiveStyle  = list(backgroundColor = lmb_pal$primary, color = "#fff"),
    pageButtonHoverStyle   = list(backgroundColor = "#E2E8F0"),
    pageButtonCurrentStyle = list(backgroundColor = lmb_pal$primary, color = "#fff")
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

# Tabla DT con el estilo de la app (dom 't', compacta, sin bordes pesados)
lmb_dt <- function(data, page_length = 20, scroll_x = TRUE, dom = "t",
                   column_defs = NULL, ...) {
  opts <- list(dom = dom, pageLength = page_length, scrollX = scroll_x,
               autoWidth = FALSE)
  if (!is.null(column_defs)) opts$columnDefs <- column_defs
  DT::datatable(
    data,
    rownames = FALSE,
    class    = "compact stripe hover lmb-dt",
    fillContainer = FALSE,
    options  = opts,
    ...
  )
}

# Capa para gt: la envoltura .lmb-gt (ver www/lmb.css) neutraliza el fondo
lmb_gt_wrap <- function(...) htmltools::div(class = "lmb-gt", ...)
