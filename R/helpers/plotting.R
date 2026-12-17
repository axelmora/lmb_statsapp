# ======================================================
# Plotting Helpers
# ======================================================

# Tema ggplot2 consistente con la interfaz (fondo transparente, ejes suaves)
theme_lmb <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", color = lmb_pal$fg),
      plot.subtitle    = ggplot2::element_text(color = lmb_pal$muted),
      axis.title       = ggplot2::element_text(color = lmb_pal$muted, size = base_size - 1),
      axis.text        = ggplot2::element_text(color = lmb_pal$muted),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = lmb_pal$border),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_text(color = lmb_pal$muted),
      plot.background  = ggplot2::element_rect(fill = "transparent", color = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", color = NA)
    )
}

plot_woba_trend <- function(df, player_name) {
  ggplot(df, aes(x = game_date, y = wOBA)) +
    geom_line(color = lmb_pal$primary, linewidth = 1) +
    geom_point(color = lmb_pal$secondary, size = 2) +
    labs(
      title = paste("wOBA Trend:", player_name),
      x = "Game Date",
      y = "wOBA"
    ) +
    theme_lmb(base_size = 13)
}
