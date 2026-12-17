# LMB Analytics — nueva interfaz

**Dependencia nueva:** `bslib` (>= 0.7). Ya no se usan `bs4Dash` ni `shinythemes`.

## Qué cambió
- `app.R`: `bs4DashPage` -> `bslib::page_navbar` (barra superior compacta, sin sidebar ni controlbar).
- Filtros: ahora viven en una barra dentro de cada página (Jugadores y Equipos).
- Tema: paleta/fuentes de la app de historia (bg #F4F6F9, primary #1E293B, secondary #D97706; Public Sans / Chivo / JetBrains Mono).
- `www/lmb.css`: estilos de la interfaz (reemplaza el bloque de CSS de modo oscuro).
- `R/helpers/theme.R`: tema bslib, tema global de reactable (`options(reactable.theme = ...)`) y componentes `lmb_card()`, `lmb_toolbar()`, `lmb_kpi()`, `lmb_dt()`.
- `R/helpers/plotting.R`: `theme_lmb()` para ggplot.
- Todos los módulos con UI migrados de `box()/valueBox()/tabItem()` a `card()/value_box()/navset_pill()`.

## Correcciones menores encontradas
- `mod_team_comparison.R` usaba `stan_lmb`, que no existe en `app.R`; ahora usa el argumento `lmb_std`.
- `server_game_logs` estaba duplicada en `module_standings.R`; se dejó solo la de `module_game_logs.R`.
- `seasons`/`current_teams` se pisaban entre `mod_player_filters.R` y `mod_team_filters.R`; ahora tienen nombres propios.
- La carpeta `R /` (con espacio al final) se normalizó a `R/`.
