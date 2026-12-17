# Plan de migración: v3 (.rds) → DuckDB Gold (lmb_etl_v4)

Fase 0: diagnóstico. No se modificó código de la app. Rama: `migrate-duckdb-gold`.
Fecha: 2026-12-17. Archivo inspeccionado: `data/lmb_gold.duckdb` (64.5 MB), siempre abierto con `read_only = TRUE`.

---

## 0. Resumen

| Tema | Hallazgo |
|---|---|
| Cobertura | Gold tiene 2005–2026: 22 `season_key`, con 2018 dividida en `2018.1`/`2018.2` y sin 2020. v3 cubre las mismas temporadas. **No faltan temporadas**: el supuesto de que el snapshot sería solo 2025 no aplica. |
| Tipo de juego | Solo temporada regular (`game_type = 'R'`, `game_type2 = 'RS'`) en las 22 temporadas. **No hay playoffs**. v3 tampoco los tenía. |
| Snapshot | `model_version = v4.2` en las 22 temporadas. Métricas calculadas el 2026-12-17 entre 01:35 y 01:37 (`model_runs.calculated_at`). Último juego cargado: 2026-08-06. |
| `duckdb` | El paquete 1.5.0 abre el archivo (`select version()` → `v1.5.0`). Está en la librería del sistema, **no en `renv`**. |
| Faltantes | Transacciones, roster actual (con número de uniforme) y capacidad de estadios. Lo demás existe en Gold directo o se puede derivar. Ver §4. |
| Diferencia clave | v3 tiene **una fila por jugador-temporada**: suma los equipos y deja el último como `Team`. Gold tiene **una fila por jugador-equipo-temporada, sin fila total**: 1,020 casos de bateo y 1,451 de pitcheo con más de un equipo. |
| Diferencia clave | `IP` cambia de significado. En v3 es notación de béisbol (105.2); en Gold es decimal (105.667), y la notación está en `IP_display`. |

### Alertas de calidad (pediste que te avisara)

1. **No hay checks `failed` ni `not_run` en `etl_dq_results`.** Sus severidades son solo `info`, `warn` y `error`. En cambio, `etl_run_log` tiene **5 corridas `backfill` con `dq=failed` y publicación BLOQUEADA** (2026-12-16, 58 errores en total):
   - Los errores: `batting_runs_eq_final_score`, `pitching_runs_eq_opp_score`, `pitching_side_swapped_suspect` y `duplicate_batting_rows` (36 llaves duplicadas en 2016).
   - Las corridas posteriores reclasifican esos mismos juegos como `warn` con el sufijo `_documentado` (catálogo `dq_known_issues`).
   - Las corridas `metrics` publicadas tienen `dq=passed`, 0 errores y 60 warn. Hay además 2 corridas `partial` con 1 y 2 juegos `failed` en la extracción.
2. **La corrida de métricas de 2026 no tiene estado final.** `metrics_20261216173742_5774` escribió `model_runs` (2026) y 126 filas en `etl_dq_results`, pero **no aparece en `etl_run_log`**. La última corrida registrada es la de 2025 (`metrics_..._7306`). Su estado equivale a "not_run/sin registrar": **confirma si 2026 quedó bien publicado.**
3. **Hay reconstrucción pendiente en todas las temporadas.** Las notas de las últimas corridas dicen `rebuild_pendiente=bronze_parser:2005(863),…,2026(925) gold_metrics:2026`. `etl_ingest_log` registra 4 huellas de parser distintas (`parser_fp`). Parece que Silver/Gold se construyeron con un parser anterior al actual. **Confirma si este snapshot es el definitivo** o si habrá otro tras el rebuild; eso afecta la paridad de la Fase 2.
4. Warns que conviene conocer:
   - `wpa_game_sum_vs_result`: entre 92 y 216 juegos por temporada donde la suma de WPA del local se aleja más de 0.08 del resultado. Afecta la confianza en WPA, LI y Clutch.
   - `player_without_bio`: de 1 a 15 jugadores por temporada.
   - `season_key_vs_boxscore`: todos los juegos de 2018.
   - `game_without_pbp`: 1 juego en cada una de 2015, 2018.2 y 2023.
   - `etl_season_coverage.pct_final_games_loaded` > 100 % en todas las temporadas: hay más juegos en Silver que juegos "Final" en el calendario. Es probable que sean juegos suspendidos y reanudados, pero conviene confirmarlo.

---

## 1. Mapa de la app actual

### 1.1 Lecturas de datos

Todas las lecturas son `readRDS` sobre `data/cache/*.rds`. Casi todas están en `app.R`, con estas excepciones, que rompen la regla de "una sola capa":

| Archivo | Lee | Comentario |
|---|---|---|
| `R/modules/mod_player_filters.R` | `hitting.rds` | Al cargar el archivo, para las opciones de temporada y equipo. |
| `R/modules/mod_team_filters.R` | `team_hitting.rds` | Igual. |
| `R/modules/module_reports.R` | `team_hitting_2025.rds`, `team_pitching_2025.rds`, `teams.rds`, `stan_lmb.rds` | Dentro del servidor del módulo (una vez por sesión). |
| `R/modules/mod_chatbot.R` | `data/rag_embeddings.rds` | **No existe**, así que el RAG está apagado sin avisar. |

### 1.2 Pestañas, módulos y datos

| Pestaña | Módulo (UI / server) | Objetos | Columnas usadas |
|---|---|---|---|
| Inicio | `app.R` | `hitting`, `team_hitting` | `Year`, `PlayerId`, `Season`, `Team` (KPIs) |
| Jugadores (Bateo/Pitcheo/Fildeo) | `playerFilters*`, `ui/server_player_stats` | `hitting`, `pitching`, `fielding` | Todas. Filtra por `Year`, `Team`, `Qualified`; ordena por `OPS`; oculta `PlayerId`, `dRPW`, `rpL`, `Qualified`, `cFIP`, `PosAdj`, `Replacement`, `DRS_proxy`. |
| Equipos › Estadísticas | `teamFilters*`, `ui/server_team_stats` | `team_hitting`, `team_pitching`, `team_fielding` | Todas. Filtra por `Season`, `Team` (nombre completo). |
| Equipos › Rosters | `ui/server_rosters` | `rosters` | `Number`, `Name`, `Position`, `Birth date`, `Birth Country`, `Bats`, `Throws`, `Team`, `position_group` |
| Equipos › Transacciones | `ui/server_transactions` | `trans` | `Date`, `Type`, `Team`, `Player Name`, `Description` |
| Comparar › Jugadores | `playerComparison*` | `hitting_cp`, `pitching_cp`, `*_cp_cum` | Columnas fijas de cada tabla (ver §3). **Une por `Name`.** |
| Comparar › Equipos | `teamComparison*` | `team_hitting`, `team_pitching`, `teams_ref`, `logos`, `lmb_std` | 20 variables de bateo y 24 de pitcheo, `wPct`, `TeamId`, `logo`. Temporada fija `2026L`. |
| Posiciones › Zonas / Liga | `server_std` | `stan_nte`, `stan_sur`, `stan_lmb` | Las 15 columnas, mostradas tal cual. |
| Posiciones › Cabeza a cabeza | `server_h2h` | `hth_nte_matrix`, `hth_sur_matrix` | Matriz de 10×10 con texto "W-L". |
| Posiciones › Evolución | `server_std_evol` | `*_leader_long`, `team_colors_*` | `date`, `team`, `rank` |
| Game Logs | `server_game_logs` | `game_logs` | Las 10 columnas, incluido el HTML del enlace al box score. Solo 2026. |
| Más › Ritmo de juego | `server_game_pace` | `lmb_pace`, `lmb_pace_venue` | `Hits/9in`, `Runs/9in`, `Pitches/Pitcher`, `Time/Pitch`, `Time/PA`, `Time/9inGame` (liga y por estadio) |
| Más › Asistencia | `server_att` | `lmb_att` | Las 9 columnas. KPIs con `Total Home Attendance`, `Home Openings`, `Capacity`, `High Home Attendance`. |
| Más › Guts y PF | `server_guts` | `guts`, `pf` | Todas (constantes por temporada; PF en formato ancho 2019–2025 + `Avg 5 Yrs`). |
| Más › Reportes | `server_reports` | `hitting`, `team_hitting` + los 4 `.rds` propios | Cualquier columna (el usuario elige). Temporadas fijas `2024:2025`. |
| Asistente | `chatbot*` | 9 tablas: `hitting`, `pitching`, `fielding`, `team_*`, `rosters`, `trans`, `game_logs` | El esquema se arma solo con `colnames()`. El LLM genera código R que se evalúa sobre esas tablas. |

### 1.3 Filtros

- **Jugadores:** Temporada (`All` + años), Equipo (abreviatura, depende de la temporada) y Calificados (`All`/`YES`/`NO`, por defecto `YES`).
- **Equipos:** Temporada (solo visible en Estadísticas) y Equipo (nombre completo). Rosters y Transacciones solo usan Equipo.
- Los dos módulos de filtros son independientes: no se comparte la selección entre pestañas.

### 1.4 Código muerto y defectos encontrados (sin corregir aún)

- `R/modules/mod_filters.R` no se carga desde ningún lado. `R/global.R` está vacío. Las funciones de `data_cleaning.R` (`clean_player_stats`) y `utils.R` (`safe_read_player_stats`) y la función `plot_woba_trend` de `plotting.R` no se llaman nunca.
- La comparación de jugadores une por `Name`. En `hitting_cp` hay 17 pares (temporada, nombre) repetidos, y en Gold hay 173 nombres compartidos por más de un `player_id`. **Se puede mostrar al jugador equivocado.**
- `teamComparisonServer` recibe `current_season = reactive(2026L)` fijo. El "Bateo vs Pitcheo" de Reportes tiene las temporadas fijas en `2024:2025`.
- `hitting_higher_is_better` incluye `K%`; para bateadores, menos `K%` es mejor, así que las etiquetas de cuadrante salen al revés.
- Team comparison une la tabla de posiciones por nombre corto (`"Toros"`) contra `teams_ref$Team_short`.
- `renv.lock` aún registra `bs4Dash`, `fresh`, `shinythemes` y `waiter`, que ya no se usan.

---

## 2. Inventario de Gold

39 tablas en el esquema `gold`, sin vistas. Columnas completas: ver el anexo A. Llaves **verificadas como únicas** con `GROUP BY … HAVING count(*) > 1` = 0.

| Tabla | Filas | Granularidad / llave única | Uso previsto |
|---|---:|---|---|
| `player_hitting` | 8,888 | `Year, PlayerId, Team` | Jugadores › Bateo, perfil, líderes, comparador |
| `player_pitching` | 10,128 | `Year, PlayerId, Team` | Jugadores › Pitcheo |
| `player_fielding` | 27,725 | `Year, PlayerId, Team, POS` | Jugadores › Fildeo |
| `hitting_season_base` / `pitching_season_base` / `fielding_season_base` | 8,888 / 10,128 / 27,725 | `season_key, player_id, team_id` (+`position_code`) | Conteos con `team_id`; totales multi-equipo |
| `hitting_game_log` / `pitching_game_log` | 383,461 / 166,985 | `season_key, game_id, player_id, team_id` | Tendencia por juego, ritmo |
| `hitting_game_cumulative` / `pitching_game_cumulative` | igual que los logs | ídem | Tendencia acumulada del perfil |
| `team_hitting` / `team_pitching` / `team_fielding` | 336 c/u | `Season, Team` (nombre completo) | Equipos › Estadísticas, comparador de equipos |
| `dim_team` | 352 | `team_id, year` | Catálogo de equipos (reemplaza `teams_ref`) |
| `dim_player` | 4,871 | `player_id` | Bio y buscador |
| `player_season_bio` | 18,458 | `season_key, player_id, team_id` | Edad, origen, bat/lanza por temporada |
| `dim_game` | 17,948 | `game_id` | Game logs, asistencia, ritmo |
| `team_game_results` | 35,896 | `season_key, team_id, game_id` | Rachas, últimos 10 |
| `standings_current` | 368 | `season_key, team_id` (20 equipos en 2026, al 2026-08-06) | Posiciones |
| `standings_daily` | 38,970 | `season_key, game_date, team_id` | Evolución |
| `hth_results` | 4,894 | `season_key, team_id, opp_team_id` | Cabeza a cabeza |
| `team_attendance_season` | 368 | `season_key, team_id` | Asistencia |
| `venue_pace_season` | 385 | `season_key, venue_id` | Ritmo por estadio |
| `weights_master` | 22 | `Season` | Guts |
| `park_factors` | 368 | `season_key, team_id` | Park factors (formato largo) |
| `wpa_batting_season` / `wpa_pitching_season` | 8,357 / 9,853 | `season_key, player_id, team_id` | Ya incluido en `player_*` (`WPA`, `LI`, `Clutch`) |
| `model_runs`, `etl_*` | — | — | Pie "Datos al" y validación al arrancar |
| `batted_balls`, `re24_matrix`, `weights_data`, `totals_hitting` | — | — | Sin uso en la app actual. `batted_balls` permitiría spray charts (futuro). |

### Puntos de cuidado

- **Llaves de equipo inconsistentes.**
  - `player_*` usa `Team` = abreviatura (`SLT` en 2025, `SLW` en 2026) y **no tiene `team_id`**.
  - `team_*` usa `Team` = nombre completo, también sin `team_id`.
  - En `park_factors`, `team_id` es en realidad la abreviatura (`VARCHAR`, p. ej. `"MVA"`).
  - Verifiqué que (temporada, abreviatura) → `team_id` es 1:1 en las 368 combinaciones, y coincide con `dim_team.abbreviation` de ese año. (temporada, nombre completo) → `dim_team` también es 1:1 (336/336).
  - Propuesta: la capa de datos resuelve una sola vez a `team_id` con `dim_team`, y de ahí en adelante todo se une por ID. **Sugerencia para el ETL** (no lo toco): publicar `team_id` en `player_*`, `team_*` y `park_factors`.
- **Temporadas partidas.** `2018.1`/`2018.2` corresponden a `dim_team.year = 2018`. Las tablas `team_*` **no tienen 2018** (v3 tampoco).
- **Tipos.** `Year`/`Season`/`season_key` son `VARCHAR`; `year` es `INTEGER`. Las tablas `team_hitting` y `team_fielding` repiten la temporada en `Season` y en `Year`.
- **Nulos.**
  - `player_hitting.WPA`: 531.
  - `player_pitching`: `ERA` 243 (0 IP), `FIP` 40, `WPA` 275.
  - `dim_player`: 21 sin nombre y 24 sin fecha de nacimiento.
  - `dim_game.attendance`: 870. `dim_game.game_minutes`: 3.
  - 521 juegos tienen un `venue_id` que no es la casa de ningún equipo ese año (sedes neutrales), así que el nombre del estadio no se puede sacar de `dim_team` en esos casos.
- **Nombres repetidos.** 173 `full_name` corresponden a más de un `player_id`. Todo el buscador y el comparador deben trabajar con ID.
- **Innings.** Gold publica `Outs`/`outs_pitched` (enteros), `IP` (decimal = outs/3) e `IP_display` (notación, guardada como `DOUBLE`). Para cálculos se usan outs; para mostrar, se formatea desde outs, nunca desde `IP_display`.
- **Calificados.** `Qualified` ∈ {`YES`,`NO`}: bateo 2,289 YES y pitcheo 421 YES. Es por fila jugador-equipo; está pendiente definir qué pasa con el total (§4, decisión D2).

---

## 3. Mapeo v3 → Gold

Estados: **directa** (mismo nombre y significado), **renombrada**, **derivable** (con la transformación indicada), **faltante**.

### 3.1 Tablas de jugadores

| v3 | Gold | Transformación | Estado |
|---|---|---|---|
| `hitting` (69 cols) | `gold.player_hitting` | Las 69 columnas existen con el mismo nombre. Gold agrega `WPA`, `LI`, `WPA/LI`, `Clutch`, `PA_WPA` y metadatos. **Granularidad distinta:** v3 = 1 fila por jugador-temporada; Gold = 1 por jugador-equipo. | directa + decisión D1 |
| `pitching` (70) | `gold.player_pitching` | Las 70 columnas coinciden. Gold agrega `QS`, `QS%`, `IP_display`, `pLI`, WPA… **`IP` cambia de significado** (notación → decimal). Mostrar con `outs`. | directa / renombrada (`IP` v3 ≈ `IP_display` Gold) + D1 |
| `fielding` (33) | `gold.player_fielding` | Las 33 coinciden. Las filas difieren por temporada (p. ej. 2005: v3 1,197 vs Gold 1,111; 2025: 1,806 vs 1,829). Se revisará en la paridad. | directa |
| `hitting_cp` (14) | `player_hitting` | Selección de `Year, Name, mWAR, GP, PA, H, RBI, SB, HR, AVG, OBP, SLG, OPS, wOBA` + `PlayerId`. | derivable |
| `pitching_cp` (12) | `player_pitching` | Ídem; `W-L` = `paste(W, L, sep = "-")`; `IP` desde `Outs`. | derivable |
| `hitting_cp_cum` (13) | `hitting_season_base` + `player_hitting` | Carrera: suma de conteos por `player_id`; `AVG/OBP/SLG/OPS` recalculados desde componentes; `mWAR` = suma (aditiva); `Years` = temporadas distintas. Sin `wOBA` de carrera (D3). | derivable |
| `pitching_cp_cum` (13) | `pitching_season_base` + `player_pitching` | Suma de conteos; `ERA = 27·ER/outs`, `WHIP = 3·(BB+H)/outs`, `K% = K/BF`; `mWAR` = suma; `W-L` desde sumas. | derivable |

### 3.2 Tablas de equipos y catálogos

| v3 | Gold | Transformación | Estado |
|---|---|---|---|
| `team_hitting` (48) | `gold.team_hitting` | Las 48 coinciden. Gold agrega `Year` duplicado y metadatos. | directa |
| `team_pitching` (53) | `gold.team_pitching` | Las 53 coinciden. Gold agrega `IP_display`. | directa |
| `team_fielding` (22) | `gold.team_fielding` | Las 22 coinciden. | directa |
| `teams_ref` (`Season, Team_full, Team_short, Abbr, TeamId`) | `gold.dim_team` | `year→Season`, `full_name→Team_full`, `club_name→Team_short` (por verificar contra v3 en la paridad), `abbreviation→Abbr`, `team_id→TeamId`. | renombrada |
| `logos` | — | Activo estático (ruta de imagen por `team_id`). No es dato del ETL; se conserva como archivo de la app. | se conserva |
| `team_colors_nte/sur` | — | Activo estático por abreviatura. Se conserva y se pasa a `team_id`. | se conserva |

### 3.3 Posiciones

| v3 | Gold | Transformación | Estado |
|---|---|---|---|
| `stan_nte/sur/lmb` | `gold.standings_current` + `dim_team` | Directas: `Rank`←`div_rank` (para la liga, rank por `pct`), `GP`←`gp`, `W/L`, `wPct`←`pct`, `GB`←`gb` (por división; para la liga se recalcula sobre el líder general), `RS/RA/RD`, `Team`←`dim_team.club_name`. `Streak`: se deriva de la racha final en `team_game_results.result`. `PyWPct/PyW/PyL/LuckW`: Pitágoras desde `rs/ra`, pero **el exponente que usaba v3 no está en el repo** (el ETL v3 no está aquí) → D4. Gold además permite **todas las temporadas**, no solo la actual. | derivable (Pitágoras: D4) |
| `hth_nte/sur_matrix` | `gold.hth_results` + `dim_team` | Pivote `team_id × opp_team_id` → `"w-l"` dentro de cada división. | derivable |
| `nte/sur_leader_long` | `gold.standings_daily` | `game_date→date`, `abbreviation→team`, `div_rank→rank`, filtrado por división. Todas las temporadas. | derivable |

### 3.4 Juegos, ritmo y asistencia

| v3 | Gold | Transformación | Estado |
|---|---|---|---|
| `game_logs` | `gold.dim_game` + `dim_team` (+ `standings_daily` para el récord) | Columnas:<br>• `Date`←`game_date`.<br>• `Away/Home`←`full_name` + récord "(W-L)" a esa fecha.<br>• `Score*`←`score_*`.<br>• `Venue`←`venue_name` del local (521 juegos en sede neutral quedarían sin nombre).<br>• `Attendance`←`attendance`; `Start Time`←`first_pitch`; `Game Time`←`game_minutes` en h:mm.<br>• `Box Score`: v3 usa `https://www.milb.com/gameday/{id}/final/box`, y verifiqué que los `game_id` de Gold son esos mismos IDs (846700 y 846703).<br><br>Gold cubre 2005–2026 (v3 solo 2026). | derivable |
| `lmb_pace` (liga) | `dim_game`, `hitting_game_log`, `pitching_game_log` | `Runs/9in`, `Hits/9in`, `Pitches/Pitcher`, `Time/Pitch`, `Time/PA` y `Time/9inGame` se pueden calcular con `innings_played`, `game_minutes`, `number_of_pitches` y `plate_appearances`. **No conozco la fórmula exacta de v3** (p. ej. si `Time/9inGame` normaliza por innings) → D5. Alternativa: mostrar las métricas que Gold ya publica. | derivable (D5) |
| `lmb_pace_venue` | `gold.venue_pace_season` | Gold publica `games`, `avg_minutes`, `runs_per_game`, `pitches_per_game` y `sec_per_pitch`: definiciones distintas a las de v3 (por juego, no por 9 innings). `Hits/9in` y `Time/PA` faltan en esa tabla (derivables como arriba). | renombrada/derivable (D5) |
| `lmb_att` | `gold.team_attendance_season` + `dim_game` | `Total Home Attendance`←`total_attendance`, `Avg Home`←`avg_attendance`, `High/Low`←`high/low_attendance`, `Home Openings`←`home_games` (o `games_with_att`; por confirmar en la paridad). `Avg Away Attendance`: derivable desde `dim_game`. **`Capacity` y `Avg Capacity%` no existen en Gold.** | derivable + **faltante** (capacidad) |

### 3.5 Constantes y otros

| v3 | Gold | Transformación | Estado |
|---|---|---|---|
| `guts` (`woba_fipc`) | `gold.weights_master` | `Season`, `wOBA`←`LgwOBA`, `wOBAScale`, `wHBP`, `wBB`, `w1B`, `w2B`, `w3B`, `wHR`, `R/PA`, `cFIP`, `runSB`, `runCS`, `RpW`. Gold agrega 2026 y `lgERA`, `lgFIP`, `lgRA9`, `LgOBP`, `RlR_pos`… | renombrada |
| `pf` (ancho 2019–2025 + `Avg 5 Yrs`) | `gold.park_factors` (largo) | Pivote por temporada. `Avg 5 Yrs`: **v3 no documenta si era promedio simple** → D6. Gold tiene 2005–2026, incluido 2018.1/2018.2. | derivable (D6) |
| `rosters` | `dim_player` + `player_season_bio` (parcial) | Gold sabe **quién jugó** para cada equipo y temporada (posición primaria, batea/lanza, nacimiento, país). **No tiene el roster vigente ni el `Number` (número de uniforme).** | **faltante** (parcial) |
| `trans` | — | No hay transacciones en Gold. | **faltante** |
| Reportes: `team_*_2025.rds`, `teams.rds`, `stan_lmb.rds` | `team_*`, `dim_team`, `standings_current` | Se reemplazan por las tablas generales, con cualquier temporada. | derivable |
| Chatbot: 9 tablas | Las mismas vía la capa de datos | El esquema se arma con `colnames()`, así que se adapta solo. Ojo con el volumen: no conviene pasar los game logs completos (383k filas) al LLM. | derivable |

---

## 4. Faltantes y decisiones que necesito de ti

Ninguna combina métricas de v3 con Gold. Cada una tiene mi recomendación.

| # | Tema | Opciones | Recomendación |
|---|---|---|---|
| **D1** | Jugadores con varios equipos | (a) Solo filas por equipo, como en Gold. (b) Fila total + desglose: el total suma conteos y `outs`, recalcula tasas desde componentes y suma las métricas aditivas (`mWAR`, `wRAA`, `wRC`, `BatRuns`, `RE24`, `WPA`). (c) Pedir al ETL que publique la fila total. | **(b) ahora y (c) a mediano plazo.** Con (b), las métricas no aditivas (`wOBA`, `wRC+`, `FIP`, `xFIP`, `ERA-`, `FIP-`, `LI`, `Clutch`) **quedan vacías en la fila total** para no inventar una metodología. Ver D3. |
| **D2** | `Qualified` en la fila total | (a) Calificado si alguna fila lo es. (b) Recalcularlo con el criterio de Gold. | No conozco el criterio exacto de Gold (no está en el esquema). **Propongo (a)** y pedir el criterio al ETL. El filtro "mínimo PA/IP" de la Fase 4 resolvería el resto. |
| **D3** | `wOBA` de total/carrera | (a) Dejarlo vacío. (b) Calcularlo con los pesos de `weights_master` de cada temporada (es recalcular en la app). | **(a)**. La regla dice no recalcular métricas avanzadas que ya vienen en Gold. |
| **D4** | Pitágoras en posiciones (`PyWPct`, `PyW`, `PyL`, `LuckW`) | (a) Quitar esas columnas. (b) Calcularlas con un exponente que tú definas (p. ej. 1.83). | **(b) si me das el exponente que usabas en v3**; si no, (a). |
| **D5** | Ritmo de juego | (a) Mostrar lo que publica `venue_pace_season` (min/juego, carreras/juego, pitcheos/juego, s/pitcheo) y calcular lo mismo a nivel liga. (b) Replicar las 6 métricas de v3 con fórmulas que confirmes. | **(a)**. Las etiquetas cambian ("por juego" en vez de "por 9 innings"). |
| **D6** | Park factors "Promedio 5 años" | (a) Promedio simple de las últimas 5 temporadas con dato. (b) Quitarlo. | **(a)**, rotulado "Promedio simple, últimas 5 temporadas". |
| **D7** | Transacciones | (a) Quitar la pestaña. (b) Conservar `trans.rds` (v3) como fuente aparte, leída solo desde la capa de datos y rotulada "Fuente: v3, sin actualizar desde 2026-08-06". (c) Pedir que el ETL la agregue. | **(b) temporalmente y (c)**. No son métricas, así que no hay riesgo de mezclar metodologías. |
| **D8** | Rosters | (a) Reemplazar por "Jugadores utilizados" desde Gold (sin número de uniforme ni estatus de activo). (b) Conservar `rosters.rds` (v3) como en D7. (c) Ambas: pestaña con Gold y número de uniforme desde v3 unido por `player_id`… pero v3 rosters **no tiene ID**. | **(a)**, más pedir al ETL un roster vigente. La opción (c) obligaría a unir por nombre, que la regla prohíbe. |
| **D9** | Capacidad de estadios | (a) Quitar `Capacity` y `% capacidad`. (b) Archivo estático de capacidades por `venue_id`, mantenido a mano. | **(a)** por ahora; (b) si quieres conservar el KPI. |
| **D10** | Paquetes | Para la Fase 1 hacen falta `duckdb` (1.5.0) y `DBI` en `renv`, más `testthat` en la Fase 2. `dbplyr` es opcional: propongo SQL parametrizado con `DBI` para no agregarlo. | **Agregar `duckdb`, `DBI`, `testthat`** y quitar del lockfile `bs4Dash`, `fresh`, `shinythemes` y `waiter`. Necesito tu OK. |
| **D11** | Alertas del ETL (§0) | Confirmar que el snapshot es el definitivo y que 2026 se publicó bien, a pesar de que su corrida no está en `etl_run_log`. | Confirmar antes de la Fase 2: la paridad depende de ello. |
| **D12** | Despliegue | El `.duckdb` pesa 64.5 MB; shinyapps.io lo acepta. El servidor debe tener `duckdb` 1.5.x para leer el formato. | Incluir el archivo en el bundle. Lo detallo en el README en la Fase 5. |

### 4.1 Decisiones aprobadas (2026-12-17)

| # | Decisión | Consecuencia en la implementación |
|---|---|---|
| D1 | **(a)** Solo filas por equipo, como en Gold | No se crean filas totales. Un jugador con varios equipos aparece una vez por equipo. |
| D2 | **(a)** | Sin efecto mientras no haya filas totales (D1a). Se usa `Qualified` de Gold tal cual. |
| D3 | **(b)** wOBA de carrera con `weights_master` | Solo aplica a la vista de carrera del comparador: numerador ponderado con los pesos de cada temporada, sumado sobre temporadas y dividido entre la suma del denominador. La fórmula se valida contra el `wOBA` por temporada de Gold en las pruebas. |
| D4 | **(b)** Pitágoras con exponente **1.83** | `PyWPct = RS^1.83 / (RS^1.83 + RA^1.83)`; `PyW = round(PyWPct·GP)`; `PyL = GP − PyW`; `LuckW = W − PyW`. |
| D5 | **(a)** Métricas de `venue_pace_season` | Etiquetas "por juego". La liga se calcula con los mismos componentes desde `dim_game` y los game logs. |
| D6 | **(a)** Promedio simple de 5 temporadas | Rotulado "Promedio simple, últimas 5 temporadas con dato". |
| D7 | **(b)** por ahora, luego **(c)** | `trans.rds` (v3) se lee solo desde la capa de datos, rotulado como fuente v3. |
| D8 | **(b)** + "Jugadores utilizados" | Se conserva `rosters.rds` (v3), leído desde la capa de datos. Se agrega la vista "Jugadores utilizados" desde Gold. |
| D9 | **(b)** Archivo estático de capacidades | `data/static/venue_capacity.csv` (`venue_id`, `capacity`), mantenido a mano. La semilla sale de la columna `Capacity` de v3, asignada a `venue_id` mediante la sede local de 2026 en `dim_team`. Hay que revisarlo. |
| D10 | OK | `duckdb`, `DBI` y `testthat` entran a `renv`; salen `bs4Dash`, `fresh`, `shinythemes` y `waiter`. |
| D11 | Confirmado | El snapshot es el definitivo y 2026 está bien publicado. |
| D12 | OK | El `.duckdb` va en el bundle de despliegue. |

---

## 5. Plan de interfaz por pestaña (Fases 3–4)

Framework: **se conserva `bslib` (`page_navbar`, Bootstrap 5)**, migrado hace poco (ver `CAMBIOS.md`). El tema central ya existe en `R/helpers/theme.R` con la paleta y fuentes pedidas. Hoy hay estilos repetidos en módulos (bordes `#eee` en team stats, colores fijos en team comparison, `theme_minimal()` en reportes) que pasarán a `theme.R`/`lmb.css`. **No propongo cambiar de framework.** El modo oscuro con `bslib::input_dark_mode()` es posible, pero ampliaría el alcance (tablas, gráficas, logos): te lo propongo como opcional y no lo incluyo por defecto.

Transversal:
- Una barra de filtros común (temporada, equipo, posición, mínimo PA/IP, botón "Restablecer"). La temporada y el equipo se comparten entre pestañas. Por defecto, el mínimo muestra a los calificados.
- Las tablas usan un helper único:
  - Encabezado y columna de jugador fijos; números a la derecha.
  - Formatos: `.305` (AVG/OBP/SLG/wOBA), `3.45` (ERA/FIP/WHIP), enteros sin decimales.
  - Color por percentil solo en métricas clave, invertido en ERA/WHIP/FIP.
  - Tooltip de glosario en el encabezado.
- Las vistas de columnas son "Básicas / Avanzadas / Valor"; Valor incluye `WPA`, `LI`, `WPA/LI` y `Clutch`, que sí existen en Gold.
- Descarga CSV de la vista filtrada; URL compartible (`enableBookmarking("url")`) con pestaña y filtros; pie con "Datos al 2026-08-06 · modelo v4.2 · snapshot 2026-12-17".
- Indicadores de carga y mensajes de "sin resultados".
- Todos los cruces por `player_id`/`team_id`.

| Pestaña | Cambios |
|---|---|
| Inicio | KPIs desde Gold (temporadas, jugadores, juegos); tarjeta de "Datos al"; accesos directos actuales. |
| Jugadores | Buscador sin acentos ni mayúsculas (por `player_id`); vistas Básicas/Avanzadas/Valor; fila total multi-equipo (D1) con desglose expandible; Fildeo con filtro por posición. **Nuevo: perfil de jugador** (bio de `dim_player`, línea de temporada, percentiles contra la liga y tendencia por juego desde `*_game_cumulative`). **Nuevo: líderes** por categoría (bateo y pitcheo), respetando el mínimo de calificación. |
| Equipos | Estadísticas con vistas y ranking; Rosters según D8; Transacciones según D7. Se habilita la elección de temporada en todas las subpestañas donde Gold tenga el dato. |
| Comparar | Jugadores: de 2 a 4, elegidos por ID, en modo temporada o carrera (carrera con tasas recalculadas, sin métricas no aditivas, según D3). Equipos: temporada seleccionable (ya no fija en 2026), cuadrantes con `K%` corregido. |
| Posiciones | Selector de temporada (Gold tiene todas); Pitágoras según D4; cabeza a cabeza desde `hth_results`; evolución desde `standings_daily` con tooltips en español y etiqueta al final de cada línea (sin depender solo del color). |
| Game Logs | Filtros de temporada, equipo y rango de fechas; récord "(W-L)" a la fecha; enlace al box score; duración en h:mm. |
| Ritmo de juego | Según D5; liga y estadio por temporada. |
| Asistencia | Por temporada; KPIs sin capacidad (D9). |
| Guts y PF | Constantes con 2026 incluido; PF por temporada con D6. |
| Reportes | Sin `.rds` propios; temporadas dinámicas; tema `theme_lmb()`. |
| Asistente | Mismo flujo, con tablas desde la capa de datos (sin los game logs completos). Avisar en la UI si falta `OPENAI_API_KEY`. |

Responsivo: se revisará en 390 px y 1440 px. En celular, la barra de filtros se apila y las tablas usan scroll horizontal con la columna de jugador fija.

---

## 6. Línea base de rendimiento (para comparar en la Fase 5)

- `source("app.R")` (carga de 28 `.rds` + módulos): **1.07 s**. Datos en memoria: **24.8 MB**.
- Las consultas por pestaña son filtros en memoria sobre data frames; se medirán por consulta al hacer la Fase 1.

---

## Anexo A. Comandos usados para el diagnóstico

Todas las consultas se hicieron con `Rscript --vanilla` (librería del sistema, sin tocar `renv`) y con `dbConnect(duckdb(), "data/lmb_gold.duckdb", read_only = TRUE)`:
- Esquema: `duckdb_tables()` y `duckdb_columns()`.
- Llaves: `GROUP BY <llave> HAVING count(*) > 1`.
- Metadatos: `etl_run_log`, `model_runs`, `etl_dq_results`, `etl_season_coverage` y `etl_missing_games`.
