# Progreso: migración a DuckDB Gold y mejoras de UI

Rama: `migrate-duckdb-gold` (sin push). Encargo: `migration_ui_enhancements.md`.
Decisiones aprobadas (D1–D12): `docs/migration_plan.md`.

Cada paso deja la app arrancando y las pruebas en verde. Al terminar un paso
se anota aquí: fase, paso, commit y archivos modificados. Un commit no puede
incluir su propio hash: cada paso aparece como "este commit" y el paso
siguiente lo reemplaza por el hash.

## Resumen

| Fase | Estado | Commits |
|------|--------|---------|
| 0. Plan y decisiones | Hecha | `6c5641d`, `28b22a8`, `0c1ee8a` |
| 1. Capa de datos y lectura desde Gold | Hecha | `d6a4c9c` … `019a231` |
| 2. Pruebas y reporte de paridad v3 vs Gold | Hecha | `07ab1f7`, `6e00b52` |
| 3. Paleta única y tablas homogéneas | Hecha | `6a09308`, `d990973` |
| 4. Funciones nuevas de UI | Hecha | `fe36e7a`, `6e88048` |
| 5. Verificación, limpieza y documentación | Hecha | `a3e6cd2` … `f3a481a` |
| 6. Publicación | Hecha | `c2d45f9` … |
| 7. Segunda liga: LMP (L5) | Pasos 7.1 y 7.2 hechos | `c88865e`, este commit |

---

## Fase 0: plan

**0.1 Plan de migración** (`6c5641d`)
- `docs/migration_plan.md`

**0.2 Trabajo previo de bslib, guardado como base** (`28b22a8`)
- `CAMBIOS.md`, `app.R`, `www/lmb.css`, `R/helpers/plotting.R`, `R/helpers/theme.R`
- Todos los módulos de `R/modules/` que ya existían

**0.3 Decisiones D1–D12 aprobadas** (`0c1ee8a`)
- `docs/migration_plan.md`

## Fase 1: lectura desde Gold

**1.1 Capa de acceso a datos** (`d6a4c9c`): conexión de solo lectura a `data/lmb_gold.duckdb`, consultas con parámetros, validación del snapshot.
- `R/data_access.R` (nuevo), `app.R`, `data/static/venue_capacity.csv` (nuevo, D9b), `renv.lock` (duckdb, DBI)

**1.2 Jugadores** (`086f626`)
- `R/data_access.R`, `R/helpers/format.R`, `R/modules/mod_player_filters.R`, `R/modules/server_player_stats.R`, `app.R`, `tests/testthat/setup.R`, `tests/testthat/test-modules.R`

**1.3 Equipos y "Jugadores utilizados"** (`433a09b`, D8)
- `R/modules/mod_team_filters.R`, `module_team_rosters.R`, `module_team_transactions.R`, `server_team_stats.R`, `app.R`, `tests/testthat/test-modules.R`

**1.4 Comparador de jugadores por player_id** (`83a9780`)
- `R/data_access.R`, `R/modules/server_player_comparison.R`, `app.R`, `tests/testthat/test-modules.R`

**1.5 Comparador de equipos con selector de temporada** (`c000a55`)
- `R/modules/mod_team_comparison.R`, `app.R`, `tests/testthat/test-modules.R`

**1.6 Posiciones: zonas, liga, cabeza a cabeza y evolución** (`87b4789`, D4b)
- `R/data_access.R`, `R/modules/mod_team_comparison.R`, `R/modules/module_standings.R`, `app.R`, pruebas

**1.7 Game logs, ritmo, asistencia, guts y park factors** (`57053af`, D5a, D6a)
- `R/data_access.R`, `module_att.R`, `module_game_logs.R`, `module_guts.R`, `module_pace_venue.R`, `app.R`, pruebas

**1.8 Reportes** (`9a5470f`)
- `R/modules/module_reports.R`, `app.R`, pruebas

**1.9 Asistente e inicio; `app.R` deja de leer los `.rds` v3** (`019a231`)
- `R/data_access.R`, `R/modules/mod_chatbot.R`, `app.R`, `tests/testthat/test-app.R` (nuevo), pruebas

## Fase 2: pruebas y paridad

**2.1 Pruebas de la capa de datos** (`07ab1f7`)
- `R/data_access.R`, `tests/testthat/test-data_access.R` (nuevo), `renv.lock` (testthat y dependencias)

**2.2 Reporte de paridad v3 vs Gold** (`6e00b52`)
- `scripts/parity_v3_vs_gold.R` (nuevo), `docs/parity_report.md` (nuevo), `docs/parity/*.csv` (21 archivos)
- Hallazgos para el ETL (no se tocó): GO de 2019 inconsistente; 110 W, 110 L y 44 SV acreditados a IDs de equipo; 4,431 filas de fildeo DH que solo están en v3; mWAR con diferencias de hasta 1.2.

## Fase 3: diseño visual

**3.1 Paleta única y `lmb_table()` para todas las tablas** (`6a09308`)
- `R/helpers/theme.R`, `R/helpers/tables.R` (nuevo), `R/helpers/format.R`, `www/lmb.css`, `app.R`
- Módulos: player stats, team stats, rosters, transactions, standings, h2h, game logs, att, pace, guts, reports, comparador, filtros
- `tests/testthat/test-tables.R` (nuevo), `setup.R`, `test-modules.R`

**3.2 Gráfica de comparación de equipos** (`d990973`)
- `R/modules/mod_team_comparison.R`

## Fase 4: funciones nuevas

**4.1 Datos: mínimo de muestra, líderes, percentiles, búsqueda sin acentos** (`fe36e7a`)
- `R/data_access.R`, `tests/testthat/test-phase4-data.R` (nuevo)

**4.2 UI: filtros compartidos, líderes, perfil, vistas, CSV, URL compartible, glosario, pie de página** (`6e88048`)
- Nuevos: `R/helpers/glossary.R`, `R/helpers/inputs.R`, `R/helpers/url_state.R`, `R/helpers/views.R`, `R/modules/module_leaders.R`, `R/modules/module_profile.R`
- Modificados: `R/helpers/tables.R`, `R/modules/mod_player_filters.R`, `mod_team_filters.R`, `server_player_comparison.R`, `ui_player_comparison.R`, `server_player_stats.R`, `ui_player_stats.R`, `server_team_stats.R`, `ui_team_stats.R`, `app.R`, `www/lmb.css`, `tests/testthat/setup.R`, `test-modules.R`, `test-phase4-data.R`
- Criterios de presentación: percentiles contra el mínimo de 30 IP / 100 PA cuando califican menos de 20; en líderes, las tasas con "Todos" usan el mínimo de 50 PA / 15 IP.
- Limitaciones: equipos tienen vista "Ranking" en lugar de "Valor" (Gold no tiene WPA/LI de equipo); sin rol abridor/relevista (POS de pitcheo siempre "P").

## Fase 5: verificación, limpieza y documentación

**5.1 Pruebas, arranque y revisión de todas las pestañas** (`a3e6cd2`)
- Pruebas: 236 verificaciones, 0 fallas (app 4, data_access 99, modules 71, phase4-data 47, tables 15).
- La app arranca y no hay errores del servidor ni de JavaScript al recorrer las 19 vistas (pestañas y sub-pestañas) a 1440 px y 390 px.
- Corregido: en Reportes, `PlayerId` salía con separador de miles; los encabezados largos se encimaban en Guts en teléfono.
- Archivos: `R/helpers/tables.R`, `tests/testthat/test-tables.R`, `PROGRESO.md`
- No verificado en el navegador: la respuesta del Asistente (requiere `OPENAI_API_KEY` y llama a un servicio externo), la descarga real del PDF y del CSV, y el botón de copiar enlace (el navegador sin interfaz no tiene portapapeles). El contenido del CSV sí está cubierto por pruebas.


**5.2 Tiempos de arranque y de consultas** (`e11ea20`)
- Arranque 1.06 s (línea base 1.07 s); datos en memoria 6.3 MB (línea base 24.8 MB, −75 %).
- Todas las consultas principales por debajo de 25 ms. Detalle en `docs/benchmark.md`.
- Archivos: `scripts/benchmark.R` (nuevo), `docs/benchmark.md` (nuevo), `PROGRESO.md`

**5.3 Código muerto y archivos de datos sin uso** (`518ec7c`)
- Eliminados (ningún archivo los cargaba o nadie llamaba a sus funciones): `R/global.R` (vacío), `R/modules/mod_filters.R`, `R/helpers/data_cleaning.R`, `R/helpers/utils.R`, `R/templates/report_template.Rmd`, `R/templates/Untitled-1.qmd`.
- Funciones quitadas: `plot_woba_trend()` (`R/helpers/plotting.R`), `stat_col_defs()` e `ip_col_def()` (`R/helpers/format.R`), sustituidas por `lmb_table()`. Regla CSS sin uso `.lmb-cell-center`.
- Archivos de datos sin uso: 65 en `data/cache/` (3.6 MB), enlistados en `docs/unused_data_files.md`. **No se borró ninguno.**
- Archivos: `app.R`, `R/helpers/plotting.R`, `R/helpers/format.R`, `www/lmb.css`, `docs/unused_data_files.md` (nuevo), `PROGRESO.md`, y los seis eliminados.

**5.4 Paquetes sin uso** (`3fd9154`)
- Quitados de `app.R` y de `tests/testthat/setup.R`: `DT`, `gt`, `data.table`, `shinyWidgets`, `shinyjs`. Ninguna función de esos paquetes se llamaba.
- `renv.lock`: se quitaron 11 paquetes que ya no usa nada (`DT`, `gt`, `shinydashboard`, `shinyjs`, `shinyWidgets`, `bigD`, `bitops`, `juicyjuice`, `litedown`, `markdown`, `V8`). No se agregó ni se actualizó ninguno. `data.table` sigue instalado porque lo necesita `plotly`.
- `DESCRIPTION`: descripción y lista de paquetes actualizadas (quitaba `shinydashboard`, `tidyr`, `stringr`, etc.; faltaban `bslib`, `duckdb`, `DBI`, `plotly`…). renv lee ese archivo para decidir qué conservar.
- El arranque no cambió de forma apreciable (1.05–1.20 s).
- Archivos: `app.R`, `tests/testthat/setup.R`, `DESCRIPTION`, `renv.lock`, `PROGRESO.md`

**5.5 README, notas de despliegue y CLAUDE.md** (`11a97d3`)
- `README.md` reescrito en español: qué incluye la app, requisitos, cómo correrla, de dónde salen los datos, cómo reemplazar el snapshot (hay que reiniciar la app), pruebas y mediciones, y notas de despliegue (tamaño del snapshot de 64.5 MB, paquete de unos 70 MB, `duckdb` 1.5.0 y formato de almacenamiento `v1.0.0+`).
- `.rscignore` (nuevo): deja fuera del despliegue `docs/`, `scripts/`, `tests/`, `cache/` de la raíz, `.RData`, CSV sueltos y **`.secrets`**. El paquete pasa de 210 archivos (82.7 MB) a 135 (70.1 MB).
- `CLAUDE.md` actualizado a la arquitectura actual (capa de datos, filtros compartidos, `lmb_table`, URL compartible, pruebas, despliegue).
- Hallazgo, no resuelto aquí: `.secrets/` contiene un token OAuth de Google del ETL y **está en git**. Ya no se sube a shinyapps.io; sacarlo del historial o revocarlo queda a decisión del dueño.
- Archivos: `README.md`, `.rscignore` (nuevo), `CLAUDE.md` (nuevo en git), `tests/testthat/setup.R` (comentario), `PROGRESO.md`

**5.6 `manifest.json` regenerado** (`f67ad95`)
- Generado con `rsconnect::writeManifest(appPrimaryDoc = "app.R")` desde `renv.lock` (rsconnect 1.5.1, R 4.4.1).
- El manifest anterior era de antes de la migración: **no incluía `duckdb` ni `DBI`**, así que un despliegue con él habría fallado.
- Agregados: `duckdb` 1.5.0, `DBI`, y `testthat` con sus dependencias (están en `renv.lock`; el servidor los instala, pero la app no los carga).
- Quitados (15): `bs4Dash`, `fresh`, `shinydashboard`, `shinythemes`, `waiter`, `DT`, `gt`, `shinyWidgets`, `shinyjs`, `bigD`, `bitops`, `juicyjuice`, `litedown`, `markdown`, `V8`.
- Ningún paquete cambió de versión. Archivos registrados: de 163 a 135, sin `.secrets`.
- Archivos: `manifest.json`, `PROGRESO.md`

**5.7 Cierre de la Fase 5** (`f3a481a`)
- Archivos: `PROGRESO.md`


## Fase 6: publicación

**6.1 Push y merge** (merge `c2d45f9`)
- `migrate-duckdb-gold` subida a GitHub y fusionada en `master` con `--no-ff`. `master` no había avanzado en el remoto, así que no hubo conflictos.
- Antes del push se revisó que ningún commit de la rama agregara secretos ni el `.duckdb`.

**6.2 Despliegue en shinyapps.io** (`76fd254`)
- `rsconnect::deployApp(appName = "lmb_stats", appPrimaryDoc = "app.R")` → <https://axelmora.shinyapps.io/lmb_stats/> (appId 192190, bundle 12961050).
- Incluye `data/lmb_gold.duckdb` (64.5 MB) de forma provisional, hasta decidir dónde se aloja. El paquete: 135 archivos, unos 70 MB, sin `.secrets`.
- Verificado en la app publicada: el pie muestra "Datos al 06/08/2026 · modelo v4.2" y no aparece la pantalla de error; los líderes cargan con datos de Gold.
- Archivos: `rsconnect/documents/app.R/shinyapps.io/axelmora/lmb_stats.dcf` (nuevo registro de despliegue), `PROGRESO.md`


**6.3 Snapshot en git para Posit Cloud** (`a5f51d4`, hecho por el dueño; documentado en `c7d70a8`)
- `data/lmb_gold.duckdb` (67.6 MB, archivo normal, sin Git LFS) se agregó a git porque Posit Cloud publica desde el repositorio. shinyapps.io se va a descontinuar.
- `manifest.json` ya coincide con ese archivo (misma suma MD5), así que no hubo que regenerarlo.
- Documentación actualizada: cómo publicar un snapshot nuevo (regenerar `manifest.json`, commit y push), límite de 100 MB por archivo en GitHub, y `OPENAI_API_KEY` en Posit Cloud.
- Archivos: `README.md`, `CLAUDE.md`, `PROGRESO.md`


**6.4 Reporte de paridad con el snapshot nuevo** (`9106df5`)
- Snapshot actualizado por el dueño: misma fecha de datos (06/08/2026) y modelo v4.2, recalculado el 18/12/2026 00:56. Pasa `validate_gold()` y las 236 pruebas.
- `docs/parity_report.md` y `docs/parity/*.csv` regenerados. Gold corrigió:
  - **GO de 2019** ahora es consistente: 18,129 tanto en `player_hitting` como en `team_hitting`.
  - **Decisiones acreditadas a equipos**: ya no hay filas con `PlayerId` de equipo. W, L y SV casi coinciden con v3: solo difieren 3 filas de W y 3 de L.
  - **CI de receptores** coincide (231 en ambas fuentes; antes Gold tenía 25).
  - **Nombres faltantes**: de 112 filas sin nombre a 2.
- Como Gold corrigió GO y AO, las tablas de equipo ya no son idénticas a v3 (difieren en GO y AO, que en v3 venían rotos).
- El resumen del reporte tenía frases fijas que dejaron de ser ciertas, como "inconsistencia interna de Gold" o "conteos idénticos". Ahora cada frase se calcula a partir de los resultados, incluida la lista de puntos abiertos para el ETL.
- Archivos: `scripts/parity_v3_vs_gold.R`, `docs/parity_report.md`, `docs/parity/*.csv` (dos nuevos: `team_hitting_counts.csv` y `team_pitching_counts.csv`), `PROGRESO.md`
- No incluidos en este commit: `data/lmb_gold.duckdb` (el snapshot nuevo) y `manifest.json`, que hay que regenerar para que su suma de verificación coincida con el snapshot nuevo.


**6.5 Reporte de paridad con el snapshot del 18/12 01:29** (`a2fe085`)
- Snapshot actualizado otra vez por el dueño: misma fecha de datos y modelo, recalculado el 18/12/2026 01:29. Pasa `validate_gold()` y las 236 pruebas.
- Mejoras frente al snapshot de las 00:56: AO de `team_hitting` igual a v3 en los 336 equipos; W y L difieren en 2 filas (antes 3); HLD en 2 (antes 4); CG y SHO ya coinciden.
- **Inconsistencia interna de Gold**: el AO de `team_hitting` no cuadra con la suma de sus jugadores (29 a 99 de más por temporada, en todas las temporadas). Ya estaba en el snapshot original (`a5f51d4`), el de las 00:56 la había corregido y este la vuelve a traer. También hay diferencias pequeñas de PA, H, HR, BB y K en 2007, 2016, 2017 y 2021, que ya estaban en el snapshot original.
- `scripts/parity_v3_vs_gold.R` ahora revisa la consistencia interna (`team_hitting` contra la suma de `player_hitting`) en la sección 7, y lo incluye en el resumen y en los puntos para el ETL. También avisa que `team_hitting` no tiene 2018.1 ni 2018.2; v3 tampoco los tenía.
- Archivos: `scripts/parity_v3_vs_gold.R`, `docs/parity_report.md`, `docs/parity/*.csv` (nuevo: `internal_team_vs_players.csv`), `PROGRESO.md`
- Sin commit: `data/lmb_gold.duckdb` y `manifest.json`, igual que en 6.4.


**6.6 Reporte de paridad con catálogo de diferencias conocidas** (`e891570`)
- Snapshot: el mismo md5 que el publicado por el ETL (Fases O2 y Z; `team_*` ya trae 2018.1 y 2018.2).
- `scripts/parity_known_issues.csv` (nuevo, 34 reglas): solo causas verificadas en el ETL (PROGRESO del ETL y `docs/parity_tratamientos.md` allá).
  - Cada regla da tabla, tipo (diff, na_vs_value, only_v3, only_gold), temporadas, llaves, posición, estadísticas, cota `max_abs`, estado, referencia y nota.
  - Gana la primera regla que coincide. Con la cota, una diferencia más grande que la documentada queda "sin clasificar", así que una regresión no se esconde.
- `scripts/parity_catalog.R` (nuevo): `read_parity_catalog()` (valida), `classify_parity()` y `parity_state_counts()`.
- `scripts/parity_v3_vs_gold.R`:
  - cada diferencia y cada fila que solo está en una fuente lleva `estado`, `catalog_id`, `ref` y `nota`, también en los CSV;
  - cada sección de conteos tiene una línea de clasificación, la tabla de abiertas y la de "sin causa verificada";
  - la sección 7 clasifica la consistencia interna;
  - el resumen da totales por estado, abiertas por referencia, sin clasificar por tabla y reglas sin uso.
- Verificado para el catálogo: las diferencias de `team_*` son exactamente la suma de jugadores de Gold, fila por fila (0 excepciones). Las de fildeo DP/TE/PB/PK/TP/CS/SB se cruzaron con el API de temporada por jugador y posición: v3 = API en 253 de 254.
- Resultado: 129,177 diferencias.
  - Esperadas: 127,233.
  - Abiertas: 1,931 (AO de bateo W1/W2 1,825; juegos 'Final' vacíos 71; filas con PA = 0: 9; N1: 4; AO interno 22).
  - Sin clasificar: 13 (bateo 576248 2016; fildeo 439664 DP 2012, 8 filas solo en v3 y 3 solo en Gold).
- Pruebas: `tests/testthat/test-parity_catalog.R` (nuevo). Encontró que `classify_parity` fallaba con vectores más largos que `season`; corregido. `test_dir`: 255 PASS, 0 FAIL.
- Archivos: `scripts/parity_known_issues.csv`, `scripts/parity_catalog.R`, `scripts/parity_v3_vs_gold.R`, `tests/testthat/test-parity_catalog.R`, `docs/parity_report.md`, `docs/parity/*.csv`, `PROGRESO.md`.

**6.7 Publicación del snapshot del 18/12 02:51 y push** (`e891570`)
- `data/lmb_gold.duckdb` actualizado en git (md5 `affe2f17…`, recalculado el 18/12/2026 02:51, modelo v4.2). Pasa `validate_gold()` (0 problemas) y las 255 pruebas.
- `manifest.json` regenerado con la suma de verificación nueva, para que Posit Cloud publique este snapshot.
- `data/cache/.rscignore` (nuevo): deja fuera del bundle la carpeta `.claude` que Claude Code crea en `data/cache/`. Una ruta anidada no funciona en el `.rscignore` de la raíz; cada carpeta necesita el suyo.
- Push a `origin/master` de 6.4 a 6.7.
- Archivos: `data/lmb_gold.duckdb`, `manifest.json`, `data/cache/.rscignore`, `PROGRESO.md`

**6.8 Revisión del resumen del reporte de paridad** (`f82b968`)
- El reporte se reproduce igual con la base publicada (solo cambia la hora). No había afirmaciones falsas; tres puntos quedaban incompletos:
  - Punto 1: la frase "tasas con diferencia máxima de 0.010" mezclaba precisiones. Ahora nombra cada tasa a su precisión: 0.001 en AVG/OBP/SLG, 0.01 en WHIP, ERA igual.
  - Punto 1: ahora menciona el PO de `team_fielding` (Gold −6,553, el 71% en 2019) y el TC (−6,964), que antes solo aparecían en la sección 5.3.
  - Punto 6: ahora cuenta también las 9 filas de fildeo que no son DH y están solo en v3, y las 3 que están solo en Gold.
- Archivos: `scripts/parity_v3_vs_gold.R`, `docs/parity_report.md`, `PROGRESO.md`

**6.9 Snapshot del 18/12 04:00, catálogo ampliado y push** (este commit)
- `data/lmb_gold.duckdb` actualizado (69.5 MB, recalculado el 18/12/2026 04:00). Pasa `validate_gold()` (0 problemas) y las pruebas. `manifest.json` regenerado con la suma de verificación nueva.
- `scripts/parity_known_issues.csv` pasa de 34 a 43 reglas, que vienen de la sesión del ETL:
  - F-ZERO: posiciones con GP 1 y 0 outs que el API de temporada lista y Gold no cuenta.
  - F-PBPPOS: posiciones que siguen el play-by-play (decisión AA3).
  - H-GHOST: 576248 en 2016 (decisión AB2).
  - 439664 se incluye en F-API2-2012.
- Reporte (verificado: se reproduce igual con esta base):
  - 128,991 diferencias: 127,067 esperadas, 1,924 abiertas, **0 sin causa verificada** (antes 13).
  - PO de `team_fielding`: −6,672 (antes −6,553).
  - AO interno: 45 a 99 por temporada.
- Archivos: `data/lmb_gold.duckdb`, `manifest.json`, `scripts/parity_known_issues.csv`, `docs/parity_report.md`, `docs/parity/*.csv`, `PROGRESO.md`

---

## Fase 7: segunda liga, LMP (L5)

Hoja de entrega del ETL: `docs/lmp_para_app.md` (fases L0-L4 del ETL completadas).

**7.1 La app lee la LMP** (`c88865e`)
- Una sola app, con la liga elegida por sesión: `?liga=lmp` o el selector LMB / LMP de la barra (un enlace que recarga la sesión). Por defecto, LMB.
- `R/data_access.R`:
  - `LEAGUES` describe cada liga: archivo y variable de entorno (`LMP_GOLD_PATH`), y si tiene divisiones, archivos de v3, temporada de invierno y park factors medidos.
  - `current_league()` / `with_league()`: cada `get_*()` lee el snapshot de la liga de la sesión. Hay una conexión por liga, y el snapshot y los datos del asistente se guardan por liga.
  - `snapshot_key()` empieza con la liga, así que el caché nunca mezcla snapshots.
  - `season_label()` / `season_choices()`: la temporada `"2025"` de la LMP se muestra como `2025-26` (decisión C1), y la llave no cambia.
  - `get_h2h_matrix()` y `get_standings_evolution()` aceptan `division_id = NULL` (toda la liga).
  - Los archivos de v3 (rosters, transacciones, logos, colores) dan tablas vacías en la LMP.
  - `validate_gold(league)` no exige esos archivos a la LMP. Si falta el snapshot LMP, la app arranca solo con la LMB.
- `app.R`:
  - La UI se arma por petición (`ui(req)`).
  - El título, el texto de inicio y los accesos cambian según la liga.
  - En la LMP no hay Zonas, Rosters ni Transacciones.
- Posiciones (LMP): tabla de la liga, cabeza a cabeza y evolución de toda la liga. Los equipos sin color toman uno de la paleta Okabe-Ito.
- Guts: en la LMP la pestaña Park Factors explica que no están medidos (todos valen 100, decisión E2 del ETL) en lugar de mostrarlos.
- Tablas y CSV muestran la temporada con los dos años. Lo mismo hacen los selectores de temporada (filtros, reportes, comparación de equipos, perfil y comparación de jugadores) y la nota de líderes.
- Asistencia: el KPI "% promedio de capacidad" muestra "—" si algún estadio no tiene capacidad (casi ninguno de la LMP la tiene en `venue_capacity.csv`).
- Asistente:
  - El prompt se arma por liga: nombre, rango de temporadas en `2025-26` y reglas de la LMP (solo temporada regular, sin zonas ni vueltas, park factors neutros, no comparar escalas con la LMB).
  - Las herramientas quedan fijadas a la liga de la sesión. `standings` usa la tabla de la liga cuando no hay zonas.
- **Corrección de paso:** se agrega `R/_disable_autoload.R`. Con `runApp()`, Shiny cargaba `R/data_access.R` por su cuenta además de `app.R`, en otro entorno: había dos conexiones y dos estados. Con ligas, la UI de los módulos leía el estado equivocado (lo encontró la prueba en navegador).
- Verificado:
  - 91 pruebas (399 expectativas) en verde. Nuevas en `tests/testthat/test-leagues.R`.
  - App arrancada con `runApp()` y recorrida en Chrome headless en las dos ligas (Posiciones, Guts, Jugadores, Líderes, Equipos, Game Logs, Asistencia, Ritmo, Comparar, Reportes, Asistente), sin errores de salida ni de servidor.
- `manifest.json` regenerado (incluye `data/lmp_gold.duckdb`).
- Archivos: `R/data_access.R`, `R/_disable_autoload.R` (nuevo), `app.R`, `R/modules/{module_standings,module_guts,module_att,mod_chatbot,mod_player_filters,module_profile,module_leaders,module_reports,mod_team_comparison,server_player_comparison,server_player_stats,server_team_stats}.R`, `R/helpers/{tables,views,url_state,glossary}.R`, `www/lmb.css`, `tests/testthat/{test-leagues.R (nuevo),test-chatbot.R,test-modules.R}`, `data/lmp_gold.duckdb` (nuevo), `docs/lmp_para_app.md` (nuevo), `manifest.json`, `README.md`, `CLAUDE.md`, `PROGRESO.md`

**7.2 Nuevo nombre: PeloDatero Stats** (`bb9f374`)
- El título de la barra, el de la pestaña del navegador y el de inicio dicen "PeloDatero Stats" en las dos ligas. El nombre de la liga sigue en el texto de inicio y en el selector.
- También cambian la marca de agua de los PDF, el prompt del asistente, el README y CLAUDE.md.
- 91 pruebas en verde. `manifest.json` regenerado. Rama `lmp-second-league` unida a `master` y publicada con push.
- Archivos: `app.R`, `R/modules/{module_reports,mod_chatbot}.R`, `R/templates/report_template.qmd`, `tests/testthat/test-leagues.R`, `README.md`, `CLAUDE.md`, `manifest.json`, `PROGRESO.md`

**7.3 Park factors de la LMP y catálogo de estadios** (este commit)
- Snapshots Gold del 28/12: la LMP ya trae park factors medidos (77 a 137; antes todos valían 100) y su catálogo de estadios `gold.dim_venue` (16); el de la LMB pasa de 22 a 35 estadios y cubre todos los `venue_id` de `dim_game` en las dos ligas. Las dos traen `gold.discipline_game` y columnas de disciplina en `team_hitting` / `team_pitching`.
- Se quita el rasgo `park_factors_measured` de `LEAGUES`: Guts > Park Factors muestra la tabla en las dos ligas, y el asistente ya no dice que los park factors de la LMP valen 100.
- Game Logs, Ritmo y Asistencia toman el nombre del estadio de `gold.dim_venue` (antes `dim_team`, que no tenía nombre para sedes alternas). Ritmo por estadio gana la columna Ciudad. `dim_venue` entra en `GOLD_REQUIRED`.
- Vistas Avanzadas de equipo: bateo suma Swing%, Whiff%, Contact%, SwStr%, CSW%, Pull%, Center% y Oppo%; pitcheo suma Whiff% y CSW% (como las de jugadores).
- Pruebas en verde; app arrancada en las dos ligas.
- Archivos: `R/data_access.R`, `R/modules/{module_guts,module_pace_venue,mod_chatbot}.R`, `R/helpers/views.R`, `tests/testthat/test-leagues.R`, `docs/lmp_para_app.md`, `CLAUDE.md`, `manifest.json`, `PROGRESO.md`

---

## Pendiente (decisiones del dueño)

Nada de lo siguiente se hizo, porque requiere tu decisión o un sistema externo.

- **URGENTE: `.secrets/` está en git y el repositorio es público.** Contiene un token OAuth de Google del ETL, en `master` desde el commit `71a0803`. Hay que revocarlo en la cuenta de Google y después sacarlo del historial. Ya no se sube a shinyapps.io (`.rscignore`).
- **Crecimiento del repositorio**: cada snapshot nuevo suma unos 65 MB al historial de git, y GitHub rechaza archivos de más de 100 MB. Si el snapshot crece o se actualiza seguido, conviene Git LFS o alojarlo fuera (`LMB_GOLD_PATH` permite apuntar a otra ruta).
- **`OPENAI_API_KEY` en Posit Cloud**: hay que definirla en la configuración del contenido, porque `.Renviron` no está en git.
- **Transacciones (D7)**: siguen leyendo `trans.rds` de v3; falta el paso "c" acordado.
- **Problemas de Gold para el ETL** (detalle en `docs/parity_report.md`, clasificados con `scripts/parity_known_issues.csv`): AO de `team_hitting` que no cuadra con sus jugadores (29 a 99 por temporada, abierto: W1/W2); 2 filas sin nombre en `dim_player`; muy pocos pitchers calificados por temporada (5 en 2026, 7 en 2025). Con el snapshot del 18/12 ya se resolvieron el GO de 2019, las decisiones acreditadas a equipos y el CI de receptores.
- **Sin verificar en el navegador**: respuesta del Asistente (llama a OpenAI), descarga real del PDF y del CSV, botón de copiar enlace.
- **Detalles visuales conocidos**: logos encimados en la gráfica de comparación de equipos; las gráficas de ggplot usan la fuente del sistema; en teléfono, la gráfica de evolución de posiciones es densa.
- **LMP, pendientes**:
  - Nombre del equipo 6484 (2025): Gold trae "Tucson Baseball Team" tal como lo da el API. Falta decidir el nombre correcto para un override en la app.
  - Colores y capacidad de estadios de la LMP: `data/static/venue_capacity.csv` solo tiene 3 de sus 16 estadios y `dim_venue` no trae capacidad, así que el % de capacidad sale vacío en la LMP.
  - Perfil con las dos ligas para un mismo `player_id` (habría que abrir los dos snapshots).
  - Standings por vueltas con puntos: primero en Gold, en el ETL (sección 8 de la hoja de entrega).
- **Archivos sin seguimiento en la raíz**: `app.zip` y `migration_ui_enhancements.md` (el encargo) no se tocaron.
