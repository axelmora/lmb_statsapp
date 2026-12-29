# Hoja de entrega: LMP para la app (L5)

Fecha: 2026-12-18. Origen: ETL `lmb_etl_v4` (plan LMP, fases L0-L4 completadas). Proyecto destino: `/Users/axel.mora/Documents/lmb_statsapp/`.
Esta hoja describe lo que la app recibe del ETL para la LMP y lo que cambia respecto de la LMB. El detalle del ETL está en `docs/plan_lmp.md` y en `PROGRESO.md`.

## 1. Archivos

| Liga | Snapshot (solo lectura) | Base de trabajo (no la abre la app) |
|---|---|---|
| LMB | `data/lmb_gold.duckdb` | `data/lmb.duckdb` |
| LMP | `data/lmp_gold.duckdb` | `data/lmp.duckdb` |

Rutas relativas a la raíz del ETL. Hoy la app abre un solo snapshot (`R/data_access.R`: `LMB_GOLD_PATH` o `data/lmb_gold.duckdb`).
Para la LMP necesita poder abrir el snapshot que corresponda a la liga elegida.
Los dos snapshots se publican de forma atómica e independiente (cada liga tiene su corrida diaria, ver `docs/corrida_diaria.md`).

## 2. Esquema: idéntico al de la LMB

Mismas 39 tablas y mismas columnas en los dos snapshots (verificado 2026-12-18). No hay tablas ni columnas exclusivas de una liga.
Cualquier consulta de la app que funcione en la LMB corre en la LMP. Lo que cambia son los **valores** (secciones 3 a 6).

## 3. Temporadas y etiqueta (DECISIÓN C1)

- Temporadas disponibles: **2010 a 2026**. La 2026 está en curso y se actualiza a diario.
- `season_key` = año de la temporada según el API: `'2025'` es la temporada **2025-26** (octubre de 2025 a enero de 2026). La app debe **mostrar "2025-26"**
  (`season_key` y `season_key + 1` con dos cifras) y conservar `'2025'` como llave en las consultas.
- Los juegos de enero tienen `game_date` en el año siguiente, pero `season_key` es el de la temporada.
- La LMP no tiene temporadas partidas como la LMB 2018 (`'2018.1'`, `'2018.2'`).
- Temporada en curso en el ETL: antes del 1 de julio, la del año anterior (en enero de 2027, la temporada en curso es `'2026'`).

## 4. Alcance del dato (DECISIÓN B1)

- Solo temporada regular: `game_type2 = 'RS'`. No hay playoffs (D/L/W) ni Serie del Caribe.

## 5. Equipos

- **Sin divisiones ni zonas:** en la LMP `division_id` y `division_name` son NULL en `dim_team`, `standings_current` y `standings_daily`.
  `div_rank` es en la práctica el lugar en toda la liga (la partición por división NULL agrupa a todos).
- Los nombres van **por año** (`dim_team` por `team_id` y `year`). Casos con historia:
  - `674`: Algodoneros de Guasave hasta 2013; Charros de Jalisco desde 2014 (mismo `team_id`).
  - `5482` Algodoneros de Guasave (2019+), `5483` Sultanes de Monterrey (2019-2024), `676` Mayos de Navojoa (fuera en 2025, de vuelta en 2026),
    `6483` Jaguares de Nayarit (2025+), `6484` **"Tucson Baseball Team"** (solo 2025, nombre tal cual lo da el API; conviene un override de nombre en la app).
- 8 equipos de 2010 a 2018 y 10 desde 2019.
- Logos y catálogos de la app (`logos.csv`, `teams_ref.csv`) probablemente solo tienen equipos LMB.

## 6. Valores que la app debe interpretar distinto

- **Park factors (actualizado 2026-12-28):** desde el snapshot del 28/12 los park factors de la LMP están medidos (77 a 137) y la app los muestra como en la LMB. Lo que sigue es la nota original.
- **Park factors (original):** `gold.park_factors` existe y tiene todas las temporadas y equipos, pero **todos valen 100** por decisión (E2 / E2b = c, neutro hasta retomar la
  regresión multianual). Las métricas ajustadas por parque ("+" / "−") se calculan con ajuste 1, es decir, sin efecto del parque.
  La app no debe presentar esos 100 como park factors medidos (sugerencia: ocultarlos o rotularlos "neutro").
- **Constantes por liga:** pesos de wOBA, escala, cFIP, RpW, etc. son propios de cada liga y temporada (`gold.weights_*`). Ejemplo 2025: wOBA de liga 0.346 y escala 1.248 (LMB: 0.378 y 1.001).
  **No mezclar jugadores de las dos ligas en un mismo leaderboard de métricas.**
- **Mismo `player_id` en ambas ligas:** muchos jugadores juegan LMB y LMP. Para cruzarlos (p. ej. un perfil con las dos ligas) hay que abrir los dos snapshots
  (DuckDB `ATTACH ... (READ_ONLY)`); cada snapshot tiene su propio `dim_player`.
- **Forfeit no jugado (DECISIÓN I1):** `gold.team_game_results` tiene 2 filas (juego 638575, 2020) con `runs_scored` y `runs_allowed` NULL: cuenta en W-L pero no en carreras.
  Las sumas deben tolerar NULL.
- **Formato de juego:** las dobles carteleras se juegan a 7 entradas (`scheduled_innings = 7`, de 0 a 24 juegos por temporada). En extra innings hay corredor automático en 2B (verificado en 2025).
- Umbral para calificar: la misma convención que en la LMB.

## 7. Supuestos LMB detectados en la app (revisión de solo lectura, 2026-12-18)

- `R/data_access.R`: un solo snapshot (`lmb_db_path()`).
- `R/modules/module_standings.R`: zonas Norte/Sur fijas (`standing_norte`/`standing_sur`, `get_zone_division()`); H2H y evolución por `division_id = ?`.
  Con `division_id` NULL esas consultas devuelven vacío: en la LMP hay que usar el alcance de liga (`get_standings(scope = "league")` ya existe).
- Textos con el nombre de la liga: `app.R` ("Liga Mexicana de Béisbol") y el prompt del chatbot (`R/modules/mod_chatbot.R`).
- Archivos legacy de la app (`lmb_legacy_files` en `data_access.R`), que probablemente solo existen para la LMB.

## 8. Pendiente del lado del ETL (no está en Gold)

- **Standings por vueltas con puntos** (formato propio de la LMP). Gold solo tiene W-L acumulado de toda la temporada.
  Si la app los va a mostrar, se calculan primero en Gold, en el ETL, con su prueba y una DECISIÓN sobre el formato (fechas de corte de cada vuelta y tabla de puntos por lugar).
  La app no debería calcularlos por su cuenta.
- Problemas del dato de origen ya documentados: `docs/lmp_problemas_origen.md`.
