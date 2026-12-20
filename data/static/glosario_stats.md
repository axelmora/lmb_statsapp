# Glosario de stats — LMB ETL v4

Qué significa cada columna de las tablas de métricas del snapshot (`data/lmb_gold.duckdb`) y cómo la calcula v4. Las fórmulas salen del código, no de definiciones genéricas: si cambias el código, actualiza este archivo.

Fuentes:

| Bloque | Código |
|----|----|
| Conteos y tasas básicas (AVG, OBP, ERA, F%...) | `R/50_gold_compat.R` (`shape_*_raw`) sobre `gold.*_season_base` |
| Quality start | `sql/silver/transform.sql` + `config/config.yml` (`gold.qs_min_outs`, `gold.qs_max_er`) |
| Bateo avanzado | `legacy/players_hitting_etl_new.R` |
| Pitcheo avanzado | `legacy/players_pitching_etl.R` |
| Fildeo avanzado | `legacy/players_fielding_etl_new.R` |
| WPA / LI / Clutch | `R/65_wpa.R` → `gold.wpa_batting_season`, `gold.wpa_pitching_season` |
| Constantes de liga | `legacy/season_constants_builder.R` → `gold.weights_master`, `gold.park_factors` |

Convenciones generales:

- **Una fila por temporada × jugador × equipo.** Un jugador cambiado de club tiene una fila por equipo. Las métricas de **temporada completa** que no se pueden separar por equipo (RE24, disciplina al plato, batazos) quedan solo en la fila con más PA (bateo) o BF (pitcheo); las demás filas llevan `NA`. Así, sumar las filas de un jugador no duplica el valor (decisiones E3/G3).
- **IP siempre es outs / 3** en toda fórmula. `IP_display` usa la notación béisbol (6.1 = 6⅓) y es solo para mostrar.
- Solo temporada regular (`game_type2 = 'RS'`).
- Tasas en **%** van multiplicadas por 100 (`K%` = 22.5 significa 22.5 %).
- `Qualified` = `"YES"` / `"NO"` según el mínimo de cada tabla (ver abajo).
- Columnas de control en las tres tablas: `source` (`v4_game_level`), `calculated_at`, `model_version`, `source_batch_id`.

------------------------------------------------------------------------

## 1. Constantes de liga (`gold.weights_master`, `gold.park_factors`)

Se recalculan por temporada a partir de los datos de la propia LMB (no se importan constantes de MLB).

| Constante | Qué es | Cálculo |
|----|----|----|
| `nGames` | Juegos por equipo en la temporada | Juegos totales × 2 / `n_teams` (o el calendario oficial si está en `season_config`) |
| `n_teams` | Equipos en la temporada | Equipos distintos en `silver.game` |
| `R/PA` | Carreras de la liga por aparición al plato | R / PA de la liga |
| `RpW` | Carreras por victoria | `9 × (carreras totales / IP totales) × 1.5 + 3` (es decir, 1.5 × RA9 de la liga + 3) |
| `lgERA` | ERA de la liga | 9 × ER / IP |
| `lgRA9` | Carreras permitidas por 9 entradas, liga | 9 × R / IP |
| `cFIP` | Constante del FIP | `lgERA − (13·HR + 3·(BB + HBP) − 2·K) / IP` (totales de liga). Hace que el FIP de la liga = lgERA |
| `lgFIP` | FIP de la liga | Por construcción ≈ `lgERA` |
| `wBB, wHBP, w1B, w2B, w3B, wHR` | Pesos lineales de wOBA | Valor medio en RE24 de cada evento menos el valor de un out, multiplicado por `wOBAScale` |
| `wOBAScale` | Escala de wOBA | `lgOBP / wOBA_crudo_liga`: lleva el wOBA de la liga a la escala del OBP |
| `LgwOBA` | wOBA de la liga | = lgOBP (por construcción) |
| `runSB`, `runCS` | Valor en carreras de un robo / de un atrapado robando | Media del cambio de RE24 en esas jugadas |
| `lgwSB` | wSB de la liga por oportunidad | `(SB·runSB + CS·runCS) / (1B + uBB + HBP)` de la liga |
| `RlR_pos` | Carreras de reemplazo por PA (jugadores de posición) | `−((0.500 − 0.294) · nGames · RpW · n_teams · 0.57) / PA_liga`. Se guarda con signo negativo; los ETL usan `abs()` |
| `PosAdj` por posición (`weights_data`) | Ajuste posicional de temporada completa | Valores de FanGraphs por 162 juegos × compresión LMB × `nGames / 162` |
| `PF` (`gold.park_factors`) | Park factor del parque del equipo (100 = promedio) | Carreras por juego en casa vs. visita, corregidas por los parques que el equipo visitó de verdad (punto fijo iterativo, DECISIÓN PF2-A). Con `gold.park_factor: neutral` todos valen 100 |
| `ParkAdj` (interno) | Factor que se aplica al jugador | `(100 + PF) / 200`: el jugador juega la mitad de sus juegos en casa (PF 140 → 1.20) |
| Matriz RE24 (`gold.re24_matrix`) | Carreras esperadas en lo que resta de la entrada para cada uno de los 24 estados outs × bases | Promedio observado; usa las últimas `gold.re_matrix_seasons` temporadas |

Ajuste posicional base (carreras por 162 juegos × compresión):

| C | 1B | 2B | 3B | SS | LF | CF | RF | DH | P |
|----|----|----|----|----|----|----|----|----|----|
| +12.5 × 0.85 | −12.5 × 0.90 | +2.5 × 0.90 | +2.5 × 0.90 | +7.5 × 0.85 | −7.5 × 0.90 | +2.5 × 0.90 | −7.5 × 0.90 | −17.5 × 0.85 | 0 |

------------------------------------------------------------------------

## 2. Bateo — `gold.player_hitting`

### Identificación y conteo

| Stat | Qué es | Cálculo / nota |
|----|----|----|
| `Year`, `PlayerId`, `Name`, `Team`, `POS` | Temporada, id MLB, nombre, abreviatura del equipo, posición principal |  |
| `GP` | Juegos jugados |  |
| `PA` | Apariciones al plato |  |
| `AB` | Turnos oficiales |  |
| `H`, `1B`, `2B`, `3B`, `HR` | Hits, sencillos, dobles, triples, jonrones | `1B = H − 2B − 3B − HR` |
| `R`, `RBI` | Carreras anotadas, carreras impulsadas |  |
| `TB` | Bases totales |  |
| `BB`, `IBB`, `HBP`, `K` | Bases por bolas (incluye intencionales), intencionales, golpeados, ponches | `uBB = BB − IBB` (interno) |
| `SB`, `CS` | Bases robadas, atrapados robando |  |
| `SH`, `SF` | Toques de sacrificio, elevados de sacrificio |  |
| `GO`, `AO` | Outs por rola, outs por aire |  |
| `LOB` | Corredores dejados en base |  |

### Tasas clásicas

| Stat | Qué es | Cálculo |
|----|----|----|
| `AVG` | Promedio de bateo | H / AB |
| `OBP` | Porcentaje de embasarse | (H + BB + HBP) / (AB + BB + HBP + SF) |
| `SLG` | Slugging | TB / AB |
| `OPS` | On-base más slugging | OBP + SLG |
| `ISO` | Poder aislado | SLG − AVG |
| `BABIP` | Promedio de bolas en juego | (H − HR) / (AB − K − HR + SF) |
| `SB%` | Éxito en robos | SB / (SB + CS) (fracción, no %) |
| `GO/AO` | Relación rolas / elevados | GO / AO |
| `AB/HR` | Turnos por jonrón | AB / HR |
| `HRPCT` | Jonrones por turno, en % | 100 · HR / AB |
| `K%` | Ponches por PA, en % | 100 · K / PA |
| `BB%` | Bases por bolas **no intencionales** por PA, en % | 100 · uBB / PA |
| `BB/K` | Relación BB / K | 100 · BB / K (**ojo:** va ×100; 0.50 aparece como 50) |

### Valor ofensivo (sabermetría)

| Stat | Qué es | Cálculo |
|----|----|----|
| `wOBA` | Weighted on-base average: cuánto produce cada PA, con cada evento pesado por su valor en carreras, en escala de OBP | (wBB·uBB + wHBP·HBP + w1B·1B + w2B·2B + w3B·3B + wHR·HR) / (AB + uBB + SF + HBP) |
| `wRAA` | Carreras por encima del promedio de la liga según wOBA | ((wOBA − LgwOBA) / wOBAScale) · PA |
| `wRC` | Carreras creadas ponderadas | ((wOBA − LgwOBA) / wOBAScale + R/PA) · PA |
| `wRC+` | wRC por PA ajustado por parque, contra la liga (100 = promedio; 120 = 20 % mejor) | 100 · ((wRAA/PA + R/PA) + (R/PA − ParkAdj · R/PA)) / lgwRC_PA. `lgwRC_PA` = wRC/PA de la liga **sin pitchers** |
| `BatRuns` | Carreras de bateo vs. promedio, con ajuste de parque y de liga | wRAA + (R/PA − ParkAdj · R/PA) · PA + (R/PA − lgwRC_PA) · PA |
| `BsR` | Carreras por corrido de bases (solo robos) | (SB·runSB + CS·runCS) − lgwSB · (1B + uBB + HBP) |
| `RE24` | Carreras aportadas según el cambio en carreras esperadas en cada PA | Σ (RE_después − RE_antes + carreras en la jugada). Solo en la fila primaria |

### WAR

| Stat | Qué es | Cálculo |
|----|----|----|
| `PosAdj` | Ajuste posicional en carreras, prorrateado por tiempo jugado | No DH: (entradas defensivas / 9 / nGames) · PosAdj_posición. DH: (PA / (PA_liga / n_teams / 9)) · PosAdj_DH |
| `PosFTE` | Fracción de tiempo completo con la que se ponderó PosAdj | PosAdj = PosFTE · PosAdj_posición |
| `Replacement` | Crédito por jugar en lugar de un jugador de reemplazo | \|RlR_pos\| · PA |
| `mWAR_bat` | WAR de bateo, corrido y reemplazo (sin defensa) | (BatRuns + BsR + Replacement) / RpW |
| `INN`, `DRS_proxy`, `TZR`, `PosAdj_fld` | Traídas de la fila de fildeo con más INN **en ese equipo** | Ver sección 4. `PosAdj_fld` es informativo; no entra al WAR |
| `TZR_final` | Valor defensivo que sí entra al WAR | PosAdj (de bateo) + DRS_proxy (0 si no hay) |
| `mWAR` | WAR total del jugador de posición | mWAR_bat + TZR_final / RpW |

### Disciplina al plato y batazos (fila primaria)

Salen de `silver.pitch` (descripción de cada lanzamiento). No hay datos de zona, así que no existen O-Swing% ni Z-Contact%.

| Stat | Qué es | Cálculo |
|----|----|----|
| `Pitches` | Lanzamientos vistos |  |
| `Swing%` | Swings / lanzamientos | swing = strike tirándole, foul, foul tip, toque de foul, en juego, toque fallado |
| `Whiff%` | Fallos / swings | fallo = strike tirándole (incl. bloqueado) o toque fallado |
| `Contact%` | Contactos / swings | contacto = foul, foul tip, toque de foul, en juego |
| `SwStr%` | Fallos / lanzamientos |  |
| `CStr%` | Strikes cantados / lanzamientos |  |
| `CSW%` | (Strikes cantados + fallos) / lanzamientos |  |
| `BIP` | Bolas en juego con coordenadas |  |
| `Pull%`, `Center%`, `Oppo%` | Dirección del batazo según el lado del bateador | Ángulo desde home: \|ángulo\| ≤ 15° = centro; más de 15° hacia su lado = jalado; al lado contrario = opuesto |

### Win probability (sección 5)

`WPA`, `LI`, `WPA/LI`, `Clutch`, `PA_WPA`.

### Calificado

`Qualified = "YES"` si PA ≥ 2.7 × nGames.

------------------------------------------------------------------------

## 3. Pitcheo — `gold.player_pitching`

### Conteo

| Stat | Qué es | Nota |
|----|----|----|
| `GP`, `GS` | Juegos lanzados, juegos iniciados |  |
| `W`, `L`, `SV`, `SVO`, `HLD`, `BS` | Ganados, perdidos, salvados, oportunidades de salvamento, holds, salvamentos fallados |  |
| `CG`, `SHO` | Juegos completos, blanqueadas |  |
| `Outs` | Outs registrados | Base de todo cálculo de entradas |
| `IP` | Entradas lanzadas (magnitud) | Outs / 3 (6⅓ = 6.333) |
| `IP_display` | Entradas en notación béisbol | Solo para mostrar (6.1 = 6⅓) |
| `BF` | Bateadores enfrentados |  |
| `H`, `2B`, `3B`, `HR`, `R`, `ER` | Hits, dobles, triples, jonrones, carreras y carreras limpias permitidas |  |
| `BB`, `IBB`, `HBP`, `K` | Bases por bolas (incluye intencionales), intencionales, golpeados, ponches |  |
| `WP`, `BK` | Lanzamientos descontrolados, balks |  |
| `GO`, `AO` | Outs por rola / por aire |  |
| `NP` | Lanzamientos |  |

### Quality start

| Stat | Qué es | Cálculo |
|----|----|----|
| `QS` | Aperturas de calidad | Por juego: abridor con **≥ 18 outs** y **≤ 3 ER** (`gold.qs_min_outs`, `gold.qs_max_er`). Usa outs enteros, no IP en texto (corrige un bug de v3) |
| `QS%` | Porcentaje de aperturas de calidad | 100 · QS / GS |

### Tasas clásicas

| Stat | Qué es | Cálculo |
|----|----|----|
| `ERA` | Efectividad | 9 · ER / IP |
| `RA9` | Carreras totales por 9 entradas | 9 · R / IP |
| `WHIP` | Corredores por entrada | (BB + H) / IP |
| `K/9`, `BB/9`, `H/9`, `HR/9`, `R/9` | Por 9 entradas | 9 · X / IP |
| `K/BB` | Ponches por base por bolas | K / BB |
| `P/INN` | Lanzamientos por entrada | NP / IP |
| `GO/AO` | Rolas / elevados | GO / AO |
| `K%` | Ponches por bateador enfrentado, en % | 100 · K / BF |
| `BB%` | Bases por bolas **no intencionales** por BF, en % | 100 · uBB / BF |
| `K-BB%` | Diferencia | K% − BB% |
| `HR%` | Jonrones por BF, en % | 100 · HR / BF |

### Pitcheo independiente de la defensa

| Stat | Qué es | Cálculo |
|----|----|----|
| `FIP` | Fielding independent pitching: lo que el pitcher controla (HR, BB, HBP, K) en escala de ERA | (13·HR + 3·(uBB + HBP) − 2·K) / IP + cFIP |
| `xFIP` | FIP con jonrones esperados: sustituye los HR por elevados × HR/FB de la liga | (13·(FB · lgHR/FB) + 3·(uBB + HBP) − 2·K) / IP + cFIP. FB = flyout + jonrón + pop out, por pitcher **y equipo** (DECISIÓN H1) |
| `pFIP` | FIP ajustado por parque | FIP / ParkAdj |
| `cFIP` | Constante del FIP de la temporada (sección 1) | Se repite en cada fila |

### Índices "menos" (100 = promedio de liga; menor = mejor; ajustados por parque)

| Stat    | Cálculo                                       |
|---------|-----------------------------------------------|
| `ERA-`  | 100 · (ERA / ParkAdj) / lgERA                 |
| `FIP-`  | 100 · (FIP / ParkAdj) / lgERA (lgFIP = lgERA) |
| `xFIP-` | 100 · (xFIP / ParkAdj) / lgERA                |
| `RA9-`  | 100 · (RA9 / ParkAdj) / lgRA9                 |
| `pFIP-` | 100 · pFIP / lgERA                            |

### WAR de pitcheo

Se basa en pFIP llevado a escala RA9 (`pFIP_RA9 = pFIP + (lgRA9 − lgERA)`, interno), como FIPR9 de FanGraphs.

| Stat | Qué es | Cálculo |
|----|----|----|
| `dRPW` | Carreras por victoria dinámicas: un pitcher que lanza más entradas por juego cambia el entorno de carreras de sus juegos | (((18 − IP/GP) · lgRA9 + (IP/GP) · pFIP_RA9) / 18 + 2) · 1.5 |
| `RAA9` | Carreras por 9 entradas mejor que el promedio | lgRA9 − pFIP_RA9 |
| `rpL` | Nivel de reemplazo en victorias por juego | 0.03 · (1 − GS/GP) + 0.12 · (GS/GP) (relevista 0.03, abridor 0.12) |
| `mWAR` | WAR del pitcher | (RAA9 / dRPW + rpL) · (IP / 9) |
| `RE24_pit` | Carreras evitadas según el cambio en carreras esperadas (positivo = bueno) | −Σ (RE_después − RE_antes + carreras en la jugada). Solo en la fila con más BF |

### Disciplina (vista del pitcher, fila primaria)

`Pitches`, `Swing%`, `Whiff%`, `Contact%`, `SwStr%`, `CSW%`, `CStr%`: mismas definiciones que en bateo, agrupadas por pitcher.

### Win probability

`WPA`, `LI`, `pLI` (= LI, nombre heredado), `WPA/LI`, `Clutch`, `PA_WPA` (aquí cuenta BF). Ver sección 5.

### Calificado

`Qualified = "YES"` si IP ≥ 1.0 × nGames.

------------------------------------------------------------------------

## 4. Fildeo — `gold.player_fielding`

Una fila por jugador × equipo × posición. v4 **no crea filas de DH** en fildeo.

| Stat | Qué es | Cálculo / nota |
|----|----|----|
| `POS` | Posición defensiva |  |
| `GP` | Juegos en la posición |  |
| `GS` | Aperturas en la posición | v4: en el lineup inicial y ≥ 1 out en el campo, contado en la posición donde hizo más outs. El API cuenta "en el campo al primer lanzamiento" (DECISIÓN S2, documentada en `docs/parity_tratamientos.md`) |
| `INN` | Entradas defensivas | Outs / 3, redondeado a 1 decimal |
| `PO`, `A`, `E`, `TE` | Outs, asistencias, errores, errores de tiro |  |
| `TC` | Oportunidades totales |  |
| `F%` | Porcentaje de fildeo | (PO + A) / (PO + A + E); **1.000 si no tuvo oportunidades** (DECISIÓN D2) |
| `DP`, `TP` | Dobles y triples plays |  |
| `RF/G` | Range factor por juego | (PO + A) / GP |
| `RF/9` | Range factor por 9 entradas | 9 · (PO + A) / INN |
| `E/9`, `A/9`, `PO/9`, `DP/9` | Por 9 entradas | 9 · X / INN |
| `CS`, `SB` | Catchers: corredores atrapados robando / robos permitidos |  |
| `CS%` | Catchers: porcentaje de atrapados | CS / (CS + SB); `NA` si no es C |
| `PB`, `PK` | Passed balls, pickoffs |  |
| `CERA` | ERA del catcher: ER del equipo mientras él catchea | ER de cada juego prorrateadas por la fracción de outs que catcheó; 9 · ER / (outs/3) (DECISIÓN B1) |
| `CI` | Interferencias del catcher | Se toma del bateo (DECISIÓN A2) |
| `PosAdj` | Ajuste posicional de esa fila | (INN / (9 · nGames)) · PosAdj_posición. Informativo: el WAR usa el PosAdj de bateo |
| `DRS_proxy` | Estimación de carreras defensivas (no es DRS real) | z-score del RF/9 contra la posición (media ponderada por INN) × (RpW · 0.5) × min(INN / (9 · nGames), 1). Solo si INN ≥ 0.25 · nGames · 9 y no es pitcher; si no, `NA` |
| `TZR` | Valor defensivo total aproximado | DRS_proxy (0 si `NA`) + PosAdj |
| `Qualified` |  | `"YES"` si INN ≥ 0.5 · nGames |

------------------------------------------------------------------------

## 5. Win probability — WPA, LI, Clutch

La probabilidad de victoria y el leverage de cada turno vienen del API (se descargan con el juego, `silver.win_prob`). Solo entran los turnos con LI disponible, en las cuatro cifras a la vez.

| Stat | Qué es | Cálculo |
|----|----|----|
| `WPA` | Win probability added: victorias que el jugador sumó o restó a su equipo (+1.00 = una victoria completa) | Σ cambio de probabilidad de victoria en sus turnos, desde la perspectiva de su equipo. Pitcher: desde el equipo que defiende |
| `LI` / `pLI` | Leverage index promedio de sus turnos (1.0 = presión promedio) | Media de LI por turno |
| `WPA/LI` | WPA "sin contexto": lo que habría sumado en situaciones de presión promedio | Σ (WPA_turno / LI_turno) |
| `Clutch` | Rendimiento en momentos de presión respecto a su propio nivel | WPA / pLI − WPA/LI (FanGraphs) |
| `PA_WPA` | Turnos que entraron al cálculo | PA (bateo) o BF (pitcheo) con LI |

A nivel liga, el WPA de bateadores y el de pitchers suman \~0 (`wpa_sanity()`). Redondeo a 2 decimales; el valor exacto queda en `gold.wpa_*_season`.

------------------------------------------------------------------------

## 6. Puntos a tener en cuenta

Detectados al escribir este glosario. **No se han cambiado**; quedan como observaciones.

1.  **`BB/K` va ×100** en bateo (0.50 aparece como 50), a diferencia de `K/BB` en pitcheo, que es una razón simple.
2.  **cFIP usa BB totales** (con intencionales), pero el FIP de cada pitcher usa uBB. El FIP agregado de los pitchers no reproduce exactamente lgERA.
3.  **Comentario de `RpW` desactualizado**: el encabezado de `calc_rpw()` dice "RPG × 1.5", pero el código calcula `1.5 · RA9_liga + 3`. Lo que se documenta aquí es el código.
4.  **`HRPCT` (bateo) y `HR%` (pitcheo) usan denominadores distintos**: AB en bateo, BF en pitcheo.
5.  **`BsR` solo considera robos** (SB/CS), no tomar bases extra ni outs en las bases.
