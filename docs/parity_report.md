# Reporte de paridad: v3 vs Gold

Generado por `scripts/parity_v3_vs_gold.R` el 2026-12-17 19:44.
Gold: modelo **v4.2**, calculado 2026-12-18 02:51:30, datos al **2026-08-06**. v3: archivos `.rds` de `data/cache/`.

Reglas: los conteos deben ser iguales y aquí se lista toda diferencia. Las métricas avanzadas pueden diferir por la nueva metodología; se reporta magnitud y casos extremos. No se ajustó ningún valor ni tolerancia.

**Granularidad.** v3 tiene una fila por jugador-temporada (equipos combinados). Gold, una por jugador-equipo-temporada. Por eso los conteos se comparan por jugador-temporada, sumando Gold sobre equipos (la suma de conteos es exacta). Las métricas avanzadas solo se comparan en jugadores con un solo equipo en la temporada, donde ambos describen el mismo periodo.

## Resumen

1. **Tablas de equipo.** `team_hitting` difiere en GP, PA, AB, H, 2B, HR, R, RBI, BB, IBB, HBP, K, SB, TB, GO, 1B; `team_pitching` difiere en GP, W, L, H, HR, R, BB, IBB, HBP, K, BF, WP, BK, HLD, GIDP, GO, AO, NP, O; `team_fielding` difiere en GP, TC, PO, A, E, TE, PB, PK, CS, SB. Celdas con diferencia: esperado 800, abierto 0, sin clasificar 0 (Gold suma a sus jugadores; v3 es el API de equipos). En `team_hitting`, GO difiere en 13 temporadas; el 99% del volumen es 2019 (punto 4). En `team_fielding`, PO de Gold es menor en 6,553 (v3 893,593, Gold 887,040; 71% en 2019) y TC en 6,964; el catálogo lo explica porque el API de equipos trae más PO que outs. Tasas: diferencia máxima de 0.001 en AVG/OBP/SLG y 0.01 en WHIP (ERA igual); por las constantes nuevas, wRAA y wRC difieren hasta 4.4 y 5.0 carreras, y FIP hasta 0.03.
2. **Posiciones 2026 y marcadores iguales; asistencia casi igual.** Diferencias: "Home Openings" (v3 no coincide con juegos en casa ni con juegos con asistencia), promedio de asistencia como visitante en 8 equipos, 3 totales con diferencia de 2 aficionados o menos, y 14 juegos que v3 repite con otra fecha.
3. **Conteos por jugador: casi iguales pero no idénticos.** Bateo 98.48% de celdas iguales, pitcheo 99.57%. Totales de liga: en bateo difieren 5 temporadas (2007, 2016, 2017, 2018.1, 2021; suma absoluta 44) y en pitcheo 10 (suma absoluta 47). La mayor diferencia: 2016 (PA −11).
4. **GO/AO** difieren en muchas filas. Casi todo es 2019: v3 tiene GO = 160 para toda la liga (dato roto en origen). Gold lo corrige tanto en `player_hitting` (18,129) como en `team_hitting` (18,129). AO de Gold es menor en 22 temporadas (31 a 99 por temporada). **Inconsistencia interna de Gold**: los totales de `team_hitting` no cuadran con la suma de sus jugadores en AO (29 a 99) por temporada; ver sección 7. Catalogado como abierto (W1 / Y3b).
5. **Decisiones de pitcheo**: ya no hay filas cuyo `PlayerId` sea un `team_id`. Quedan diferencias menores: W en 2 filas, L en 2 filas, SV en 0 filas, SVO en 2 filas.
6. **Fildeo**: v3 tiene 4,431 filas de DH que Gold no incluye; además, 9 filas que no son DH están solo en v3 y 3 solo en Gold (sección 3.1). CS/SB/PB/PK/CI vienen vacíos en v3 para no receptores (`na_vs_value`). CI coincide (231 en ambos). GS difiere en 2,172 filas.
7. **Métricas avanzadas** (jugadores con un solo equipo): wOBA y wRC+ con p95 de 0.001 y 1; mWAR de bateo con p95 0.4 y máximo 1.2 (PosAdj y TZR con correlación 0.85 y 0.89). En pitcheo, mWAR con máximo 0.10; FIP llega a 223.99 de diferencia solo en relevistas con pocos outs (con ≥ 50 IP el máximo es 0.11).
8. **Constantes (Guts)**: Gold usa pesos lineales distintos (w2B +0.14 a +0.20, wHR −0.14 a −0.09, wOBAScale −0.09 a −0.06). No es error de paridad; es la metodología v4. Park factors: 74 de 110 iguales, máximo 51.

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`, 34 reglas; causas verificadas en el ETL): de 129,177 diferencias (celdas y filas solo en una fuente), 127,233 son esperadas, 1,931 están abiertas y **13 no tienen causa verificada**.
- Abiertas, por referencia: Filas con PA = 0 (9); Juegos 'Final' vacíos (71); N1 (4); W1 / W2 (1825); W1 / Y3b (22).
- Sin clasificar, por tabla: `fielding` 12; `hitting` 1. Detalle en cada sección y en la columna `estado` de los CSV.

Ninguna diferencia se corrigió en la app: se muestra lo que hay en Gold. Puntos abiertos para el ETL fuera del catálogo: 2 filas sin nombre en `dim_player` (sección 7).

## 1. Bateo por jugador

### 1.1 Conteos por jugador-temporada

- Filas emparejadas: **7,722**. Solo en v3: **0**. Solo en Gold: **81**.
- Filas con al menos una diferencia: **2232**. Lista completa: [`parity/hitting_counts.csv`](parity/hitting_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 7,682 | 40 | 0 | 392,724 | 392,770 | 46 |
| PA | 7,702 | 20 | 0 | 1,394,549 | 1,394,533 | 20 |
| AB | 7,700 | 22 | 0 | 1,224,438 | 1,224,424 | 22 |
| H | 7,704 | 18 | 0 | 358,789 | 358,783 | 18 |
| 2B | 7,720 | 2 | 0 | 64,708 | 64,708 | 2 |
| 3B | 7,722 | 0 | 0 | 5,799 | 5,799 | 0 |
| HR | 7,719 | 3 | 0 | 33,928 | 33,927 | 3 |
| R | 7,710 | 12 | 0 | 194,609 | 194,607 | 12 |
| RBI | 7,709 | 13 | 0 | 180,623 | 180,619 | 14 |
| BB | 7,713 | 9 | 0 | 126,047 | 126,046 | 9 |
| IBB | 7,718 | 4 | 0 | 6,836 | 6,836 | 4 |
| K | 7,712 | 10 | 0 | 219,137 | 219,131 | 10 |
| HBP | 7,720 | 2 | 0 | 17,435 | 17,435 | 2 |
| SB | 7,719 | 3 | 0 | 23,166 | 23,163 | 3 |
| CS | 7,722 | 0 | 0 | 12,566 | 12,566 | 0 |
| SF | 7,722 | 0 | 0 | 10,927 | 10,927 | 0 |
| SH | 7,718 | 4 | 0 | 15,465 | 15,465 | 4 |
| TB | 7,704 | 18 | 0 | 536,879 | 536,870 | 29 |
| GO | 7,230 | 492 | 0 | 344,924 | 362,730 | 18,160 |
| AO | 5,897 | 1,825 | 0 | 310,146 | 308,628 | 2,206 |
| LOB | 7,657 | 65 | 0 | 556,209 | 556,251 | 84 |
| 1B | 7,709 | 13 | 0 | 254,354 | 254,349 | 13 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 750 · abierto 1825 · **sin clasificar 0**.
- Filas solo en v3: esperado 0 · abierto 0 · **sin clasificar 0**. Filas solo en Gold: esperado 0 · abierto 80 · **sin clasificar 1**.

Abiertas (conocidas, sin resolver en Gold):

| catalog_id | ref | stats | celdas | temporadas |
|---|---|---|---|---|
| H-AO | W1 / W2 | AO | 1,825 | 22 |

Sin causa verificada en el catálogo (revisar; la lista completa está en los CSV, columna `estado`):

| tipo | stat | temporada | celdas | max_abs |
|---|---|---|---|---|
| solo en Gold | - | 2016 | 1 | NA |

Solo en Gold (primeros 10):

| Year | PlayerId | estado | catalog_id | ref | nota | Name | Team | PA |
|---|---|---|---|---|---|---|---|---|
| 2006 | 477,543 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Angel Adrian Ramirez | MVA | 0 |
| 2006 | 485,633 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Orlando Parra | CAM | 0 |
| 2007 | 443,536 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Matthew Hammons | MVA | 0 |
| 2007 | 510,607 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Nemesio Hernandez | OAX | 0 |
| 2010 | 477,470 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Julio Jimenez | TAB | 0 |
| 2010 | 477,544 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Nestor Renovato | MIN | 0 |
| 2012 | 585,751 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Victor Hernandez | MIN | 0 |
| 2013 | 576,028 | abierto | H-PA0 | Filas con PA = 0 | Apariciones sin PA (corredor o defensivo) que v3 no tiene. Sin decisión. | Jose Meraz | MIN | 0 |
| 2015 | 425,510 | abierto | H-EMPTY | Juegos 'Final' vacíos | Jugadores listados solo en 431736 (2015) o 552836 (2018.2), juegos que el API dejó sin estadísticas: GP 1, PA 0. Sin decisión. | Francisco Cruceta | PUE | 0 |
| 2015 | 425,656 | abierto | H-EMPTY | Juegos 'Final' vacíos | Jugadores listados solo en 431736 (2015) o 552836 (2018.2), juegos que el API dejó sin estadísticas: GP 1, PA 0. Sin decisión. | Wilfredo Ledezma | PUE | 0 |

### 1.2 Tasas y métricas avanzadas (jugadores con un solo equipo)

Diferencia = Gold − v3. Lista completa: [`parity/hitting_advanced.csv`](parity/hitting_advanced.csv).

| metric | n | mean_diff | median_abs | p95_abs | max_abs | corr |
|---|---|---|---|---|---|---|
| AVG | 6,351 | 0.000 | 0.0 | 0.000 | 0.014 | 1.000 |
| OBP | 6,359 | 0.000 | 0.0 | 0.000 | 0.021 | 1.000 |
| SLG | 6,351 | 0.000 | 0.0 | 0.000 | 0.015 | 1.000 |
| OPS | 6,351 | 0.000 | 0.0 | 0.001 | 0.029 | 1.000 |
| wOBA | 6,359 | 0.000 | 0.0 | 0.001 | 0.016 | 1.000 |
| wRAA | 6,359 | -0.003 | 0.0 | 0.100 | 1.600 | 1.000 |
| wRC | 6,359 | 0.003 | 0.0 | 0.000 | 2.000 | 1.000 |
| wRC+ | 6,359 | -0.015 | 0.0 | 1.000 | 10.000 | 1.000 |
| BatRuns | 6,359 | -0.002 | 0.0 | 0.100 | 1.600 | 1.000 |
| BsR | 6,703 | -0.001 | 0.0 | 0.100 | 0.300 | 0.999 |
| PosAdj | 6,703 | -0.237 | 0.6 | 4.490 | 13.900 | 0.853 |
| mWAR_bat | 6,359 | 0.000 | 0.0 | 0.000 | 0.200 | 1.000 |
| mWAR | 6,359 | -0.025 | 0.1 | 0.400 | 1.200 | 0.988 |
| RE24 | 6,351 | 0.001 | 0.9 | 6.800 | 17.300 | 0.970 |
| TZR | 6,574 | -0.236 | 0.4 | 3.900 | 11.400 | 0.904 |
| TZR_final | 6,703 | -0.245 | 0.6 | 4.400 | 14.000 | 0.891 |

Casos extremos con PA ≥ 200:

**wOBA**

| Year | Name | Team | PA | v3 | gold | diff |
|---|---|---|---|---|---|---|
| 2007 | Donny Leon | PUE | 420 | 0.499 | 0.495 | -0.004 |
| 2007 | Ivan Terrazas | MVA | 300 | 0.375 | 0.371 | -0.004 |
| 2007 | Domingo Castro | MVA | 399 | 0.307 | 0.312 | 0.005 |
| 2007 | Pedro Diaz | MVA | 350 | 0.405 | 0.402 | -0.003 |
| 2010 | Jaime Trejo | TIG | 217 | 0.385 | 0.389 | 0.004 |

**wRC+**

| Year | Name | Team | PA | v3 | gold | diff |
|---|---|---|---|---|---|---|
| 2007 | Donny Leon | PUE | 420 | 187 | 185 | -2 |
| 2007 | Ivan Terrazas | MVA | 300 | 106 | 103 | -3 |
| 2007 | Domingo Castro | MVA | 399 | 62 | 65 | 3 |
| 2007 | Pedro Diaz | MVA | 350 | 126 | 124 | -2 |
| 2007 | Cesar Tapia | PUE | 340 | 138 | 136 | -2 |

**mWAR**

| Year | Name | Team | PA | v3 | gold | diff |
|---|---|---|---|---|---|---|
| 2005 | Nicolas Garcia | SLT | 406 | 0.5 | -0.5 | -1.0 |
| 2005 | Ivan Cervantes | OAX | 448 | 1.1 | 0.2 | -0.9 |
| 2007 | Ivan Cervantes | PUE | 406 | 2.7 | 1.8 | -0.9 |
| 2011 | Geronimo Gil | MEX | 309 | 1.3 | 2.3 | 1.0 |
| 2015 | Travis Denker | TAM | 472 | 0.8 | 2.0 | 1.2 |

## 2. Pitcheo por jugador

### 2.1 Conteos por jugador-temporada

- Filas emparejadas: **8,497**. Solo en v3: **3**. Solo en Gold: **3**.
- Filas con al menos una diferencia: **806**. Lista completa: [`parity/pitching_counts.csv`](parity/pitching_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 8,486 | 11 | 0 | 166,551 | 166,551 | 12 |
| GS | 8,497 | 0 | 0 | 35,890 | 35,890 | 0 |
| Outs | 8,318 | 179 | 0 | 933,904 | 933,897 | 209 |
| ER | 8,490 | 7 | 0 | 175,427 | 175,423 | 8 |
| R | 8,490 | 7 | 0 | 194,611 | 194,607 | 8 |
| H | 8,490 | 7 | 0 | 358,789 | 358,783 | 12 |
| 2B | 8,497 | 0 | 0 | 64,708 | 64,708 | 0 |
| 3B | 8,497 | 0 | 0 | 5,799 | 5,799 | 0 |
| HR | 8,496 | 1 | 0 | 33,928 | 33,927 | 1 |
| BB | 8,491 | 6 | 0 | 126,046 | 126,046 | 6 |
| IBB | 8,495 | 2 | 0 | 6,836 | 6,836 | 2 |
| K | 8,489 | 8 | 0 | 219,137 | 219,131 | 8 |
| BF | 8,480 | 17 | 0 | 1,394,544 | 1,394,534 | 44 |
| HBP | 8,494 | 3 | 0 | 17,434 | 17,435 | 3 |
| WP | 8,495 | 2 | 0 | 21,935 | 21,933 | 2 |
| BK | 8,496 | 1 | 0 | 1,781 | 1,782 | 1 |
| W | 8,495 | 2 | 0 | 17,916 | 17,914 | 2 |
| L | 8,495 | 2 | 0 | 17,915 | 17,913 | 2 |
| SV | 8,497 | 0 | 0 | 8,134 | 8,134 | 0 |
| SVO | 8,495 | 2 | 0 | 13,936 | 13,938 | 2 |
| HLD | 8,495 | 2 | 0 | 18,459 | 18,461 | 2 |
| BS | 8,495 | 2 | 0 | 5,802 | 5,804 | 2 |
| CG | 8,497 | 0 | 0 | 703 | 703 | 0 |
| SHO | 8,497 | 0 | 0 | 224 | 224 | 0 |
| NP | 8,359 | 138 | 0 | 4,837,346 | 4,838,455 | 1,295 |
| GO | 7,937 | 560 | 0 | 344,941 | 362,730 | 18,179 |
| AO | 8,469 | 28 | 0 | 310,156 | 310,151 | 31 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 983 · abierto 4 · **sin clasificar 0**.
- Filas solo en v3: esperado 3 · abierto 0 · **sin clasificar 0**. Filas solo en Gold: esperado 3 · abierto 0 · **sin clasificar 0**.

Abiertas (conocidas, sin resolver en Gold):

| catalog_id | ref | stats | celdas | temporadas |
|---|---|---|---|---|
| P-N1 | N1 | L, W | 4 | 2 |

Solo en Gold (primeros 10):

| Year | PlayerId | estado | catalog_id | ref | nota | Name | Team | GP | Outs | W | L |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 2005 | 447,520 | esperado | P-P1G | P1 | Sin participación pero con decisión (L o HLD): Gold conserva la fila. | Matthew Hammond | TIJ | 0 | 0 | 0 | 1 |
| 2005 | 484,396 | esperado | P-P1G | P1 | Sin participación pero con decisión (L o HLD): Gold conserva la fila. | 484396 | VAQ | 0 | 0 | 0 | 0 |
| 2025 | 477,555 | esperado | P-P1G | P1 | Sin participación pero con decisión (L o HLD): Gold conserva la fila. | Erick Rodriguez | MTY | 0 | 0 | 0 | 0 |

Solo en v3 (primeros 10):

| Year | PlayerId | estado | catalog_id | ref | nota | Name | Team | GP | Outs |
|---|---|---|---|---|---|---|---|---|---|
| 2007 | 468,372 | esperado | P-P1V | P1 | Sin participación ni decisión: Gold no crea la fila. | Edgar Ahumada | SLT | 0 | 0 |
| 2007 | 524,169 | esperado | P-P1V | P1 | Sin participación ni decisión: Gold no crea la fila. | Oscar Lemus | MTY | 0 | 0 |
| 2012 | 529,900 | esperado | P-T1V | T1 | Alias de 477442: Gold lo fusiona con el ID real. | NA | TAB | 2 | 5 |

### 2.2 Tasas y métricas avanzadas (pitchers con un solo equipo)

Diferencia = Gold − v3. Lista completa: [`parity/pitching_advanced.csv`](parity/pitching_advanced.csv).

| metric | n | mean_diff | median_abs | p95_abs | max_abs | corr |
|---|---|---|---|---|---|---|
| ERA | 7,123 | 0.000 | 0.00 | 0.00 | 0.73 | 1.000 |
| WHIP | 7,123 | 0.000 | 0.00 | 0.00 | 0.17 | 1.000 |
| K% | 7,153 | -0.001 | 0.00 | 0.00 | 2.20 | 1.000 |
| BB% | 7,153 | 0.000 | 0.00 | 0.00 | 1.80 | 1.000 |
| FIP | 7,123 | -0.782 | 0.02 | 0.38 | 223.99 | 0.912 |
| xFIP | 7,116 | -0.457 | 0.02 | 0.50 | 112.00 | 0.900 |
| pFIP | 7,123 | -0.782 | 0.02 | 0.38 | 223.99 | 0.912 |
| ERA- | 7,123 | -0.338 | 0.00 | 1.00 | 19.00 | 1.000 |
| FIP- | 7,123 | -15.241 | 0.00 | 8.00 | 3,988.00 | 0.912 |
| RA9 | 7,123 | -2.174 | 0.03 | 1.14 | 504.00 | 0.928 |
| mWAR | 7,123 | 0.005 | 0.00 | 0.00 | 0.10 | 1.000 |
| RE24_pit | 7,143 | -0.042 | 0.60 | 5.90 | 16.80 | 0.953 |

Casos extremos con ≥ 150 outs (50 IP):

**FIP**

| Year | Name | Team | Outs | v3 | gold | diff |
|---|---|---|---|---|---|---|
| 2007 | Nerio Rodriguez | MVA | 439 | 3.98 | 4.03 | 0.05 |
| 2007 | Miguel Gonzalez | SLT | 197 | 3.17 | 3.21 | 0.04 |
| 2010 | Scott Chiasson | TIG | 172 | 4.50 | 4.41 | -0.09 |
| 2010 | Jose Vargas | YUC | 185 | 3.10 | 3.21 | 0.11 |
| 2013 | Gabriel Alfaro | OAX | 189 | 3.37 | 3.41 | 0.04 |

**mWAR**

| Year | Name | Team | Outs | v3 | gold | diff |
|---|---|---|---|---|---|---|
| 2005 | Victor Alvarez | MXO | 257 | 2.1 | 2.2 | 0.1 |
| 2005 | Alonso Beltran | TIJ | 376 | 3.0 | 3.1 | 0.1 |
| 2005 | Juan Delgadillo | TAB | 376 | 2.0 | 2.1 | 0.1 |
| 2005 | Juan Jesus Alvarez | CAM | 320 | 1.7 | 1.8 | 0.1 |
| 2017 | Nestor Molina | VER | 458 | 4.1 | 4.2 | 0.1 |

## 3. Fildeo por jugador

### 3.1 Conteos por jugador-posición-temporada

- Filas emparejadas: **24,805**. Solo en v3: **4440**. Solo en Gold: **3**.
- Filas con al menos una diferencia: **23587**. Lista completa: [`parity/fielding_counts.csv`](parity/fielding_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 24,620 | 185 | 0 | 504,312 | 504,243 | 199 |
| GS | 22,633 | 2,172 | 0 | 323,013 | 322,967 | 2,442 |
| TC | 24,607 | 198 | 0 | 1,353,543 | 1,353,717 | 374 |
| PO | 24,682 | 123 | 0 | 933,958 | 934,074 | 250 |
| A | 24,743 | 62 | 0 | 388,769 | 388,825 | 90 |
| E | 24,759 | 46 | 0 | 30,816 | 30,818 | 46 |
| TE | 24,797 | 8 | 0 | 14,303 | 14,307 | 8 |
| DP | 24,594 | 211 | 0 | 110,735 | 110,577 | 216 |
| TP | 24,802 | 3 | 0 | 160 | 157 | 3 |
| CS | 1,376 | 1 | 23,428 | 12,567 | 12,566 | 1 |
| SB | 1,373 | 4 | 23,428 | 23,166 | 23,162 | 4 |
| PB | 1,366 | 11 | 23,428 | 2,955 | 2,944 | 11 |
| PK | 1,374 | 3 | 23,428 | 755 | 757 | 4 |
| CI | 1,377 | 0 | 23,428 | 231 | 231 | 0 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 120166 · abierto 0 · **sin clasificar 1**.
- Filas solo en v3: esperado 4432 · abierto 0 · **sin clasificar 8**. Filas solo en Gold: esperado 0 · abierto 0 · **sin clasificar 3**.

Sin causa verificada en el catálogo (revisar; la lista completa está en los CSV, columna `estado`):

| tipo | stat | temporada | celdas | max_abs |
|---|---|---|---|---|
| diferencia | DP | 2012 | 1 | 1 |
| solo en Gold | - | 2024 | 2 | NA |
| solo en Gold | - | 2026 | 1 | NA |
| solo en v3 | - | 2005 | 1 | NA |
| solo en v3 | - | 2008 | 1 | NA |
| solo en v3 | - | 2014 | 2 | NA |
| solo en v3 | - | 2015 | 1 | NA |
| solo en v3 | - | 2024 | 1 | NA |
| solo en v3 | - | 2025 | 2 | NA |

Filas por posición:

| POS | v3_rows | gold_rows | diff |
|---|---|---|---|
| 1B | 2,444 | 2,444 | 0 |
| 2B | 1,953 | 1,952 | -1 |
| 3B | 2,004 | 2,004 | 0 |
| C | 1,378 | 1,377 | -1 |
| CF | 1,751 | 1,751 | 0 |
| DH | 4,431 | 0 | -4,431 |
| LF | 2,639 | 2,637 | -2 |
| P | 8,498 | 8,497 | -1 |
| RF | 2,578 | 2,577 | -1 |
| SS | 1,569 | 1,569 | 0 |

Filas solo en v3 que son DH: **4431** de 4440.

Filas jugador-posición por temporada:

| Year | v3_rows | gold_rows | diff |
|---|---|---|---|
| 2005 | 1,197 | 1,020 | -177 |
| 2006 | 1,246 | 1,035 | -211 |
| 2007 | 1,242 | 1,040 | -202 |
| 2008 | 1,221 | 1,018 | -203 |
| 2009 | 1,159 | 989 | -170 |
| 2010 | 1,208 | 1,014 | -194 |
| 2011 | 1,123 | 964 | -159 |
| 2012 | 1,306 | 1,103 | -203 |
| 2013 | 1,239 | 1,062 | -177 |
| 2014 | 1,245 | 1,051 | -194 |
| 2015 | 1,259 | 1,057 | -202 |
| 2016 | 1,318 | 1,097 | -221 |
| 2017 | 1,309 | 1,106 | -203 |
| 2018.1 | 1,094 | 934 | -160 |
| 2018.2 | 1,060 | 906 | -154 |
| 2019 | 1,364 | 1,155 | -209 |
| 2021 | 1,353 | 1,157 | -196 |
| 2022 | 1,517 | 1,298 | -219 |
| 2023 | 1,490 | 1,257 | -233 |
| 2024 | 1,739 | 1,487 | -252 |
| 2025 | 1,806 | 1,548 | -258 |
| 2026 | 1,750 | 1,510 | -240 |

## 4. Totales de liga por temporada

Bateo (Gold − v3, suma de jugadores):

| Year | ΔPA | ΔAB | ΔH | ΔHR | ΔBB | ΔK | ΔR |
|---|---|---|---|---|---|---|---|
| 2005 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2006 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2007 | -1 | -1 | 0 | 0 | 0 | 0 | 0 |
| 2008 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2009 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2010 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2011 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2012 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2013 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2014 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2015 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2016 | -11 | -10 | -5 | -1 | -1 | -3 | -2 |
| 2017 | -2 | 0 | -1 | 0 | 0 | -1 | 0 |
| 2018.1 | -1 | 0 | 0 | 0 | 0 | -1 | 0 |
| 2018.2 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2019 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2021 | 0 | -2 | 0 | 0 | 0 | -1 | 0 |
| 2022 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2023 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2024 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2025 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2026 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |

Pitcheo (Gold − v3, suma de jugadores):

| Year | ΔOuts | ΔER | ΔH | ΔBB | ΔK | ΔHR | ΔBF |
|---|---|---|---|---|---|---|---|
| 2005 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2006 | -1 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2007 | -1 | 0 | 0 | 0 | 0 | 0 | -1 |
| 2008 | -1 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2009 | -2 | -1 | 0 | 0 | 0 | 0 | 0 |
| 2010 | 1 | -1 | 0 | 0 | 0 | 0 | 0 |
| 2011 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2012 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2013 | -1 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2014 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2015 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2016 | -5 | -2 | -5 | -1 | -3 | -1 | -11 |
| 2017 | 0 | 0 | -1 | 0 | -1 | 0 | -2 |
| 2018.1 | 0 | 0 | 0 | 0 | -1 | 0 | -1 |
| 2018.2 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2019 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2021 | -2 | 0 | 0 | 0 | -1 | 0 | 0 |
| 2022 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2023 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2024 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2025 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| 2026 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |

## 5. Tablas de equipo

### 5.1 team_hitting: conteos por equipo-temporada

- Filas emparejadas: **336**. Solo en v3: **0**. Solo en Gold: **32**.
- Filas con al menos una diferencia: **96**. Lista completa: [`parity/team_hitting_counts.csv`](parity/team_hitting_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 334 | 2 | 0 | 34,098 | 34,100 | 2 |
| PA | 325 | 11 | 0 | 1,324,423 | 1,324,409 | 26 |
| AB | 327 | 9 | 0 | 1,162,668 | 1,162,655 | 23 |
| H | 329 | 7 | 0 | 340,688 | 340,682 | 14 |
| 2B | 334 | 2 | 0 | 61,489 | 61,489 | 2 |
| 3B | 336 | 0 | 0 | 5,495 | 5,495 | 0 |
| HR | 335 | 1 | 0 | 32,320 | 32,319 | 1 |
| R | 333 | 3 | 0 | 184,888 | 184,886 | 4 |
| RBI | 329 | 7 | 0 | 171,602 | 171,598 | 8 |
| BB | 335 | 1 | 0 | 119,873 | 119,872 | 1 |
| IBB | 334 | 2 | 0 | 6,511 | 6,511 | 2 |
| HBP | 334 | 2 | 0 | 16,594 | 16,594 | 2 |
| K | 329 | 7 | 0 | 207,860 | 207,855 | 7 |
| SB | 333 | 3 | 0 | 21,905 | 21,902 | 3 |
| CS | 336 | 0 | 0 | 12,010 | 12,010 | 0 |
| SF | 336 | 0 | 0 | 10,323 | 10,323 | 0 |
| SH | 336 | 0 | 0 | 14,745 | 14,745 | 0 |
| TB | 329 | 7 | 0 | 510,127 | 510,118 | 19 |
| LOB | 336 | 0 | 0 | 252,524 | 252,524 | 0 |
| GO | 255 | 81 | 0 | 326,827 | 344,633 | 18,142 |
| AO | 336 | 0 | 0 | 294,526 | 294,526 | 0 |
| 1B | 329 | 7 | 0 | 241,384 | 241,379 | 11 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 152 · abierto 0 · **sin clasificar 0**.
- Filas solo en v3: esperado 0 · abierto 0 · **sin clasificar 0**. Filas solo en Gold: esperado 32 · abierto 0 · **sin clasificar 0**.

Tasas y métricas avanzadas (Gold − v3):

| metric | n | mean_diff | median_abs | p95_abs | max_abs | corr |
|---|---|---|---|---|---|---|
| AVG | 336 | 0.000 | 0.0 | 0.000 | 0.001 | 1 |
| OBP | 336 | 0.000 | 0.0 | 0.000 | 0.001 | 1 |
| SLG | 336 | 0.000 | 0.0 | 0.000 | 0.001 | 1 |
| OPS | 336 | 0.000 | 0.0 | 0.000 | 0.002 | 1 |
| wOBA | 336 | 0.000 | 0.0 | 0.001 | 0.001 | 1 |
| wRAA | 336 | -0.115 | 0.1 | 3.600 | 4.400 | 1 |
| wRC | 336 | -0.116 | 0.0 | 3.000 | 5.000 | 1 |
| wRC+ | 336 | -0.003 | 0.0 | 1.000 | 1.000 | 1 |
| BaseRuns | 336 | -0.028 | 0.0 | 0.000 | 4.000 | 1 |

### 5.2 team_pitching: conteos por equipo-temporada

- Filas emparejadas: **336**. Solo en v3: **0**. Solo en Gold: **32**.
- Filas con al menos una diferencia: **112**. Lista completa: [`parity/team_pitching_counts.csv`](parity/team_pitching_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 334 | 2 | 0 | 34,098 | 34,100 | 2 |
| W | 335 | 1 | 0 | 17,023 | 17,024 | 1 |
| L | 335 | 1 | 0 | 17,023 | 17,024 | 1 |
| H | 331 | 5 | 0 | 340,688 | 340,682 | 8 |
| HR | 335 | 1 | 0 | 32,320 | 32,319 | 1 |
| ER | 336 | 0 | 0 | 166,139 | 166,139 | 0 |
| R | 330 | 6 | 0 | 184,890 | 184,886 | 8 |
| BB | 335 | 1 | 0 | 119,873 | 119,872 | 1 |
| IBB | 334 | 2 | 0 | 6,511 | 6,511 | 2 |
| HBP | 334 | 2 | 0 | 16,594 | 16,594 | 2 |
| K | 329 | 7 | 0 | 207,860 | 207,855 | 7 |
| BF | 327 | 9 | 0 | 1,324,423 | 1,324,409 | 18 |
| WP | 334 | 2 | 0 | 20,717 | 20,715 | 2 |
| BK | 335 | 1 | 0 | 1,708 | 1,709 | 1 |
| SV | 336 | 0 | 0 | 7,750 | 7,750 | 0 |
| HLD | 334 | 2 | 0 | 17,415 | 17,417 | 2 |
| CG | 336 | 0 | 0 | 684 | 684 | 0 |
| SHO | 336 | 0 | 0 | 1,659 | 1,659 | 0 |
| GIDP | 330 | 6 | 0 | 32,504 | 32,506 | 6 |
| GO | 256 | 80 | 0 | 326,847 | 344,633 | 18,162 |
| AO | 314 | 22 | 0 | 294,536 | 294,531 | 25 |
| NP | 297 | 39 | 0 | 4,581,727 | 4,582,812 | 1,159 |
| O | 323 | 13 | 0 | 886,875 | 886,863 | 16 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 202 · abierto 0 · **sin clasificar 0**.
- Filas solo en v3: esperado 0 · abierto 0 · **sin clasificar 0**. Filas solo en Gold: esperado 32 · abierto 0 · **sin clasificar 0**.

Tasas y métricas avanzadas (Gold − v3):

| metric | n | mean_diff | median_abs | p95_abs | max_abs | corr |
|---|---|---|---|---|---|---|
| ERA | 336 | 0.000 | 0.00 | 0.00 | 0.00 | 1 |
| WHIP | 336 | 0.000 | 0.00 | 0.00 | 0.01 | 1 |
| FIP | 336 | 0.013 | 0.01 | 0.03 | 0.03 | 1 |
| pFIP | 336 | 0.013 | 0.01 | 0.03 | 0.07 | 1 |
| ERA- | 336 | -0.238 | 0.00 | 1.00 | 1.00 | 1 |
| FIP- | 336 | -0.006 | 0.00 | 0.00 | 1.00 | 1 |
| RA9 | 20 | -0.001 | 0.00 | 0.01 | 0.01 | 1 |
| K% | 336 | 0.000 | 0.00 | 0.00 | 0.10 | 1 |
| BB% | 336 | 0.000 | 0.00 | 0.00 | 0.10 | 1 |

### 5.3 team_fielding: conteos por equipo-temporada

- Filas emparejadas: **336**. Solo en v3: **0**. Solo en Gold: **32**.
- Filas con al menos una diferencia: **147**. Lista completa: [`parity/team_fielding_counts.csv`](parity/team_fielding_counts.csv).

`different` = ambos con valor y distinto; `na_vs_value` = vacío en una fuente y con valor en la otra.

| stat | equal | different | na_vs_value | v3_total | gold_total | sum_abs_diff |
|---|---|---|---|---|---|---|
| GP | 334 | 2 | 0 | 34,098 | 34,100 | 2 |
| TC | 200 | 136 | 0 | 1,292,755 | 1,285,791 | 7,310 |
| PO | 208 | 128 | 0 | 893,593 | 887,040 | 6,803 |
| A | 253 | 83 | 0 | 369,734 | 369,481 | 357 |
| E | 285 | 51 | 0 | 29,428 | 29,270 | 168 |
| TE | 309 | 27 | 0 | 13,615 | 13,566 | 57 |
| DP | 336 | 0 | 0 | 38,935 | 38,935 | 0 |
| TP | 336 | 0 | 0 | 53 | 53 | 0 |
| PB | 325 | 11 | 0 | 2,825 | 2,814 | 11 |
| PK | 333 | 3 | 0 | 707 | 709 | 4 |
| CS | 335 | 1 | 0 | 12,011 | 12,010 | 1 |
| SB | 332 | 4 | 0 | 21,905 | 21,901 | 4 |
| CI | 336 | 0 | 0 | 215 | 215 | 0 |

**Clasificación con el catálogo** (`scripts/parity_known_issues.csv`):

- Celdas con diferencia: esperado 446 · abierto 0 · **sin clasificar 0**.
- Filas solo en v3: esperado 0 · abierto 0 · **sin clasificar 0**. Filas solo en Gold: esperado 32 · abierto 0 · **sin clasificar 0**.

Tasas y métricas avanzadas (Gold − v3):

| metric | n | mean_diff | median_abs | p95_abs | max_abs | corr |
|---|---|---|---|---|---|---|
| F% | 336 | 0.000 | 0 | 0.00 | 0.001 | 0.998 |
| RF/9 | 336 | 0.018 | 0 | 0.05 | 0.550 | 0.795 |

## 6. Otras tablas

### 6.1 Constantes (Guts), Gold − v3

| Season | wOBA | wOBAScale | wBB | wHBP | w1B | w2B | w3B | wHR | R/PA | cFIP | runSB | runCS | RpW |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 2005 | 0.037 | -0.076 | 0.007 | 0.003 | -0.015 | 0.163 | 0.012 | -0.113 | 0 | 0.005 | 0.003 | -0.037 | 0.000 |
| 2006 | 0.054 | -0.070 | -0.001 | -0.008 | -0.011 | 0.164 | -0.003 | -0.116 | 0 | 0.021 | 0.006 | -0.034 | 0.000 |
| 2007 | 0.063 | -0.093 | 0.006 | -0.004 | -0.017 | 0.195 | -0.007 | -0.134 | 0 | 0.031 | 0.017 | -0.037 | 0.000 |
| 2008 | 0.060 | -0.077 | 0.004 | -0.008 | -0.014 | 0.179 | -0.091 | -0.117 | 0 | 0.024 | -0.001 | -0.039 | 0.000 |
| 2009 | 0.063 | -0.087 | 0.009 | -0.002 | -0.013 | 0.160 | -0.074 | -0.128 | 0 | 0.019 | 0.001 | -0.031 | 0.001 |
| 2010 | 0.049 | -0.067 | -0.002 | -0.009 | -0.016 | 0.184 | -0.033 | -0.109 | 0 | 0.025 | 0.011 | -0.026 | 0.001 |
| 2011 | 0.049 | -0.066 | 0.009 | 0.002 | -0.012 | 0.143 | 0.059 | -0.099 | 0 | 0.018 | -0.008 | -0.034 | 0.000 |
| 2012 | 0.055 | -0.064 | 0.016 | 0.000 | -0.012 | 0.152 | 0.016 | -0.094 | 0 | 0.019 | 0.011 | -0.028 | 0.000 |
| 2013 | 0.051 | -0.074 | 0.011 | 0.002 | -0.010 | 0.138 | -0.009 | -0.105 | 0 | 0.032 | -0.002 | -0.039 | 0.000 |
| 2014 | 0.059 | -0.074 | 0.007 | -0.001 | -0.015 | 0.167 | 0.002 | -0.108 | 0 | 0.022 | 0.017 | -0.030 | 0.000 |
| 2015 | 0.064 | -0.072 | 0.007 | -0.005 | -0.011 | 0.155 | 0.017 | -0.110 | 0 | 0.016 | 0.009 | -0.032 | 0.005 |
| 2016 | 0.074 | -0.090 | 0.013 | -0.005 | -0.014 | 0.171 | -0.002 | -0.143 | 0 | 0.008 | 0.007 | -0.036 | 0.001 |
| 2017 | 0.060 | -0.084 | 0.007 | -0.005 | -0.014 | 0.178 | -0.010 | -0.127 | 0 | 0.008 | 0.016 | -0.033 | 0.000 |
| 2018.1 | 0.050 | -0.083 | 0.010 | 0.004 | -0.012 | 0.145 | -0.058 | -0.126 | 0 | 0.012 | 0.010 | -0.039 | 0.000 |
| 2018.2 | 0.055 | -0.074 | 0.001 | -0.009 | -0.014 | 0.171 | 0.052 | -0.113 | 0 | 0.035 | 0.012 | -0.034 | 0.024 |
| 2019 | 0.023 | -0.062 | 0.009 | -0.003 | -0.012 | 0.136 | 0.099 | -0.094 | 0 | 0.020 | 0.009 | -0.036 | 0.000 |
| 2021 | 0.043 | -0.067 | 0.000 | -0.008 | -0.013 | 0.152 | 0.008 | -0.104 | 0 | 0.002 | 0.003 | -0.034 | 0.001 |
| 2022 | 0.014 | -0.069 | 0.007 | 0.002 | -0.012 | 0.136 | -0.021 | -0.108 | 0 | 0.011 | 0.002 | -0.045 | 0.000 |
| 2023 | 0.055 | -0.080 | 0.007 | 0.002 | -0.015 | 0.153 | -0.050 | -0.126 | 0 | -0.001 | 0.003 | -0.036 | 0.000 |
| 2024 | 0.045 | -0.075 | 0.001 | -0.005 | -0.013 | 0.154 | -0.013 | -0.117 | 0 | -0.001 | 0.013 | -0.036 | 0.000 |
| 2025 | 0.023 | -0.063 | 0.001 | -0.004 | -0.013 | 0.147 | -0.023 | -0.103 | 0 | 0.013 | 0.009 | -0.035 | 0.000 |

### 6.2 Posiciones 2026 (Gold − v3)

Equipos emparejados por nombre corto: 20 de 20.

| Team | W | L | RS | RA | GP | Streak_v3 | Streak_gold | PyW | LuckW |
|---|---|---|---|---|---|---|---|---|---|
| Acereros | 0 | 0 | 0 | 0 | 0 | W1 | W1 | 0 | 0 |
| Algodoneros | 0 | 0 | 0 | 0 | 0 | W3 | W3 | 0 | 0 |
| Bravos | 0 | 0 | 0 | 0 | 0 | W3 | W3 | 0 | 0 |
| Caliente | 0 | 0 | 0 | 0 | 0 | L3 | L3 | 0 | 0 |
| Charros | 0 | 0 | 0 | 0 | 0 | W3 | W3 | 0 | 0 |
| Conspiradores | 0 | 0 | 0 | 0 | 0 | L4 | L4 | 0 | 0 |
| Diablos Rojos | 0 | 0 | 0 | 0 | 0 | W3 | W3 | 0 | 0 |
| Dorados | 0 | 0 | 0 | 0 | 0 | L6 | L6 | 0 | 0 |
| El Aguila | 0 | 0 | 0 | 0 | 0 | W1 | W1 | 0 | 0 |
| Guerreros | 0 | 0 | 0 | 0 | 0 | L1 | L1 | 0 | 0 |
| Leones | 0 | 0 | 0 | 0 | 0 | W1 | W1 | 0 | 0 |
| Olmecas | 0 | 0 | 0 | 0 | 0 | L1 | L1 | 0 | 0 |
| Pericos | 0 | 0 | 0 | 0 | 0 | L1 | L1 | 0 | 0 |
| Piratas | 0 | 0 | 0 | 0 | 0 | W1 | W1 | 0 | 0 |
| Rieleros | 0 | 0 | 0 | 0 | 0 | L1 | L1 | 0 | 0 |
| Saraperos | 0 | 0 | 0 | 0 | 0 | L4 | L4 | 0 | 0 |
| Sultanes | 0 | 0 | 0 | 0 | 0 | L1 | L1 | 0 | 0 |
| Tecos | 0 | 0 | 0 | 0 | 0 | W1 | W1 | 0 | 0 |
| Tigres | 0 | 0 | 0 | 0 | 0 | L12 | L12 | 0 | 0 |
| Toros | 0 | 0 | 0 | 0 | 0 | W3 | W3 | 0 | 0 |

### 6.3 Asistencia 2026

| Team | total_v3 | total_gold | openings_v3 | gold_home_games | gold_games_with_att | high_v3 | high_gold | away_avg_v3 | away_avg_gold |
|---|---|---|---|---|---|---|---|---|---|
| Acereros del Norte | 171,168 | 171,168 | 43 | 45 | 42 | 8,500 | 8,500 | 5,518 | 5,518 |
| Algodoneros Union Laguna | 219,006 | 219,006 | 45 | 48 | 45 | 7,567 | 7,567 | 4,614 | 4,614 |
| Bravos de Leon | 170,720 | 170,720 | 48 | 48 | 47 | 6,500 | 6,500 | 4,820 | 4,820 |
| Caliente de Durango | 87,079 | 87,079 | 42 | 45 | 41 | 5,830 | 5,830 | 5,443 | 5,443 |
| Charros de Jalisco | 261,802 | 261,802 | 45 | 48 | 44 | 13,587 | 13,587 | 4,433 | 4,536 |
| Conspiradores de Queretaro | 142,251 | 142,249 | 41 | 45 | 41 | 5,842 | 5,842 | 5,221 | 5,342 |
| Diablos Rojos del Mexico | 542,238 | 542,238 | 43 | 45 | 43 | 20,018 | 20,018 | 6,296 | 6,296 |
| Dorados de Chihuahua | 72,466 | 72,466 | 45 | 45 | 45 | 7,263 | 7,263 | 3,985 | 3,985 |
| El Aguila de Veracruz | 94,181 | 94,181 | 43 | 45 | 43 | 5,894 | 5,894 | 4,726 | 4,831 |
| Guerreros de Oaxaca | 124,031 | 124,031 | 43 | 45 | 40 | 9,500 | 9,500 | 5,906 | 6,040 |
| Leones de Yucatan | 407,771 | 407,771 | 44 | 47 | 45 | 14,486 | 14,486 | 3,337 | 3,337 |
| Olmecas de Tabasco | 136,486 | 136,485 | 46 | 47 | 46 | 8,597 | 8,597 | 4,228 | 4,562 |
| Pericos de Puebla | 206,878 | 206,878 | 44 | 48 | 44 | 9,734 | 9,734 | 4,404 | 4,511 |
| Piratas de Campeche | 115,808 | 115,808 | 46 | 48 | 45 | 7,012 | 7,012 | 5,204 | 5,204 |
| Rieleros de Aguascalientes | 117,048 | 117,048 | 44 | 45 | 40 | 5,478 | 5,478 | 4,492 | 4,492 |
| Saraperos de Saltillo | 146,716 | 146,716 | 45 | 48 | 45 | 10,584 | 10,584 | 4,254 | 4,254 |
| Sultanes de Monterrey | 489,581 | 489,580 | 46 | 48 | 46 | 22,078 | 22,078 | 5,976 | 5,976 |
| Tecos de los Dos Laredos | 134,949 | 134,949 | 42 | 45 | 41 | 5,266 | 5,266 | 3,761 | 4,017 |
| Tigres de Quintana Roo | 267,663 | 267,663 | 43 | 45 | 43 | 10,285 | 10,285 | 5,178 | 5,293 |
| Toros de Tijuana | 349,076 | 349,076 | 44 | 45 | 44 | 17,280 | 17,280 | 4,442 | 4,442 |

### 6.4 Ritmo de juego 2026 (liga)

v3: Time/9inGame = 03:05:24, Time/Pitch = 00:00:37, Runs/9in = 11.2. Gold: duración promedio = 185.1 min, s/pitcheo = 37.6, carreras/juego = 10.83. Definiciones distintas (D5): v3 normaliza a 9 innings, Gold es por juego.

### 6.5 Park factors (temporadas en común)

Pares equipo-temporada: 110. Iguales: 74. Diferencia absoluta mediana: 0, máxima: 51. Lista: [`parity/park_factors.csv`](parity/park_factors.csv).

### 6.6 Game logs 2026

Filas v3: 939 (925 game_id únicos; **14** juegos repetidos en v3 con otra fecha). Juegos Gold: 925. Emparejados por game_id: 925. Solo en v3: 0. Solo en Gold: 0. Marcador distinto: 0. Asistencia distinta (ambas con dato): 0. Fecha distinta: 14.

Juegos repetidos en v3 (Gold tiene uno por game_id):

| game_id | Date | Away | Home | Score Away | Score Home |
|---|---|---|---|---|---|
| 845,938 | 2026-06-12 | Diablos Rojos del Mexico (31-18) | Charros de Jalisco (28-21) | 7 | 4 |
| 845,938 | 2026-06-13 | Diablos Rojos del Mexico (31-18) | Charros de Jalisco (28-21) | 7 | 4 |
| 845,978 | 2026-07-02 | Piratas de Campeche (30-31) | Conspiradores de Queretaro (29-34) | 12 | 6 |
| 845,978 | 2026-08-02 | Piratas de Campeche (30-31) | Conspiradores de Queretaro (29-34) | 12 | 6 |
| 846,108 | 2026-07-02 | Charros de Jalisco (34-29) | Caliente de Durango (33-29) | 6 | 3 |
| 846,108 | 2026-08-01 | Charros de Jalisco (34-29) | Caliente de Durango (33-29) | 6 | 3 |
| 846,112 | 2026-06-19 | Conspiradores de Queretaro (27-28) | Caliente de Durango (28-26) | 7 | 11 |
| 846,112 | 2026-06-20 | Conspiradores de Queretaro (27-28) | Caliente de Durango (28-26) | 7 | 11 |
| 846,129 | 2026-05-12 | Acereros del Norte (12-10) | Caliente de Durango (10-12) | 12 | 0 |
| 846,129 | 2026-05-13 | Acereros del Norte (12-10) | Caliente de Durango (10-12) | 12 | 0 |
| 846,172 | 2026-06-06 | El Aguila de Veracruz (19-25) | Guerreros de Oaxaca (25-19) | 7 | 1 |
| 846,172 | 2026-06-07 | El Aguila de Veracruz (19-25) | Guerreros de Oaxaca (25-19) | 7 | 1 |
| 846,399 | 2026-06-19 | El Aguila de Veracruz (24-31) | Tecos de los Dos Laredos (22-33) | 2 | 1 |
| 846,399 | 2026-06-20 | El Aguila de Veracruz (24-31) | Tecos de los Dos Laredos (22-33) | 2 | 1 |
| 846,418 | 2026-07-31 | Guerreros de Oaxaca (46-42) | Diablos Rojos del Mexico (60-28) | 5 | 15 |
| 846,418 | 2026-08-01 | Guerreros de Oaxaca (46-42) | Diablos Rojos del Mexico (60-28) | 5 | 15 |
| 846,421 | 2026-07-28 | Leones de Yucatan (29-54) | Diablos Rojos del Mexico (58-28) | 2 | 14 |
| 846,421 | 2026-07-29 | Leones de Yucatan (29-54) | Diablos Rojos del Mexico (58-28) | 2 | 14 |
| 846,445 | 2026-06-06 | Olmecas de Tabasco (26-18) | Diablos Rojos del Mexico (28-16) | 0 | 4 |
| 846,445 | 2026-06-07 | Olmecas de Tabasco (26-18) | Diablos Rojos del Mexico (28-16) | 0 | 4 |
| 846,534 | 2026-06-04 | El Aguila de Veracruz (18-24) | Piratas de Campeche (16-24) | 5 | 6 |
| 846,534 | 2026-07-21 | El Aguila de Veracruz (18-24) | Piratas de Campeche (16-24) | 5 | 6 |
| 846,633 | 2026-06-04 | Sultanes de Monterrey (25-17) | Saraperos de Saltillo (14-26) | 5 | 17 |
| 846,633 | 2026-07-21 | Sultanes de Monterrey (25-17) | Saraperos de Saltillo (14-26) | 5 | 17 |
| 846,808 | 2026-07-08 | Pericos de Puebla (36-30) | Bravos de Leon (36-32) | 7 | 1 |
| 846,808 | 2026-07-09 | Pericos de Puebla (36-30) | Bravos de Leon (36-32) | 7 | 1 |
| 846,814 | 2026-06-30 | Olmecas de Tabasco (37-24) | Bravos de Leon (33-28) | 4 | 14 |
| 846,814 | 2026-07-01 | Olmecas de Tabasco (37-24) | Bravos de Leon (33-28) | 4 | 14 |

## 7. Anomalías de Gold detectadas

- Filas de `player_pitching` cuyo `PlayerId` es un `team_id` (decisiones acreditadas a un equipo): **0**; en `player_hitting`: **0**. Lista: [`parity/anomaly_team_id_rows.csv`](parity/anomaly_team_id_rows.csv).
  Esas filas suman W = 0, L = 0, SV = 0. Con ellas, W total de Gold = 17914 (v3: 17916); sin ellas, 17914.
- Filas con `Name` numérico (sin nombre en `dim_player`): pitcheo **1**, bateo **1**.
- Filas de pitcheo con `GP = 0`: **4**.
- Consistencia interna de bateo (`team_hitting` − suma de `player_hitting` por temporada): **difieren AO**. Lista: [`parity/internal_team_vs_players.csv`](parity/internal_team_vs_players.csv).

| season | ΔAO |
|---|---|
| 2005 | 45 |
| 2006 | 80 |
| 2007 | 70 |
| 2008 | 87 |
| 2009 | 75 |
| 2010 | 85 |
| 2011 | 46 |
| 2012 | 92 |
| 2013 | 77 |
| 2014 | 81 |
| 2015 | 75 |
| 2016 | 29 |
| 2017 | 52 |
| 2018.1 | 45 |
| 2018.2 | 53 |
| 2019 | 60 |
| 2021 | 47 |
| 2022 | 99 |
| 2023 | 77 |
| 2024 | 82 |
| 2025 | 84 |
| 2026 | 75 |


  Clasificación (temporada × estadística): esperado 0 · abierto 22 (W1 / Y3b) · **sin clasificar 0**.

