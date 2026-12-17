# Rendimiento: v3 (.rds) frente a Gold (DuckDB)

Medido el 17/12/2026 con `Rscript scripts/benchmark.R` (dos corridas; se muestra la primera).
Equipo: macOS, R 4.4.1, duckdb 1.5.0, DBI 1.4.0. Snapshot Gold de 64.5 MB, datos al 06/08/2026.

## Arranque y memoria

| | v3 (línea base, Fase 0) | Gold | Cambio |
|---|---|---|---|
| `source("app.R")` | 1.07 s | 1.06 s (1.12 s en la 2.ª corrida) | igual |
| Datos en memoria de R tras arrancar | 24.8 MB | 6.3 MB | −75 % |

El arranque lo domina la carga de paquetes, no los datos. La cifra de memoria
cuenta solo los objetos de datos de R; DuckDB usa además su propia memoria
dentro del proceso mientras resuelve consultas.

## Consultas principales (ms)

"Frío" es la primera llamada tras conectar; "caliente" es la mediana de 5 llamadas más.

| Consulta | Filas | Frío | Caliente |
|---|---:|---:|---:|
| Jugadores: bateo, temporada actual | 551 | 6.2 | 2.8 |
| Jugadores: bateo, todas las temporadas | 8,888 | 9.1 | 10.2 |
| Jugadores: pitcheo, mínimo 30 IP | 213 | 3.6 | 2.9 |
| Jugadores: fildeo, temporada actual | 1,722 | 2.9 | 2.3 |
| Equipos: bateo, temporada actual | 20 | 2.2 | 1.9 |
| Líderes: 10 categorías de bateo | 10 tablas | 20.7 | 13.9 |
| Perfil: percentiles | 10 | 14.5 | 2.5 |
| Perfil: tendencia | 94 | 1.5 | 0.7 |
| Perfil: índice de búsqueda | 4,783 | 3.1 | 2.6 |
| Comparar: carrera de un bateador | 1 | 3.0 | 2.7 |
| Posiciones: por zona | 20 | 12.2 | 4.5 |
| Posiciones: evolución | 1,090 | 1.8 | 1.2 |
| Game logs: temporada actual | 925 | 6.2 | 7.8 |
| Asistencia | 20 | 2.5 | 2.0 |
| Guts | 22 | 0.5 | 0.4 |
| Park factors | 20 | 11.5 | 3.8 |
| Jugadores utilizados | 1,174 | 2.9 | 2.8 |

En v3 no había consultas: cada pestaña filtraba data frames en memoria, así que
no hay una cifra equivalente por consulta. Todas las consultas de Gold quedan
por debajo de 25 ms; además, las tablas de jugadores, equipos y líderes guardan
su resultado en caché (`bindCache`) por combinación de filtros.
