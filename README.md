# PeloDatero Stats

Aplicación Shiny (R) para explorar las estadísticas de la Liga Mexicana de
Béisbol (LMB, desde 2005) y de la Liga Mexicana del Pacífico (LMP, temporada
regular desde 2010-11): jugadores, equipos, posiciones, game logs, ritmo de
juego, asistencia, guts y park factors, reportes y un asistente conversacional.

Lee la capa **Gold** del ETL v4: un archivo DuckDB por liga
(`data/lmb_gold.duckdb` y `data/lmp_gold.duckdb`), que se abren **solo en modo
lectura**. La app no modifica los datos.

Publicada en Posit Cloud (desde este repositorio) y en <https://axelmora.shinyapps.io/lmb_stats/>
(shinyapps.io se va a descontinuar).

## Qué incluye

| Pestaña | Contenido |
|---|---|
| Jugadores | Estadísticas de bateo, pitcheo y fildeo con vistas Básicas / Avanzadas / Valor; líderes por categoría; perfil de cada jugador (bio, percentiles contra la liga, tendencia en la temporada, línea por temporada) |
| Equipos | Estadísticas (vistas Básicas / Avanzadas / Ranking), rosters, jugadores utilizados y transacciones |
| Comparar | De 2 a 4 jugadores, por temporada o carrera; equipos según bateo y pitcheo |
| Posiciones | Zonas, liga, cabeza a cabeza y evolución |
| Game Logs | Resultados juego por juego |
| Más | Ritmo de juego, asistencia, guts y park factors, reportes en PDF |
| Asistente | Preguntas en lenguaje natural (requiere `OPENAI_API_KEY`) |

En todas las tablas hay filtros de temporada, equipo, posición y mínimo de
muestra, que se comparten entre páginas. También hay búsqueda de jugador sin
importar acentos, descarga en CSV de la vista filtrada y definiciones al pasar
el cursor sobre los encabezados. La dirección del navegador guarda la pestaña
y los filtros, así que se puede compartir un enlace a una vista concreta.

### Dos ligas

El selector LMB / LMP de la barra superior recarga la app con la otra liga
(`?liga=lmp`). Cada sesión lee un solo snapshot y nunca mezcla las dos ligas.
En la LMP cambian algunas cosas (ver `docs/lmp_para_app.md`):

- Las temporadas se muestran como `2025-26`; por dentro la llave sigue siendo `2025`.
- No hay zonas: Posiciones muestra la tabla de la liga, y cabeza a cabeza y
  evolución cubren a toda la liga.
- No hay rosters ni transacciones (esos archivos de v3 son solo de la LMB).
- Los park factors no están medidos (todos valen 100), así que no se muestran.
- Solo hay temporada regular; no hay standings por vueltas con puntos.

## Requisitos

- R 4.4 (probado con 4.4.1).
- Paquetes: se instalan con renv desde `renv.lock` (incluye `duckdb` 1.5.0).
- `data/lmb_gold.duckdb` y `data/lmp_gold.duckdb`: los snapshots Gold. Están
  en git (unos 70 y 30 MB), así que un clon del repositorio ya los trae. Si
  falta el de la LMP, la app arranca solo con la LMB.
- Para la pestaña Asistente: `OPENAI_API_KEY` en `.Renviron`. Opcionales:
  `LMB_CHAT_MODEL` (por defecto `gpt-4o-mini`) y `LMB_CHAT_MAX_QUESTIONS`
  (preguntas por sesión, por defecto 40).
- Para descargar reportes en PDF: Quarto instalado en el sistema.

## Cómo correrla

Desde la raíz del proyecto (las rutas de datos son relativas):

```r
renv::restore()        # la primera vez; .Rprofile activa renv
shiny::runApp()
```

Si un snapshot está en otra ruta, ejecuta
`Sys.setenv(LMB_GOLD_PATH = "/ruta/lmb_gold.duckdb")` (o `LMP_GOLD_PATH` para
la LMP) antes de `runApp()`.

Al arrancar, la app revisa que cada archivo exista y que tenga las tablas y
columnas que usa (`validate_gold()` en `R/data_access.R`). Si falta algo en
la LMB, muestra una pantalla con la lista de problemas en lugar de la app; si
falta algo en la LMP, arranca sin el selector de liga y lo anota en el log.

## Datos

| Origen | Uso |
|---|---|
| `data/lmb_gold.duckdb` | Todo lo estadístico de la LMB: jugadores, equipos, posiciones, game logs, ritmo, asistencia, guts y park factors |
| `data/lmp_gold.duckdb` | Lo mismo para la LMP (mismo esquema) |
| `data/cache/rosters.rds`, `trans.rds` | Rosters y transacciones de la LMB (todavía de v3, decisiones D7 y D8) |
| `data/static/team_logos.csv`, `www/img/logos_lmb/`, `www/img/logos_lmp/` | Logos de los equipos y de cada liga (`team_id` → imagen) |
| `data/cache/team_colors_nte.rds`, `team_colors_sur.rds` | Colores de los equipos de la LMB |
| `www/img/logo_pelodatero.png` | Logo original de PeloDatero; de él salen `pelodatero_mark.png` (barra) y `favicon.png` |
| `data/static/venue_capacity.csv` | Capacidad de cada estadio (decisión D9b); casi no tiene estadios de la LMP |

Los demás archivos de `data/cache/` ya no los lee la app. Están enlistados en
`docs/unused_data_files.md` y no se borraron.

El pie de cada página muestra la fecha de los datos, la versión del modelo y
cuándo se calculó el snapshot.

## Reemplazar el snapshot

1. Detén la app.
2. Copia el nuevo archivo sobre `data/lmb_gold.duckdb` o `data/lmp_gold.duckdb`
   (o apunta `LMB_GOLD_PATH` / `LMP_GOLD_PATH` a él). Cada liga se reemplaza por separado.
3. Vuelve a arrancar la app.
4. Para publicarlo: corre `rsconnect::writeManifest(appPrimaryDoc = "app.R")`
   (el manifest guarda una suma de verificación del archivo), haz commit del
   snapshot y de `manifest.json`, y haz push.

**Hay que reiniciar** por dos razones: cada proceso de R abre una sola
conexión al archivo y la mantiene abierta, y la fecha y versión del snapshot
se leen una sola vez. Después del reinicio, la caché de las tablas se renueva
sola, porque su clave incluye la versión del modelo y la hora de cálculo.

Si al nuevo snapshot le falta alguna tabla o columna que la app necesita, se
verá la pantalla de error con el detalle. En los servidores, reemplazar el
snapshot significa publicar de nuevo (ver abajo).

**Tamaño en git.** Cada snapshot que se sube agrega su tamaño completo al
historial del repositorio, porque git no guarda diferencias útiles de un
archivo binario. GitHub avisa con archivos de más de 50 MB y **rechaza los
de más de 100 MB**: si el snapshot llega a ese tamaño, habrá que pasarlo a
Git LFS o alojarlo fuera del repositorio.

## Estructura

```
app.R                    Punto de entrada: carga paquetes, helpers y módulos; arma UI y server
R/data_access.R          Única capa que lee datos (SQL con parámetros sobre Gold)
R/helpers/               Tema y paleta, formato de números, tablas (lmb_table),
                         vistas de columnas y CSV, glosario, búsqueda, URL compartible
R/modules/               Un módulo por pestaña o sub-pestaña
R/templates/             Plantilla Quarto de los reportes en PDF
www/lmb.css              Estilos (usa las variables de la paleta)
tests/testthat/          Pruebas de la capa de datos, las tablas y los módulos
scripts/                 benchmark.R (tiempos) y parity_v3_vs_gold.R (comparación v3 vs Gold)
docs/                    Plan de migración, reporte de paridad, rendimiento, datos sin uso
```

No es un paquete de R aunque tenga `DESCRIPTION`: `app.R` carga todo con `source()`.

## Pruebas y mediciones

```r
testthat::test_dir("tests/testthat")   # 236 verificaciones
```

```sh
Rscript scripts/benchmark.R            # arranque, memoria y tiempo de las consultas
Rscript scripts/parity_v3_vs_gold.R    # compara los .rds de v3 con Gold
```

La última medición está en `docs/benchmark.md`: arranque de 1.05 s y 6.3 MB
de datos en memoria (antes 24.8 MB). Todas las consultas tardan menos de 25 ms.

## Despliegue

**Posit Cloud** publica desde este repositorio de GitHub. Usa `manifest.json`
para saber qué paquetes instalar, así que regenéralo y súbelo después de
cambiar paquetes o el snapshot:

```r
rsconnect::writeManifest(appPrimaryDoc = "app.R")
```

**shinyapps.io** (mientras siga disponible) se publica desde esta carpeta:

```r
rsconnect::deployApp(appName = "lmb_stats", appPrimaryDoc = "app.R")
```

- **Tamaño**: el snapshot pesa 64.5 MB. El paquete completo que se sube a
  shinyapps.io pesa unos 70 MB en 135 archivos.
- **`.rscignore`** deja fuera del despliegue a shinyapps.io lo que la app no usa: `docs/`,
  `scripts/`, `tests/`, la carpeta `cache/` de la raíz, `.RData`, los CSV
  sueltos de la raíz y **`.secrets`** (credenciales del ETL de Google Sheets).
  Revisa la lista con `rsconnect::listDeploymentFiles(".")` antes de desplegar.
- **`OPENAI_API_KEY`**: a shinyapps.io llega porque `.Renviron` se sube con la
  app. `.Renviron` no está en git, así que en Posit Cloud hay que definir la
  variable en la configuración del contenido; sin ella, la pestaña Asistente
  muestra un aviso y no responde.
- **Versión de DuckDB**: la app usa el paquete `duckdb` 1.5.0 (fijado en
  `renv.lock`). El snapshot actual usa el formato de almacenamiento `v1.0.0+`,
  que esa versión lee. Una versión nueva de DuckDB lee archivos viejos, pero
  no al revés: si el ETL empieza a escribir con un formato más nuevo, habrá
  que actualizar `duckdb` en `renv.lock` y volver a desplegar. Para revisar
  el formato, ejecuta `SELECT tags FROM duckdb_databases()` sobre el archivo.
- **Memoria**: los datos ocupan poco en R (6.3 MB), pero DuckDB usa memoria
  adicional mientras resuelve cada consulta.

## Documentación

- `PROGRESO.md`: cada fase y paso de la migración, con sus commits y archivos.
- `docs/migration_plan.md`: plan y decisiones D1–D12.
- `docs/parity_report.md`: diferencias entre v3 y Gold.
- `docs/benchmark.md` y `docs/unused_data_files.md`.
- `CAMBIOS.md`: migración anterior de bs4Dash a bslib.

## ETL

`daily_etl.R` es el ETL de v3 (baseballr → Google Sheets → `.rds`). La app ya
no depende de él. Sus datos vienen del ETL v4 (`lmb_etl_v4`), que no está en
este repositorio y produce `lmb_gold.duckdb`.
