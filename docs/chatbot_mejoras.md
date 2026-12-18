# Mejoras al asistente (chatbot)

Plan de mejoras de la pestaña Asistente (`R/modules/mod_chatbot.R`) y su
avance. Al terminar un punto, márcalo, anota la fecha, el commit y los
archivos, y deja las pruebas en verde.

Estado: ✅ hecho · 🟡 en curso · ⬜ pendiente · ⏸️ descartado o pospuesto

## Resumen

| # | Bloque | Estado |
|---|--------|--------|
| 0 | Diagnóstico y errores de OpenAI | ✅ |
| 1 | Exactitud de las respuestas | ✅ |
| 2 | Arquitectura (tool calling, ellmer/shinychat, async, memoria) | ⬜ |
| 3 | RAG | 🟡 (RAG ligero hecho; embeddings pospuestos) |
| 4 | Seguridad y costo | 🟡 (escape de HTML hecho) |
| 5 | Experiencia de uso | ⬜ |
| 6 | Mantenimiento y pruebas | 🟡 (pruebas del asistente hechas) |

---

## 0. Diagnóstico y errores de OpenAI ✅ (2026-12-18)

El asistente no respondía: la cuenta de OpenAI se quedó sin créditos
(`429 insufficient_quota / credit_balance_exhausted`). El mensaje
"Archivo RAG no encontrado" es informativo; ese archivo es opcional.

- ✅ `openai_chat()` lee el cuerpo del error: reintenta solo ante un límite de
  velocidad real (3 intentos, respeta `Retry-After`) y falla de inmediato si
  no hay créditos o la clave es inválida.
- ✅ Mensajes claros en español (`openai_error_message()`).
- ✅ El error ya no tumba la sesión: el observer lo muestra como burbuja.
- ✅ El aviso de RAG ausente se imprime una vez por proceso, no en cada pregunta.

## 1. Exactitud de las respuestas ✅ (2026-12-18)

- ✅ **Respuesta en dos pasos.** Antes, el modelo escribía el texto (con
  cifras) y el código en la misma llamada, sin ver el resultado, así que el
  texto podía contradecir la tabla. Ahora:
  1. *Plan*: el modelo devuelve solo un bloque ```` ```r ```` (preguntas de
     datos) o una respuesta directa (preguntas conceptuales).
  2. *Ejecución* en el sandbox. Si falla, el modelo recibe el error y tiene
     un intento para corregir el código.
  3. *Redacción*: una segunda llamada recibe la pregunta, el código y el
     resultado (máx. 25 filas) y redacta usando solo esos datos.
- ✅ **Catálogo de equipos desde Gold** (`get_team_catalog()` en
  `R/data_access.R`, sobre `gold.dim_team`). Sustituye la lista de alias
  escrita a mano, que no coincidía con Gold (p. ej. `AGU` vs `AGS`). Las
  abreviaturas se repiten entre franquicias (TIJ, LAR, VER), así que el
  modelo filtra por `team_id`. El catálogo también está en el sandbox como
  la tabla `teams`.
- ✅ **Convenciones de Gold en el prompt** (`CHAT_DATA_RULES`): temporadas
  como texto, 2018.1/2018.2, sin 2020; una fila por jugador-equipo-temporada
  (D1) y recálculo de tasas desde sus componentes; `Outs` para innings;
  `Qualified == "YES"` para líderes en tasas; `Team` abreviado en tablas de
  jugadores y nombre completo en `team_*`.
- ✅ **Temporada más reciente dinámica** (`chat_latest_season()`), en lugar de
  "al menos hasta 2025" fijo.
- ✅ **`sanitize_code()` ya no rompe pipes de varias líneas.** El sandbox
  permite asignaciones (es desechable), así que ya no se borran líneas con
  `<-`; solo se quitan `library()`/`require()`.
- ✅ Sandbox ampliado: `&`, `|`, `!`, `(`, `{`, `%in%`, `<-`, `$`, `[`,
  `n()`, `count`, `n_distinct`, `between`, `case_when`, `paste`, etc. El
  aislamiento real sigue siendo el entorno padre vacío.

## 2. Arquitectura ⬜

- ⬜ *Tool calling* con herramientas acotadas sobre funciones `get_*()`
  (`get_leaders`, `get_player_stats`, `get_standings`…) en lugar de ejecutar
  código generado.
- ⬜ Migrar a `ellmer` + `shinychat` (tool calling, streaming, historial,
  cambio de proveedor/modelo).
- ⬜ Llamadas asíncronas con `ExtendedTask` + `bslib::input_task_button`
  para no bloquear el proceso de R a otros usuarios.
- ⬜ Memoria de conversación (preguntas de seguimiento: "¿y en 2023?").

## 3. RAG 🟡

- ✅ **RAG ligero (2026-12-18).** El glosario de la app
  (`R/helpers/glossary.R`), el catálogo de equipos y las convenciones de
  datos van directo en el prompt (~3,200 tokens). Sin embeddings ni archivos
  extra; las preguntas conceptuales ("¿qué es wOBA?") se responden sin
  ejecutar código.
- ⏸️ **RAG con embeddings.** Solo vale la pena si el corpus crece más allá de
  lo que cabe en el prompt (campeones, récords, notas por temporada,
  biografías). Si se hace:
  - `scripts/build_rag.R` (fuera del bundle) que arme el corpus desde el
    repo y Gold y guarde `data/rag_embeddings.rds` con `corpus`,
    `embeddings`, `model` y fecha del snapshot.
  - Validar al cargar que el modelo de embeddings coincida con el de las
    consultas (hoy `openai_embed()` usa `text-embedding-3-large` fijo);
    `text-embedding-3-small` basta.
  - Umbral de similitud mínima en lugar de siempre los 5 primeros.
  - Regenerarlo con cada snapshot de Gold.
  - Alternativa: DuckDB aparte con `array_cosine_similarity` (Gold es solo
    lectura y no se toca el ETL).

## 4. Seguridad y costo 🟡

- ✅ **Escape de HTML (2026-12-18).** Los mensajes del usuario y las tablas
  se escapan. El texto del modelo se escapa y luego se convierte con
  `commonmark` (`chat_markdown_html()`): negritas, listas y código sí; ninguna
  etiqueta HTML cruda, y los enlaces que no son http(s) se anulan.
- ⬜ Límite de tiempo (`setTimeLimit`) y de memoria al ejecutar código.
- ⬜ Límite de preguntas por sesión y `max_tokens` en las peticiones.
- ⬜ Modelo configurable por variable de entorno.
- ⬜ Caché de preguntas idénticas por `snapshot_key()`.
- ⬜ Esquema reducido (hoy `hitting` manda ~90 columnas).

## 5. Experiencia de uso ⬜

- ⬜ Tablas con `lmb_table()` en vez de texto en `<pre>`.
- ⬜ Indicador de "pensando…", envío con Enter y botón para limpiar.
- ⬜ Nombres de jugadores enlazados a su perfil.
- 🟡 Sugerencias: "Mejores pitchers 2023" se renombró a "Más ponches 2023",
  que es lo que pregunta.
- ⬜ Aviso en la pestaña si falta `OPENAI_API_KEY`.

## 6. Mantenimiento y pruebas 🟡

- ✅ `tests/testthat/test-chatbot.R` (2026-12-18): prompt, catálogo real,
  sandbox, extracción de código, flujo de dos pasos con reintento, preguntas
  conceptuales, render seguro y mensajes de error. `openai_chat()` se
  simula; las pruebas nunca llaman a OpenAI.
- ✅ Quitados `team_aliases`/`normalize_team` y la dependencia de `glue`;
  `commonmark` añadido a `DESCRIPTION` (ya venía con shiny, `renv.lock` no
  cambia).
- ⬜ Quitar los `library()` del módulo y unificar logs con `message()`.

## Registro

**2026-12-18. Bloques 0, 1, 3 (RAG ligero), 4 (HTML) y 6 (pruebas)** (sin commit)
- `R/modules/mod_chatbot.R`, `R/data_access.R` (`get_team_catalog()`, tabla
  `teams` en `get_chatbot_datasets()`), `www/lmb.css` (burbujas markdown),
  `DESCRIPTION`, `tests/testthat/test-chatbot.R` (nuevo),
  `tests/testthat/test-modules.R`, `CLAUDE.md`, este documento.
- Hallazgo en Gold: Saraperos de Saltillo usa `SLW` en 2026 y `SLT` antes
  (mismo `team_id` 502). No afecta al asistente porque filtra por `team_id`.
