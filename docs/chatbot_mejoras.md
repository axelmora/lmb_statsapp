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
| 2 | Arquitectura (tool calling, ellmer/shinychat, async, memoria) | ✅ |
| 3 | RAG | ✅ RAG ligero · ⏸️ embeddings |
| 4 | Seguridad y costo | ✅ (caché y esquema reducido descartados) |
| 5 | Experiencia de uso | 🟡 (falta enlazar jugadores a su perfil) |
| 6 | Mantenimiento y pruebas | ✅ |
| 7 | Evaluación con OpenAI real | ✅ |
| 8 | Glosario del ETL | ✅ |

Calidad verificada con OpenAI real (`gpt-4o-mini`) el 2026-12-19 con
`scripts/eval_chatbot.R`: 12/20 correctas antes del bloque 7, 20/20 después;
con el glosario del ETL (bloque 8) la batería sube a 23 preguntas.

---

## Cómo funciona hoy

- `chatbotUI()` usa `shinychat::chat_ui()`: streaming, envío con Enter,
  indicador de "pensando", sugerencias clicables en el saludo y HTML
  sanitizado en el navegador (rehype-sanitize). Sin adjuntos.
- `chatbotServer()` crea un cliente `ellmer::chat_openai()` por sesión en la
  primera pregunta (guarda la conversación) y responde con un
  `ExtendedTask`, así una respuesta no bloquea a otros usuarios del proceso.
  No usa `shinychat::chat_server()` porque activa adjuntos y muestra los
  errores en inglés.
- Herramientas (`chat_tools()`):
  - `lideres`: `get_leaders()`, la misma lógica de la página Líderes.
  - `buscar_jugador`: `get_profile_index()` + `filter_by_name()` (sin acentos).
  - `carrera_jugador`: `get_hitter_career()` / `get_pitcher_career()`.
  - `standings`: `get_standings()`.
  - `consultar_datos`: código dplyr en el sandbox, para todo lo demás.
  Cada resultado se muestra como tarjeta plegable con la tabla.
- Prompt de sistema (`chat_system_prompt()`): reglas de uso de herramientas,
  convenciones de Gold, esquema, catálogo de equipos y glosario.
- Variables de entorno: `OPENAI_API_KEY` (obligatoria), `LMB_CHAT_MODEL`
  (por defecto `gpt-4o-mini`), `LMB_CHAT_MAX_QUESTIONS` (por defecto 40).

## 0. Diagnóstico y errores de OpenAI ✅ (2026-12-18, `6ddda10`)

El asistente no respondía: la cuenta de OpenAI se quedó sin créditos
(`429 insufficient_quota / credit_balance_exhausted`). El mensaje
"Archivo RAG no encontrado" era informativo.

- ✅ Mensajes claros en español (`chat_error_message()`): sin créditos, clave
  inválida, límite de velocidad y genérico.
- ✅ El error no tumba la sesión: `chat_safe_stream()` termina la respuesta
  con el mensaje, tanto si falla antes de empezar como a medio stream.

## 1. Exactitud de las respuestas ✅ (2026-12-18, `6ddda10`)

- ✅ Las cifras salen de herramientas y el modelo redacta después de ver el
  resultado (primero en dos pasos manuales; desde el bloque 2, con tool
  calling).
- ✅ Catálogo de equipos desde Gold (`get_team_catalog()`), en lugar de alias
  escritos a mano que no coincidían con Gold. Las abreviaturas se repiten
  entre franquicias (TIJ, LAR, VER): el modelo filtra por `team_id`.
- ✅ Convenciones de Gold en el prompt (`CHAT_DATA_RULES`): temporadas como
  texto, 2018.1/2018.2, sin 2020; una fila por jugador-equipo-temporada (D1)
  y tasas recalculadas; `Outs` para innings; `Qualified` para líderes en
  tasas; `Team` abreviado en jugadores y nombre completo en `team_*`.
- ✅ Temporada más reciente dinámica (`chat_latest_season()`).
- ✅ El sandbox admite asignaciones y operadores comunes; el código de varias
  líneas ya no se rompe.

## 2. Arquitectura ✅ (2026-12-18)

- ✅ Migración a `ellmer` + `shinychat` (paquetes nuevos en `renv.lock`:
  ellmer 0.5.2, shinychat 0.5.1, coro, otel; suben bslib 0.9 → 0.12, httr2,
  promises y rlang). Se revisaron Inicio, Jugadores, Equipos, Posiciones y
  Asistente en el navegador con el bslib nuevo.
- ✅ Tool calling con herramientas acotadas sobre funciones `get_*()`;
  `consultar_datos` queda para preguntas que no cubren.
- ✅ Streaming y llamadas asíncronas (`ExtendedTask` + `stream_async()`).
- ✅ Memoria de conversación: preguntas de seguimiento ("¿y en 2023?").
  `chat_trim_turns()` conserva los últimos 30 turnos y solo corta en una
  pregunta del usuario, nunca entre una llamada a herramienta y su resultado.
- ✅ Botón "Nueva conversación": borra la memoria y vuelve al saludo.

## 3. RAG ✅ / ⏸️

- ✅ **RAG ligero (2026-12-18).** Glosario, catálogo de equipos y
  convenciones directo en el prompt (~3,300 tokens). Las preguntas
  conceptuales se responden sin herramientas.
- ✅ Se quitó el código de embeddings (`openai_embed`, `rag_retrieve`,
  `get_rag_embeddings()`); `data/rag_embeddings.rds` nunca existió.
- ⏸️ **RAG con embeddings.** Solo si el corpus crece más allá del prompt
  (campeones, récords, notas por temporada, biografías). Con ellmer, lo
  natural es exponerlo como otra herramienta (`buscar_contexto`) en vez de
  inyectarlo en cada pregunta. Si se hace:
  - `scripts/build_rag.R` (fuera del bundle) que arme el corpus desde el
    repo y Gold y guarde corpus, embeddings, modelo y fecha del snapshot.
  - Validar al cargar que el modelo de embeddings coincida con el de las
    consultas (`text-embedding-3-small` basta).
  - Umbral de similitud mínima; regenerarlo con cada snapshot.
  - Alternativa: DuckDB aparte con `array_cosine_similarity` (Gold es solo
    lectura y no se toca el ETL).

## 4. Seguridad y costo ✅

- ✅ HTML: shinychat sanitiza el markdown en el navegador; sin adjuntos.
  (El escape propio con `commonmark` del 2026-12-18 se retiró con la
  migración.)
- ✅ Límite de tiempo de 10 s para el código del sandbox (`setTimeLimit`;
  corta cómputo en R y dplyr, no `Sys.sleep`). El aislamiento real sigue
  siendo el entorno padre vacío: sin `for`/`while`, sin `::`, sin archivos.
- ✅ Límite de preguntas por sesión (`LMB_CHAT_MAX_QUESTIONS`, 40) y
  `max_tokens = 1200` por respuesta; resultados de herramientas de máx. 25
  filas.
- ✅ Modelo configurable (`LMB_CHAT_MODEL`).
- ⏸️ Caché de preguntas idénticas: con memoria de conversación la misma
  pregunta depende del contexto; no compensa.
- ⏸️ Esquema reducido: el prompt completo cuesta ~3,300 tokens (menos de
  0.1 centavos de dólar por pregunta con `gpt-4o-mini`); pedir columnas con
  una herramienta añadiría una ida y vuelta por pregunta.

## 5. Experiencia de uso 🟡

- ✅ Tablas de cada herramienta en una tarjeta plegable (markdown); la
  respuesta usa tablas markdown cortas. (`lmb_table()` descartado: los
  htmlwidgets no se cargan dentro de los mensajes del chat.)
- ✅ Indicador de "pensando", envío con Enter y botón "Nueva conversación".
- ✅ Sugerencias clicables en el saludo (la de "Mejores pitchers 2023" ahora
  pregunta lo que dice: ponches).
- ✅ Aviso en el saludo si falta `OPENAI_API_KEY`; la app no llama a OpenAI.
- ⬜ Nombres de jugadores enlazados a su perfil (`nav_select` + estado de URL).

## 6. Mantenimiento y pruebas ✅

- ✅ `tests/testthat/test-chatbot.R`: prompt, catálogo real, sandbox (salidas
  y límite de tiempo), formato de resultados, cada herramienta contra Gold,
  recorte de memoria, mensajes de error, stream que falla y el módulo sin
  clave. Nunca llaman a OpenAI.
- ✅ Sin `library()` dentro del módulo; logs con `message()`.
- ✅ `DESCRIPTION`: entran ellmer, shinychat y coro; salen httr2, glue y
  commonmark (siguen en `renv.lock` como dependencias de otros paquetes).

## 7. Evaluación con OpenAI real ✅

Primera corrida (2026-12-19): 12 correctas, 2 a medias, 6 incorrectas. Fallos
y arreglos:
- ✅ Preguntas de equipo (más HR, mejor ERA colectiva) contestadas con
  `lideres` y cifras inventadas → herramienta `equipos` (team_* ordenado por
  una columna; ERA, WHIP, etc. ascendente por defecto) y regla en el prompt.
- ✅ Una temporada de un jugador contestada con totales de carrera (Canó 2024,
  Bauer 2024 vs 2026) → herramienta `temporadas_jugador`; `carrera_jugador`
  dice que es solo para la carrera.
- ✅ `consultar_datos`: `summarise()` dejaba el resultado agrupado y
  `slice_head(n = 1)` devolvía una fila por jugador (líder histórico de HR
  equivocado) → en el sandbox `summarise()` siempre desagrupa y
  `format_chat_result()` desagrupa por si acaso.
- ✅ Asistencia de temporadas pasadas sin datos (`game_logs` solo trae la
  actual) → herramienta `asistencia` sobre `get_attendance()`.
- ✅ Nombre no encontrado ("Juan Pérez Gómez") resuelto en silencio con otro
  jugador → el prompt pide decirlo; ahora pregunta antes.
- ✅ wRC+ descrito como ajustado por parque: es correcto (`ParkAdj`, glosario del ETL).

## 8. Glosario del ETL ✅

`data/static/glosario_stats.md` lo escribe `lmb_etl_v4` (qué es cada columna
de Gold y su fórmula exacta). Vive en `data/static/` porque `docs/` no se
despliega; al cambiar en el ETL, reemplazar la copia.
- ✅ `get_stats_glossary()` / `find_stat_definition()` en `data_access.R`:
  parsea las tablas del markdown (130 filas) y los bloques de convenciones,
  calificados y particularidades. Opcional: sin el archivo, el asistente usa
  el glosario corto.
- ✅ Herramienta `definicion`: definición y fórmula, más las de los términos
  que usa la fórmula (mWAR → RAA9, dRPW, rpL, RpW).
- ✅ Prompt: convenciones, umbrales de calificado con `nGames` definido
  (juegos por equipo, no del jugador) y particularidades (BB/K ×100, BsR solo
  robos), sin inventar el porqué.
- ✅ Los nombres `gold.*` del glosario se traducen a las tablas del sandbox:
  al verlos, el modelo escribía `gold.player_hitting %>% ...`.
- ✅ Fórmulas en texto: el modelo usaba LaTeX, que el chat no muestra. La regla del prompt no bastó; la indicación va también en el resultado de `definicion`.
- ⬜ `gpt-4o-mini` a veces aún inventa el porqué de una particularidad
  ("BB/K ×100 para leerlo como porcentaje"). Resultado: 23/23 con cifras.
- ✅ Límite de 90 s por llamada a OpenAI (ellmer espera 5 min y reintenta;
  una corrida se quedó colgada 10 min) y mensaje en español al agotarse.

## Registro

**2026-12-18. Bloques 0, 1, 3 (RAG ligero), 4 (HTML) y 6 (pruebas)** (`6ddda10`)
- `R/modules/mod_chatbot.R`, `R/data_access.R` (`get_team_catalog()`),
  `www/lmb.css`, `DESCRIPTION`, `tests/testthat/test-chatbot.R` (nuevo),
  `tests/testthat/test-modules.R`, `CLAUDE.md`, este documento.
- Hallazgo en Gold: Saraperos de Saltillo usa `SLW` en 2026 y `SLT` antes
  (mismo `team_id` 502). No afecta al asistente porque filtra por `team_id`.

**2026-12-18. Bloque 2 completo y resto de 3, 4, 5 y 6** (`f5a7d6d`)
- `R/modules/mod_chatbot.R` (reescrito sobre ellmer + shinychat),
  `R/data_access.R` (sin `get_rag_embeddings()`), `www/lmb.css`,
  `DESCRIPTION`, `renv.lock`, `manifest.json`, `tests/testthat/test-chatbot.R`,
  `tests/testthat/test-modules.R`, `docs/unused_data_files.md`, `README.md`,
  `CLAUDE.md`, este documento.

**2026-12-19. Bloque 7: evaluación con OpenAI real** (`b96a4f8`; snapshot `90a179b`)
- `R/modules/mod_chatbot.R`, `tests/testthat/test-chatbot.R`,
  `scripts/eval_chatbot.R` (nuevo), `CLAUDE.md`, este documento.
- Resultado: 12/20 → 20/20 (US$0.03–0.04 por corrida).

**2026-12-19. Bloque 8: glosario del ETL** (`05e3aac`)
- `data/static/glosario_stats.md` (nuevo, del ETL), `R/data_access.R`,
  `R/modules/mod_chatbot.R`, `tests/testthat/test-chatbot.R`,
  `scripts/eval_chatbot.R`, `CLAUDE.md`, este documento.
