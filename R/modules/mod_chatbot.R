# ======================================================================
#  Asistente LMB (chatbot) sobre ellmer + shinychat
#  - Un cliente ellmer por sesión: guarda la conversación (memoria).
#  - El modelo obtiene cifras SOLO con herramientas (tool calling):
#    líderes, búsqueda de jugadores, carrera, standings y, para lo demás,
#    código dplyr ejecutado en un sandbox sobre las tablas de Gold.
#  - El glosario, el catálogo de equipos y las convenciones de Gold van en
#    el prompt de sistema ("RAG ligero").
#  - shinychat transmite la respuesta (streaming) de forma asíncrona y
#    sanitiza el HTML en el navegador.
#  Plan y avance de mejoras: docs/chatbot_mejoras.md
# ======================================================================

# ======================================================================
#  Configuración
# ======================================================================

# Model and per-session question limit, overridable from .Renviron.
chat_model <- function() Sys.getenv("LMB_CHAT_MODEL", "gpt-4o-mini")
chat_max_questions <- function() {
  n <- suppressWarnings(as.integer(Sys.getenv("LMB_CHAT_MAX_QUESTIONS", "40")))
  if (is.na(n) || n < 1) 40L else n
}
chat_has_key <- function() nzchar(Sys.getenv("OPENAI_API_KEY"))

CHAT_MAX_TOKENS   <- 1200   # per answer
CHAT_MAX_TURNS    <- 30     # turns kept in memory before trimming the oldest
CHAT_MAX_ROWS     <- 25     # rows of a tool result sent to the model
CHAT_CODE_SECONDS <- 10     # time limit for sandboxed code
CHAT_HTTP_SECONDS <- 90     # per request to OpenAI (ellmer's default is 5 minutes, and it retries)

# ======================================================================
#  Contexto para el modelo: esquema, convenciones, equipos y glosario
# ======================================================================

CHAT_TABLES <- c("hitting", "pitching", "fielding", "team_hitting", "team_pitching",
                 "team_fielding", "rosters", "trans", "game_logs", "teams")

# Most recent season in the player tables ("2026"), so the prompt never
# hard-codes a year.
chat_latest_season <- function(datasets) {
  s <- unique(as.character(datasets$hitting$Year))
  if (!length(s)) return(NA_character_)
  s[which.max(as.numeric(s))]
}

chat_schema_text <- function(datasets) {
  parts <- vapply(intersect(CHAT_TABLES, names(datasets)), function(nm) {
    paste0("- ", nm, " (", nrow(datasets[[nm]]), " filas): ",
           paste(colnames(datasets[[nm]]), collapse = ", "))
  }, character(1))
  paste(parts, collapse = "\n")
}

# One line per franchise: every name and abbreviation it used, with years.
chat_team_catalog_text <- function(teams) {
  if (is.null(teams) || !nrow(teams)) return("(sin catálogo)")
  lines <- vapply(split(teams, teams$team_id), function(t) {
    t <- t[order(t$first_year), ]
    names <- paste0(t$full_name, " [", t$abbreviation, "] ", t$first_year, "-", t$last_year)
    paste0("- team_id ", t$team_id[1], ": ", paste(names, collapse = "; "))
  }, character(1))
  paste(lines, collapse = "\n")
}

# "RAG ligero": the app glossary (R/helpers/glossary.R) goes straight into the
# prompt. It is a few KB, so no embeddings are needed.
chat_glossary_text <- function() {
  if (!exists("glossary", inherits = TRUE)) return("(sin glosario)")
  g <- get("glossary", inherits = TRUE)
  paste0("- ", names(g), ": ", unname(g), collapse = "\n")
}

# The ETL glossary names Gold tables; the assistant only has the app's tables
# (`hitting`, ...), and seeing gold.* names made it write code against them.
chat_app_table_names <- function(x) {
  x <- gsub("`?gold\\.player_(hitting|pitching|fielding)`?", "tabla `\\1`", x)
  gsub("\\(`gold\\.[a-z_]+`(, `gold\\.[a-z_]+`)*\\)", "(internas del ETL, no hay tabla)", x)
}

# Conventions, qualification rules and caveats from the ETL glossary
# (data/static/glosario_stats.md); empty if the file is missing.
chat_etl_rules_text <- function(glossary = get_stats_glossary()) {
  if (is.null(glossary)) return("")
  conv <- strsplit(glossary$conventions, "\n", fixed = TRUE)[[1]]
  conv <- conv[!grepl("Columnas de control|^\\s*$", conv)]     # ETL bookkeeping, not in the app
  qual <- paste0("- ", sub("^## [0-9.]+ *", "", names(glossary$qualified)), ": ", glossary$qualified)
  ng <- find_stat_definition("nGames", glossary)
  if (nrow(ng)) qual <- c(qual, paste0("- nGames = ", ng$que_es[1], " (", ng$calculo[1], "), no los juegos del jugador."))
  chat_app_table_names(paste0("\nCÓMO CALCULA GOLD LAS MÉTRICAS (glosario del ETL)\n",
         paste(conv, collapse = "\n"), "\n",
         "Calificados:\n", paste(qual, collapse = "\n"), "\n",
         "Particularidades (peculiaridades del cálculo, no decisiones de diseño; si preguntan por qué,",
         " di que así lo calcula el ETL y no inventes una razón):\n", sub("^[^\n]*\n+", "", glossary$notes), "\n"))
}

# Season and division rules that differ by league (docs/lmp_para_app.md).
CHAT_LEAGUE_RULES <- list(
  lmb = "
- Las temporadas son texto: hitting/pitching/fielding usan Year y team_* usan Season (\"2024\", no 2024).
  2018 tuvo dos temporadas cortas, \"2018.1\" y \"2018.2\"; no hubo temporada 2020. Si preguntan por 2018
  sin más detalle, incluye ambas y dilo.
- La liga tiene dos zonas (Norte y Sur); `standings` da las posiciones por zona.",
  lmp = "
- Las temporadas son texto: hitting/pitching/fielding usan Year y team_* usan Season (\"2024\", no 2024).
  La LMP es una liga de invierno: la temporada \"2025\" es la 2025-26 (octubre de 2025 a enero de 2026).
  Al responder escribe la temporada como \"2025-26\", pero en las herramientas y el código usa \"2025\".
  Si el usuario dice \"2025-26\" usa \"2025\"; si dice solo un año, pregunta o aclara cuál temporada tomaste.
- Solo hay temporada regular: no hay playoffs, final ni Serie del Caribe. Si preguntan por eso, dilo.
- La liga no tiene zonas ni divisiones: `standings` da la tabla general (div_rank es el lugar en la liga).
  No hay standings por vueltas ni puntos; si los piden, explica que estos datos solo tienen el récord
  acumulado de la temporada.
- Los park factors de la LMP no están medidos: todos valen 100 y las métricas \"+\"/\"-\" no llevan
  ajuste de parque. No hay rosters ni transacciones de la LMP.
- Las constantes (pesos de wOBA, escala, FIP) son propias de la LMP; nunca compares métricas de la LMP
  con las de la LMB como si fueran la misma escala."
)

CHAT_DATA_RULES <- "- hitting, pitching y fielding tienen UNA FILA POR JUGADOR, EQUIPO Y TEMPORADA. Un jugador cambiado de
  equipo aparece varias veces en el mismo año. Para totales de temporada o de carrera agrupa por PlayerId
  (y Name) y suma los conteos; recalcula las tasas a partir de sus componentes
  (AVG = H/AB, OBP = (H+BB+HBP)/(AB+BB+HBP+SF), SLG = TB/AB, ERA = 27*ER/Outs, WHIP = 3*(BB+H)/Outs).
  Nunca promedies tasas fila por fila.
- Para innings usa Outs (innings = Outs/3). IP_display es solo texto en notación de beisbol.
- Para líderes en tasas (AVG, OBP, OPS, wOBA, ERA, FIP, WHIP...) filtra Qualified == \"YES\" salvo que el
  usuario pida otra cosa. Para conteos (HR, K, SB, W) no hace falta.
- Equipos: en hitting/pitching/fielding, Team es la abreviatura de ese año; en team_* Team es el nombre
  completo. Las abreviaturas se repiten entre franquicias distintas (TIJ, LAR, VER), así que filtra
  SIEMPRE por team_id usando el catálogo de equipos. La tabla teams tiene el mismo catálogo.
- game_logs solo contiene la temporada más reciente; para asistencia de cualquier temporada usa `asistencia`.
- En los resultados conserva siempre una columna de nombre (Name o Team) y Year/Season.
"

# Columns the season and team tools return, and the stats where lower is better.
CHAT_SEASON_COLS <- list(
  hitting  = c("Year", "Team", "GP", "PA", "AB", "H", "2B", "HR", "RBI", "SB", "BB", "K",
               "AVG", "OBP", "SLG", "OPS", "wRC+", "mWAR"),
  pitching = c("Year", "Team", "GP", "GS", "W", "L", "SV", "IP_display", "ERA", "WHIP", "FIP",
               "K", "BB", "K%", "mWAR")
)
CHAT_TEAM_COLS <- list(
  hitting  = c("Season", "Team", "team_id", "GP", "R", "H", "HR", "SB", "AVG", "OBP", "SLG", "OPS", "wRC+"),
  pitching = c("Season", "Team", "team_id", "W", "L", "ERA", "WHIP", "FIP", "K", "BB", "HR", "SV"),
  fielding = c("Season", "Team", "team_id", "E", "F%", "DP", "TC")
)
CHAT_LOWER_BETTER <- list(
  hitting  = c("K", "K%", "CS", "LOB"),
  pitching = c("ERA", "WHIP", "FIP", "pFIP", "RA9", "ERA-", "FIP-", "RA9-", "pFIP-", "H", "HR", "R",
               "ER", "BB", "BB%", "H/9", "HR/9", "R/9", "W/9", "L"),
  fielding = c("E", "PB")
)

CHAT_SANDBOX_FUNCTIONS <- "filter, select, mutate, arrange, desc, group_by, summarise, ungroup, n, n_distinct,
count, distinct, rename, slice_head, slice_max, slice_min, left_join, inner_join, full_join, between,
coalesce, if_else, case_when, head, tail, sum, mean, min, max, median, sd, round, abs, is.na, ifelse,
paste, paste0, tolower, grepl, %in%, as.numeric, as.character, as.integer, c, unique, length, nrow"

chat_system_prompt <- function(datasets, league = current_league()) {
  info <- league_info(league)
  seasons <- unique(as.character(datasets$hitting$Year))
  first <- if (length(seasons)) seasons[which.min(as.numeric(seasons))] else NA_character_
  paste0(
"Eres el asistente de PeloDatero Stats, experto en estadísticas de la ", info$name, " (", info$code, ").
Solo tienes datos de la ", info$code, ". Los datos van de la temporada ", season_label(first, league),
" a la ", season_label(chat_latest_season(datasets), league), ".
Responde SIEMPRE en español, en tono natural y breve.

CÓMO RESPONDER
- Toda cifra (estadísticas, totales, posiciones, fechas de juegos) debe salir de una herramienta.
  Nunca inventes ni completes cifras de memoria. Si las herramientas no alcanzan, dilo.
- Prefiere las herramientas específicas:
  - `lideres`: tops INDIVIDUALES (jugadores) de una categoría en una temporada.
  - `equipos`: cualquier pregunta sobre EQUIPOS (totales, rankings, mejor ofensiva o pitcheo colectivo).
    Nunca deduzcas cifras de un equipo a partir de sus jugadores ni uses `lideres` para equipos.
  - `buscar_jugador` y luego `temporadas_jugador` para un jugador en una o varias temporadas concretas;
    `carrera_jugador` SOLO para totales de toda la carrera. Nunca presentes totales de carrera como
    números de una temporada.
  - `standings` para posiciones; `asistencia` para asistencia de una temporada.
  - `definicion` para qué significa una stat y cómo se calcula aquí.
  - `consultar_datos` para todo lo demás.
- Si `buscar_jugador` no encuentra el nombre exacto y usas otro parecido, dilo explícitamente
  (\"No encontré a X; el más parecido es Y\").
- Antes de responder, comprueba que el resultado de la herramienta responde exactamente lo que se
  preguntó (temporada, jugador o equipo, categoría). Si no lo hace o no hay datos, dilo y explica por qué;
  nunca rellenes con cifras que no aparezcan en un resultado.
- Para preguntas conceptuales (qué es una métrica, cómo se calcula, qué ajustes lleva) usa
  `definicion`: da la fórmula exacta con la que se calcula en estos datos. Explícala en lenguaje
  sencillo y menciona la fórmula solo si la piden o ayuda. No añadas detalles que `definicion`
  no diga. Si no está, usa el GLOSARIO de abajo.
- Ante preguntas de seguimiento (\"¿y en 2023?\") usa el contexto de la conversación.
- Para listas de más de 3 elementos usa una tabla markdown corta. No pegues el resultado completo
  si es largo: resume lo importante.
- No muestres código salvo que el usuario lo pida. No uses LaTeX (\\[ \\], \\frac): el chat no lo muestra;
  escribe las fórmulas en texto, p. ej. `mWAR = (RAA9 / dRPW + rpL) × IP / 9`.

REGLAS DEL CÓDIGO PARA `consultar_datos`
- dplyr con el operador %>%. Sin library() ni require().
- Puedes usar <- para pasos intermedios; la última expresión debe devolver un data.frame o un vector.
- summarise() siempre desagrupa el resultado; para un top usa arrange(desc(x)) %>% head(n).
- Si pediste pocas filas y el resultado dice que hay muchas, tu código está mal: corrígelo.
- Devuelve solo las columnas necesarias. Se te devuelven como máximo ", CHAT_MAX_ROWS, " filas.
- Funciones disponibles (no hay otras): ", CHAT_SANDBOX_FUNCTIONS, "
- Nombres de columna con símbolos van entre comillas invertidas: `wRC+`, `K%`, `2B`.
- Si la herramienta devuelve un error, corrige el código y vuelve a intentarlo una vez.

CONVENCIONES DE LOS DATOS", CHAT_LEAGUE_RULES[[league]], CHAT_DATA_RULES, chat_etl_rules_text(), "
TABLAS Y COLUMNAS (disponibles en `consultar_datos`)
", chat_schema_text(datasets), "

CATÁLOGO DE EQUIPOS (nombre [abreviatura] años)
", chat_team_catalog_text(datasets$teams), "

GLOSARIO
", chat_glossary_text())
}

# ======================================================================
#  SANDBOX: dplyr + base + stats + utils
#  The real isolation is the empty parent environment: code can only call
#  what is assigned here.
# ======================================================================

make_sandbox_env <- function(datasets) {
  env <- new.env(parent = emptyenv())

  allowed_dplyr <- c(
    "filter", "select", "mutate", "arrange", "group_by", "summarise", "summarize", "ungroup",
    "left_join", "inner_join", "full_join",
    "slice", "slice_head", "slice_max", "slice_min", "rename", "distinct",
    "desc", "n", "n_distinct", "count", "between", "coalesce", "if_else", "case_when"
  )
  for (fn in allowed_dplyr) assign(fn, get(fn, envir = asNamespace("dplyr")), envir = env)
  # A grouped result made slice_head()/head() act per group, so a "top 1" came
  # back as one row per player and the model read the wrong row.
  drop_groups <- function(..., .groups = NULL) dplyr::summarise(..., .groups = "drop")
  assign("summarise", drop_groups, envir = env)
  assign("summarize", drop_groups, envir = env)
  assign("%>%", dplyr::`%>%`, envir = env)

  base_fns <- c(
    "sum", "min", "mean", "max", "abs", "round", "floor", "ceiling", "c", ":",
    "+", "-", "*", "/", "^", "==", "!=", "<", ">", "<=", ">=", "&", "|", "!", "&&", "||",
    "(", "{", "<-", "=", "$", "[", "[[", "%in%",
    "length", "unique", "paste", "paste0", "tolower", "toupper", "grepl", "nrow",
    "as.numeric", "as.character", "as.integer", "is.na", "ifelse", "seq_len", "rev"
  )
  for (nm in base_fns) assign(nm, get(nm, envir = baseenv()), envir = env)

  assign("median", stats::median, envir = env)
  assign("sd", stats::sd, envir = env)
  assign("var", stats::var, envir = env)
  assign("quantile", stats::quantile, envir = env)
  assign("head", utils::head, envir = env)
  assign("tail", utils::tail, envir = env)

  for (nm in names(datasets)) assign(nm, datasets[[nm]], envir = env)
  env
}

# Runs model code in the sandbox with a time limit. Package loading is
# stripped; a few names are refused outright as defence in depth (none of
# them exists in the sandbox anyway).
safe_eval_code <- function(code, sandbox_env, seconds = CHAT_CODE_SECONDS) {
  code <- trimws(gsub("(library|require|requireNamespace)\\([^\\)]*\\)", "", code))
  code <- sub("^%>%\\s*", "", code)                         # "library(dplyr) %>% filter(...)"
  blacklist <- "\\b(system|system2|file|unlink|download\\.file|socket|setwd|eval|get|assign|environment|Sys\\.[a-z]+)\\s*\\("
  if (grepl(blacklist, code, perl = TRUE)) stop("Código inseguro detectado.", call. = FALSE)
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  eval(parse(text = code), envir = sandbox_env)
}

# Tool output for the model: a markdown table (or printed value), capped.
format_chat_result <- function(result, max_rows = CHAT_MAX_ROWS) {
  if (is.data.frame(result)) {
    result <- dplyr::ungroup(result)
    total <- nrow(result)
    if (total == 0) return("(0 filas)")
    shown <- utils::head(as.data.frame(result), max_rows)
    txt <- paste(knitr::kable(shown, format = "pipe", digits = 3, row.names = FALSE), collapse = "\n")
    if (total > max_rows) txt <- paste0(txt, "\n\n(", total, " filas en total; se muestran ", max_rows, ")")
    return(txt)
  }
  paste(utils::capture.output(print(result)), collapse = "\n")
}

# Tool result whose card in the chat shows the table; the model gets the same text.
chat_tool_result <- function(value, title) {
  ellmer::ContentToolResult(
    value = value,
    extra = list(display = shinychat::tool_result_display(title = title, markdown = value))
  )
}

# Glossary rows for the terms a definition's formula uses (mWAR -> RAA9, dRPW,
# rpL), one level deep, from the same section when the term is in several.
chat_referenced_terms <- function(hits, glossary = get_stats_glossary(), max_rows = 8) {
  st <- glossary$stats
  if (is.null(st) || !nrow(hits)) return(hits[0, ])
  formula <- paste(hits$calculo, collapse = " ")
  seen <- unlist(hits$keys)
  in_formula <- function(x) grepl(paste0("(^|[^A-Za-z0-9_])", gsub("([^A-Za-z0-9])", "\\\\\\1", x),
                                         "($|[^A-Za-z0-9_])"), formula, perl = TRUE)
  # Rows of the asked section first, so a term in several sections (R, IP)
  # comes from the right one; a row is kept only if it adds a new term.
  st <- st[order(!st$section %in% hits$section), ]
  keep <- logical(nrow(st))
  for (i in seq_len(nrow(st))) {
    k <- setdiff(st$keys[[i]], seen)
    k <- k[vapply(k, in_formula, logical(1))]
    if (length(k)) { keep[i] <- TRUE; seen <- c(seen, k) }
  }
  ref <- st[keep, ]
  utils::head(ref, max_rows)
}

# ======================================================================
#  Herramientas (tool calling)
# ======================================================================

# The tools run while a reply streams, which may be outside the session's
# reactive context; each one is pinned to the league of the session that
# created the client.
chat_tools <- function(datasets, league = current_league()) {
  sandbox <- make_sandbox_env(datasets)
  season_type <- function() ellmer::type_string(if (league_info(league)$winter)
    'Temporada como texto: "2025" es la 2025-26.' else 'Temporada como texto: "2024", "2018.1"...')
  # A ToolDef is itself the function: wrap its body, keep its S7 attributes.
  in_league <- function(t) {
    a <- attributes(t)
    body(t) <- bquote(with_league(.(league), .(body(t))))
    attributes(t) <- a
    t
  }
  tools <- list(
    ellmer::tool(
      function(codigo) {
        res <- safe_eval_code(codigo, sandbox)
        chat_tool_result(format_chat_result(res), "Datos consultados")
      },
      name = "consultar_datos",
      description = paste(
        "Ejecuta código R (dplyr) sobre las tablas de la app y devuelve el resultado como tabla.",
        "Úsalo para cualquier cálculo que no cubran las otras herramientas."),
      arguments = list(codigo = ellmer::type_string("Código R con dplyr; la última expresión es el resultado.")),
      annotations = ellmer::tool_annotations(title = "Consultando datos", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(tipo, estadistica, temporada, minimo = "qual", team_id = NULL, n = 10) {
        if (is.null(LEADER_STATS[[tipo]][[estadistica]])) {
          stop("Categoría no disponible para ", tipo, ". Opciones: ",
               paste(names(LEADER_STATS[[tipo]]), collapse = ", "), call. = FALSE)
        }
        res <- get_leaders(tipo, estadistica, temporada, team_id = team_id,
                           min_level = minimo %||% "qual", n = min(as.integer(n %||% 10), 25L))
        names(res)[names(res) == "value"] <- estadistica
        chat_tool_result(format_chat_result(res[setdiff(names(res), "team_id")]),
                         paste("Líderes de", estadistica, temporada))
      },
      name = "lideres",
      description = paste0(
        "Top de una categoría en una temporada, con la misma lógica que la página Líderes. ",
        "Una fila por jugador y equipo (un jugador cambiado aparece separado por equipo). ",
        "Bateo: ", paste(names(LEADER_STATS$hitting), collapse = ", "),
        ". Pitcheo: ", paste(names(LEADER_STATS$pitching), collapse = ", "),
        " (Outs es la categoría de innings)."),
      arguments = list(
        tipo = ellmer::type_enum(c("hitting", "pitching"), "Bateo o pitcheo."),
        estadistica = ellmer::type_string("Nombre exacto de la categoría, p. ej. HR, AVG, ERA, K."),
        temporada = season_type(),
        minimo = ellmer::type_enum(c("qual", "all", names(MIN_LEVELS)),
          "Muestra mínima para tasas: qual (calificados, por defecto), low, mid, high o all.", required = FALSE),
        team_id = ellmer::type_integer("Filtra por un equipo (team_id del catálogo).", required = FALSE),
        n = ellmer::type_integer("Cuántos lugares (por defecto 10, máximo 25).", required = FALSE)
      ),
      annotations = ellmer::tool_annotations(title = "Buscando líderes", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(nombre) {
        hits <- utils::head(filter_by_name(get_profile_index(), nombre, col = "name"), 10)
        chat_tool_result(format_chat_result(hits), paste("Jugadores:", nombre))
      },
      name = "buscar_jugador",
      description = "Busca jugadores por nombre (sin importar acentos ni mayúsculas) y devuelve su player_id.",
      arguments = list(nombre = ellmer::type_string("Nombre o parte del nombre.")),
      annotations = ellmer::tool_annotations(title = "Buscando jugador", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(player_id, tipo) {
        res <- if (tipo == "hitting") get_hitter_career(player_id) else get_pitcher_career(player_id)
        if (!nrow(res) || all(is.na(res$Name))) stop("Sin datos de ", tipo, " para ese player_id.", call. = FALSE)
        chat_tool_result(format_chat_result(res), paste("Carrera de", res$Name[1]))
      },
      name = "carrera_jugador",
      description = paste(
        "Totales de TODA la carrera en la liga de un jugador (conteos sumados y tasas recalculadas).",
        "No sirve para una temporada concreta: para eso usa temporadas_jugador."),
      arguments = list(
        player_id = ellmer::type_integer("player_id de buscar_jugador."),
        tipo = ellmer::type_enum(c("hitting", "pitching"), "Bateo o pitcheo.")
      ),
      annotations = ellmer::tool_annotations(title = "Calculando carrera", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(player_id, tipo, temporada = NULL) {
        tbl <- datasets[[tipo]]
        res <- tbl[tbl$PlayerId == as.integer(player_id), , drop = FALSE]
        if (!nrow(res)) stop("Sin datos de ", tipo, " para ese player_id.", call. = FALSE)
        name <- res$Name[1]
        temporada <- as.character(unlist(temporada))
        temporada <- temporada[nzchar(temporada)]
        if (length(temporada)) {
          res <- res[as.character(res$Year) %in% as.character(temporada), , drop = FALSE]
          if (!nrow(res)) {
            stop(name, " no tiene datos de ", tipo, " en ", paste(temporada, collapse = ", "),
                 ". Temporadas con datos: ", paste(unique(tbl$Year[tbl$PlayerId == as.integer(player_id)]), collapse = ", "),
                 call. = FALSE)
          }
        }
        res <- res[order(-as.numeric(res$Year)), intersect(CHAT_SEASON_COLS[[tipo]], names(res)), drop = FALSE]
        chat_tool_result(format_chat_result(cbind(Name = name, res)), paste("Temporadas de", name))
      },
      name = "temporadas_jugador",
      description = paste(
        "Línea de un jugador temporada por temporada (una fila por temporada y equipo; si lo cambiaron",
        "de equipo aparece una fila por equipo). Úsala para preguntas sobre una o varias temporadas concretas."),
      arguments = list(
        player_id = ellmer::type_integer("player_id de buscar_jugador."),
        tipo = ellmer::type_enum(c("hitting", "pitching"), "Bateo o pitcheo."),
        temporada = ellmer::type_array(ellmer::type_string(), "Temporadas a mostrar (p. ej. [\"2024\", \"2026\"]); omite para todas.", required = FALSE)
      ),
      annotations = ellmer::tool_annotations(title = "Consultando temporadas", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(tipo, temporada = NULL, estadistica = NULL, orden = NULL, n = 25) {
        res <- datasets[[paste0("team_", tipo)]]
        if (length(temporada) && nzchar(temporada)) {
          res <- res[as.character(res$Season) == as.character(temporada), , drop = FALSE]
          if (!nrow(res)) stop("No hay estadísticas de equipo para la temporada ", temporada, ".", call. = FALSE)
        }
        cols <- intersect(CHAT_TEAM_COLS[[tipo]], names(res))
        if (length(estadistica) && nzchar(estadistica)) {
          if (!estadistica %in% names(res)) {
            stop("Columna no disponible en team_", tipo, ". Opciones: ",
                 paste(setdiff(names(res), c("Season", "Team", "team_id", "abbreviation")), collapse = ", "),
                 call. = FALSE)
          }
          asc <- if (length(orden) && nzchar(orden)) orden == "asc" else estadistica %in% CHAT_LOWER_BETTER[[tipo]]
          res <- res[order(res[[estadistica]], decreasing = !asc), , drop = FALSE]
          cols <- unique(c("Season", "Team", "team_id", estadistica, cols))
        }
        n <- min(as.integer(n %||% 25), 25L)
        chat_tool_result(format_chat_result(utils::head(res[cols], n)),
                         paste("Equipos", tipo, temporada %||% "todas las temporadas"))
      },
      name = "equipos",
      description = paste(
        "Estadísticas colectivas de EQUIPO por temporada (bateo, pitcheo o fildeo), ordenadas por una",
        "columna. Úsala para cualquier pregunta sobre equipos: más jonrones, mejor efectividad, etc."),
      arguments = list(
        tipo = ellmer::type_enum(c("hitting", "pitching", "fielding"), "Bateo, pitcheo o fildeo."),
        temporada = ellmer::type_string('Temporada como texto ("2024"); omite para todas las temporadas.', required = FALSE),
        estadistica = ellmer::type_string("Columna para ordenar, p. ej. HR, R, AVG, ERA, WHIP, E.", required = FALSE),
        orden = ellmer::type_enum(c("desc", "asc"), "Omite para usar el orden natural (ERA ascendente, HR descendente).", required = FALSE),
        n = ellmer::type_integer("Cuántos equipos (máximo 25).", required = FALSE)
      ),
      annotations = ellmer::tool_annotations(title = "Consultando equipos", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(termino) {
        hits <- find_stat_definition(termino)
        if (is.null(hits)) stop("El glosario del ETL no está disponible; usa el GLOSARIO del prompt.", call. = FALSE)
        if (!nrow(hits)) stop("'", termino, "' no está en el glosario del ETL; prueba con el nombre de la columna (wRC+, FIP, mWAR...).", call. = FALSE)
        hits <- utils::head(hits, 8)
        hits <- rbind(hits, chat_referenced_terms(hits))
        txt <- paste0("- **", hits$stat, "** (", sub("^[0-9.]+ *", "", hits$section),
                      if (any(nzchar(hits$subsection))) ifelse(nzchar(hits$subsection), paste0(" › ", hits$subsection), "") else "",
                      "): ", hits$que_es, ifelse(nzchar(hits$calculo), paste0(". Cálculo: ", hits$calculo), ""),
                      collapse = "\n")
        # The prompt rule alone did not stop gpt-4o-mini from answering in LaTeX.
        txt <- paste0(txt, "\n\n(Al responder, copia las fórmulas tal cual, en texto plano: sin LaTeX, sin \\[ ni \\frac.)")
        chat_tool_result(chat_app_table_names(txt), paste("Definición:", termino))
      },
      name = "definicion",
      description = paste(
        "Qué significa una stat y la fórmula EXACTA con la que la calcula el ETL de estos datos",
        "(incluye constantes de liga como ParkAdj, RpW, cFIP o wOBAScale). Busca por nombre de columna",
        "(wRC+, FIP, K%, mWAR) o por palabra (parque, reemplazo)."),
      arguments = list(termino = ellmer::type_string("Nombre de la columna o palabra a buscar.")),
      annotations = ellmer::tool_annotations(title = "Buscando definición", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(temporada) {
        res <- get_attendance(temporada)
        if (!nrow(res)) stop("No hay datos de asistencia para la temporada ", temporada, ".", call. = FALSE)
        cols <- c("full_name", "venue_name", "home_games", "avg_attendance", "total_attendance", "capacity_pct")
        chat_tool_result(format_chat_result(res[cols], max_rows = 25), paste("Asistencia", temporada))
      },
      name = "asistencia",
      description = paste(
        "Asistencia como local de cada equipo en una temporada: juegos en casa, promedio, total y",
        "porcentaje de la capacidad del estadio. Ordenada de mayor a menor promedio."),
      arguments = list(temporada = season_type()),
      annotations = ellmer::tool_annotations(title = "Consultando asistencia", read_only_hint = TRUE)
    ),

    ellmer::tool(
      function(temporada) {
        divisions <- league_info()$divisions
        res <- get_standings(temporada, if (divisions) "division" else "league")
        if (!nrow(res)) stop("No hay standings para la temporada ", temporada, ".", call. = FALSE)
        cols <- if (divisions) c("division_name", "div_rank") else "rank"
        cols <- intersect(c(cols, "full_name", "w", "l", "pct", "gb", "rd", "streak"), names(res))
        chat_tool_result(format_chat_result(res[cols], max_rows = 40), paste("Standings", temporada))
      },
      name = "standings",
      description = "Posiciones de una temporada, por zona si la liga tiene zonas (ganados, perdidos, porcentaje, juegos detrás, racha).",
      arguments = list(temporada = season_type()),
      annotations = ellmer::tool_annotations(title = "Consultando standings", read_only_hint = TRUE)
    )
  )
  lapply(tools, in_league)
}

# ======================================================================
#  Cliente, memoria y errores
# ======================================================================

chat_client <- function(datasets, league = current_league()) {
  # ellmer reads this option per request; respect a value set elsewhere.
  if (is.null(getOption("ellmer_timeout_s"))) options(ellmer_timeout_s = CHAT_HTTP_SECONDS)
  client <- ellmer::chat_openai(
    system_prompt = chat_system_prompt(datasets, league),
    model = chat_model(),
    params = ellmer::params(temperature = 0.1, max_tokens = CHAT_MAX_TOKENS),
    echo = "none"
  )
  client$register_tools(chat_tools(datasets, league))
  client
}

# Keeps the conversation under `max_turns`, cutting only at a user turn that
# carries a question (never between a tool request and its result).
chat_trim_turns <- function(turns, max_turns = CHAT_MAX_TURNS) {
  n <- length(turns)
  if (n <= max_turns) return(turns)
  is_question <- vapply(turns, function(t) {
    t@role == "user" &&
      !any(vapply(t@contents, function(x) S7::S7_inherits(x, ellmer::ContentToolResult), logical(1)))
  }, logical(1))
  starts <- which(is_question & seq_len(n) > n - max_turns)
  if (!length(starts)) return(list())
  turns[starts[1]:n]
}

# Spanish message for an error from the model provider.
chat_error_message <- function(err) {
  msg <- conditionMessage(err)
  if (grepl("insufficient_quota|credit", msg, ignore.case = TRUE))
    return("La cuenta de OpenAI no tiene créditos disponibles. Agrega saldo en platform.openai.com para usar el asistente.")
  if (grepl("401|invalid_api_key|Incorrect API key|api key", msg, ignore.case = TRUE))
    return("La clave de OpenAI (OPENAI_API_KEY) no es válida o no está configurada.")
  if (grepl("timeout|timed out", msg, ignore.case = TRUE))
    return("OpenAI tardó demasiado en responder. Intenta de nuevo en un momento.")
  if (grepl("429|rate.?limit", msg, ignore.case = TRUE))
    return("OpenAI está limitando las solicitudes. Intenta de nuevo en unos segundos.")
  "No pude obtener una respuesta en este momento. Intenta de nuevo más tarde."
}

# Passes the stream through; if it fails, ends it with a Spanish message
# instead of shinychat's generic English error.
chat_safe_stream <- coro::async_generator(function(stream) {
  err <- tryCatch({
    for (chunk in coro::await_each(stream)) coro::yield(chunk)
    NULL
  }, error = function(e) e)
  if (!is.null(err)) {
    message("Asistente: ", conditionMessage(err))
    coro::yield(paste0("\n\n⚠️ ", chat_error_message(err)))
  }
})

CHAT_SUGGESTIONS <- c("Top 5 HR en 2024", "¿Quién fue el líder de HR en 2023?",
                      "Top 5 en ponches de 2023", "¿Qué es wOBA?", "Standings de 2025")

chat_greeting_md <- function(has_key = chat_has_key()) {
  if (!has_key) {
    return(paste(
      "**El asistente no está disponible.** Falta configurar `OPENAI_API_KEY` en el servidor.",
      "El resto de la app funciona normalmente."))
  }
  paste0(
    "¡Hola! Soy el asistente de la ", league_info()$code, ". Pregúntame por líderes, jugadores, equipos o standings, ",
    "o qué significa una métrica. Por ejemplo:\n\n",
    paste0("- <span class=\"suggestion\">", CHAT_SUGGESTIONS, "</span>", collapse = "\n")
  )
}

# ======================================================================
#  UI
# ======================================================================

chatbotUI <- function(id) {
  ns <- NS(id)
  div(
    class = "lmb-chat",
    shinychat::chat_ui(
      ns("chat"),
      greeting = chat_greeting_md(),
      placeholder = "Escribe tu pregunta…",
      height = "560px", fill = FALSE, width = "100%",
      submit_key = "enter",
      allow_attachments = FALSE,
      show_history = FALSE
    ),
    div(
      class = "lmb-chat-actions",
      actionButton(ns("clear"), "Nueva conversación", icon = icon("rotate-right"),
                   class = "btn btn-outline-secondary btn-sm")
    )
  )
}

# ======================================================================
#  SERVER
# ======================================================================

chatbotServer <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {
    client <- NULL                     # created on the first question
    asked  <- reactiveVal(0L)

    # The chat input may arrive as a string or as a list of contents; both
    # are spliced into the call. Errors raised before streaming starts get
    # the same Spanish message as errors during the stream.
    reply_task <- ExtendedTask$new(function(client, user_input) {
      stream <- tryCatch(
        client$stream_async(!!!as.list(user_input), stream = "content"),
        error = function(e) e
      )
      if (inherits(stream, "error")) {
        message("Asistente: ", conditionMessage(stream))
        return(shinychat::chat_append("chat", paste0("⚠️ ", chat_error_message(stream))))
      }
      shinychat::chat_append("chat", chat_safe_stream(stream))
    })

    observeEvent(input$chat_user_input, {
      if (!chat_has_key()) {
        shinychat::chat_append("chat", chat_greeting_md(has_key = FALSE))
        return()
      }
      if (asked() >= chat_max_questions()) {
        shinychat::chat_append("chat", paste(
          "Llegaste al límite de preguntas de esta sesión.",
          "Recarga la página para empezar una nueva."))
        return()
      }
      asked(asked() + 1L)
      if (is.null(client)) client <<- chat_client(datasets)
      client$set_turns(chat_trim_turns(client$get_turns()))
      reply_task$invoke(client, input$chat_user_input)
    })

    observeEvent(input$clear, {
      if (!is.null(client)) client$set_turns(list())
      shinychat::chat_clear("chat")
      shinychat::chat_set_greeting("chat", chat_greeting_md())
    })
  })
}
