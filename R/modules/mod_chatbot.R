# ======================================================================
#  Asistente LMB (chatbot)
#  - Paso 1: el modelo devuelve código R (preguntas de datos) o texto
#    (preguntas conceptuales, con el glosario como "RAG ligero").
#  - Paso 2: el código se ejecuta en un sandbox sobre las tablas de Gold.
#  - Paso 3: el modelo redacta la respuesta a partir del resultado real.
#  - Mensajes renderizados como markdown con el HTML escapado.
#  Plan y avance de mejoras: docs/chatbot_mejoras.md
# ======================================================================


library(shiny)
library(httr2)
library(dplyr)

# ======================================================================
#  OpenAI: Chat
# ======================================================================

# User-facing message for an OpenAI error response (status + JSON body).
openai_error_message <- function(status, body) {
  code <- tryCatch(jsonlite::fromJSON(body)$error, error = function(e) NULL)
  type <- if (is.list(code)) paste(code$type, code$code) else ""
  if (status == 401) return("La clave de OpenAI (OPENAI_API_KEY) no es válida.")
  if (grepl("insufficient_quota|credit_balance", type))
    return("La cuenta de OpenAI no tiene créditos disponibles. Agrega saldo en platform.openai.com para usar el asistente.")
  if (status == 429) return("OpenAI está limitando las solicitudes. Intenta de nuevo en unos segundos.")
  paste0("OpenAI respondió con un error (HTTP ", status, ").")
}

openai_chat <- function(messages, model = "gpt-4o-mini", temperature = 0.1) {
  api_key <- Sys.getenv("OPENAI_API_KEY")
  if (api_key == "") stop("OPENAI_API_KEY no configurada")

  req <- request("https://api.openai.com/v1/chat/completions") |>
    req_auth_bearer_token(api_key) |>
    req_body_json(list(model = model, messages = messages, temperature = temperature)) |>
    req_timeout(60) |>
    req_error(is_error = function(resp) FALSE)

  max_retries <- 3
  for (i in seq_len(max_retries)) {
    resp <- req_perform(req)
    status <- resp_status(resp)
    if (status < 400) {
      res <- resp_body_json(resp)
      return(res$choices[[1]]$message$content)
    }
    body <- resp_body_string(resp)
    message("OpenAI HTTP ", status, ": ", substr(body, 1, 300))
    # Only a true rate limit is worth retrying; an exhausted quota is not.
    rate_limited <- status == 429 && !grepl("insufficient_quota|credit_balance", body)
    if (!rate_limited || i == max_retries) stop(openai_error_message(status, body), call. = FALSE)
    wait <- suppressWarnings(as.numeric(resp_header(resp, "retry-after")))
    Sys.sleep(if (length(wait) && !is.na(wait)) min(wait, 10) else 2^i)
  }
}

# ======================================================================
#  OpenAI: Embeddings (para RAG)
# ======================================================================

openai_embed <- function(texts, model = "text-embedding-3-large") {
  api_key <- Sys.getenv("OPENAI_API_KEY")
  if (api_key == "") stop("OPENAI_API_KEY no configurada")
  
  url <- "https://api.openai.com/v1/embeddings"
  
  req <- request(url) |>
    req_headers(
      Authorization = paste("Bearer", api_key),
      "Content-Type" = "application/json"
    ) |>
    req_body_json(list(
      model = model,
      input = texts
    ))
  
  resp <- req_perform(req)
  res  <- resp_body_json(resp)
  
  do.call(rbind, lapply(res$data, function(e) unlist(e$embedding)))
}

# ======================================================================
#  RAG: índice y recuperación
# ======================================================================

.rag_cache <- NULL   # FALSE once we know there is no index

load_rag_index <- function() {
  x <- get_rag_embeddings()   # data layer; NULL when the file is absent
  if (is.null(x)) return(NULL)
  
  emb_mat <- NULL
  if (is.matrix(x$embeddings)) {
    emb_mat <- x$embeddings
  } else if (is.list(x$embeddings)) {
    emb_mat <- do.call(rbind, lapply(x$embeddings, function(e) unlist(e$embedding)))
  } else {
    stop("Formato de embeddings no soportado en rag_embeddings.rds")
  }
  
  list(corpus = x$corpus, emb = emb_mat)
}

get_rag_index <- function() {
  if (is.null(.rag_cache)) {
    idx <- load_rag_index()
    .rag_cache <<- if (is.null(idx)) FALSE else idx
  }
  if (isFALSE(.rag_cache)) NULL else .rag_cache
}

cosine_sim <- function(a, b) {
  a <- as.numeric(a)
  if (is.null(dim(b))) {
    b <- matrix(as.numeric(b), nrow = 1)
  } else {
    b <- apply(b, 1, as.numeric)
  }
  num <- b %*% a
  den <- sqrt(sum(a * a)) * sqrt(rowSums(b * b))
  as.numeric(num / den)
}

rag_retrieve <- function(query, k = 5) {
  idx <- get_rag_index()
  if (is.null(idx)) return(NULL)
  
  q_emb <- openai_embed(query)
  sims  <- cosine_sim(q_emb[1, ], idx$emb)
  ord   <- order(sims, decreasing = TRUE)
  top_k <- head(ord, k)
  
  idx$corpus[top_k]
}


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

CHAT_DATA_RULES <- "
- Las temporadas son texto: hitting/pitching/fielding usan Year y team_* usan Season (\"2024\", no 2024).
  2018 tuvo dos temporadas cortas, \"2018.1\" y \"2018.2\"; no hubo temporada 2020. Si preguntan por 2018
  sin más detalle, incluye ambas y dilo.
- hitting, pitching y fielding tienen UNA FILA POR JUGADOR, EQUIPO Y TEMPORADA. Un jugador cambiado de
  equipo aparece varias veces en el mismo año. Para totales de temporada o de carrera agrupa por PlayerId
  (y Name) y suma los conteos; recalcula las tasas a partir de sus componentes
  (AVG = H/AB, OBP = (H+BB+HBP)/(AB+BB+HBP+SF), SLG = TB/AB, ERA = 9*ER/(Outs/3), WHIP = 3*(BB+H)/Outs).
  Nunca promedies tasas fila por fila.
- Para innings usa Outs (innings = Outs/3). IP_display es solo texto en notación de beisbol.
- Para líderes en tasas (AVG, OBP, OPS, wOBA, ERA, FIP, WHIP...) filtra Qualified == \"YES\" salvo que el
  usuario pida otra cosa. Para conteos (HR, K, SB, W) no hace falta.
- Equipos: en hitting/pitching/fielding, Team es la abreviatura de ese año; en team_* Team es el nombre
  completo. Las abreviaturas se repiten entre franquicias distintas (TIJ, LAR, VER), así que filtra
  SIEMPRE por team_id usando el catálogo de equipos. La tabla teams tiene el mismo catálogo.
- game_logs solo contiene la temporada más reciente.
- En los resultados conserva siempre una columna de nombre (Name o Team) y Year/Season.
"

CHAT_SANDBOX_FUNCTIONS <- "filter, select, mutate, arrange, desc, group_by, summarise, ungroup, n, n_distinct,
count, distinct, rename, slice_head, slice_max, slice_min, left_join, inner_join, full_join, between,
coalesce, if_else, case_when, head, tail, sum, mean, min, max, median, sd, round, abs, is.na, ifelse,
paste, paste0, tolower, grepl, %in%, as.numeric, as.character, as.integer, c, unique, length, nrow"

chat_plan_prompt <- function(datasets, rag_text = NULL) {
  paste0(
"Eres el asistente de LMB Analytics, experto en estadísticas de la Liga Mexicana de Béisbol (LMB).
Los datos van de 2005 a la temporada ", chat_latest_season(datasets), ".

TU TAREA EN ESTE PASO es decidir cómo responder:
A) Si la pregunta necesita datos (líderes, totales, comparaciones, cifras de un jugador o equipo):
   responde SOLO con un bloque ```r ... ``` y nada más. El sistema lo ejecutará y después te
   pasará el resultado para que redactes la respuesta. No escribas cifras en este paso.
B) Si la pregunta es conceptual (qué es una métrica, cómo se calcula) o no necesita datos:
   responde directamente en español, breve, apoyándote en el glosario. No inventes cifras.

REGLAS DEL CÓDIGO
- dplyr con el operador %>%. Sin library() ni require().
- Puedes usar <- para pasos intermedios; la última expresión debe devolver un data.frame o un vector.
- Devuelve solo las columnas necesarias y como máximo 25 filas.
- Funciones disponibles (no hay otras): ", CHAT_SANDBOX_FUNCTIONS, "
- Nombres de columna con símbolos van entre comillas invertidas: `wRC+`, `K%`, `2B`.

CONVENCIONES DE LOS DATOS", CHAT_DATA_RULES, "
TABLAS Y COLUMNAS
", chat_schema_text(datasets), "

CATÁLOGO DE EQUIPOS (nombre [abreviatura] años)
", chat_team_catalog_text(datasets$teams), "

GLOSARIO
", chat_glossary_text(),
    if (!is.null(rag_text)) paste0("\n\nCONTEXTO ADICIONAL (puede estar desactualizado; los datos mandan)\n", rag_text) else ""
  )
}

CHAT_ANSWER_PROMPT <- "Eres el asistente de LMB Analytics (Liga Mexicana de Béisbol). Responde en español,
en tono natural y breve, usando EXCLUSIVAMENTE el resultado que te paso.
- No inventes ni agregues cifras, nombres o equipos que no estén en el resultado.
- La tabla completa se muestra debajo de tu respuesta: resume lo importante (líder, cifra clave,
  equipo, temporada) sin copiarla entera.
- Si el resultado está vacío o no responde la pregunta, dilo y sugiere por qué (temporada, nombre
  mal escrito, filtro de calificados).
- Usa markdown simple (negritas, listas). No incluyas código."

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

safe_eval_code <- function(code, sandbox_env) {
  # Defence in depth: none of these exist in the sandbox anyway.
  blacklist <- "\\b(system|system2|file|unlink|download\\.file|socket|setwd|eval|get|assign|environment|Sys\\.[a-z]+)\\s*\\("
  if (grepl(blacklist, code, perl = TRUE)) stop("Código inseguro detectado.", call. = FALSE)
  eval(parse(text = code), envir = sandbox_env)
}

# ======================================================================
#  Extracción y limpieza del código del modelo
# ======================================================================

extract_r_code <- function(txt) {
  m <- regmatches(txt, regexec("```+[ \t]*(?:[rR])?[^\n]*\n([\\s\\S]*?)```", txt, perl = TRUE))[[1]]
  if (length(m) < 2) return(NULL)
  trimws(m[2])
}

# Assignments are allowed (the sandbox is throwaway); only package loading
# is removed.
sanitize_code <- function(code) {
  code <- gsub("(library|require|requireNamespace)\\([^\\)]*\\)", "", code)
  code <- gsub("\n{2,}", "\n", code)
  trimws(code)
}

# Printed result for the model and for the table bubble.
format_chat_result <- function(result, max_rows = 25) {
  if (is.data.frame(result)) {
    total <- nrow(result)
    shown <- utils::head(as.data.frame(result), max_rows)
    txt <- paste(utils::capture.output(print(shown, row.names = FALSE)), collapse = "\n")
    if (total > max_rows) txt <- paste0(txt, "\n… (", total, " filas en total, se muestran ", max_rows, ")")
    if (total == 0) txt <- "(0 filas)"
    return(txt)
  }
  paste(utils::capture.output(print(result)), collapse = "\n")
}

# ======================================================================
#  generate_llm_reply(): 1) plan/código  2) ejecución  3) redacción
# ======================================================================

wants_code_request <- function(user_msg) {
  grepl(
    "c[oó]digo|\\bcode\\b|script|en r\\b|c[oó]mo (lo )?hago en r|mu[eé]strame.*c[oó]digo|ens[eé][nñ]ame.*c[oó]digo",
    tolower(user_msg)
  )
}

generate_llm_reply <- function(user_msg, datasets) {
  wants_code <- wants_code_request(user_msg)

  # Optional embeddings index (off unless data/rag_embeddings.rds exists)
  rag_text <- tryCatch({
    chunks <- rag_retrieve(user_msg, k = 5)
    if (length(chunks)) paste(paste0("- ", chunks), collapse = "\n")
  }, error = function(e) NULL)

  # 1. Plan: code for data questions, direct text for concept questions
  plan_msgs <- list(
    list(role = "system", content = chat_plan_prompt(datasets, rag_text)),
    list(role = "user",   content = user_msg)
  )
  plan <- openai_chat(plan_msgs)
  code <- extract_r_code(plan)
  if (is.null(code)) return(list(text = trimws(plan), table_text = NULL, code = NULL))

  # 2. Run in the sandbox; on error, give the model one chance to fix it
  code <- sanitize_code(code)
  result <- tryCatch(safe_eval_code(code, make_sandbox_env(datasets)), error = function(e) e)
  if (inherits(result, "error")) {
    message("Código del asistente falló: ", conditionMessage(result))
    fix_msgs <- c(plan_msgs, list(
      list(role = "assistant", content = plan),
      list(role = "user", content = paste0(
        "El código falló con este error:\n", conditionMessage(result),
        "\nDevuelve SOLO un bloque ```r corregido.")))
    )
    fixed <- extract_r_code(openai_chat(fix_msgs))
    if (!is.null(fixed)) {
      code <- sanitize_code(fixed)
      result <- tryCatch(safe_eval_code(code, make_sandbox_env(datasets)), error = function(e) e)
    }
  }
  message("Código del asistente:\n", code)

  if (inherits(result, "error")) {
    return(list(
      text = paste0("No pude calcular la respuesta con los datos de la app (",
                    conditionMessage(result), "). Intenta reformular la pregunta."),
      table_text = NULL,
      code = if (wants_code) code else NULL
    ))
  }

  # 3. Write the answer from the real result
  table_text <- format_chat_result(result)
  answer <- openai_chat(list(
    list(role = "system", content = CHAT_ANSWER_PROMPT),
    list(role = "user", content = paste0(
      "Pregunta: ", user_msg,
      "\n\nCódigo ejecutado:\n", code,
      "\n\nResultado:\n", table_text))
  ))

  text <- trimws(answer)
  if (wants_code) text <- paste0(text, "\n\n```r\n", code, "\n```")
  list(text = text, table_text = table_text, code = if (wants_code) code else NULL)
}

# ======================================================================
#  Render seguro de mensajes
# ======================================================================

# Markdown from the model as HTML, with any raw HTML neutralised: the text is
# escaped first, so no tag survives; entities inside code spans get escaped
# twice by commonmark and are restored; links other than http(s) are dropped.
chat_markdown_html <- function(text) {
  html <- commonmark::markdown_html(htmltools::htmlEscape(text), extensions = TRUE)
  html <- gsub("&amp;(lt|gt|amp);", "&\\1;", html)
  html <- gsub('href="(?!https?://)[^"]*"', 'href="#"', html, perl = TRUE)
  HTML(html)
}

chat_bubble <- function(msg) {
  role <- if (identical(msg$role, "user")) "user" else "assistant"
  kind <- msg$kind %||% "text"
  body <- switch(kind,
    md    = chat_markdown_html(msg$text),
    table = tags$pre(msg$text),          # tags escape their text
    msg$text
  )
  div(class = paste("lmb-bubble", role, if (kind == "md") "md"), body)
}

# ======================================================================
#  UI: chatbot tipo burbujas
# ======================================================================

chatbotUI <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      id = ns("chat-container"),
      div(class = "lmb-chat-box", uiOutput(ns("chat_history"))),

      div(
        class = "lmb-chat-suggest",
        actionButton(ns("sug1"), "Top 5 HR en 2024",       class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("sug2"), "Líder de HR 2023",       class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("sug3"), "Más ponches 2023",       class = "btn btn-outline-primary btn-sm"),
        actionButton(ns("sug4"), "wOBA líderes 2024",      class = "btn btn-outline-primary btn-sm")
      ),

      div(
        class = "lmb-chat-input",
        textAreaInput(
          ns("msg"), NULL,
          placeholder = "Escribe tu pregunta aquí...",
          width = "100%", rows = 2
        ),
        actionButton(ns("send"), "Enviar", class = "btn btn-primary")
      )
    )
  )
}

# ======================================================================
#  SERVER: chatbot
# ======================================================================

chatbotServer <- function(id, datasets) {
  moduleServer(id, function(input, output, session) {
    history <- reactiveVal(list())
    add_msg <- function(role, text, kind = "text") {
      history(append(history(), list(list(role = role, text = text, kind = kind))))
    }

    output$chat_history <- renderUI({
      msgs <- history()
      if (length(msgs) == 0) {
        return(div(class = "lmb-bubble assistant",
                   "¡Hola! Soy el asistente de la LMB. Pregúntame por líderes, pitchers, wOBA y más."))
      }
      tagList(lapply(msgs, chat_bubble))
    })

    observeEvent(input$sug1, updateTextAreaInput(session, "msg", value = "Top 5 HR en 2024"))
    observeEvent(input$sug2, updateTextAreaInput(session, "msg", value = "¿Quién fue el líder de HR en 2023?"))
    observeEvent(input$sug3, updateTextAreaInput(session, "msg", value = "Top 5 en ponches de 2023"))
    observeEvent(input$sug4, updateTextAreaInput(session, "msg", value = "Top 10 wOBA en 2024"))

    throttled <- shiny::throttle(reactive(input$send), 1200)

    observeEvent(throttled(), {
      req(input$msg)
      user_msg <- input$msg
      add_msg("user", user_msg)
      updateTextAreaInput(session, "msg", value = "")

      reply <- tryCatch(
        generate_llm_reply(user_msg, datasets),
        error = function(e) list(text = paste0("⚠️ ", conditionMessage(e)), table_text = NULL)
      )

      if (!is.null(reply$text) && nzchar(reply$text)) add_msg("assistant", reply$text, "md")
      if (!is.null(reply$table_text)) add_msg("assistant", reply$table_text, "table")
    })
  })
}
