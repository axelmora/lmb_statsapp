# Assistant (ellmer + shinychat): prompt, sandbox, tools, memory trimming,
# error messages and the module server. OpenAI is never called.

chat_ds <- function() {
  list(
    hitting = data.frame(Year = c("2024", "2024", "2024", "2023"),
                         PlayerId = c(1, 1, 2, 3), Name = c("Ana", "Ana", "Beto", "Caro"),
                         Team = c("TIJ", "MEX", "MTY", "TIJ"), team_id = c(5010, 532, 562, 5010),
                         HR = c(10, 15, 20, 30), Qualified = "YES"),
    teams = data.frame(team_id = c(434, 434, 5010), full_name = c("Potros de Tijuana", "Bravos de Leon", "Toros de Tijuana"),
                       abbreviation = c("TIJ", "LEO", "TIJ"), first_year = c(2005, 2007, 2014),
                       last_year = c(2006, 2013, 2026))
  )
}

tool_value <- function(x) if (S7::S7_inherits(x, ellmer::ContentToolResult)) x@value else x

test_that("the system prompt carries season, tools, Gold rules, team catalog and glossary", {
  p <- chat_system_prompt(chat_ds())
  expect_match(p, "de la temporada 2023 a la 2024", fixed = TRUE)
  expect_match(p, "Liga Mexicana de Béisbol (LMB)", fixed = TRUE)
  expect_match(p, "`lideres`", fixed = TRUE)
  expect_match(p, "Nunca deduzcas cifras de un equipo a partir de sus jugadores", fixed = TRUE)
  expect_match(p, "Nunca presentes totales de carrera", fixed = TRUE)
  expect_match(p, "No uses LaTeX", fixed = TRUE)
  expect_match(p, "UNA FILA POR JUGADOR, EQUIPO Y TEMPORADA", fixed = TRUE)
  expect_match(p, "team_id 434: Potros de Tijuana [TIJ] 2005-2006; Bravos de Leon [LEO] 2007-2013", fixed = TRUE)
  expect_match(p, "- wOBA: Weighted On-Base Average", fixed = TRUE)
  expect_match(p, "- hitting (4 filas): Year, PlayerId", fixed = TRUE)
})

test_that("the ETL glossary is parsed into stat rows and prompt rules", {
  g <- get_stats_glossary()
  skip_if(is.null(g), "data/static/glosario_stats.md is missing")
  expect_gt(nrow(g$stats), 100)
  wrc <- find_stat_definition("wRC+", g)
  expect_equal(nrow(wrc), 1)
  expect_match(wrc$calculo, "ParkAdj", fixed = TRUE)
  expect_equal(nrow(find_stat_definition("`K%`", g)), 2)            # bateo and pitcheo
  expect_true("1B" %in% unlist(find_stat_definition("1B", g)$keys))  # a row listing several columns
  expect_match(paste(find_stat_definition("reemplazo", g)$stat, collapse = " "), "Replacement", fixed = TRUE)
  expect_equal(nrow(find_stat_definition("no existe", g)), 0)
  expect_null(get_stats_glossary(tempfile()))

  rules <- chat_etl_rules_text(g)
  expect_match(rules, "PA ≥ 2.7 × nGames", fixed = TRUE)
  expect_match(rules, "`BB/K` va ×100", fixed = TRUE)
  expect_match(rules, "nGames = Juegos por equipo en la temporada", fixed = TRUE)
  expect_match(rules, "no inventes una razón", fixed = TRUE)

  # A formula brings the definitions of its terms, once, from its own section
  ref <- chat_referenced_terms(find_stat_definition("mWAR", g), g)
  expect_true(all(c("RAA9", "dRPW", "rpL", "RpW") %in% unlist(ref$keys)))
  r <- chat_referenced_terms(find_stat_definition("wRC+", g), g)
  expect_false(any(duplicated(unlist(r$keys))))
  expect_true(all(grepl("Bateo|Constantes", r$section)))
  expect_no_match(rules, "Columnas de control", fixed = TRUE)
  expect_no_match(rules, "gold.", fixed = TRUE)             # the model wrote code against gold.player_hitting
  expect_match(rules, "Bateo — tabla `hitting`", fixed = TRUE)
  expect_equal(chat_etl_rules_text(NULL), "")
})

test_that("the real team catalog lists reused abbreviations under their own team_id", {
  cat <- get_team_catalog()
  expect_named(cat, c("team_id", "full_name", "abbreviation", "first_year", "last_year"))
  expect_gt(length(unique(cat$team_id[cat$abbreviation == "TIJ"])), 1)
})

test_that("the sandbox runs typical dplyr code, assignments included", {
  sb <- make_sandbox_env(chat_ds())
  r <- safe_eval_code('
    library(dplyr)
    tot <- hitting %>% filter(Year == "2024" & team_id %in% c(5010, 532)) %>%
      group_by(PlayerId, Name) %>% summarise(HR = sum(HR), equipos = n(), .groups = "drop")
    tot %>% arrange(desc(HR))', sb)
  expect_equal(r$HR, 25)
  expect_equal(r$equipos, 2)
  expect_equal(nrow(safe_eval_code("hitting %>% filter(!is.na(HR), (HR > 12) | Name == 'Ana') %>% count(Year)", sb)), 2)
})

test_that("summarise() in the sandbox drops groups, so a top-n is global", {
  # The model wrote this for the all-time HR leader; with groups kept,
  # slice_head() returned one row per player and the answer was wrong.
  sb <- make_sandbox_env(chat_ds())
  r <- safe_eval_code("hitting %>% group_by(PlayerId, Name) %>% summarise(HR = sum(HR)) %>%
                       arrange(desc(HR)) %>% slice_head(n = 1)", sb)
  expect_equal(nrow(r), 1)
  expect_equal(r$Name, "Caro")
  expect_false(dplyr::is_grouped_df(safe_eval_code('hitting %>% group_by(Year) %>% summarise(n = n(), .groups = "keep")', sb)))
  expect_no_match(format_chat_result(dplyr::group_by(chat_ds()$hitting, Year)), "Groups", fixed = TRUE)
})

test_that("the sandbox has no way out and stops slow code", {
  sb <- make_sandbox_env(chat_ds())
  expect_error(safe_eval_code('system("ls")', sb), "inseguro")
  expect_equal(nrow(safe_eval_code("library(dplyr) %>% hitting", sb)), 4)
  expect_error(safe_eval_code("readLines('x')", sb), "could not find")
  expect_error(safe_eval_code("base::readLines('x')", sb), "could not find")
  # R-level work (as in dplyr) checks the limit; Sys.sleep() on macOS does not.
  slow <- make_sandbox_env(list(lento = function() { x <- 0; for (i in 1:5e8) x <- x + i; x }))
  expect_error(safe_eval_code("lento()", slow, seconds = 0.5), "time limit")
})

test_that("tool results are capped markdown tables", {
  df <- data.frame(Name = letters, HR = 1:26)
  txt <- format_chat_result(df, max_rows = 5)
  expect_match(txt, "|Name | HR|", fixed = TRUE)
  expect_match(txt, "(26 filas en total; se muestran 5)", fixed = TRUE)
  expect_equal(format_chat_result(df[0, ]), "(0 filas)")
})

test_that("tools answer from Gold with the app's own logic", {
  tools <- chat_tools(get_chatbot_datasets())
  tools <- setNames(tools, vapply(tools, function(t) t@name, character(1)))
  expect_setequal(names(tools), c("consultar_datos", "lideres", "buscar_jugador", "carrera_jugador",
                                  "temporadas_jugador", "equipos", "asistencia", "definicion", "standings"))

  hr <- tool_value(tools$lideres(tipo = "hitting", estadistica = "HR", temporada = "2024", n = 3))
  ref <- get_leaders("hitting", "HR", "2024", n = 3)
  expect_match(hr, ref$Name[1], fixed = TRUE)
  expect_match(hr, "| HR|", fixed = TRUE)
  expect_error(tools$lideres(tipo = "hitting", estadistica = "XYZ", temporada = "2024"), "Opciones: AVG")

  who <- tool_value(tools$buscar_jugador(nombre = ref$Name[1]))
  expect_match(who, as.character(ref$player_id[1]), fixed = TRUE)
  car <- tool_value(tools$carrera_jugador(player_id = ref$player_id[1], tipo = "hitting"))
  expect_match(car, "Years", fixed = TRUE)
  expect_match(tool_value(tools$standings(temporada = "2025")), "div_rank", fixed = TRUE)

  # One season of a player, not the career (the model used to mix them up)
  pid <- ref$player_id[1]
  line <- get_player_hitting(season = "2024")
  line <- line[line$PlayerId == pid, ]
  one <- tool_value(tools$temporadas_jugador(player_id = pid, tipo = "hitting", temporada = list("2024")))
  expect_match(one, "|2024 |", fixed = TRUE)
  expect_match(one, paste0("| ", line$HR[1], "|"), fixed = TRUE)
  expect_length(strsplit(one, "\n")[[1]], 2 + nrow(line))
  expect_error(tools$temporadas_jugador(player_id = pid, tipo = "hitting", temporada = "2020"), "Temporadas con datos")

  # Team stats: ERA sorts ascending by default, HR descending
  tp <- get_team_pitching(season = "2023")
  era <- tool_value(tools$equipos(tipo = "pitching", temporada = "2023", estadistica = "ERA", n = 1))
  expect_match(era, tp$Team[which.min(tp$ERA)], fixed = TRUE)
  th <- get_team_hitting(season = "2024")
  expect_match(tool_value(tools$equipos(tipo = "hitting", temporada = "2024", estadistica = "HR", n = 1)),
               th$Team[which.max(th$HR)], fixed = TRUE)
  expect_error(tools$equipos(tipo = "hitting", temporada = "2024", estadistica = "XYZ"), "Opciones")

  def <- tool_value(tools$definicion(termino = "wRC+"))
  expect_match(def, "ajustado por parque", fixed = TRUE)
  expect_no_match(def, "gold.", fixed = TRUE)
  expect_error(tools$definicion(termino = "zzz"), "no está en el glosario")

  att <- get_attendance("2025")
  expect_match(tool_value(tools$asistencia(temporada = "2025")), att$full_name[1], fixed = TRUE)
  expect_match(tool_value(tools$consultar_datos(codigo = 'teams %>% filter(team_id == 5010) %>% select(full_name)')),
               "Toros de Tijuana", fixed = TRUE)
  expect_error(tools$consultar_datos(codigo = "hitting %>% filter(Yr == 1)"), "Yr")
})

test_that("memory is trimmed only at a user question, never inside a tool exchange", {
  q <- function(x) ellmer::UserTurn(list(ellmer::ContentText(x)))
  a <- function(x) ellmer::AssistantTurn(list(ellmer::ContentText(x)))
  req <- ellmer::ContentToolRequest(id = "1", name = "lideres", arguments = list())
  tool_req <- ellmer::AssistantTurn(list(req))
  tool_res <- ellmer::UserTurn(list(ellmer::ContentToolResult(value = "x", request = req)))
  turns <- list(q("1"), tool_req, tool_res, a("r1"), q("2"), a("r2"))

  expect_length(chat_trim_turns(turns, max_turns = 10), 6)
  kept <- chat_trim_turns(turns, max_turns = 4)       # cut would land on tool_res: move to q("2")
  expect_length(kept, 2)
  expect_equal(kept[[1]]@contents[[1]]@text, "2")
})

test_that("provider errors become clear Spanish messages", {
  e <- function(m) simpleError(m)
  expect_match(chat_error_message(e("Request errored (insufficient_quota)\nYou have no credits remaining.")), "no tiene créditos")
  expect_match(chat_error_message(e("HTTP 401 Unauthorized. Incorrect API key provided")), "no es válida")
  expect_match(chat_error_message(e("HTTP 429 Too Many Requests: rate_limit_exceeded")), "limitando")
  expect_match(chat_error_message(e("Timeout was reached after 90000 ms")), "tardó demasiado")
  expect_match(chat_error_message(e("algo raro")), "No pude obtener")
})

test_that("a failing stream ends with the Spanish message instead of an error", {
  src <- coro::async_generator(function() {
    coro::yield("Hola")
    stop("Request errored (insufficient_quota)")
  })
  out <- character()
  done <- FALSE
  coro::async(function() {
    for (x in coro::await_each(chat_safe_stream(src()))) out <<- c(out, x)
    done <<- TRUE
  })()
  while (!done) later::run_now(0.05)
  expect_equal(out[1], "Hola")
  expect_match(out[2], "no tiene créditos")
})

test_that("greeting offers clickable suggestions, or explains a missing key", {
  expect_match(chat_greeting_md(has_key = TRUE), '<span class="suggestion">¿Qué es wOBA?</span>', fixed = TRUE)
  expect_match(chat_greeting_md(has_key = FALSE), "OPENAI_API_KEY", fixed = TRUE)
})

test_that("without an API key the module answers locally and never builds a client", {
  withr::local_envvar(OPENAI_API_KEY = "")
  testServer(chatbotServer, args = list(datasets = chat_ds()), {
    session$setInputs(chat_user_input = "hola")
    expect_null(client)
    expect_equal(asked(), 0L)
    session$setInputs(clear = 1)
  })
})
