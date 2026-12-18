# Assistant: prompt context, sandbox, two-step reply and safe rendering.
# OpenAI is never called: openai_chat() is mocked.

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

# Replaces openai_chat() in the global env (where setup.R sources the app)
# for the calling test; local_mocked_bindings() needs a package.
local_mock_chat <- function(fn, env = parent.frame()) {
  old <- get("openai_chat", envir = globalenv())
  assign("openai_chat", fn, envir = globalenv())
  withr::defer(assign("openai_chat", old, envir = globalenv()), envir = env)
}

test_that("the plan prompt carries season, Gold rules, team catalog and glossary", {
  p <- chat_plan_prompt(chat_ds())
  expect_match(p, "temporada 2024", fixed = TRUE)
  expect_match(p, "UNA FILA POR JUGADOR, EQUIPO Y TEMPORADA", fixed = TRUE)
  expect_match(p, "team_id 434: Potros de Tijuana [TIJ] 2005-2006; Bravos de Leon [LEO] 2007-2013", fixed = TRUE)
  expect_match(p, "- wOBA: Weighted On-Base Average", fixed = TRUE)
  expect_match(p, "- hitting (4 filas): Year, PlayerId", fixed = TRUE)
  expect_no_match(p, "CONTEXTO ADICIONAL")
})

test_that("the real team catalog lists reused abbreviations under their own team_id", {
  cat <- get_team_catalog()
  expect_named(cat, c("team_id", "full_name", "abbreviation", "first_year", "last_year"))
  expect_gt(length(unique(cat$team_id[cat$abbreviation == "TIJ"])), 1)
})

test_that("the sandbox runs typical dplyr code, assignments included", {
  sb <- make_sandbox_env(chat_ds())
  r <- safe_eval_code('
    tot <- hitting %>% filter(Year == "2024" & team_id %in% c(5010, 532)) %>%
      group_by(PlayerId, Name) %>% summarise(HR = sum(HR), equipos = n(), .groups = "drop")
    tot %>% arrange(desc(HR))', sb)
  expect_equal(r$HR, 25)
  expect_equal(r$equipos, 2)
  expect_equal(nrow(safe_eval_code("hitting %>% filter(!is.na(HR), (HR > 12) | Name == 'Ana') %>% count(Year)", sb)), 2)
})

test_that("the sandbox has no way out", {
  sb <- make_sandbox_env(chat_ds())
  expect_error(safe_eval_code('system("ls")', sb), "inseguro")
  expect_error(safe_eval_code("readLines('x')", sb), "could not find")
  expect_error(safe_eval_code("base::readLines('x')", sb), "could not find")
})

test_that("code extraction and sanitizing keep multi-line pipes intact", {
  txt <- "Claro:\n```r\nlibrary(dplyr)\nres <- hitting %>%\n  filter(Year == \"2024\")\nres\n```\nlisto"
  code <- sanitize_code(extract_r_code(txt))
  expect_equal(code, "res <- hitting %>%\n  filter(Year == \"2024\")\nres")
  expect_null(extract_r_code("sin código"))
})

test_that("data questions are answered from the executed result, in two steps", {
  calls <- list()
  replies <- c("```r\nhitting %>% filter(Year == \"2024\") %>% arrange(desc(HR)) %>% select(Name, HR) %>% head(1)\n```",
               "El líder fue **Beto** con 20 HR.")
  local_mock_chat(function(messages, ...) {
    calls[[length(calls) + 1]] <<- messages
    replies[[length(calls)]]
  })

  r <- generate_llm_reply("¿Quién lideró en HR en 2024?", chat_ds())
  expect_length(calls, 2)
  expect_match(calls[[2]][[2]]$content, "Beto 20", fixed = TRUE)   # step 2 sees the real result
  expect_equal(r$text, "El líder fue **Beto** con 20 HR.")
  expect_match(r$table_text, "Beto")
  expect_null(r$code)
})

test_that("a failing query gets one fix attempt; code is shown only on request", {
  replies <- c("```r\nhitting %>% filter(Yr == 2024)\n```",
               "```r\nhitting %>% filter(Year == \"2023\") %>% select(Name, HR)\n```",
               "Caro conectó 30.")
  i <- 0
  local_mock_chat(function(messages, ...) { i <<- i + 1; replies[[i]] })
  r <- generate_llm_reply("muéstrame el código para los HR de 2023", chat_ds())
  expect_equal(i, 3)
  expect_match(r$text, "Caro conectó 30.\n\n```r\nhitting %>% filter(Year == \"2023\")", fixed = TRUE)
})

test_that("concept questions are answered directly, without running code", {
  i <- 0
  local_mock_chat(function(messages, ...) { i <<- i + 1; "wOBA pondera cada forma de llegar a base." })
  r <- generate_llm_reply("¿Qué es wOBA?", chat_ds())
  expect_equal(i, 1)
  expect_null(r$table_text)
})

test_that("messages render markdown but never raw HTML", {
  h <- as.character(chat_markdown_html(
    "**hola** <script>alert(1)</script> <img src=x onerror=alert(1)> [a](javascript:alert(1)) [b](https://x.mx?a=1&b=2)\n\n```r\nx <- a && b\n```"))
  expect_match(h, "<strong>hola</strong>", fixed = TRUE)
  expect_no_match(h, "<script|<img")
  expect_match(h, "&lt;script&gt;", fixed = TRUE)
  expect_match(h, 'href="#"', fixed = TRUE)
  expect_match(h, 'href="https://x.mx?a=1&amp;b=2"', fixed = TRUE)
  expect_match(h, "x &lt;- a &amp;&amp; b", fixed = TRUE)

  user <- as.character(chat_bubble(list(role = "user", text = "<b>yo</b>")))
  expect_match(user, "&lt;b&gt;yo&lt;/b&gt;", fixed = TRUE)
  tbl <- as.character(chat_bubble(list(role = "assistant", text = "<i>x</i>", kind = "table")))
  expect_match(tbl, "<pre>&lt;i&gt;x&lt;/i&gt;</pre>", fixed = TRUE)
})

test_that("OpenAI errors become clear Spanish messages", {
  quota <- '{"error":{"type":"insufficient_quota","code":"credit_balance_exhausted"}}'
  expect_match(openai_error_message(429, quota), "no tiene créditos")
  expect_match(openai_error_message(429, '{"error":{"type":"requests","code":"rate_limit_exceeded"}}'), "limitando")
  expect_match(openai_error_message(401, "{}"), "no es válida")
})
