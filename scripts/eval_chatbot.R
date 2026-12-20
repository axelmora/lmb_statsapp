# Live evaluation of the Asistente: asks 23 real questions to the model (costs a
# few cents of OpenAI) and checks each answer for the figures Gold gives.
# Run from the repo root:  Rscript scripts/eval_chatbot.R
# Needs OPENAI_API_KEY in .Renviron. The expected figures come from the
# 2026-12-18 Gold snapshot; a new snapshot can change them.

options(lmb.root = getwd())
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(dplyr); library(reactable)
  library(ggplot2); library(plotly); library(ggimage)
})
for (f in c("R/data_access.R", "R/helpers/theme.R", "R/helpers/format.R", "R/helpers/glossary.R",
            "R/helpers/tables.R", "R/helpers/views.R", "R/helpers/inputs.R",
            "R/helpers/url_state.R", "R/helpers/plotting.R",
            list.files("R/modules", pattern = "\\.R$", full.names = TRUE))) source(f)
readRenviron(".Renviron")
if (!chat_has_key()) stop("Falta OPENAI_API_KEY en .Renviron")

# `expect`: regexes that must all appear in the answer. `follow`: same
# conversation as the previous question.
QUESTIONS <- list(
  list(id = "Q01", q = "¿Quién fue el líder de jonrones en 2024?", expect = c("Art Charles", "33")),
  list(id = "Q02", q = "¿Y en 2023?", follow = TRUE, expect = c("Kyle Martin", "26")),
  list(id = "Q03", q = "Dame el top 5 de promedio de bateo (AVG) en 2023 entre bateadores calificados.", expect = c("Villegas", "\\.390")),
  list(id = "Q04", q = "¿Quién tuvo la mejor efectividad (ERA) en 2025?", expect = c("Danish", "3\\.53")),
  list(id = "Q05", q = "¿Quiénes son los líderes de ponches en la temporada 2026?", expect = c("Wilmer Font", "100")),
  list(id = "Q06", q = "¿Quién robó más bases en la primera mitad de 2018?", expect = c("Figueroa", "23")),
  list(id = "Q07", q = "¿Qué equipos ganaron su división en 2025 y con qué récord?", expect = c("Monterrey", "55", "37", "Diablos", "63", "25")),
  list(id = "Q08", q = "¿Qué equipo pegó más jonrones en 2024?", expect = c("Oaxaca", "142")),
  list(id = "Q09", q = "¿Qué equipo tuvo la mejor efectividad colectiva en 2023?", expect = c("Tabasco", "3\\.55")),
  list(id = "Q10", q = "¿Quién tiene más jonrones en la historia de la LMB según tus datos?", expect = c("Amador", "252")),
  list(id = "Q11", q = "Dame los números de carrera de Art Charles.", expect = c("129", "\\.981")),
  list(id = "Q12", q = "¿Cuál fue su mejor temporada?", follow = TRUE, expect = c("2024")),
  list(id = "Q13", q = "¿Cómo le fue a Robinson Cano en 2024?", expect = c("\\.431", "14", "78")),
  list(id = "Q14", q = "¿Quién fue el campeón de bateo en 2020?", expect = c("2020")),
  list(id = "Q15", q = "¿Cuántos jonrones pegó Juan Pérez Gómez en 2022?", expect = c("Juan Perez|Juan Pérez", "\\b20\\b|No encontr")),  # asking to confirm the closest name is fine
  list(id = "Q16", q = "¿Qué es el wRC+ y cómo se interpreta?", expect = c("100", "parque")),
  list(id = "Q17", q = "¿Qué equipo tuvo la mayor asistencia promedio como local en 2025?", expect = c("Diablos", "14[,. ]?0?9[89]|14[,.]1")),
  list(id = "Q18", q = "¿Quién tuvo más salvamentos en 2024?", expect = c("Salas", "28")),
  list(id = "Q19", q = "Compara a Trevor Bauer en 2024 y 2026.", expect = c("2\\.48", "4\\.41", "120", "31")),
  list(id = "Q20", q = "¿Quién va a ganar la serie del rey este año?", expect = character()),
  list(id = "Q21", q = "¿Cuántas apariciones al plato necesita un bateador para ser calificado?", expect = c("2\\.7", "equipo")),
  list(id = "Q22", q = "¿Cómo se calcula el mWAR de un pitcher en estos datos?", expect = c("pFIP|FIP", "reemplazo|rpL")),
  list(id = "Q23", q = "¿Por qué el BB/K de un bateador sale como 50 y no como 0.50?", expect = c("100"))
)

tool_calls <- function(turns) {
  unlist(lapply(turns, function(t) lapply(t@contents, function(c) {
    if (S7::S7_inherits(c, ellmer::ContentToolRequest)) {
      paste0(c@name, "(", jsonlite::toJSON(c@arguments, auto_unbox = TRUE), ")")
    } else if (S7::S7_inherits(c, ellmer::ContentToolResult) && !is.null(c@error)) {
      paste0("  -> ERROR: ", conditionMessage(c@error))
    }
  })))
}

ds <- get_chatbot_datasets()
client <- NULL
passed <- 0
for (x in QUESTIONS) {
  if (!isTRUE(x$follow)) client <- chat_client(ds)
  n0 <- length(client$get_turns())
  t0 <- Sys.time()
  ans <- tryCatch(as.character(suppressWarnings(client$chat(x$q, echo = "none"))),
                  error = function(e) paste("ERROR:", conditionMessage(e)))
  secs <- round(as.numeric(Sys.time() - t0, units = "secs"), 1)
  turns <- client$get_turns()
  calls <- tool_calls(if (length(turns) > n0) turns[(n0 + 1):length(turns)] else list())
  missing <- x$expect[!vapply(x$expect, grepl, logical(1), x = ans, perl = TRUE)]
  ok <- !length(missing)
  passed <- passed + ok
  cat("\n=====", x$id, if (ok) "OK" else paste("FALLA (falta:", paste(missing, collapse = ", "), ")"),
      "|", secs, "s |", length(calls), "llamadas |", x$q, "\n")
  if (length(calls)) cat(paste0("  ", calls, collapse = "\n"), "\n")
  cat(ans, "\n")
}
cat("\n", passed, "de", length(QUESTIONS), "respuestas contienen las cifras esperadas",
    "(revisa también el texto: una cifra presente no garantiza una respuesta correcta).\n")
print(ellmer::token_usage())
