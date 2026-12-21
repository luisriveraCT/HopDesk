# Políticas de pago: «adelantar» es una fecha ANTERIOR (más cerca de hoy) y
# «atrasar» una POSTERIOR (Luis, 2026-12-18). La app lo decía al revés:
# forward («siguiente día válido», una fecha posterior) salía «Adelantar» y
# backward «Retroceder». Solo cambian las palabras; los valores forward /
# backward y la lógica (R/policy_engine.R) no cambian. Las cadenas pasan por
# i18n (es y en). Pasivos usa el mismo editor (+ Nueva política en el
# asistente monta .politica_editor_logica / .policy_editor_form).
#   1. las llaves en es y en, con el texto que pidió Luis
#   2. la etiqueta de la lista: forward = Atrasar, backward = Adelantar
#   3. el formulario: el radio forward dice «Atrasar (siguiente día válido)»
#      y backward «Adelantar (día válido anterior)»; en inglés, Move later /
#      Move earlier
#   4. la pista del desplazamiento: positivo = atrasar, negativo = adelantar
#   5. ninguna de esas palabras queda escrita a mano en settings_policies.R
# Contra-prueba: en 4c04646f fallan 1, 2, 3, 4 y 5.
# Run from the repo root: Rscript tests/test_politicas_adelantar.R
cat("=== test_politicas_adelantar ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages({ library(shiny) })
`%||%` <- function(a, b) if (!is.null(a) && !all(is.na(a))) a else b
source("R/i18n.R")
hd_numero_input <- function(id, label, ...) shiny::textInput(id, label)   # the form's numeric input, out of its file
suppressMessages(source("R/settings/settings_policies.R"))
es <- i18n_dict("es"); en <- i18n_dict("en")
P <- "tablas.ajustes.politicas."
esperado <- list(
  mover_atrasar          = c("Atrasar", "Move later"),
  mover_adelantar        = c("Adelantar", "Move earlier"),
  mover_atrasar_opcion   = c("Atrasar (siguiente día válido)", "Move later (next valid day)"),
  mover_adelantar_opcion = c("Adelantar (día válido anterior)", "Move earlier (previous valid day)"),
  desplazar_signo        = c("(positivo = atrasar, negativo = adelantar)", "(positive = later, negative = earlier)"))

# ── 1. Las llaves ────────────────────────────────────────────────────────────
for (k in names(esperado))
  ok(sprintf("1 %s en es y en", k),
     identical(es[[paste0(P, k)]], esperado[[k]][1]) && identical(en[[paste0(P, k)]], esperado[[k]][2]))
ok("1 dia_no_valido en es y en", nzchar(es[[paste0(P, "dia_no_valido")]] %||% "") && nzchar(en[[paste0(P, "dia_no_valido")]] %||% ""))

# ── 2. La etiqueta de la lista ───────────────────────────────────────────────
ok("2.1 forward (siguiente día válido) = Atrasar", identical(.policy_roll_label("forward"), "Atrasar"))
ok("2.2 backward (día válido anterior) = Adelantar", identical(.policy_roll_label("backward"), "Adelantar"))
ok("2.3 sin dirección guardada = forward = Atrasar (el valor por omisión no cambia)", identical(.policy_roll_label(NULL), "Atrasar"))

# ── 3. El formulario ─────────────────────────────────────────────────────────
# The radio's label for one value, from the rendered form.
etiqueta_de <- function(html, valor) {
  m <- regmatches(html, regexpr(sprintf('value="%s"[^>]*/>\\s*<span>[^<]*</span>', valor), html))
  if (!length(m)) return(NA_character_)
  sub(".*<span>([^<]*)</span>$", "\\1", m)
}
forma <- function() as.character(.policy_editor_form(list(type = "weekdays", roll_direction = "forward"), is_new = FALSE))
h <- forma()
ok("3.1 el radio forward dice «Atrasar (siguiente día válido)»", identical(etiqueta_de(h, "forward"), esperado$mover_atrasar_opcion[1]))
ok("3.2 el radio backward dice «Adelantar (día válido anterior)»", identical(etiqueta_de(h, "backward"), esperado$mover_adelantar_opcion[1]))
ok("3.3 el título del radio sale del diccionario", grepl(es[[paste0(P, "dia_no_valido")]], h, fixed = TRUE))
h_en <- local({ old <- options(hopdesk.idioma = "en"); on.exit(options(old)); forma() })
ok("3.4 en inglés: Move later (next valid day) / Move earlier (previous valid day)",
   is.character(h_en) && !is.na(h_en) &&
     identical(etiqueta_de(h_en, "forward"), esperado$mover_atrasar_opcion[2]) &&
     identical(etiqueta_de(h_en, "backward"), esperado$mover_adelantar_opcion[2]))

# ── 4. La pista del desplazamiento ───────────────────────────────────────────
hp <- as.character(.policy_params_ui("offset_days", list(n = 5L, unit = "naturales")))
ok("4.1 «(positivo = atrasar, negativo = adelantar)»", grepl(esperado$desplazar_signo[1], hp, fixed = TRUE))
ok("4.2 «Días a desplazar» sale del diccionario", grepl(es[[paste0(P, "dias_desplazar")]], hp, fixed = TRUE))

# ── 5. Nada escrito a mano ───────────────────────────────────────────────────
src <- readLines("R/settings/settings_policies.R", encoding = "UTF-8")
codigo <- gsub("tr\\(\"[^\"]*\"", "tr(", src[!grepl("^\\s*#", src)])   # the keys' names may say it
ok("5 settings_policies.R no escribe a mano Adelantar / Atrasar / Retroceder / retrasar ni «día no válido»",
   !any(grepl("\"[^\"]*(Adelantar|Atrasar|Retroceder|adelantar|atrasar|retrasar|día no válido|Días a desplazar)[^\"]*\"", codigo)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
