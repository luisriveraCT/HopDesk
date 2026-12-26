# =============================================================================
# tests/test_asesor_api.R -- the advisor's request and tool loop
# (R/asesor_api.R, ASESOR_IA_paso1 §1-§3, §5.5, §8). The API is SIMULATED:
# .asesor_pedir() answers from a queue (tests/helpers/asesor_base.R) and
# .asesor_hijo() runs against httr2's mocked responses. No network, and the
# key is a fake one.
#   1  the body: every field §1.1 lists; never temperature/top_p/top_k,
#      budget_tokens, thinking disabled, a forced tool_choice or an
#      assistant prefill
#   2  the loop: one answer; two tools in parallel -> one user message with
#      both results; an invented tool is an error result and the loop goes
#      on; round 4 carries the closing text and a 5th tool_use is
#      «incompleta» with no tool run
#   3  every stop_reason that is not tool_use/end_turn: no tool runs (a
#      counter), the question is taken out whole
#   4  the cache prefix: each body's messages start with the previous body's,
#      byte for byte; system and tools identical in every body; thinking
#      blocks go back untouched
#   5  costs: summed per question; a fallback at the highest rate
#   6  HTTP errors: spend limit 429 = tope, 401/403 = autenticacion (stderr
#      line without the key), 5xx/timeout/connection = error
#   7  the §5.5 guardian over a whole conversation: no real name, RFC,
#      CLABE, email or UUID in any body; mutant without coding
#   8  the key: never in a body nor in printed output; read only in the child
#   9  the child (.asesor_hijo) with mocked HTTP: headers, retry on 529, no
#      retry on the spend limit, connection error
# Run from project root:  Rscript tests/test_asesor_api.R
# =============================================================================
cat("=== test_asesor_api ===\n\n")
source("tests/helpers/asesor_base.R")
J <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
TODAS <- ASESOR_HERRAMIENTAS$id
U <- usuario_de("finance"); CTX <- ctx_de("finance")
VACIO <- stats::setNames(list(), character())

# One question, as the module runs it, without Shiny.
pregunta <- function(conv, texto, cola, codificar = TRUE) {
  API$cola <- c(API$cola, cola)
  cod <- if (codificar) asesor_codificar_pregunta(texto, conv$tabla, CATALOGO)$texto else texto
  asesor_abrir_pregunta(conv, cod, HOY, "America/Mexico_City")
  corridas <- character()
  correr <- function(n, e) { corridas <<- c(corridas, n); asesor_correr_herramienta(n, e, conv$herramientas, U, CTX, conv$tabla) }
  repeat {
    r <- .asesor_recoger(.asesor_pedir(asesor_cuerpo_json(conv)))
    res <- asesor_procesar(conv, r, correr)
    if (!identical(res$paso, "llamar")) break
  }
  q <- conv$pregunta
  if (identical(res$resultado, "ok")) conv$preguntas <- conv$preguntas + 1L else asesor_revertir(conv)
  conv$pregunta <- NULL
  list(res = res, corridas = corridas, q = q, texto = if (!is.null(res$texto)) asesor_traducir(res$texto, conv$tabla))
}
cuerpos <- function() lapply(API$cuerpos, J)

cat("== 1. El cuerpo ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "¿Cuánto tengo en bancos?", list(resp_texto("Hola")))
b <- cuerpos()[[1]]
ok("1.1 modelo, max_tokens, pensamiento adaptativo, esfuerzo medium",
   identical(b$model, "claude-opus-5-5") && identical(b$max_tokens, 16000L) && identical(b$thinking, list(type = "adaptive")) &&
   identical(b$output_config$effort, "medium"))
ok("1.2 system fijo con cache_control; cache_control arriba; fallbacks default; tool_choice auto",
   identical(b$system[[1]]$text, ASESOR_SISTEMA) && identical(b$system[[1]]$cache_control$type, "ephemeral") &&
   identical(b$cache_control$type, "ephemeral") && identical(b$fallbacks, "default") && identical(b$tool_choice, list(type = "auto")))
ok("1.3 las 7 herramientas strict", length(b$tools) == 7L && all(vapply(b$tools, function(t) isTRUE(t$strict), logical(1))))
txt <- API$cuerpos[1]
ok("1.4 nada de lo que da 400", !grepl('"(temperature|top_p|top_k|budget_tokens|stop_sequences)"', txt) &&
     !grepl('"disabled"', txt) && !grepl('"tool_choice":\\{"type":"(any|tool|none)"', txt))
ok("1.5 la fecha va en el mensaje, no en el system", grepl("Hoy es 2026-12-23 (America/Mexico_City).", b$messages[[1]]$content[[1]]$text, fixed = TRUE) &&
     !grepl("2026", ASESOR_SISTEMA))
ok("1.6 respuesta simple: una llamada, resultado ok", API$llamadas == 1L && identical(x$res$resultado, "ok") && identical(x$texto, "Hola"))

cat("\n== 2. El ciclo ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "¿Cómo van bancos y pasivos?", list(
  resp_tools(bloque_tool("tu_1", "saldos_bancos"), bloque_tool("tu_2", "pasivos_proximos", list(dias = 30L))),
  resp_texto("En bancos NRS tiene **1,234,567 MXN**; C0001 no aparece.")))
cs <- cuerpos(); m2 <- cs[[2]]$messages
ok("2.1 dos herramientas en paralelo corren las dos", identical(x$corridas, c("saldos_bancos", "pasivos_proximos")) && API$llamadas == 2L)
ok("2.2 un solo mensaje user con los dos tool_result, ids iguales",
   length(m2) == 3L && identical(m2[[3]]$role, "user") && length(m2[[3]]$content) == 2L &&
   identical(vapply(m2[[3]]$content, function(b) b$tool_use_id, ""), c("tu_1", "tu_2")) &&
   all(vapply(m2[[3]]$content, function(b) identical(b$type, "tool_result") && is.null(b$is_error), logical(1))))
ok("2.3 la respuesta se traduce (C0001 al nombre real)", grepl(CONTRAPARTES$nombre[1], x$texto, fixed = TRUE) || !grepl("C0001", x$texto) ||
     is.null(asesor_valor(conv$tabla, "C0001")))
ok("2.4 herramientas de la pregunta para el log", identical(x$q$herramientas, c("saldos_bancos", "pasivos_proximos")) && x$q$rondas == 1L)
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(resp_tools(bloque_tool("tu_9", "borrar_todo")), resp_texto("No pude.")))
tr9 <- cuerpos()[[2]]$messages[[3]]$content[[1]]
ok("2.5 herramienta inventada: tool_result con is_error y el ciclo sigue", isTRUE(tr9$is_error) && identical(x$res$resultado, "ok") &&
     !length(x$corridas[x$corridas %in% TODAS]) && !"borrar_todo" %in% x$q$herramientas)
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
cola <- c(lapply(1:5, function(i) resp_tools(bloque_tool(sprintf("tu_%d", i), "hoy"))))
x <- pregunta(conv, "x", cola)
cs <- cuerpos(); ult <- cs[[5]]$messages; cierre <- ult[[length(ult)]]$content
ok("2.6 cuatro rondas: la cuarta lleva el texto de cierre", length(cs) == 5L &&
     identical(cierre[[length(cierre)]], list(type = "text", text = ASESOR_CIERRE_RONDAS)) &&
     !any(vapply(cs[[4]]$messages[[length(cs[[4]]$messages)]]$content, function(b) identical(b$type, "text"), logical(1))))
ok("2.7 un quinto tool_use: incompleta, sin correr herramientas", identical(x$res$resultado, "incompleta") && length(x$corridas) == 4L &&
     !length(conv$mensajes))

cat("\n== 3. stop_reason que no es tool_use ni end_turn ==\n")
for (sr in c("refusal", "max_tokens", "pause_turn", "model_context_window_exceeded", "schema_enforcement_failed", "stop_sequence", "algo_nuevo")) {
  api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
  pregunta(conv, "primera", list(resp_texto("ok")))
  antes <- asesor_json(conv$mensajes)
  x <- q(pregunta(conv, "segunda", list(respuesta(list(bloque_pensar(), bloque_tool("tu_x", "saldos_bancos")), sr))))
  esperado <- switch(sr, refusal = "rechazo", max_tokens = "incompleta", "error_api")
  ok(sprintf("3.%s -> %s, ninguna herramienta corre, la pregunta sale entera", sr, esperado),
     identical(x$res$resultado, esperado) && !length(x$corridas) && identical(asesor_json(conv$mensajes), antes) && conv$preguntas == 1L)
}
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(list(estado = 200L, cuerpo = "esto no es json", request_id = "r", error = NULL)))
ok("3.json 200 ilegible: error_api", identical(x$res$resultado, "error_api") && !length(conv$mensajes))
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(respuesta(list(bloque_texto("sin herramientas")), "tool_use")))
ok("3.tool_use sin bloques tool_use: error_api", identical(x$res$resultado, "error_api"))

cat("\n== 4. Prefijo de la cache ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x0 <- pregunta(conv, "¿Qué pagos tengo esta semana?", list(resp_tools(bloque_tool("a1", "pagos_semana")), resp_texto("Pagos: C0001.")))
q(pregunta(conv, "otra", list(respuesta(list(bloque_texto("no")), "refusal"))))
x0 <- pregunta(conv, "¿Y la cartera de Cliente Prueba Uno?", list(resp_tools(bloque_tool("b1", "cartera_vencida", list(contraparte = ""))),
                                                          resp_tools(bloque_tool("b2", "flujo_semanas"), bloque_tool("b3", "hoy")),
                                                          resp_texto("Listo.")))
cs <- cuerpos()
ok_cs <- cs[-3]   # the refused body is not part of the conversation that follows
es_prefijo <- function(a, b) length(a) <= length(b) && identical(asesor_json(a), asesor_json(b[seq_along(a)]))
ok("4.1 cada cuerpo empieza con los mensajes del anterior (sin el rechazado)",
   all(vapply(seq_len(length(ok_cs) - 1L), function(i) es_prefijo(ok_cs[[i]]$messages, ok_cs[[i + 1L]]$messages), logical(1))))
ok("4.2 el rechazado tambien partio del mismo prefijo", es_prefijo(cs[[2]]$messages, cs[[3]]$messages))
ok("4.3 system y tools identicos en todos los cuerpos",
   length(unique(vapply(cs, function(b) asesor_json(list(b$system, b$tools, b$tool_choice)), ""))) == 1L)
asis <- Filter(function(m) identical(m$role, "assistant"), cs[[length(cs)]]$messages)
ok("4.4 los bloques de pensamiento regresan intactos (firma)",
   all(vapply(asis, function(m) identical(m$content[[1]], bloque_pensar()), logical(1))) && length(asis) == 4L)

cat("\n== 5. Costos ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(resp_tools(bloque_tool("c1", "hoy"), usage = USO(entrada = 1e6, salida = 0)),
                              resp_texto("y", usage = USO(entrada = 0, salida = 1e5, lectura = 1e6))))
ok("5.1 la pregunta suma sus dos llamadas", abs(x$q$usd - (4 + 2 + 0.2)) < 1e-9 && x$q$uso$entrada == 1e6 && x$q$uso$lectura == 1e6 &&
     x$q$llamadas == 2L && !isTRUE(x$q$respaldo))
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(resp_texto("y", model = "claude-opus-4-8", usage = USO(entrada = 1e6, salida = 0))))
ok("5.2 respuesta del respaldo: marcada y a la tarifa alta", isTRUE(x$q$respaldo) && identical(x$q$modelo, "claude-opus-4-8") &&
     abs(x$q$usd - 5) < 1e-9)
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x <- pregunta(conv, "x", list(respuesta(list(bloque_texto("no")), "refusal", usage = USO(entrada = 1e6, salida = 0))))
ok("5.3 un rechazo tambien cuenta sus tokens", abs(x$q$usd - 4) < 1e-9)

cat("\n== 6. Errores HTTP ==\n")
err_de <- function(r) { api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
  salida <- utils::capture.output(x <- pregunta(conv, "x", list(r)), type = "message")
  list(res = x$res$resultado, salida = salida, conv = conv) }
e <- err_de(resp_error(429L, '{"type":"error","error":{"type":"rate_limit_error","message":"m","details":{"error_code":"enforced_spend_limit_reached"}}}'))
ok("6.1 429 de limite de gasto: tope", identical(e$res, "tope") && !length(e$conv$mensajes))
ok("6.2 429 comun: error_api", identical(err_de(resp_error(429L))$res, "error_api"))
e <- err_de(resp_error(401L))
ok("6.3 401: error_autenticacion; stderr dice autenticacion y el request_id, sin la llave",
   identical(e$res, "error_autenticacion") && any(grepl("[ASESOR] autenticacion estado=401 request_id=req_err", e$salida, fixed = TRUE)) &&
     !any(grepl(ASESOR_LLAVE_FALSA, e$salida, fixed = TRUE)))
ok("6.4 403 igual", identical(err_de(resp_error(403L))$res, "error_autenticacion"))
e <- err_de(resp_error(500L))
ok("6.5 500: error_api con linea de estado", identical(e$res, "error_api") && any(grepl("estado=500", e$salida)))
ok("6.6 400: error_api", identical(err_de(resp_error(400L))$res, "error_api"))
ok("6.7 tiempo agotado: error_tiempo", identical(err_de(list(estado = NA_integer_, error = "tiempo"))$res, "error_tiempo"))
ok("6.8 sin conexion: error_api", identical(err_de(list(estado = NA_integer_, error = "conexion"))$res, "error_api"))
ok("6.9 .asesor_recoger: un hijo que murio sin resultado es conexion", {
  falso <- list(is_alive = function() FALSE, get_result = function() stop("murio"))
  r <- q(.asesor_recoger(list(job = falso, t0 = Sys.time()))); identical(r$error, "conexion")
})
ok("6.10 .asesor_recoger: vivo pasado el tope se mata y es tiempo; vivo dentro, NULL", {
  muerto <- FALSE
  vivo <- list(is_alive = function() TRUE, kill = function() muerto <<- TRUE)
  is.null(.asesor_recoger(list(job = vivo, t0 = Sys.time()))) &&
    identical(.asesor_recoger(list(job = vivo, t0 = Sys.time() - ASESOR_HIJO_TOPE_SEG - 1))$error, "tiempo") && muerto
})

cat("\n== 7. Guardian: ningun dato real sale ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
entrada_de <- function(id) switch(id, pasivos_proximos = list(dias = 30L), cartera_vencida = , cuentas_por_pagar = list(contraparte = ""), VACIO)
for (i in seq_along(TODAS)) {
  id <- TODAS[i]
  pregunta(conv, tr(paste0("comun.asesor.arranque.", id)), list(resp_tools(bloque_tool(sprintf("g%d", i), id, entrada_de(id))), resp_texto("C0001 y R0001.")))
}
x0 <- pregunta(conv, paste("¿Cuánto me debe", CONTRAPARTES$nombre[5], "RFC", CONTRAPARTES$rfc[5], "y Grupo Imaginario Delta?"),
         list(resp_tools(bloque_tool("g8", "cartera_vencida", list(contraparte = "C0001"))), resp_texto("Ok.")))
x0 <- pregunta(conv, paste("Paga a la CLABE", CLABE, "avisa a", CORREO, "por el folio", UUID, "de Aceros Ficticios del Bajio SA de CV"),
         list(resp_texto("Ok.")))
ok("7.1 conversacion completa (7 de arranque + nombres, RFC, CLABE, correo, UUID): cero datos reales en los cuerpos",
   API$llamadas == 17L && !length(datos_reales_en(API$cuerpos)), paste(datos_reales_en(API$cuerpos), collapse = ", "))
ok("7.2 pero si salieron codigos y montos (no es un cuerpo vacio)", any(grepl("C000[0-9]", API$cuerpos)) && any(grepl("1234567", API$cuerpos)))
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
x0 <- pregunta(conv, paste("Paga a", CONTRAPARTES$nombre[1], "CLABE", CLABE), list(resp_texto("Ok.")), codificar = FALSE)
ok("7.3 mutante: sin codificar la pregunta, el guardian encuentra el nombre y la CLABE", length(datos_reales_en(API$cuerpos)) >= 2L)

cat("\n== 8. La llave ==\n")
api_reiniciar(); conv <- asesor_conversacion_nueva(TODAS)
todo <- utils::capture.output(utils::capture.output(
  pregunta(conv, "¿Cómo viene el flujo?", list(resp_tools(bloque_tool("k1", "flujo_semanas")), resp_error(401L))), type = "message"))
ok("8.1 la llave no esta en ningun cuerpo ni en lo impreso", !any(grepl(ASESOR_LLAVE_FALSA, c(API$cuerpos, todo), fixed = TRUE)))
fuentes <- unlist(lapply(list.files("R", "^asesor_.*[.]R$", full.names = TRUE), function(f) paste(basename(f), readLines(f, encoding = "UTF-8"))))
# Each advisor's profile names its key's variable (asesor_perfil()); the value
# is read only in the child, into the redacted header, and everywhere else
# only asked for with nzchar().
sin_coment <- fuentes[!grepl("^\\S+ +#", fuentes)]
gets <- grep("Sys.getenv\\(", sin_coment, value = TRUE)
ok("8.2 la llave solo se lee en el hijo (con .redact) y se pregunta con nzchar en los candados",
   length(gets) >= 3L && all(grepl("nzchar\\(Sys.getenv\\(", gets) | grepl("^asesor_api.R .*Sys.getenv\\(var_llave\\)", gets)) &&
     sum(grepl("Sys.getenv\\(var_llave\\)", gets)) == 1L &&
     any(grepl("asesor_api.R .*`x-api-key` = llave,", sin_coment)) && any(grepl('.redact = "x-api-key"', sin_coment, fixed = TRUE)) &&
     any(grepl("asesor_module.R .*nzchar\\(Sys.getenv\\(\"ANTHROPIC_API_KEY\"\\)\\)", gets)) &&
     any(grepl("asesor_staff_contexto.R .*nzchar\\(Sys.getenv\\(ASESOR_STAFF_VAR_LLAVE\\)\\)", gets)), paste(gets, collapse = "\n"))
ok("8.3 la URL de la API solo la usa .asesor_pedir", sum(grepl("ASESOR_URL", fuentes)) == 2L)
ok("8.4 nada en R/asesor_*.R imprime un cuerpo o una peticion",
   !any(grepl("(print|cat|message)\\((cuerpo_json|req|cuerpo)\\b", fuentes)))

cat("\n== 9. El hijo, con HTTP simulado ==\n")
vistas <- list()
mock_de <- function(...) { resps <- list(...); i <- 0L
  function(req) { i <<- i + 1L; vistas[[length(vistas) + 1L]] <<- req; resps[[min(i, length(resps))]] } }
r200 <- httr2::response(200L, headers = list(`content-type` = "application/json", `request-id` = "req_ok"),
                        body = charToRaw('{"stop_reason":"end_turn"}'))
r529 <- httr2::response(529L, headers = list(`retry-after` = "0", `content-type` = "application/json"),
                        body = charToRaw('{"type":"error","error":{"type":"overloaded_error"}}'))
r429g <- httr2::response(429L, headers = list(`retry-after` = "0", `content-type` = "application/json"),
                         body = charToRaw('{"type":"error","error":{"type":"rate_limit_error","details":{"error_code":"enforced_spend_limit_reached"}}}'))
hijo <- function() .asesor_hijo('{"model":"x"}', ASESOR_URL, ASESOR_VERSION_API, ASESOR_BETA, 5)
vistas <- list(); r <- httr2::with_mocked_responses(mock_de(r200), hijo())
ok("9.1 200: estado, cuerpo y request_id", identical(r$estado, 200L) && identical(r$request_id, "req_ok") && grepl("end_turn", r$cuerpo) &&
     length(vistas) == 1L)
rq <- .asesor_hijo('{"model":"x"}', ASESOR_URL, ASESOR_VERSION_API, ASESOR_BETA, 5, solo_peticion = TRUE)
d <- rq$body$data; if (is.raw(d)) d <- rawToChar(d)
ok("9.2 encabezados: version y beta; la URL; el cuerpo tal cual",
   identical(rq$headers$`anthropic-version`, ASESOR_VERSION_API) && identical(rq$headers$`anthropic-beta`, ASESOR_BETA) &&
     identical(rq$url, ASESOR_URL) && identical(d, '{"model":"x"}'))
imp <- utils::capture.output(print(rq))
ok("9.3 la llave va en x-api-key pero imprimir la peticion no la muestra",
   any(grepl("x-api-key", imp)) && !any(grepl(ASESOR_LLAVE_FALSA, imp, fixed = TRUE)))
pol <- rq$policies
ok("9.4 reintento: 3 intentos, 20 s; transitorio 429/500/504/529",
   identical(pol$retry_max_tries, 3) && identical(pol$retry_max_wait, 20) &&
     all(vapply(c(429L, 500L, 504L, 529L), function(s) isTRUE(pol$retry_is_transient(httr2::response(s))), logical(1))) &&
     !any(vapply(c(400L, 401L, 403L, 200L), function(s) isTRUE(pol$retry_is_transient(httr2::response(s))), logical(1))))
ok("9.5 429 de limite de gasto: no es transitorio (no se reintenta)", isTRUE(pol$retry_is_transient(r529)) && !isTRUE(pol$retry_is_transient(r429g)))
vistas <- list(); r <- httr2::with_mocked_responses(mock_de(r429g), hijo())
ok("9.6 errores HTTP regresan como estado, no como excepcion", identical(r$estado, 429L) && grepl("enforced_spend_limit_reached", r$cuerpo))
r <- q(httr2::with_mocked_responses(function(req) stop("sin red"), hijo()))
ok("9.7 error de conexion: estado NA y «conexion»", is.na(r$estado) && identical(r$error, "conexion"))
ok("9.8 el hijo no llama nada de HopDesk (callr lo corre con otro entorno global)", {
  g <- codetools::findGlobals(.asesor_hijo, merge = FALSE)
  !length(g$variables) && all(vapply(g$functions, exists, logical(1), envir = baseenv(), inherits = FALSE))
})

cat("\n== 10. El hijo de verdad (callr), contra un puerto local cerrado ==\n")
real <- new.env(); sys.source("R/asesor_api.R", envir = real)
real$ASESOR_URL <- "http://127.0.0.1:9/v1/messages"; real$ASESOR_TIMEOUT_SEG <- 5
environment(real$.asesor_pedir) <- real
p <- real$.asesor_pedir('{"model":"x"}')
fin <- Sys.time() + 60; r <- NULL
while (is.null(r) && Sys.time() < fin) { Sys.sleep(0.3); r <- q(.asesor_recoger(p)) }
ok("10.1 el proceso hijo arranca, no toca la red de fuera y regresa «conexion»", is.list(r) && is.na(r$estado) && identical(r$error, "conexion"))
ok("10.2 el hijo ya termino", !p$job$is_alive())

terminar_prueba("test_asesor_api")
