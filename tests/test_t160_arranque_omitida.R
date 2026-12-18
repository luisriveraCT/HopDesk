# =============================================================================
# tests/test_t160_arranque_omitida.R
# T160: tests/helpers/arranque_app.R's own lines never vanish inside
# suppressMessages(). A write the app makes there (bump_sync_version's
# sync_versions.rds, the bus seal) used message() for its "[ARRANQUE]
# escritura omitida" line, so the tests that demand ZERO voided writes
# (test_t136 V4, the T15) could pass blind.
#   1. the harness's voided write, called inside suppressMessages(), still
#      leaves its line on stderr, with the same format as before;
#   2. (T181) every message() call in the harness, counted from the parse
#      data, is one of TWO named exceptions with their reason (the start
#      line, at the top level, which nothing wraps; ARR_MODO = vacio's 404,
#      which imitates aws.s3) -- not only the "[ARRANQUE]" lines: the setwd
#      tracer said "[SETWD]" with message() and slipped through;
#   2b. counter-proof: the harness with the old tracer fails check 2 and
#      names its line, while the old "[ARRANQUE]" grep let it pass;
#   3. counter-proof: the old message() line, same call, leaves nothing --
#      what this test would not catch if it were blind.
# Run from project root:  Rscript tests/test_t160_arranque_omitida.R
# =============================================================================
cat("=== test_t160_arranque_omitida ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
ARR <- "tests/helpers/arranque_app.R"
ex <- parse(ARR, keep.source = FALSE, encoding = "UTF-8")
# The harness's voided write, alone (the file starts the whole app).
h <- new.env()
h$`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
for (e in ex) if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
                  as.character(e[[2]]) %in% c(".arr_linea", ".arr_omitida", "escritura_403")) eval(e, envir = h)
# What reaches stderr (and the message stream) while `expr` runs.
lo_que_sale <- function(expr) {
  tf <- tempfile(); con <- file(tf, open = "wt")
  sink(con, type = "message")
  on.exit({ sink(type = "message"); close(con) })
  force(expr)
  sink(type = "message"); close(con); on.exit()
  readLines(tf, warn = FALSE, encoding = "UTF-8")
}
ok("0 arranque_app.R defines .arr_linea and .arr_omitida (normal mode: escritura_403 FALSE here)",
   is.function(h$.arr_linea) && is.function(h$.arr_omitida) && identical(h$escritura_403, FALSE))
escribe <- h$.arr_omitida("s3saveRDS")
x <- lo_que_sale(suppressMessages(escribe(list(a = 1), object = "networks/sync_versions.rds", bucket = "antiguedad-rds-dev")))
ok("1 una escritura dentro de suppressMessages() deja su línea «omitida», con el formato de siempre",
   identical(x, "[ARRANQUE] escritura omitida s3saveRDS networks/sync_versions.rds"))
# Named first: test_aislar_global_guardian reads call heads and trips on f(...)(...).
pone <- h$.arr_omitida("put_object")
x2 <- lo_que_sale(suppressMessages(pone("archivo", "networks/x.bin")))
ok("1b sin object= nombrado, la llave es el segundo argumento (como antes)",
   identical(x2, "[ARRANQUE] escritura omitida put_object networks/x.bin"))
h$escritura_403 <- TRUE   # Velocidad's 403 mode: the write fails, and its line shows too
x3 <- lo_que_sale(suppressMessages(tryCatch(escribe(list(), object = "networks/sync_versions.rds"),
                                            http_403 = function(e) NULL)))
h$escritura_403 <- FALSE
ok("1c modo 403: la escritura negada, dentro de suppressMessages(), también deja su línea",
   identical(x3, "[ARRANQUE] escritura negada s3saveRDS networks/sync_versions.rds"))
txt <- readLines(ARR, warn = FALSE, encoding = "UTF-8")
# T181: every message() of the harness, from the parse data -- whatever its
# prefix. Only these two may stay, each found by its text, each exactly once.
MESSAGE_PERMITIDOS <- c(
  "[ARRANQUE] app.R from" = "the start line: top level of the harness, nothing wraps it in suppressMessages()",
  "Client error: (404) Not Found (ARR_MODO = vacio)" = "ARR_MODO = vacio's 404 HEAD says what aws.s3 says on a 404, and the app silences it on purpose")
# One row per message() call: its line and the call's text.
llamadas_message <- function(lineas) {
  pd <- utils::getParseData(parse(text = lineas, keep.source = TRUE, encoding = "UTF-8"))
  nombre <- pd$id[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "message"]
  llamada <- pd$parent[match(pd$parent[match(nombre, pd$id)], pd$id)]   # name -> its expr -> the call
  data.frame(linea = pd$line1[match(llamada, pd$id)],
             texto = vapply(llamada, function(i) utils::getParseText(pd, i), ""), stringsAsFactors = FALSE)
}
message_fuera <- function(lineas) {
  m <- llamadas_message(lineas)
  permitida <- vapply(m$texto, function(t) any(vapply(names(MESSAGE_PERMITIDOS), grepl, logical(1), x = t, fixed = TRUE)), logical(1))
  m$linea[!permitida]
}
cada_permitida <- function(lineas) {
  m <- llamadas_message(lineas)
  vapply(names(MESSAGE_PERMITIDOS), function(p) sum(grepl(p, m$texto, fixed = TRUE)), integer(1))
}
fuera <- message_fuera(txt)
ok(sprintf("2 cada message() del arnés es una de las 2 excepciones con motivo, cada una una vez (las demás líneas, con cat() a stderr)%s",
           if (length(fuera)) paste0(" -- líneas ", paste(fuera, collapse = ", ")) else ""),
   identical(fuera, integer(0)) && all(cada_permitida(txt) == 1L) && all(nzchar(MESSAGE_PERMITIDOS)))
# 2b: the harness with the old setwd tracer (message() with "[SETWD]").
mut <- sub("tracer = quote(cat(", "tracer = quote(message(", txt, fixed = TRUE)
linea_mut <- which(mut != txt)
viejo_malas <- setdiff(grep('message\\((sprintf\\()?"\\[ARRANQUE\\]', mut), grep('message\\(sprintf\\("\\[ARRANQUE\\] app.R from', mut))
ok(sprintf("2b contraprueba: con el trazador viejo (message «[SETWD]», línea %s) el chequeo 2 falla y la nombra; el grep viejo de [ARRANQUE] la dejaba pasar",
           paste(linea_mut, collapse = ",")),
   length(linea_mut) == 1L && identical(message_fuera(mut), linea_mut) && identical(viejo_malas, integer(0)))
vieja <- function(nombre) function(...) {
  a <- list(...); llave <- a$object %||% if (length(a) >= 2L) a[[2]] else "?"
  message(sprintf("[ARRANQUE] escritura omitida %s %s", nombre, if (is.character(llave)) llave[1] else "?"))
  invisible(TRUE)
}
environment(vieja) <- h
ok("3 contraprueba: la línea vieja con message(), en la misma llamada, no deja nada (lo que la prueba 1 atrapa)",
   identical(lo_que_sale(suppressMessages(vieja("s3saveRDS")(list(), object = "networks/sync_versions.rds"))), character(0)))

# -- The T15's accepted writes (ACEPTADAS_T15, test_arranque_app_chromote) --
T15 <- "tests/test_arranque_app_chromote.R"
t <- new.env()
for (e in parse(T15, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && as.character(e[[2]]) %in% c("ACEPTADAS_T15", "t15_no_aceptadas")) eval(e, envir = t)
linea <- function(k, fn = "s3saveRDS") sprintf("[ARRANQUE] escritura omitida %s %s", fn, k)
# PEND164: the market and FX caches (seen until TANDA105) are no longer accepted;
# the harness does not fetch them, and the T15 of d518d675 made none.
mercado <- c("hd-admin/mercado/bce.rds", "hd-admin/mercado/tasas.rds", "hd-admin/fx/banxico_divisas.rds", "hd-admin/fx/banxico_fix.rds")
vistas <- c("networks/sync_versions.rds", "hd-admin/sync_versions.rds", "networks/forecasting_metrics.rds",
            "hd-admin/forecasting_sources.rds", "networks/forecasting_subscriptions.rds", "networks/app_audit.rds",
            "networks/pagos_generados.rds", "networks/preferencias.rds",
            # 2026-12-18: the Pasivos refresh, once dev has networks' pasivos (EJD4 rehearsal)
            "networks/pasivos_provisions.rds", "networks/pasivos_audit.rds")
ok("4 ACEPTADAS_T15: cada patrón con su motivo, y ninguno de mercado o FX (PEND164)",
   length(t$ACEPTADAS_T15) == 6L && all(nzchar(trimws(t$ACEPTADAS_T15))) &&
     !any(grepl("mercado|fx", names(t$ACEPTADAS_T15), fixed = FALSE)))
ok("5 las escrituras que la T15 vio (rama y base, 2026-12-09) están aceptadas, también por put_object; las de mercado y FX ya no",
   identical(t$t15_no_aceptadas(c(linea(vistas), linea("hd-admin/forecasting_metrics.rds", "put_object"), "otra línea")), character(0)) &&
     identical(unname(t$t15_no_aceptadas(c(linea(mercado), linea("networks/app_audit.rds")))), mercado))
ok("6 mutante: una escritura nueva que nadie previó NO está aceptada (la T15 falla y la nombra)",
   identical(t$t15_no_aceptadas(c(linea("networks/bancos_movimientos.rds"), linea("networks/app_audit.rds"))), "networks/bancos_movimientos.rds") &&
     identical(t$t15_no_aceptadas(linea("networks/fx/otra.rds")), "networks/fx/otra.rds"))
ok("6b mutante: de Pasivos solo se aceptan provisions y audit; liabilities, modifiers o un parecido no",
   identical(unname(t$t15_no_aceptadas(linea(c("networks/pasivos_liabilities.rds", "networks/pasivos_modifiers.rds",
                                                "networks/pasivos_provisions.rds.bak", "networks/x/pasivos_audit.rds")))),
             c("networks/pasivos_liabilities.rds", "networks/pasivos_modifiers.rds",
               "networks/pasivos_provisions.rds.bak", "networks/x/pasivos_audit.rds")))
txt15 <- paste(readLines(T15, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("7 la T15 hace fallar la sesión si hay escrituras no aceptadas (ok() sobre t15_no_aceptadas(escrituras))",
   grepl("fuera <- t15_no_aceptadas(escrituras)", txt15, fixed = TRUE) && grepl("!length(fuera))", txt15, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
