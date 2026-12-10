# =============================================================================
# tests/test_t165a_comentario_chromote.R
# T165a in a real headless Chrome at Luis's screen (1293 x 632 CSS px), over
# tests/helpers/requisiciones_fixture_app.R with REQ_APROBACION=1, as "jefe"
# (admin, approves), in a REAL approver's order: TYPE the reason first (with
# the keyboard, Input.insertText), PRESS Devolver after. The confirmation
# redraws the block; the box must come back with the text, and confirming
# must write the return (before T165a it answered "el comentario es
# obligatorio" -- found in the T164 walkthrough).
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t165a_comentario_chromote.R
# =============================================================================
cat("=== test_t138_aprobacion_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("REQ_CAPTURAS", "")
T <- "req-t-hdt"
app <- NULL; b <- NULL
cerrar_todo <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); b <<- NULL; app <<- NULL }
on.exit(cerrar_todo(), add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  invisible(b$screenshot(file.path(capturas, nombre), show = FALSE))
}
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1 && document.body.scrollWidth <= document.body.clientWidth + 1")
visibles <- function() unlist(ev(sprintf("(HDT.estado('%s')||{visibles:[]}).visibles", T)))
modal_abierto <- function() isTRUE(ev("!!document.querySelector('.modal.show')"))
texto <- function() ev("document.body.innerText")
# Opens the detail of the row whose text contains `titulo` (its ℹ button).
abrir <- function(titulo) {
  ev(sprintf("(function(){ var f = Array.from(document.querySelectorAll('#%s tr')).find(function(r){ return r.innerText.indexOf(%s) >= 0; });
     if (!f) return 0; var x = f.querySelector('[data-accion=\"detalle\"]'); if (x) x.click(); return 1; })()", T,
     jsonlite::toJSON(titulo, auto_unbox = TRUE)))
  espera(function() modal_abierto() && isTRUE(ev("!!document.querySelector('.modal.show .hdreq-aprob')")), 15)
}
arrancar <- function(nivel, usuario, puerto) {
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "%s", REQ_USUARIO = "%s", REQ_APROBACION = "1"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value',
                                        nivel, usuario, repo), puerto, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE))
  espera(function() length(visibles()) >= 4L, 90)
}

MOTIVO <- "Agrega el modelo y la garantia."
caja <- function() ev("(function(){ var t = document.getElementById('req-apr_comentario'); return t ? t.value : null; })()")
ok("0 la app de prueba arranca como jefe (admin) y pinta la lista", arrancar("admin", "jefe", 38995L))
ok("1 abre el detalle de la por aprobar", abrir("Laptop para el almac"))
ev("document.getElementById('req-apr_comentario').focus(); 0")
invisible(b$Input$insertText(text = MOTIVO)); Sys.sleep(1)
ok("2 el motivo quedó escrito en el cuadro", identical(caja(), MOTIVO))
ev("document.getElementById('req-apr_devolver').click(); 0")
ok("3 Devolver pide confirmar", espera(function() isTRUE(ev("!!document.getElementById('req-apr_confirmar')")), 10))
Sys.sleep(0.5); foto("t165a_confirmar_con_motivo.png")
ok("4 en la confirmación el cuadro conserva el motivo", identical(caja(), MOTIVO))
ev("document.getElementById('req-apr_confirmar').click(); 0")
ok("5 al confirmar se cierra el detalle (sin «comentario obligatorio»)", espera(function() !modal_abierto(), 15) &&
     !grepl("obligatorio", ev("Array.from(document.querySelectorAll('.shiny-notification')).map(function(n){return n.innerText;}).join(' ')"), fixed = TRUE))
ok("6 la requisición pasa a «Devuelta» en la lista",
   espera(function() isTRUE(ev(sprintf("Array.from(document.querySelectorAll('#%s tr')).some(function(r){ return r.innerText.indexOf('Laptop para el almac') >= 0 && r.innerText.indexOf('Devuelta') >= 0; })", T))), 20))
ok("7 al abrirla otra vez, el motivo guardado sale en su historial y el cuadro no está", abrir("Laptop para el almac") &&
     grepl(MOTIVO, ev("document.querySelector('.modal.show .hdreq-aprob').innerText"), fixed = TRUE) && is.null(caja()))
ok("8 1293 x 632: sin scroll horizontal", sin_scroll_h())
cerrar_todo()

cat(sprintf("
=== results: %d passed, %d failed ===
", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
