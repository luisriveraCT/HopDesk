# =============================================================================
# tests/test_t138_aprobacion_chromote.R
# T138 F1 in a real headless Chrome, at Luis's screen (1293 x 632 CSS px),
# against tests/helpers/requisiciones_fixture_app.R with REQ_APROBACION=1
# (approvals on; "dani" has one requisition por aprobar and one devuelta):
#   A. as "jefe" (admin, approves): the badges, no horizontal scroll, the
#      approval block with its three buttons inside the detail, Devolver asks
#      to confirm, and the confirmation writes (the row becomes Devuelta);
#   B. as "dani" (compras, the requester): no decision buttons on their own,
#      "Mandar otra vez a aprobar" on the returned one with the comment shown.
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t138_aprobacion_chromote.R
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

# ── A. The approver ──────────────────────────────────────────────────────────
ok("A.0 la app de prueba arranca como jefe (admin) y pinta la lista", arrancar("admin", "jefe", 38993L))
Sys.sleep(0.5); foto("t138_lista_jefe.png")
ok("A.1 1293 x 632: sin scroll horizontal con las insignias nuevas", sin_scroll_h())
ok("A.2 se ven «Por aprobar» y «Devuelta» en la lista", grepl("Por aprobar", texto()) && grepl("Devuelta", texto()))
ok("A.3 el detalle de la por aprobar muestra el bloque de aprobación", abrir("Laptop para el almacén"))
Sys.sleep(0.4); foto("t138_detalle_jefe.png")
ok("A.4 tres botones: Aprobar, Devolver y Rechazar",
   isTRUE(ev("['req-apr_aprobar','req-apr_devolver','req-apr_rechazar'].every(function(i){ var x = document.getElementById(i); return x && x.offsetParent !== null; })")))
ok("A.5 el bloque cabe a lo ancho del modal",
   isTRUE(ev("(function(){ var a = document.querySelector('.modal.show .hdreq-aprob'); return a.scrollWidth <= a.clientWidth + 1; })()")))
ok("A.6 los botones quedan dentro de la ventana (alto 632)",
   isTRUE(ev("(function(){ var r = document.getElementById('req-apr_rechazar').getBoundingClientRect(); return r.bottom <= window.innerHeight + 1 && r.right <= window.innerWidth + 1; })()")))
ev("document.getElementById('req-apr_devolver').click(); 0")
ok("A.7 Devolver primero pide confirmar", espera(function() isTRUE(ev("!!document.getElementById('req-apr_confirmar')")), 10))
foto("t138_confirmar_jefe.png")
ev("(function(){ var t = document.getElementById('req-apr_comentario'); t.value = 'Agrega el modelo y la garantía.'; t.dispatchEvent(new Event('change', {bubbles:true})); t.dispatchEvent(new Event('input', {bubbles:true})); return 0; })()")
Sys.sleep(0.6)
ev("document.getElementById('req-apr_confirmar').click(); 0")
ok("A.8 al confirmar se cierra el detalle", espera(function() !modal_abierto(), 15))
ok("A.9 la requisición pasa a «Devuelta» en la lista",
   espera(function() isTRUE(ev(sprintf("Array.from(document.querySelectorAll('#%s tr')).some(function(r){ return r.innerText.indexOf('Laptop para el almacén') >= 0 && r.innerText.indexOf('Devuelta') >= 0; })", T))), 20))
cerrar_todo()

# ── B. The requester ─────────────────────────────────────────────────────────
ok("B.0 la app de prueba arranca como dani (compras)", arrancar("compras", "dani", 38994L))
ok("B.1 en su devuelta: el comentario del aprobador y «Mandar otra vez a aprobar»", abrir("Uniformes de invierno") &&
     grepl("Falta la cotización firmada", ev("document.querySelector('.modal.show .hdreq-aprob').innerText"), fixed = TRUE) &&
     isTRUE(ev("!!document.getElementById('req-apr_reenviar')")))
Sys.sleep(0.4); foto("t138_devuelta_dani.png")
ok("B.2 sin botones de decisión en lo suyo", isTRUE(ev("!document.getElementById('req-apr_aprobar')")))
ok("B.3 1293 x 632: sin scroll horizontal con el detalle abierto", sin_scroll_h())
ok("B.4 ningún botón convierte en pago", isTRUE(ev("document.querySelectorAll('[data-accion=\"provision\"], .hdt-prov').length === 0")))
cerrar_todo()

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
