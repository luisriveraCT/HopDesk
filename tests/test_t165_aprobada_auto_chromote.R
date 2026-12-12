# =============================================================================
# tests/test_t165_aprobada_auto_chromote.R
# T165 §1 in a real headless Chrome at Luis's screen (1293 x 632 CSS px), over
# tests/helpers/requisiciones_fixture_app.R with REQ_APROBACION=1 and
# REQ_AUTO=1 (approvals turned on AFTER the seed), as "jefe" (admin, approves).
# A requisition from before the switch reads «Aprobada» in the list, the
# detail's stage chip says why on hover, and its detail explains it with no decision buttons;
# one created after still waits («Por aprobar»). Luis turned approvals on in
# prod and found no button: this is what he should have seen.
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t165_aprobada_auto_chromote.R
# =============================================================================
cat("=== test_t165_aprobada_auto_chromote ===\n\n")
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
js_txt <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)
# The text (and the title attributes) of the list row whose text contains `titulo`.
fila <- function(titulo) ev(sprintf("(function(){ var f = Array.from(document.querySelectorAll('#%s tr')).find(function(r){ return r.innerText.indexOf(%s) >= 0; });
   if (!f) return null; return f.innerText + ' | ' + Array.from(f.querySelectorAll('[title]')).map(function(e){ return e.getAttribute('title'); }).join(' | '); })()",
   T, js_txt(titulo)))
abrir <- function(titulo) {
  ev(sprintf("(function(){ var f = Array.from(document.querySelectorAll('#%s tr')).find(function(r){ return r.innerText.indexOf(%s) >= 0; });
     if (!f) return 0; var x = f.querySelector('[data-accion=\"detalle\"]'); if (x) x.click(); return 1; })()", T, js_txt(titulo)))
  espera(function() modal_abierto() && isTRUE(ev("!!document.querySelector('.modal.show .hdreq-aprob')")), 15)
}

ok("0 la app de prueba arranca como jefe (aprobación encendida después de la siembra)", local({
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "admin", REQ_USUARIO = "jefe", REQ_APROBACION = "1", REQ_AUTO = "1"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value',
                                        repo), 38996L, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate("http://127.0.0.1:38996", wait_ = TRUE))
  espera(function() length(visibles()) >= 4L, 90)
}))
ok("1 la anterior (Extintores) se lee «Aprobada» en la lista", local({
  t <- fila("Extintores"); !is.null(t) && grepl("Aprobada", t, fixed = TRUE) && !grepl("Por aprobar", t, fixed = TRUE)
}))
ok("2 la creada después (Laptop) sigue «Por aprobar», sin esa ayuda", local({
  t <- fila("Laptop para el almac"); !is.null(t) && grepl("Por aprobar", t, fixed = TRUE) && !grepl("automáticamente", t, fixed = TRUE)
}))
ok("3 el detalle de Extintores explica por qué", abrir("Extintores") && local({
  x <- ev("document.querySelector('.modal.show .hdreq-aprob').innerText")
  grepl("Aprobada automáticamente", x, fixed = TRUE) && grepl("cuando la aprobación de requisiciones no estaba encendida", x, fixed = TRUE) &&
    # the stage chip in the header says it on hover
    any(grepl("Aprobada automáticamente", unlist(ev("Array.from(document.querySelectorAll('.modal.show .hdt-ins[title]')).map(function(e){ return e.getAttribute('title'); })")), fixed = TRUE))
}))
Sys.sleep(0.5); foto("t165_aprobada_auto_detalle.png")
ok("4 sin botones de decisión ni cuadro de motivo (no hay nada que decidir)",
   isTRUE(ev("!document.getElementById('req-apr_aprobar') && !document.getElementById('req-apr_devolver') && !document.getElementById('req-apr_comentario')")))
ok("5 1293 x 632: sin scroll horizontal", sin_scroll_h())
cerrar_todo()

cat(sprintf("
=== results: %d passed, %d failed ===
", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
