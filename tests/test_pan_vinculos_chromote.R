# =============================================================================
# tests/test_pan_vinculos_chromote.R
# Luis (2026-12-18): Panorama's Hoy cards open the exact place. In the REAL
# app (tests/helpers/arranque_app.R: dev bucket, every S3 write voided), in a
# real headless Chrome, signed in as the test client user (Panorama is home):
#   1  «Por pagar hoy» opens the Calendar on Pagos (#cal_ap_wrapper shown,
#      #cal_ar_wrapper hidden)
#   2  back on Panorama, «Por cobrar hoy» opens it on Cobros
#   3  no R error in the app's output
# ARR_RAIZ=<checkout> runs it against that checkout's app (origin/master: 1
# fails, the card only opened the Calendar on whatever ledger it was on).
# Run from project root:  Rscript --vanilla tests/test_pan_vinculos_chromote.R
# =============================================================================
cat("=== test_pan_vinculos_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS en .Renviron.local.\n     Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(r)
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
raiz <- Sys.getenv("ARR_RAIZ", repo)
PORT <- 39041L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
dentro <- function() isTRUE(tryCatch(ev("(function(){ var f = document.getElementById('auth-user_id');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
cargada <- function() dentro() && isTRUE(tryCatch(ev("(function(){ var o = document.getElementById('hopdesk-loading');
  return (!o || o.style.display === 'none' || o.classList.contains('hld-fadeout')) && document.readyState === 'complete'; })()"),
  error = function(e) FALSE))
activa <- function() tryCatch(ev("(function(){ var a = document.querySelector('.navbar .nav-link.active'); return a ? a.getAttribute('data-value') : ''; })()"),
                              error = function(e) "")
visible <- function(id) isTRUE(tryCatch(ev(sprintf("(function(){ var e = document.getElementById('%s'); return !!e && e.offsetParent !== null; })()", id)),
                                        error = function(e) FALSE))
# The card for that place, by its title: the Calendar's on master, the destino here.
TITULO_JS <- "(function(t){ var cs = Array.from(document.querySelectorAll('.pan-hoy [onclick]'));
  var c = cs.find(function(x){ return x.textContent.indexOf(t) >= 0; }); if (!c) return 'no hay tarjeta ' + t; c.click(); return 'ok'; })(%s)"

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                     raiz, repo), PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5)
ev("document.getElementById('auth-go_auth').click(); true")
poll_until(function() cargada() || length(errores()) > 0L, timeout_s = 300, interval_s = 1)
ok("entró y terminó de cargar", cargada())
poll_until(function() identical(activa(), "PAN"), timeout_s = 30, interval_s = 1)
ok("está en Panorama (su inicio)", identical(activa(), "PAN"))
poll_until(function() isTRUE(tryCatch(ev("document.querySelectorAll('.pan-hoy [onclick]').length >= 2"), error = function(e) FALSE)),
           timeout_s = 60, interval_s = 1)

pagar   <- jsonlite::toJSON(jsonlite::fromJSON(file.path(raiz, "www/i18n/es.json"))[["panorama.hoy.por_pagar"]], auto_unbox = TRUE)
cobrar  <- jsonlite::toJSON(jsonlite::fromJSON(file.path(raiz, "www/i18n/es.json"))[["panorama.hoy.por_cobrar"]], auto_unbox = TRUE)

# Start from Cobros on the Calendar, so "Pagos" can only come from the card.
ev("Shiny.setInputValue('cal_ledger_toggle', 'AR', {priority: 'event'}); true"); Sys.sleep(1)
r <- ev(sprintf(TITULO_JS, pagar))
poll_until(function() identical(activa(), "CAL") && visible("cal_ap_wrapper"), timeout_s = 20, interval_s = 0.5)
ok(sprintf("1 «Por pagar hoy» abre el Calendario en Pagos (%s)", r),
   identical(r, "ok") && identical(activa(), "CAL") && visible("cal_ap_wrapper") && !visible("cal_ar_wrapper"))

ev("document.querySelector(\".nav-link[data-value='PAN']\").click(); true")
poll_until(function() identical(activa(), "PAN"), timeout_s = 20, interval_s = 0.5)
r <- ev(sprintf(TITULO_JS, cobrar))
poll_until(function() identical(activa(), "CAL") && visible("cal_ar_wrapper"), timeout_s = 20, interval_s = 0.5)
ok(sprintf("2 «Por cobrar hoy» abre el Calendario en Cobros (%s)", r),
   identical(r, "ok") && identical(activa(), "CAL") && visible("cal_ar_wrapper") && !visible("cal_ap_wrapper"))

e <- errores()
ok("3 sin errores de R en la salida de la app", !length(e))
if (length(e)) cat(paste0("      | ", utils::head(e, 8)), sep = "\n")
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
