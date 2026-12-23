# =============================================================================
# tests/test_pan_recordar_chromote.R
# Panorama «recordar requisiciones» in a real headless Chrome at Luis's
# screen (1293 x 632 CSS px). Needs the machine's Chrome turn.
#   A  Empresas › Configuración del grupo (tests/helpers/pan_ajustes_fixture_app.R:
#      the real module, in-memory S3): the two fields show the client's
#      values with their labels; Guardar writes them; out of range is refused
#      with a message and nothing written; empty = the default (NA); no
#      horizontal scroll.
#   B  the REAL app in dev (tests/helpers/arranque_app.R, every S3 write
#      voided), as the client test user: Panorama loads; «Antes» has no
#      «ver N más» and holds at most its cap; when something was left out
#      its link opens the history; no R error.
# ARR_RAIZ=<checkout> runs B against that checkout's app.
# Run from project root:  Rscript --vanilla tests/test_pan_recordar_chromote.R
# =============================================================================
cat("=== test_pan_recordar_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(r)
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
raiz <- Sys.getenv("ARR_RAIZ", repo)
app <- NULL; b <- NULL
cerrar_todo <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); b <<- NULL; app <<- NULL }
on.exit(cerrar_todo(), add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.3)
navegador <- function(puerto) {
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE))
}
es <- jsonlite::fromJSON(file.path(repo, "www/i18n/es.json"))

cat("== A. Empresas › Configuración del grupo ==\n")
PA <- 38991L
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(PA_RECORDAR = "21", PA_ANTES = "9"); setwd("%s"); source("tests/helpers/pan_ajustes_fixture_app.R")$value', repo),
                             PA, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("A0 la app de Ajustes arranca", !is.null(app))) quit(status = 1L)
navegador(PA)
s3 <- function() ev("document.getElementById('s3').innerText")
valor <- function(id) ev(sprintf("(function(){ var x = document.getElementById('emp-%s'); return x ? x.value : null; })()", id))
poner <- function(id, v) ev(sprintf("(function(){ var x = document.getElementById('emp-%s'); $(x).val(%s).trigger('change'); return true; })()",
                                    id, jsonlite::toJSON(v, auto_unbox = TRUE)))
guardar <- function() { ev("document.getElementById('emp-btn_save_group_config').click(); true"); Sys.sleep(1.5) }
espera(function() !is.null(valor("req_recordar_dias_input")) && grepl("recordar=21", s3(), fixed = TRUE), 60)
tarjeta <- ev("(document.getElementById('emp-group_config_section')||{innerText:''}).innerText")
ok("A1 los dos campos con el valor del cliente (21 y 9)", identical(valor("req_recordar_dias_input"), "21") &&
     identical(valor("panorama_antes_max_input"), "9"))
ok("A2 las etiquetas del diccionario", grepl(es[["panorama.ajustes.recordar"]], tarjeta, fixed = TRUE) &&
     grepl(es[["panorama.ajustes.antes"]], tarjeta, fixed = TRUE))
ev("document.getElementById('emp-req_recordar_dias_input').scrollIntoView({block: 'center'}); true"); Sys.sleep(0.3)
ok("A3 1293 x 632: sin scroll horizontal", ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1"))
poner("req_recordar_dias_input", 15); poner("panorama_antes_max_input", 8); guardar()
espera(function() grepl("recordar=15 antes=8", s3(), fixed = TRUE), 10)
ok("A4 Guardar escribe 15 y 8", grepl("recordar=15 antes=8", s3(), fixed = TRUE))
n0 <- sub(".*escrituras=", "", s3())
poner("req_recordar_dias_input", 0); guardar()
ok("A5 0 días: se niega con un mensaje y no escribe", grepl("recordar=15", s3(), fixed = TRUE) &&
     identical(sub(".*escrituras=", "", s3()), n0) &&
     isTRUE(ev("!!document.querySelector('.shiny-notification-error')")))
poner("req_recordar_dias_input", ""); guardar()
espera(function() grepl("recordar=NA", s3(), fixed = TRUE), 10)
ok("A6 vacío = la omisión (NA)", grepl("recordar=NA antes=8", s3(), fixed = TRUE))
cerrar_todo()

cat("== B. la app real: Panorama ==\n")
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) {
  cat("SKIP B: faltan HOPDESK_TEST_CLIENTE_USER / PASS en .Renviron.local. B NO paso: no se corrio.\n")
  cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail)); quit(status = 2L, save = "no")
}
PORT <- 39042L
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                     raiz, repo), PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("B0 la app real arranca en dev", !is.null(app))) quit(status = 1L)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
navegador(PORT)
espera(function() ev("!!document.getElementById('auth-user_id')"), 60)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5)
ev("document.getElementById('auth-go_auth').click(); true")
cargada <- function() isTRUE(ev("(function(){ var o = document.getElementById('hopdesk-loading'); var f = document.getElementById('auth-user_id');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') &&
    (!o || o.style.display === 'none' || o.classList.contains('hld-fadeout')) && document.readyState === 'complete'; })()"))
poll_until(function() isTRUE(tryCatch(cargada(), error = function(e) FALSE)) || length(errores()) > 0L, timeout_s = 300, interval_s = 1)
ok("B1 entró y terminó de cargar", cargada())
espera(function() ev("!!document.querySelector('.pan-feed')"), 90)
ok("B2 el feed de Panorama se dibuja", ev("!!document.querySelector('.pan-feed')"))
antes <- ev("(function(){ var b = document.querySelector('.pan-bloque--antes'); if (!b) return {n: 0, mas: 0, enlace: 0};
  return {n: b.querySelectorAll('.pan-item:not([data-tipo=\"obs\"])').length,
          mas: b.querySelectorAll('.pan-ver-mas:not(.pan-antes-historial)').length,
          enlace: b.querySelectorAll('.pan-antes-historial').length}; })()")
cat(sprintf("   Antes: %d elementos, %d «ver más», %d vínculos al Historial\n", antes$n, antes$mas, antes$enlace))
ok("B3 Antes sin «ver N más» y con 15 a lo más", antes$mas == 0L && antes$n <= 15L)
if (antes$enlace > 0L) {
  ev("document.querySelector('.pan-antes-historial').click(); true")
  espera(function() ev("(function(){ var h = document.getElementById('pan-vista_historial'); return !!h && h.offsetParent !== null; })()"), 20)
  ok("B4 el vínculo abre el Historial", ev("(function(){ var h = document.getElementById('pan-vista_historial'); return !!h && h.offsetParent !== null; })()"))
} else cat("   B4 no aplica: Antes cupo entero (nada quedó fuera)\n")
e <- errores()
ok("B5 sin errores de R en la salida de la app", !length(e))
if (length(e)) cat(paste0("      | ", utils::head(e, 8)), sep = "\n")
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
