# =============================================================================
# tests/test_vel_conexion_chromote.R  (VEL-CONEXION)
# Luis, prod 2026-12-17 23:52 UTC: the app page started, the laptop's Wi-Fi
# dropped, the socket reached the server ~189 s later, and at the 120 s cap
# the cover went and left an empty app. The REAL app on dev
# (tests/helpers/arranque_app.R), headless Chrome at 1293 x 632, the Networks
# test user. After the click on "Entrar", every new document gets a WebSocket
# that never opens (stuck in CONNECTING -- Shiny 1.11's isConnected() is only
# !!$socket and says true for it). Requires:
#   - at 20 s the cover is up and says nothing yet; at ~120 s it stays and
#     says "Sin conexión con el servidor" / "Revise su red. Reintentando…";
#     the server saw no session for that page;
#   - the network back (the cut removed): the page reloads by itself within
#     ~20 s (its HEAD look every 15 s), and the reload count is dropped once
#     Shiny connects;
#   - shinymanager: every page load spends the token (is_valid() counts) and
#     only a session that connects renews it (reset_count()), so the page
#     that never connected left it spent and the reload brings the sign-in
#     form; signing in again, the app loads and its [TIEMPO] has conexion=.
# Credentials from the environment (.Renviron.local), never printed; without
# them: SKIP, exit 2 (never a pass). Chromote needs the machine's turn.
# Run from project root:  Rscript tests/test_vel_conexion_chromote.R  (~4 min)
# =============================================================================
for (f in c(".Renviron.local", strsplit(Sys.getenv("VT_RENVIRON"), ";", fixed = TRUE)[[1]]))
  if (nzchar(f) && file.exists(f)) readRenviron(f)
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba(leer_local = FALSE)   # PENDIENTES 436

cat("=== test_vel_conexion_chromote ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
if (identical(Sys.getenv("HOPDESK_PRODUCTION"), "1")) stop("HOPDESK_PRODUCTION=1: this test only runs on dev")
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) { cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / _PASS. Esta prueba NO paso: no se corrio.\n"); quit(status = 2L) }
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
SALIDA <- Sys.getenv("VC_SALIDA", tempdir())
PORT <- 39047L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal"); setwd("%s"); source("tests/helpers/arranque_app.R")$value', repo),
                             PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("se ve el formulario de entrada", poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60))
Sys.sleep(2)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5)
# Desde aquí, cada documento nuevo (la página de la app que trae la recarga) tiene un
# WebSocket que nunca abre: como el 17-dic, la página carga y el socket no llega.
CORTE <- "(function(){ var W = function(){ this.readyState = 0; this.send = function(){}; this.close = function(){}; };
  W.CONNECTING = 0; W.OPEN = 1; W.CLOSING = 2; W.CLOSED = 3; window.WebSocket = W; window.__corte = true; })();"
id_corte <- b$Page$addScriptToEvaluateOnNewDocument(source = CORTE)$identifier
n_sesiones_antes <- length(grep("[SESSION]", registro(), fixed = TRUE))
ev("document.getElementById('auth-go_auth').click(); true")
ok("la recarga trae la página de la app con el socket cortado",
   poll_until(function() isTRUE(tryCatch(ev("window.__corte === true && !!window._hld"), error = function(e) FALSE)), timeout_s = 60))
t0 <- Sys.time()
Sys.sleep(20)
ok("a los 20 s: la cubierta sigue, sin aviso todavía (antes de los 120 s)", isTRUE(ev(
  "(function(){ var o = document.getElementById('hopdesk-loading'); return !!o && o.style.display !== 'none' &&
     !o.classList.contains('hld-fadeout') && !window._hld.salida.sinConexionAt; })()")))
poll_until(function() isTRUE(tryCatch(ev("!!(window._hld && window._hld.salida.sinConexionAt)"), error = function(e) FALSE)),
           timeout_s = 140, interval_s = 1)
t_aviso <- as.numeric(Sys.time() - t0, units = "secs")
Sys.sleep(1)
est <- ev("(function(){ var o = document.getElementById('hopdesk-loading'), S = window._hld.salida;
  return { cubre: !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout'),
           titulo: (document.getElementById('hld-msg') || {}).textContent, detalle: (document.getElementById('hld-msgsub') || {}).textContent,
           motivo: S.motivo || null, soltada: S.soltada || null, conectado: !!S.conectadoAt }; })()")
cat(sprintf("      aviso a los %.1f s del inicio de la página (reloj de la prueba): «%s» / «%s»\n", t_aviso, est$titulo, est$detalle))
ok("a los ~120 s: aviso «sin conexión», la cubierta NO se suelta sobre la app vacía",
   isTRUE(est$cubre) && is.null(est$motivo) && is.null(est$soltada) && !isTRUE(est$conectado) &&
     t_aviso >= 95 && t_aviso <= 135)
ok("... con los textos del diccionario (no la clave)", identical(est$titulo, "Sin conexión con el servidor") &&
     identical(est$detalle, "Revise su red. Reintentando…"))
png <- file.path(SALIDA, "vel_conexion_aviso.png")
try(writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), png), silent = TRUE)
cat("      captura:", png, "\n")
ok("el servidor no vio ninguna sesión de la página cortada", length(grep("[SESSION]", registro(), fixed = TRUE)) == n_sesiones_antes)
# Vuelve la red: se quita el corte. La pregunta al servidor (cada 15 s) recarga sola.
invisible(b$Page$removeScriptToEvaluateOnNewDocument(identifier = id_corte))
t1 <- Sys.time()
ok("la página se recarga sola cuando el servidor contesta (≤ 20 s) y esta vez conecta",
   poll_until(function() isTRUE(tryCatch(ev("window.__corte !== true && !!(window._hld && window._hld.salida.conectadoAt)"),
                                         error = function(e) FALSE)), timeout_s = 40, interval_s = 0.5))
t_recarga <- as.numeric(Sys.time() - t1, units = "secs")
cat(sprintf("      recargó y conectó %.1f s después de volver la red\n", t_recarga))
ok("... la cuenta de recargas quedó en sessionStorage hasta conectar y se borró al conectar",
   isTRUE(ev("sessionStorage.getItem('hld-reintentos') === null")))
# shinymanager: cada carga gasta el token (is_valid cuenta) y solo la sesión que conecta
# lo renueva (reset_count). La página cortada lo dejó gastado: la recarga trae la entrada.
ok("... la recarga trae la pantalla de entrada (el token quedó gastado por la página que nunca conectó)",
   poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 30))
Sys.sleep(2)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5)
ev("document.getElementById('auth-go_auth').click(); true")
ok("... al volver a entrar, la app carga normal: la cubierta se va con datos",
   poll_until(function() isTRUE(tryCatch(ev("(function(){ var S = window._hld && window._hld.salida; return !!S && S.motivo === 'quitar' &&
                                               !document.getElementById('auth-user_id'); })()"),
                                         error = function(e) FALSE)), timeout_s = 240, interval_s = 0.5))
poll_until(function() any(grepl("[TIEMPO]", registro(), fixed = TRUE)), timeout_s = 120, interval_s = 1)
Sys.sleep(3)
l <- sub("^.*(\\[TIEMPO\\])", "\\1", grep("[TIEMPO]", registro(), fixed = TRUE, value = TRUE))
cat("      |", l, sep = "\n      | "); cat("\n")
cx <- suppressWarnings(as.numeric(sub("s$", "", sub(".* conexion=([^ ]+).*", "\\1", l[length(l)]))))
ok("la [TIEMPO] de la página que sí conectó trae conexion= en segundos (pocos)", length(l) >= 1L && isTRUE(cx >= 0 && cx < 30))
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
