# =============================================================================
# tests/test_sesion_fresca_chromote.R
# Sesión en el teléfono (Luis, 2026-12-25), end to end in the REAL app (dev,
# arranque_app.R: reads from dev, S3 writes skipped):
#   A. the sign-in page carries the home-screen manifest, and opens the
#      fingerprint prompt BY ITSELF only on a device that used a passkey here
#      (localStorage hd_pk_equipo), once per tab, never after «Salir»;
#   B. a fresh credential for what moves money: with the session's credential
#      older than the window, «Descargar todos» (the PPL) asks for the
#      password first; a wrong one is refused; the right one closes the window
#      and the action goes on BY ITSELF (re-fired); right after, it does not ask.
# The window is 20 s here (option hopdesk.credencial_fresca_s; production 12 h).
# HOPDESK_PASE_KEY is a fake key set here; the pass table lives in a temp file.
# Needs HOPDESK_TEST_USER / HOPDESK_TEST_PASS; Chrome turn. A typed value reaches the server
# after Shiny's 250 ms debounce: each password waits 1 s before its click, as a person does.
# Run from project root:  Rscript tests/test_sesion_fresca_chromote.R
# =============================================================================
cat("=== test_sesion_fresca_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
U <- Sys.getenv("HOPDESK_TEST_USER"); P <- Sys.getenv("HOPDESK_TEST_PASS")
if (!nzchar(U) || !nzchar(P)) {
  cat("SKIP: faltan HOPDESK_TEST_USER / HOPDESK_TEST_PASS. Esta prueba NO pasó: no se corrió.\n")
  quit(status = 2L)
}
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
repo  <- normalizePath(".", winslash = "/")
TABLA <- normalizePath(file.path(tempdir(), "sesion_pases_fresca.rds"), winslash = "/", mustWork = FALSE)
unlink(TABLA)
PORT  <- 39073L
BASE  <- sprintf("http://localhost:%d/", PORT)
VENTANA_S <- 20
ES <- jsonlite::fromJSON("www/i18n/es.json")

codigo_app <- sprintf('
Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s", HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas-e2e",
           HOPDESK_PASSKEY_RP = "localhost", HOPDESK_PASSKEY_ORIGEN = "http://localhost:%d")
options(hopdesk.credencial_fresca_s = %d)
setwd("%s")
app <- source("tests/helpers/arranque_app.R")$value
assign("TABLA_E2E", "%s", envir = globalenv())
assign(".pase_tabla_leer", function() if (file.exists(TABLA_E2E)) .pase_completar(readRDS(TABLA_E2E)) else .pase_tabla_schema(), envir = globalenv())
assign(".pase_tabla_modificar", function(cambio) { t <- .pase_tabla_leer(); n <- cambio(t)
  if (!identical(n, t)) saveRDS(n, TABLA_E2E); TRUE }, envir = globalenv())
app', repo, PORT, VENTANA_S, repo, TABLA)

app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); unlink(TABLA) }, add = TRUE)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
tecla_enter <- function() {
  b$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", text = "\r", windowsVirtualKeyCode = 13L, nativeVirtualKeyCode = 13L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L, nativeVirtualKeyCode = 13L)
}
escribir <- function(id, texto) {
  ev(sprintf("(function(){ var e = document.getElementById('%s'); e.focus(); e.value = ''; return true; })()", id))
  b$Input$insertText(text = texto)
}
visible <- function(id) isTRUE(tryCatch(ev(sprintf(
  "(function(){ var e = document.getElementById('%s'); return !!e && e.offsetParent !== null; })()", id)), error = function(e) FALSE))
formulario <- function() visible("auth-user_id")
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
retos <- function() as.integer(ev("window.__hdRetos || 0"))
recargar <- function() { invisible(b$Page$reload()); Sys.sleep(1); poll_until(formulario, timeout_s = 120) ; Sys.sleep(2.5) }

app <- tryCatch(start_bg_app(codigo_app, PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev con el pase y las passkeys encendidos", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Network$enable())
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
# Counts the requests for a passkey challenge (= the prompt was opened), on every page.
invisible(b$Page$addScriptToEvaluateOnNewDocument(source = paste0(
  "window.__hdRetos=0;var __f=window.fetch;window.fetch=function(u){",
  "if(String(u).indexOf('passkey_reto=entrar')>=0)window.__hdRetos++;return __f.apply(this,arguments);};")))
# A virtual authenticator with no credential: get() has a device to talk to and fails fast.
invisible(b$WebAuthn$enable())
invisible(b$WebAuthn$addVirtualAuthenticator(options = list(protocol = "ctap2", transport = "internal",
  hasResidentKey = TRUE, hasUserVerification = TRUE, isUserVerified = TRUE)))

# ── A. the sign-in page ─────────────────────────────────────────────────────
invisible(b$Page$navigate(BASE, wait_ = TRUE))
ok("A1 se ve el formulario de entrada con el botón de huella", poll_until(formulario, timeout_s = 120) &&
   poll_until(function() visible("hd-passkey-entrar"), timeout_s = 20))
Sys.sleep(2.5)
ok("A2 la página de entrada lleva el manifiesto y las etiquetas de la pantalla de inicio", isTRUE(ev(
  "!!document.querySelector('link[rel=manifest]') && !!document.querySelector('meta[name=apple-mobile-web-app-capable]')")))
ok("A3 el manifiesto se sirve: HopDesk, standalone, start_url y scope relativos", {
  m <- ev("fetch(document.querySelector('link[rel=manifest]').href).then(function(r){return r.status===200?r.json():null;})")
  identical(m$name, "HopDesk") && identical(m$display, "standalone") && identical(m$start_url, "./") && identical(m$scope, "./") })
ok("A4 un equipo que nunca usó huella: la ventana NO se abre sola", retos() == 0L)
ev("localStorage.setItem('hd_pk_equipo','1'); sessionStorage.clear(); true")
recargar()
ok("A5 un equipo que ya usó huella: la ventana se abre sola, una vez", poll_until(function() retos() == 1L, timeout_s = 10))
recargar()
ok("A6 en la misma pestaña no se vuelve a abrir sola (una vez por pestaña)", retos() == 0L)
ev("sessionStorage.clear(); sessionStorage.setItem('hd_salio','1'); true")
recargar()
ok("A7 después de «Salir» no se abre sola", retos() == 0L)
ev("sessionStorage.clear(); localStorage.removeItem('hd_pk_equipo'); true")
recargar()
ok("A8 sin la marca del equipo no se abre sola (la marca no lleva identidad)", retos() == 0L &&
   identical(ev("Object.keys(localStorage).filter(function(k){return k.indexOf('hd_pk')===0;}).join(',')"), ""))

# ── B. a fresh credential for what moves money ─────────────────────────────
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("B1 la contraseña entra", poll_until(dentro, timeout_s = 300, interval_s = 1))
ok("B2 dentro de la app la pestaña ya no guarda la marca de «una vez»", is.null(ev("sessionStorage.getItem('hd_pk_auto')")))
ev("document.querySelector(\".nav-link[data-value='PH']\").click(); true")
ok("B3 Pagar hoy tiene «Descargar todos»", poll_until(function() isTRUE(ev("!!document.getElementById('ph-preview_all')")), timeout_s = 120, interval_s = 1))
Sys.sleep(VENTANA_S + 5)   # the credential is now older than the window
ev("document.getElementById('ph-preview_all').click(); true")
ok("B4 con la credencial vieja, el PPL pide confirmar antes (huella o contraseña)",
   poll_until(function() visible("hd_cf_pwd"), timeout_s = 20, interval_s = 0.5))
ok("B5 la ventana se queda en la pantalla de Luis (1293x632): el botón de confirmar se ve", visible("hd_cf_ok"))
escribir("hd_cf_pwd", "no-es-la-contrasena"); Sys.sleep(1); ev("document.getElementById('hd_cf_ok').click(); true")
ok("B6 contraseña equivocada: lo dice y la ventana sigue", poll_until(function() isTRUE(ev(sprintf(
  "document.body.innerText.indexOf(%s) >= 0", jsonlite::toJSON(ES[["sesion.fresca.incorrecta"]], auto_unbox = TRUE)))), timeout_s = 20) &&
  visible("hd_cf_pwd"))
escribir("hd_cf_pwd", P); Sys.sleep(1); ev("document.getElementById('hd_cf_ok').click(); true")
resultado <- function() isTRUE(ev(sprintf(
  "(function(){ var t = document.body.innerText; var cf = document.getElementById('hd_cf_pwd');
     var otra = Array.prototype.some.call(document.querySelectorAll('.modal.show'), function(m){ return !m.querySelector('#hd_cf_pwd'); });
     return (!cf || cf.offsetParent === null) && (t.indexOf(%s) >= 0 || otra); })()",
  jsonlite::toJSON(ES[["tablas.pagos.sin_pagos"]], auto_unbox = TRUE))))
ok("B7 contraseña buena: la ventana se cierra y el PPL sigue SOLO (aviso o vista previa)",
   poll_until(resultado, timeout_s = 30, interval_s = 0.5))
ev("document.querySelectorAll('.modal.show .btn-close, .modal.show [data-dismiss=modal], .modal.show [data-bs-dismiss=modal]').forEach(function(x){x.click();}); true")
Sys.sleep(1.5)
ev("document.getElementById('ph-preview_all').click(); true")
Sys.sleep(3)
ok("B8 recién confirmada: el PPL ya no pide confirmar", !visible("hd_cf_pwd"))

l <- registro()
e <- l[grepl("Warning: Error in|Execution halted", l)]
ok("sin errores de R en el log de la app", !length(e))
if (length(e)) cat("     ", head(e, 5), sep = "\n     ")
ok("ningún renglón del log trae la contraseña", !any(grepl(P, l, fixed = TRUE)))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
