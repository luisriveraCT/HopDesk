# =============================================================================
# tests/test_passkeys_chromote.R
# Passkeys, end to end, in the REAL app (dev, arranque_app.R: reads from dev,
# S3 writes skipped) at 1293x632, with Chrome's virtual authenticator (CDP
# WebAuthn: ctap2, internal, resident keys, user verification) standing in for
# the fingerprint or Face ID:
#   1. sign in with the password; the ☰ line «Huella o Face ID» is there;
#      register this device (the password first); the table gets one row
#      without the user's name;
#   2. «Salir»; the sign-in page shows «Entrar con huella o Face ID»; one
#      click signs in WITHOUT typing, with a new pass cookie;
#   3. Permisos: «Usar huella» unlocks the tier settings (when the test
#      account may edit them; otherwise NOT COVERED);
#   4. the device refuses the fingerprint (user verification off): nothing
#      happens, still the sign-in form;
#   5. «Quitar» in the ☰ window; then the device still offers its passkey but
#      the server refuses it: ?passkey_no=1 and the error line;
#   7. Ajustes › «Mi cuenta» › «Huella o Face ID» opens the same dialog;
#   6. staff visiting a client (when the test account is staff; otherwise NOT
#      COVERED): the ☰ line is there, the passkey registers for the person --
#      the log carries the home client_id, the same as in 1, never the client's
#      -- and signs them in afterwards.
# Both tables (sesion_pases.rds, passkeys.rds) live in temp files shared with
# the app process. HOPDESK_PASE_KEY is a fake key; the RP is localhost (an IP
# is never a valid RP ID). Needs HOPDESK_TEST_USER / HOPDESK_TEST_PASS and a
# Chrome turn. Run from project root:  Rscript tests/test_passkeys_chromote.R
# =============================================================================
cat("=== test_passkeys_chromote ===\n\n")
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
repo   <- normalizePath(".", winslash = "/")
T_PASE <- normalizePath(file.path(tempdir(), "pk_sesion_pases.rds"), winslash = "/", mustWork = FALSE)
T_PK   <- normalizePath(file.path(tempdir(), "pk_passkeys.rds"), winslash = "/", mustWork = FALSE)
T_LOG  <- normalizePath(file.path(tempdir(), "pk_log.txt"), winslash = "/", mustWork = FALSE)   # action, client_id, home (no user)
unlink(c(T_PASE, T_PK, T_LOG))
PORT <- 39081L
BASE <- sprintf("http://localhost:%d/", PORT)
CAPT <- Sys.getenv("PK_CAPTURAS", "")   # a folder: captures at 1293 (optional, local)

codigo_app <- sprintf('
Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s", HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas-e2e",
           HOPDESK_PASSKEY_RP = "localhost", HOPDESK_PASSKEY_ORIGEN = "http://localhost:%d")
setwd("%s")
app <- source("tests/helpers/arranque_app.R")$value
assign("T_PASE_E2E", "%s", envir = globalenv()); assign("T_PK_E2E", "%s", envir = globalenv())
assign(".pase_tabla_leer", function() if (file.exists(T_PASE_E2E)) .pase_completar(readRDS(T_PASE_E2E)) else .pase_tabla_schema(), envir = globalenv())
assign(".pase_tabla_modificar", function(cambio) { t <- .pase_tabla_leer(); n <- cambio(t)
  if (is.null(n)) return(FALSE); if (!identical(n, t)) saveRDS(n, T_PASE_E2E); TRUE }, envir = globalenv())
assign(".pk_tabla_leer", function() .pk_completar(if (file.exists(T_PK_E2E)) readRDS(T_PK_E2E) else NULL), envir = globalenv())
assign(".pk_tabla_modificar", function(cambio) { t <- .pk_tabla_leer(); n <- cambio(t)
  if (is.null(n)) return(FALSE); if (!identical(n, t)) saveRDS(n, T_PK_E2E); TRUE }, envir = globalenv())
assign("T_LOG_E2E", "%s", envir = globalenv())
local({ orig <- get("log_action", envir = globalenv())
  assign("log_action", function(...) { a <- list(...)
    if (identical(a$module, "acceso") && isTRUE(a$action %%in%% c("registrar_huella", "quitar_huella")))
      cat(paste(a$action, a$client_id %%||%% "", a$viewer_home_client_id %%||%% "", sep = "|"), "\\n", sep = "", file = T_LOG_E2E, append = TRUE)
    orig(...) }, envir = globalenv()) })
app', repo, PORT, repo, T_PASE, T_PK, T_LOG)

app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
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
  "(function(){ var e = document.getElementById('%s'); return !!e && getComputedStyle(e).display !== 'none' && e.getClientRects().length > 0; })()", id)),
  error = function(e) FALSE))
formulario <- function() visible("auth-user_id")
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
cargada <- function() dentro() && isTRUE(tryCatch(ev(
  "(function(){ var o = document.getElementById('hopdesk-loading'); if (!o || !o.isConnected) return true;
     var s = getComputedStyle(o); return s.display === 'none' || s.visibility === 'hidden' || parseFloat(s.opacity) < 0.05; })()"),
  error = function(e) FALSE))
galleta <- function() { for (c in b$Network$getCookies(urls = list(BASE))$cookies) if (identical(c$name, "hd_pase")) return(c); NULL }
filas_pk <- function() if (file.exists(T_PK)) nrow(readRDS(T_PK)$llaves) else 0L
filas_pase <- function() if (file.exists(T_PASE)) nrow(readRDS(T_PASE)) else 0L
modal_texto <- function() tryCatch(ev("(function(){ var m = document.querySelector('.modal.show'); return m ? m.innerText : ''; })()"), error = function(e) "")
foto <- function(nombre) if (nzchar(CAPT)) {
  dir.create(CAPT, showWarnings = FALSE, recursive = TRUE)
  writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), file.path(CAPT, nombre))
}
salir <- function() {
  ev("(function(){ var e = document.getElementById('btn_logout'); if (e) e.click(); return !!e; })()")
  poll_until(formulario, timeout_s = 60, interval_s = 0.5)
}
abrir_huellas <- function() {
  # After an entry the ☰ bar is drawn by a renderUI: wait for the line first.
  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('pk-abrir_boton')"), error = function(e) FALSE)),
             timeout_s = 60, interval_s = 0.5)
  ev("(function(){ var e = document.getElementById('pk-abrir_boton'); if (e) e.click(); return !!e; })()")
  poll_until(function() grepl("Dispositivos|dispositivos", modal_texto()), timeout_s = 30, interval_s = 0.5)
}

app <- tryCatch(start_bg_app(codigo_app, PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev con el pase y las passkeys encendidas", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Network$enable())
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$WebAuthn$enable())
AUT <- b$WebAuthn$addVirtualAuthenticator(options = list(protocol = "ctap2", transport = "internal",
  hasResidentKey = TRUE, hasUserVerification = TRUE, isUserVerified = TRUE, automaticPresenceSimulation = TRUE))$authenticatorId
credenciales_dispositivo <- function() length(b$WebAuthn$getCredentials(authenticatorId = AUT)$credentials)

# ── 1. password, then register this device ───────────────────────────────────
invisible(b$Page$navigate(BASE, wait_ = TRUE))
ok("1a el formulario de entrada", poll_until(formulario, timeout_s = 120))
ok("1b el botón «Entrar con huella o Face ID» se ve (el navegador puede)", poll_until(function() visible("hd-passkey-entrar"), timeout_s = 10, interval_s = 0.5))
ok("1b2 el «?» es chico y discreto, pegado al botón en el mismo renglón, y los pasos empiezan ocultos",
   visible("hd-passkey-ayuda-boton") && !visible("hd-passkey-ayuda") && isTRUE(ev(
     "(function(){ var a = document.getElementById('hd-passkey-entrar').getBoundingClientRect(),
                       e = document.getElementById('hd-passkey-ayuda-boton'), q = e.getBoundingClientRect();
        return Math.abs((a.top + a.height / 2) - (q.top + q.height / 2)) < 2 && q.left >= a.right && q.left - a.right <= 8 &&
          q.width >= 24 && q.width <= 26 && q.height <= 26 && q.height < a.height * 0.75 &&
          parseFloat(getComputedStyle(e).opacity) < 0.8 && parseInt(getComputedStyle(e).fontWeight) < 600; })()")))
foto("1_entrada.png")
ev("document.getElementById('hd-passkey-ayuda-boton').click(); true")
ok("1b3 un clic en «?» muestra los cuatro pasos y la línea de cada dispositivo, dentro de la tarjeta",
   visible("hd-passkey-ayuda") && isTRUE(ev(
     "(function(){ var d = document.getElementById('hd-passkey-ayuda'), q = document.getElementById('hd-passkey-ayuda-boton'),
                       f = d.closest('.hd-passkey-fila').getBoundingClientRect(), r = d.getBoundingClientRect();
        return d.querySelectorAll('li').length === 4 && /contraseña/.test(d.innerText) && /cada dispositivo/.test(d.innerText) &&
          q.getAttribute('aria-expanded') === 'true' && r.left >= f.left - 1 && r.right <= f.right + 1 && !document.querySelector('.modal.show'); })()")))
ok("1b3b a 632 de alto los pasos quedan enteros a la vista (la página baja hasta ellos)", isTRUE(ev(
  "(function(){ var r = document.getElementById('hd-passkey-ayuda').getBoundingClientRect(); return r.top >= 0 && r.bottom <= window.innerHeight; })()")))
foto("1_entrada_ayuda.png")
ev("document.getElementById('hd-passkey-ayuda-boton').click(); true")
ok("1b4 otro clic los esconde", !visible("hd-passkey-ayuda") &&
   identical(ev("document.getElementById('hd-passkey-ayuda-boton').getAttribute('aria-expanded')"), "false"))
Sys.sleep(1.5)
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("1c la contraseña entra", poll_until(dentro, timeout_s = 300, interval_s = 1))
ok("1d la línea «Huella o Face ID» del ☰ existe y la página la marca como posible",
   poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('pk-abrir_boton') && document.documentElement.classList.contains('hd-passkey-si')"),
                                          error = function(e) FALSE)), timeout_s = 60, interval_s = 1))
ok("1e la ventana abre: todavía sin dispositivos", abrir_huellas() && grepl("Todavía no hay", modal_texto()))
escribir("pk-dispositivo", "Chrome de prueba")
ok("1f una contraseña equivocada no registra", {
  escribir("pk-pwd", "no-es-la-contrasena"); Sys.sleep(1); ev("document.getElementById('pk-registrar').click(); true")
  poll_until(function() grepl("no es correcta", modal_texto()), timeout_s = 30, interval_s = 0.5) && filas_pk() == 0L && credenciales_dispositivo() == 0L })
escribir("pk-pwd", P); Sys.sleep(1)   # Shiny sends a text input after 250 ms: click only once it has
ev("document.getElementById('pk-registrar').click(); true")
ok("1g con la contraseña: el dispositivo crea la llave y el servidor la guarda",
   poll_until(function() grepl("Listo", modal_texto()), timeout_s = 60, interval_s = 0.5) && filas_pk() == 1L && credenciales_dispositivo() == 1L)
if (nzchar(Sys.getenv("PK_DEPURAR"))) {
  cat("     ventana: ", gsub("\\s+", " ", modal_texto()), "\n")
  cat("     log: ", grep("PASSKEY|Error|Warning", registro(), value = TRUE), sep = "\n     ")
  if (identical(Sys.getenv("PK_DEPURAR"), "1")) quit(status = 3L)
}
ok("1h la tabla: una fila, RP localhost, sin el usuario en texto", {
  t <- readRDS(T_PK)$llaves; nrow(t) == 1L && t$rp == "localhost" && t$dispositivo == "Chrome de prueba" &&
    !any(grepl(tolower(U), tolower(unlist(t)), fixed = TRUE)) })
ok("1i la lista muestra el dispositivo", poll_until(function() grepl("Chrome de prueba", modal_texto()), timeout_s = 20, interval_s = 0.5))
foto("1_ventana_huellas.png")
ev("(function(){ var m = document.querySelector('.modal.show [data-bs-dismiss=\"modal\"], .modal.show [data-dismiss=\"modal\"]'); if (m) m.click(); return true; })()")

# ── 2. «Salir», then in with the fingerprint ─────────────────────────────────
ok("2a Salir lleva al formulario y borra el pase", salir() && poll_until(function() is.null(galleta()), timeout_s = 20, interval_s = 0.5))
pases_antes <- filas_pase()
ok("2b el botón de huella está en el formulario", poll_until(function() visible("hd-passkey-entrar"), timeout_s = 20, interval_s = 0.5))
ev("document.getElementById('hd-passkey-entrar').click(); true")
ok("2c un clic entra SIN teclear la contraseña", poll_until(dentro, timeout_s = 300, interval_s = 1) && !formulario())
ok("2d con un pase nuevo (cookie HttpOnly y su fila)", { g <- galleta(); !is.null(g) && isTRUE(g$httpOnly) && filas_pase() == pases_antes + 1L })
ok("2e el log dice que entró con passkey, y la fila tiene su último uso",
   any(grepl("[PASSKEY] entered with a passkey", registro(), fixed = TRUE)) && !is.na(readRDS(T_PK)$llaves$ultimo_uso[1]))
ok("2f el reto quedó gastado en la tabla", nrow(readRDS(T_PK)$usados) >= 2L)

# ── 3. Permisos with the fingerprint ─────────────────────────────────────────
ev("Shiny.setInputValue('trs-btn_toggle_lock', Date.now(), {priority: 'event'}); true")
hay_modal <- poll_until(function() visible("trs-cfg_reauth_pwd"), timeout_s = 20, interval_s = 0.5)
if (!hay_modal) {
  cat("      | NOT COVERED: Permisos con huella: la cuenta de prueba no puede editar la configuración de niveles\n")
} else {
  ok("3a la ventana de Permisos ofrece «Usar huella o Face ID»", poll_until(function() visible("trs-btn_cfg_reauth_huella"), timeout_s = 10, interval_s = 0.5))
  usados <- nrow(readRDS(T_PK)$usados)
  ev("document.getElementById('trs-btn_cfg_reauth_huella').click(); true")
  ok("3b la huella desbloquea: la ventana se cierra y el reto se gasta",
     poll_until(function() !visible("trs-cfg_reauth_pwd"), timeout_s = 60, interval_s = 0.5) && nrow(readRDS(T_PK)$usados) == usados + 1L)
  ev("Shiny.setInputValue('trs-btn_toggle_lock', Date.now(), {priority: 'event'}); true")   # lock again (never asks)
}

# ── 4. the device refuses (user verification off) ───────────────────────────
ok("4a Salir otra vez", salir())
invisible(b$WebAuthn$setUserVerified(authenticatorId = AUT, isUserVerified = FALSE))
pases_antes <- filas_pase()
ev("document.getElementById('hd-passkey-entrar').click(); true")
Sys.sleep(6)
ok("4b sin la huella del dispositivo no entra: sigue el formulario y no hay pase nuevo", formulario() && !dentro() && filas_pase() == pases_antes)
invisible(b$WebAuthn$setUserVerified(authenticatorId = AUT, isUserVerified = TRUE))

# ── 5. «Quitar», then the server refuses the device's passkey ───────────────
ev("document.getElementById('hd-passkey-entrar').click(); true")
ok("5a entra otra vez con la huella", poll_until(dentro, timeout_s = 300, interval_s = 1))
ok("5b la ventana muestra el dispositivo", abrir_huellas() && grepl("Chrome de prueba", modal_texto()))
ev("(function(){ var b = Array.prototype.find.call(document.querySelectorAll('.modal.show button'), function(x){ return /Quitar/.test(x.innerText); }); if (b) b.click(); return !!b; })()")
ok("5c Quitar: la tabla queda sin passkeys", poll_until(function() filas_pk() == 0L, timeout_s = 30, interval_s = 0.5))
ev("(function(){ var m = document.querySelector('.modal.show [data-bs-dismiss=\"modal\"], .modal.show [data-dismiss=\"modal\"]'); if (m) m.click(); return true; })()")
ok("5d Salir", salir())
ev("document.getElementById('hd-passkey-entrar').click(); true")
ok("5e el dispositivo aún la ofrece, pero el servidor la niega: ?passkey_no=1 y el aviso",
   poll_until(function() grepl("passkey_no=1", ev("location.href"), fixed = TRUE), timeout_s = 60, interval_s = 0.5) &&
     poll_until(function() visible("hd-passkey-error"), timeout_s = 20, interval_s = 0.5) && formulario() && !dentro())
foto("5_entrada_negada.png")

# ── 7. Ajustes › «Mi cuenta» opens the same dialog ───────────────────────────
log_pk <- function() if (file.exists(T_LOG)) readLines(T_LOG, warn = FALSE) else character()
CASA <- strsplit(grep("^registrar_huella[|]", log_pk(), value = TRUE)[1] %||% "||", "|", fixed = TRUE)[[1]]
ok("6-0 el registro de 1 se anotó con el client_id de casa (client_id = viewer_home)",
   length(CASA) == 3L && nzchar(CASA[2]) && identical(CASA[2], CASA[3]))
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("7a entra con la contraseña", poll_until(dentro, timeout_s = 300, interval_s = 1))
# Right after signing in the app is still loading (the overlay at 100%) and
# answers no click: ask for Ajustes once the overlay is gone (a click sent
# before waits in line and would reopen Ajustes over the passkeys dialog).
ok("7b la carga termina (el overlay se va)", poll_until(cargada, timeout_s = 300, interval_s = 1))
ev("Shiny.setInputValue('btn_settings', Math.random(), {priority: 'event'}); true")
ok("7c Ajustes muestra «Mi cuenta» › «Huella o Face ID»", poll_until(function() visible("stg_btn_huella"), timeout_s = 60, interval_s = 0.5) &&
   grepl("mi cuenta", tolower(ev("document.querySelector('.settings-sidebar').innerText")), fixed = TRUE))
foto("7_ajustes_mi_cuenta.png")
ev("document.getElementById('stg_btn_huella').click(); true")
ok("7d un clic abre el diálogo de huella (el mismo del ☰), en lugar de Ajustes",
   poll_until(function() grepl("Dispositivos|dispositivos", modal_texto()) && isTRUE(ev("!!document.getElementById('pk-registrar')")) &&
                         !visible("stg_btn_huella"), timeout_s = 30, interval_s = 0.5))
foto("7_ajustes_huella.png")
ev("(function(){ var m = document.querySelector('.modal.show [data-bs-dismiss=\"modal\"], .modal.show [data-dismiss=\"modal\"]'); if (m) m.click(); return true; })()")
Sys.sleep(1)

# ── 6. staff visiting a client: the passkey is the person's ──────────────────
# The dev test account is staff with no client to visit (no grants): the app
# starts again with that account read as «principal» (ARR_FORZAR_NIVEL, this
# process only, nothing written), which may visit any active client. The two
# tables (temp files) and the device's passkey stay.
ok("6-1 Salir", salir())
stop_bg_app(app); Sys.sleep(2)   # the port is free again
app <- tryCatch(start_bg_app(sub('Sys.setenv(ARR_MODO = "normal",',
                                 'Sys.setenv(ARR_MODO = "normal", ARR_FORZAR_NIVEL = "principal", ARR_FORZAR_USUARIO = Sys.getenv("HOPDESK_TEST_USER"),',
                                 codigo_app, fixed = TRUE), PORT, timeout_s = 300),
                error = function(e) { message(conditionMessage(e)); NULL })
ok("6-2 la app arranca otra vez, con la cuenta como principal", !is.null(app))
invisible(b$Page$navigate(BASE, wait_ = TRUE))
poll_until(formulario, timeout_s = 120); Sys.sleep(1.5)
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("6-3 entra con la contraseña y la carga termina", poll_until(cargada, timeout_s = 300, interval_s = 1))
if (!isTRUE(tryCatch(ev("!!document.getElementById('trs-btn_switch_ctx')"), error = function(e) FALSE))) {
  ok("6a la cuenta puede visitar un cliente (botón de contexto)", FALSE)
} else {
  ev("Shiny.setInputValue('trs-btn_switch_ctx', Math.random(), {priority: 'event'}); true")
  # selectize fills the options a moment after the select is drawn
  poll_until(function() isTRUE(tryCatch(ev("(function(){ var s = document.getElementById('trs-modal_ctx_select');
               return !!s && !!s.selectize && Object.keys(s.selectize.options).length > 1; })()"), error = function(e) FALSE)),
             timeout_s = 30, interval_s = 0.5)
  opciones <- ev("(function(){ var s = document.getElementById('trs-modal_ctx_select');
    return (s.selectize ? Object.keys(s.selectize.options) : Array.prototype.map.call(s.options, function(x){ return x.value; })).join('|'); })()")
  OPC <- strsplit(opciones %||% "", "|", fixed = TRUE)[[1]]
  cat(sprintf("     | el selector ofrece %d destinos; la casa %s está entre ellos\n", length(OPC), if (CASA[2] %in% OPC) "sí" else "no"))
  CID <- setdiff(OPC, c(CASA[2], ""))[1]   # any destination that is not home is a visit (hd-admin too)
  if (!ok("6a hay un cliente que visitar", !is.na(CID) && nzchar(CID))) CID <- ""
  ev(sprintf("Shiny.setInputValue('trs-modal_ctx_select', %s, {priority: 'event'});
              Shiny.setInputValue('trs-modal_ctx_confirm', Math.random(), {priority: 'event'}); true", jsonlite::toJSON(CID, auto_unbox = TRUE)))
  ok("6b staff entra a visitar el cliente", nzchar(CID) &&
     poll_until(function() any(grepl(paste0("[CTX] context switched to: ", CID), registro(), fixed = TRUE)), timeout_s = 120, interval_s = 1))
  Sys.sleep(3)
  if (nzchar(CID)) {
  ok("6c visitando, la línea «Huella o Face ID» del ☰ está", abrir_huellas())
  foto("6_visita_huellas.png")
  escribir("pk-dispositivo", "Chrome en visita")
  escribir("pk-pwd", P); Sys.sleep(1)
  ev("document.getElementById('pk-registrar').click(); true")
  ok("6d visitando, se registra con la contraseña de la persona",
     poll_until(function() grepl("Listo", modal_texto()), timeout_s = 60, interval_s = 0.5) && filas_pk() == 1L)
  ult <- strsplit(tail(grep("^registrar_huella[|]", log_pk(), value = TRUE), 1L) %||% "||", "|", fixed = TRUE)[[1]]
  ok("6e el log del registro lleva el client_id de casa (el mismo que en 1), no el del cliente visitado",
     length(grep("^registrar_huella[|]", log_pk())) == 2L && identical(ult[2], CASA[2]) && identical(ult[3], CASA[2]) &&
       !identical(ult[2], CID))
  ev("(function(){ var m = document.querySelector('.modal.show [data-bs-dismiss=\"modal\"], .modal.show [data-dismiss=\"modal\"]'); if (m) m.click(); return true; })()")
  ok("6f Salir", salir())
  n_entro <- sum(grepl("[PASSKEY] entered with a passkey", registro(), fixed = TRUE))
  ev("document.getElementById('hd-passkey-entrar').click(); true")
  ok("6g la huella registrada en la visita entra a la cuenta de la persona",
     poll_until(dentro, timeout_s = 300, interval_s = 1) &&
       sum(grepl("[PASSKEY] entered with a passkey", registro(), fixed = TRUE)) == n_entro + 1L)
  }
}

l <- registro()
e <- l[grepl("Warning: Error in|Execution halted", l)]
ok("sin errores de R en el log de la app", !length(e))
if (length(e)) cat("     ", head(e, 5), sep = "\n     ")
ok("el log no trae respuestas, retos ni llaves (solo [PASSKEY] y su motivo)",
   !any(grepl("passkey=", l, fixed = TRUE)) && !any(grepl("llave-falsa", l, fixed = TRUE)) &&
     !any(grepl("\\[PASSKEY\\].*[A-Za-z0-9_-]{40,}", l)))
unlink(c(T_PASE, T_PK, T_LOG))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
