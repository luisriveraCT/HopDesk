# =============================================================================
# tests/test_t161_login_chromote.R
# T161 in the real app (dev, tests/helpers/arranque_app.R, writes voided):
# the sign-in never sends itself. Real key events (Input.dispatchKeyEvent:
# trusted keydown + keypress, as a person's Enter), real typing (insertText).
#   1. the autofill case: user typed, the password already there (set by
#      script, as Chrome's autofill does -- the autofill list itself cannot
#      be driven headless), Enter in USER: the focus goes to the password,
#      no "auth-go_auth" goes to the server, no "c" sign-in mark, and the
#      app's log has no credentials line at all (not even "intento vacío");
#   2. user typed, password empty, Enter in PASSWORD: nothing sent, the
#      password marked with its text;
#   3. control: a wrong password + Enter in PASSWORD IS one attempt (one
#      auth-go_auth, shinymanager's red alert) -- what 1 and 2 would miss
#      if the counting were blind;
#   4. the right password + Enter: signed in.
# Screenshots in ARR_REGISTRO (or the R session's tempdir(): never inside
# the repo, which is public -- the sign-in page shows the test user).
# Needs HOPDESK_TEST_USER / HOPDESK_TEST_PASS; Chrome turn (one at a time).
# Run from project root:  Rscript tests/test_t161_login_chromote.R
# =============================================================================
cat("=== test_t161_login_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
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
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("ARR_REGISTRO", file.path(tempdir(), "capturas_t161"))
dir.create(capturas, recursive = TRUE, showWarnings = FALSE)
unlink(file.path(capturas, "t161_*.png"))
PORT <- 39061L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                     repo, repo), PORT, timeout_s = 300),
                error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev", !is.null(app))) quit(status = 1L)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE),
                         readLines(app$proc$get_error_file(), warn = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
captura <- function(nombre) {
  Sys.sleep(0.4)
  writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), file.path(capturas, nombre))
}
tecla_enter <- function() {
  b$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", text = "\r",
                           windowsVirtualKeyCode = 13L, nativeVirtualKeyCode = 13L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter",
                           windowsVirtualKeyCode = 13L, nativeVirtualKeyCode = 13L)
  invisible(NULL)
}
escribir <- function(id, texto) {
  ev(sprintf("(function(){ var e = document.getElementById('%s'); e.focus(); e.value = ''; return true; })()", id))
  b$Input$insertText(text = texto)
  invisible(NULL)
}
enviados <- function() ev("window._t161 ? window._t161.go : -1")
marca_c <- function() ev("(function(){ try { var v = JSON.parse(sessionStorage.getItem('hd-tiempo') || 'null'); return !!(v && v.c); } catch (e) { return false; } })()")
foco <- function() ev("document.activeElement ? document.activeElement.id : ''")
lineas_credenciales <- function(desde) {
  l <- registro(); l <- l[seq_along(l) > desde]
  # "secure_server() resolved" is the sign-in page's own session starting
  # (logged once per session, sometimes after the first look): not an attempt.
  l <- l[!grepl("secure_server\\(\\) resolved", l)]
  l[grepl("\\[AUTH\\]|intento vac|check_credentials|Login (denied|blocked)", l)]
}
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"),
  error = function(e) FALSE))

b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("se ve el formulario de entrada",
   poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id') && !!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"),
                                         error = function(e) FALSE)), timeout_s = 120))
ok("la página de entrada cargó la guarda (window.hdLoginGuardia)", isTRUE(ev("!!window.hdLoginGuardia")))
# Every input that leaves for the server, counted by name: auth-go_auth is an attempt.
ev("(function(){ window._t161 = { go: 0 }; var sa = Shiny.shinyapp, f = sa.sendInput.bind(sa);
     sa.sendInput = function(v){ try { for (var k in v) if (k.indexOf('auth-go_auth') === 0) window._t161.go++; } catch (e) {} return f(v); };
     try { sessionStorage.removeItem('hd-tiempo'); } catch (e) {} return true; })()")
# Who moves the focus, and the keys the page sees (printed when 1a fails).
ev("(function(){ window._t161.focos = []; window._t161.teclas = [];
     window.addEventListener('focusin', function(e){ window._t161.focos.push((e.target && e.target.id) + ' <- ' + String(new Error().stack).split('\\n').slice(2, 5).join(' | ')); }, true);
     ['keydown', 'keypress', 'keyup'].forEach(function(t){ document.addEventListener(t, function(e){ window._t161.teclas.push(t + ':' + e.key + ':' + (e.target && e.target.id) + ':' + e.defaultPrevented); }, true); });
     return true; })()")

# The sign-in session must have started: shinymanager's server sends
# focus_input (focus to the user field) then, and a late one took the focus
# back after the Enter (seen once: 1a failed with nothing sent).
ok("la sesión de la página de entrada ya arrancó (secure_server resolved)",
   poll_until(function() any(grepl("secure_server\\(\\) resolved", registro())), timeout_s = 120))
Sys.sleep(1.5)
# ── 1. autofill: user typed, password already there, Enter in USER ──────────
ev(sprintf("(function(){ var p = document.getElementById('auth-user_pwd'); p.value = %s; return true; })()",
           jsonlite::toJSON(P, auto_unbox = TRUE)))
escribir("auth-user_id", U)
n0 <- length(registro())
tecla_enter()
Sys.sleep(4)   # an attempt would be on its way by now (one round trip + scrypt)
captura("t161_1_enter_en_usuario.png")
f1 <- foco()
if (!ok("1a Enter en USUARIO con la contraseña autollenada: el foco pasa a la contraseña", identical(f1, "auth-user_pwd")))
  cat("     foco en:", f1, "\n     focos:", paste(unlist(ev("window._t161.focos")), collapse = "\n       "), "\n     teclas:", paste(unlist(ev("window._t161.teclas")), collapse = " "), "\n")
ok("1b ...y no sale ningún auth-go_auth al servidor (ningún intento)", identical(enviados(), 0L))
ok("1c ...ni la marca «c» de VEL-TIEMPO", isFALSE(marca_c()))
ok("1d ...y sigue en la página de entrada", !dentro())
l1 <- lineas_credenciales(n0)
ok("1e el log de la app no tiene ninguna línea de credenciales (ni «intento vacío»)", !length(l1))
if (length(l1)) cat("     ", head(l1, 5), sep = "\n     ")

# ── 2. password empty, Enter in PASSWORD ────────────────────────────────────
escribir("auth-user_pwd", "")
n0 <- length(registro())
tecla_enter()
Sys.sleep(2)
captura("t161_2_contrasena_vacia.png")
ok("2a contraseña vacía + Enter: no sale ningún intento", identical(enviados(), 0L) && isFALSE(marca_c()))
ok("2b la contraseña queda marcada con su texto y con el foco",
   isTRUE(ev("(function(){ var p = document.getElementById('auth-user_pwd'), m = document.getElementById('auth-user_pwd-hd-falta');
                return p.getAttribute('aria-invalid') === 'true' && !!m && m.textContent.length > 0 && document.activeElement === p; })()")))
ok("2c el log sigue sin líneas de credenciales", !length(lineas_credenciales(n0)))

# ── 3. control: a wrong password + Enter IS an attempt ──────────────────────
escribir("auth-user_pwd", paste0(P, "-no"))
ok("3a al escribir se quita la marca", isTRUE(ev("!document.getElementById('auth-user_pwd-hd-falta')")))
tecla_enter()
alerta <- poll_until(function() isTRUE(tryCatch(ev("(function(){ var a = document.querySelector('.alert-danger'); return !!a && a.offsetParent !== null; })()"),
                                                error = function(e) FALSE)), timeout_s = 30)
captura("t161_3_contrasena_incorrecta.png")
n3 <- length(registro())
if (!ok("3b control: contraseña incorrecta + Enter en contraseña sí es UN intento (1 auth-go_auth, alerta roja)",
        identical(enviados(), 1L) && alerta))
  cat("     auth-go_auth enviados:", enviados(), " alerta:", alerta, "\n     ",
      paste(tail(registro(), 25), collapse = "\n      "), "\n")

# ── 4. the right password + Enter at once: signed in ────────────────────────
# No pause between typing and Enter (a person's pace): Shiny's 250 ms debounce
# on text inputs must not leave the server with the previous password.
n0 <- length(registro())
escribir("auth-user_pwd", P)
tecla_enter()
if (!ok("4 contraseña correcta + Enter enseguida: entra",
        poll_until(function() dentro(), timeout_s = 300, interval_s = 1)))
  cat("     auth-go_auth enviados:", enviados(), "\n     ", paste(tail(registro()[seq_along(registro()) > n0], 15), collapse = "\n      "), "\n")
captura("t161_4_dentro.png")

e <- registro(); e <- e[grepl("Warning: Error in|Execution halted", e)]
ok("sin errores de R en el log de la app", !length(e))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
