# =============================================================================
# tests/test_t162_login_chromote.R
# T162 in the real app (dev, tests/helpers/arranque_app.R) with every S3
# write failing as an IAM deny (ARR_ESCRITURA = "403": the EC2's 11-to-15
# lock), so the attempt counter lives in the process -- the case where a
# failed write must not break the sign-in nor lift the limit. Real keys.
#   1. five wrong passwords: the fifth shows "Demasiados intentos. Vuelve a
#      intentar en 0:30" in shinymanager's red alert, and it counts down;
#   2. the RIGHT password during the wait: refused, the log says so, no
#      sign-in;
#   3. when the wait ends the alert goes, and the right password signs in;
#   4. the log: the counter's failed writes are said ("not saved"), and
#      neither the typed wrong password nor the user name appears in a
#      counter line.
# Screenshots in ARR_REGISTRO (or the R session's tempdir(): never inside
# the repo, which is public -- the sign-in page shows the test user).
# Needs HOPDESK_TEST_USER / HOPDESK_TEST_PASS; Chrome turn (one at a time).
# Run from project root:  Rscript tests/test_t162_login_chromote.R
# =============================================================================
cat("=== test_t162_login_chromote ===\n\n")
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
capturas <- Sys.getenv("ARR_REGISTRO", file.path(tempdir(), "capturas_t162"))
dir.create(capturas, recursive = TRUE, showWarnings = FALSE)
unlink(file.path(capturas, "t162_*.png"))
PORT <- 39062L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_ESCRITURA = "403", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                     repo, repo), PORT, timeout_s = 300),
                error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca en dev con las escrituras negadas (403)", !is.null(app))) quit(status = 1L)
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
texto_alerta <- function() ev("(function(){ var a = document.querySelector('[id$=\"msg_auth\"]'); return a && a.offsetParent !== null ? a.textContent.trim() : ''; })()")
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"),
  error = function(e) FALSE))
# One attempt: the user, the password, Enter in the password; waits for the
# server's answer (a new red alert).
intento <- function(pwd) {
  ev("(function(){ var a = document.querySelector('[id$=\"msg_auth\"]'); if (a) a.remove(); return true; })()")
  escribir("auth-user_id", U)
  escribir("auth-user_pwd", pwd)
  tecla_enter()
  poll_until(function() nzchar(texto_alerta()) || dentro(), timeout_s = 60, interval_s = 0.25)
  Sys.sleep(0.6)   # the notice comes in the same flush; give the guard its tick
  texto_alerta()
}

b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("se ve el formulario de entrada",
   poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id') && !!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"),
                                         error = function(e) FALSE)), timeout_s = 120))
ok("la sesión de la página de entrada ya arrancó (secure_server resolved)",
   poll_until(function() any(grepl("secure_server\\(\\) resolved", registro())), timeout_s = 120))
Sys.sleep(1.5)
ok("la página trae el texto de la espera (cuentas.entrar.espera)",
   isTRUE(ev("!!(window.HD_I18N && window.HD_I18N['cuentas.entrar.espera'])")))

# ── 1. five wrong passwords ─────────────────────────────────────────────────
MALA <- paste0(P, "-t162-mala")
textos <- vapply(1:5, function(i) intento(MALA), character(1))
captura("t162_1_quinto_fallo.png")
ok("1a las cuatro primeras: el texto de siempre (sin espera)", !any(grepl("Demasiados", textos[1:4])))
ok(sprintf("1b la quinta: «Demasiados intentos... en 0:3x/0:2x» (%s)", textos[5]),
   grepl("^Demasiados intentos\\. Vuelve a intentar en 0:(30|29|28|27)\\.$", textos[5]))
Sys.sleep(2.2)
t2 <- texto_alerta()
ok(sprintf("1c la cuenta regresiva baja (%s)", t2),
   grepl("en 0:2[0-9]\\.$", t2) && !identical(t2, textos[5]))

# ── 2. the right password during the wait ───────────────────────────────────
n0 <- length(registro())
t3 <- intento(P)
captura("t162_2_correcta_en_espera.png")
ok("2a la contraseña CORRECTA durante la espera: no entra, y el aviso sigue",
   !dentro() && grepl("^Demasiados intentos", t3))
ok("2b el log dice que se rechazó durante la espera, sin contarla",
   any(grepl("attempt during a sign-in wait refused", registro()[seq_along(registro()) > n0])))

# ── 3. the wait ends ────────────────────────────────────────────────────────
se_fue <- poll_until(function() !nzchar(texto_alerta()), timeout_s = 45, interval_s = 0.5)
ok("3a al terminar la espera, la alerta se va", se_fue)
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("3b pasada la espera, la correcta entra (con S3 sin poder escribir)",
   poll_until(function() dentro(), timeout_s = 300, interval_s = 1))
captura("t162_3_dentro.png")

# ── 4. the log ──────────────────────────────────────────────────────────────
l <- registro()
cont <- l[grepl("login counter|sign-in wait|T162", l)]
ok("4a el contador dice que no pudo guardar (403) y siguió en el proceso",
   any(grepl("login counter not saved \\([0-9a-f]{8}\\)", cont)))
ok("4b ninguna línea del contador trae la contraseña escrita ni el usuario",
   length(cont) > 0L && !any(grepl(MALA, cont, fixed = TRUE)) && !any(grepl(tolower(U), tolower(cont), fixed = TRUE)))
e <- l[grepl("Warning: Error in|Execution halted", l)]
ok("sin errores de R en el log de la app", !length(e))
if (length(e)) cat("     ", head(e, 5), sep = "\n     ")
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
