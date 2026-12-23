# =============================================================================
# tests/test_sesion_pase_chromote.R
# Sesión persistente, end to end, in the REAL app (dev, arranque_app.R: reads
# from dev, S3 writes skipped). What Luis sees on his phone, with the R
# process restart standing in for shinyapps' Idle Timeout:
#   1. sign in with the password: the browser gets the pass cookie (HttpOnly,
#      Secure, SameSite=Lax, Path=/) and JavaScript cannot see it;
#   2. the R process is killed and started again (every shinymanager token
#      is gone): the OLD address (?token= of the dead process) comes in
#      WITHOUT the sign-in form, with a new token and a rotated cookie;
#   3. «Salir»: the cookie goes and the server rows too; the next visit shows
#      the sign-in form.
# The pass table (hd-admin/sesion_pases.rds) lives in a temp file shared by
# both processes (the harness skips S3 writes). HOPDESK_PASE_KEY is a fake
# key set here. Needs HOPDESK_TEST_USER / HOPDESK_TEST_PASS; Chrome turn.
# Run from project root:  Rscript tests/test_sesion_pase_chromote.R
# =============================================================================
cat("=== test_sesion_pase_chromote ===\n\n")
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
repo  <- normalizePath(".", winslash = "/")
TABLA <- normalizePath(file.path(tempdir(), "sesion_pases_prueba.rds"), winslash = "/", mustWork = FALSE)
unlink(TABLA)
PORT  <- 39071L
BASE  <- sprintf("http://localhost:%d/", PORT)   # localhost: Chrome keeps Secure cookies there

# The real app, with the pass on (fake key) and its table in a file.
codigo_app <- sprintf('
Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s", HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas-e2e")
# Every use rotates here (production: only passes older than PASE_ROTAR_S),
# so the row counts below see each entry by pass.
options(hopdesk.pase_rotar_s = 0)
setwd("%s")
app <- source("tests/helpers/arranque_app.R")$value
# shinyAppFile() runs this file in a child of the global env, but app.R (and
# sesion_pase.R) live in the global env: the overrides must go there too.
assign("TABLA_E2E", "%s", envir = globalenv())
assign(".pase_tabla_leer", function() if (file.exists(TABLA_E2E)) .pase_completar(readRDS(TABLA_E2E)) else .pase_tabla_schema(), envir = globalenv())
assign(".pase_tabla_modificar", function(cambio) { t <- .pase_tabla_leer(); n <- cambio(t)
  if (!identical(n, t)) saveRDS(n, TABLA_E2E); TRUE }, envir = globalenv())
app', repo, repo, TABLA)

app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
arrancar <- function() tryCatch(start_bg_app(codigo_app, PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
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
formulario <- function() isTRUE(tryCatch(ev("(function(){ var f = document.getElementById('auth-user_id'); return !!f && f.offsetParent !== null; })()"), error = function(e) FALSE))
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
galleta <- function() {
  cs <- b$Network$getCookies(urls = list(BASE))$cookies
  for (c in cs) if (identical(c$name, "hd_pase")) return(c)
  NULL
}
url <- function() ev("location.href")
# The address the page was LOADED with (before replaceState took ?token= out).
url_cargada <- function() ev("performance.getEntriesByType('navigation')[0].name")
filas_tabla <- function() { t <- readRDS(TABLA); c(n = nrow(t), reemplazados = sum(!is.na(t$reemplazado))) }

app <- arrancar()
if (!ok("la app real arranca en dev con el pase encendido", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Network$enable())
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))

# ── 1. sign in with the password ────────────────────────────────────────────
invisible(b$Page$navigate(BASE, wait_ = TRUE))
ok("1a se ve el formulario de entrada", poll_until(formulario, timeout_s = 120))
Sys.sleep(1.5)
escribir("auth-user_id", U); escribir("auth-user_pwd", P); tecla_enter()
ok("1b la contraseña entra", poll_until(dentro, timeout_s = 300, interval_s = 1))
ok("1c el navegador recibió el pase", poll_until(function() !is.null(galleta()), timeout_s = 30, interval_s = 0.5))
g1 <- galleta()
ok("1d HttpOnly, Secure, SameSite=Lax, Path=/ (local, sin cabecera de shinyapps)",
   isTRUE(g1$httpOnly) && isTRUE(g1$secure) && identical(g1$sameSite, "Lax") && identical(g1$path, "/"))
ok("1e JavaScript NO ve el pase", !grepl("hd_pase", ev("document.cookie"), fixed = TRUE))
ok("1f la tabla tiene una fila, con huella y no con el nombre", {
  t <- readRDS(TABLA); nrow(t) == 1L && !any(grepl(tolower(U), tolower(unlist(t)), fixed = TRUE)) })
url_vieja <- url_cargada()
ok("1g la página se cargó con el ?token= de este proceso", grepl("token=", url_vieja, fixed = TRUE))
ok("1h con el pase en el navegador, ?token= sale de la barra de direcciones",
   poll_until(function() !grepl("token=", url(), fixed = TRUE), timeout_s = 20, interval_s = 0.5))
antes <- filas_tabla()
invisible(b$Page$reload())
Sys.sleep(2)
ok("1i recargar (sin token en la dirección) entra SIN formulario, por el pase",
   poll_until(dentro, timeout_s = 300, interval_s = 1) && !formulario())
ok("1j tras recargar el token tampoco se queda en la dirección y el pase rotó una vez",
   poll_until(function() !grepl("token=", url(), fixed = TRUE), timeout_s = 20, interval_s = 0.5) &&
     identical(unname(filas_tabla()), unname(antes + c(1L, 1L))))

# ── 2. the process dies (shinyapps' Idle Timeout) and the user comes back ──
stop_bg_app(app); app <- NULL
app <- arrancar()
if (!ok("2a el proceso arranca otra vez (todos los tokens de shinymanager se perdieron)", !is.null(app))) quit(status = 1L)
invisible(b$Page$navigate(url_vieja, wait_ = TRUE))
ok("2b la dirección VIEJA entra SIN formulario", poll_until(dentro, timeout_s = 300, interval_s = 1) && !formulario())
url_nueva <- url_cargada()
ok("2c entró con un token nuevo, que tampoco se queda en la dirección",
   grepl("token=", url_nueva, fixed = TRUE) && !identical(url_nueva, url_vieja) &&
     poll_until(function() !grepl("token=", url(), fixed = TRUE), timeout_s = 20, interval_s = 0.5))
g2 <- galleta()
ok("2d el pase rotó (otra cookie) y la tabla marca el viejo como reemplazado", {
  f <- filas_tabla(); !is.null(g2) && !identical(g2$value, g1$value) && f[["n"]] == 3L && f[["reemplazados"]] == 2L })
ok("2e el log dice que entró con el pase", any(grepl("[PASE] entered with the pass", registro(), fixed = TRUE)))

# ── 3. «Salir» ──────────────────────────────────────────────────────────────
ev("(function(){ var e = document.getElementById('btn_logout'); if (e) e.click(); return !!e; })()")
ok("3a Salir lleva al formulario", poll_until(formulario, timeout_s = 60, interval_s = 0.5))
ok("3b la cookie se borró", poll_until(function() is.null(galleta()), timeout_s = 20, interval_s = 0.5))
ok("3c la tabla ya no tiene pases de ese usuario", nrow(readRDS(TABLA)) == 0L)
invisible(b$Page$navigate(url_nueva, wait_ = TRUE))
Sys.sleep(3)
ok("3d volver a la dirección de antes: formulario (ni el token ni el pase sirven)", poll_until(formulario, timeout_s = 60) && !dentro())

l <- registro()
e <- l[grepl("Warning: Error in|Execution halted", l)]
ok("sin errores de R en el log de la app", !length(e))
if (length(e)) cat("     ", head(e, 5), sep = "\n     ")
ok("ningún renglón del log trae el pase", !any(grepl(g1$value, l, fixed = TRUE)) && !any(grepl(g2$value, l, fixed = TRUE)))
unlink(TABLA)
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
