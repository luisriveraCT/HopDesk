# =============================================================================
# tests/test_mi_correo_movil_chromote.R
# Correo del usuario (4) on the phone. In the REAL app (tests/helpers/
# arranque_app.R: dev bucket, every S3 write voided), in a real headless
# Chrome at 390x844, signed in as the test client user:
#   1  the ⋯ sheet holds «Mi correo» (it moves #navbar_user_badge into Cuenta)
#   2  tapping it opens the «Mi correo» dialog with its e-mail field, and the
#      sheet gets out of the way
#   3  the dialog fits the screen (no sideways scroll)
#   4  no R error in the app's output
# Screenshots: tests/out/mi_correo_movil_*.png
# Run with the test environment (entorno_pruebas.R), cwd = this checkout.
# =============================================================================
cat("=== test_mi_correo_movil_chromote ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba(leer_local = FALSE)   # PENDIENTES 436
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS.\n     Esta prueba NO paso: no se corrio.\n")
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
PORT <- httpuv::randomPort()
dir.create("tests/out", showWarnings = FALSE)
unlink(Sys.glob("tests/out/mi_correo_movil_*.png"))
app <- NULL; b <- NULL
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); try(stop_bg_app(app), silent = TRUE) }
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
foto <- function(n) {
  p <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(p$data), sprintf("tests/out/mi_correo_movil_%s.png", n))
}
dentro <- function() isTRUE(tryCatch(ev("(function(){ var f = document.getElementById('auth-user_id');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
cargada <- function() dentro() && isTRUE(tryCatch(ev("(function(){ var o = document.getElementById('hopdesk-loading');
  return (!o || o.style.display === 'none' || o.classList.contains('hld-fadeout')) && document.readyState === 'complete'; })()"),
  error = function(e) FALSE))

tryCatch({
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                       raiz, repo), PORT, timeout_s = 300, www = file.path(raiz, "www")),
                  error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok("la app real arranca en dev", !is.null(app))) stop("sin app")
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 390L, height = 844L, deviceScaleFactor = 1, mobile = TRUE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  Sys.sleep(0.5)
  ev("document.getElementById('auth-go_auth').click(); true")
  poll_until(function() cargada() || length(errores()) > 0L, timeout_s = 300, interval_s = 1)
  ok("entró y terminó de cargar", cargada())
  # The badge is drawn once the user's data is in (it carries «Mi correo»).
  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('mic-abrir_boton')"), error = function(e) FALSE)),
             timeout_s = 120, interval_s = 1)
  ok("el botón «Mi correo» existe en la barra del usuario", isTRUE(ev("!!document.querySelector('#navbar_user_badge #mic-abrir_boton')")))
  texto <- ev("(document.getElementById('mic-abrir_boton')||{}).textContent || ''")
  cat("  botón:", if (grepl("@", texto)) "con correo (Correo: ...)" else trimws(texto), "\n")
  foto("1_panorama")

  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('hd-band-mas') && document.getElementById('hd-band-mas').offsetParent !== null"),
                                        error = function(e) FALSE)), timeout_s = 30, interval_s = 0.5)
  ok("1a el botón ⋯ se ve a 390 px", isTRUE(ev("!!document.getElementById('hd-band-mas') && document.getElementById('hd-band-mas').offsetParent !== null")))
  ev("document.getElementById('hd-band-mas').click(); true")
  poll_until(function() isTRUE(tryCatch(ev("!document.getElementById('hd-hoja').hidden"), error = function(e) FALSE)), timeout_s = 10, interval_s = 0.3)
  Sys.sleep(0.5)
  ok("1b la hoja ⋯ trae «Mi correo», visible y dentro de la pantalla",
     isTRUE(ev("(function(){ var x = document.getElementById('mic-abrir_boton'); if (!x || !x.closest('#hd-hoja') || x.offsetParent === null) return false;
       var r = x.getBoundingClientRect(); return r.width > 0 && r.left >= 0 && r.right <= window.innerWidth + 1; })()")))
  foto("2_hoja")

  ev("document.getElementById('mic-abrir_boton').click(); true")
  poll_until(function() isTRUE(tryCatch(ev("!!document.querySelector('.modal.show input[type=email], .modal.show input#mic-correo, .modal.show input')"),
                                        error = function(e) FALSE)), timeout_s = 20, interval_s = 0.5)
  Sys.sleep(0.8)
  ok("2a tocarlo abre el diálogo «Mi correo» con su campo",
     isTRUE(ev("!!document.querySelector('.modal.show input')")))
  ok("2b la hoja ⋯ se quita de en medio", isTRUE(ev("document.getElementById('hd-hoja').hidden")))
  ok("2c «Mi correo» volvió a la barra del usuario", isTRUE(ev("!document.getElementById('mic-abrir_boton').closest('#hd-hoja')")))
  ok("3 el diálogo cabe en la pantalla (sin desplazamiento lateral)",
     isTRUE(ev("(function(){ var d = document.querySelector('.modal.show .modal-dialog'); if (!d) return false; var r = d.getBoundingClientRect();
       return r.left >= 0 && r.right <= window.innerWidth + 1 && document.documentElement.scrollWidth <= window.innerWidth + 1; })()")))
  foto("3_dialogo")
  e <- errores()
  if (length(e)) cat(paste("  ", head(e, 5)), sep = "\n")
  ok("4 sin errores de R en la app", !length(e))
}, error = function(e) message("  ERROR: ", conditionMessage(e)), finally = limpiar())

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail || !.pass) quit(status = 1)
