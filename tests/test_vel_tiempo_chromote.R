# =============================================================================
# tests/test_vel_tiempo_chromote.R  (VEL-TIEMPO)
# The REAL app on dev (tests/helpers/arranque_app.R: own Rscript, dev bucket,
# no S3 writes), opened from the sign-in page in a headless Chrome at
# 1293 x 632, signed in as the Networks client test user. Requires, in the
# app's own R output:
#   - exactly ONE [TIEMPO] line for the opening (the sign-in session that
#     closes on the reload writes none), in the line's format;
#   - desde=clic (the sign-in marks crossed the reload), proceso_nuevo=si
#     (first real session of a fresh process), cid=<slug>;
#   - plausible numbers against this test's own stopwatch: recarga > 0,
#     app <= datos, |app - (click -> overlay gone, as seen here)| <= 4 s,
#     kb_datos > 0; and hd-tiempo is gone from sessionStorage.
# Credentials from the environment (.Renviron.local), never printed; without
# them: SKIP, exit 2 (never a pass). Chromote needs the machine's turn.
# Run from project root:  Rscript tests/test_vel_tiempo_chromote.R
#   VT_RENVIRON  extra .Renviron files to read, separated by ";" (a worktree has none)
# =============================================================================
cat("=== test_vel_tiempo_chromote ===\n\n")
for (f in c(".Renviron.local", strsplit(Sys.getenv("VT_RENVIRON"), ";", fixed = TRUE)[[1]]))
  if (nzchar(f) && file.exists(f)) readRenviron(f)
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba(leer_local = FALSE)   # PENDIENTES 436
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
if (identical(Sys.getenv("HOPDESK_PRODUCTION"), "1")) stop("HOPDESK_PRODUCTION=1: this test only runs on dev")
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) { cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / _PASS. Esta prueba NO paso: no se corrio.\n"); quit(status = 2L) }

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 39041L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
LINEA <- "\\[TIEMPO\\] utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z entrada=(-|[0-9.]+s) escribir=(-|[0-9.]+s) recarga=(-|[0-9.]+s) app=(-|[0-9.]+s) datos=(nunca|[0-9.]+s) quieta=(nunca|[0-9.]+s) kb_datos=(-|[0-9]+) kb_quieta=(-|[0-9]+) total=(-|[0-9.]+s) desde=(clic|pagina) proceso_nuevo=(si|no) proceso=[0-9]+s motivo=(quitar|tope|error|-) oculta=(si|no|-) oculta_s=(-|[0-9.]+s) vuelta=(-|nunca|[0-9.]+s) soltada=(cuadros|directa|tope|error|-) conexion=(-|[0-9.]+s) s=(-|[0-9]+) cid=(-|[a-z0-9-]+)( cierre=si)?$"
campo <- function(l, k) { m <- regmatches(l, regexpr(paste0(" ", k, "=[^ ]+"), l)); if (!length(m)) NA_character_ else sub(paste0("^ ", k, "="), "", m) }
seg <- function(x) suppressWarnings(as.numeric(sub("s$", "", x)))

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal"); setwd("%s"); source("tests/helpers/arranque_app.R")$value', repo),
                             PORT, timeout_s = 300), error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("the real app starts on dev", !is.null(app))) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
# The cost of each paso() call (the 250 ms poll), timed in the page itself:
# setInterval wrapped before any script runs; only the callback whose source
# is section T's paso (it mentions quietoDesde) is timed.
COSTO_JS <- "(function(){ var si = window.setInterval; window.__vtCostos = [];
  window.setInterval = function(f, ms){ if (typeof f === 'function' && String(f).indexOf('quietoDesde') >= 0) {
      var g = f; f = function(){ var t0 = performance.now(); try { return g.apply(this, arguments); } finally { window.__vtCostos.push(performance.now() - t0); } };
    } return si.apply(this, [f, ms].concat([].slice.call(arguments, 2))); }; })();"
invisible(b$Page$addScriptToEvaluateOnNewDocument(source = COSTO_JS))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("the sign-in form shows", poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60))
Sys.sleep(2)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5)
t_clic <- Sys.time()
ev("document.getElementById('auth-go_auth').click(); true")
ok("the click left the sign-in marks in sessionStorage (numbers only)", isTRUE(tryCatch(ev(
  "(function(){ var v = JSON.parse(sessionStorage.getItem('hd-tiempo') || 'null'); return !!v && Object.keys(v).sort().join(',') === 'a,b,c' &&
     typeof v.a === 'number' && typeof v.c === 'number'; })()"), error = function(e) FALSE)))
# Overlay gone, as this test sees it (polled each 0.25 s): the same moment the browser calls d.
gone <- function() isTRUE(tryCatch(ev(
  "(function(){ var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
     var vis = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
     return !!(se && se.motivo) && !vis && !!document.querySelector('.navbar a[data-value]'); })()"), error = function(e) FALSE))
poll_until(gone, timeout_s = 300, interval_s = 0.25)
t_app <- as.numeric(Sys.time() - t_clic, units = "secs")
ok(sprintf("the app loaded (overlay gone %.1f s after the click, by this test's clock)", t_app), gone())
ok("hd-tiempo is gone from sessionStorage on the app page", isTRUE(tryCatch(ev("sessionStorage.getItem('hd-tiempo') === null"), error = function(e) FALSE)))
poll_until(function() any(grepl("[TIEMPO]", registro(), fixed = TRUE)), timeout_s = 330, interval_s = 1)
Sys.sleep(3)
l <- grep("[TIEMPO]", registro(), fixed = TRUE, value = TRUE)
l <- sub("^.*(\\[TIEMPO\\])", "\\1", l)
cat("      |", l, sep = "\n      | "); cat("\n")
ok("exactly ONE [TIEMPO] line (the sign-in session closing on the reload writes none)", length(l) == 1L)
l <- l[1]
ok("... in the line's format (only numbers and known words)", isTRUE(grepl(LINEA, l)))
ok("... desde=clic, proceso_nuevo=si, a client slug, no cierre", identical(campo(l, "desde"), "clic") &&
     identical(campo(l, "proceso_nuevo"), "si") && grepl("^[a-z0-9-]+$", campo(l, "cid")) && !grepl("cierre=si", l, fixed = TRUE))
ok("... recarga > 0, entrada and escribir measured", isTRUE(seg(campo(l, "recarga")) > 0) && !is.na(seg(campo(l, "entrada"))) &&
     !is.na(seg(campo(l, "escribir"))))
ok(sprintf("... app=%s agrees with this test's clock (%.1f s) within 4 s", campo(l, "app"), t_app),
   isTRUE(abs(seg(campo(l, "app")) - t_app) <= 4))
ok("... datos came, after the app; quieta after d; kb_datos > 0", isTRUE(seg(campo(l, "datos")) >= seg(campo(l, "app")) - 0.5) &&
     isTRUE(seg(campo(l, "quieta")) >= seg(campo(l, "app"))) && isTRUE(as.numeric(campo(l, "kb_datos")) > 0))
costos <- tryCatch(unlist(ev("window.__vtCostos || []")), error = function(e) numeric())
if (length(costos)) cat(sprintf("      paso(): %d llamadas, mediana %.3f ms, p95 %.3f ms, maximo %.3f ms\n",
                                length(costos), stats::median(costos), stats::quantile(costos, 0.95), max(costos)))
ok("paso() was timed in the page (its cost is printed above)", length(costos) > 10L)
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
