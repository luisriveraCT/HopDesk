# =============================================================================
# tests/test_perf9_salidas_chromote.R
# PERF9 with the REAL app: each opening writes one [SALIDAS] line, the
# browser lets go of its listeners, sessions opening together see each other,
# and measuring costs little.
#
# It starts app.R through tests/helpers/arranque_app.R (own Rscript, dev
# bucket, no S3 writes) and reads the app's own log:
#   1. one session alone: one [SALIDAS] with the same s= as its [TIEMPO]; outputs
#      and a top list; vivas>=1, abriendo=0/max=0; only the line's alphabet and
#      no run of 4+ digits; after the line, 0 '.hdsalidas' handlers left in the
#      page and section S finished; its own cost (costo=) under COSTO_MS;
#   2. three sessions signing in at the same moment: three [SALIDAS], at least
#      one with abriendo>0 and solape>0;
#   3. A/B of the cost: AB_N openings with section S off (window.hdSinSalidas,
#      set before the page loads) and AB_N with it on, one at a time,
#      alternating; the median quieta= of each is printed and compared with
#      AB_AVISO_MS (informative: a single opening varies by seconds in dev;
#      costo= in 1 is the exact measure). With S off: no [SALIDAS] line.
#   4. no "Warning: Error in" / "Execution halted" in the app's output.
#
# Credentials from the environment (.Renviron.local), never the repo:
#   HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS
# Without them: SKIP, exit status 2 (a skip is never a pass).
# Run from project root:  Rscript tests/test_perf9_salidas_chromote.R
# Takes ~10-15 minutes. PERF9_LOG=<file> keeps a copy of the app's log.
# =============================================================================
cat("=== test_perf9_salidas_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || is.na(x[1])) y else x
cred <- c(Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(cred))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS en .Renviron.local.\n",
      "     Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}
COSTO_MS    <- as.numeric(Sys.getenv("PERF9_COSTO_MS", "100"))
AB_N        <- as.integer(Sys.getenv("PERF9_AB_N", "3"))
AB_AVISO_MS <- 100
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
# Three tabs of one headless Chrome: two of them are in the background, and Chrome
# slows their timers (to 1 per minute after 5 min) -- the page's send queue with
# them. Before the first session: no background throttling in this test.
chromote::set_chrome_args(unique(c(chromote::get_chrome_args(), "--disable-background-timer-throttling",
                                   "--disable-renderer-backgrounding", "--disable-backgrounding-occluded-windows")))
repo <- normalizePath(".", winslash = "/")
PORT <- 39043L
app <- NULL; navegadores <- list()

registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
campo <- function(l, k) sub(paste0("^.* ", k, "=([^ ]*).*$"), "\\1", l)
segundos <- function(x) suppressWarnings(as.numeric(sub("s$", "", x)))
# The app's output and error files grow separately: a mark is one count per file.
marca <- function() c(length(readLines(app$proc$get_output_file(), warn = FALSE)), length(readLines(app$proc$get_error_file(), warn = FALSE)))
nuevas <- function(n0, etiqueta) {
  desde <- function(x, n) if (n < length(x)) x[(n + 1L):length(x)] else character()
  l <- c(desde(readLines(app$proc$get_output_file(), warn = FALSE), n0[1]), desde(readLines(app$proc$get_error_file(), warn = FALSE), n0[2]))
  l[startsWith(l, etiqueta)]
}
ev <- function(b, js) { r <- b$Runtime$evaluate(js, returnByValue = TRUE); if (!is.null(r$exceptionDetails)) stop("JS"); r$result$value }

preparar <- function(sin_salidas = FALSE) {
  b <- new_chromote_session(); navegadores[[length(navegadores) + 1L]] <<- b
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  if (sin_salidas) invisible(b$Page$addScriptToEvaluateOnNewDocument(source = "window.hdSinSalidas = true;"))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE, timeout_ = 180))   # R may be busy with other openings
  if (!poll_until(function() isTRUE(tryCatch(ev(b, "!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 90))
    stop("no sign-in page")
  ev(b, sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(cred[1], auto_unbox = TRUE), jsonlite::toJSON(cred[2], auto_unbox = TRUE)))
  Sys.sleep(0.5)
  b
}
pulsar <- function(b) ev(b, "document.getElementById('auth-go_auth').click(); true")
cerrar_todos <- function() { for (b in navegadores) try(b$close(), silent = TRUE); navegadores <<- list() }

# Waits for `n` [TIEMPO] lines after n0 (the openings' finals) and then their [SALIDAS].
esperar <- function(n0, n, con_salidas = TRUE, timeout_s = 360) {
  poll_until(function() length(nuevas(n0, "[TIEMPO]")) >= n, timeout_s = timeout_s, interval_s = 2)
  if (con_salidas) poll_until(function() length(nuevas(n0, "[SALIDAS]")) >= n, timeout_s = 90, interval_s = 1)
  Sys.sleep(2)
  list(tiempo = nuevas(n0, "[TIEMPO]"), salidas = nuevas(n0, "[SALIDAS]"))
}
handlers <- function(b) ev(b, "(function(){ var e = (window.jQuery && jQuery._data(document, 'events')) || {}, n = 0;
  for (var t in e) for (var i = 0; i < e[t].length; i++) if (String(e[t][i].namespace || '').indexOf('hdsalidas') >= 0) n++;
  var s = window.hdDiag && window.hdDiag.salidas; return { n: n, fin: !!(s && s.fin), hay: !!s }; })()")
ALFABETO <- "^[][A-Za-z0-9_.:*#@/=,+ -]+$"

tryCatch({
  app <- start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                              repo, repo), PORT, timeout_s = 300)
  Sys.sleep(10)

  # ── 1. one session alone ──────────────────────────────────────────────────
  n0 <- marca()
  b1 <- preparar(); pulsar(b1)
  r1 <- esperar(n0, 1L)
  l1 <- r1$salidas[1]; t1 <- r1$tiempo[1]
  cat("   ", substr(l1 %||% "(sin línea)", 1, 400), "...\n")
  ok("1a one [SALIDAS] line, with the same s= as its [TIEMPO]",
     length(r1$salidas) == 1L && identical(campo(l1, "s"), campo(t1, "s")))
  ok("1b it saw outputs and lists the ones that end last",
     isTRUE(as.integer(campo(l1, "n")) > 0L) && !identical(campo(l1, "top"), "-"))
  ok("1c alone: vivas>=1, abriendo=0/max=0, solape=0.0s", isTRUE(as.integer(campo(l1, "vivas")) >= 1L) &&
       identical(campo(l1, "abriendo"), "0/max=0") && identical(campo(l1, "solape"), "0.0s"))
  # PERF14: utc= (the line's own time, right after the tag) is the one field with a
  # 4-digit run (the year); it must be exactly that time, and nothing else may have one.
  UTC_CAMPO <- " utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z "
  ok("1d only the line's alphabet, its utc= time right after the tag, no other run of 4+ digits",
     grepl(ALFABETO, l1) && grepl(paste0("\\[SALIDAS\\]", UTC_CAMPO, "n="), l1) &&
       !grepl("[0-9]{4,}", sub(UTC_CAMPO, " ", l1)))
  h <- handlers(b1)
  ok("1e after the line: section S finished, 0 '.hdsalidas' handlers left in the page", isTRUE(h$hay) && isTRUE(h$fin) && identical(h$n, 0L))
  costo <- suppressWarnings(as.numeric(sub("ms/.*$", "", campo(l1, "costo"))))
  ok(sprintf("1f measuring cost %s ms in the whole opening (limit %g ms)", format(costo), COSTO_MS), isTRUE(costo < COSTO_MS))
  cerrar_todos(); Sys.sleep(5)

  # ── 2. three at the same moment ───────────────────────────────────────────
  n0 <- marca()
  bs <- list(preparar(), preparar(), preparar())
  for (b in bs) pulsar(b)
  r2 <- esperar(n0, 3L, timeout_s = 600)   # three together: the last one waits for the other two
  for (l in r2$salidas) cat("    ", sub("^.* (vivas=.*)$", "\\1", l), "\n")
  ok("2a three [SALIDAS] lines", length(r2$salidas) == 3L)
  ab <- vapply(r2$salidas, function(l) as.integer(sub("/.*$", "", campo(l, "abriendo"))), integer(1))
  mx <- vapply(r2$salidas, function(l) as.integer(sub("^.*max=", "", campo(l, "abriendo"))), integer(1))
  so <- vapply(r2$salidas, function(l) segundos(campo(l, "solape")), numeric(1))
  ok("2b they saw each other: some abriendo>0 (at the start or at most) and solape>0", any(ab > 0L | mx > 0L) && any(so > 0))
  cat(sprintf("    app->datos solo: %s | juntas: %s\n", campo(r1$tiempo[1], "datos"),
              paste(vapply(r2$tiempo, function(l) campo(l, "datos"), ""), collapse = " ")))
  cerrar_todos(); Sys.sleep(5)

  # ── 3. A/B of the cost: off / on, alternating, one at a time ──────────────
  q <- list(off = numeric(), on = numeric()); sin_linea <- TRUE
  for (i in seq_len(AB_N)) for (modo in c("off", "on")) {
    n0 <- marca()
    b <- preparar(sin_salidas = modo == "off"); pulsar(b)
    r <- esperar(n0, 1L, con_salidas = modo == "on")
    if (modo == "off") sin_linea <- sin_linea && length(r$salidas) == 0L && !isTRUE(handlers(b)$hay)
    q[[modo]] <- c(q[[modo]], segundos(campo(r$tiempo[1], "quieta")))
    cerrar_todos(); Sys.sleep(5)
  }
  dif_ms <- (stats::median(q$on) - stats::median(q$off)) * 1000
  cat(sprintf("    quieta sin S: %s | con S: %s | diferencia de medianas: %+.0f ms%s\n",
              paste(q$off, collapse = " "), paste(q$on, collapse = " "), dif_ms,
              if (dif_ms > AB_AVISO_MS) "  << AVISO: más de 100 ms (informativo; ver costo= de 1f)" else ""))
  ok("3a with section S off (window.hdSinSalidas): no [SALIDAS] line and no section S in the page", sin_linea)
  ok("3b the A/B ran: every opening has its quieta", length(q$off) == AB_N && length(q$on) == AB_N && !anyNA(c(q$off, q$on)))

  # ── 4. no app errors ──────────────────────────────────────────────────────
  e <- errores()
  if (length(e)) cat(paste("   ", utils::head(e, 5)), sep = "\n")
  ok("4 no 'Warning: Error in' / 'Execution halted' in the app's output", !length(e))
}, error = function(e) {
  cat(" FAIL: the run stopped:", conditionMessage(e), "\n"); .fail <<- .fail + 1L
}, finally = {
  cerrar_todos()
  if (!is.null(app) && nzchar(Sys.getenv("PERF9_LOG"))) try(writeLines(registro(), Sys.getenv("PERF9_LOG")), silent = TRUE)
  if (!is.null(app)) try(stop_bg_app(app), silent = TRUE)
})

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
