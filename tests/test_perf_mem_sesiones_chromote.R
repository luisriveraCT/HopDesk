# =============================================================================
# tests/test_perf_mem_sesiones_chromote.R
# PERF-MEM with the REAL app: a closed session must not stay in memory.
# Production ran out of memory on 2026-12-09 (shinyapps, 1 GB). Two causes,
# both fixed in PERF-MEM (see tests/test_perf_mem_registro.R for the unit
# side): loaders registered inside server() kept their session's frame in the
# process-global .SYNC_REGISTRY, and shiny 1.11's reactiveTimer() kept a
# closed session scheduled (and held) until its next fire.
#
# It starts app.R through tests/helpers/arranque_app.R (own Rscript, dev
# bucket, no S3 writes), with a probe inside the app process that prints, on
# request, one line:
#   [PERFMEM] vivo=<MB after gc()> marco=<registry functions whose environment
#   is a session frame> cerradas=<shiny timers pending for a CLOSED session>
#   abiertas=<intervals (s) of the timers of open sessions>
# and requires:
#   1. with a session open (after Panorama's clock fired once), its 60 s and
#      30 min timers are scheduled (the clocks still run);
#   2. 10 s after closing: no registry function holds a session frame, and no
#      shiny timer is pending for a closed session;
#   3. memory comes back: after 1 session opened and closed (R1) and after 3
#      more (R2), both measured 70 s after closing, R2 - R1 < LIMITE_MB;
#      and it is back already 10 s after closing, not only at 70 s
#      (PERF-MEM-b): +10 s minus +70 s < LIMITE_10S_MB, for 1 and for 3;
#   4. no "Warning: Error in" / "Execution halted" in the app's output.
# Mutants (ARR_RAIZ=<checkout with the change undone>): without the
# re-enclosing, 2 fails on "marco"; with Panorama's reactiveTimer back, 2
# fails on "cerradas"; with app.R's T144 gc() made inside server() again
# (PERF-MEM-b: it kept its own session alive while it ran), 3c and 3d fail
# by ~42 MB.
#
# Credentials from the environment (.Renviron.local), never the repo:
#   HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS
# Without them: SKIP, exit status 2 (a skip is never a pass).
# Run from project root:  Rscript tests/test_perf_mem_sesiones_chromote.R
# ARR_RAIZ=<checkout> runs that checkout's app.R. Takes ~9 minutes.
# =============================================================================
cat("=== test_perf_mem_sesiones_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
cred <- c(Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(cred))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS en .Renviron.local.\n",
      "     Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}
LIMITE_MB <- as.numeric(Sys.getenv("PERFMEM_LIMITE_MB", "20"))
LIMITE_10S_MB <- as.numeric(Sys.getenv("PERFMEM_LIMITE_10S_MB", "10"))
ESPERA_CIERRE_S <- 70     # longest short timer is Panorama's 60 s: anything it held is gone by then
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
raiz <- Sys.getenv("ARR_RAIZ", repo)
PORT <- 39041L
pedido <- tempfile("perfmem_pedido_"); pedido_js <- gsub("\\\\", "/", pedido)

# The probe, inside the app process. A file appearing = one [PERFMEM] line.
SONDA <- sprintf('
local({
  estado <- function() {
    g <- gc(); vivo <- sum(g[, 2])
    reg <- get0(".SYNC_REGISTRY", envir = globalenv(), ifnotfound = list())
    fns <- list(); for (e in reg) for (f in list(e$loader, e$per_session_loader)) if (is.function(f)) fns[[length(fns) + 1L]] <- f
    marco <- sum(vapply(fns, function(f) { en <- environment(f); !(identical(en, globalenv()) || isNamespace(en)) }, logical(1)))
    tc <- shiny:::timerCallbacks; tt <- tc$.times
    cerradas <- 0L; abiertas <- numeric()
    for (r in seq_len(nrow(tt))) {
      f <- tc$.funcs$get(as.character(tt$id[r])); s <- if (is.function(f)) get0("session", envir = environment(f), inherits = FALSE)
      if (is.null(s) || !is.environment(s)) next
      if (isTRUE(tryCatch(s$isClosed(), error = function(e) FALSE))) cerradas <- cerradas + 1L
      else abiertas <- c(abiertas, round((tt$time[r] - tt$scheduled[r]) / 1000))
    }
    cat(sprintf("[PERFMEM] vivo=%%.1f marco=%%d cerradas=%%d abiertas=%%s\\n", vivo, marco, cerradas,
                paste(sort(unique(abiertas)), collapse = ",")), file = stderr())
  }
  f <- function() { if (file.exists("%s")) { unlink("%s"); tryCatch(estado(), error = function(e)
    cat("[PERFMEM] error ", conditionMessage(e), "\\n", file = stderr())) }; later::later(f, 1) }
  later::later(f, 1)
})
', pedido_js, pedido_js)
app <- NULL; navegadores <- list()

registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
estado <- function() {
  n0 <- length(registro()); file.create(pedido)
  if (!poll_until(function() any(grepl("^\\[PERFMEM\\]", utils::tail(registro(), -n0))), timeout_s = 120, interval_s = 1))
    stop("the probe did not answer")
  l <- utils::tail(grep("^\\[PERFMEM\\]", utils::tail(registro(), -n0), value = TRUE), 1)
  if (grepl("error", l)) stop(l)
  campo <- function(k) sub(paste0(".*", k, "=([^ ]*).*"), "\\1", l)
  ab <- campo("abiertas")
  list(linea = l, vivo = as.numeric(campo("vivo")), marco = as.integer(campo("marco")),
       cerradas = as.integer(campo("cerradas")), abiertas = if (nzchar(ab)) as.numeric(strsplit(ab, ",")[[1]]) else numeric())
}
ev <- function(b, js) { r <- b$Runtime$evaluate(js, returnByValue = TRUE); if (!is.null(r$exceptionDetails)) stop("JS"); r$result$value }
dentro <- function(b) isTRUE(tryCatch(ev(b, "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
TERMINADA <- "(function(seg){ var o = document.getElementById('hopdesk-loading'); var H = window._hld, se = H && H.salida;
  var visible = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  if (se && se.motivo) return !visible; return !visible && document.readyState === 'complete' && seg >= 10; })"
terminada <- function(b, t0) dentro(b) && isTRUE(tryCatch(ev(b, sprintf("%s(%.0f)", TERMINADA, as.numeric(Sys.time() - t0, units = "secs"))), error = function(e) FALSE))
entrar <- function() {
  b <- new_chromote_session(); navegadores[[length(navegadores) + 1L]] <<- b
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  poll_until(function() isTRUE(tryCatch(ev(b, "!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 90)
  ev(b, sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(cred[1], auto_unbox = TRUE), jsonlite::toJSON(cred[2], auto_unbox = TRUE)))
  Sys.sleep(0.5); t0 <- Sys.time()
  ev(b, "document.getElementById('auth-go_auth').click(); true")
  cargo <- poll_until(function() terminada(b, t0), timeout_s = 300, interval_s = 1)
  for (v in c("CAL", "VEN", "PH", "BNC", "IC", "PSV", "FC", "RPT", "PAN")) {   # every tab, ending on Panorama
    vis <- isTRUE(tryCatch(ev(b, sprintf("(function(){ var a = document.querySelector(\".nav-link[data-value='%s']\"); return !!a && a.offsetParent !== null; })()", v)), error = function(e) FALSE))
    if (vis) { ev(b, sprintf("document.querySelector(\".nav-link[data-value='%s']\").click(); true", v)); Sys.sleep(3) }
  }
  cat(sprintf("   sesión %d: cargó=%s en %.0f s\n", length(navegadores), isTRUE(cargo), as.numeric(Sys.time() - t0, units = "secs")))
  list(b = b, cargo = isTRUE(cargo))
}
cerrar <- function(s) try(s$b$close(), silent = TRUE)
mostrar <- function(et, e) cat(sprintf("   %-34s %s\n", et, sub("^\\[PERFMEM\\] ", "", e$linea)))

tryCatch({
  app <- start_bg_app(paste0(SONDA, sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                            raiz, repo)), PORT, timeout_s = 300)
  Sys.sleep(15); e0 <- estado(); mostrar("base, sin sesiones", e0)

  # ── 1 session: its clocks run while open; nothing of it stays after closing
  s1 <- entrar()
  ok("1a the first session loads", s1$cargo)
  Sys.sleep(65)   # Panorama's 60 s clock fires at least once (reactiveTimer's bug needs one fire)
  e1 <- estado(); mostrar("1 sesión abierta, +65 s", e1)
  ok("1b open session: Panorama's 60 s clock is scheduled", 60 %in% e1$abiertas)
  ok("1c open session: the 30 min SAP refresh (autoInvalidate) is scheduled", 1800 %in% e1$abiertas)
  cerrar(s1); Sys.sleep(10)
  e1c <- estado(); mostrar("cerrada, +10 s", e1c)
  ok("2a closed: no registry function holds a session frame", identical(e1c$marco, 0L))
  ok("2b closed: no shiny timer pending for the closed session", identical(e1c$cerradas, 0L))
  Sys.sleep(ESPERA_CIERRE_S - 10)
  r1 <- estado(); mostrar(sprintf("cerrada, +%d s (R1)", ESPERA_CIERRE_S), r1)
  ok(sprintf("3c closed: memory already back at +10 s: %.1f - %.1f = %.1f MB < %.0f MB",
             e1c$vivo, r1$vivo, e1c$vivo - r1$vivo, LIMITE_10S_MB), e1c$vivo - r1$vivo < LIMITE_10S_MB)

  # ── 3 more, then all closed: memory must come back to R1 ─────────────────
  ses <- list(entrar(), entrar(), entrar())
  ok("3a the three sessions load", all(vapply(ses, `[[`, logical(1), "cargo")))
  Sys.sleep(65)
  e3 <- estado(); mostrar("3 sesiones abiertas, +65 s", e3)
  for (s in ses) cerrar(s)
  Sys.sleep(10)
  e3c <- estado(); mostrar("las 3 cerradas, +10 s", e3c)
  ok("2c three closed: no registry function holds a session frame", identical(e3c$marco, 0L))
  ok("2d three closed: no shiny timer pending for a closed session", identical(e3c$cerradas, 0L))
  Sys.sleep(ESPERA_CIERRE_S - 10)
  r2 <- estado(); mostrar(sprintf("las 3 cerradas, +%d s (R2)", ESPERA_CIERRE_S), r2)
  ok(sprintf("3d three closed: memory already back at +10 s: %.1f - %.1f = %.1f MB < %.0f MB",
             e3c$vivo, r2$vivo, e3c$vivo - r2$vivo, LIMITE_10S_MB), e3c$vivo - r2$vivo < LIMITE_10S_MB)
  ok(sprintf("3b memory comes back: R2 - R1 = %.1f MB < %.0f MB (base %.1f, R1 %.1f, R2 %.1f)",
             r2$vivo - r1$vivo, LIMITE_MB, e0$vivo, r1$vivo, r2$vivo), r2$vivo - r1$vivo < LIMITE_MB)
  e <- errores()
  ok("4 no error in the app's output", !length(e))
  if (length(e)) cat(paste0("      | ", utils::head(e, 8)), sep = "\n")
}, error = function(e) ok(paste("the run itself:", conditionMessage(e)), FALSE),
finally = {
  for (b in navegadores) try(b$close(), silent = TRUE)
  if (!is.null(app)) {
    if (nzchar(Sys.getenv("ARR_REGISTRO"))) try(writeLines(registro(), file.path(Sys.getenv("ARR_REGISTRO"), "perf_mem_app.log")))
    stop_bg_app(app)
  }
  unlink(pedido)
})

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
