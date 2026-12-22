# =============================================================================
# tests/test_libro_sap_chromote.R
# Libro completo (SAP) in a real headless Chrome, against
# tests/helpers/vencidos_fixture_app.R with a big ledger (VEN_LIBRO_N = 12,000
# more AR rows, most of them not due yet):
#   1. the button is in Vencidos' bar and opens the read-only SAP viewer with
#      the WHOLE book (every row, future ones too), its header (read only);
#   2. a book that size paints in the engine's window mode (a few rows in the
#      DOM, not 12,000) and arrives in a few seconds;
#   3. search and the Ledger filter work over it; Excel is there; no row
#      actions (read only).
# Run from project root:  Rscript tests/test_libro_sap_chromote.R
# =============================================================================
cat("=== test_libro_sap_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  isTRUE(result)
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
N <- 12000L
PORT <- httpuv::randomPort()
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(VEN_LIBRO_N = "%d"); setwd("%s"); source("tests/helpers/vencidos_fixture_app.R")$value',
                                     N, repo), PORT, timeout_s = 90),
                error = function(e) { message(conditionMessage(e)); NULL })
b <- NULL
if (!ok("fixture app started (12,000 more SAP rows)", !is.null(app))) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

tryCatch({
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
V <- "ven-tabla-t-hdt"; L <- "ven-libro_sap_t-hdt"
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
poll_until(function() isTRUE(tryCatch(ev(sprintf("!!window.HDT && !!HDT.estado('%s')", V)), error = function(e) FALSE)), timeout_s = 60)
Sys.sleep(1)

# ── 1. The button and the whole book ────────────────────────────────────────
ok("1 the button «Libro completo (SAP)» is in Vencidos' bar, visible",
   isTRUE(ev("(function(){ var x = document.getElementById('ven-libro_sap'); return !!x && x.offsetParent !== null &&
     !!x.closest('.vencidos-barra'); })()")))
t0 <- Sys.time()
invisible(ev("document.getElementById('ven-libro_sap').click(); true"))
llego <- poll_until(function() isTRUE(tryCatch(ev(sprintf("!!document.querySelector('.modal.show #%s') && HDT.estado('%s').visibles.length > 0", L, L)),
                                               error = function(e) FALSE)), timeout_s = 60, interval_s = 0.2)
seg <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
cat(sprintf("    %d rows arrived in %.1f s\n", N + 3L, seg))
ok("1 it opens a modal with the viewer", llego)
e <- ev(sprintf("HDT.estado('%s')", L))
total <- length(unique(c(unlist(e$visibles), unlist(e$bloqueadas))))
ok(sprintf("1 every row of the book: %d (the fixture's 3 plus %d; Ver datos SAP shows only the overdue)", total, N), total == N + 3L)
ok("1 the header says it is read only",
   isTRUE(ev("(function(){ var m = document.querySelector('.modal.show'); return !!m && m.innerText.indexOf(hdT('tablas.libro_sap.solo_lectura')) >= 0; })()")) ||
   isTRUE(ev("(function(){ var m = document.querySelector('.modal.show'); return !!m && /Solo lectura|Read only/.test(m.innerText); })()")))

# ── 2. Window mode, in a few seconds ────────────────────────────────────────
ok(sprintf("2 it arrives in under 15 s (%.1f s)", seg), seg < 15)
ok(sprintf("2 window mode: %s, %d rows in the DOM", e$modo %||% "?", e$pintadas %||% -1L),
   identical(e$modo, "ventana") && (e$pintadas %||% 1e9) < 400)

# ── 3. Search, filter, Excel, read only ─────────────────────────────────────
invisible(ev(sprintf("(function(){ var i = document.querySelector('#%s input.hdt-buscar'); i.value = '50077'; i.dispatchEvent(new Event('input')); return true; })()", L)))
ok("3 search narrows the book (50077: one row)",
   poll_until(function() length(unlist(ev(sprintf("HDT.estado('%s').visibles", L)))) == 1L, timeout_s = 10))
invisible(ev(sprintf("(function(){ var i = document.querySelector('#%s input.hdt-buscar'); i.value = ''; i.dispatchEvent(new Event('input')); return true; })()", L)))
ok("3 Excel and the Ledger filter are there",
   isTRUE(ev(sprintf("!!document.querySelector('#%s [data-pieza=excel], #%s .hdt-excel, #%s button[data-accion=excel]')", L, L, L))) &&
   isTRUE(ev(sprintf("document.querySelector('#%s').innerText.indexOf('Ledger') >= 0", L))))
ok("3 read only: no row actions and no edit mode",
   isTRUE(ev(sprintf("!document.querySelector('#%s td.hdt-acc button, #%s .hdt-editar')", L, L))))
}, finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  stop_bg_app(app)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
