# =============================================================================
# tests/test_movil_f2_empresas_chromote.R  (MÓVIL F2, the other Empresa
# columns) -- NEEDS THE CHROME TURN
# Intercompany's real module over fixed data (tests/helpers/interco_fixture_app.R,
# company map NTS / NCS), "Saldos por empresa y contraparte":
#   - on a phone (390x844) the Empresa column («Networks Trucking Services
#     (NTS)» on a laptop) shows the initials, and its bubble the full value;
#   - on a laptop (1293x632) the column is as before: «Name (INI)».
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_empresas_chromote.R
# =============================================================================
cat("=== test_movil_f2_empresas_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 39011L
S <- "ic-saldos_t-hdt"
LARGOS <- c(NTS = "Networks Trucking Services (NTS)", NCS = "Networks Crossdocking Services (NCS)")
b <- NULL; app <- NULL
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 30000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pantalla <- function(w, h, movil = FALSE)
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
abrir <- function() {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  poll_until(function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && HDT.estado('%s').visibles.length > 0", S, S))), timeout_s = 60)
}
EMP_JS <- sprintf("(function(){ var w = document.getElementById('%s'); if (!w) return null;
  var ths = Array.from(w.querySelectorAll('thead th')); var j = -1;
  ths.forEach(function (th, k) { if (j < 0 && /^Empresa\\b/.test(th.textContent.trim())) j = k; });
  if (j < 0) return { j: -1, celdas: [] };
  var filas = Array.from(w.querySelectorAll('tbody tr')).filter(function (tr) { return tr.children.length > j && tr.children[j].tagName === 'TD'; });
  return { j: j, celdas: filas.map(function (tr) { return tr.children[j].textContent.trim(); }).filter(function (x) { return x; }) }; })()", S)
BURBUJA_JS <- sprintf("(function(){ var w = document.getElementById('%s'), j = %%d;
  var td = Array.from(w.querySelectorAll('tbody tr')).map(function (tr) { return tr.children[j]; })
    .filter(function (td) { return td && td.tagName === 'TD' && td.textContent.trim(); })[0];
  if (!td) return null;
  var r = td.getBoundingClientRect();
  td.dispatchEvent(new MouseEvent('mousemove', { bubbles: true, clientX: r.x + 4, clientY: r.y + 4 }));
  return new Promise(function (ok) { setTimeout(function () {
    var t = document.querySelector('.hdt-tip:not([hidden]) .hdt-tip-texto');
    ok({ celda: td.textContent.trim(), burbuja: t ? t.textContent.trim() : null }); }, 900); }); })()", S)

tryCatch({
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(IC_FALLA = "", IC_SIN_PERMISO = "0", IC_VACIO = "0", IC_SIN_IC = "0", IC_RAIZ = "%s"); setwd("%s"); source("tests/helpers/interco_fixture_app.R")$value',
                                       repo, repo), PORT, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  ok("the Intercompany fixture app starts (this branch)", !is.null(app))
  b <- new_chromote_session()
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  ok("[phone] the balances table is up", abrir())
  e <- ev(EMP_JS); cel <- unique(unlist(e$celdas))
  ok(sprintf("[phone] the Empresa column shows initials: %s", paste(cel, collapse = ", ")),
     isTRUE(e$j >= 0) && length(cel) > 0L && all(cel %in% names(LARGOS)))
  bb <- ev(sprintf(BURBUJA_JS, as.integer(e$j)))
  ok(sprintf("[phone] the bubble of «%s» says «%s»", bb$celda %||% "-", bb$burbuja %||% "-"),
     !is.null(bb$burbuja) && identical(bb$burbuja, unname(LARGOS[bb$celda])))
  # ── Laptop: as before ────────────────────────────────────────────────────
  pantalla(1293L, 632L)
  ok("[laptop] the balances table is up", abrir())
  cl <- unique(unlist(ev(EMP_JS)$celdas))
  ok(sprintf("[laptop] the Empresa column as before: %s", paste(cl, collapse = ", ")),
     length(cl) > 0L && all(cl %in% unname(LARGOS)))
  ok("[laptop] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(if (!is.null(app)) stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
