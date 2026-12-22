# =============================================================================
# tests/test_movil_f2_iniciales_chromote.R  (MÓVIL F2 punto 3) -- NEEDS THE CHROME TURN
# Bancos' real module over fixed data (tests/helpers/bancos_fixture_app.R:
# in-memory S3, company map NTS = "Networks Trucking", NCS = "Networks
# Crossdocking"; dev's test client has no bank movements). Libro de Banco,
# every account, the whole history:
#   - on a phone (390x844) the Empresa column shows each company's initials
#     (shared$company_map()), never the full name, and the cell's bubble says
#     the full name; nothing runs past the table's box;
#   - on a laptop (1293x632) the same column shows the full names as before.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_iniciales_chromote.R
# =============================================================================
cat("=== test_movil_f2_iniciales_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
T <- "bnc-libro-hdt"
PUERTO <- 38967L
NOMBRES <- c(NTS = "Networks Trucking", NCS = "Networks Crossdocking")
b <- NULL; app <- NULL
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 30000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pantalla <- function(w, h, movil = FALSE)
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
abrir <- function() {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PUERTO), wait_ = TRUE))
  r <- poll_until(function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && HDT.estado('%s').visibles.length > 0", T, T))), timeout_s = 60)
  invisible(ev("document.getElementById('bnc-libro_periodo').selectize.setValue('todo')")); Sys.sleep(1.5)
  r && poll_until(function() length(unlist(ev(sprintf("HDT.estado('%s').visibles", T)))) > 50L, timeout_s = 20)
}

# The Empresa column's cells as shown.
EMP_JS <- "(function(){ var w = document.getElementById('bnc-libro_wrap'); if (!w) return null;
  var ths = Array.from(w.querySelectorAll('thead th')); var j = -1;
  ths.forEach(function (th, k) { if (j < 0 && /^Empresa\\b/.test(th.textContent.trim())) j = k; });
  if (j < 0) return { j: -1, celdas: [] };
  var filas = Array.from(w.querySelectorAll('tbody tr')).filter(function (tr) { return tr.children.length > j && tr.children[j].tagName === 'TD'; });
  return { j: j, celdas: filas.slice(0, 40).map(function (tr) { return tr.children[j].textContent.trim(); }) }; })()"
BURBUJA_JS <- "(function(){ var w = document.getElementById('bnc-libro_wrap'), j = %d;
  var td = Array.from(w.querySelectorAll('tbody tr')).map(function (tr) { return tr.children[j]; })
    .filter(function (td) { return td && td.tagName === 'TD' && td.textContent.trim(); })[0];
  if (!td) return null;
  var r = td.getBoundingClientRect();
  td.dispatchEvent(new MouseEvent('mousemove', { bubbles: true, clientX: r.x + 4, clientY: r.y + 4 }));
  return new Promise(function (ok) { setTimeout(function () {
    var t = document.querySelector('.hdt-tip:not([hidden]) .hdt-tip-texto');
    ok({ celda: td.textContent.trim(), burbuja: t ? t.textContent.trim() : null }); }, 900); }); })()"

tryCatch({
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(BANCOS_N = "0", BANCOS_SIN_PERMISO = "0"); setwd("%s"); source("tests/helpers/bancos_fixture_app.R")$value', repo),
                               PUERTO, timeout_s = 240), error = function(e) { message(conditionMessage(e)); NULL })
  ok("the fixture app starts (this branch's Bancos)", !is.null(app))
  b <- new_chromote_session()
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  ok("[phone] the Libro opens with every movement", abrir())
  e <- ev(EMP_JS); cel <- unlist(e$celdas)
  ok(sprintf("[phone] the Empresa column has rows (%d)", length(cel)), isTRUE(e$j >= 0) && length(cel) > 0L)
  ok(sprintf("[phone] each company shows as its initials: %s", paste(unique(cel), collapse = ", ")),
     length(cel) > 0L && all(cel %in% names(NOMBRES)) && length(unique(cel)) == 2L)
  bb <- ev(sprintf(BURBUJA_JS, as.integer(e$j)))
  ok(sprintf("[phone] the bubble of «%s» says the full name: «%s»", bb$celda %||% "-", bb$burbuja %||% "-"),
     !is.null(bb$burbuja) && identical(bb$burbuja, unname(NOMBRES[bb$celda])))
  ok(sprintf("[phone] nothing wider than the screen in the table's box (%s)",
             ev("(function(){ var w = document.getElementById('bnc-libro_wrap'); return w.scrollWidth + ' of ' + w.clientWidth; })()")),
     isTRUE(ev("(function(){ var w = document.getElementById('bnc-libro_wrap'); return w.scrollWidth <= w.clientWidth + 1; })()")))
  CAPT <- "C:/Users/luisr/hopdesk_coord/tablas/tareas/MOVIL_capturas/f2_iniciales"
  dir.create(CAPT, recursive = TRUE, showWarnings = FALSE)
  invisible(try(b$screenshot(file.path(CAPT, "1_libro_movil.png"), cliprect = c(0, 0, 390, 844)), silent = TRUE))
  # ── Laptop: the full names, as before ────────────────────────────────────
  pantalla(1293L, 632L)
  ok("[laptop] the Libro opens with every movement", abrir())
  cl <- unlist(ev(EMP_JS)$celdas)
  ok(sprintf("[laptop] the same column shows the full names: %s", paste(unique(cl), collapse = ", ")),
     length(cl) > 0L && all(cl %in% unname(NOMBRES)))
  ok("[laptop] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(if (!is.null(app)) stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
