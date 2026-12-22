# =============================================================================
# tests/test_req_interruptores_chromote.R
# «Sólo mías» and «Ocultar pagadas» in the list's filter row, in a real
# headless Chrome, against tests/helpers/requisiciones_fixture_app.R
# (in-memory S3, user "dani" of tier Compras). Static side:
# tests/test_req_interruptores.R.
#   - 1293 x 632 (Luis's screen): both switches are in #req-t-hdt's filter
#     row, visible, after «Exportar a Excel» and before the counter, on the
#     row's line; the button row has no switch; no horizontal page scroll;
#     the table's footer still ends inside the window;
#   - «Ocultar pagadas» still filters (5 → 4 → 5), and after a folder change
#     the table re-renders and the switch is back in the row, its state kept;
#   - 1772 x 900 and 390 x 800: still in the row, no horizontal page scroll.
# Chromote needs the machine's turn (shared rule 28).
#   REQ_CAPTURAS=<folder> keeps screenshots.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_req_interruptores_chromote.R
# =============================================================================
cat("=== test_req_interruptores_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("REQ_CAPTURAS", "")
PUERTO <- 39033L
T <- "req-t-hdt"
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
pantalla <- function(w, h, movil = FALSE) invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = movil))
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  invisible(b$screenshot(file.path(capturas, nombre), show = FALSE))
}
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1")
visibles <- function() unlist(ev(sprintf("(HDT.estado('%s')||{visibles:[]}).visibles", T)))

# Where the switches are, measured in the page.
medir <- function() ev(sprintf("(function(){
  var root = document.getElementById('%s'), barra = root && root.querySelector(':scope > .hdt-barra');
  var caja = document.querySelector('.hdreq-interruptores');
  if (!barra || !caja) return {ok: false};
  var hijos = Array.prototype.slice.call(barra.children);
  var exc = barra.querySelector(':scope > .hdt-excel'), cont = barra.querySelector(':scope > .hdt-contador');
  var r = function(x){ var q = x.getBoundingClientRect(); return {l: q.left, r: q.right, t: q.top, b: q.bottom, w: q.width, h: q.height}; };
  var s1 = document.getElementById('req-solo_mias'), s2 = document.getElementById('req-ocultar_pagadas');
  var pie = root.querySelector('.hdt-pie') || root;
  return {ok: true, en_barra: caja.parentNode === barra,
    despues_excel: !!exc && hijos.indexOf(caja) > hijos.indexOf(exc),
    antes_contador: !cont || hijos.indexOf(caja) < hijos.indexOf(cont),
    caja: r(caja), barra: r(barra), s1: r(s1), s2: r(s2), exc: exc ? r(exc) : null,
    en_botones: !!document.querySelector('.hdreq-barra input[type=checkbox]'),
    pie_abajo: r(root).b, alto: window.innerHeight};
})()", T))
en_la_barra <- function(m) isTRUE(m$ok) && isTRUE(m$en_barra) && m$s1$w > 0 && m$s2$w > 0 &&
  m$s1$t >= m$barra$t - 1 && m$s1$b <= m$barra$b + 1 && m$s2$t >= m$barra$t - 1 && m$s2$b <= m$barra$b + 1

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "compras", REQ_USUARIO = "dani"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value', repo),
                             PUERTO, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
ok("fixture app started", !is.null(app))
if (is.null(app)) quit(status = 1L)
b <- new_chromote_session()
pantalla(1293L, 632L)
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PUERTO), wait_ = TRUE))

# ── 1293 x 632 ───────────────────────────────────────────────────────────────
ok("the list paints its 5 rows", espera(function() length(visibles()) == 5L, 60))
cinco <- visibles()
m <- medir()
foto("1293_interruptores.png")
ok("both switches are in the filter row, visible, inside its box", en_la_barra(m))
ok("after «Exportar a Excel» and before the counter", isTRUE(m$despues_excel) && isTRUE(m$antes_contador))
ok("on the line of «Exportar a Excel» (same vertical band)",
   !is.null(m$exc) && abs((m$s1$t + m$s1$b) / 2 - (m$exc$t + m$exc$b) / 2) <= 6)
ok("the button row carries no switch any more", identical(m$en_botones, FALSE))
ok("no horizontal page scroll", sin_scroll_h())
ok("the table still ends inside the window (footer visible)", m$pie_abajo <= m$alto + 1)

pagadas <- function() ev("(function(){ var s = document.getElementById('req-ocultar_pagadas'); if (!s) return false; s.click(); return true; })()")
ok("«Ocultar pagadas» on from the filter row: 4 rows",
   isTRUE(pagadas()) && espera(function() length(visibles()) == 4L, 15) && all(visibles() %in% cinco))

# A folder change re-renders the table; the same switch comes back, still on.
otra <- ev("(function(){ var x = document.querySelectorAll('.hdreq-arbol [data-carpeta] button, .hdreq-arbol .hdreq-carpeta-btn'); if (x.length < 2) return false; x[1].click(); return true; })()")
if (isTRUE(otra)) {
  Sys.sleep(1.5)
  ev("(function(){ var x = document.querySelectorAll('.hdreq-arbol [data-carpeta] button, .hdreq-arbol .hdreq-carpeta-btn'); x[0].click(); return 0; })()")
  Sys.sleep(1.5)
}
ok("after the table re-renders, the switch is back in its row and still on",
   espera(function() en_la_barra(medir()), 10) && isTRUE(ev("document.getElementById('req-ocultar_pagadas').checked")))
ok("«Ocultar pagadas» off again: the 5 rows are back",
   isTRUE(pagadas()) && espera(function() setequal(visibles(), cinco), 15))
ok("«Sólo mías» toggles from the row and the server hears it (rows change or stay, no error notice)",
   isTRUE(ev("(function(){ var s = document.getElementById('req-solo_mias'); s.click(); return s.checked; })()")) &&
     espera(function() length(visibles()) >= 0L, 5) &&
     !isTRUE(ev("!!document.querySelector('.shiny-notification-error')")) &&
     isFALSE(ev("(function(){ var s = document.getElementById('req-solo_mias'); s.click(); return s.checked; })()")))

# ── other widths ─────────────────────────────────────────────────────────────
pantalla(1772L, 900L); Sys.sleep(0.8)
foto("1772_interruptores.png")
ok("1772 x 900: in the row, no horizontal page scroll", en_la_barra(medir()) && sin_scroll_h())
pantalla(390L, 800L, movil = TRUE); Sys.sleep(1)
foto("390_interruptores.png")
ok("390 x 800: in the row (it wraps), no horizontal page scroll", en_la_barra(medir()) && sin_scroll_h())

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
