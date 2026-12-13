# =============================================================================
# tests/test_t154_escalera_chromote.R
# T154, in a real headless Chrome at Luis's window (1293 x 632), against
# tests/helpers/vencidos_fixture_app.R:
#   1. Vencidos · Escalera shows: every column fits the width (no sideways
#      scroll), the counterparty column fixed, the ladder's titles in order;
#   2. one band per currency, the base (MXN) first; each has CxC, CxP and
#      its Neto; amounts compact, the full amount in the bubble;
#   3. a click on a cell opens a modal with exactly its invoices, inside the
#      window;
#   4. Grupo shows only the intercompany counterparty, Terceros not it;
#   5. Facturas comes back to the invoices table.
# Chrome only with a turn (rule 28): write "chrome libre" in
# hopdesk_coord/tablas/bitacora.md when done.
# Run from project root:  Rscript tests/test_t154_escalera_chromote.R
# =============================================================================
cat("=== test_t154_escalera_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
# A free port, and the cleanup in tryCatch(finally =), never in a top-level
# on.exit(): `Rscript file.R` never runs that one, and source() -- how
# barrido_chromote.sh runs every Chrome test (T169) -- runs it at once, which
# killed this app before Chrome reached it (T170; tests/test_t170_limpieza_chrome.R).
PORT <- httpuv::randomPort()
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/vencidos_fixture_app.R")$value', repo),
                             PORT, timeout_s = 90),
                error = function(e) { message(conditionMessage(e)); NULL })
b <- NULL
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

tryCatch({   # (the body keeps its indentation: the change is only the cleanup)
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
E <- "ven-escalera-hdt"
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("Vencidos (Facturas) has its rows",
   poll_until(function() isTRUE(ev("!!window.HDT && !!HDT.estado('ven-tabla-t-hdt') && HDT.estado('ven-tabla-t-hdt').visibles.length > 5")),
              timeout_s = 60))
elegir <- function(input, valor) {
  invisible(ev(sprintf("(function(){ var i = document.querySelector('#%s input[value=\"%s\"]'); i.click(); return true; })()", input, valor)))
  Sys.sleep(1.2)
}
elegir("ven-vista", "escalera")
ok("Escalera: its table has rows (data reaches it once visible)",
   poll_until(function() isTRUE(ev(sprintf("!!HDT.estado('%s') && HDT.estado('%s').visibles.length > 2", E, E))), timeout_s = 30))
Sys.sleep(0.8)

# ── 1. It fits ──────────────────────────────────────────────────────────────
g <- ev(sprintf("(function(){ var r = document.getElementById('%s'), s = r.querySelector('.hdt-scroll');
  var th = [].map.call(r.querySelectorAll('thead th'), function (t) { var b = t.getBoundingClientRect();
    return { t: t.textContent.trim(), izq: b.left, der: b.right, w: b.width }; });
  return { ventana: innerWidth, alto: innerHeight, scrollW: s.scrollWidth, clientW: s.clientWidth, th: th,
           abajo: r.getBoundingClientRect().bottom, scrollH: s.scrollHeight, clientH: s.clientHeight, bloque: !!document.querySelector('#ven-bloque') }; })()", E))
th <- g$th; tit <- vapply(th, `[[`, "", "t"); der <- vapply(th, `[[`, 0, "der")
cat(sprintf("  %d columns, sideways %d of %d px, last edge %.0f (window %d); titles: %s\n",
            length(th), g$scrollW, g$clientW, max(der), g$ventana, paste(tit, collapse = " | ")))
ok("1293: no sideways scroll", g$scrollW <= g$clientW + 1)
ok("no IC selector of its own (the global filter rules)", !isTRUE(g$bloque))
ok("1293: the last column ends inside the window", max(der) <= g$ventana)
ok("titles: Contraparte, overdue from +90 to 1-30, then the weeks",
   grepl("^Contraparte", tit[1]) && grepl("\\+90", tit[2]) && grepl("1.30", tit[5]))
ok("titles: Después and Total at the end, no 'Mes 1'",
   any(grepl("^Después", tit)) && grepl("^Total", tit[length(tit)]) && !any(grepl("Mes [0-9]", tit)))
cat(sprintf("  table ends at %.0f (window %d), scroll %d of %d px%s", g$abajo, g$alto, g$scrollH, g$clientH, "\n"))
# alto = "ventana": the table never passes the window; a short one shrinks
# to its rows (hdtable.js ajustarAlto), a long one reaches the bottom.
ok("the table ends inside the window; when it scrolls, at its bottom (alto = ventana)",
   g$abajo <= g$alto && (g$scrollH <= g$clientH + 1 || g$abajo > g$alto - 120))

# ── 2. Bands, groups, Neto, compact amounts ─────────────────────────────────
f <- ev(sprintf("(function(){ var r = document.getElementById('%s');
  var bandas = [].map.call(r.querySelectorAll('tr.hdt-banda .hdt-banda-titulo'), function (x) { return x.textContent.trim(); });
  var grupos = [].map.call(r.querySelectorAll('tr.hdt-grupo'), function (x) { return x.textContent.trim().slice(0, 40); });
  var neto = r.querySelectorAll('tr.hdt-resumen-neto').length;
  var td = r.querySelector('tr.hdt-grupo td.hdt-num, tr.hdt-grupo td:nth-child(2)');
  var cel = [].filter.call(r.querySelectorAll('tbody td'), function (t) { return t.title && /[1-9]/.test(t.textContent); })[0];
  return { bandas: bandas, grupos: grupos, neto: neto, texto: cel ? cel.textContent.trim() : '', burbuja: cel ? cel.title : '' }; })()", E))
cat("  bands:", paste(unlist(f$bandas), collapse = " | "), "\n  groups:", paste(unlist(f$grupos), collapse = " | "),
    "\n  a cell:", f$texto, "->", f$burbuja, "\n")
ok("one band per currency, the base (MXN) first", length(f$bandas) == 2L && grepl("MXN", f$bandas[[1]]) && grepl("USD", f$bandas[[2]]))
ok("CxC and CxP are groups with their sum", any(grepl("cobrar", unlist(f$grupos))) && any(grepl("pagar", unlist(f$grupos))))
ok("a Neto row per currency", f$neto == 2L)
ok("amounts compact (no cents shown), the full amount in the bubble",
   nzchar(f$texto) && !grepl("\\.[0-9]{2}$", f$texto) && grepl("[0-9],[0-9]{3}|[0-9]\\.[0-9]{2}", f$burbuja))

# ── 3. A cell opens its invoices ────────────────────────────────────────────
invisible(ev(sprintf("(function(){ var b = document.querySelector('#%s .hdt-expandir, #%s .hdt-grupo-abrir'); if (b) b.click(); return true; })()", E, E)))
Sys.sleep(0.8)
m <- ev(sprintf("(function(){ var td = document.querySelector('#%s td.hdt-celda-clic'); if (!td) return null;
  var tr = td.closest('tr'); var parte = tr.querySelector('td').textContent.trim(); td.click(); return parte; })()", E))
ok("there is a cell to click (a counterparty's, after opening the group)", !is.null(m) && nzchar(m))
ok("the click opens a modal with that counterparty's invoices",
   poll_until(function() isTRUE(ev("!!document.querySelector('.modal.show .hdt-tabla tbody tr:not(.hdt-banda)')")), timeout_s = 20))
Sys.sleep(0.8)
md <- ev(sprintf("(function(){ var c = document.querySelector('.modal.show .modal-content');
  var t = document.querySelector('.modal.show .hd-modal-titulo').textContent;
  var partes = [].map.call(document.querySelectorAll('.modal.show .hdt-tabla tbody tr:not(.hdt-banda):not(.hdt-grupo)'),
    function (r) { return r.textContent; });
  return { titulo: t, abajo: c.getBoundingClientRect().bottom, ventana: innerHeight, n: partes.length,
           todas: partes.every(function (x) { return x.indexOf(%s) >= 0; }) }; })()", jsonlite::toJSON(m, auto_unbox = TRUE)))
cat(sprintf("  modal '%s': %d rows, ends at %.0f (window %d)\n", md$titulo, md$n, md$abajo, md$ventana))
ok("modal title names the counterparty", grepl(m, md$titulo, fixed = TRUE))
ok("every row in the modal is that counterparty's", md$n >= 1L && isTRUE(md$todas))
ok("the modal ends inside the window", md$abajo <= md$ventana)
invisible(ev("document.querySelector('.modal.show .hd-modal-cerrar').click()")); Sys.sleep(0.8)

# ── 4. IC blocks ────────────────────────────────────────────────────────────
partes <- function() ev(sprintf("(function(){ [].forEach.call(document.querySelectorAll('#%s tr.hdt-grupo:not(.hdt-abierto) button.hdt-grupo-abrir'), function (b) { b.click(); });
  return [].map.call(document.querySelectorAll('#%s tbody tr:not(.hdt-banda):not(.hdt-grupo):not(.hdt-resumen)'),
    function (r) { return r.querySelector('td').textContent.trim(); }); })()", E, E))
ic <- function(m) { invisible(ev(sprintf("Shiny.setInputValue('ic_mode', '%s'); true", m))); Sys.sleep(1.2) }
ic("only"); Sys.sleep(0.8)
invisible(partes()); Sys.sleep(0.5); gr <- unlist(partes())
cat("  Grupo:", paste(gr, collapse = " | "), "\n")
ok("Solo IC -> Grupo: only the intercompany counterparty", length(gr) >= 1L && all(gr == "NETWORKS CARGO"))
ic("exclude"); Sys.sleep(0.8)
invisible(partes()); Sys.sleep(0.5); te <- unlist(partes())
ok("Sin IC -> Terceros: without it", length(te) > 3L && !"NETWORKS CARGO" %in% te)

# ── 5. Back to Facturas ─────────────────────────────────────────────────────
elegir("ven-vista", "facturas")
ok("Facturas: the invoices table shows again and the ladder hides",
   isTRUE(ev("document.getElementById('ven-tabla-t-hdt').getBoundingClientRect().height > 100 && document.getElementById('ven-escalera-hdt').getBoundingClientRect().height === 0")))
CAPTURAS <- Sys.getenv("T154_CAPTURAS", file.path(tempdir(), "t154_capturas"))   # never inside the repo
dir.create(CAPTURAS, showWarnings = FALSE, recursive = TRUE)
elegir("ven-vista", "escalera"); Sys.sleep(1)
invisible(b$screenshot(file.path(CAPTURAS, "escalera_1293.png"), cliprect = c(0, 0, 1293, 632)))
}, finally = { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) })

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
