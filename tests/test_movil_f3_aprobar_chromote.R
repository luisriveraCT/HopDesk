# =============================================================================
# tests/test_movil_f3_aprobar_chromote.R  (MÓVIL F3 parte 2) -- NEEDS THE CHROME TURN
# A requisition's detail on a phone, in a real headless Chrome, against
# tests/helpers/requisiciones_fixture_app.R with REQ_APROBACION=1 (in-memory
# S3), as the approver ("jefe"), with www/req_movil.css on the page as app.R
# puts it:
#   phone (390x844): the window fills the screen, nothing wider than it, the
#   title wraps; Aprobar / Devolver / Rechazar one under another, whole width,
#   44 px; the decision's box 16 px; Devolver asks to confirm with whole-width
#   buttons and the confirmation writes; the comments' Enviar 44 px;
#   laptop (1293x632): the detail window exactly as without req_movil.css.
# Captures (local): hopdesk_coord/tablas/tareas/MOVIL_capturas/f3_aprobar/.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f3_aprobar_chromote.R
# =============================================================================
cat("=== test_movil_f3_aprobar_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
CAPT <- Sys.getenv("MOVIL_CAPTURAS", "C:/Users/luisr/hopdesk_coord/tablas/tareas/MOVIL_capturas/f3_aprobar")
T <- "req-t-hdt"; PUERTO <- 39031L
app <- NULL; b <- NULL
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
pantalla <- function(w, h, movil = FALSE) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = movil, maxTouchPoints = if (movil) 5L else 1L))
}
# The page as app.R serves it: req_movil.css in <head> (the fixture has only the tab).
con_css <- function() ev("new Promise(function (ok) { if (document.getElementById('f3css')) return ok(true);
  var l = document.createElement('link'); l.id = 'f3css'; l.rel = 'stylesheet'; l.href = 'req_movil.css?v=1';
  l.onload = function () { ok(true); }; l.onerror = function () { ok(false); }; document.head.appendChild(l); })")
sin_css <- function() ev("(function(){ var l = document.getElementById('f3css'); if (l) l.remove(); return true; })()")
modal_abierto <- function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det')"))
cerrar_modal <- function() { ev("(function(){ var m = document.querySelector('.modal.show'); if (m) bootstrap.Modal.getInstance(m).hide(); return true; })()"); pausa(0.8) }
abrir <- function(titulo) {
  ev(sprintf("(function(){ var f = Array.from(document.querySelectorAll('#%s tr')).find(function(r){ return r.innerText.indexOf(%s) >= 0; });
     if (!f) return 0; var x = f.querySelector('[data-accion=\"detalle\"]'); if (x) x.click(); else f.click(); return 1; })()", T,
     jsonlite::toJSON(titulo, auto_unbox = TRUE)))
  espera(function() modal_abierto() && isTRUE(ev("!!document.querySelector('.modal.show .hdreq-aprob-botones')")), 20)
}
FOTO_JS <- "Array.from(document.querySelectorAll('.modal.show .modal-dialog, .modal.show .modal-dialog *')).map(function (e) {
  var r = e.getBoundingClientRect(); return [e.tagName, e.className, Math.round(r.x), Math.round(r.y), Math.round(r.width), Math.round(r.height)].join('|'); })"
MEDIR_JS <- "(function(){
  var d = document.querySelector('.modal.show .modal-dialog'), r = d.getBoundingClientRect();
  var caja = function (e) { var q = e.getBoundingClientRect(); return { x: Math.round(q.left), w: Math.round(q.width), h: Math.round(q.height), top: Math.round(q.top) }; };
  var bot = Array.from(document.querySelectorAll('.modal.show .hdreq-aprob-botones .btn, .modal.show .hdreq-aprob-confirmar .btn')).map(function (e) {
    var q = caja(e), p = e.parentElement, cs = getComputedStyle(p); q.pw = Math.round(p.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight)); return q; });
  var tit = document.querySelector('.modal.show .hd-modal-titulo'), ta = document.querySelector('.modal.show .hdreq-aprob textarea');
  var env = document.querySelector('.modal.show .hdreq-comentar .btn');
  var cuerpo = document.querySelector('.modal.show .modal-body').getBoundingClientRect();
  return { W: window.innerWidth, H: window.innerHeight, x: Math.round(r.left), w: Math.round(r.width),
           docW: document.documentElement.scrollWidth, ancho: Math.round(cuerpo.width),
           bot: bot, titAlto: tit ? Math.round(tit.getBoundingClientRect().height) : 0,
           titCorta: tit ? tit.scrollWidth > tit.clientWidth + 1 : true,
           ta: ta ? getComputedStyle(ta).fontSize : null, enviar: env ? caja(env) : null }; })()"

tryCatch({
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "admin", REQ_USUARIO = "jefe", REQ_APROBACION = "1"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value',
                                       repo), PUERTO, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok("the fixture app starts as the approver", !is.null(app))) stop("no app")
  b <- new_chromote_session()
  dir.create(CAPT, recursive = TRUE, showWarnings = FALSE)
  # ── Laptop: the window as without req_movil.css ──────────────────────────
  pantalla(1293L, 632L)
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PUERTO), wait_ = TRUE))
  espera(function() isTRUE(ev(sprintf("!!document.querySelector('#%s tr')", T))), 90); pausa(1)
  ok("[laptop] the approver's detail opens with its decision buttons", abrir("Laptop para el almacén"))
  pausa(0.8); f0 <- unlist(ev(FOTO_JS))
  ok("[laptop] req_movil.css loads", isTRUE(con_css())); pausa(0.5)
  f1 <- unlist(ev(FOTO_JS))
  ok(sprintf("[laptop] the window's %d elements sit exactly where they do without req_movil.css", length(f0)),
     length(f0) > 20L && identical(f0, f1))
  cerrar_modal()
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  invisible(b$Page$reload(wait_ = TRUE)); espera(function() isTRUE(ev(sprintf("!!document.querySelector('#%s tr')", T))), 60); pausa(1)
  con_css(); pausa(0.4)
  ok("[phone] the detail opens", abrir("Laptop para el almacén")); pausa(1)
  m <- ev(MEDIR_JS)
  ok(sprintf("[phone] the window fills the screen (x %s, %s of %s px; page %s) and nothing is wider", m$x, m$w, m$W, m$docW),
     identical(as.integer(m$x), 0L) && abs(m$w - m$W) <= 1 && m$docW <= m$W)
  ok(sprintf("[phone] the title wraps, whole (%s px high, cut: %s)", m$titAlto, m$titCorta), !isTRUE(m$titCorta) && m$titAlto > 0)
  ok(sprintf("[phone] Aprobar / Devolver / Rechazar one under another, whole width, 44 px (%s)",
             paste(vapply(m$bot, function(q) sprintf("%sx%s of %s @%s", q$w, q$h, q$pw, q$top), ""), collapse = " ")),
     length(m$bot) == 3L && all(vapply(m$bot, function(q) q$h >= 44 && abs(q$w - q$pw) <= 1, logical(1))) &&
       m$bot[[1]]$top < m$bot[[2]]$top && m$bot[[2]]$top < m$bot[[3]]$top)
  ok(sprintf("[phone] the decision's box at 16 px (%s): no zoom when touched", m$ta %||% "-"), identical(m$ta, "16px"))
  ok(sprintf("[phone] the comments' Enviar whole width, 44 px (%sx%s)", m$enviar$w %||% "-", m$enviar$h %||% "-"),
     !is.null(m$enviar) && m$enviar$h >= 44 && abs(m$enviar$w - m$ancho) <= 34)
  invisible(b$screenshot(file.path(CAPT, "1_detalle_movil.png")))
  ev("(function(){ var t = document.querySelector('.modal.show .hdreq-aprob textarea'); t.value = 'Falta la cotización'; $(t).trigger('change'); t.dispatchEvent(new Event('input', {bubbles: true})); return true; })()")
  pausa(0.6)
  ev("document.getElementById('req-apr_devolver').click(); true")
  espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-aprob-confirmar')")), 10); pausa(0.5)
  c1 <- ev(MEDIR_JS)
  ok(sprintf("[phone] Devolver asks to confirm, whole-width 44 px buttons (%s)",
             paste(vapply(c1$bot, function(q) sprintf("%sx%s", q$w, q$h), ""), collapse = " ")),
     length(c1$bot) == 2L && all(vapply(c1$bot, function(q) q$h >= 44 && abs(q$w - q$pw) <= 1, logical(1))))
  invisible(b$screenshot(file.path(CAPT, "2_confirmar_movil.png")))
  ev("document.getElementById('req-apr_confirmar').click(); true")
  ok("[phone] the confirmation writes: the window closes and the row says Devuelta",
     espera(function() !isTRUE(ev("!!document.querySelector('.modal.show')")) &&
              isTRUE(ev(sprintf("Array.from(document.querySelectorAll('#%s tr')).some(function(r){ return r.innerText.indexOf('Laptop para el almacén') >= 0 && /Devuelta/.test(r.innerText); })", T))), 20))
  ok("[phone] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
