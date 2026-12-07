# =============================================================================
# tests/test_t157_vista_lectura_chromote.R  (T157)
# The requisition's detail in a real headless Chrome at Luis's 1293 x 632,
# over tests/helpers/requisiciones_fixture_app.R, twice:
#   a client tier ("compras") with the default theme, and
#   a staff tier with the "marca" theme (www/hd_temas.css, <html data-hd-tema>).
# Each round: opens in READ view (amount, 2-column card, evidence, comments,
# folded history; no form); with long notes open, the top bar stays at the
# top while the body scrolls; "Editar" -> form with Guardar/Cancelar always reachable; long
# notes saved from the form come back clipped with "Ver más", which opens
# them; the saved image opens the T153 viewer; no horizontal scroll anywhere.
# Chromote needs the machine's turn (rule 28).
#   VISOR_CAPTURAS  folder for screenshots (optional)
# Run from project root:  Rscript tests/test_t157_vista_lectura_chromote.R
# =============================================================================
cat("=== test_t157_vista_lectura_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
source("R/tier_registry.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("VISOR_CAPTURAS", "")
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
ev <- function(js, promesa = FALSE) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = promesa)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 20)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.25)
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  Sys.sleep(1); invisible(b$screenshot(file.path(capturas, nombre), show = FALSE))
}
clic <- function(sel, i = 0L) ev(sprintf("(function(){ var x = document.querySelectorAll('%s')[%d]; if (!x) return false; x.click(); return true; })()", sel, i))
ocioso <- function() espera(function() isTRUE(ev("!document.documentElement.classList.contains('shiny-busy')")), 30)
sin_scroll_h <- function() ev(paste0(
  "(function(){ var d = document.documentElement; if (d.scrollWidth > d.clientWidth + 1) return false;",
  " var m = document.querySelector('.modal.show .modal-body'); return !m || m.scrollWidth <= m.clientWidth + 1; })()"))
# The element that scrolls the detail: the nearest scrollable ancestor of .hdreq-det.
JS_CAJA <- paste0("function caja(){ var e = document.querySelector('.modal.show .hdreq-det'); while (e && e !== document.body) {",
                  " var s = getComputedStyle(e).overflowY; if ((s === 'auto' || s === 'scroll') && e.scrollHeight > e.clientHeight + 2) return e; e = e.parentElement; }",
                  " return document.scrollingElement; }")
# After scrolling the box down, is the bar still at its top edge (sticky)?
barra_fija <- function() ev(paste0("(function(){ ", JS_CAJA, " var c = caja(); var bar = document.querySelector('.modal.show .hdreq-det-barra');",
  " if (!c || !bar) return null; c.scrollTop = c.scrollHeight; var top = c.getBoundingClientRect().top, bt = bar.getBoundingClientRect().top;",
  " var r = [c.scrollTop, bt - top]; return r; })()"))
arriba <- function() ev(paste0("(function(){ ", JS_CAJA, " var c = caja(); if (c) c.scrollTop = 0; return true; })()"))
visible_en_pantalla <- function(sel) ev(sprintf(paste0(
  "(function(){ var x = document.querySelector('%s'); if (!x) return false; var r = x.getBoundingClientRect();",
  " return r.width > 0 && r.height > 0 && r.top >= 0 && r.bottom <= window.innerHeight && r.left >= 0 && r.right <= window.innerWidth; })()"), sel))

NOTAS <- paste(sprintf("Linea %d de la justificacion de la compra, con el detalle que pide Luis.", 1:20), collapse = "\\n")
CEMENTO <- "Cemento y varilla para la cimentación de la nave 2"

ronda <- function(etiqueta, nivel, usuario, tema, puerto) {
  cat(sprintf("== %s (nivel %s, tema %s) ==\n", etiqueta, nivel, tema))
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "%s", REQ_USUARIO = "%s"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value',
                                        nivel, usuario, repo), puerto, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  ok(paste(etiqueta, "0 la app arrancó"), !is.null(app))
  if (is.null(app)) return(invisible())
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE))
  espera(function() length(unlist(ev("(HDT.estado('req-t-hdt')||{visibles:[]}).visibles"))) > 0L, 90)
  # The theme the real app sends with hdTema: the generated sheet plus <html data-hd-tema>.
  ev(sprintf(paste0("(function(){ var l = document.createElement('link'); l.rel = 'stylesheet'; l.href = 'hd_temas.css?v=t157';",
                    " document.head.appendChild(l); document.documentElement.setAttribute('data-hd-tema', '%s'); return true; })()"), tema))
  espera(function() isTRUE(ev("Array.from(document.styleSheets).some(function(s){ return (s.href||'').indexOf('hd_temas.css') >= 0; })")), 10)
  ocioso(); Sys.sleep(2)
  # Open the seeded requisition with image + table (by its title, through the table's own action).
  ids <- unlist(ev("HDT.estado('req-t-hdt').visibles"))
  abierto <- FALSE
  for (x in ids) {
    ev(sprintf("Shiny.setInputValue('req-t-accion', {accion: 'detalle', ids: ['%s'], nonce: Math.random()}, {priority: 'event'})", x))
    if (!espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det-lectura .hdreq-det-barra')")), 15)) next
    ocioso()
    if (isTRUE(ev(sprintf("document.querySelector('.modal.show .hd-modal-titulo').textContent.indexOf('%s') >= 0", CEMENTO)))) { abierto <- TRUE; break }
    ev("(function(){ var m = document.querySelector('.modal.show .hd-modal-cerrar'); if (m) m.click(); })()")
    espera(function() isTRUE(ev("!document.querySelector('.modal.show')")), 10)
  }
  ok(paste(etiqueta, "1 el detalle abre en LECTURA: sin formulario, con monto, ficha, evidencia y comentarios"), abierto &&
       isTRUE(ev("!document.querySelector('.modal.show #req-f_titulo') && !document.querySelector('.modal.show #req-guardar_det')")) &&
       espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det-monto-valor') && !!document.querySelector('.modal.show .hdreq-ficha') && !!document.querySelector('.modal.show .hdreq-ev-galeria')"))))
  ok(paste(etiqueta, "2 la ficha va en 2 columnas a 1293 px"), isTRUE(ev(paste0(
    "(function(){ var c = document.querySelectorAll('.modal.show .hdreq-ficha-campo'); if (c.length < 2) return false;",
    " var a = c[0].getBoundingClientRect(), b = c[1].getBoundingClientRect(); return Math.abs(a.top - b.top) < 2 && b.left > a.right - 1; })()"))))
  ok(paste(etiqueta, "3 «Editar» visible en pantalla y sin scroll horizontal"), visible_en_pantalla(".modal.show #req-det_editar") && sin_scroll_h())
  ok(paste(etiqueta, "4 el historial está plegado"), isTRUE(ev("!document.querySelector('.modal.show details.hdreq-det-historial').open")))
  foto(sprintf("t157_%s_lectura.png", etiqueta))
  # The saved image opens the T153 viewer from the read view.
  clic(".modal.show .hdreq-mini")
  ok(paste(etiqueta, "6 la imagen guardada abre el visor desde la lectura"), espera(function() isTRUE(ev(
    "(function(){ var i = document.querySelector('.hdvis img'); return !!i && i.complete && i.naturalWidth > 0; })()"))) && sin_scroll_h())
  ev("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true}))")
  espera(function() isTRUE(ev("!document.querySelector('.hdvis')")), 10)

  # Editar -> the form; Guardar / Cancelar reachable; long notes saved.
  arriba(); clic(".modal.show #req-det_editar")
  ok(paste(etiqueta, "7 «Editar» pasa al formulario con Guardar y Cancelar en pantalla"),
     espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det-edicion #req-f_titulo')"))) &&
       visible_en_pantalla(".modal.show #req-guardar_det") && visible_en_pantalla(".modal.show #req-det_cancelar") && sin_scroll_h())
  foto(sprintf("t157_%s_edicion.png", etiqueta))
  bf <- barra_fija()
  ok(paste(etiqueta, "8 editando, al bajar Guardar sigue a la mano"), !is.null(bf) && bf[[1]] > 20 && abs(bf[[2]]) <= 2 &&
       visible_en_pantalla(".modal.show #req-guardar_det"))
  foto(sprintf("t157_%s_edicion_abajo.png", etiqueta)); arriba()
  ocioso()
  ev(sprintf("(function(){ var t = document.getElementById('req-f_notas'); t.value = '%s'; t.dispatchEvent(new Event('input', {bubbles: true})); t.dispatchEvent(new Event('change', {bubbles: true})); return true; })()", NOTAS))
  Sys.sleep(1.5); ocioso()
  clic(".modal.show #req-guardar_det")
  ok(paste(etiqueta, "9 Guardar vuelve a la lectura"), espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det-lectura .hdreq-notas-larga')")), 30))
  ocioso()
  alto <- function() ev("document.querySelector('.modal.show .hdreq-notas').getBoundingClientRect().height")
  h0 <- alto(); lh <- ev("parseFloat(getComputedStyle(document.querySelector('.modal.show .hdreq-notas')).lineHeight)")
  ok(paste(etiqueta, "10 notas largas recortadas a ~12 líneas con «Ver más»"), is.numeric(h0) && is.numeric(lh) && h0 <= lh * 12.5 &&
       h0 >= lh * 10 && visible_en_pantalla(".modal.show .hdreq-notas-mas") || {
         ev("document.querySelector('.modal.show .hdreq-notas-mas').scrollIntoView({block: 'center'})"); Sys.sleep(0.3)
         is.numeric(h0) && h0 <= lh * 12.5 && h0 >= lh * 10 && visible_en_pantalla(".modal.show .hdreq-notas-mas") })
  foto(sprintf("t157_%s_notas.png", etiqueta))
  clic(".modal.show .hdreq-notas-mas")
  Sys.sleep(0.5)
  ok(paste(etiqueta, "11 «Ver más» abre el texto completo (las 20 líneas) y dice «Ver menos»"),
     alto() > h0 + lh * 5 && isTRUE(ev("document.querySelector('.modal.show .hdreq-notas-mas').textContent.trim() !== document.querySelector('.modal.show .hdreq-notas-mas').dataset.mas")) &&
       sin_scroll_h())
  foto(sprintf("t157_%s_notas_abiertas.png", etiqueta))
  # Now the read view is taller than the screen: the bar stays at the top while it scrolls.
  bf <- barra_fija()
  ok(paste(etiqueta, "5 con las notas abiertas la lectura baja y la barra (monto y Editar) sigue arriba"),
     !is.null(bf) && bf[[1]] > 20 && abs(bf[[2]]) <= 2 && visible_en_pantalla(".modal.show #req-det_editar"))
  foto(sprintf("t157_%s_lectura_abajo.png", etiqueta))
  # Cancelar writes nothing: Editar, change the title, Cancelar -> same title.
  arriba(); titulo0 <- ev("document.querySelector('.modal.show .hd-modal-titulo').textContent")
  clic(".modal.show #req-det_editar"); espera(function() isTRUE(ev("!!document.querySelector('.modal.show #req-f_titulo')")))
  ocioso()
  ev("(function(){ var t = document.getElementById('req-f_titulo'); t.value = 'Cambio que se cancela'; t.dispatchEvent(new Event('input', {bubbles: true})); t.dispatchEvent(new Event('change', {bubbles: true})); return true; })()")
  Sys.sleep(1); clic(".modal.show #req-det_cancelar")
  ok(paste(etiqueta, "12 Cancelar vuelve a la lectura y no cambia nada"), espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-det-lectura .hdreq-det-barra')"))) &&
       identical(ev("document.querySelector('.modal.show .hd-modal-titulo').textContent"), titulo0) &&
       isTRUE(ev("document.querySelector('.modal.show .hdreq-ficha').textContent.indexOf('Cambio que se cancela') < 0")))
  try(b$close(), silent = TRUE); b <<- NULL
  stop_bg_app(app); app <<- NULL
}

ronda("cliente", "compras", "dani", "clasico", 38995L)
staff <- niveles_staff()
ok("S hay un nivel de staff en el registro", length(staff) > 0L)
if (length(staff)) ronda("staff", staff[[1]], "dani", "marca", 38996L)

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
