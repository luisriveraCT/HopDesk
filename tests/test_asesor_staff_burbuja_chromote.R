# =============================================================================
# tests/test_asesor_staff_burbuja_chromote.R
# The Staff advisor's bubble in headless Chrome (R/asesor_staff_module.R,
# www/panel_lateral.js; VEL_asesor_staff_paso0 §6), against
# tests/helpers/asesor_staff_fixture_app.R at Luis's laptop window (1293x632):
#   B1  at start: its bubble in #hd-burbujas, without «x», and the panel hidden
#   B2  the bubble opens it; no «Cerrar» in its header; Escape does not close it
#   B3  «Ocultar» brings the bubble back
#   B4  another panel's bubble: the Staff one stays first
#   B5  switching tabs: the bubble is still there
#   B6  a jump: the bubble stays; inside, the panel says «Nueva conversación»
#       and shows «Resumen de este cliente»; back out, the button goes
#   B7  a client user (?cliente=1): no Staff panel, bubble or text in the page
# Nothing is sent (no question): a fake Staff key, in-memory S3. Chrome takes
# its turn.
# Run from project root:  Rscript tests/test_asesor_staff_burbuja_chromote.R
# =============================================================================
cat("=== test_asesor_staff_burbuja_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, cond) {
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else              { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- httpuv::randomPort()
app <- NULL; b <- NULL
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
js_str <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)
espera <- function(js, s = 20) isTRUE(tryCatch({ poll_until(function() isTRUE(tryCatch(ev(js), error = function(e) FALSE)),
  timeout_s = s, interval_s = 0.3); TRUE }, error = function(e) FALSE))
centro <- function(sel) jsonlite::fromJSON(ev(sprintf("(function(){ var e = document.querySelector(%s); if (!e) return 'null';
  var r = e.getBoundingClientRect(); if (r.width < 1 || r.height < 1) return 'null';
  return JSON.stringify([r.left + r.width / 2, r.top + r.height / 2]); })()", js_str(sel))))
raton <- function(tipo, x, y) b$Input$dispatchMouseEvent(type = tipo, x = x, y = y, button = "left", clickCount = 1)
clic <- function(sel) { p <- centro(sel); if (is.null(p)) return(FALSE)
  raton("mousePressed", p[1], p[2]); raton("mouseReleased", p[1], p[2]); TRUE }
tecla <- function(k) { b$Input$dispatchKeyEvent(type = "keyDown", key = k, code = k, windowsVirtualKeyCode = 27L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = k, code = k, windowsVirtualKeyCode = 27L) }
CAJA <- "ase_staff-caja"
estado <- function(id) ev(sprintf("(function(){ var p = document.getElementById(%s); return p ? p.getAttribute('data-estado') : null; })()", js_str(id)))
pares <- function() unlist(ev("Array.prototype.map.call(document.querySelectorAll('#hd-burbujas .hd-burbuja-par'), function(p){ return p.id; })"))
BURBUJA <- paste0("hd-burbuja-", CAJA)
visible <- function(sel) isTRUE(ev(sprintf("(function(){ var e = document.querySelector(%s); if (!e) return false;
  var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && getComputedStyle(e).visibility !== 'hidden'; })()", js_str(sel))))
abrir_pagina <- function(q = "") {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d/%s", PORT, q), wait_ = TRUE))
  espera("!!window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && !!document.getElementById('saltar')", s = 60)
}

tryCatch({
  app <- start_bg_app(sprintf('setwd("%s"); source("tests/helpers/asesor_staff_fixture_app.R")$value', repo), PORT, timeout_s = 120)
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  abrir_pagina()
  ok("B1 al entrar: su burbuja en #hd-burbujas, sin «x», y el panel oculto",
     espera(sprintf("!!document.getElementById(%s)", js_str(BURBUJA))) && identical(estado(CAJA), "oculto") &&
       isTRUE(ev(sprintf("!document.querySelector('#%s .hd-burbuja-x')", BURBUJA))) && visible(paste0("#", BURBUJA, " .hd-burbuja")))
  clic(paste0("#", BURBUJA, " .hd-burbuja"))
  ok("B2a la burbuja lo abre, con el título de Staff", espera(sprintf("document.getElementById(%s).getAttribute('data-estado') === 'abierto'", js_str(CAJA))) &&
       espera(sprintf("document.getElementById(%s).textContent.indexOf('Asesor de Staff') >= 0", js_str(CAJA))))
  ok("B2b sin «Cerrar» en su cabecera (sí «Ocultar»)", isTRUE(ev(sprintf("!document.querySelector('#%s .hd-panel-cerrar') && !!document.querySelector('#%s .hd-panel-ocultar')", CAJA, CAJA))))
  tecla("Escape"); Sys.sleep(0.5)
  ok("B2c Escape no lo cierra", estado(CAJA) %in% c("abierto", "oculto"))
  if (identical(estado(CAJA), "oculto")) clic(paste0("#", BURBUJA, " .hd-burbuja"))
  espera(sprintf("document.getElementById(%s).getAttribute('data-estado') === 'abierto'", js_str(CAJA)), s = 5)
  clic(sprintf("#%s .hd-panel-ocultar", CAJA))
  ok("B3 «Ocultar» lo esconde y la burbuja vuelve", espera(sprintf("document.getElementById(%s).getAttribute('data-estado') === 'oculto'", js_str(CAJA))) &&
       espera(sprintf("!!document.getElementById(%s)", js_str(BURBUJA))))
  clic("#abrir_otro")
  espera("document.getElementById('otro').getAttribute('data-estado') === 'abierto'", s = 5)
  clic("#otro .hd-panel-ocultar")
  ok("B4 con la burbuja de otro panel, la de Staff va primera",
     espera("!!document.getElementById('hd-burbuja-otro')") && identical(pares()[1], BURBUJA) && length(pares()) == 2L)
  clic("a[data-value='dos']")
  ok("B5 al cambiar de pestaña la burbuja sigue", espera("document.getElementById('contenido_dos').getBoundingClientRect().height > 0") &&
       visible(paste0("#", BURBUJA, " .hd-burbuja")) && identical(estado(CAJA), "oculto"))
  clic("#saltar"); Sys.sleep(1)
  ok("B6a al saltar la burbuja sigue, primera", visible(paste0("#", BURBUJA, " .hd-burbuja")) && identical(pares()[1], BURBUJA))
  clic(paste0("#", BURBUJA, " .hd-burbuja"))
  ok("B6b dentro: «Nueva conversación: cambiaste de cliente» y «Resumen de este cliente»",
     espera(sprintf("document.getElementById(%s).textContent.indexOf('cambiaste de cliente') >= 0", js_str(CAJA))) &&
       espera("!!document.getElementById('ase_staff-resumen_btn')"))
  clic("#volver")
  ok("B6c al volver: sin «Resumen»", espera("!document.getElementById('ase_staff-resumen_btn')"))
  abrir_pagina("?cliente=1"); Sys.sleep(1.5)
  ok("B7 un cliente: ni panel, ni burbuja, ni el texto del asesor de Staff",
     isTRUE(ev(sprintf("!document.getElementById(%s) && !document.getElementById(%s) && document.documentElement.outerHTML.indexOf('Asesor de Staff') < 0",
                       js_str(CAJA), js_str(BURBUJA)))) && !is.null(ev("document.getElementById('saltar')")))
}, error = function(e) { cat(" FAIL: la prueba se detuvo:", conditionMessage(e), "\n"); .fail <<- .fail + 1L })
limpiar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
