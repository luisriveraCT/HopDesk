# =============================================================================
# tests/test_t158_clima_porque_chromote.R  (T158)
# The Clima's "why" in a real headless Chrome, over
# tests/helpers/t158_clima_fixture_app.R, in two rounds:
#   client tier + Clásico (default theme), Luis's capture (6 alerts, medio);
#   staff tier + Marca (www/hd_temas.css, <html data-hd-tema>), 1 urgent + 3
#   alerts (nublado).
# Each round, at 1293 x 632: the marked reason goes first, in the card's
# text colour and bold; a real mouse over the row opens the bubble (with the
# sentence), AA contrast, inside the card's sides, no horizontal scroll;
# leaving closes it; keyboard focus opens it and Esc closes it with the
# focus kept; aria-describedby points at it. Then at 390 px with touch: a
# tap opens it, inside the screen, and a tap outside closes it.
# Chromote needs the machine's turn (rule 28).
#   T158_CAPTURAS  folder for screenshots (optional)
# Run from project root:  Rscript tests/test_t158_clima_porque_chromote.R
# =============================================================================
cat("=== test_t158_clima_porque_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("T158_CAPTURAS", "")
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
  # The viewport only, as it is: b$screenshot() resizes the page to fit it,
  # and that scroll closes a bubble opened by a tap.
  Sys.sleep(0.6); writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), file.path(capturas, nombre))
}
abierto <- function() isTRUE(ev("(function(){ var g = document.querySelector('.pan-clima-globo'); return !!g && !g.hidden && g.getBoundingClientRect().height > 0; })()"))
centro <- function(sel) ev(sprintf("(function(){ var r = document.querySelector('%s').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; })()", sel))
raton <- function(x, y) invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = y))
tecla <- function(key, code = key, vk = 0L) {
  invisible(b$Input$dispatchKeyEvent(type = "rawKeyDown", key = key, code = code, windowsVirtualKeyCode = vk))
  invisible(b$Input$dispatchKeyEvent(type = "keyUp", key = key, code = code, windowsVirtualKeyCode = vk))
}
toque <- function(x, y) {
  invisible(b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = x, y = y))))
  invisible(b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()))
}
sin_scroll_h <- function() isTRUE(ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1"))
# WCAG contrast of the bubble's text on its background (both opaque here).
JS_CONTRASTE <- paste0(
  "(function(){ function rgb(s){ var m = s.match(/[\\d.]+/g).map(Number); return m.slice(0,3); }",
  " function L(c){ c = c.map(function(v){ v /= 255; return v <= 0.03928 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); });",
  " return 0.2126*c[0] + 0.7152*c[1] + 0.0722*c[2]; }",
  " function ratio(a, b){ var x = L(rgb(a)), y = L(rgb(b)); return (Math.max(x,y) + 0.05) / (Math.min(x,y) + 0.05); }",
  " var g = getComputedStyle(document.querySelector('.pan-clima-globo'));",
  " var li = document.querySelector('.pan-clima-razones li'), cs = getComputedStyle(li), card = getComputedStyle(document.querySelector('.pan-clima'));",
  " return { globo: ratio(g.color, g.backgroundColor), manda: ratio(cs.color, card.backgroundColor) }; })()")
dentro_tarjeta <- function() isTRUE(ev(paste0(
  "(function(){ var g = document.querySelector('.pan-clima-globo').getBoundingClientRect(),",
  " c = document.querySelector('.pan-clima').getBoundingClientRect();",
  " return g.left >= c.left - 0.5 && g.right <= c.right + 0.5 && g.right <= window.innerWidth && g.left >= 0; })()")))
en_pantalla_v <- function() isTRUE(ev(paste0(
  "(function(){ var g = document.querySelector('.pan-clima-globo').getBoundingClientRect(); return g.top >= 0 && g.bottom <= window.innerHeight; })()")))

# Scroll the Clima to the top and wait until the page stops moving: the
# scroll is smooth, and content sliding under a still mouse is a real
# pointerout (it closed the bubble right after it opened, 2026-12-09).
al_clima <- function() {
  ev("document.querySelector('.pan-clima').scrollIntoView({block: 'start'})")
  antes <- -1
  for (i in 1:40) { y <- ev("window.scrollY"); if (isTRUE(abs(y - antes) < 0.5)) break; antes <- y; Sys.sleep(0.15) }
  invisible(Sys.sleep(0.2))
}
ronda <- function(etiqueta, caso, nivel, tema, puerto, esperado) {
  cat(sprintf("== %s (caso %s, nivel %s, tema %s) ==\n", etiqueta, caso, nivel, tema))
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(T158_CASO = "%s", T158_NIVEL = "%s"); setwd("%s"); source("tests/helpers/t158_clima_fixture_app.R")$value',
                                        caso, nivel, repo), puerto, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  ok(paste(etiqueta, "0 la app arrancó"), !is.null(app))
  if (is.null(app)) return(invisible())
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE))
  listo <- espera(function() isTRUE(ev("!!document.querySelector('.pan-clima .pan-clima-razon--manda')")), 90)
  if (!identical(tema, "clasico")) {
    ev(sprintf(paste0("(function(){ var l = document.createElement('link'); l.rel = 'stylesheet'; l.href = 'hd_temas.css?v=t158';",
                      " document.head.appendChild(l); document.documentElement.setAttribute('data-hd-tema', '%s'); return true; })()"), tema))
    espera(function() isTRUE(ev("Array.from(document.styleSheets).some(function(s){ return (s.href||'').indexOf('hd_temas.css') >= 0; })")), 10)
  }
  Sys.sleep(1)
  al_clima()
  ok(paste(etiqueta, "1 la viñeta que manda va primero, en el color del texto de la tarjeta y en negritas, con contraste AA"), listo && {
    m <- ev(paste0("(function(){ var lis = document.querySelectorAll('.pan-clima-razones li'), c = getComputedStyle(lis[0]),",
                   " card = getComputedStyle(document.querySelector('.pan-clima'));",
                   " return [lis[0].classList.contains('pan-clima-razon--manda'), c.color === card.color, parseInt(c.fontWeight, 10) >= 600,",
                   " document.querySelectorAll('.pan-clima-razon--manda').length]; })()"))
    isTRUE(m[[1]]) && isTRUE(m[[2]]) && isTRUE(m[[3]]) && identical(as.integer(m[[4]]), 1L) && ev(JS_CONTRASTE)$manda >= 4.5
  })
  ok(paste(etiqueta, "2 el globo empieza cerrado; aria-describedby del renglón apunta a él"), !abierto() &&
       isTRUE(ev("document.querySelector('.pan-clima-porque').getAttribute('aria-describedby') === document.querySelector('.pan-clima-globo').id")))
  p <- centro(".pan-clima-nombre-texto")
  raton(p[[1]], p[[2]])
  ok(paste(etiqueta, "3 un mouse real sobre el nombre abre el globo con el enunciado, y sigue abierto con el mouse quieto"),
     espera(abierto, 3) && { Sys.sleep(1); abierto() } && identical(ev("document.querySelector('.pan-clima-globo').textContent.trim()"), esperado))
  cr <- ev(JS_CONTRASTE)
  ok(sprintf("%s 4 el globo: contraste AA (%.2f), dentro de los lados de la tarjeta, visible en la pantalla y sin scroll horizontal",
             etiqueta, cr$globo), cr$globo >= 4.5 && dentro_tarjeta() && en_pantalla_v() && sin_scroll_h())
  foto(sprintf("%s_1293_hover.png", etiqueta))
  raton(5, 5)
  ok(paste(etiqueta, "5 salir con el mouse lo cierra"), espera(function() !abierto(), 3))
  # Keyboard: a key first makes the next programmatic focus a keyboard focus (:focus-visible).
  tecla("Shift", "ShiftLeft", 16L)
  ev("document.querySelector('.pan-clima-porque').focus()")
  ok(paste(etiqueta, "6 el foco de teclado lo abre"), espera(abierto, 3) &&
       isTRUE(ev("document.querySelector('.pan-clima-porque').matches(':focus-visible')")))
  tecla("Escape", "Escape", 27L)
  ok(paste(etiqueta, "7 Esc lo cierra y el foco se queda en el renglón"), espera(function() !abierto(), 3) &&
       isTRUE(ev("document.activeElement === document.querySelector('.pan-clima-porque')")))
  ev("document.activeElement.blur()")

  # 390 px, touch.
  invisible(b$Emulation$setDeviceMetricsOverride(width = 390L, height = 844L, deviceScaleFactor = 2, mobile = TRUE))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 1L))
  Sys.sleep(1)
  al_clima()
  p <- centro(".pan-clima-nombre-texto")
  toque(p[[1]], p[[2]])
  ok(paste(etiqueta, "8 a 390 px un toque lo abre (sin abrir y cerrar en el mismo toque)"), espera(abierto, 3) && { Sys.sleep(0.6); abierto() })
  ok(paste(etiqueta, "9 a 390 px el globo cabe: dentro de la tarjeta y la pantalla, sin scroll horizontal"),
     dentro_tarjeta() && en_pantalla_v() && sin_scroll_h())
  foto(sprintf("%s_390_toque.png", etiqueta))
  q <- centro(".pan-clima .pan-etiqueta")
  toque(q[[1]], q[[2]])
  ok(paste(etiqueta, "10 un toque afuera lo cierra"), espera(function() !abierto(), 3))
  toque(p[[1]], p[[2]]); espera(abierto, 3)
  toque(p[[1]], p[[2]])
  ok(paste(etiqueta, "11 otro toque en el renglón lo cierra"), espera(function() !abierto(), 3))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = FALSE))
  try(b$close(), silent = TRUE); b <<- NULL
  stop_bg_app(app); app <<- NULL
}

ronda("cliente_clasico", "alertas", "cliente", "clasico", 39158L,
      paste("Medio nublado porque hay 6 alertas por cambios fuera de lo habitual en los vencidos de CxC.",
            "No hay avisos urgentes y SAP está al día. Revísalas en Alertas, dentro de Lo que ha pasado."))
ronda("staff_marca", "urgente", "staff", "marca", 39159L,
      paste("Nublado porque hay 1 aviso urgente vigente. Además, hay 3 alertas en los vencidos de CxC.",
            "SAP está al día. Atiéndelo antes que lo demás; está en Lo que ha pasado."))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
