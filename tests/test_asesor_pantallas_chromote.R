# =============================================================================
# tests/test_asesor_pantallas_chromote.R
# The advisor's screens in a real headless Chrome at Luis's 1293x632,
# against tests/helpers/asesor_pantallas_fixture_app.R (real code, in-memory
# S3, synthetic data). Every click and keystroke is a real input event.
#   N · Ajustes › «Asesor: notas» (part 1b): the button opens the panel with
#       its table; a draft with a judgement is held with the reason on
#       screen and nothing saved; a clean one is saved as a draft; its
#       author gets no «Aprobar»; another person with the key approves it.
#   V · Usuarios › «Bitácora del asesor» (part 2b): the month's index in
#       its table, no Excel; a row opens ITS conversation, both questions,
#       nothing of the other one; markup in a question or in the coded copy
#       is shown as text and never runs; entering and opening are logged.
#       With the key the screen prints (content and watermark); Ctrl+P is
#       logged (part 3c).
#   T · the same screen under a temporary access (part 3c): the notice and
#       «Entendido» before anything; the print stylesheet leaves only its
#       notice; one Ctrl+P is one row; the capture key is logged. (The key
#       events are dispatched in the page: a real Ctrl+P would open the
#       print dialog.)
#   All: nothing wider than the window.
# Run from project root:  Rscript tests/test_asesor_pantallas_chromote.R
# =============================================================================
cat("=== test_asesor_pantallas_chromote ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
app <- NULL; b <- NULL
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); try(stop_bg_app(app), silent = TRUE); app <<- NULL; b <<- NULL }

ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved") "none" else "left",
                             buttons = botones, clickCount = 1L)
clic <- function(js_el) { p <- centro(js_el); raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.8) }
escribir <- function(id, texto) {
  clic(sprintf("document.getElementById('%s')", id))
  ev(sprintf("(function(){ var e = document.getElementById('%s'); e.select(); })()", id))
  b$Input$dispatchKeyEvent(type = "keyDown", key = "Backspace", code = "Backspace", windowsVirtualKeyCode = 8L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Backspace", code = "Backspace", windowsVirtualKeyCode = 8L)
  b$Input$insertText(text = texto); Sys.sleep(0.8)
}
existe <- function(css) isTRUE(ev(sprintf("!!document.querySelector(%s)", jsonlite::toJSON(css, auto_unbox = TRUE))))
visible <- function(css) isTRUE(ev(sprintf("(function(){ var e = document.querySelector(%s); return !!e && e.offsetParent !== null; })()",
                                          jsonlite::toJSON(css, auto_unbox = TRUE))))
esperar <- function(f, s = 20) isTRUE(tryCatch(poll_until(function() isTRUE(f()), timeout_s = s), error = function(e) FALSE))
cuerpo <- function() ev("document.body.innerText")
# The browser keeps each table under its container's id (<id>-hdt).
estado <- function(t) ev(sprintf("HDT.estado('%s-hdt')", t))
ids <- function(t) unlist(estado(t)$visibles)
fila <- function(t, id) sprintf("HDT.fila('%s-hdt', '%s')", t, id %||% "ninguna")
listo <- function(t) esperar(function() ev(sprintf("!!window.HDT && !!document.getElementById('%s-hdt') && !!HDT.estado('%s-hdt')", t, t)), 30)
ancho_ok <- function() isTRUE(ev("document.documentElement.scrollWidth <= window.innerWidth + 1"))
registro <- function() ev("document.getElementById('registro').innerText")
arrancar <- function(pantalla) {
  limpiar()
  port <- httpuv::randomPort()
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(FX_PANTALLA = "%s", FX_RAIZ = "%s"); setwd("%s"); source("tests/helpers/asesor_pantallas_fixture_app.R")$value',
                                        pantalla, repo, repo), port, timeout_s = 180),
                   error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  b$Page$navigate(sprintf("http://127.0.0.1:%d", port)); b$Page$loadEventFired(wait_ = TRUE)
  esperar(function() ev("!!window.Shiny && !!Shiny.shinyapp && Shiny.shinyapp.isConnected()"), 30)
}

tryCatch({
  cat("== N. Ajustes › Asesor: notas ==\n")
  ok("N0 la app de prueba arranca", arrancar("notas"))
  ok("N1 el boton del hub y, al pulsarlo, el panel con su tabla",
     esperar(function() visible("#stg_btn_asesor_contexto")) && { clic("document.getElementById('stg_btn_asesor_contexto')"); listo("asesor_contexto_t") } &&
     visible("#actx_nueva") && !length(ids("asesor_contexto_t")))
  clic("document.getElementById('actx_nueva')")
  ok("N2 «Nueva» abre el editor", esperar(function() visible("#actx_texto")))
  clic("document.querySelector('input[name=actx_tipo][value=general]')")
  escribir("actx_texto", "Son morosos desde marzo")
  clic("document.getElementById('actx_guardar')")
  ok("N3 un juicio: el motivo en pantalla y nada guardado",
     esperar(function() grepl("moros", ev("(document.querySelector('#actx_form .alert-warning')||{}).innerText || ''"))) &&
     !length(ids("asesor_contexto_t")))
  escribir("actx_texto", "Pagamos a proveedores los martes.")
  clic("document.getElementById('actx_guardar')")
  ok("N4 un texto limpio se guarda como borrador", esperar(function() length(ids("asesor_contexto_t")) == 1L) &&
     grepl("Por aprobar", ev(sprintf("%s.textContent", fila("asesor_contexto_t", ids("asesor_contexto_t")[1])))))
  id1 <- ids("asesor_contexto_t")[1] %||% "ninguna"
  clic(fila("asesor_contexto_t", id1))
  ok("N5 su autora no ve «Aprobar»", esperar(function() visible("#actx_retirar")) && !existe("#actx_aprobar"))
  clic("document.querySelector('input[name=quien][value=beto]')")
  esperar(function() listo("asesor_contexto_t") && length(ids("asesor_contexto_t")) == 1L)
  clic(fila("asesor_contexto_t", id1))
  ok("N6 otra persona con la llave la aprueba", esperar(function() visible("#actx_aprobar")) && {
     clic("document.getElementById('actx_aprobar')")
     esperar(function() grepl("Aprobada", ev(sprintf("%s.textContent", fila("asesor_contexto_t", ids("asesor_contexto_t")[1]))))) })
  ok("N7 nada mas ancho que la ventana", ancho_ok())

  cat("\n== V. Usuarios › Bitácora del asesor ==\n")
  ok("V0 la app de prueba arranca", arrancar("visor"))
  ok("V1 el indice del mes en su tabla: las 3 preguntas de networks, sin Excel",
     listo("abv-indice_t") && esperar(function() length(ids("abv-indice_t")) == 3L) &&
     visible("#abv-cliente-selectized") && visible("#abv-mes-selectized") && !grepl("Excel", ev("document.getElementById('abv-indice_t-hdt').innerText")))
  r <- ids("abv-indice_t")
  clic(fila("abv-indice_t", r[length(r)]))   # the oldest: A's first question
  ok("V2 una fila abre SU conversacion: las dos preguntas de A, nada de B",
     esperar(function() grepl("Respuesta uno de A", cuerpo(), fixed = TRUE)) &&
     grepl("Respuesta dos de A", cuerpo(), fixed = TRUE) && !grepl("Respuesta de B", cuerpo(), fixed = TRUE))
  ok("V3 el marcado de una pregunta se ve como texto y no corre",
     grepl("<script>window.__xss=2</script>", cuerpo(), fixed = TRUE) && is.null(ev("window.__xss")))
  clic("Array.from(document.querySelectorAll('#abv-conversacion .nav-link')).filter(function(a){ return /codificada/i.test(a.textContent); })[0]")
  ok("V4 la copia codificada en su pestania: la pregunta codificada y el marcado de la API como texto",
     esperar(function() grepl("codificada: Pregunta uno de A", cuerpo(), fixed = TRUE)) &&
     grepl("<img src=x onerror", cuerpo(), fixed = TRUE) && is.null(ev("window.__xss")) &&
     !existe("#abv-conversacion img"))
  ok("V5 entrar y abrir quedan en el registro", esperar(function() {
     g <- registro(); grepl("asesor_bitacora_entrar", g) && grepl("asesor_bitacora_abrir", g) }))
  # Part 2b-2: the watermark and the signature on copied text (www/asesor_bitacora.js).
  marca <- function() ev("(function(){ var m = document.querySelector('.abv-zona .abv-marca'), z = document.querySelector('.abv-zona');
    if (!m || !z) return null; var sp = m.querySelector('span'), rm = m.getBoundingClientRect(), rz = z.getBoundingClientRect();
    return { txt: sp ? getComputedStyle(sp, '::after').content : '', pe: getComputedStyle(m).pointerEvents,
             cubre: Math.abs(rm.height - rz.height) < 2 && Math.abs(rm.width - rz.width) < 2 &&
                    m.children.length >= Math.ceil(rm.width / 288) * Math.ceil(rm.height / 96),
             en_texto: z.innerText.indexOf('mouse · Networks') >= 0 }; })()")
  ok("V7 la marca de agua cubre toda la pantalla: cuenta, cliente y la hora del navegador, sin clics y fuera del texto",
     esperar(function() { m <- marca(); is.list(m) && grepl("mouse · Networks · \\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}", m$txt) &&
       identical(m$pe, "none") && isTRUE(m$cubre) && identical(m$en_texto, FALSE) }))
  ok("V8 un clic llega al contenido, no a la marca", isTRUE(ev("(function(){ var h = document.querySelector('.abv-zona h6'); h.scrollIntoView({ block: 'center', behavior: 'instant' });
    var r = h.getBoundingClientRect(), e = document.elementFromPoint(r.left + 5, r.top + r.height / 2); return !!e && (e === h || h.contains(e)); })()")))
  copiar <- function(js_el) ev(sprintf("(function(){ var el = %s; var r = document.createRange(); r.selectNodeContents(el);
    var s = window.getSelection(); s.removeAllRanges(); s.addRange(r); var dt = new DataTransfer();
    var no = el.dispatchEvent(new ClipboardEvent('copy', { clipboardData: dt, bubbles: true, cancelable: true }));
    var out = { texto: dt.getData('text/plain'), firmado: !no, sel: String(s) }; s.removeAllRanges(); return out; })()", js_el))
  cp <- copiar("document.querySelector('#abv-conversacion [data-n=\"1\"] .tab-pane.active .abv-texto')")
  ok("V9 lo copiado de una conversacion lleva la seleccion y la firma, y queda en el registro",
     isTRUE(cp$firmado) && nzchar(cp$sel %||% "") && startsWith(cp$texto %||% "", cp$sel) &&
     grepl("Copiado por mouse el \\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2} de la bitácora del asesor de HopDesk", cp$texto) &&
     esperar(function() grepl("asesor_bitacora_copiar", registro())))
  fuera <- copiar("(function(){ var d = document.createElement('div'); d.id = 'abv_fuera'; d.textContent = 'fuera de la bitacora'; document.body.appendChild(d); return d; })()")
  ev("(document.getElementById('abv_fuera') || { remove: function(){} }).remove()")
  ok("V10 lo copiado fuera de la pantalla no se toca", identical(fuera$firmado, FALSE) && !nzchar(fuera$texto %||% ""))
  ok("V6 nada mas ancho que la ventana", ancho_ok())
  # Part 3c: printing (the key prints, with the watermark). Hidden = neither
  # the element nor anything in it draws a box (an output's own div is
  # display: contents and never draws one).
  oculto <- function(css) isTRUE(ev(sprintf("(function(){ var e = document.querySelector(%s); if (!e) return true;
    return ![e].concat(Array.from(e.querySelectorAll('*'))).some(function (x) { return x.getClientRects().length > 0; }); })()",
                                            jsonlite::toJSON(css, auto_unbox = TRUE))))
  invisible(b$Emulation$setEmulatedMedia(media = "print"))
  ok("V11 con la llave la pantalla se imprime: el contenido y la marca, sin el aviso",
     !oculto(".abv-zona h6") && !oculto("#abv-conversacion") && !oculto(".abv-zona .abv-marca") && !existe(".abv-aviso-impresion"))
  invisible(b$Emulation$setEmulatedMedia(media = ""))
  ev("document.dispatchEvent(new KeyboardEvent('keydown', { key: 'p', ctrlKey: true, bubbles: true }))")
  ok("V12 Ctrl+P queda en el registro", esperar(function() grepl("asesor_bitacora_imprimir_intento", registro())))

  cat("\n== T. La bitácora con acceso temporal (parte 3c) ==\n")
  ok("T0 la app de prueba arranca", arrancar("temporal"))
  ok("T1 primero el aviso y «Entendido»; nada de la bitacora",
     esperar(function() visible("#abv-entendido")) && grepl("Este acceso queda registrado", cuerpo(), fixed = TRUE) &&
     !existe("#abv-cliente") && !existe("#abv-indice_t-hdt"))
  clic("document.getElementById('abv-entendido')")
  ok("T2 tras «Entendido»: el indice de networks, y el aviso queda en el registro",
     listo("abv-indice_t") && esperar(function() length(ids("abv-indice_t")) == 3L) &&
     esperar(function() grepl("asesor_bitacora_entendido", registro())))
  r <- ids("abv-indice_t")
  clic(fila("abv-indice_t", r[length(r)]))
  ok("T3 una conversacion se abre y queda en el registro",
     esperar(function() grepl("Respuesta uno de A", cuerpo(), fixed = TRUE)) && esperar(function() grepl("asesor_bitacora_abrir", registro())))
  ok("T4 en pantalla el aviso de impresion no se ve", oculto(".abv-aviso-impresion"))
  invisible(b$Emulation$setEmulatedMedia(media = "print"))
  ok("T5 al imprimir: el contenido y la marca desaparecen, queda solo el aviso",
     oculto(".abv-zona h6") && oculto("#abv-conversacion") && oculto("#abv-indice_t-hdt") && oculto(".abv-zona .abv-marca") &&
     !oculto(".abv-aviso-impresion") &&
     grepl("Impresión no disponible con acceso temporal", ev("document.querySelector('.abv-aviso-impresion').innerText"), fixed = TRUE))
  invisible(b$Emulation$setEmulatedMedia(media = ""))
  ev("document.dispatchEvent(new KeyboardEvent('keydown', { key: 'p', ctrlKey: true, bubbles: true }))")
  ev("window.dispatchEvent(new Event('beforeprint'))")
  ok("T6 Ctrl+P y la impresion del navegador del mismo intento: una sola fila",
     esperar(function() grepl("asesor_bitacora_imprimir_intento", registro())) && {
       Sys.sleep(1); sum(strsplit(registro(), "\n")[[1]] == "asesor_bitacora_imprimir_intento") == 1L })
  ev("document.dispatchEvent(new KeyboardEvent('keyup', { key: 'PrintScreen', bubbles: true }))")
  ok("T7 la tecla de captura queda como captura posible", esperar(function() grepl("asesor_bitacora_captura_posible", registro())))
  ok("T8 nada mas ancho que la ventana", ancho_ok())
}, finally = limpiar())

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
