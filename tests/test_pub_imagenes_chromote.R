# =============================================================================
# tests/test_pub_imagenes_chromote.R
# Publicar con imágenes y tablas (Luis 2026-12-22), in Chrome, at 1293, 1772
# and 390 px, over the real Panorama and the in-memory S3
# (tests/helpers/publicar_imagenes_fixture_app.R):
#   - the Destacado shows its image (loaded, inside its card) and "Ver adjuntos";
#   - tapping the image opens the detail with the image at full width;
#   - the feed's clip opens a table's publication with the table in the viewer;
#   - a made-up image URL is not served;
#   - Publicar: a chosen image and a pasted table wait as chips, the image in
#     the preview; Publicar saves them and Panorama shows the new one;
#   - nothing wider than the phone; no R error.
# Captures in tests/out/pub_imagenes_*.png (for review; invented data only).
#
# Run from project root:  Rscript tests/test_pub_imagenes_chromote.R
# =============================================================================
cat("=== test_pub_imagenes_chromote ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/live_app_harness.R")
raiz <- normalizePath(".", winslash = "/"); PORT <- 38997L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/publicar_imagenes_fixture_app.R")$value', raiz), PORT, timeout_s = 180),
                error = function(e) { message(conditionMessage(e)); NULL })
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat(sprintf("\n%d passed, %d failed\n", .pass, .fail)); quit(status = 1L) }
b <- new_chromote_session()
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
esperar <- function(js, s = 30) { for (k in seq_len(s * 2)) { if (isTRUE(tryCatch(ev(js), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.5) }; FALSE }
dir.create("tests/out", showWarnings = FALSE)
captura <- function(nombre) {
  r <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(r$data), file.path("tests/out", paste0("pub_imagenes_", nombre, ".png")))
}
tam <- function(w, h, movil = FALSE) {
  b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = movil)
  Sys.sleep(0.8)
}
cargar <- function() {
  b$Page$navigate(sprintf("http://127.0.0.1:%d/", PORT)); Sys.sleep(1)
  esperar("!!document.querySelector('.pan-carrusel') && document.documentElement.classList.contains('shiny-busy') === false", 60)
}
# The Destacado with an image: show its slide (a lazy image in a hidden slide never loads).
IMG_DESTACADO <- "(function(){ var a = Array.from(document.querySelectorAll('.pan-carrusel .pan-destacado'));
  var i = a.findIndex(function(x){ return x.querySelector('.pan-pub-imagen img'); });
  if (i < 0) return -1; var p = document.querySelectorAll('.pan-carrusel .pan-punto-nav')[i]; if (p) p.click(); return i; })()"
IMG_OK <- "(function(){ var g = document.querySelector('.pan-carrusel .pan-destacado.activa .pan-pub-imagen img');
  if (!g || !g.complete || g.naturalWidth === 0) return false;
  var c = g.closest('.pan-destacado').getBoundingClientRect(), r = g.getBoundingClientRect();
  return r.width > 0 && r.left >= c.left - 1 && r.right <= c.right + 1 && r.height <= 181; })()"
cerrar_modal <- function() { ev("(function(){ var b = document.querySelector('.modal.show .modal-footer button'); if (b) b.click(); })()")
                             esperar("!document.querySelector('.modal.show')", 10) }

for (t in list(list(1293, 632, FALSE, "1293"), list(1772, 900, FALSE, "1772"), list(390, 844, TRUE, "390"))) {
  cat("--", t[[4]], "px --\n")
  tam(t[[1]], t[[2]], t[[3]])
  ok(paste(t[[4]], "Panorama carga"), cargar())
  ok(paste(t[[4]], "hay un Destacado con imagen"), ev(IMG_DESTACADO) >= 0)
  ok(paste(t[[4]], "su imagen se carga y queda dentro de la tarjeta (alto <= 180)"), esperar(IMG_OK, 20))
  ok(paste(t[[4]], "nada más ancho que la ventana"), ev("document.documentElement.scrollWidth <= innerWidth + 1"))
  ok(paste(t[[4]], "el feed muestra el clip con la cuenta, sin emoji"),
     ev("(function(){ var c = document.querySelectorAll('.pan-pub-clip'); return c.length >= 2 &&
          !!c[0].querySelector('.fa-paperclip') && !/[\\u{1F300}-\\u{1FAFF}]/u.test(document.body.innerText); })()"))
  ev("(function(){ var e = document.querySelector('.pan-carrusel .pan-destacado.activa'), s = e.closest('.overflow-auto');
       s.style.scrollBehavior = 'auto'; s.scrollTop += e.getBoundingClientRect().top - 90; })()"); Sys.sleep(1)
  captura(paste0(t[[4]], "_destacado"))
  ev("document.querySelector('.pan-carrusel .pan-destacado.activa .pan-pub-imagen').click()")
  ok(paste(t[[4]], "tocar la imagen abre el detalle con la imagen a todo lo ancho"),
     esperar("(function(){ var g = document.querySelector('.modal.show .pan-pub-imagen-grande');
       return !!g && g.complete && g.naturalWidth > 0 && g.getBoundingClientRect().right <= innerWidth + 1; })()", 20))
  captura(paste0(t[[4]], "_detalle_imagen"))
  if (t[[4]] == "1293") {
    ok("una URL inventada no sirve nada",
       ev("(function(){ var s = document.querySelector('.modal.show .pan-pub-imagen-grande').getAttribute('src');
           var f = s.replace(/pubimg_[0-9a-f]+/, 'pubimg_' + '0'.repeat(32));
           return fetch(f).then(function(r){ return r.status !== 200; }); })()"))
  }
  cerrar_modal()
  ev("(function(){ var x = Array.from(document.querySelectorAll('.pan-item')).find(function(li){ return /Saldos por banco/.test(li.innerText); });
       x.querySelector('.pan-pub-clip').click(); })()")
  ok(paste(t[[4]], "el clip abre la tabla en el visor, con sus datos"),
     esperar("(function(){ var m = document.querySelector('.modal.show'); return !!m && /Banco Uno/.test(m.innerText) &&
       m.querySelector('.modal-dialog').getBoundingClientRect().right <= innerWidth + 1; })()", 20))
  captura(paste0(t[[4]], "_detalle_tabla"))
  cerrar_modal()
}

cat("-- Publicar (1293 px) --\n")
tam(1293, 632)
cargar()
ev("Shiny.setInputValue('pan-abrir_publicar', Date.now(), {priority: 'event'})")
ok("Publicar abre con la zona de imágenes y tablas", esperar("!!document.getElementById('pan-pub-adj_zona') && document.getElementById('pan-pub-adj_zona').offsetParent !== null", 20))
f <- tempfile(fileext = ".png")
magick::image_write(magick::image_annotate(magick::image_blank(800, 300, "#2E6B4F"), "Convivio de fin de año",
                                           size = 56, color = "white", gravity = "center"), f, format = "png")
doc <- b$DOM$getDocument()
nodo <- b$DOM$querySelector(nodeId = doc$root$nodeId, selector = "#pan-pub-adj_archivo")
b$DOM$setFileInputFiles(files = list(normalizePath(f)), nodeId = nodo$nodeId)
ok("la imagen elegida espera como chip",
   esperar("(function(){ var l = document.querySelector('.pan-adj-lista'); return !!l && /PNG/.test(l.innerText); })()", 30))
ok("y se ve en la vista previa", esperar("(function(){ var g = document.querySelector('.pan-vista .pan-pub-imagen img');
     return !!g && g.complete && g.naturalWidth > 0; })()", 20))
ev("Shiny.setInputValue('pan-pub-adj_pegado_texto', {texto: 'Área\\tPersonas\\nTesorería\\t4\\nCompras\\t3', t: Date.now()}, {priority: 'event'})")
ok("pegar celdas muestra la tabla antes de agregarla", esperar("/Tesorería/.test((document.querySelector('.hdreq-pegado') || {}).innerText || '')", 20))
ev("(function(){ var t = document.getElementById('pan-pub-adj_pegado_titulo'); t.value = 'Quién asiste'; $(t).trigger('change'); })()")
Sys.sleep(0.6)
ev("document.getElementById('pan-pub-adj_pegado_agregar').click()")
ok("la tabla queda como segundo chip", esperar("(function(){ var l = document.querySelector('.pan-adj-lista'); return !!l && /Quién asiste/.test(l.innerText) &&
     !document.querySelector('.hdreq-pegado'); })()", 20))
ok("la vista previa dice «Ver adjuntos (2)»", esperar("/Ver adjuntos \\(2\\)/.test(document.querySelector('.pan-vista').innerText)", 10))
ev("(function(){ var t = document.getElementById('pan-pub-titulo'); t.value = 'Convivio de fin de año'; $(t).trigger('change');
    var m = document.getElementById('pan-pub-mensaje'); m.value = 'El viernes a las 14:00. La lista está en la tabla.'; $(m).trigger('change'); })()")
Sys.sleep(0.8)
captura("1293_publicar")
ev("(function(){ var e = document.querySelector('.pan-adjuntos'), s = e.closest('.overflow-auto'); s.style.scrollBehavior = 'auto'; s.scrollTop += e.getBoundingClientRect().top - 200; })()"); Sys.sleep(0.5)
captura("1293_publicar_adjuntos")
ev("document.getElementById('pan-pub-publicar').click()")
ok("al publicar, la zona queda vacía", esperar("!document.querySelector('.pan-adj-lista')", 30))
ev("Shiny.setInputValue('pan-pub-volver', Date.now(), {priority: 'event'})")
ok("Panorama muestra la nueva publicación con su clip de 2",
   esperar("(function(){ var x = Array.from(document.querySelectorAll('.pan-item')).find(function(li){ return /Convivio de fin de año/.test(li.innerText); });
     return !!x && /2/.test((x.querySelector('.pan-pub-clip') || {}).innerText || ''); })()", 40))
ev("(function(){ var x = Array.from(document.querySelectorAll('.pan-item')).find(function(li){ return /Convivio de fin de año/.test(li.innerText); }); var s = x.closest('.overflow-auto'); s.style.scrollBehavior = 'auto'; s.scrollTop += x.getBoundingClientRect().top - 200; })()"); Sys.sleep(0.5)
captura("1293_publicada")

errores <- tryCatch(paste(app$read_error_lines(), collapse = "\n"), error = function(e) "")
ok("sin errores de R en la app", !grepl("Error|Warning: Error", errores))
cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
