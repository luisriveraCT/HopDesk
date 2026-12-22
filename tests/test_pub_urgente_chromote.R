# =============================================================================
# tests/test_pub_urgente_chromote.R
# Urgente y «Ver más» (Luis 2026-12-22), in Chrome, at 1293, 1772 and 390 px,
# over the real Panorama and the in-memory S3
# (tests/helpers/publicar_urgente_fixture_app.R), seen by the AUTHOR of the
# Urgente:
#   - the Urgente is the first Destacado, in copper, with its «Urgente» tag;
#   - in the feed its row is marked urgent, and the Cinta starts with it;
#   - the Clima is cloudy while it lasts;
#   - a row whose text the browser cut shows a discreet «Ver más» that opens
#     the detail with the whole text; a row that fits shows none, and its
#     title still opens the detail;
#   - nothing wider than the phone; no R error.
# Captures in tests/out/pub_urgente_*.png (for review; invented data only).
#
# Run from project root:  Rscript tests/test_pub_urgente_chromote.R
# =============================================================================
cat("=== test_pub_urgente_chromote ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/live_app_harness.R")
raiz <- normalizePath(".", winslash = "/"); PORT <- 38998L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/publicar_urgente_fixture_app.R")$value', raiz), PORT, timeout_s = 180),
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
  writeBin(jsonlite::base64_dec(r$data), file.path("tests/out", paste0("pub_urgente_", nombre, ".png")))
}
tam <- function(w, h, movil = FALSE) {
  b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = 1, mobile = movil)
  Sys.sleep(0.8)
}
cargar <- function() {
  b$Page$navigate(sprintf("http://127.0.0.1:%d/", PORT)); Sys.sleep(1)
  esperar("!!document.querySelector('.pan-carrusel') && !!document.querySelector('.pan-item') &&
           document.documentElement.classList.contains('shiny-busy') === false", 60)
}
fila <- function(patron) sprintf("Array.from(document.querySelectorAll('.pan-item')).find(function(li){ return /%s/.test(li.innerText); })", patron)
ir_a <- function(js_el) ev(sprintf("(function(){ var e = %s; var s = e.closest('.overflow-auto'); s.style.scrollBehavior = 'auto';
  s.scrollTop += e.getBoundingClientRect().top - 120; })()", js_el))
cerrar_modal <- function() { ev("(function(){ var b = document.querySelector('.modal.show .modal-footer button'); if (b) b.click(); })()")
                             esperar("!document.querySelector('.modal.show')", 10) }

for (t in list(list(1293, 632, FALSE, "1293"), list(1772, 900, FALSE, "1772"), list(390, 844, TRUE, "390"))) {
  cat("--", t[[4]], "px --\n")
  tam(t[[1]], t[[2]], t[[3]])
  ok(paste(t[[4]], "Panorama carga"), cargar())
  ok(paste(t[[4]], "el primer Destacado es el Urgente, en cobre y con su etiqueta"),
     ev("(function(){ var d = document.querySelector('.pan-carrusel .pan-destacado'); if (!d) return false;
          var cs = getComputedStyle(d);
          return d.classList.contains('pan-tono-urgente') && /Corte de luz/.test(d.innerText) && /urgente/i.test(d.innerText) &&
                 parseFloat(cs.borderLeftWidth) >= 4 && cs.borderLeftColor !== 'rgba(0, 0, 0, 0)'; })()"))
  ok(paste(t[[4]], "en el feed su fila va marcada como Urgente"),
     ev(sprintf("(function(){ var x = %s; return !!x && x.classList.contains('pan-item--urgente') && /urgente/i.test(x.innerText); })()",
                fila("Corte de luz"))))
  ok(paste(t[[4]], "la Cinta empieza por el Urgente"),
     ev("(function(){ var b = document.querySelector('.pan-cinta-item .pan-cinta-badge'); return !!b && /urgente/i.test(b.innerText); })()"))
  ok(paste(t[[4]], "el Clima está nublado"), ev("!!document.querySelector('.pan-clima--nublado')"))
  ok(paste(t[[4]], "nada más ancho que la ventana"), ev("document.documentElement.scrollWidth <= innerWidth + 1"))
  ev("(function(){ var e = document.querySelector('.pan-carrusel'), s = e.closest('.overflow-auto'); s.style.scrollBehavior = 'auto';
       s.scrollTop += e.getBoundingClientRect().top - 90; })()"); Sys.sleep(0.8)
  captura(paste0(t[[4]], "_destacado"))
  ok(paste(t[[4]], "la fila de texto largo está cortada y muestra «Ver más»"),
     esperar(sprintf("(function(){ var x = %s; if (!x) return false; var v = x.querySelector('.pan-pub-vermas');
          return x.classList.contains('pan-item--cortado') && !!v && v.offsetParent !== null; })()", fila("calendario de pagos")), 10))
  if (t[[4]] != "390") {
    ok(paste(t[[4]], "una fila que cabe no muestra «Ver más»"),
       ev(sprintf("(function(){ var x = %s; var v = x.querySelector('.pan-pub-vermas');
            return !x.classList.contains('pan-item--cortado') && !!v && v.offsetParent === null; })()", fila("Cierre de mes el viernes"))))
  }
  ir_a(fila("calendario de pagos")); Sys.sleep(0.6)
  captura(paste0(t[[4]], "_feed"))
  ev(sprintf("%s.querySelector('.pan-pub-vermas').click()", fila("calendario de pagos")))
  ok(paste(t[[4]], "«Ver más» abre el detalle con el texto completo"),
     esperar("(function(){ var m = document.querySelector('.modal.show'); return !!m && /FIN DEL TEXTO COMPLETO/.test(m.innerText) &&
       m.querySelector('.modal-dialog').getBoundingClientRect().right <= innerWidth + 1; })()", 20))
  captura(paste0(t[[4]], "_detalle"))
  cerrar_modal()
  ev(sprintf("%s.querySelector('.pan-item-titulo').click()", fila("Corte de luz")))
  ok(paste(t[[4]], "el título del Urgente abre su detalle, en cobre"),
     esperar("(function(){ var m = document.querySelector('.modal.show'); return !!m && /el servicio vuelve a las 16:00/.test(m.innerText) &&
       !!m.querySelector('.pan-tono-urgente'); })()", 20))
  if (t[[4]] == "1293") captura("1293_detalle_urgente")
  cerrar_modal()
}

errores <- tryCatch(paste(app$read_error_lines(), collapse = "\n"), error = function(e) "")
ok("sin errores de R en la app", !grepl("Error|Warning: Error", errores))
cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
