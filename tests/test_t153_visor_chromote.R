# =============================================================================
# tests/test_t153_visor_chromote.R  (T153)
# The document viewer in a real headless Chrome, at Luis's 1293 x 632:
#   Requisiciones (tests/helpers/requisiciones_fixture_app.R): in "Nueva
#   requisición" a PDF, an XLSX and a DOCX waiting to be saved open in the
#   viewer; in a detail, the saved image and pasted table do too.
#   Pasivos (tests/helpers/visor_pasivos_fixture_app.R): the three saved
#   documents of a liability.
# Checked each time: the PDF's URL answers 200 application/pdf inline (this
# session's object); the XLSX is a table with rows; the DOCX's HTML is text
# (no element made, no handler run); no horizontal page scroll; Esc closes
# the viewer and leaves the modal open.
# Chromote needs the machine's turn (rule 28).
#   VISOR_CAPTURAS  folder for screenshots (optional)
# Run from project root:  Rscript tests/test_t153_visor_chromote.R
# =============================================================================
cat("=== test_t153_visor_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("VISOR_CAPTURAS", "")
app <- NULL; app2 <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); stop_bg_app(app2) }, add = TRUE)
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
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1")
subir <- function(selector, rutas) {
  raiz <- b$DOM$getDocument(depth = -1L)$root$nodeId
  n <- b$DOM$querySelector(nodeId = raiz, selector = selector)$nodeId
  invisible(b$DOM$setFileInputFiles(files = as.list(normalizePath(rutas, winslash = "\\")), nodeId = n))
}
clic <- function(sel, i = 0L) ev(sprintf("(function(){ var x = document.querySelectorAll('%s')[%d]; if (!x) return false; x.click(); return true; })()", sel, i))
# The PDF's URL, fetched by the page itself: status, type, disposition.
pdf_url <- function() ev(paste0(
  "(async function(){ var f = document.querySelector('.hdvis iframe'); if (!f) return null;",
  " var r = await fetch(f.getAttribute('src').split('#')[0]);",
  " return [String(r.status), r.headers.get('content-type') || '', r.headers.get('content-disposition') || '', f.getAttribute('src')]; })()"), promesa = TRUE)
geometria <- function() ev(paste0(
  "(function(){ var v = document.querySelector('.hdvis'); var m = document.querySelector('.modal.show .modal-body') || document.body;",
  " if (!v) return null; var a = v.getBoundingClientRect(), c = m.getBoundingClientRect();",
  " return [a.left - c.left, c.right - a.right, a.width, v.scrollWidth - v.clientWidth]; })()"))
dentro <- function(g) !is.null(g) && g[[1]] >= -1 && g[[2]] >= -1 && g[[4]] <= 1

# Invented files: a real PDF with one line, an XLSX (2 sheets), a DOCX whose
# text carries HTML that would run if it were ever injected.
dir_docs <- tempfile("visor_docs_"); dir.create(dir_docs)
grDevices::pdf(file.path(dir_docs, "contrato.pdf"), width = 8.5, height = 11)
graphics::plot.new(); graphics::text(0.5, 0.8, "Contrato de prueba T153", cex = 2); invisible(grDevices::dev.off())
openxlsx::write.xlsx(list(Uno = data.frame(Concepto = c("Cemento", "Varilla", "Arena"), Monto = c(1234.5, 98.25, 10)),
                          Dos = data.frame(Otra = "x")), file.path(dir_docs, "presupuesto.xlsx"))
d <- officer::read_docx()
for (p in c("Carta de prueba", "<img src=x onerror=\"window.__t153=1\">", "<script>window.__t153=2</script> fin"))
  d <- officer::body_add_par(d, p)
print(d, target = file.path(dir_docs, "carta.docx"))
rutas <- file.path(dir_docs, c("contrato.pdf", "presupuesto.xlsx", "carta.docx"))

# ── Requisiciones ────────────────────────────────────────────────────────────
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "compras", REQ_USUARIO = "dani"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value', repo),
                             38993L, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
ok("R0 la app de Requisiciones arrancó", !is.null(app))
if (is.null(app)) quit(status = 1L)
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
invisible(b$Page$navigate("http://127.0.0.1:38993", wait_ = TRUE))
ok("R1 la lista pinta sus filas", espera(function() length(unlist(ev("(HDT.estado('req-t-hdt')||{visibles:[]}).visibles"))) > 0L, 90))

# Shiny idle first: a click while the first data still arrives can be lost.
espera(function() isTRUE(ev("!document.documentElement.classList.contains('shiny-busy')")), 60); Sys.sleep(3)
clic("#req-nueva")
ok("R2 «Nueva requisición» abre", espera(function() isTRUE(ev("!!document.querySelector('.modal.show #req-archivo')")), 40))
subir("#req-archivo", rutas)
ok("R3 los 3 archivos quedan en espera, cada uno con su botón de ver",
   espera(function() identical(ev("document.querySelectorAll('.modal.show .hdreq-ev-ver').length"), 3L), 30))
clic(".modal.show .hdreq-ev-ver", 0L)
ok("R4 el PDF en espera abre el visor con un iframe", espera(function() isTRUE(ev("!!document.querySelector('.hdvis iframe')"))))
u <- pdf_url()
ok("R5 su URL es de esta sesión y responde 200 application/pdf inline",
   !is.null(u) && identical(u[[1]], "200") && identical(u[[2]], "application/pdf") && startsWith(u[[3]], "inline") &&
     grepl("dataobj", u[[4]], fixed = TRUE) && grepl("#view=FitH", u[[4]], fixed = TRUE))
g <- geometria()
ok("R6 1293 px: el visor cabe en el modal, sin scroll horizontal de la página", dentro(g) && sin_scroll_h())
ok("R7 el PDF se ve alto (al menos 300 px)", isTRUE(ev("document.querySelector('.hdvis iframe').getBoundingClientRect().height >= 300")))
foto("req_espera_pdf.png")
clic(".modal.show .hdreq-ev-ver", 1L)
ok("R8 el XLSX en espera: tabla con sus 3 filas y el selector de las 2 hojas",
   espera(function() length(unlist(ev("(HDT.estado('req-vis-tabla-hdt')||{visibles:[]}).visibles"))) == 3L) &&
     identical(ev("document.querySelectorAll('.hdvis select option').length"), 2L))
ok("R9 al cambiar a XLSX el objeto PDF de la sesión ya no se sirve (404)", identical(ev(sprintf(
  "(async function(){ var r = await fetch('%s'); return String(r.status); })()", strsplit(u[[4]], "#", fixed = TRUE)[[1]][1]), promesa = TRUE), "404"))
foto("req_espera_xlsx.png")
clic(".modal.show .hdreq-ev-ver", 2L)
ok("R10 el DOCX: 3 párrafos de texto; el HTML de adentro se ve como texto y no corre",
   espera(function() identical(ev("document.querySelectorAll('.hdvis-texto p').length"), 3L)) &&
     isTRUE(ev("document.querySelector('.hdvis-texto').textContent.indexOf('<img src=x') >= 0")) &&
     identical(ev("document.querySelectorAll('.hdvis-texto img, .hdvis-texto script').length"), 0L) &&
     isTRUE(ev("window.__t153 === undefined")))
ok("R11 sin scroll horizontal con el texto", sin_scroll_h() && dentro(geometria()))
foto("req_espera_docx.png")
ev("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true}))")
ok("R12 Esc cierra el visor y el modal se queda", espera(function() isTRUE(ev("!document.querySelector('.hdvis') && !!document.querySelector('.modal.show')"))))
ev("(function(){ var m = document.querySelector('.modal.show .btn-close'); if (m) m.click(); })()")
espera(function() isTRUE(ev("!document.querySelector('.modal.show')")), 10)

# A saved image and table: the seeded requisition that has them.
ids <- unlist(ev("HDT.estado('req-t-hdt').visibles"))
encontrada <- FALSE
for (id in ids) {
  ev(sprintf("Shiny.setInputValue('req-t-accion', {accion: 'detalle', ids: ['%s'], nonce: Math.random()}, {priority: 'event'})", id))
  if (!espera(function() isTRUE(ev("!!document.querySelector('.modal.show [data-value=\"evidencia\"]')")), 15)) next
  ev("document.querySelector('.modal.show [data-value=\"evidencia\"]').click()")
  if (espera(function() isTRUE(ev("!!document.querySelector('.modal.show .hdreq-mini')")), 6)) { encontrada <- TRUE; break }
  ev("(function(){ var m = document.querySelector('.modal.show .btn-close'); if (m) m.click(); })()")
  espera(function() isTRUE(ev("!document.querySelector('.modal.show')")), 10)
}
ok("R13 hay una requisición con imagen guardada", encontrada)
clic(".modal.show .hdreq-mini")
ok("R14 la imagen guardada abre en el visor y se carga", espera(function() isTRUE(ev(
  "(function(){ var i = document.querySelector('.hdvis img'); return !!i && i.complete && i.naturalWidth > 0; })()"))))
foto("req_guardada_img.png")
clic(".modal.show .hdreq-ev-galeria .hdreq-doc")
ok("R15 la tabla pegada guardada abre con sus filas", espera(function()
  length(unlist(ev("(HDT.estado('req-vis-tabla-hdt')||{visibles:[]}).visibles"))) >= 1L))
ok("R16 sin scroll horizontal en el detalle", sin_scroll_h() && dentro(geometria()))
foto("req_guardada_tabla.png")
try(b$close(), silent = TRUE); b <- NULL
stop_bg_app(app); app <- NULL

# ── Pasivos ──────────────────────────────────────────────────────────────────
app2 <- tryCatch(start_bg_app(sprintf('Sys.setenv(VISOR_DOCS = "%s"); setwd("%s"); source("tests/helpers/visor_pasivos_fixture_app.R")$value',
                                      normalizePath(dir_docs, winslash = "/"), repo), 38994L, timeout_s = 120),
                 error = function(e) { message(conditionMessage(e)); NULL })
ok("D0 la app de Pasivos arrancó", !is.null(app2))
if (!is.null(app2)) {
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate("http://127.0.0.1:38994", wait_ = TRUE))
  espera(function() isTRUE(ev("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())")), 60)
  clic("#abrir")
  espera(function() isTRUE(ev("!!document.querySelector('.modal.show details.pdoc')")), 20)
  ev("(function(){ var d = document.querySelector('.modal.show details.pdoc'); d.open = true; })()")
  ok("D1 la sección Documentos lista los 3", espera(function() identical(ev("document.querySelectorAll('.modal.show .hdreq-doc').length"), 3L), 30))
  clic(".modal.show .hdreq-doc", 0L)
  ok("D2 el PDF abre el visor", espera(function() isTRUE(ev("!!document.querySelector('.hdvis iframe')"))))
  u <- pdf_url()
  ok("D3 su URL responde 200 application/pdf inline", !is.null(u) && identical(u[[1]], "200") &&
       identical(u[[2]], "application/pdf") && startsWith(u[[3]], "inline"))
  ok("D4 1293 px: cabe en el modal, sin scroll horizontal", dentro(geometria()) && sin_scroll_h())
  foto("pas_pdf.png")
  clic(".modal.show .hdreq-doc", 1L)
  ok("D5 el XLSX: tabla con sus filas", espera(function() length(unlist(ev("(HDT.estado('pdoc_visor-tabla-hdt')||{visibles:[]}).visibles"))) == 3L))
  foto("pas_xlsx.png")
  clic(".modal.show .hdreq-doc", 2L)
  ok("D6 el DOCX: texto, nada inyectado", espera(function() identical(ev("document.querySelectorAll('.hdvis-texto p').length"), 3L)) &&
       isTRUE(ev("window.__t153 === undefined")))
  ok("D7 sin scroll horizontal con el texto", dentro(geometria()) && sin_scroll_h())
  foto("pas_docx.png")
  ev("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true}))")
  ok("D8 Esc cierra el visor y el modal se queda", espera(function() isTRUE(ev("!document.querySelector('.hdvis') && !!document.querySelector('.modal.show')"))))
}

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
