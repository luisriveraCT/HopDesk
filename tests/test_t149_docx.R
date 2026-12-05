# =============================================================================
# tests/test_t149_docx.R
# T149: Word (.docx) in Requisiciones' evidence (R/adjuntos_s3.R).
#   1  a real .docx passes: type from the bytes (a zip with word/document.xml),
#      its MIME, its key; the upload box offers .docx
#   2  name vs bytes: an .xlsx renamed .docx (and a .docx renamed .xlsx) is
#      refused with its own message
#   3  .doc (OLE) and .docm (macros) are refused, saying "save it as .docx"
#   4  Pasivos' documents (adjdoc_preparar, T106) take Word too, with the
#      same rules (Luis: "es lo mismo"), in their own words
#   5  nothing else moved: xlsx, an xlsm renamed, a plain zip
# Run from the repo root:  Rscript --vanilla tests/test_t149_docx.R
# =============================================================================
cat("=== test_t149_docx ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in c("R/i18n.R", "R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/adjuntos_documentos.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
err <- function(expr) tryCatch({ q(expr); NULL }, error = function(e) e)
leer <- function(f) readBin(f, "raw", file.info(f)$size)
copia <- function(f, nombre) { d <- tempfile(); dir.create(d); g <- file.path(d, nombre); file.copy(f, g); g }

# A real .docx (officer writes what Word writes), and a real .xlsx.
docx <- tempfile(fileext = ".docx")
print(officer::body_add_par(officer::read_docx(), "Cotización de prueba"), target = docx)
xlsx <- tempfile(fileext = ".xlsx")
openxlsx::write.xlsx(data.frame(a = 1:3), xlsx)
# The same zip plus a macro project (an .docm renamed), and an OLE file (.doc).
rezip <- function(f, extra, ext) {
  d <- tempfile(); dir.create(d); utils::unzip(f, exdir = d)
  dir.create(dirname(file.path(d, extra)), showWarnings = FALSE, recursive = TRUE)
  writeBin(as.raw(1:10), file.path(d, extra))
  out <- tempfile(fileext = ext)
  zip::zipr(out, list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE))
  out
}
docm <- rezip(docx, "word/vbaProject.bin", ".docm")
ole <- tempfile(fileext = ".doc")
writeBin(c(as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1)), as.raw(rep(0L, 504))), ole)
MIME_DOCX <- "application/vnd.openxmlformats-officedocument.wordprocessingml.document"

cat("== 1. un .docx real pasa ==\n")
ok("1.1 los bytes dicen docx (zip con word/document.xml)", identical(adjunto_tipo_por_bytes(leer(docx)), "docx"))
p <- err(NULL); p <- tryCatch(q(adjunto_preparar(copia(docx, "Cotización CEMEX.docx"), "Cotización CEMEX.docx", "archivo")), error = function(e) e)
ok("1.2 adjunto_preparar lo acepta: ext docx, su MIME, no es imagen, los mismos bytes, el nombre para mostrar",
   !inherits(p, "error") && identical(p$ext, "docx") && identical(p$mime, MIME_DOCX) && isFALSE(p$es_imagen) &&
     identical(p$bytes, leer(docx)) && identical(p$nombre, "Cotización CEMEX.docx"),
   detalle = if (inherits(p, "error")) conditionMessage(p))
ok("1.3 su llave en S3 termina en .docx",
   grepl("/adjuntos/aaaaaaaa-1111/bbbbbbbb-2222\\.docx$", .adj_llave("demo", "aaaaaaaa-1111", "bbbbbbbb-2222", "docx")))
ok("1.4 pegado (Ctrl+V) solo acepta imágenes: un docx pegado se rechaza",
   identical(err(adjunto_preparar(docx, "x.docx", "pegado"))$clave, "requisiciones.evidencia.error_tipo"))
mod <- readLines("R/requisiciones_module.R", warn = FALSE, encoding = "UTF-8")
acc <- grep("accept = c(", mod, fixed = TRUE, value = TRUE)
ok("1.5 el cuadro de carga de Requisiciones ofrece .docx (y nunca .doc ni .docm)",
   length(acc) == 1L && grepl('".docx"', acc, fixed = TRUE) && !grepl('".doc"', acc, fixed = TRUE) && !grepl("docm", acc))
ok("1.6 la descarga sale como archivo adjunto (downloadHandler, nunca inline), con la extensión guardada (b$ext) y el MIME de la fila",
   any(grepl("output$descargar <- shiny::downloadHandler(", mod, fixed = TRUE)) &&
     any(grepl('paste0(n, ".", b$ext %||% "bin")', mod, fixed = TRUE)) &&
     any(grepl("mime = fila$mime", readLines("R/requisiciones_persistence.R", warn = FALSE), fixed = TRUE)))

cat("== 2. el nombre no puede contradecir a los bytes ==\n")
e <- err(adjunto_preparar(copia(xlsx, "factura.docx"), "factura.docx", "archivo"))
ok("2.1 un .xlsx renombrado a .docx se rechaza con su propio mensaje",
   identical(e$clave, "requisiciones.evidencia.error_nombre_tipo") && grepl("factura.docx", conditionMessage(e), fixed = TRUE),
   detalle = if (!is.null(e)) conditionMessage(e) else "(aceptado)")
e <- err(adjunto_preparar(copia(docx, "tabla.xlsx"), "tabla.xlsx", "archivo"))
ok("2.2 un .docx renombrado a .xlsx también", identical(e$clave, "requisiciones.evidencia.error_nombre_tipo"))
ok("2.3 sin extensión o con mayúsculas manda lo que dicen los bytes (y .DOCX = .docx)",
   identical(q(adjunto_preparar(docx, "contrato", "archivo"))$ext, "docx") &&
     identical(q(adjunto_preparar(docx, "CONTRATO.DOCX", "archivo"))$ext, "docx"))

cat("== 3. .doc y .docm: «Guárdalo como .docx» ==\n")
e <- err(adjunto_preparar(copia(ole, "propuesta.doc"), "propuesta.doc", "archivo"))
ok("3.1 un .doc (OLE) se rechaza con el mensaje de guardarlo como .docx",
   identical(e$clave, "requisiciones.evidencia.error_doc_viejo") && grepl(".docx", conditionMessage(e), fixed = TRUE),
   detalle = if (!is.null(e)) conditionMessage(e) else "(aceptado)")
ok("3.2 los bytes de un .doc no son ningún tipo aceptado", is.na(adjunto_tipo_por_bytes(leer(ole))))
ok("3.3 un .docm (zip con vbaProject.bin) no es docx", is.na(adjunto_tipo_por_bytes(leer(docm))))
ok("3.4 un .docm se rechaza con el mismo mensaje",
   identical(err(adjunto_preparar(copia(docm, "plantilla.docm"), "plantilla.docm", "archivo"))$clave, "requisiciones.evidencia.error_doc_viejo"))
ok("3.5 un .docm renombrado a .docx se rechaza (macros), aunque no diga .doc",
   !is.null(err(adjunto_preparar(copia(docm, "plantilla.docx"), "plantilla.docx", "archivo"))))
ok("3.5b un docx con vbaData.xml (otra forma de macros) no es docx, en cualquier ruta y mayúsculas",
   is.na(adjunto_tipo_por_bytes(leer(rezip(docx, "word/vbaData.xml", ".docx")))) &&
     is.na(adjunto_tipo_por_bytes(leer(rezip(docx, "otra/VBADATA.XML", ".docx")))))
# A zip that is a workbook AND a Word document at once: neither.
ambos <- local({
  d <- tempfile(); dir.create(d); utils::unzip(docx, exdir = d); utils::unzip(xlsx, exdir = d, overwrite = FALSE)
  out <- tempfile(fileext = ".docx"); zip::zipr(out, list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)); out })
ok("3.6a un zip con xl/workbook.xml y word/document.xml a la vez no es ni xlsx ni docx",
   is.na(adjunto_tipo_por_bytes(leer(ambos))))
# A remote template: word/_rels/settings.xml.rels attaching an external .dotm.
con_rels <- function(rels, parte = "settings.xml.rels") {
  d <- tempfile(); dir.create(d); utils::unzip(docx, exdir = d)
  dir.create(file.path(d, "word", "_rels"), showWarnings = FALSE, recursive = TRUE)
  writeLines(rels, file.path(d, "word", "_rels", parte), useBytes = TRUE)
  out <- tempfile(fileext = ".docx"); zip::zipr(out, list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)); out
}
RT <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships/"
REL <- function(tipo, target, extra = "")
  sprintf('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="%s%s" Target="%s"%s/></Relationships>',
          RT, tipo, target, extra)
EXT <- ' TargetMode="External"'
es_docx <- function(f) identical(adjunto_tipo_por_bytes(leer(f)), "docx")
remota <- con_rels(REL("attachedTemplate", "http://ejemplo.invalido/plantilla.dotm", EXT))
ok("3.6b plantilla remota (attachedTemplate + TargetMode=External): rechazada con el mensaje de tipo",
   !es_docx(remota) &&
     identical(err(adjunto_preparar(copia(remota, "carta.docx"), "carta.docx", "archivo"))$clave, "requisiciones.evidencia.error_tipo"))
ok("3.6c una plantilla local (sin TargetMode=External) no se rechaza", es_docx(con_rels(REL("attachedTemplate", "plantilla.dotx"))))
ok("3.6d bypass 1: un «>» dentro de Target (XML lo permite) no esconde el TargetMode External",
   !es_docx(con_rels(REL("attachedTemplate", "http://ejemplo.invalido/?a&gt;b>c", EXT))))
ok("3.6e bypass 2: TargetMode=\"&#69;xternal\" (referencia de carácter) cuenta como External",
   !es_docx(con_rels(REL("attachedTemplate", "http://ejemplo.invalido/p.dotm", ' TargetMode="&#69;xternal"'))))
ok("3.6f Follina: un oleObject External en document.xml.rels se rechaza",
   !es_docx(con_rels(REL("oleObject", "http://ejemplo.invalido/x.html", EXT), "document.xml.rels")))   # inert target: the real exploit string trips the antivirus
ok("3.6g subDocument External en document.xml.rels y frame External en webSettings.xml.rels se rechazan",
   !es_docx(con_rels(REL("subDocument", "http://ejemplo.invalido/s.docx", EXT), "document.xml.rels")) &&
     !es_docx(con_rels(REL("frame", "http://ejemplo.invalido/f.html", EXT), "webSettings.xml.rels")))
ok("3.6h una liga normal (hyperlink External) se acepta", es_docx(con_rels(REL("hyperlink", "https://ejemplo.invalido/", EXT), "document.xml.rels")))
ok("3.6i un .rels mal formado se rechaza", !es_docx(con_rels("<Relationships><Relationship Id=", "document.xml.rels")))
ok("3.6j el nombre de la parte en otras mayúsculas (OPC) también se revisa",
   !es_docx(con_rels(REL("attachedTemplate", "http://ejemplo.invalido/p.dotm", EXT), "Settings.XML.RELS")))
dic <- lapply(c(es = "www/i18n/es.json", en = "www/i18n/en.json"), jsonlite::fromJSON)
claves <- c("requisiciones.evidencia.error_doc_viejo", "requisiciones.evidencia.error_nombre_tipo")
ok("3.6 los mensajes nuevos están en los dos idiomas y el de tipo ya nombra Word",
   all(vapply(dic, function(d) all(claves %in% names(d)), logical(1))) &&
     grepl("docx", dic$es[["requisiciones.evidencia.error_tipo"]]) && grepl("docx", dic$en[["requisiciones.evidencia.error_tipo"]]))

cat("== 4. Pasivos (documentos T106) con las mismas reglas ==\n")
pd <- tryCatch(q(adjdoc_preparar(copia(docx, "Contrato arrendamiento.docx"), "Contrato arrendamiento.docx", "archivo")), error = function(e) e)
ok("4.1 adjdoc_preparar acepta un .docx real: ext docx, su MIME (ADJDOC_EXT), los mismos bytes",
   !inherits(pd, "error") && identical(pd$clase, "archivo") && identical(pd$ext, "docx") && identical(pd$mime, MIME_DOCX) &&
     identical(pd$bytes, leer(docx)), detalle = if (inherits(pd, "error")) pd$clave %||% conditionMessage(pd))
ok("4.2 y sigue aceptando un .xlsx", identical(q(adjdoc_preparar(copia(xlsx, "t.xlsx"), "t.xlsx", "archivo"))$ext, "xlsx"))
e <- err(adjdoc_preparar(copia(ole, "minuta.doc"), "minuta.doc", "archivo"))
ok("4.3 un .doc (OLE) en Pasivos: «Guárdalo como .docx»",
   identical(e$clave, "comun.adjuntos.error_doc_viejo") && grepl(".docx", conditionMessage(e), fixed = TRUE),
   detalle = if (!is.null(e)) e$clave %||% conditionMessage(e) else "(aceptado)")
ok("4.4 un .docm en Pasivos: el mismo mensaje",
   identical(err(adjdoc_preparar(copia(docm, "m.docm"), "m.docm", "archivo"))$clave, "comun.adjuntos.error_doc_viejo"))
e <- err(adjdoc_preparar(copia(xlsx, "pagare.docx"), "pagare.docx", "archivo"))
ok("4.5 un .xlsx renombrado a .docx en Pasivos se rechaza, y el mensaje nombra el archivo",
   identical(e$clave, "comun.adjuntos.error_nombre_tipo") && grepl("pagare.docx", conditionMessage(e), fixed = TRUE),
   detalle = if (!is.null(e)) paste(e$clave, conditionMessage(e)) else "(aceptado)")
ok("4.5b el mensaje trae {nombre} y {tipo} ya puestos (sin llaves sueltas)",
   !is.null(e) && grepl(".xlsx", conditionMessage(e), fixed = TRUE) && !grepl("{", conditionMessage(e), fixed = TRUE))
ok("4.5c y al revés: un .docx renombrado a .xlsx en Pasivos también se rechaza (cambio para el xlsx, pedido por Luis)",
   identical(err(adjdoc_preparar(copia(docx, "tabla.xlsx"), "tabla.xlsx", "archivo"))$clave, "comun.adjuntos.error_nombre_tipo"))
ok("4.6 una plantilla remota en Pasivos se rechaza con el mensaje de tipo",
   identical(err(adjdoc_preparar(copia(remota, "c.docx"), "c.docx", "archivo"))$clave, "comun.adjuntos.error_tipo"))
follina <- con_rels(REL("oleObject", "http://ejemplo.invalido/x.html", EXT), "document.xml.rels")   # inert target (antivirus)
ok("4.6b un oleObject External (Follina) en Pasivos se rechaza con el mensaje de tipo",
   identical(err(adjdoc_preparar(copia(follina, "f.docx"), "f.docx", "archivo"))$clave, "comun.adjuntos.error_tipo"))
pui <- readLines("R/adjuntos_pasivo_ui.R", warn = FALSE, encoding = "UTF-8")
ok("4.6c Pasivos descarga el documento como archivo adjunto (downloadHandler), con su extensión guardada",
   any(grepl("output$pdoc_descargar <- shiny::downloadHandler(", pui, fixed = TRUE)) &&
     any(grepl('".", b$ext %||% "bin")', pui, fixed = TRUE)))
er <- err(adjunto_preparar(copia(xlsx, "factura.docx"), "factura.docx", "archivo"))
ok("4.6d .req_error: el mensaje de Requisiciones es el de siempre (tr con sus parámetros) y args lleva solo nombre y tipo, nunca bytes",
   identical(conditionMessage(er), tr("requisiciones.evidencia.error_nombre_tipo", nombre = "factura.docx", tipo = "xlsx")) &&
     identical(sort(names(er$args)), c("nombre", "tipo")) && !any(vapply(er$args, is.raw, logical(1))) &&
     identical(conditionMessage(err(adjunto_preparar(copia(ole, "a.doc"), "a.doc", "archivo"))), tr("requisiciones.evidencia.error_doc_viejo")))
ui_p <- grep("accept = c(", readLines("R/adjuntos_pasivo_ui.R", warn = FALSE, encoding = "UTF-8"), fixed = TRUE, value = TRUE)
ok("4.7 el cuadro de carga de Pasivos ofrece .docx (nunca .doc ni .docm) y la llave de un documento acepta docx",
   length(ui_p) == 1L && grepl('".docx"', ui_p, fixed = TRUE) && !grepl('".doc"', ui_p, fixed = TRUE) && !grepl("docm", ui_p) &&
     grepl("\\.docx$", adjdoc_llave("demo", "pasivo", "11111111-aaaa-bbbb-cccc-000000000001", "22222222-aaaa-bbbb-cccc-000000000002", "docx")))
ok("4.8 los mensajes comunes nuevos están en los dos idiomas y el de tipo nombra Word",
   all(vapply(dic, function(d) all(c("comun.adjuntos.error_doc_viejo", "comun.adjuntos.error_nombre_tipo") %in% names(d)), logical(1))) &&
     grepl("docx", dic$es[["comun.adjuntos.error_tipo"]]) && grepl("docx", dic$en[["comun.adjuntos.error_tipo"]]))

cat("== 5. lo de antes no se movió ==\n")
ok("5.1 un .xlsx sigue siendo xlsx (y se acepta con su nombre)",
   identical(adjunto_tipo_por_bytes(leer(xlsx)), "xlsx") && identical(q(adjunto_preparar(copia(xlsx, "a.xlsx"), "a.xlsx"))$ext, "xlsx"))
ok("5.2 un .xlsm renombrado sigue rechazado", is.na(adjunto_tipo_por_bytes(leer(rezip(xlsx, "xl/vbaProject.bin", ".xlsx")))))
z <- tempfile(fileext = ".zip"); d <- tempfile(); dir.create(d); writeLines("hola", file.path(d, "x.txt")); zip::zipr(z, file.path(d, "x.txt"))
ok("5.3 un zip cualquiera sigue rechazado", is.na(adjunto_tipo_por_bytes(leer(z))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
