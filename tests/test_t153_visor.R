# =============================================================================
# tests/test_t153_visor.R  (T153)
# The document viewer (R/visor_documentos.R) and its wiring in Requisiciones
# and Pasivos. Invented data only; no network, no S3 (in-memory fixtures).
#   P  pure pieces: the type, XLSX (cells, cap, sheets), DOCX (text only,
#      cap), damaged and oversized files, the URL's response, the file name
#   M  the module in testServer: PDF -> a session URL with application/pdf;
#      XLSX -> table; DOCX with <script> -> escaped; damaged -> a message, no
#      error; cache (one S3 read per document, the oldest dropped); close
#      releases the object; Descargar calls the caller's download; sheets
#   R  Requisiciones: a saved image / table / PDF opens the viewer; a file
#      waiting to be saved too; another requisition's id does not; a user
#      without access opens nothing
#   D  Pasivos: a document of the list opens (PDF, CSV table); without
#      access nothing; closing the section closes the viewer
#   A  the wiring in the code (source in app.R, cards no longer download)
#   J  Esc closes the viewer and only it (node), if node exists
# Run from project root:  Rscript tests/test_t153_visor.R
# =============================================================================
cat("=== test_t153_visor ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(a, b) if (is.null(a)) b else a
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
html <- function(x) tryCatch(paste(as.character(x$html %||% x), collapse = ""), error = function(e) "")
tomar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE))
    if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% nombres) eval(e, envir = globalenv())
}
for (f in c("R/monedas.R", "R/zona.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/adjuntos_s3.R", "R/visor_documentos.R")) q(sys.source(f, envir = globalenv()))
tomar("R/requisiciones_module.R", ".reqm_pegada")

# ── Files (invented) ─────────────────────────────────────────────────────────
leer <- function(f) readBin(f, "raw", file.info(f)$size)
pdf <- charToRaw("%PDF-1.4\n1 0 obj << >> endobj\ntrailer << >>\n%%EOF\n")
png <- magick::image_write(magick::image_blank(40, 30, "steelblue"), format = "png")
xlsx2 <- tempfile(fileext = ".xlsx")
openxlsx::write.xlsx(list(Uno = data.frame(Concepto = c("Cemento", "Varilla"), Monto = c(1234.5, 98.25),
                                           Fecha = as.Date(c("2026-01-02", "2026-03-04"))),
                          Dos = data.frame(Otra = c("a", "b", "c"))), xlsx2)
xlsx_grande <- tempfile(fileext = ".xlsx")
openxlsx::write.xlsx(as.data.frame(matrix(1:(600 * 35), nrow = 600)), xlsx_grande)
docx <- tempfile(fileext = ".docx")
d <- officer::read_docx()
for (p in c("Cotización <script>alert(1)</script>", "", "", "Segunda <b>línea</b> & más")) d <- officer::body_add_par(d, p)
print(d, target = docx)
B_XLSX <- leer(xlsx2); B_GRANDE <- leer(xlsx_grande); B_DOCX <- leer(docx)
roto <- c(as.raw(c(0x50, 0x4B, 0x03, 0x04)), charToRaw("esto no es un zip de verdad"))

cat("== P. Piezas puras ==\n")
ok("P1 visor_tipo: pdf, imagen, xlsx, docx, tabla y lo demás",
   identical(vapply(list(list(ext = "pdf"), list(ext = "png"), list(ext = "jpg"), list(ext = "xlsx"), list(ext = "docx"),
                         list(clase = "tabla"), list(ext = "xml"), list(ext = NA), list()), visor_tipo, ""),
             c("pdf", "imagen", "imagen", "xlsx", "docx", "tabla", "otro", "otro", "otro")))
x <- visor_xlsx(B_XLSX)
ok("P2 XLSX: las hojas, la primera por omisión, las celdas como texto (número sin notación, fecha ISO)",
   identical(x$hojas, c("Uno", "Dos")) && identical(x$hoja, "Uno") && identical(dim(x$celdas), c(3L, 3L)) &&
     identical(x$celdas[1, ], c("Concepto", "Monto", "Fecha")) && identical(x$celdas[2, ], c("Cemento", "1234.5", "2026-01-02")) &&
     identical(x$numericas, c(FALSE, TRUE, FALSE)) && !x$mas_filas && !x$mas_cols)
x2 <- visor_xlsx(B_XLSX, "Dos")
ok("P3 XLSX: otra hoja por nombre; un nombre que no existe da la primera",
   identical(x2$hoja, "Dos") && identical(x2$celdas[, 1], c("Otra", "a", "b", "c")) && identical(visor_xlsx(B_XLSX, "Nada")$hoja, "Uno"))
g <- visor_xlsx(B_GRANDE)
ok("P2b una celda con hora: la del archivo tal cual, sin convertir a ninguna zona; medianoche = solo el día",
   identical(.visor_celda(as.POSIXct("2026-03-05 14:07:59", tz = "UTC")), "2026-03-05 14:07") &&
     identical(.visor_celda(as.POSIXct("2026-03-05", tz = "UTC")), "2026-03-05") && identical(.visor_celda(as.POSIXct("2026-03-05 00:30:00", tz = "UTC")), "2026-03-05 00:30") &&
     identical(withr::with_envvar(c(TZ = "America/Mexico_City"), .visor_celda(as.POSIXct("2026-03-05 23:30:00", tz = "UTC"))), "2026-03-05 23:30"))
ok("P4 XLSX: tope de 500 filas x 30 columnas, y lo dice", identical(dim(g$celdas), c(500L, 30L)) && g$mas_filas && g$mas_cols)
t <- visor_docx(B_DOCX)
ok("P5 DOCX: solo el texto de los párrafos, tal cual (el <script> es texto), vacíos juntos en uno",
   identical(t$parrafos, c("Cotización <script>alert(1)</script>", "", "Segunda <b>línea</b> & más")) && !t$recortado,
   paste(t$parrafos, collapse = " | "))
err <- function(expr) tryCatch({ expr; "sin error" }, visor_error = function(e) conditionMessage(e), error = function(e) paste("otro:", conditionMessage(e)))
ok("P6 dañados: un zip roto, bytes que no son zip y un docx sin word/document.xml -> 'error_leer', nunca otro error",
   identical(err(visor_xlsx(roto)), "comun.visor.error_leer") && identical(err(visor_docx(roto)), "comun.visor.error_leer") &&
     identical(err(visor_xlsx(charToRaw("hola"))), "comun.visor.error_leer") && identical(err(visor_docx(B_XLSX)), "comun.visor.error_leer") &&
     identical(err(visor_xlsx(B_DOCX)), "comun.visor.error_leer") && identical(err(visor_xlsx(NULL)), "comun.visor.error_leer"))
local({
  viejo <- VISOR_MAX_PARTE; assign("VISOR_MAX_PARTE", 100, envir = globalenv()); on.exit(assign("VISOR_MAX_PARTE", viejo, envir = globalenv()))
  ok("P7 una parte que descomprime a más del tope no se lee (bomba zip): 'muy_grande'",
     identical(err(visor_xlsx(B_GRANDE)), "comun.visor.muy_grande") && identical(err(visor_docx(B_DOCX)), "comun.visor.muy_grande"))
})
local({
  viejo <- VISOR_MAX_PARRAFOS; assign("VISOR_MAX_PARRAFOS", 2L, envir = globalenv()); on.exit(assign("VISOR_MAX_PARRAFOS", viejo, envir = globalenv()))
  t2 <- visor_docx(B_DOCX)
  ok("P8 DOCX con más párrafos que el tope: los primeros y 'recortado'", length(t2$parrafos) == 2L && t2$recortado)
})
r <- .visor_respuesta(list(bytes = pdf, mime = "application/pdf", archivo = "cotizacion.pdf"), NULL)
ok("P9 la URL sirve los bytes inline como application/pdf, sin adivinar el tipo y sin caché",
   identical(r$status, 200L) && identical(r$content_type, "application/pdf") && identical(r$content, pdf) &&
     identical(r$headers[["Content-Disposition"]], 'inline; filename="cotizacion.pdf"') &&
     identical(r$headers[["X-Content-Type-Options"]], "nosniff") && grepl("no-store", r$headers[["Cache-Control"]]))
ok("P10 sin objeto (cerrado): 404", identical(.visor_respuesta(NULL, NULL)$status, 404L) &&
     identical(.visor_respuesta(list(bytes = pdf, mime = NULL), NULL)$status, 404L))
ok("P11 el tipo que sirve sale de los bytes: un PDF falso o un .exe no se sirven",
   identical(.visor_mime(pdf, "pdf"), "application/pdf") && is.null(.visor_mime(c(charToRaw("MZ"), as.raw(c(0x90, 0x00)), charToRaw(" no pdf")), "pdf")) &&
     identical(.visor_mime(png, "imagen"), "image/png") && is.null(.visor_mime(pdf, "imagen")))
a <- .visor_archivo(list(nombre = 'Cotización "final"/..\\ñ.v2.pdf', ext = "pdf"))
ok("P12 el nombre del encabezado: solo ASCII, sin comillas ni rutas", grepl("^[A-Za-z0-9._-]+\\.pdf$", a) && !grepl("\"|/|\\\\", a), a)

cat("== M. El módulo ==\n")
registros <- list()
registrar <- function(nombre, datos, filtro) {
  registros[[length(registros) + 1L]] <<- list(nombre = nombre, datos = datos, filtro = filtro)
  if (is.null(datos)) NULL else paste0("session/tok/dataobj/", nombre, "?nonce=", length(registros))
}
bajadas <- list()
traidos <- character()
traer <- function(clave, doc) function() { traidos <<- c(traidos, clave); doc }
q(shiny::testServer(visor_documento_server, args = list(registrar = registrar, descargar = function(b) bajadas[[length(bajadas) + 1L]] <<- b), {
  v <- session$returned
  session$flushReact()
  v$abrir("p1", traer("p1", list(bytes = pdf, ext = "pdf", nombre = "Cotización.pdf", mime = "application/pdf")))
  session$flushReact()
  ult <- registros[[length(registros)]]
  h <- html(output$panel)
  ok("M1 PDF: se registra un objeto de la sesión con application/pdf y sus bytes; el iframe lo abre con #view=FitH",
     identical(ult$datos$mime, "application/pdf") && identical(ult$datos$bytes, pdf) && identical(ult$filtro, .visor_respuesta) &&
       grepl("<iframe", h, fixed = TRUE) && grepl("dataobj/", h, fixed = TRUE) && grepl("#view=FitH", h, fixed = TRUE), h)
  ok("M2 con Descargar y Volver (Esc lo cierra)", grepl("Descargar", h, fixed = TRUE) && grepl("hdvis-cerrar", h, fixed = TRUE) &&
       grepl("Escape", h, fixed = TRUE))
  session$setInputs(descargar = 1)
  ok("M3 Descargar llama a la descarga del módulo con los bytes ya leídos", length(bajadas) == 1L && identical(bajadas[[1]]$bytes, pdf))
  n_obj <- length(registros)
  v$abrir("p1", traer("p1", list(bytes = raw(1), ext = "pdf")))
  ok("M4 el mismo documento otra vez sale de la caché de la sesión (una sola lectura)", sum(traidos == "p1") == 1L)
  for (k in c("k2", "k3", "k4", "k5")) v$abrir(k, traer(k, list(bytes = pdf, ext = "pdf", nombre = k)))
  v$abrir("p1", traer("p1", list(bytes = pdf, ext = "pdf", nombre = "Cotización.pdf")))
  ok("M5 la caché guarda los últimos 4: el quinto saca al más viejo (p1 se vuelve a leer)", sum(traidos == "p1") == 2L)
  v$cerrar(); session$flushReact()
  ult <- registros[[length(registros)]]
  ok("M6 cerrar suelta el objeto de la sesión (la URL ya no sirve) y quita el panel",
     is.null(ult$datos) && is.null(v$actual()) && !nzchar(html(output$panel)))

  v$abrir("x1", traer("x1", list(bytes = B_XLSX, ext = "xlsx", nombre = "Cotización.xlsx")))
  session$flushReact()
  a <- v$actual()
  h <- html(output$panel)
  ok("M7 XLSX: la tabla del visor (hd_table) con la primera hoja y el selector de hojas",
     identical(a$tipo, "xlsx") && identical(a$hoja, "Uno") && grepl("tabla-hdt", h, fixed = TRUE) &&
       grepl("<select", h, fixed = TRUE) && grepl(">Dos<", h, fixed = TRUE), h)
  ok("M8 abrir algo que no es PDF suelta el objeto anterior", is.null(registros[[length(registros)]]$datos))
  session$setInputs(hoja = "Dos")
  ok("M9 cambiar de hoja lee esa hoja (sin volver a S3)", identical(v$actual()$hoja, "Dos") &&
       identical(v$actual()$celdas[, 1], c("Otra", "a", "b", "c")) && sum(traidos == "x1") == 1L)
  v$abrir("g1", traer("g1", list(bytes = B_GRANDE, ext = "xlsx", nombre = "grande.xlsx")))
  session$flushReact()
  ok("M10 XLSX grande: 500 x 30 y el aviso", identical(dim(v$actual()$celdas), c(500L, 30L)) && isTRUE(v$actual()$mas_filas))

  v$abrir("d1", traer("d1", list(bytes = B_DOCX, ext = "docx", nombre = "Carta.docx")))
  session$flushReact()
  h <- html(output$panel)
  ok("M11 DOCX con <script> y <b> en el texto: sale escapado, nunca como HTML",
     grepl("Cotización &lt;script&gt;alert(1)&lt;/script&gt;", h, fixed = TRUE) && !grepl("<script>alert", h, fixed = TRUE) &&
       grepl("&lt;b&gt;línea&lt;/b&gt; &amp; más", h, fixed = TRUE) && !grepl("<b>línea", h, fixed = TRUE), h)

  n <- length(registros)
  v$abrir("r1", traer("r1", list(bytes = charToRaw("esto no es un pdf"), ext = "pdf", nombre = "roto.pdf")))
  session$flushReact()
  h <- html(output$panel)
  ok("M12 un PDF dañado: mensaje en el visor, ningún objeto servido, sin error",
     identical(v$actual()$error, "comun.visor.error_leer") && grepl(tr("comun.visor.error_leer"), h, fixed = TRUE) &&
       all(vapply(registros[-seq_len(n)], function(r) is.null(r$datos), logical(1))))
  v$abrir("r2", traer("r2", list(bytes = roto, ext = "xlsx", nombre = "roto.xlsx")))
  session$flushReact()
  ok("M13 un XLSX dañado: mensaje y Descargar sigue ahí", identical(v$actual()$error, "comun.visor.error_leer") &&
       grepl("Descargar", html(output$panel), fixed = TRUE))
  res <- v$abrir("e1", function() stop("S3 caído"))
  ok("M14 si no se puede leer el archivo: FALSE, el visor no cambia y no hay error", isFALSE(res) && identical(v$actual()$nombre, "roto.xlsx"))

  v$abrir(NULL, function() list(clase = "tabla", celdas = matrix(c("A", "1", "B", "2"), 2), encabezado = TRUE, nombre = "Pegada"),
          descargable = FALSE)
  session$flushReact()
  h <- html(output$panel)
  ok("M15 una tabla pegada: sin Descargar (no hay archivo), con su título", identical(v$actual()$tipo, "tabla") &&
       !grepl("Descargar", h, fixed = TRUE) && grepl("Pegada", h, fixed = TRUE))
  nb <- length(bajadas); session$setInputs(descargar = 2)
  ok("M16 ... y Descargar no hace nada aunque llegue el clic", length(bajadas) == nb)
  v$abrir(NULL, function() list(bytes = png, ext = "png", nombre = "foto.png"))
  session$flushReact()
  ok("M17 una imagen: <img> con la URL de la sesión, image/png", grepl("<img", html(output$panel), fixed = TRUE) &&
       identical(registros[[length(registros)]]$datos$mime, "image/png"))
  v$abrir(NULL, function() list(bytes = charToRaw("<cfdi/>"), ext = "xml", nombre = "factura.xml"))
  session$flushReact()
  ok("M18 lo que no tiene vista (un XML): tipo, nombre y Descargar", grepl(tr("comun.visor.sin_vista"), html(output$panel), fixed = TRUE) &&
       grepl("Descargar", html(output$panel), fixed = TRUE))
}))

cat("== R. Requisiciones ==\n")
cargar_app <- function(nivel = "compras", usuario = "dani") {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "", REQ_OVERRIDES = "")
  q(source("tests/helpers/requisiciones_fixture_app.R")$value)
}
ids_de <- function(titulos) { r <- .req_mem[["fixture/requisiciones.rds"]]; r$id[match(titulos, r$titulo)] }
accion <- function(session, tabla, accion, ids, n = stats::runif(1))
  do.call(session$setInputs, stats::setNames(list(list(accion = accion, ids = as.list(ids), nonce = n)),
                                             paste0("req-", tabla, "-accion")))
subida <- function(bytes, nombre) { f <- tempfile(fileext = sub(".*([.][a-z]+)$", "\\1", nombre)); writeBin(bytes, f)
  data.frame(name = nombre, size = length(bytes), type = "", datapath = f, stringsAsFactors = FALSE) }
app <- cargar_app()
q(testServer(app, {
  session$flushReact()
  id1 <- ids_de("Cemento y varilla para la cimentación de la nave 2")
  accion(session, "t", "detalle", id1); session$flushReact()
  ev <- requisicion_evidencia("fixture", id1)
  img <- ev$id[ev$es_imagen %in% TRUE][1]; tab <- ev$id[ev$tipo %in% "tabla"][1]
  session$setInputs(`req-ver_imagen` = img); session$flushReact()
  ok("R1 una imagen guardada abre el visor (<img>)", grepl("hdvis-img", html(output$`req-vis-panel`), fixed = TRUE))
  session$setInputs(`req-ver_tabla` = tab); session$flushReact()
  h <- html(output$`req-vis-panel`)
  ok("R2 una tabla pegada guardada abre el visor con su título", grepl("Cotización Cemex", h, fixed = TRUE) &&
       grepl(tr("comun.visor.tipo_tabla"), h, fixed = TRUE))
  session$setInputs(`req-archivo` = subida(pdf, "cotizacion.pdf")); session$flushReact()
  ev2 <- requisicion_evidencia("fixture", id1); pid <- ev2$id[ev2$ext %in% "pdf"][1]
  session$setInputs(`req-ver_doc` = pid); session$flushReact()
  ok("R3 un PDF guardado abre el visor (iframe) en vez de descargarse", !is.na(pid) &&
       grepl("<iframe", html(output$`req-vis-panel`), fixed = TRUE))
  html_lista <- html(output$`req-ev_lista`)
  ok("R4 la tarjeta del documento manda ver_doc (ya no descargar_id)", grepl("req-ver_doc", html_lista, fixed = TRUE) &&
       !grepl("descargar_id", html_lista, fixed = TRUE))
  id2 <- ids_de("Luz bodega 3")
  accion(session, "t", "detalle", id2); session$flushReact()
  ok("R5 abrir otra requisición cierra el visor", !nzchar(html(output$`req-vis-panel`)))
  session$setInputs(`req-ver_doc` = pid); session$flushReact()
  ok("R6 la evidencia de OTRA requisición no se abre desde ésta", !nzchar(html(output$`req-vis-panel`)))
  session$setInputs(`req-nueva` = 1); session$flushReact()
  session$setInputs(`req-archivo` = subida(B_XLSX, "Presupuesto.xlsx")); session$flushReact()
  ok("R7 en «Nueva requisición» el archivo en espera tiene su botón de ver", grepl("req-staged_ver", html(output$`req-ev_lista`), fixed = TRUE))
  session$setInputs(`req-staged_ver` = "a1"); session$flushReact()
  h <- html(output$`req-vis-panel`)
  ok("R8 ... y abre el visor desde los bytes en memoria (XLSX con su tabla)", grepl("Presupuesto.xlsx", h, fixed = TRUE) &&
       grepl("<select", h, fixed = TRUE))
  session$setInputs(`req-staged_quitar` = "a1"); session$flushReact()
  ok("R9 quitar un archivo en espera cierra el visor", !nzchar(html(output$`req-vis-panel`)))
}))
app <- cargar_app(nivel = "analysis", usuario = "ana")
q(testServer(app, {
  session$flushReact()
  ev <- requisicion_evidencia("fixture", ids_de("Cemento y varilla para la cimentación de la nave 2"))
  session$setInputs(`req-ver_imagen` = ev$id[1]); session$flushReact()
  ok("R10 un nivel sin acceso a Requisiciones no abre nada", !nzchar(html(output$`req-vis-panel`)))
}))

cat("== D. Pasivos ==\n")
source("tests/helpers/s3_memoria.R")
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
for (f in c("R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/adjuntos_documentos.R", "R/adjuntos_cfdi.R",
            "R/visor_documentos.R", "R/adjuntos_pasivo_ui.R")) q(sys.source(f, envir = globalenv()))
s3_memoria_reinstalar()
CID <- "demo"; P1 <- "11111111-aaaa-bbbb-cccc-000000000001"
existe_prueba <- function(client_id, id) id %in% P1
ADJ_ENTIDADES$pasivo$existe <- "existe_prueba"
ve_psv  <- function(t) isTRUE(nivel_reactivo_permitido(t, "pasivos_liabilities_db"))
NIVEL   <- Filter(function(t) ve_psv(t) && isTRUE(permisos_resueltos(t, NULL)[["can_manage_pasivos"]]), niveles_cliente())[1]
SIN_PSV <- Filter(function(t) !ve_psv(t), niveles_cliente())[1]
usuario_rv <- reactiveVal(list(tier = NIVEL, permisos = permisos_resueltos(NIVEL, NULL), user = "operador.ficticio"))
shared <- list(usuario = function() usuario_rv(), effective_client_id = function() CID,
               current_user = function() "operador.ficticio", home_client_id = function() CID)
srv <- function(input, output, session) {
  session$userData$r <- setup_adjuntos_pasivo(input, output, session, shared, entidad_id = shiny::reactive(P1))
}
q(shiny::testServer(srv, {
  session$setInputs(pdoc_abierto = TRUE); session$flushReact()
  session$setInputs(pdoc_archivo = subida(pdf, "contrato.pdf")); session$flushReact()
  session$setInputs(pdoc_archivo = subida(charToRaw("Concepto,Monto\nRenta,1000\n"), "pagos.csv")); session$flushReact()
  session$setInputs(pdoc_pegado_titulo = "Pagos", pdoc_pegado_agregar = 1); session$flushReact()
  d <- session$userData$r$docs()
  ok("D0 la lista tiene el PDF y la tabla", nrow(d) == 2L)
  lista <- html(output$pdoc_lista)
  ok("D1 la tarjeta manda pdoc_ver (ya no pdoc_descargar_id)", grepl("pdoc_ver", lista, fixed = TRUE) && !grepl("pdoc_descargar_id", lista, fixed = TRUE))
  session$setInputs(pdoc_ver = d$id[d$ext %in% "pdf"][1]); session$flushReact()
  ok("D2 el PDF abre el visor (iframe)", grepl("<iframe", html(output$`pdoc_visor-panel`), fixed = TRUE))
  session$setInputs(pdoc_ver = d$id[d$clase %in% "tabla"][1]); session$flushReact()
  h <- html(output$`pdoc_visor-panel`)
  ok("D3 la tabla (CSV) abre el visor con su título y Descargar (su CSV, como antes)", grepl("Pagos", h, fixed = TRUE) &&
       grepl("Descargar", h, fixed = TRUE))
  session$setInputs(pdoc_ver = "no-es-de-esta-lista-0000"); session$flushReact()
  ok("D4 un id que no está en la lista no cambia nada", grepl("Pagos", html(output$`pdoc_visor-panel`), fixed = TRUE))
  session$setInputs(pdoc_abierto = FALSE); session$flushReact()
  ok("D5 cerrar la sección cierra el visor", !nzchar(html(output$`pdoc_visor-panel`)))
  session$setInputs(pdoc_abierto = TRUE); session$flushReact()
  usuario_rv(list(tier = SIN_PSV, permisos = permisos_resueltos(SIN_PSV, NULL), user = "x")); session$flushReact()
  session$setInputs(pdoc_ver = d$id[1]); session$flushReact()
  ok("D6 sin acceso a Pasivos no se abre", !nzchar(html(output$`pdoc_visor-panel`)))
}))

cat("== A. El código ==\n")
app_r <- readLines("app.R", warn = FALSE)
i_vis <- which(startsWith(app_r, 'source("R/visor_documentos.R")')); i_req <- which(app_r == 'source("R/requisiciones_module.R")')
ok("A1 app.R carga R/visor_documentos.R una vez, antes de Requisiciones", length(i_vis) == 1L && length(i_req) == 1L && i_vis < i_req)
mod <- paste(readLines("R/requisiciones_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
pui <- paste(readLines("R/adjuntos_pasivo_ui.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("A2 ninguna tarjeta descarga directo: descargar_id y pdoc_descargar_id ya no existen",
   !grepl("descargar_id", mod, fixed = TRUE) && !grepl("pdoc_descargar_id", pui, fixed = TRUE))
ok("A3 el iframe nunca lleva HTML del archivo: el visor no usa HTML() con datos del documento",
   !any(grepl("HTML\\((a|doc|x|t)\\$", readLines("R/visor_documentos.R", warn = FALSE))))

cat("== J. Esc (node) ==\n")
node <- Sys.which("node")
if (nzchar(node)) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "const vm = require('vm');",
    "let handlers = [], clics = 0, visible = true, prev = 0, stop = 0;",
    "const cerrar = { click: () => clics++ };",
    "const panel = { get offsetParent() { return visible ? {} : null; }, querySelector: (s) => s === '.hdvis-cerrar' ? cerrar : null };",
    "const document = { addEventListener: (t, f, cap) => handlers.push({ t, f, cap }), querySelectorAll: (s) => s === '.hdvis' ? [panel] : [] };",
    "const sb = { window: {}, document };",
    "const src = require('fs').readFileSync(process.argv[2], 'utf8');",
    "vm.runInNewContext(src, sb); vm.runInNewContext(src, sb);",
    "const ev = (key) => ({ key, preventDefault: () => prev++, stopPropagation: () => stop++ });",
    "const r = { n: handlers.length, cap: handlers[0] && handlers[0].cap === true };",
    "handlers[0].f(ev('Escape')); r.clic1 = clics; r.stop1 = stop;",
    "handlers[0].f(ev('a')); r.clic2 = clics;",
    "visible = false; handlers[0].f(ev('Escape')); r.clic3 = clics; r.stop3 = stop;",
    "console.log(JSON.stringify(r));"), js)
  js_esc <- tempfile(fileext = ".js"); writeLines(as.character(.visor_js_esc), js_esc, useBytes = TRUE)
  out <- tryCatch(system2(node, c(js, js_esc), stdout = TRUE, stderr = TRUE), error = function(e) "")
  r <- tryCatch(jsonlite::fromJSON(paste(out, collapse = "")), error = function(e) NULL)
  ok("J1 node: cargado dos veces, un solo listener, en captura", identical(r$n, 1L) && isTRUE(r$cap), paste(out, collapse = " "))
  ok("J2 node: Esc con el visor a la vista lo cierra y no deja pasar la tecla (el modal se queda)", identical(r$clic1, 1L) && identical(r$stop1, 1L))
  ok("J3 node: otra tecla, o Esc sin visor a la vista: nada", identical(r$clic2, 1L) && identical(r$clic3, 1L) && identical(r$stop3, 1L))
} else cat(" SKIP: J (no node in PATH)\n")

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
