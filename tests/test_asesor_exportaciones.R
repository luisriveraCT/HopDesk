# =============================================================================
# tests/test_asesor_exportaciones.R -- signed requests to export a client's
# advisor log (R/asesor_exportaciones.R; E2_asesor_exportacion_paso0.md §2;
# export paso 1, part 2). In-memory S3, synthetic data.
#   1  the rules: the folio of the year, the PDF by its bytes (not empty, at
#      most 5 MB), what is asked for (12 months back at most), the PDF's key
#   2  registering: the PDF under hd-admin with its SHA-256, the row with the
#      person copied, class S events with home hd-admin, the notice to the
#      registered address only (never queued) and the moment it left
#   3  what is refused writes nothing: a person no longer authorized, a file
#      that is not a PDF, a failed read of the register
#   4  folios never collide: a key already taken moves to the next one, and
#      a row that failed to be written leaves its folio taken
#   5  a notice that did not leave: the request is kept without the moment,
#      and it can be sent again (once)
#   6  the screen; 7 the permission (the top tier only at the start) and
#      the tab. The PDF's key never reaches a log, a message or the
#      browser (2.7-2.9, 4.5); two sessions at once get two folios (4.4)
# Run from project root:  Rscript tests/test_asesor_exportaciones.R
# =============================================================================
cat("=== test_asesor_exportaciones ===\n\n")
source("tests/helpers/asesor_base.R")
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
CID <- "networks"
KEY <- .s3_key(.asesor_export_llave(), client_id = .HD_ADMIN_CID)
KEY_AUT <- .s3_key(.asesor_autorizados_llave(), client_id = CID)
T0 <- as.POSIXct("2026-12-20 10:00:00", tz = "UTC")
HOY <- as.Date("2026-12-20")

CORREOS <- list()
assign("send_email", function(to, subject, html, queue_on_fail = TRUE) {
  CORREOS[[length(CORREOS) + 1L]] <<- list(to = to, asunto = subject, html = html, cola = queue_on_fail); TRUE }, envir = globalenv())
assign("read_client_registry", function() data.frame(client_id = CID, display_name = "Networks SA", stringsAsFactors = FALSE),
       envir = globalenv())
EVENTOS <- list()
.w_orig <- .s3_write
assign(".s3_write", function(...) { a <- list(...); EVENTOS[[length(EVENTOS) + 1L]] <<- a$evento; .w_orig(...) }, envir = globalenv())
LOGS <- list()
assign("log_action", function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }, envir = globalenv())
reiniciar <- function() { s3_memoria_reset(); CORREOS <<- list(); EVENTOS <<- list(); LOGS <<- list() }
con_llave <- function(x) grepl("asesor_exportaciones/", paste(capture.output(str(x, nchar.max = 10000, list.len = 10000)), collapse = "\n"), fixed = TRUE)
tabla <- function() get0(KEY, envir = .mem, inherits = FALSE)
objeto <- function(k) tryCatch(aws.s3::get_object(object = k, bucket = .s3_bucket()), error = function(e) NULL)
sha_de <- function(b) unclass(as.character(openssl::sha256(b)))
PDF <- c(charToRaw("%PDF-1.7\n% sintetico\n"), as.raw(sample(0:255, 2000, replace = TRUE)), charToRaw("\n%%EOF\n"))
designar <- function(nombre = "Laura <b>Gómez</b>", correo = "laura@cliente.test") {
  f <- asesor_autorizado_fila(nombre, "Directora de Finanzas", correo, "+52 55 1234 5678", "ana", ahora = T0)$fila
  q(modificar_asesor_autorizado_agregar(CID, f, avisar = function(...) TRUE))
  f$id
}
PEDIDO <- asesor_export_pedido("ambas", "2026-06-01", "2026-11-30", hoy = HOY)$pedido
subir <- function(aut, bytes = PDF, pedido = PEDIDO, ...) asesor_export_subir(CID, aut, pedido, bytes, "mouse", ahora = T0, ...)
codigo <- function(expr) tryCatch({ q(expr); "sin_error" }, asesor_export_error = function(e) e$codigo,
                                  error = function(e) paste("otro:", conditionMessage(e)))

cat("== 1. Las reglas ==\n")
ok("1.1 el folio del anio: el primero, y uno mas que el mayor de ese anio (otro anio no cuenta)",
   identical(asesor_export_folio_siguiente(.schema_asesor_exportaciones(), T0), "EXP-2026-0001") &&
   identical(asesor_export_folio_siguiente(data.frame(folio = c("EXP-2026-0007", "EXP-2025-0040", "EXP-2026-0002")), T0), "EXP-2026-0008") &&
   identical(asesor_export_folio_siguiente(data.frame(folio = "EXP-2026-0007"), as.POSIXct("2027-01-01 00:30:00", tz = "UTC")), "EXP-2027-0001"))
ok("1.2 el PDF por sus bytes: vacio, de mas de 5 MB o renombrado no pasa; uno real da su SHA-256",
   identical(asesor_export_pdf_revisar(raw())$error, "pdf_vacio") &&
   identical(asesor_export_pdf_revisar(c(charToRaw("%PDF-"), raw(5 * 1024^2)))$error, "pdf_grande") &&
   identical(asesor_export_pdf_revisar(c(charToRaw("MZ"), as.raw(1:50)))$error, "pdf_no_es") &&
   is.null(asesor_export_pdf_revisar(PDF)$error) && identical(asesor_export_pdf_revisar(PDF)$sha256, sha_de(PDF)))
err <- function(...) asesor_export_pedido(..., hoy = HOY)$error
ok("1.3 lo que se pide: que, periodo de hasta 12 meses que termina hoy o antes, usuarios",
   identical(err("todo", "2026-06-01", "2026-11-30"), "que") &&
   identical(err("notas", "2026-11-30", "2026-06-01"), "periodo") &&
   identical(err("notas", "2026-06-01", "2026-12-21"), "periodo") &&
   identical(err("notas", "2025-12-19", "2026-06-01"), "periodo") &&
   is.null(err("notas", "2025-12-20", "2026-12-20")) &&
   identical(err("notas", "2026-06-01", "2026-11-30", usuarios = character()), "usuarios") &&
   identical(err("notas", "2026-06-01", "2026-11-30", usuarios = c("ana", "a b")), "usuarios") &&
   identical(err("notas", "2026-06-01", "2026-11-30", usuarios = c("*", "ana")), "usuarios"))
ok("1.4 todos los usuarios se guarda como *, y algunos ordenados y sin repetir",
   identical(PEDIDO$usuarios, "*") &&
   identical(asesor_export_pedido("notas", "2026-06-01", "2026-11-30", c("caro", "ana", "caro"), hoy = HOY)$pedido$usuarios, "ana,caro"))
ok("1.5 la llave del PDF: bajo hd-admin, por cliente y folio; ni hd-admin ni un id raro",
   identical(asesor_export_pdf_llave("Networks", "EXP-2026-0001"), "hd-admin/asesor_exportaciones/networks/EXP-2026-0001/solicitud.pdf") &&
   identical(codigo(asesor_export_pdf_llave(.HD_ADMIN_CID, "EXP-2026-0001")), "cliente") &&
   identical(codigo(asesor_export_pdf_llave("../otro", "EXP-2026-0001")), "cliente") &&
   identical(codigo(asesor_export_pdf_llave("networks", "EXP-26-1")), "folio"))

cat("\n== 2. Registrar ==\n")
reiniciar(); aut <- designar(); CORREOS <- list(); EVENTOS <- list()
r <- q(subir(aut))
t <- tabla()
ok("2.1 el folio y el PDF, igual byte por byte, bajo hd-admin",
   identical(r$folio, "EXP-2026-0001") && isTRUE(r$avisada) &&
   identical(objeto(asesor_export_pdf_llave(CID, "EXP-2026-0001")), PDF))
ok("2.2 la fila: la persona copiada, lo que se pide, la huella, quien y cuando, «recibida»",
   nrow(t) == 1L && t$folio == "EXP-2026-0001" && t$id == t$folio && t$client_id == CID && t$autorizado_id == aut &&
   t$autorizado_correo == "laura@cliente.test" && t$que == "ambas" && t$desde == as.Date("2026-06-01") &&
   t$hasta == as.Date("2026-11-30") && t$usuarios == "*" && t$solicitud_sha256 == sha_de(PDF) &&
   t$subida_por == "mouse" && t$subida_en == T0 && t$estado == "recibida")
ok("2.3 el aviso: solo al correo registrado, sin cola, con el folio y el nombre escapado",
   length(CORREOS) == 1L && CORREOS[[1]]$to == "laura@cliente.test" && identical(CORREOS[[1]]$cola, FALSE) &&
   grepl("EXP-2026-0001", CORREOS[[1]]$asunto, fixed = TRUE) && grepl("EXP-2026-0001", CORREOS[[1]]$html, fixed = TRUE) &&
   !grepl("<b>G", CORREOS[[1]]$html, fixed = TRUE) && grepl("&lt;b&gt;", CORREOS[[1]]$html, fixed = TRUE))
ok("2.4 cuando salio el aviso queda en la fila", identical(as.numeric(t$avisada_en), as.numeric(T0)))
acc <- vapply(EVENTOS, function(e) e$accion %||% "", character(1))
casas <- vapply(EVENTOS, function(e) e$home %||% "", character(1))
ok("2.5 dos eventos, clase S, con casa hd-admin: subir y avisar",
   identical(acc, c("asesor_export_subir", "asesor_export_avisar")) && all(casas == .T87_CASA_STAFF) &&
   all(vapply(acc, function(a) identical(t87_clase_accion(a), "S"), logical(1))))
q(subir(aut))
ok("2.6 la siguiente es EXP-2026-0002", identical(tabla()$folio, c("EXP-2026-0001", "EXP-2026-0002")))
ok("2.7 la llave del PDF esta en la fila, pero en ningun registro (el detalle T72 dice «cambio»)",
   all(startsWith(tabla()$solicitud_llave, "hd-admin/asesor_exportaciones/networks/")) && length(LOGS) >= 2L && !con_llave(LOGS) &&
   any(grepl("solicitud_llave", vapply(LOGS, function(l) paste(capture.output(str(l, nchar.max = 10000)), collapse = ""), ""), fixed = TRUE)))
ok("2.8 lo que viaja al navegador no trae la llave ni la huella",
   !any(c("solicitud_llave", "solicitud_sha256") %in% names(asesor_exportaciones_filas(tabla(), c("Networks SA" = CID)))) &&
   !con_llave(asesor_exportaciones_filas(tabla(), c("Networks SA" = CID))))
ok("2.9 los mensajes que citan un error de S3 cambian la llave por [pdf]",
   identical(.aex_sin_llave("fallo hd-admin/asesor_exportaciones/networks/EXP-2026-0001/solicitud.pdf (HTTP 500)"), "fallo [pdf] (HTTP 500)"))

cat("\n== 3. Lo que se rechaza no escribe nada ==\n")
reiniciar(); aut <- designar()
q(modificar_asesor_autorizado_revocar(CID, aut, "ana"))
n_obj <- length(ls(.mem))
ok("3.1 una persona revocada: «no_vigente», sin PDF, sin fila, sin correo",
   identical(codigo(subir(aut)), "no_vigente") && is.null(tabla()) && length(ls(.mem)) == n_obj && !length(CORREOS))
aut2 <- designar(correo = "pedro@cliente.test")
ok("3.2 un archivo que no es PDF: «pdf_no_es», nada escrito",
   identical(codigo(subir(aut2, bytes = charToRaw("hola, no soy un pdf"))), "pdf_no_es") && is.null(tabla()))
ok("3.3 sin lo que se pide: «que», nada escrito", identical(codigo(subir(aut2, pedido = NULL)), "que") && is.null(tabla()))
assign(".mem_falla", KEY_AUT, envir = globalenv())
ok("3.4 la lectura del registro falla: error, nada escrito ni enviado",
   startsWith(codigo(subir(aut2)), "otro:") && is.null(tabla()) && !length(CORREOS))
assign(".mem_falla", character(), envir = globalenv())
ok("3.5 sin quien la sube: «sin_autor»", identical(codigo(asesor_export_subir(CID, aut2, PEDIDO, PDF, "", ahora = T0)), "sin_autor"))

cat("\n== 4. Los folios no chocan ==\n")
reiniciar(); aut <- designar()
q(aws.s3::put_object(what = charToRaw("%PDF-ajeno"), object = asesor_export_pdf_llave(CID, "EXP-2026-0001"), bucket = .s3_bucket()))
r <- tryCatch(q(subir(aut)), error = function(e) list(folio = conditionMessage(e)))
ok("4.1 la llave del 0001 ya estaba ocupada: toma el 0002 y no toca el PDF que habia",
   identical(r$folio, "EXP-2026-0002") && identical(objeto(asesor_export_pdf_llave(CID, "EXP-2026-0001")), charToRaw("%PDF-ajeno")) &&
   identical(objeto(asesor_export_pdf_llave(CID, "EXP-2026-0002")), PDF))
.mhd_orig <- modificar_hd_admin   # only the row's write fails (the read before the PDF works)
assign("modificar_hd_admin", function(key, ...) if (identical(key, .asesor_export_llave())) stop("escritura simulada") else .mhd_orig(key, ...),
       envir = globalenv())
fallo <- codigo(subir(aut))
assign("modificar_hd_admin", .mhd_orig, envir = globalenv())
ok("4.2 la fila no se pudo escribir: error, ningun correo, la tabla sigue con una", startsWith(fallo, "otro:") &&
   nrow(tabla()) == 1L && length(CORREOS) == 1L)
r <- tryCatch(q(subir(aut)), error = function(e) list(folio = conditionMessage(e)))
ok("4.3 el folio del PDF que quedo sin fila no se reusa: la siguiente es 0004",
   identical(r$folio, "EXP-2026-0004") && identical(tabla()$folio, c("EXP-2026-0002", "EXP-2026-0004")))

# Two sessions at once: B registers between A's read of the requests and
# A's PDF upload, so A computed the same folio; the key is taken (a real
# If-None-Match 412 from the store) and A moves to the next one.
reiniciar(); aut <- designar()
PDF_B <- c(charToRaw("%PDF-1.4\n% de la otra sesion\n"), as.raw(1:200))
.leer_orig <- asesor_exportaciones_leer; dentro <- FALSE
assign("asesor_exportaciones_leer", function() {
  d <- .leer_orig()
  if (!dentro) { dentro <<- TRUE; q(asesor_export_subir(CID, aut, PEDIDO, PDF_B, "beto", ahora = T0)) }
  d
}, envir = globalenv())
rA <- tryCatch(q(subir(aut)), error = function(e) list(folio = conditionMessage(e)))
assign("asesor_exportaciones_leer", .leer_orig, envir = globalenv())
t <- tabla()
ok("4.4 dos sesiones a la vez: folios distintos, y el PDF de la otra no se pisa",
   identical(rA$folio, "EXP-2026-0002") && identical(t$folio, c("EXP-2026-0001", "EXP-2026-0002")) &&
   identical(t$subida_por, c("beto", "mouse")) &&
   identical(objeto(asesor_export_pdf_llave(CID, "EXP-2026-0001")), PDF_B) &&
   identical(objeto(asesor_export_pdf_llave(CID, "EXP-2026-0002")), PDF) &&
   identical(t$solicitud_sha256, c(sha_de(PDF_B), sha_de(PDF))))
assign(".mem_falla_escritura", asesor_export_pdf_llave(CID, "EXP-2026-0003"), envir = globalenv())
msj <- tryCatch({ q(subir(aut)); "sin_error" }, error = function(e) conditionMessage(e))
assign(".mem_falla_escritura", character(), envir = globalenv())
ok("4.5 la subida del PDF falla: error sin la llave, ninguna fila nueva", !identical(msj, "sin_error") &&
   !grepl("asesor_exportaciones/", msj, fixed = TRUE) && nrow(tabla()) == 2L)

cat("\n== 5. Un aviso que no salio ==\n")
reiniciar(); aut <- designar(); CORREOS <- list()
r <- q(subir(aut, avisar = function(fila) FALSE))
ok("5.1 la solicitud queda, sin la hora del aviso, y se dice", identical(r$avisada, FALSE) && nrow(tabla()) == 1L &&
   is.na(tabla()$avisada_en) && tabla()$estado == "recibida")
assign("send_email", function(to, subject, html, queue_on_fail = TRUE) structure(FALSE, error = "x"), envir = globalenv())
ok("5.2 el correo de verdad falla: FALSE, y sigue sin hora", identical(q(asesor_export_reavisar(r$folio, "mouse", ahora = T0 + 60)), FALSE) &&
   is.na(tabla()$avisada_en))
assign("send_email", function(to, subject, html, queue_on_fail = TRUE) {
  CORREOS[[length(CORREOS) + 1L]] <<- list(to = to, asunto = subject, html = html, cola = queue_on_fail); TRUE }, envir = globalenv())
ok("5.3 reenviado: sale, y la hora es la de ahora (la espera cuenta desde ahi)",
   isTRUE(q(asesor_export_reavisar(r$folio, "mouse", ahora = T0 + 120))) &&
   identical(as.numeric(tabla()$avisada_en), as.numeric(T0 + 120)) && length(CORREOS) == 1L)
ok("5.4 otra vez: «ya_avisada», sin otro correo", identical(codigo(asesor_export_reavisar(r$folio, "mouse")), "ya_avisada") &&
   length(CORREOS) == 1L)
ok("5.5 un folio que no existe: «no_recibida»", identical(codigo(asesor_export_reavisar("EXP-2026-0099", "mouse")), "no_recibida"))

cat("\n== 6. La pantalla ==\n")
AVISOS <- character()
assign("showNotification", function(ui, ...) { AVISOS <<- c(AVISOS, paste(as.character(ui), collapse = "")); invisible("id") },
       envir = globalenv())
CLIENTES <- c("Networks SA" = CID)
PEDIDOS <- list()
pdf_input <- function(bytes = PDF, size = length(bytes)) {
  tf <- tempfile(fileext = ".pdf"); writeBin(bytes, tf)
  data.frame(name = "solicitud.pdf", size = size, type = "application/pdf", datapath = tf, stringsAsFactors = FALSE)
}
OBJS <- list()
pantalla <- function(pasos, puede = TRUE, activo = TRUE, fresca = TRUE, aprobar = FALSE) {
  later::with_temp_loop(testServer(asesor_exportaciones_server,
    args = list(puede = if (is.function(puede)) puede else reactive(puede), quien = reactive("mouse"), clientes = reactive(CLIENTES), activo = reactive(activo),
                usuarios_de = function(cid) data.frame(username = c("ana", "beto"), deleted = FALSE),
                hoy = function() HOY, ahora = function() T0, puede_aprobar = reactive(aprobar),
                registrar_obj = function(nombre, datos, filtro) { OBJS[[nombre]] <<- datos; paste0("session/obj/", nombre) }), {
      session$userData$hd_credencial_at <- Sys.time() - if (fresca) 0 else 13 * 3600
      session$userData$hd_cf_pedir <- function(accion, id, valor) PEDIDOS[[length(PEDIDOS) + 1L]] <<- list(accion = accion, id = id, valor = valor)
      session$flushReact()
      pasos(session)
    }))
}
llenar <- function(s, aut, cliente = CID, desde = "2026-06-01", hasta = "2026-11-30", bytes = PDF, size = length(bytes)) {
  s$setInputs(nueva = 1); s$setInputs(cliente = cliente)
  s$setInputs(que = "conversaciones", periodo = c(desde, hasta), usuarios_modo = "todos", persona = aut, pdf = pdf_input(bytes, size))
}
html <- function(x) paste(unlist(x$html), collapse = "")
reiniciar(); aut <- designar(); CORREOS <- list(); AVISOS <- character()
q(pantalla(function(s) {
  ok("6.1 con el permiso y la pestania abierta: la lista vacia y el boton de registrar",
     grepl("nueva", html(s$output$acciones), fixed = TRUE))
  s$setInputs(nueva = 1); s$setInputs(cliente = CID)
  ok("6.2 al elegir el cliente salen sus personas vigentes", grepl(aut, html(s$output$personas_ui), fixed = TRUE) &&
     grepl("laura@cliente.test", html(s$output$personas_ui), fixed = TRUE))
  s$setInputs(que = "conversaciones", periodo = c("2026-06-01", "2026-11-30"), usuarios_modo = "todos", persona = aut, pdf = pdf_input())
  s$setInputs(registrar = 1)
  ok("6.3 registrada: la fila, su aviso, el formulario se cierra y lo dice con el folio",
     nrow(tabla()) == 1L && tabla()$que == "conversaciones" && length(CORREOS) == 1L && is.null(s$output$form) &&
     any(grepl("EXP-2026-0001", AVISOS, fixed = TRUE)))
  ok("6.4 la lista la muestra", identical(s$returned$datos()$folio, "EXP-2026-0001"))
}))
reiniciar(); aut <- designar(); CORREOS <- list()
q(pantalla(function(s) { llenar(s, aut); s$setInputs(registrar = 1) }, puede = FALSE))
ok("6.5 sin el permiso, aunque llegue el clic a mano: nada", is.null(tabla()) && !length(CORREOS))
PERMISO <- reactiveVal(TRUE)
q(pantalla(function(s) { llenar(s, aut); PERMISO(FALSE); s$setInputs(registrar = 1) }, puede = PERMISO))
ok("6.5b el permiso se quita con el formulario abierto: el clic ya no registra", is.null(tabla()) && !length(CORREOS))
q(pantalla(function(s) {
  ok("6.6 con la pestania cerrada no se lee nada", is.null(s$returned$datos()) && is.null(s$output$acciones))
}, activo = FALSE))
PEDIDOS <- list()
q(pantalla(function(s) {
  llenar(s, aut); s$setInputs(registrar = 1)
  ok("6.7 con la credencial de hace 13 h: pide la huella y no registra",
     length(PEDIDOS) == 1L && identical(PEDIDOS[[1]]$accion, "subir_solicitud_asesor") &&
     identical(PEDIDOS[[1]]$id, s$ns("registrar")) && is.null(tabla()))
  s$userData$hd_credencial_at <- Sys.time(); s$setInputs(registrar = 2)
  ok("6.8 confirmada la huella, se registra", NROW(tabla()) == 1L)
}, fresca = FALSE))
reiniciar(); aut <- designar(); AVISOS <- character()
q(pantalla(function(s) { llenar(s, aut, cliente = "otro-cliente"); s$setInputs(registrar = 1) }))
ok("6.9 un cliente que no esta en la lista: «cliente», nada escrito",
   is.null(tabla()) && any(AVISOS == tr("niveles.asesor_export.error.cliente")))
q(pantalla(function(s) { llenar(s, aut, size = 6 * 1024^2); s$setInputs(registrar = 1) }))
ok("6.10 un PDF de mas de 5 MB: «pdf_grande» antes de leerlo", is.null(tabla()) &&
   any(AVISOS == tr("niveles.asesor_export.error.pdf_grande")))
q(pantalla(function(s) { llenar(s, aut, desde = "2025-01-01"); s$setInputs(registrar = 1) }))
ok("6.11 un periodo de mas de 12 meses: «periodo»", is.null(tabla()) && any(AVISOS == tr("niveles.asesor_export.error.periodo")))
q(pantalla(function(s) { llenar(s, aut); s$setInputs(usuarios_modo = "algunos"); s$setInputs(registrar = 1) }))
ok("6.12 «algunos» sin elegir a nadie: «usuarios»", is.null(tabla()) && any(AVISOS == tr("niveles.asesor_export.error.usuarios")))
assign("send_email", function(to, subject, html, queue_on_fail = TRUE) structure(FALSE, error = "x"), envir = globalenv())
q(pantalla(function(s) {
  llenar(s, aut); s$setInputs(registrar = 1)
  ok("6.13 el aviso no salio: queda registrada y lo dice", nrow(tabla()) == 1L && is.na(tabla()$avisada_en) &&
     any(AVISOS == tr("niveles.asesor_export.hecho_sin_aviso", folio = "EXP-2026-0001")))
  assign("send_email", function(to, subject, html, queue_on_fail = TRUE) {
    CORREOS[[length(CORREOS) + 1L]] <<- list(to = to, asunto = subject, html = html, cola = queue_on_fail); TRUE }, envir = globalenv())
  s$setInputs(`tabla-sel` = "EXP-2026-0001")
  ok("6.14 elegida, ofrece reenviar el aviso", grepl("reavisar", html(s$output$acciones), fixed = TRUE))
  s$setInputs(reavisar = 1)
  ok("6.15 reenviado: ya tiene hora y ya no lo ofrece", !is.na(tabla()$avisada_en) && !grepl("reavisar", html(s$output$acciones), fixed = TRUE))
}))
assign(".mem_falla", KEY, envir = globalenv())
q(pantalla(function(s) {
  ok("6.16 lectura fallida: lo dice, sin boton de registrar",
     grepl(tr("niveles.asesor_export.lectura_fallida"), html(s$output$estado), fixed = TRUE) && is.null(s$output$acciones))
}))
assign(".mem_falla", character(), envir = globalenv())
d0 <- tabla(); d1 <- d0; d1$folio <- d1$id <- "EXP-2026-0050"; d1$client_id <- "ajeno"
ok("6.17 la lista solo trae los clientes que la sesion puede ver",
   identical(asesor_exportaciones_filas(rbind(d0, d1), CLIENTES)$folio, "EXP-2026-0001"))

cat("\n== 7. El permiso y la pestania ==\n")
P <- "can_prepare_asesor_export"
ok("7.1 permiso interno, con nombre en los dos idiomas", isTRUE(PERMISOS[[P]]$interno) &&
   !identical(tr(paste0("permisos.", P), idioma = "es"), paste0("permisos.", P)) &&
   !identical(tr(paste0("permisos.", P), idioma = "en"), paste0("permisos.", P)))
ok("7.2 de inicio solo el nivel principal: ni hopdesk ni ningun nivel del cliente",
   isTRUE(puede(usuario_de("principal"), P)) && !isTRUE(puede(usuario_de("hopdesk"), P)) &&
   !any(vapply(niveles_cliente(), function(t) isTRUE(puede(usuario_de(t), P)), logical(1))))
ok("7.3 la pestania es solo de Staff", "asesor_exportaciones" %in% tiers_visible_tab_keys(TRUE) &&
   !"asesor_exportaciones" %in% tiers_visible_tab_keys(FALSE))
ok("7.4 la tabla sin Excel ni copiar celda, y solo viaja con el permiso",
   !any(c("excel", "copiar_celda") %in% hd_piezas_de("asesor_exportaciones")) &&
   isTRUE(nivel_tabla_permitida_usuario(usuario_de("principal"), "asesor_exportaciones")) &&
   !isTRUE(nivel_tabla_permitida_usuario(usuario_de("hopdesk"), "asesor_exportaciones")) &&
   !isTRUE(nivel_tabla_permitida_usuario(usuario_de(nivel_ti()), "asesor_exportaciones")))
ok("7.5 tiersServer monta la pantalla con los permisos de Staff propios y la muestra o la esconde", {
  tm <- paste(readLines("R/tiers_module.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  grepl('puede(list(permisos = staff_perms()), "can_prepare_asesor_export")', tm, fixed = TRUE) &&
    grepl('asesor_exportaciones_server("asesor_exportaciones"', tm, fixed = TRUE) &&
    grepl('bslib::nav_hide("main_tab", "asesor_exportaciones")', tm, fixed = TRUE)
})

P2 <- "can_approve_asesor_export"
ok("7.6 aprobar: permiso interno, de inicio solo principal, y la pantalla tambien pide el nivel tope",
   isTRUE(PERMISOS[[P2]]$interno) && isTRUE(puede(usuario_de("principal"), P2)) && !isTRUE(puede(usuario_de("hopdesk"), P2)) &&
   !any(vapply(niveles_cliente(), function(t) isTRUE(puede(usuario_de(t), P2)), logical(1))) &&
   !identical(tr(paste0("permisos.", P2), idioma = "en"), paste0("permisos.", P2)) && {
     tm <- paste(readLines("R/tiers_module.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
     grepl('puede_aprobar_export <- reactive(isTRUE(is_principal()) && isTRUE(is_staff_tier(current_tier())) &&', tm, fixed = TRUE) &&
       grepl('puede(list(permisos = staff_perms()), "can_approve_asesor_export")', tm, fixed = TRUE) }) 

cat("\n== 8. La espera y el rechazo ==\n")
reiniciar(); aut <- designar(); CORREOS <- list(); EVENTOS <- list()
r <- q(subir(aut)); f <- tabla()
ok("8.1 lista desde el aviso mas 24 h; sin aviso no empieza; nunca menos de 4 h",
   identical(as.numeric(asesor_export_listo_en(f)), as.numeric(T0 + 24 * 3600)) &&
   is.na(asesor_export_listo_en(transform(f, avisada_en = as.POSIXct(NA, tz = "UTC")))) &&
   identical(as.numeric(asesor_export_listo_en(transform(f, espera_horas = 6))), as.numeric(T0 + 6 * 3600)) &&
   identical(as.numeric(asesor_export_listo_en(transform(f, espera_horas = 2))), as.numeric(T0 + 4 * 3600)))
ok("8.2 el PDF se lee igual byte por byte", identical(asesor_export_pdf_leer(f), PDF))
q(aws.s3::put_object(what = charToRaw("%PDF-cambiado"), object = f$solicitud_llave, bucket = .s3_bucket()))
ok("8.3 si el PDF guardado ya no coincide con su huella: «pdf_alterado»", identical(codigo(asesor_export_pdf_leer(f)), "pdf_alterado"))
q(aws.s3::put_object(what = PDF, object = f$solicitud_llave, bucket = .s3_bucket()))
assign(".mem_falla", f$solicitud_llave, envir = globalenv())
msj <- tryCatch({ asesor_export_pdf_leer(f); "sin_error" }, error = function(e) conditionMessage(e))
assign(".mem_falla", character(), envir = globalenv())
ok("8.4 si no se puede leer: error sin la llave", !identical(msj, "sin_error") && !grepl("asesor_exportaciones/", msj, fixed = TRUE))
EVENTOS <- list()
q(asesor_export_acortar(r$folio, 6, "La empresa lo pidio por telefono", "mouse", ahora = T0 + 60))
f <- tabla()
ok("8.5 acortar a 6 h: queda con quien, cuando y el motivo, con su evento de clase S",
   f$espera_horas == 6 && f$espera_acortada_por == "mouse" && f$espera_motivo == "La empresa lo pidio por telefono" &&
   identical(EVENTOS[[length(EVENTOS)]]$accion, "asesor_export_acortar_espera") && identical(EVENTOS[[length(EVENTOS)]]$home, .T87_CASA_STAFF) &&
   identical(t87_clase_accion("asesor_export_acortar_espera"), "S"))
ok("8.6 por debajo de 4 h, ni igual a la actual, ni fracciones, ni sin motivo",
   identical(codigo(asesor_export_acortar(r$folio, 3, "Motivo suficiente", "mouse")), "horas") &&
   identical(codigo(asesor_export_acortar(r$folio, 6, "Motivo suficiente", "mouse")), "horas") &&
   identical(codigo(asesor_export_acortar(r$folio, 4.5, "Motivo suficiente", "mouse")), "horas") &&
   identical(codigo(asesor_export_acortar(r$folio, 4, "x", "mouse")), "motivo") && tabla()$espera_horas == 6)
r2 <- q(subir(aut, avisar = function(fila) FALSE))
ok("8.7 sin aviso no se acorta: «sin_aviso»", identical(codigo(asesor_export_acortar(r2$folio, 4, "Motivo suficiente", "mouse")), "sin_aviso"))
CORREOS <- list(); EVENTOS <- list()
av <- q(asesor_export_rechazar(r$folio, "La firma no coincide con el registro", "mouse", ahora = T0 + 120))
f <- tabla()[tabla()$folio == r$folio, ]
ok("8.8 rechazar: «rechazada» con quien, cuando y el motivo, evento de clase S",
   isTRUE(av) && f$estado == "rechazada" && f$rechazada_por == "mouse" && f$motivo == "La firma no coincide con el registro" &&
   identical(EVENTOS[[length(EVENTOS)]]$accion, "asesor_export_rechazar") && identical(t87_clase_accion("asesor_export_rechazar"), "S"))
ok("8.9 a la persona solo se le dice que no procedio, sin el motivo",
   length(CORREOS) == 1L && CORREOS[[1]]$to == "laura@cliente.test" && grepl(r$folio, CORREOS[[1]]$html, fixed = TRUE) &&
   !grepl("firma no coincide", CORREOS[[1]]$html, fixed = TRUE))
ok("8.10 una rechazada ya no se rechaza ni se acorta",
   identical(codigo(asesor_export_rechazar(r$folio, "Otra vez el motivo", "mouse")), "no_recibida") &&
   identical(codigo(asesor_export_acortar(r$folio, 4, "Motivo suficiente", "mouse")), "no_recibida"))
ok("8.11 una rechazada responde «no_recibida» antes de revisar las horas",
   identical(codigo(asesor_export_acortar(r$folio, 2, "Motivo suficiente", "mouse")), "no_recibida"))

cat("\n== 9. La revision en pantalla ==\n")
reiniciar(); aut <- designar(); r <- q(subir(aut)); OBJS <- list()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio)
  ok("9.1 quien solo registra no ve «Revisar» y el clic a mano no abre nada",
     !grepl("revisar", html(s$output$acciones), fixed = TRUE) && { s$setInputs(revisar = 1); is.null(s$returned$revisando()) })
}))
q(pantalla(function(s) {
  ok("9.2 quien solo aprueba no ve «Registrar solicitud»", !grepl("nueva", html(s$output$acciones), fixed = TRUE))
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  rev <- html(s$output$revision)
  ok("9.3 la revision: el PDF por un objeto de la sesion, lo capturado, la huella y la designacion vigente",
     identical(s$returned$revisando(), r$folio) && length(OBJS) >= 1L && identical(OBJS[[length(OBJS)]]$bytes, PDF) &&
     grepl(tabla()$solicitud_sha256, rev, fixed = TRUE) && grepl("Directora de Finanzas", rev, fixed = TRUE) &&
     grepl(tr("niveles.asesor_export.espera_faltan", h = 24, m = 0), rev, fixed = TRUE))
  s$setInputs(acortar = 1); s$setInputs(acortar_horas = 6, acortar_motivo = "Lo pidio la empresa"); s$setInputs(acortar_si = 1)
  ok("9.4 acortar desde la pantalla", tabla()$espera_horas == 6 &&
     grepl(tr("niveles.asesor_export.espera_faltan", h = 6, m = 0), html(s$output$revision), fixed = TRUE))
  s$setInputs(rechazar = 1); s$setInputs(rechazar_motivo = "No coincide la firma"); s$setInputs(rechazar_si = 1)
  ok("9.5 rechazar desde la pantalla: rechazada y la revision se cierra", tabla()$estado == "rechazada" &&
     is.null(s$returned$revisando()) && is.null(s$output$revision))
}, puede = FALSE, aprobar = TRUE))
reiniciar(); aut <- designar(); r <- q(subir(aut)); PEDIDOS <- list()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  s$setInputs(acortar = 1); s$setInputs(acortar_horas = 6, acortar_motivo = "Lo pidio la empresa"); s$setInputs(acortar_si = 1)
  ok("9.6 acortar con la credencial de hace 13 h: pide la huella y no cambia nada",
     length(PEDIDOS) == 1L && identical(PEDIDOS[[1]]$accion, "acortar_espera_asesor") && is.na(tabla()$espera_horas))
}, puede = FALSE, aprobar = TRUE, fresca = FALSE))
q(modificar_asesor_autorizado_revocar(CID, aut, "ana"))
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  ok("9.7 si la persona ya fue revocada, la revision lo dice", grepl(tr("niveles.asesor_export.designacion_revocada"),
     html(s$output$revision), fixed = TRUE))
}, puede = FALSE, aprobar = TRUE))
q(aws.s3::put_object(what = charToRaw("%PDF-cambiado"), object = tabla()$solicitud_llave, bucket = .s3_bucket()))
AVISOS <- character()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  ok("9.8 un PDF que no coincide con su huella no se abre y lo dice", is.null(s$returned$revisando()) &&
     any(AVISOS == tr("niveles.asesor_export.error.pdf_alterado")))
}, puede = FALSE, aprobar = TRUE))

assign(".s3_write", .w_orig, envir = globalenv())
terminar_prueba("test_asesor_exportaciones")
