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
#   8  the wait, shortening it and rejecting; 9 the review on screen
#   10 sending (part 3b): one e-mail to the person who signed, if still
#      live, at the registered address read then, with the Excel attached
#      (what the person read, notes with their history, every sheet headed
#      with who, folio and date); over 25 MB nothing leaves; a failure
#      goes back to waiting; a folio leaves once; 11 sending on screen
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
.send_email_real <- send_email
correo_ok <- function(to, subject, html, queue_on_fail = TRUE, adjuntos = NULL) {
  CORREOS[[length(CORREOS) + 1L]] <<- list(to = to, asunto = subject, html = html, cola = queue_on_fail, adjuntos = adjuntos); TRUE }
correo_falla <- function(to, subject, html, queue_on_fail = TRUE, adjuntos = NULL) structure(FALSE, error = "x")
assign("send_email", correo_ok, envir = globalenv())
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
assign("send_email", correo_falla, envir = globalenv())
ok("5.2 el correo de verdad falla: FALSE, y sigue sin hora", identical(q(asesor_export_reavisar(r$folio, "mouse", ahora = T0 + 60)), FALSE) &&
   is.na(tabla()$avisada_en))
assign("send_email", correo_ok, envir = globalenv())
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
pantalla <- function(pasos, puede = TRUE, activo = TRUE, fresca = TRUE, aprobar = FALSE, ahora = T0) {
  ahora_v <- ahora
  later::with_temp_loop(testServer(asesor_exportaciones_server,
    args = list(puede = if (is.function(puede)) puede else reactive(puede), quien = reactive("mouse"), clientes = reactive(CLIENTES), activo = reactive(activo),
                usuarios_de = function(cid) data.frame(username = c("ana", "beto"), deleted = FALSE),
                hoy = function() HOY, ahora = function() ahora_v, puede_aprobar = reactive(aprobar),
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
assign("send_email", correo_falla, envir = globalenv())
q(pantalla(function(s) {
  llenar(s, aut); s$setInputs(registrar = 1)
  ok("6.13 el aviso no salio: queda registrada y lo dice", nrow(tabla()) == 1L && is.na(tabla()$avisada_en) &&
     any(AVISOS == tr("niveles.asesor_export.hecho_sin_aviso", folio = "EXP-2026-0001")))
  assign("send_email", correo_ok, envir = globalenv())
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

cat("\n== 10. El envio: el paquete y su unico correo ==\n")
UUID <- function(i) sprintf("0000000%d-0000-4000-8000-00000000000%d", i, i)
poner_pregunta <- function(conv, n, usuario, fin, pregunta, respuesta = paste("Respuesta", pregunta)) {
  d <- .schema_asesor_bitacora()
  d[1, "id"] <- paste0(conv, "-", n); d$conv_id <- conv; d$n <- as.integer(n); d$usuario <- usuario; d$casa <- CID
  d$perfil <- "cliente"; d$cliente_salto <- ""; d$inicio <- as.POSIXct(fin, tz = "UTC") - 30; d$fin <- as.POSIXct(fin, tz = "UTC")
  d$resultado <- "ok"; d$pregunta <- pregunta; d$respuesta <- respuesta
  d$pregunta_codificada <- "CODIFICADO_SECRETO"; d$api_json <- "{\"CODIFICADO_SECRETO\":1}"; d$usd <- 1.23
  mes <- format(min(d$inicio), "%Y-%m", tz = "UTC")
  if (n > 1L) mes <- attr(conv, "mes") %||% mes
  q(asesor_bitacora_guardar(CID, d, mes))
}
NOTA <- function(nota_id, version, texto, estado, creada) {
  d <- .schema_asesor_contexto()
  d[1, "id"] <- paste0(nota_id, "-", version); d$nota_id <- nota_id; d$version <- as.integer(version); d$tipo <- "general"
  d$contraparte_llave <- ""; d$contraparte_ver <- ""; d$frecuencia <- ""; d$texto <- texto; d$estado <- estado
  d$autor <- "ana"; d$creada_en <- as.POSIXct(creada, tz = "UTC"); d
}
sembrar <- function() {
  ca <- UUID(1); attr(ca, "mes") <- "2026-05"
  poner_pregunta(ca, 1L, "ana", "2026-05-30 15:00:00", "Pregunta fuera de mayo")
  poner_pregunta(ca, 2L, "ana", "2026-06-02 15:00:00", "Pregunta A2 de junio")
  poner_pregunta(UUID(2), 1L, "beto", "2026-08-10 15:00:00", "=HYPERLINK(\"http://x.test\")")
  poner_pregunta(UUID(3), 1L, "ana", "2026-12-01 03:00:00", "Pregunta C de la noche del 30")
  poner_pregunta(UUID(4), 1L, "ana", "2026-12-01 10:00:00", "Pregunta D ya de diciembre")
  s3_memoria_escribir_otro(.s3_key(ASESOR_CONTEXTO_LLAVE, client_id = CID), rbind(
    NOTA("n1", 1L, "Version uno de la nota", "reemplazada", "2026-06-05 12:00:00"),
    NOTA("n1", 2L, "Version dos de la nota", "aprobada", "2026-07-05 12:00:00"),
    NOTA("n2", 1L, "", "borrada", "2026-07-06 12:00:00"),
    NOTA("n3", 1L, "Nota de diciembre", "aprobada", "2026-12-05 12:00:00")))
}
ENVIOS <- list()
enviar_ok <- function(to, subject, html, queue_on_fail = TRUE, adjuntos = NULL) {
  ENVIOS[[length(ENVIOS) + 1L]] <<- list(to = to, asunto = subject, html = html, cola = queue_on_fail, adjuntos = adjuntos); TRUE }
libro <- function(bytes) {
  a <- tempfile(fileext = ".xlsx"); on.exit(unlink(a)); writeBin(bytes, a)
  hojas <- openxlsx::getSheetNames(a)
  setNames(lapply(hojas, function(h) openxlsx::read.xlsx(a, sheet = h, colNames = FALSE, skipEmptyRows = FALSE)), hojas)
}
texto_de <- function(lb) paste(unlist(lapply(lb, function(h) unlist(h))), collapse = "\n")
TL <- T0 + 25 * 3600
reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); EVENTOS <- list(); ENVIOS <- list()
ok("10.1 antes de que termine la espera: «en_espera», nada escrito ni enviado",
   identical(codigo(asesor_export_enviar(r$folio, "mouse", ahora = T0 + 23 * 3600, enviar = enviar_ok)), "en_espera") &&
   !length(ENVIOS) && !length(EVENTOS) && tabla()$estado == "recibida")
res <- q(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok))
f <- tabla(); e <- ENVIOS[[1]]; b <- e$adjuntos[[1]]$bytes
ok("10.2 enviar: un solo correo, a la direccion registrada, nunca a la cola, con el Excel adjunto",
   isTRUE(res$ok) && length(ENVIOS) == 1L && identical(e$to, "laura@cliente.test") && identical(e$cola, FALSE) &&
   length(e$adjuntos) == 1L && identical(e$adjuntos[[1]]$nombre, paste0(r$folio, ".xlsx")) && is.raw(b) &&
   grepl(r$folio, e$html, fixed = TRUE))
ok("10.3 queda «enviada» con quien aprobo, cuando, la huella del archivo y lo que trae; eventos de clase S",
   f$estado == "enviada" && f$aprobada_por == "mouse" && identical(as.numeric(f$enviada_en), as.numeric(TL)) &&
   identical(f$archivo_sha256, sha_de(b)) && f$conversaciones_n == 3L && f$notas_n == 2L &&
   identical(vapply(EVENTOS, function(x) x$accion, ""), c("asesor_export_aprobar", "asesor_export_enviar")) &&
   all(vapply(EVENTOS, function(x) identical(x$home, .T87_CASA_STAFF), TRUE)) &&
   all(vapply(c("asesor_export_aprobar", "asesor_export_enviar", "asesor_export_enviar_fallido"), t87_clase_accion, "") == "S"))
lb <- libro(b); todo <- texto_de(lb)
enc <- tr("niveles.asesor_export.excel.encabezado", nombre = "Laura <b>Gómez</b>", folio = r$folio, fecha = "")
ok("10.4 tres hojas, y cada una empieza con para quien, el folio y la fecha",
   identical(names(lb), c(tr("niveles.asesor_export.excel.hoja.portada"), tr("niveles.asesor_export.excel.hoja.conversaciones"),
                          tr("niveles.asesor_export.excel.hoja.notas"))) &&
   all(vapply(lb, function(h) startsWith(as.character(h[1, 1]), trimws(enc)), TRUE)))
cv <- lb[[2]]
ok("10.5 conversaciones: las del periodo en la zona (la noche del 30 entra, el 1 de dic y mayo no), la de un mes antes que sigue en junio",
   grepl("Pregunta A2 de junio", todo, fixed = TRUE) && grepl("Pregunta C de la noche del 30", todo, fixed = TRUE) &&
   !grepl("Pregunta fuera de mayo", todo, fixed = TRUE) && !grepl("Pregunta D ya de diciembre", todo, fixed = TRUE) &&
   grepl("Respuesta Pregunta A2 de junio", todo, fixed = TRUE))
ok("10.5b las horas van en la zona y la nombran: la del 1 de dic a las 03:00 UTC sale como 21:00 del 30",
   grepl("21:00 America/Mexico_City", todo, fixed = TRUE) && !grepl(" 03:00", todo, fixed = TRUE))
ok("10.6 nada de la copia codificada ni del costo; una formula queda como texto",
   !grepl("CODIFICADO_SECRETO", todo, fixed = TRUE) && !grepl("1.23", todo, fixed = TRUE) &&
   any(unlist(cv) %in% "'=HYPERLINK(\"http://x.test\")"))
nt <- lb[[3]]
ok("10.7 notas: todas sus versiones hasta el fin del periodo; la borrada sin texto; la de diciembre no",
   grepl("Version uno de la nota", todo, fixed = TRUE) && grepl("Version dos de la nota", todo, fixed = TRUE) &&
   any(unlist(nt) %in% "borrada") && !grepl("Nota de diciembre", todo, fixed = TRUE))
ok("10.8 un folio sale una vez", identical(codigo(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok)), "no_recibida") &&
   length(ENVIOS) == 1L)

reiniciar(); aut <- designar(); sembrar()
r <- q(subir(aut, pedido = asesor_export_pedido("conversaciones", "2026-06-01", "2026-11-30", usuarios = "beto", hoy = HOY)$pedido))
ENVIOS <- list(); res <- q(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok)); lb <- libro(ENVIOS[[1]]$adjuntos[[1]]$bytes)
ok("10.9 solo lo pedido: sin hoja de notas, y solo los usuarios nombrados",
   length(lb) == 2L && !grepl("Pregunta A2 de junio", texto_de(lb), fixed = TRUE) && grepl("HYPERLINK", texto_de(lb), fixed = TRUE) &&
   tabla()$notas_n == 0L && tabla()$conversaciones_n == 1L)

reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut))
q(modificar_asesor_autorizado_revocar(CID, aut, "ana")); otra <- designar("Otra Persona", "otra@cliente.test")
EVENTOS <- list(); ENVIOS <- list()
ok("10.10 si quien firmo ya no esta vigente: «no_vigente», nada sale (tampoco a quien la sustituyo)",
   identical(codigo(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok)), "no_vigente") &&
   !length(ENVIOS) && !length(EVENTOS) && tabla()$estado == "recibida")

reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); EVENTOS <- list(); ENVIOS <- list()
.max_orig <- .asesor_export_archivo_max
assign(".asesor_export_archivo_max", function() 1000, envir = globalenv())
cg <- codigo(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok))
assign(".asesor_export_archivo_max", .max_orig, envir = globalenv())
ok("10.11 un paquete mas grande que el tope: «archivo_grande», no sale nada y no se escribe nada",
   identical(cg, "archivo_grande") && !length(ENVIOS) && !length(EVENTOS) && tabla()$estado == "recibida" &&
   identical(.asesor_export_archivo_max(), 25 * 1024^2))

falla <- function(...) structure(FALSE, error = "HTTP 500: caido")
EVENTOS <- list()
res <- q(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = falla)); f <- tabla()
ok("10.12 si el correo no sale: vuelve a «recibida» sin aprobacion, con el motivo en el evento de clase S",
   identical(res$ok, FALSE) && grepl("HTTP 500", res$error, fixed = TRUE) && f$estado == "recibida" && is.na(f$aprobada_por) &&
   is.na(f$archivo_sha256) && identical(EVENTOS[[length(EVENTOS)]]$accion, "asesor_export_enviar_fallido") &&
   grepl("HTTP 500", EVENTOS[[length(EVENTOS)]]$descripcion, fixed = TRUE))
res <- q(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = function(...) stop("se cayo la red")))
ok("10.13 un error al mandar cuenta igual que un correo que no salio",
   identical(res$ok, FALSE) && grepl("se cayo la red", res$error, fixed = TRUE) && tabla()$estado == "recibida")
ENVIOS <- list(); DENTRO <- NULL
res <- q(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = function(...) {
  DENTRO <<- codigo(asesor_export_enviar(r$folio, "otro", ahora = TL, enviar = enviar_ok)); enviar_ok(...) }))
ok("10.14 dos clics a la vez: el segundo, mientras el primero manda, recibe «no_recibida» y no manda nada",
   isTRUE(res$ok) && identical(DENTRO, "no_recibida") && length(ENVIOS) == 1L && tabla()$estado == "enviada" &&
   tabla()$aprobada_por == "mouse")

reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); ENVIOS <- list(); UNA <- TRUE
# Another session approves between this one's read and its claim: the claim
# gets a 412, reads again and finds it «aprobada».
assign(".mem_antes_de_escribir", function(object) if (UNA && identical(object, KEY)) {
  UNA <<- FALSE; t <- tabla(); t$estado <- "aprobada"; t$aprobada_por <- "otro"; s3_memoria_escribir_otro(KEY, t) }, envir = globalenv())
cg <- codigo(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok))
assign(".mem_antes_de_escribir", NULL, envir = globalenv())
ok("10.14b otra sesion aprueba entre la lectura y la escritura: «no_recibida», nada sale, queda la aprobacion de la otra",
   identical(cg, "no_recibida") && !length(ENVIOS) && tabla()$aprobada_por == "otro")
reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); ENVIOS <- list()
.mw <- .s3_write; N_W <- 0L
assign(".s3_write", function(...) { a <- list(...); if (identical(a$evento$accion, "asesor_export_enviar")) stop("sin red"); .mw(...) },
       envir = globalenv())
cg <- codigo(asesor_export_enviar(r$folio, "mouse", ahora = TL, enviar = enviar_ok))
assign(".s3_write", .mw, envir = globalenv())
ok("10.15 si salio pero no se pudo registrar: «enviada_sin_registro» (no se vuelve a ofrecer como si nada)",
   identical(cg, "enviada_sin_registro") && length(ENVIOS) == 1L && tabla()$estado == "aprobada")

# The e-mail service: the attachment in Base64, never queued, refused over 40 MB.
cuerpo <- jsonlite::fromJSON(as.character(.resend_body("H <n@m.app>", "a@b.com", "s", "<p>h</p>",
                                                       list(list(nombre = "x.xlsx", bytes = as.raw(1:200))))))
ok("10.16 el adjunto va con su nombre y su contenido en Base64",
   identical(cuerpo$attachments$filename, "x.xlsx") && identical(openssl::base64_decode(cuerpo$attachments$content), as.raw(1:200)) &&
   is.null(jsonlite::fromJSON(as.character(.resend_body("H <n@m.app>", "a@b.com", "s", "<p>h</p>")))$attachments))
COLA <- list()
.st <- email_service_status; .ep <- .RESEND_ENDPOINT; .eq <- .enqueue_email; .key <- Sys.getenv("RESEND_API_KEY")
assign(".enqueue_email", function(...) { COLA[[length(COLA) + 1L]] <<- list(...); invisible(NULL) }, envir = globalenv())
assign("email_service_status", function() list(mode = "sin_llave", detail = "sin llave", from_header = "H <n@m.app>"), envir = globalenv())
r1 <- q(.send_email_real("a@b.com", "s", "<p>h</p>", queue_on_fail = TRUE, adjuntos = list(list(nombre = "x.xlsx", bytes = as.raw(1:9)))))
assign("email_service_status", function() list(mode = "live", detail = "", from_header = "H <n@m.app>"), envir = globalenv())
assign(".RESEND_ENDPOINT", "http://127.0.0.1:9/", envir = globalenv()); Sys.setenv(RESEND_API_KEY = "re_prueba_sintetica")
r2 <- q(.send_email_real("a@b.com", "s", "<p>h</p>", adjuntos = list(list(nombre = "x.xlsx", bytes = raw(31 * 1024^2)))))
assign("email_service_status", .st, envir = globalenv()); assign(".RESEND_ENDPOINT", .ep, envir = globalenv())
assign(".enqueue_email", .eq, envir = globalenv()); Sys.setenv(RESEND_API_KEY = .key)
ok("10.17 un correo con adjunto nunca va a la cola; uno de mas de 40 MB se rechaza sin mandarlo",
   identical(as.logical(r1), FALSE) && !length(COLA) &&
   identical(as.logical(r2), FALSE) && identical(attr(r2, "error"), tr("niveles.correo.error.grande")))

cat("\n== 11. Enviar desde la pantalla ==\n")
boton_enviar <- function(s) grepl('-enviar"', html(s$output$revision), fixed = TRUE)
reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); CORREOS <- list(); PEDIDOS <- list()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  ok("11.1 antes de que termine la espera no hay «Enviar»", !boton_enviar(s) && grepl('-acortar"', html(s$output$revision), fixed = TRUE))
}, puede = FALSE, aprobar = TRUE))
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  ok("11.2 terminada la espera, «Enviar» en lugar de «Acortar»", boton_enviar(s) && !grepl('-acortar"', html(s$output$revision), fixed = TRUE))
  s$setInputs(enviar = 1)
  ok("11.3 la confirmacion dice a quien y a que direccion, la registrada ahora",
     grepl(tr("niveles.asesor_export.enviar_a", nombre = "Laura &lt;b&gt;Gómez&lt;/b&gt;", correo = "laura@cliente.test"),
           html(s$output$panel_ui), fixed = TRUE))
  s$setInputs(enviar_si = 1)
  ok("11.4 aprobar y enviar: sale el correo con el adjunto y la revision se cierra",
     tabla()$estado == "enviada" && length(CORREOS) == 1L && length(CORREOS[[1]]$adjuntos) == 1L && is.null(s$returned$revisando()))
}, puede = FALSE, aprobar = TRUE, ahora = TL))
reiniciar(); aut <- designar(); sembrar(); r <- q(subir(aut)); CORREOS <- list(); PEDIDOS <- list()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1); s$setInputs(enviar = 1); s$setInputs(enviar_si = 1)
  ok("11.5 con la credencial de hace 13 h: pide la huella y no sale nada",
     length(PEDIDOS) == 1L && identical(PEDIDOS[[1]]$accion, "enviar_export_asesor") && !length(CORREOS) && tabla()$estado == "recibida")
}, puede = FALSE, aprobar = TRUE, fresca = FALSE, ahora = TL))
q(modificar_asesor_autorizado_revocar(CID, aut, "ana"))
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1)
  ok("11.6 con la persona revocada no hay «Enviar», y el clic a mano no manda nada",
     !boton_enviar(s) && { s$setInputs(enviar = 1); s$setInputs(enviar_si = 1); !length(CORREOS) })
}, puede = FALSE, aprobar = TRUE, ahora = TL))

reiniciar(); aut <- designar(); r <- q(subir(aut)); PEDIDOS <- list()
q(pantalla(function(s) {
  s$setInputs(`tabla-sel` = r$folio); s$setInputs(revisar = 1); s$setInputs(acortar = 1)
  campo <- html(s$output$panel_ui)
  ok("11.7 las horas de «Acortar» van en el campo de números de la app, entero y de 4 h en adelante",
     grepl("hd-numero", campo, fixed = TRUE) && grepl('data-formato="entero"', campo, fixed = TRUE) &&
     grepl('data-min="4"', campo, fixed = TRUE) && !grepl('type="number"', campo, fixed = TRUE))
  s$setInputs(acortar_horas = NULL, acortar_motivo = "Lo pidio la empresa"); s$setInputs(acortar_si = 1)
  vacio <- is.na(tabla()$espera_horas)
  s$setInputs(acortar_horas = 5.5); s$setInputs(acortar_si = 2)
  ok("11.8 el campo vacio o con decimales no acorta nada", vacio && is.na(tabla()$espera_horas))
  s$setInputs(acortar_horas = 5); s$setInputs(acortar_si = 3)
  ok("11.9 el numero que manda el campo si acorta", identical(as.numeric(tabla()$espera_horas), 5))
}, puede = FALSE, aprobar = TRUE))

assign(".s3_write", .w_orig, envir = globalenv())
terminar_prueba("test_asesor_exportaciones")
