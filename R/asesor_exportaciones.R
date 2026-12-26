# =============================================================================
# R/asesor_exportaciones.R -- signed requests to export a client's advisor
# log and context notes (E2_asesor_exportacion_paso0.md §2; paso 1, part 2).
#
# A staff member with can_prepare_asesor_export uploads the PDF that the
# client's authorized person signed (R/asesor_autorizados.R) and captures
# what it asks for. HopDesk gives it a folio (EXP-AAAA-NNNN), keeps the PDF
# with its SHA-256 and writes to the authorized person, at the address in
# the register (never one the PDF gives), that the request arrived. The wait
# before anything is sent counts from that notice (part 3), so `avisada_en`
# is written only when the e-mail really left; a notice that did not leave
# can be sent again.
#
# - The PDF goes to hd-admin/asesor_exportaciones/<client>/<folio>/
#   solicitud.pdf with If-None-Match: the key itself reserves the folio, so
#   two uploads at once never share one (the second one takes the next).
# - The request row goes to hd-admin/asesor_exportaciones.rds with If-Match.
# - The PDF's key never reaches a log: its column is solicitud_llave (the
#   T72 detail writes "(cambió)" for a column named like a secret) and
#   error messages carry "[pdf]" in its place (.aex_sin_llave()). The PDF
#   itself is never served in this part.
# - Everything is class S with home hd-admin: the client's only signal is
#   the e-mail to its authorized person (§6).
# Function definitions only: no constants at the top level.
# =============================================================================

.asesor_export_llave   <- function() "asesor_exportaciones.rds"
.asesor_export_pdf_max <- function() 5 * 1024^2
.asesor_export_meses   <- function() 12L
.asesor_export_ques    <- function() c("conversaciones", "notas", "ambas")
.asesor_export_espera_h     <- function() 24
.asesor_export_espera_min_h <- function() 4

.schema_asesor_exportaciones <- function() data.frame(
  id = character(), folio = character(), client_id = character(),
  autorizado_id = character(), autorizado_nombre = character(), autorizado_correo = character(),
  que = character(), desde = as.Date(character()), hasta = as.Date(character()), usuarios = character(),
  solicitud_llave = character(), solicitud_sha256 = character(),
  subida_por = character(), subida_en = as.POSIXct(character(), tz = "UTC"),
  avisada_en = as.POSIXct(character(), tz = "UTC"),
  aprobada_por = character(), aprobada_en = as.POSIXct(character(), tz = "UTC"),
  rechazada_por = character(), rechazada_en = as.POSIXct(character(), tz = "UTC"), motivo = character(),
  enviada_en = as.POSIXct(character(), tz = "UTC"), archivo_sha256 = character(),
  conversaciones_n = integer(), notas_n = integer(), estado = character(),
  espera_horas = numeric(), espera_acortada_por = character(),
  espera_acortada_en = as.POSIXct(character(), tz = "UTC"), espera_motivo = character(),
  stringsAsFactors = FALSE)

# A rule the screen shows as is (tr("niveles.asesor_export.error.<codigo>")).
.aex_error <- function(codigo)
  stop(structure(class = c("asesor_export_error", "error", "condition"),
                 list(message = codigo, call = NULL, codigo = codigo)))

# Strict: a failed read stop()s (never "no requests"); no file yet is empty.
asesor_exportaciones_leer <- function() leer_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones)

# The next folio of the year (UTC): EXP-<year>-<4 digits>, one more than the
# highest of that year in `df`.
asesor_export_folio_siguiente <- function(df, ahora = Sys.time()) {
  anio <- format(as.POSIXct(ahora, tz = "UTC"), "%Y", tz = "UTC")
  f <- as.character(if (is.data.frame(df)) df$folio else character())
  f <- f[!is.na(f) & grepl(paste0("^EXP-", anio, "-[0-9]{4,}$"), f)]
  n <- if (length(f)) max(as.integer(sub("^EXP-[0-9]{4}-", "", f))) else 0L
  sprintf("EXP-%s-%04d", anio, n + 1L)
}
.aex_folio_mas_uno <- function(folio)
  sprintf("%s%04d", sub("[0-9]+$", "", folio), as.integer(sub("^EXP-[0-9]{4}-", "", folio)) + 1L)

# The uploaded file: a real PDF (its first bytes, not its name), not empty,
# at most 5 MB. list(sha256, error).
asesor_export_pdf_revisar <- function(bytes) {
  if (!is.raw(bytes) || !length(bytes)) return(list(sha256 = NULL, error = "pdf_vacio"))
  if (length(bytes) > .asesor_export_pdf_max()) return(list(sha256 = NULL, error = "pdf_grande"))
  if (length(bytes) < 5L || !identical(bytes[1:5], charToRaw("%PDF-"))) return(list(sha256 = NULL, error = "pdf_no_es"))
  # unclass(): openssl keeps its "hash" class through as.character(); the
  # table stores plain text.
  list(sha256 = unclass(as.character(openssl::sha256(bytes))), error = NULL)
}

# What the signed form asks for. que: conversaciones, notas or ambas; the
# period goes back 12 months at most and ends today at the latest; usuarios:
# NULL or "*" for everyone, else the usernames named. list(pedido, error).
asesor_export_pedido <- function(que, desde, hasta, usuarios = NULL, hoy = hoy_en()) {
  falla <- function(codigo) list(pedido = NULL, error = codigo)
  que <- as.character(que %||% "")[1]
  if (is.na(que) || !que %in% .asesor_export_ques()) return(falla("que"))
  d <- suppressWarnings(as.Date(desde %||% NA)[1]); h <- suppressWarnings(as.Date(hasta %||% NA)[1])
  hoy <- as.Date(hoy)
  tope <- seq(hoy, length.out = 2L, by = paste0("-", .asesor_export_meses(), " months"))[2]
  if (is.na(d) || is.na(h) || d > h || h > hoy || d < tope) return(falla("periodo"))
  # NULL is everyone; an empty choice is not (the app's %||% would take it for NULL).
  u <- if (is.null(usuarios)) "*" else unique(trimws(as.character(usuarios)))
  u <- u[!is.na(u) & nzchar(u)]
  if (!length(u)) return(falla("usuarios"))
  if (!identical(u, "*")) {
    if ("*" %in% u || !all(grepl("^[A-Za-z0-9._@-]{1,80}$", u))) return(falla("usuarios"))
    u <- paste(sort(u), collapse = ",")
  }
  list(pedido = list(que = que, desde = d, hasta = h, usuarios = u), error = NULL)
}

# The PDF's key: under hd-admin, by client and folio (both checked here).
asesor_export_pdf_llave <- function(cid, folio) {
  cid <- tolower(trimws(as.character(cid %||% "")))
  if (!grepl("^[a-z0-9][a-z0-9_-]{0,62}$", cid) || identical(cid, .HD_ADMIN_CID)) .aex_error("cliente")
  if (!grepl("^EXP-[0-9]{4}-[0-9]{4,}$", folio %||% "")) .aex_error("folio")
  paste0(.HD_ADMIN_CID, "/asesor_exportaciones/", cid, "/", folio, "/solicitud.pdf")
}

# A text with every PDF key under hd-admin replaced by "[pdf]": for messages
# that quote an S3 error (it may name the object).
.aex_sin_llave <- function(texto)
  gsub(paste0(.HD_ADMIN_CID, "/asesor_exportaciones/[^[:space:]\"']*"), "[pdf]", as.character(texto))

# Puts the PDF only if nothing is under its key (If-None-Match). TRUE: it is
# there now. FALSE: the key was taken (that folio belongs to someone else).
# Any other failure stop()s, after one retry.
.aex_pdf_poner <- function(bytes, llave) {
  ultimo <- NULL
  for (intento in 1:2) {
    tf <- tempfile(fileext = ".pdf"); writeBin(bytes, tf)
    r <- tryCatch({
      utils::capture.output(res <- suppressMessages(aws.s3::put_object(file = tf, object = llave, bucket = .s3_bucket(),
                              headers = list(`Content-Type` = "application/pdf", `If-None-Match` = "*"))), type = "output")
      if (isTRUE(res)) "puesta" else "fallo"
    }, error = function(e) { ultimo <<- conditionMessage(e); if (isTRUE(s3_es_412(e))) "ocupada" else "fallo" })
    unlink(tf)
    if (identical(r, "puesta")) return(TRUE)
    if (identical(r, "ocupada")) return(FALSE)
  }
  stop("[asesor_export] no se pudo subir el PDF", if (!is.null(ultimo)) paste0(": ", .aex_sin_llave(ultimo)), call. = FALSE)
}

# The client's name for the e-mail (the registry's), or its id.
.aex_nombre_cliente <- function(cid) {
  n <- tryCatch(.aut_nombre_cliente(cid), error = function(e) NULL)
  if (is.null(n) || !nzchar(n)) cid else n
}

asesor_export_que_texto <- function(que, idioma = NULL)
  tr(paste0("niveles.asesor_export.que.", que), idioma = idioma %||% hd_idioma())

# The notice to the authorized person. list(asunto, html). Every text is
# rendered with its values first and escaped whole.
asesor_export_correo_html <- function(fila, empresa, idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k) tr(paste0("niveles.asesor_export.correo.", k), idioma = idioma, empresa = empresa,
                      nombre = fila$autorizado_nombre, folio = fila$folio, que = asesor_export_que_texto(fila$que, idioma),
                      desde = format(as.Date(fila$desde)), hasta = format(as.Date(fila$hasta)))
  cuerpo <- paste0(sprintf('<p style="margin:0 0 10px;">%s</p>', .email_esc(c(t("saludo"), t("texto"), t("espera")))),
                   collapse = "")
  cuerpo <- paste0(cuerpo, sprintf('<p style="margin:0;">%s</p>', .email_esc(t("no_fue"))))
  list(asunto = t("asunto"),
       html = .email_shell(cuerpo, idioma = idioma, titulo = .email_esc(t("titulo")), preheader = t("texto"),
                           footer = .email_footer_default("", idioma)))
}

# Sends the notice; TRUE only if it really left (never queued: the wait
# counts from it, so a queued notice would leave it uncounted).
asesor_export_avisar <- function(fila) {
  tryCatch({
    m <- asesor_export_correo_html(fila, .aex_nombre_cliente(fila$client_id))
    isTRUE(send_email(fila$autorizado_correo, m$asunto, m$html, queue_on_fail = FALSE))
  }, error = function(e) { message("[asesor_export] aviso no enviado: ", .aex_sin_llave(conditionMessage(e))); FALSE })
}

# Records that the notice of `folio` left at `ahora` (only once: a row that
# already has it keeps the first moment).
.aex_marcar_avisada <- function(folio, por, ahora) {
  modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
    i <- which(a$folio %in% folio & is.na(a$avisada_en))
    if (length(i)) a$avisada_en[i] <- as.POSIXct(ahora, tz = "UTC")
    a
  }, evento = list(usuario = por, modulo = "asesor_export", accion = "asesor_export_avisar", target_id = folio,
                   descripcion = tr("niveles.asesor_export.log.avisar", folio = folio, idioma = "es"),
                   home = .T87_CASA_STAFF))
}

# Registers one signed request. `autorizado_id`: the authorized person who
# signed, live in the client's register (read strictly here, again). A rule
# broken raises an asesor_export_error (nothing written); a failed read or
# write stop()s. Returns list(folio, avisada): avisada FALSE when the notice
# could not leave (the request is kept; the notice can be sent again).
asesor_export_subir <- function(cid, autorizado_id, pedido, bytes, por, ahora = Sys.time(),
                                avisar = asesor_export_avisar) {
  if (length(por) != 1L || is.na(por) || !nzchar(por)) .aex_error("sin_autor")
  r <- asesor_export_pdf_revisar(bytes)
  if (!is.null(r$error)) .aex_error(r$error)
  if (is.null(pedido) || !is.list(pedido) || is.null(pedido$que)) .aex_error("que")
  asesor_export_pdf_llave(cid, "EXP-0000-0000")   # the client id's rule, before anything is read
  v <- asesor_autorizados_vigentes(asesor_autorizados_leer(cid))
  a <- v[v$id %in% autorizado_id, , drop = FALSE]
  if (nrow(a) != 1L) .aex_error("no_vigente")
  ahora <- as.POSIXct(ahora, tz = "UTC")
  folio <- asesor_export_folio_siguiente(asesor_exportaciones_leer(), ahora)
  puesta <- FALSE
  for (k in 1:5) {
    llave <- asesor_export_pdf_llave(cid, folio)
    if (.aex_pdf_poner(bytes, llave)) { puesta <- TRUE; break }
    folio <- .aex_folio_mas_uno(folio)
  }
  if (!puesta) .aex_error("folio")
  fila <- .schema_asesor_exportaciones()[NA_integer_, , drop = FALSE]
  rownames(fila) <- NULL
  fila$id <- folio; fila$folio <- folio; fila$client_id <- cid
  fila$autorizado_id <- a$id; fila$autorizado_nombre <- a$nombre; fila$autorizado_correo <- a$correo
  fila$que <- pedido$que; fila$desde <- as.Date(pedido$desde); fila$hasta <- as.Date(pedido$hasta)
  fila$usuarios <- pedido$usuarios; fila$solicitud_llave <- llave; fila$solicitud_sha256 <- r$sha256
  fila$subida_por <- por; fila$subida_en <- ahora; fila$estado <- "recibida"
  fila$conversaciones_n <- NA_integer_; fila$notas_n <- NA_integer_
  modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(x) {
    if (folio %in% x$folio) .aex_error("folio")
    .hd_admin_agregar(x, fila)
  }, evento = list(usuario = por, modulo = "asesor_export", accion = "asesor_export_subir", target_id = folio,
                   descripcion = tr("niveles.asesor_export.log.subir", folio = folio, cliente = cid, idioma = "es"),
                   home = .T87_CASA_STAFF))
  avisada <- isTRUE(avisar(fila))
  if (avisada) .aex_marcar_avisada(folio, por, ahora)
  list(folio = folio, avisada = avisada)
}

# Sends again the notice of a received request whose notice did not leave.
# FALSE when it still does not leave; a request that already had its notice,
# or is no longer «recibida», raises "ya_avisada" / "no_recibida".
asesor_export_reavisar <- function(folio, por, ahora = Sys.time(), avisar = asesor_export_avisar) {
  d <- asesor_exportaciones_leer()
  f <- d[d$folio %in% folio, , drop = FALSE]
  if (nrow(f) != 1L || !identical(f$estado, "recibida")) .aex_error("no_recibida")
  if (!is.na(f$avisada_en)) .aex_error("ya_avisada")
  if (!isTRUE(avisar(f))) return(FALSE)
  .aex_marcar_avisada(folio, por, ahora)
  TRUE
}

# ── Part 3a: the wait, the approver's view of the PDF, rejecting ──────────────

# When the package may be sent: the notice's moment plus the wait (24 h, or
# what the top tier shortened it to, never under 4 h). NA while the notice
# has not left: the wait has not started.
asesor_export_listo_en <- function(fila) {
  av <- as.POSIXct(fila$avisada_en, tz = "UTC")
  h <- suppressWarnings(as.numeric(fila$espera_horas))
  h[is.na(h)] <- .asesor_export_espera_h()
  av + pmax(h, .asesor_export_espera_min_h()) * 3600
}

# The signed PDF's bytes, read from S3 and checked against the fingerprint
# taken when it was uploaded: "pdf_alterado" if they differ. A failed read
# stop()s with the key replaced by [pdf] (the viewer logs the message).
asesor_export_pdf_leer <- function(fila) {
  llave <- as.character(fila$solicitud_llave)[1]
  if (is.na(llave) || !nzchar(llave)) .aex_error("pdf_alterado")
  ultimo <- NULL
  for (intento in 1:3) {
    x <- tryCatch(aws.s3::get_object(object = llave, bucket = .s3_bucket()),
                  error = function(e) { ultimo <<- conditionMessage(e); NULL })
    if (is.raw(x)) break
    if (intento < 3) Sys.sleep(0.3)
  }
  if (!is.raw(x)) stop("[asesor_export] no se pudo leer el PDF", if (!is.null(ultimo)) paste0(": ", .aex_sin_llave(ultimo)), call. = FALSE)
  if (!identical(unclass(as.character(openssl::sha256(x))), as.character(fila$solicitud_sha256)[1])) .aex_error("pdf_alterado")
  x
}

# The one row of `folio` in a fresh strict read, which must still be
# «recibida»; "no_recibida" otherwise.
.aex_fila_recibida <- function(folio) {
  d <- asesor_exportaciones_leer()
  f <- d[d$folio %in% folio, , drop = FALSE]
  if (nrow(f) != 1L || !identical(f$estado, "recibida")) .aex_error("no_recibida")
  f
}
.aex_motivo <- function(motivo) {
  m <- trimws(as.character(motivo %||% "")[1])
  if (is.na(m) || nchar(m) < 5L || nchar(m) > 500L) .aex_error("motivo")
  m
}

# Shortens the wait of a received request whose notice left: to `horas`
# (whole hours, at least 4 and under what it is now), with a reason that is
# logged (asesor_export_acortar_espera). Re-checked inside the If-Match write.
asesor_export_acortar <- function(folio, horas, motivo, por, ahora = Sys.time()) {
  if (length(por) != 1L || is.na(por) || !nzchar(por)) .aex_error("sin_autor")
  h <- suppressWarnings(as.numeric(horas)[1])
  m <- .aex_motivo(motivo)
  f <- .aex_fila_recibida(folio)
  if (is.na(f$avisada_en)) .aex_error("sin_aviso")
  actual <- suppressWarnings(as.numeric(f$espera_horas)); if (is.na(actual)) actual <- .asesor_export_espera_h()
  if (is.na(h) || h != round(h) || h < .asesor_export_espera_min_h() || h >= actual) .aex_error("horas")
  modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
    i <- which(a$folio %in% folio)
    if (length(i) != 1L || !identical(a$estado[i], "recibida")) .aex_error("no_recibida")
    a$espera_horas[i] <- h; a$espera_acortada_por[i] <- por
    a$espera_acortada_en[i] <- as.POSIXct(ahora, tz = "UTC"); a$espera_motivo[i] <- m
    a
  }, evento = list(usuario = por, modulo = "asesor_export", accion = "asesor_export_acortar_espera", target_id = folio,
                   descripcion = tr("niveles.asesor_export.log.acortar", folio = folio, horas = h, motivo = m, idioma = "es"),
                   home = .T87_CASA_STAFF))
  invisible(TRUE)
}

# The e-mail that a request did not proceed (no details), to the address the
# request was registered with. list(asunto, html).
asesor_export_correo_rechazo_html <- function(fila, empresa, idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k) tr(paste0("niveles.asesor_export.correo_rechazo.", k), idioma = idioma, empresa = empresa,
                      nombre = fila$autorizado_nombre, folio = fila$folio)
  cuerpo <- paste0(sprintf('<p style="margin:0 0 10px;">%s</p>', .email_esc(c(t("saludo"), t("texto")))), collapse = "")
  list(asunto = t("asunto"),
       html = .email_shell(cuerpo, idioma = idioma, titulo = .email_esc(t("titulo")), preheader = t("texto"),
                           footer = .email_footer_default("", idioma)))
}
asesor_export_avisar_rechazo <- function(fila) {
  tryCatch({
    m <- asesor_export_correo_rechazo_html(fila, .aex_nombre_cliente(fila$client_id))
    isTRUE(send_email(fila$autorizado_correo, m$asunto, m$html))
  }, error = function(e) { message("[asesor_export] aviso de rechazo no enviado: ", .aex_sin_llave(conditionMessage(e))); FALSE })
}

# Rejects a received request, with a reason (logged, never in the e-mail).
# Nothing is sent but the e-mail that it did not proceed. Returns whether
# that e-mail left.
asesor_export_rechazar <- function(folio, motivo, por, ahora = Sys.time(), avisar = asesor_export_avisar_rechazo) {
  if (length(por) != 1L || is.na(por) || !nzchar(por)) .aex_error("sin_autor")
  m <- .aex_motivo(motivo)
  .aex_fila_recibida(folio)
  d <- modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
    i <- which(a$folio %in% folio)
    if (length(i) != 1L || !identical(a$estado[i], "recibida")) .aex_error("no_recibida")
    a$estado[i] <- "rechazada"; a$rechazada_por[i] <- por
    a$rechazada_en[i] <- as.POSIXct(ahora, tz = "UTC"); a$motivo[i] <- m
    a
  }, evento = list(usuario = por, modulo = "asesor_export", accion = "asesor_export_rechazar", target_id = folio,
                   descripcion = tr("niveles.asesor_export.log.rechazar", folio = folio, motivo = m, idioma = "es"),
                   home = .T87_CASA_STAFF))
  isTRUE(avisar(d[d$folio %in% folio, , drop = FALSE]))
}
