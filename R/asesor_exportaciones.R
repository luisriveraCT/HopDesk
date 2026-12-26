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

# ---- Part 3b: the package and its one e-mail --------------------------------
# Sending is approving: only after the wait, only by a top-tier staff member
# with can_approve_asesor_export (the screen asks for a fresh credential).
# The package is one Excel file built in memory and attached to ONE e-mail
# to the authorized person who signed, at the address in the register read
# at that moment (Luis, 2026-12-25: no file in S3, no download; only its
# SHA-256 is kept). If the file is over 25 MB nothing leaves (never half a
# package): Resend takes 40 MB per e-mail counting the Base64 encoding.

.asesor_export_archivo_max <- function() 25 * 1024^2

# The person a request goes to: the one who signed, if still live in the
# client's register now (strict read). "no_vigente" otherwise, also when
# someone else holds the designation.
asesor_export_destinatario <- function(cid, autorizado_id) {
  v <- asesor_autorizados_vigentes(asesor_autorizados_leer(cid))
  p <- v[v$id %in% autorizado_id, , drop = FALSE]
  if (nrow(p) != 1L || is.na(p$correo) || !nzchar(p$correo)) .aex_error("no_vigente")
  p
}

# A moment in `zona`, with the zone named (the package is read far from the
# screen that made it).
.aex_hora <- function(t, zona) {
  t <- as.POSIXct(t, tz = "UTC")
  attr(t, "tzone") <- zona
  out <- character(length(t))
  ok <- !is.na(t)
  if (any(ok)) out[ok] <- paste(col_fecha_hora("t")$valores(t[ok])$mostrar, zona)
  out
}
.aex_dia <- function(t, zona) as.Date(format(as.POSIXct(t, tz = "UTC"), "%Y-%m-%d", tz = zona))

# What the people of the request read from the advisor in the period, day by
# day in `zona`: the question and the answer as shown, never the coded copy
# sent to the API, its tools or its cost. A conversation lives in the UTC
# month it began: the month before `desde` is read too, and the one of the
# day after `hasta` (late on the last day in Mexico is already the next day
# in UTC). Strict reads.
asesor_export_conversaciones <- function(cid, desde, hasta, usuarios, zona = ZONA_OMISION) {
  desde <- as.Date(desde); hasta <- as.Date(hasta); tope <- hasta + 1L
  n <- (as.integer(format(tope, "%Y")) - as.integer(format(desde, "%Y"))) * 12L +
    as.integer(format(tope, "%m")) - as.integer(format(desde, "%m")) + 2L
  meses <- asesor_bitacora_meses(as.POSIXct(paste(tope, "12:00:00"), tz = "UTC"), n)
  quien <- if (identical(usuarios, "*")) NULL else strsplit(usuarios, ",", fixed = TRUE)[[1]]
  vacia <- data.frame(conversacion = character(), n = integer(), usuario = character(),
                      inicio = as.POSIXct(character(), tz = "UTC"), fin = as.POSIXct(character(), tz = "UTC"),
                      resultado = character(), pregunta = character(), respuesta = character(), stringsAsFactors = FALSE)
  partes <- list(vacia)
  for (mes in rev(meses)) {
    ix <- asesor_bitacora_indice_leer(cid, mes)
    dia <- .aex_dia(ix$fin, zona)
    ix <- ix[!is.na(dia) & dia >= desde & dia <= hasta & (is.null(quien) | ix$usuario %in% quien), , drop = FALSE]
    for (cv in unique(ix$conv_id)) {
      c1 <- asesor_bitacora_conversacion_leer(cid, mes, cv)
      c1 <- c1[c1$id %in% ix$id, , drop = FALSE]
      if (nrow(c1)) partes[[length(partes) + 1L]] <- data.frame(
        conversacion = c1$conv_id, n = as.integer(c1$n), usuario = c1$usuario, inicio = c1$inicio, fin = c1$fin,
        resultado = c1$resultado, pregunta = c1$pregunta, respuesta = c1$respuesta, stringsAsFactors = FALSE)
    }
  }
  d <- do.call(rbind, partes)
  d <- d[order(d$fin, d$conversacion, d$n), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# The client's context notes as of the end of the period, every version
# (the history): a deleted note keeps its row, without its text (the store
# already blanked it). Strict read.
asesor_export_notas <- function(cid, hasta, zona = ZONA_OMISION) {
  d <- asesor_contexto_leer(cid)
  d <- d[!is.na(d$creada_en) & .aex_dia(d$creada_en, zona) <= as.Date(hasta), , drop = FALSE]
  d <- d[order(d$nota_id, d$version), c("nota_id", "version", "tipo", "contraparte_ver", "frecuencia", "texto", "estado",
                                        "autor", "creada_en", "aprobador", "aprobada_en", "vigente_hasta",
                                        "retirada_por", "retirada_en", "motivo"), drop = FALSE]
  rownames(d) <- NULL
  d
}

# The Excel file, as raw bytes (a temporary file, deleted at once). Every
# sheet starts with who it was prepared for, the folio and the date; cells
# that a spreadsheet would run as a formula are neutralized.
asesor_export_excel <- function(fila, destinatario, conv, notas, zona = ZONA_OMISION, ahora = Sys.time(), idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k, ...) tr(paste0("niveles.asesor_export.excel.", k), idioma = idioma, ...)
  encabezado <- t("encabezado", nombre = destinatario$nombre, folio = fila$folio, fecha = .aex_hora(ahora, zona))
  wb <- openxlsx::createWorkbook()
  negrita <- openxlsx::createStyle(textDecoration = "bold")
  hoja <- function(nombre, datos) {
    openxlsx::addWorksheet(wb, nombre)
    openxlsx::writeData(wb, nombre, encabezado, startRow = 1L, startCol = 1L)
    openxlsx::addStyle(wb, nombre, negrita, rows = 1L, cols = 1L)
    openxlsx::writeData(wb, nombre, neutralizar_celdas(datos), startRow = 3L, headerStyle = negrita)
  }
  con_c <- fila$que %in% c("conversaciones", "ambas"); con_n <- fila$que %in% c("notas", "ambas")
  portada <- data.frame(dato = c(t("p.folio"), t("p.empresa"), t("p.persona"), t("p.que"), t("p.periodo"),
                                 t("p.usuarios"), t("p.zona"), t("p.conversaciones"), t("p.notas"), t("p.nota")),
                        valor = c(fila$folio, .aex_nombre_cliente(fila$client_id), destinatario$nombre,
                                  asesor_export_que_texto(fila$que, idioma),
                                  paste(format(as.Date(fila$desde)), "-", format(as.Date(fila$hasta))),
                                  if (identical(fila$usuarios, "*")) t("p.todos") else gsub(",", ", ", fila$usuarios, fixed = TRUE),
                                  zona,
                                  if (con_c) as.character(length(unique(conv$conversacion))) else "-",
                                  if (con_n) as.character(length(unique(notas$nota_id))) else "-",
                                  t("p.nota_texto")),
                        stringsAsFactors = FALSE)
  names(portada) <- c(t("p.col_dato"), t("p.col_valor"))
  hoja(t("hoja.portada"), portada)
  if (con_c) {
    v <- data.frame(conv$conversacion, conv$n, conv$usuario, .aex_hora(conv$inicio, zona), .aex_hora(conv$fin, zona),
                    conv$resultado, conv$pregunta, conv$respuesta, stringsAsFactors = FALSE)
    names(v) <- vapply(paste0("c.", c("conversacion", "n", "usuario", "inicio", "fin", "resultado", "pregunta", "respuesta")), t, "")
    hoja(t("hoja.conversaciones"), v)
  }
  if (con_n) {
    h <- function(x) .aex_hora(x, zona)
    v <- data.frame(notas$nota_id, notas$version, notas$tipo, notas$contraparte_ver, notas$frecuencia, notas$texto,
                    notas$estado, notas$autor, h(notas$creada_en), notas$aprobador, h(notas$aprobada_en),
                    h(notas$vigente_hasta), notas$retirada_por, h(notas$retirada_en), notas$motivo, stringsAsFactors = FALSE)
    names(v) <- vapply(paste0("n.", c("nota", "version", "tipo", "contraparte", "frecuencia", "texto", "estado", "autor",
                                 "creada_en", "aprobador", "aprobada_en", "vigente_hasta", "retirada_por", "retirada_en", "motivo")), t, "")
    hoja(t("hoja.notas"), v)
  }
  arch <- tempfile(fileext = ".xlsx")
  on.exit(unlink(arch), add = TRUE)
  openxlsx::saveWorkbook(wb, arch, overwrite = TRUE)
  readBin(arch, "raw", file.info(arch)$size)
}

# The e-mail that carries the package. list(asunto, html).
asesor_export_correo_envio_html <- function(fila, destinatario, empresa, idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k) tr(paste0("niveles.asesor_export.correo_envio.", k), idioma = idioma, empresa = empresa,
                      nombre = destinatario$nombre, folio = fila$folio, que = asesor_export_que_texto(fila$que, idioma),
                      desde = format(as.Date(fila$desde)), hasta = format(as.Date(fila$hasta)))
  cuerpo <- paste0(sprintf('<p style="margin:0 0 10px;">%s</p>', .email_esc(c(t("saludo"), t("texto"), t("adjunto")))),
                   collapse = "")
  cuerpo <- paste0(cuerpo, sprintf('<p style="margin:0;">%s</p>', .email_esc(t("no_fue"))))
  list(asunto = t("asunto"),
       html = .email_shell(cuerpo, idioma = idioma, titulo = .email_esc(t("titulo")), preheader = t("texto"),
                           footer = .email_footer_default("", idioma)))
}

# Approves and sends a received request whose wait is over. In order:
#   1. the request is «recibida», its notice left and its wait is over;
#   2. the person who signed is still live (register read now; their
#      address from it);
#   3. the package is built; over 25 MB: "archivo_grande", nothing written,
#      nothing sent;
#   4. If-Match: «recibida» -> «aprobada» (who, when; asesor_export_aprobar).
#      Two clicks at once: the second gets "no_recibida", so a folio leaves
#      once;
#   5. ONE e-mail with the file attached, never queued;
#   6. it left: «enviada» with the moment, the file's SHA-256 and what it
#      holds (asesor_export_enviar). It did not: back to «recibida», with the
#      reason logged (asesor_export_enviar_fallido), so it can be tried again.
# Returns list(ok, error): error is the e-mail service's reason when it did
# not leave. If it left but step 6 could not be written: "enviada_sin_registro".
asesor_export_enviar <- function(folio, por, ahora = Sys.time(), zona = ZONA_OMISION, enviar = send_email, idioma = NULL) {
  if (length(por) != 1L || is.na(por) || !nzchar(por)) .aex_error("sin_autor")
  f <- .aex_fila_recibida(folio)
  if (is.na(f$avisada_en)) .aex_error("sin_aviso")
  lista <- function(r) { l <- asesor_export_listo_en(r); !is.na(l) && as.POSIXct(ahora, tz = "UTC") >= l }
  if (!lista(f)) .aex_error("en_espera")
  dest <- asesor_export_destinatario(f$client_id, f$autorizado_id)
  con_c <- f$que %in% c("conversaciones", "ambas"); con_n <- f$que %in% c("notas", "ambas")
  conv  <- if (con_c) asesor_export_conversaciones(f$client_id, f$desde, f$hasta, f$usuarios, zona) else NULL
  notas <- if (con_n) asesor_export_notas(f$client_id, f$hasta, zona) else NULL
  bytes <- asesor_export_excel(f, dest, conv, notas, zona = zona, ahora = ahora, idioma = idioma)
  if (length(bytes) > .asesor_export_archivo_max()) .aex_error("archivo_grande")
  sha <- unclass(as.character(openssl::sha256(bytes)))
  n_c <- if (con_c) length(unique(conv$conversacion)) else 0L
  n_n <- if (con_n) length(unique(notas$nota_id)) else 0L

  ev <- function(accion, desc) list(usuario = por, modulo = "asesor_export", accion = accion, target_id = folio,
                                    descripcion = desc, home = .T87_CASA_STAFF)
  modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
    i <- which(a$folio %in% folio)
    if (length(i) != 1L || !identical(a$estado[i], "recibida")) .aex_error("no_recibida")
    if (!lista(a[i, , drop = FALSE])) .aex_error("en_espera")
    a$estado[i] <- "aprobada"; a$aprobada_por[i] <- por; a$aprobada_en[i] <- as.POSIXct(ahora, tz = "UTC")
    a
  }, evento = ev("asesor_export_aprobar", tr("niveles.asesor_export.log.aprobar", folio = folio, idioma = "es")))

  m <- asesor_export_correo_envio_html(f, dest, .aex_nombre_cliente(f$client_id), idioma = idioma)
  r <- tryCatch(enviar(dest$correo, m$asunto, m$html, queue_on_fail = FALSE,
                       adjuntos = list(list(nombre = paste0(folio, ".xlsx"), bytes = bytes))),
                error = function(e) structure(FALSE, error = .aex_sin_llave(conditionMessage(e))))
  if (!isTRUE(r)) {
    motivo <- email_error_of(r)
    modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
      i <- which(a$folio %in% folio & a$estado %in% "aprobada")
      a$estado[i] <- "recibida"; a$aprobada_por[i] <- NA_character_; a$aprobada_en[i] <- as.POSIXct(NA, tz = "UTC")
      a
    }, evento = ev("asesor_export_enviar_fallido",
                   tr("niveles.asesor_export.log.enviar_fallido", folio = folio, error = motivo, idioma = "es")))
    return(list(ok = FALSE, error = motivo))
  }
  hecho <- tryCatch({
    modificar_hd_admin(.asesor_export_llave(), .schema_asesor_exportaciones, function(a) {
      i <- which(a$folio %in% folio)
      a$estado[i] <- "enviada"; a$enviada_en[i] <- as.POSIXct(ahora, tz = "UTC"); a$archivo_sha256[i] <- sha
      a$conversaciones_n[i] <- as.integer(n_c); a$notas_n[i] <- as.integer(n_n)
      a
    }, evento = ev("asesor_export_enviar", tr("niveles.asesor_export.log.enviar", folio = folio, sha = sha, idioma = "es")))
    TRUE
  }, error = function(e) { message("[asesor_export] enviada sin registro: ", .aex_sin_llave(conditionMessage(e))); FALSE })
  if (!hecho) .aex_error("enviada_sin_registro")
  list(ok = TRUE, error = NULL)
}
