# =============================================================================
# R/asesor_autorizados.R -- the client's authorized person for the advisor's
# exports (E2_asesor_exportacion_paso0.md §1 and §5; export paso 1, part 1).
#
# Up to two people per client, registered by someone of the client with
# can_designate_asesor_receptor (by default its dev and admin tiers): name,
# position, e-mail and phone; no scanned documents. They need no HopDesk
# account. Stored in <cliente>/asesor/autorizados.rds, one row per
# designation. A new e-mail is a revocation and a new designation, so an
# old request can never point at a new address.
#
# Designating is protected by multifirma ("asesor_autorizado"): the screen
# calls multifirma_gancho() and, when the client protects it, the change
# waits for the signatures and multifirma applies it through
# multifirma_aplicador_asesor_autorizado(). Either way the write is
# modificar_asesor_autorizado_agregar(), and the e-mail to the person (with a copy to
# whoever designated them) goes out from there: when it is applied, never
# when it is proposed. Revoking is not protected and happens at once.
#
# Reads are strict: a failed read is never "nobody". Only function
# definitions here (no top-level constants): the Ajustes fixtures load R/
# by its definitions.
# =============================================================================

.asesor_autorizados_llave <- function() "asesor/autorizados.rds"
.asesor_autorizados_max <- function() 2L

.schema_asesor_autorizados <- function() data.frame(
  id = character(), nombre = character(), cargo = character(), correo = character(), telefono = character(),
  designada_por = character(), designada_en = as.POSIXct(character(), tz = "UTC"),
  revocada_por = character(), revocada_en = as.POSIXct(character(), tz = "UTC"),
  stringsAsFactors = FALSE)

# A rule broken: its code says which (tr("tablas.ajustes.asesor_autorizado.error.<code>")).
.aut_error <- function(codigo) stop(structure(class = c("asesor_autorizado_error", "error", "condition"),
                                              list(message = codigo, call = NULL)))

# Strict: a failed read stop()s; no file yet is no one.
asesor_autorizados_leer <- function(cid) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_autorizados_leer: sin client_id", call. = FALSE)
  leer_tabla_para_escribir(.asesor_autorizados_llave(), cid, .schema_asesor_autorizados)
}

asesor_autorizados_vigentes <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) return(.schema_asesor_autorizados())
  df[is.na(df$revocada_en), , drop = FALSE]
}

# A new designation from what was typed: list(fila, error). error is NULL or
# the code of the first field that is wrong; nothing is cut to fit.
asesor_autorizado_fila <- function(nombre, cargo, correo, telefono, por, ahora = Sys.time(), id = uuid::UUIDgenerate()) {
  limpio <- function(x) {
    x <- as.character(x %||% "")
    x <- if (length(x)) x[1] else ""
    if (is.na(x)) "" else trimws(gsub("[[:space:]]+", " ", gsub("[[:cntrl:]]", " ", x)))
  }
  nombre <- limpio(nombre); cargo <- limpio(cargo); correo <- tolower(limpio(correo)); telefono <- limpio(telefono)
  digitos <- gsub("[^0-9]", "", telefono)
  error <- if (nchar(nombre) < 3L || nchar(nombre) > 120L) "nombre"
    else if (nchar(cargo) < 2L || nchar(cargo) > 120L) "cargo"
    else if (nchar(correo) > 254L || !grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", correo)) "correo"
    else if (!grepl("^\\+?[0-9 ().-]+$", telefono) || nchar(digitos) < 7L || nchar(digitos) > 15L) "telefono"
    else if (length(por) != 1L || is.na(por) || !nzchar(por)) "sin_autor"
  fila <- data.frame(id = as.character(id), nombre = nombre, cargo = cargo, correo = correo, telefono = telefono,
                     designada_por = as.character(por %||% NA_character_)[1],
                     designada_en = as.POSIXct(ahora, tz = "UTC"),
                     revocada_por = NA_character_, revocada_en = as.POSIXct(NA, tz = "UTC"), stringsAsFactors = FALSE)
  list(fila = fila, error = error)
}

# Why `fila` cannot join the designations in force now (NULL if it can).
asesor_autorizado_cabe <- function(vigentes, fila) {
  if (nrow(vigentes) >= .asesor_autorizados_max()) return("tope")
  if (tolower(fila$correo) %in% tolower(vigentes$correo)) return("repetida")
  NULL
}

# Writes one designation (If-Match, on S3's current table) and then tells
# the person and whoever designated them. The rules are checked again on
# that table. The same id twice (a retry) writes and sends nothing more.
# Returns TRUE if it was new. A broken rule stop()s (asesor_autorizado_error).
modificar_asesor_autorizado_agregar <- function(cid, fila, evento = NULL, avisar = asesor_autorizado_avisar) {
  if (is.null(cid) || !nzchar(cid)) stop("modificar_asesor_autorizado_agregar: sin client_id", call. = FALSE)
  chk <- asesor_autorizado_fila(fila$nombre, fila$cargo, fila$correo, fila$telefono, fila$designada_por,
                                ahora = fila$designada_en, id = fila$id)
  if (!is.null(chk$error)) .aut_error(chk$error)
  nueva <- FALSE
  modificar_tabla_completa(.asesor_autorizados_llave(), cid, .schema_asesor_autorizados, function(df) {
    if (chk$fila$id %in% df$id) return(df)
    motivo <- asesor_autorizado_cabe(asesor_autorizados_vigentes(df), chk$fila)
    if (!is.null(motivo)) .aut_error(motivo)
    nueva <<- TRUE
    .hd_admin_agregar(df, chk$fila)
  }, evento = evento)
  if (nueva && is.function(avisar)) avisar(cid, chk$fila)
  invisible(nueva)
}

# Revokes one designation in force at once. Returns its row.
modificar_asesor_autorizado_revocar <- function(cid, id, por, evento = NULL, ahora = Sys.time()) {
  if (is.null(cid) || !nzchar(cid)) stop("modificar_asesor_autorizado_revocar: sin client_id", call. = FALSE)
  fila <- NULL
  modificar_tabla_completa(.asesor_autorizados_llave(), cid, .schema_asesor_autorizados, function(df) {
    i <- which(df$id %in% id & is.na(df$revocada_en))
    if (!length(i)) .aut_error("no_vigente")
    df$revocada_por[i] <- as.character(por)
    df$revocada_en[i] <- as.POSIXct(ahora, tz = "UTC")
    fila <<- df[i, , drop = FALSE]
    df
  }, evento = evento)
  fila
}

# ── E-mail (never blocks: a failed send is queued by send_email) ─────────────

.aut_nombre_cliente <- function(cid) {
  reg <- tryCatch(read_client_registry(), error = function(e) NULL)
  n <- if (is.data.frame(reg)) as.character(reg$display_name[match(cid, reg$client_id)]) else NA_character_
  if (length(n) != 1L || is.na(n) || !nzchar(n)) cid else n
}

asesor_autorizado_correo_html <- function(tipo, empresa, fila, idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k) tr(paste0("tablas.ajustes.asesor_autorizado.correo.", tipo, ".", k), empresa = empresa,
                      nombre = fila$nombre, correo = fila$correo, idioma = idioma)
  cuerpo <- sprintf('<p style="margin:0 0 10px;">%s</p><p style="margin:0;">%s</p>', .email_esc(t("texto")), .email_esc(t("nota")))
  list(asunto = t("asunto"),
       html = .email_shell(cuerpo, idioma = idioma, titulo = .email_esc(t("titulo")), preheader = t("texto"),
                           footer = .email_footer_default("", idioma)))
}

# To the person, at the address registered, and a copy to whoever
# designated them (their account's e-mail), if it is there.
asesor_autorizado_avisar <- function(cid, fila, usuarios = NULL) {
  tryCatch({
    empresa <- .aut_nombre_cliente(cid)
    m <- asesor_autorizado_correo_html("designada", empresa, fila)
    send_email(fila$correo, m$asunto, m$html)
    usuarios <- usuarios %||% tryCatch(auth_load_usuarios(client_id = cid), error = function(e) NULL)
    if (is.data.frame(usuarios) && all(c("username", "email") %in% names(usuarios))) {
      e <- trimws(as.character(usuarios$email[match(tolower(fila$designada_por), tolower(usuarios$username))]))
      if (length(e) == 1L && !is.na(e) && nzchar(e)) {
        c_ <- asesor_autorizado_correo_html("copia", empresa, fila)
        send_email(e, c_$asunto, c_$html)
      }
    }
    invisible(TRUE)
  }, error = function(e) { message("[asesor] correo de persona autorizada no enviado: ", conditionMessage(e)); invisible(FALSE) })
}

# ── Multifirma ──────────────────────────────────────────────────────────────

# The proposal's change (stored as JSON) back to a designation row.
.aut_fila_de_cambio <- function(cambio) {
  f <- cambio$fila
  v <- function(k) { x <- f[[k]]; if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]]) }
  en <- suppressWarnings(as.POSIXct(v("designada_en"), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"))
  data.frame(id = v("id"), nombre = v("nombre"), cargo = v("cargo"), correo = v("correo"), telefono = v("telefono"),
             designada_por = v("designada_por"), designada_en = en, revocada_por = NA_character_,
             revocada_en = as.POSIXct(NA, tz = "UTC"), stringsAsFactors = FALSE)
}
# A designation row as the change multifirma stores.
asesor_autorizado_cambio <- function(fila)
  list(fila = list(id = fila$id, nombre = fila$nombre, cargo = fila$cargo, correo = fila$correo, telefono = fila$telefono,
                   designada_por = fila$designada_por,
                   designada_en = format(as.POSIXct(fila$designada_en, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))

# Multifirma's applier for "asesor_autorizado". The fingerprint is the new
# designation's id with the designations in force: a revocation or another
# designation made while it was being signed makes the proposal expire.
multifirma_aplicador_asesor_autorizado <- function() list(
  objetivo_sha256 = function(cid, objetivo) {
    v <- asesor_autorizados_vigentes(asesor_autorizados_leer(cid))
    multifirma_sha256(list(nueva = as.character(objetivo), vigentes = sort(as.character(v$id))))
  },
  aplicar = function(cid, cambio, evento = NULL) {
    modificar_asesor_autorizado_agregar(cid, .aut_fila_de_cambio(cambio), evento = evento)
    invisible(TRUE)
  })

# What the signers read (screen and e-mail).
multifirma_resumen_asesor_autorizado <- function(cambio, objetivo) {
  f <- .aut_fila_de_cambio(cambio)
  tr("tablas.ajustes.multifirma.resumen.asesor_autorizado", nombre = f$nombre, cargo = f$cargo, correo = f$correo)
}
