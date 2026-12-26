# =============================================================================
# R/settings/settings_multifirma.R -- the «Multifirma» card in Ajustes.
# Screen over the core (R/multifirma.R): arm it, accept by signing, propose a
# change to the configuration, sign or reject a proposal, suspend one's own
# signature. It lists and signs any proposal, and applies it through
# multifirma_aplicador_<accion>() when that function exists.
# With quien_cambia = "nadie", a signer asks for a HopDesk intervention (case
# A: the same proposal, under the internal action "intervencion"; once M
# signers sign it, it becomes the request in hd-admin,
# R/multifirma_intervencion.R). The card lists the client's interventions
# and lets any signer object during the 72 h notice.
#
# Who sees it: a person in their OWN client session (never HopDesk staff,
# never a visit to another client), with can_manage_multifirma or listed as
# a signer. Everyone else: no button, no panel, no rows (the table's data is
# empty for them). Every observer checks again before writing.
#
# A signature is its own step: the password typed now (sesion_reautenticar(),
# the sign-in's own check and attempt limit). The 12 h fresh credential never
# signs. Or the passkey («huella»), with the "multifirma" purpose: the
# challenge carries the change's sha256 as its context
# (passkey_confirmar_multifirma()), so it signs that change only.
# =============================================================================

.mfc_puede_gestionar <- function(usuario)
  isTRUE(tryCatch(puede(usuario, "can_manage_multifirma"), error = function(e) FALSE))

.mfc_cid   <- function(shared) tryCatch(shared$effective_client_id(), error = function(e) NULL)
.mfc_login <- function(shared) .mf_usuario(tryCatch(shared$current_user(), error = function(e) NA_character_))

# The person is signed in to their own client: not staff, not visiting.
.mfc_sesion_propia <- function(shared) {
  info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
  if (is.null(info) || isTRUE(info$is_staff)) return(FALSE)
  if (!is.null(tryCatch(shared$jump_client_id(), error = function(e) NULL))) return(FALSE)
  casa <- tryCatch(shared$home_client_id(), error = function(e) NULL)
  cid  <- .mfc_cid(shared)
  !is.null(casa) && !is.null(cid) && identical(.mf_usuario(casa), .mf_usuario(cid))
}

multifirma_es_firmante <- function(cfg, usuario)
  length(usuario) == 1L && !is.na(usuario) && .mf_usuario(usuario) %in% .mf_usuario(cfg$firmantes$usuario)

# Pure: may this person see the card?
multifirma_ve_tarjeta <- function(propia, gestiona, firmante) isTRUE(propia) && (isTRUE(gestiona) || isTRUE(firmante))

# The session's view: list(ve, gestiona, firmante, cfg, error). A config that
# cannot be read: the card says so (error = TRUE) to whoever may manage it.
.mfc_vista <- function(shared) {
  no <- list(ve = FALSE, gestiona = FALSE, firmante = FALSE, cfg = NULL, error = FALSE)
  if (!.mfc_sesion_propia(shared)) return(no)
  cid <- .mfc_cid(shared)
  gestiona <- .mfc_puede_gestionar(tryCatch(shared$usuario(), error = function(e) NULL))
  cfg <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
  firmante <- !is.null(cfg) && multifirma_es_firmante(cfg, .mfc_login(shared))
  list(ve = multifirma_ve_tarjeta(TRUE, gestiona, firmante), gestiona = gestiona, firmante = firmante,
       cfg = cfg, error = is.null(cfg))
}

# The hub's button (NULL when the person may not see the card).
multifirma_boton_hub <- function(shared) {
  if (!isTRUE(.mfc_vista(shared)$ve)) return(NULL)
  actionButton("stg_btn_multifirma",
    tagList(icon("signature"), " ", tr("tablas.ajustes.multifirma.hub.boton")),
    class = "btn btn-sm btn-outline-secondary text-start w-100")
}

# ── Texts ────────────────────────────────────────────────────────────────────

multifirma_motivo_texto <- function(codigo) {
  clave <- paste0("tablas.ajustes.multifirma.motivo.", codigo)
  t <- tr(clave)
  if (identical(t, clave)) tr("tablas.ajustes.multifirma.motivo.otro", codigo = codigo) else t
}

.mfc_nombre_accion <- function(accion) tr(paste0("tablas.ajustes.multifirma.accion.", accion))

# The intervention's codes (R/multifirma_intervencion.R) have their own phrases.
multifirma_intervencion_motivo_texto <- function(codigo) {
  clave <- paste0("tablas.ajustes.multifirma.intervencion.motivo.", codigo)
  t <- tr(clave)
  if (identical(t, clave)) tr("tablas.ajustes.multifirma.motivo.otro", codigo = codigo) else t
}

# One line about a proposal. A module that adds an action can give its own
# multifirma_resumen_<accion>(cambio, objetivo); otherwise a generic line.
multifirma_resumen <- function(prop) {
  cambio <- tryCatch(jsonlite::fromJSON(prop$cambio, simplifyVector = TRUE), error = function(e) NULL)
  if (prop$accion %in% MULTIFIRMA_ACCIONES_CONFIG && !is.null(cambio)) return(.mfc_resumen_config(.mf_config_de_cambio(cambio)))
  propio <- get0(paste0("multifirma_resumen_", prop$accion), mode = "function")
  if (is.function(propio) && !is.null(cambio)) {
    r <- tryCatch(propio(cambio, prop$objetivo), error = function(e) NULL)
    if (is.character(r) && length(r) == 1L && !is.na(r)) return(r)
  }
  tr("tablas.ajustes.multifirma.resumen.generico", accion = .mfc_nombre_accion(prop$accion), objetivo = prop$objetivo %||% "")
}

.mfc_resumen_config <- function(cfg) {
  if (identical(cfg$estado, "apagada")) return(tr("tablas.ajustes.multifirma.resumen.apagar"))
  f <- cfg$firmantes
  oblig <- f$usuario[f$obligatorio %in% TRUE]
  tr("tablas.ajustes.multifirma.resumen.config", m = cfg$m, n = nrow(f), firmantes = paste(f$usuario, collapse = ", "),
     obligatorio = if (length(oblig)) oblig else tr("tablas.ajustes.multifirma.resumen.sin_obligatorio"),
     quien = tr(paste0("tablas.ajustes.multifirma.quien.", cfg$quien_cambia)))
}

# ── E-mail (never blocks: a failed send is queued by send_email) ─────────────

.mfc_correos <- function(usuarios, quienes) {
  if (!is.data.frame(usuarios) || !nrow(usuarios) || !"email" %in% names(usuarios)) return(character())
  u <- .mf_usuario(usuarios$username)
  e <- trimws(as.character(usuarios$email))
  vivo <- !(usuarios$activo %in% FALSE) & !(usuarios$deleted %in% TRUE)
  e <- e[vivo & u %in% .mf_usuario(quienes) & !is.na(e) & nzchar(e)]
  unique(tolower(e))
}

# `...`: the type's own parameters (the intervention's folio, its date).
multifirma_correo_html <- function(tipo, empresa, resumen, idioma = NULL, ...) {
  idioma <- idioma %||% tryCatch(hd_idioma(), error = function(e) "es")
  t <- function(k) tr(paste0("tablas.ajustes.multifirma.correo.", tipo, ".", k), empresa = empresa, resumen = resumen, ..., idioma = idioma)
  cuerpo <- sprintf('<p style="margin:0 0 10px;">%s</p><p style="margin:0;"><strong>%s</strong></p>',
                    .email_esc(t("texto")), .email_esc(resumen))
  list(asunto = t("asunto"),
       html = .email_shell(cuerpo, idioma = idioma, titulo = .email_esc(t("titulo")),
                           preheader = t("texto"), footer = .email_footer_default("", idioma)))
}

# The client's name as the registry has it; its id if it cannot be read.
.mfc_nombre_cliente <- function(cid) {
  reg <- tryCatch(read_client_registry(), error = function(e) NULL)
  i <- if (is.data.frame(reg) && "display_name" %in% names(reg)) match(.mf_usuario(cid), .mf_usuario(reg$client_id)) else NA
  n <- if (is.na(i)) NA_character_ else as.character(reg$display_name[i])
  if (is.na(n) || !nzchar(n)) cid else n
}

multifirma_avisar <- function(cid, quienes, tipo, resumen, usuarios = NULL) {
  tryCatch({
    usuarios <- usuarios %||% auth_load_usuarios(client_id = cid)
    correos <- .mfc_correos(usuarios, quienes)
    if (!length(correos)) return(invisible(0L))
    m <- multifirma_correo_html(tipo, .mfc_nombre_cliente(cid), resumen)
    for (c in correos) send_email(c, m$asunto, m$html)
    invisible(length(correos))
  }, error = function(e) { message("[multifirma] correo ", tipo, " no enviado: ", conditionMessage(e)); invisible(0L) })
}

# ── The HopDesk intervention: who hears of each step ─────────────────────────
# (INT_multifirma_paso0b.md §2.2-2.5) `fila`: the intervention's row.
#   int_pedida     the top tier's accounts (and a notice in hd-admin's center)
#   int_negada     whoever asked (a client signer, or the staff who uploaded B)
#   int_autorizada / int_reanudada / int_aplicada
#                  every signer, suspended too, and the client's accounts that
#                  manage the multifirma (dev and admin by default)
#   int_objetada   the top tier's accounts and the staff member with the key
# Never blocks: a failed send is queued by send_email; a failure here is logged.
.mfc_gestores <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(character())
  ok <- vapply(seq_len(nrow(usuarios)), function(i) {
    p <- permisos_resueltos(usuarios$tier[i], { x <- usuarios[["permisos"]][i] %||% NA; if (is.na(x)) "{}" else as.character(x) })
    isTRUE(p[["can_manage_multifirma"]])
  }, logical(1))
  .mf_usuario(usuarios$username[ok])
}
.mfc_hora_correo <- function(t) if (length(t) != 1L || is.na(t)) "" else format(t, "%Y-%m-%d %H:%M %Z", tz = ZONA_OMISION)

multifirma_intervencion_avisar <- function(fila, tipo, staff = NULL, usuarios = NULL) {
  tryCatch({
    cid <- fila$client_id
    staff <- staff %||% auth_load_usuarios(client_id = .HD_ADMIN_CID)
    usuarios <- usuarios %||% auth_load_usuarios(client_id = cid)
    tope <- .mf_usuario(staff$username[vapply(as.character(staff$tier), nivel_es_tope, logical(1))])
    firmantes <- tryCatch(.mf_usuario(multifirma_leer(cid)$firmantes$usuario), error = function(e) character())
    correos <- switch(tipo,
      int_pedida   = .mfc_correos(staff, tope),
      int_negada   = if (identical(fila$caso, "A")) .mfc_correos(usuarios, fila$pedida_por) else .mfc_correos(staff, fila$pedida_por),
      int_objetada = .mfc_correos(staff, c(tope, fila$grantee)),
      .mfc_correos(usuarios, c(firmantes, .mfc_gestores(usuarios))))
    cambio <- tryCatch(jsonlite::fromJSON(fila$cambio, simplifyVector = TRUE), error = function(e) NULL)
    resumen <- if (is.null(cambio)) "" else .mfc_resumen_config(.mf_config_de_cambio(cambio))
    empresa <- .mfc_nombre_cliente(cid)
    respaldo <- tr(paste0("tablas.ajustes.multifirma.intervencion.caso.", tolower(fila$caso)))
    if (identical(tipo, "int_pedida"))
      append_hd_notification(type = "multifirma_intervencion", client_id = .HD_ADMIN_CID,
        message_text = tr("tablas.ajustes.multifirma.intervencion.aviso_hd", idioma = "es", empresa = empresa, folio = fila$folio),
        metadata = list(folio = fila$folio, client_id = cid, caso = fila$caso))
    if (!length(correos)) return(invisible(0L))
    m <- multifirma_correo_html(tipo, empresa, resumen, folio = fila$folio, respaldo = respaldo,
                                fecha = .mfc_hora_correo(fila$aviso_hasta), motivo = fila$motivo %||% "")
    for (c in correos) send_email(c, m$asunto, m$html)
    invisible(length(correos))
  }, error = function(e) { message("[multifirma] aviso ", tipo, " de la intervención no enviado: ", conditionMessage(e)); invisible(0L) })
}

# The intervention's log goes in both classes (§5): the write's event stays
# where the file is (hd-admin); this copies the line to the client's log
# (signed hd-staff:<code> when staff acted, T87). Never blocks.
multifirma_intervencion_registro_cliente <- function(cid, ev) {
  if (!is.list(ev) || is.null(cid)) return(invisible(FALSE))
  tryCatch({
    log_action(user = ev$usuario %||% "sistema", module = ev$modulo %||% "multifirma", action = ev$accion,
               description = ev$descripcion %||% "", metadata = ev$metadata, client_id = cid,
               viewer_home_client_id = ev$home %||% cid)
    invisible(TRUE)
  }, error = function(e) { message("[multifirma] registro en el cliente no escrito: ", conditionMessage(e)); invisible(FALSE) })
}

# ── Applying a proposal of another module ────────────────────────────────────
# The module gives multifirma_aplicador_<accion>(): list(objetivo_sha256 =
# function(cid, objetivo), aplicar = function(cid, cambio, evento = NULL)). Without it the
# proposal waits, signed, until the module is there.
modificar_multifirma_aplicar_lista <- function(cid, propuesta_id, accion, objetivo, ahora = Sys.time(), evento = NULL) {
  if (accion %in% MULTIFIRMA_ACCIONES_CONFIG) return(modificar_multifirma_aplicar(cid, propuesta_id, ahora = ahora, evento = evento))
  ap <- get0(paste0("multifirma_aplicador_", accion), mode = "function")
  if (!is.function(ap)) return(.mf_res(FALSE, "sin_aplicador"))
  a <- ap()
  actual <- tryCatch(a$objetivo_sha256(cid, objetivo), error = function(e) NA_character_)
  modificar_multifirma_aplicar(cid, propuesta_id, actual, function(cambio, parte) a$aplicar(cid, cambio, evento = parte),
                               ahora = ahora, evento = evento)
}

# ── The hook a module calls before a protected write ─────────────────────────
# Returns "libre" (the module writes as always), "propuesta" (saved as a
# proposal; the module writes nothing) or "error" (nothing saved; the person
# was told why). The module gives multifirma_aplicador_<accion>() and,
# optionally, multifirma_resumen_<accion>(cambio, objetivo). The change is
# stored as JSON: the summary and the apply both see it after that round trip.
# HopDesk Staff (a visit or "ver como") never proposes: only the client
# does. The one exception is `staff = TRUE` (an unlock, which only the
# principal tier does): it proposes in the client `cid`, whose signers sign.
multifirma_gancho <- function(shared, accion, objetivo, cambio, cid = .mfc_cid(shared), staff = FALSE,
                              ahora = Sys.time(), session = shiny::getDefaultReactiveDomain()) {
  est <- if (is.null(cid) || !nzchar(cid)) "error" else multifirma_estado_accion(cid, accion)
  if (identical(est, "libre")) return("libre")
  nota <- function(texto, tipo = "warning") { showNotification(texto, type = tipo, duration = 7); "error" }
  if (!identical(est, "protegida")) return(nota(tr("tablas.ajustes.multifirma.lectura_fallida")))
  if (!isTRUE(staff) && !.mfc_sesion_propia(shared)) return(nota(tr("tablas.ajustes.multifirma.motivo.solo_cliente")))
  ap <- get0(paste0("multifirma_aplicador_", accion), mode = "function")
  if (!is.function(ap)) return(nota(multifirma_motivo_texto("sin_objetivo")))
  huella <- tryCatch(ap()$objetivo_sha256(cid, objetivo), error = function(e) NA_character_)
  if (is.na(huella) || !nzchar(huella)) return(nota(multifirma_motivo_texto("error_leer")))
  texto <- as.character(jsonlite::toJSON(cambio, auto_unbox = TRUE, digits = NA, na = "null", null = "null", dataframe = "rows"))
  resumen <- multifirma_resumen(list(accion = accion, objetivo = objetivo, cambio = texto))
  login <- .mfc_login(shared)
  usuarios <- tryCatch(auth_load_usuarios(client_id = cid), error = function(e) NULL)
  ev <- list(usuario = login, modulo = "multifirma", accion = "multifirma_proponer",
             descripcion = tr("tablas.ajustes.multifirma.log.proponer", idioma = "es", resumen = resumen),
             metadata = list(accion = accion, objetivo = as.character(objetivo)),
             home = tryCatch(shared$home_client_id(), error = function(e) NULL))
  r <- tryCatch(modificar_multifirma_proponer(cid, accion, objetivo, cambio, objetivo_sha256 = huella, por = login,
                                              ahora = ahora, usuarios = usuarios, evento = ev),
                error = function(e) .mf_res(FALSE, "error_guardar"))
  if (!isTRUE(r$ok)) return(nota(multifirma_motivo_texto(r$motivo %||% "otro")))
  cfg <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
  firmantes <- if (is.null(cfg)) character() else .mf_usuario(cfg$firmantes$usuario)
  multifirma_avisar(cid, firmantes, "por_firmar", resumen, usuarios)
  showNotification(tr("tablas.ajustes.multifirma.aviso.propuesta_faltan", faltan = if (is.null(cfg)) "" else cfg$m),
                   type = "message", duration = 7)
  # Whoever proposes and signs: the proposal counts as their signature, with the same step.
  firmar <- tryCatch(session$userData$multifirma_firmar, error = function(e) NULL)
  if (login %in% firmantes && is.function(firmar)) firmar(r$id, resumen, r$cambio_sha256)
  "propuesta"
}

# Niveles' hook for one account. antes / despues: its row before and after
# (NULL = none); config: the client's tier settings. A failed read of the
# multifirma stops only a change that would need signatures if the account
# were a signer.
multifirma_gancho_usuario <- function(shared, cid, antes, despues, cambio, config = NULL) {
  usuario <- .mf_usuario((if (is.null(despues)) antes else despues)[["username"]][[1]])
  cfg <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
  if (!is.null(cfg) && !multifirma_protege(cfg, "usuarios")) return("libre")
  firmantes <- if (is.null(cfg)) usuario else cfg$firmantes$usuario
  if (!multifirma_usuario_requiere(antes, despues, firmantes, config)) return("libre")
  multifirma_gancho(shared, "usuarios", usuario, cambio, cid = cid)
}

# ── Panel ────────────────────────────────────────────────────────────────────

.mfc_columnas <- function() list(
  col_texto("resumen", "tablas.ajustes.multifirma.col.resumen"),
  col_texto("accion_nombre", "tablas.ajustes.multifirma.col.accion"),
  col_texto("propuesta_por", "tablas.ajustes.multifirma.col.propuesta_por"),
  col_texto("firmas_txt", "tablas.ajustes.multifirma.col.firmas"),
  col_fecha_hora("vence_en", "tablas.ajustes.multifirma.col.vence"),
  col_insignia("estado", "tablas.ajustes.multifirma.col.estado", mapa = list(
    pendiente = list(texto = "tablas.ajustes.multifirma.estado_prop.pendiente", tono = "aviso"),
    aplicando = list(texto = "tablas.ajustes.multifirma.estado_prop.aplicando", tono = "aviso"),
    aplicada  = list(texto = "tablas.ajustes.multifirma.estado_prop.aplicada",  tono = "exito"),
    rechazada = list(texto = "tablas.ajustes.multifirma.estado_prop.rechazada", tono = "peligro"),
    vencida   = list(texto = "tablas.ajustes.multifirma.estado_prop.vencida",   tono = "neutro"),
    caducada  = list(texto = "tablas.ajustes.multifirma.estado_prop.caducada",  tono = "neutro")))
)

# The client's interventions (folio, the change, the case, when it applies).
.mfc_columnas_int <- function() list(
  col_texto("folio", "tablas.ajustes.multifirma.intervencion.col.folio"),
  col_texto("resumen", "tablas.ajustes.multifirma.col.resumen"),
  col_texto("caso_txt", "tablas.ajustes.multifirma.intervencion.col.caso"),
  col_fecha_hora("pedida_en", "tablas.ajustes.multifirma.intervencion.col.pedida"),
  col_fecha_hora("aviso_hasta", "tablas.ajustes.multifirma.intervencion.col.aplica"),
  col_insignia("estado", "tablas.ajustes.multifirma.col.estado", mapa = list(
    pedida     = list(texto = "tablas.ajustes.multifirma.intervencion.estado.pedida",     tono = "aviso"),
    autorizada = list(texto = "tablas.ajustes.multifirma.intervencion.estado.autorizada", tono = "aviso"),
    objetada   = list(texto = "tablas.ajustes.multifirma.intervencion.estado.objetada",   tono = "peligro"),
    aplicada   = list(texto = "tablas.ajustes.multifirma.intervencion.estado.aplicada",   tono = "exito"),
    negada     = list(texto = "tablas.ajustes.multifirma.intervencion.estado.negada",     tono = "peligro"),
    revocada   = list(texto = "tablas.ajustes.multifirma.intervencion.estado.revocada",   tono = "neutro"),
    cancelada  = list(texto = "tablas.ajustes.multifirma.intervencion.estado.cancelada",  tono = "neutro"),
    vencida    = list(texto = "tablas.ajustes.multifirma.intervencion.estado.vencida",    tono = "neutro")))
)

multifirma_intervencion_filas <- function(df) {
  vacia <- data.frame(id = character(), folio = character(), resumen = character(), caso_txt = character(),
                      pedida_en = as.POSIXct(character(), tz = "UTC"), aviso_hasta = as.POSIXct(character(), tz = "UTC"),
                      estado = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(df) || !nrow(df)) return(vacia)
  df <- df[order(df$pedida_en, decreasing = TRUE), , drop = FALSE]   # the newest first
  resumen <- vapply(df$cambio, function(x) {
    c <- tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) NULL)
    if (is.null(c)) "" else .mfc_resumen_config(.mf_config_de_cambio(c))
  }, character(1), USE.NAMES = FALSE)
  data.frame(id = df$id, folio = df$folio, resumen = resumen,
             caso_txt = vapply(df$caso, function(k) tr(paste0("tablas.ajustes.multifirma.intervencion.caso.", tolower(k))), character(1), USE.NAMES = FALSE),
             pedida_en = df$pedida_en, aviso_hasta = df$aviso_hasta, estado = df$estado, stringsAsFactors = FALSE)
}

# The accounts that may sign, named "Name (user)" for the form's choices.
multifirma_elegibles_nombrados <- function(usuarios) {
  u <- multifirma_elegibles(usuarios)
  if (!length(u)) return(character())
  nombres <- as.character(usuarios[["display_name"]] %||% rep(NA, nrow(usuarios)))[match(u, .mf_usuario(usuarios$username))]
  stats::setNames(u, ifelse(is.na(nombres) | !nzchar(nombres), u, sprintf("%s (%s)", nombres, u)))
}

# The form's values as a configuration (the change of a proposal or an
# intervention). `previos`: the current signers, whose acceptance and
# suspension carry over.
multifirma_config_del_form <- function(firmantes, m, obligatorio, acciones, quien, apagar, previos) {
  u <- .mf_usuario(firmantes %||% character())
  list(estado = if (isTRUE(apagar)) "apagada" else "encendida",
       m = as.integer(m %||% NA), acciones = as.character(acciones %||% character()),
       quien_cambia = as.character(quien),
       firmantes = data.frame(usuario = u, obligatorio = u %in% .mf_usuario(obligatorio %||% ""),
                              acepto_en = previos$acepto_en[match(u, .mf_usuario(previos$usuario))],
                              suspendido_en = previos$suspendido_en[match(u, .mf_usuario(previos$usuario))],
                              stringsAsFactors = FALSE))
}

multifirma_filas <- function(props, cfg) {
  vacia <- data.frame(id = character(), resumen = character(), accion_nombre = character(), propuesta_por = character(),
                      firmas_txt = character(), vence_en = as.POSIXct(character(), tz = "UTC"), estado = character(),
                      propuesta_en = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  if (!is.data.frame(props) || !nrow(props)) return(vacia)
  props <- props[order(props$propuesta_en, decreasing = TRUE), , drop = FALSE]   # the newest first
  firmas <- vapply(seq_len(nrow(props)), function(i) {
    f <- .mf_de_json_filas(props$firmas[i], .mf_firmas_vacias())
    if (is.null(cfg) || !identical(cfg$estado, "encendida")) return(as.character(nrow(f)))
    tr("tablas.ajustes.multifirma.firmas_de", n = length(multifirma_conteo(cfg, f)$validas), m = cfg$m)
  }, character(1))
  data.frame(id = props$id,
             resumen = vapply(seq_len(nrow(props)), function(i) multifirma_resumen(props[i, , drop = FALSE]), character(1)),
             accion_nombre = vapply(props$accion, .mfc_nombre_accion, character(1), USE.NAMES = FALSE),
             propuesta_por = props$propuesta_por, firmas_txt = firmas,
             vence_en = props$vence_en,
             estado = props$estado, propuesta_en = props$propuesta_en, stringsAsFactors = FALSE)
}

.mfc_panel_ui <- function() tagList(
  tags$h6(class = "fw-semibold mb-1", tr("tablas.ajustes.multifirma.titulo")),
  tags$p(class = "small text-muted mb-2", tr("tablas.ajustes.multifirma.ayuda")),
  uiOutput("mfc_estado"),
  uiOutput("mfc_propuestas_bloque"),
  uiOutput("mfc_intervenciones_bloque")
)

# The configuration form. `ns`: the input ids' namespace (the staff screen's
# case B upload uses this same form inside its module).
.mfc_form_config <- function(elegibles, cfg = NULL, con_quien = FALSE, ns = function(x) x) {
  sel <- if (is.null(cfg)) character() else cfg$firmantes$usuario
  oblig <- if (is.null(cfg)) "" else (cfg$firmantes$usuario[cfg$firmantes$obligatorio %in% TRUE][1] %||% "")
  acciones <- setdiff(MULTIFIRMA_ACCIONES, "multifirma")
  tagList(
    selectizeInput(ns("mfc_firmantes"), tr("tablas.ajustes.multifirma.form.firmantes"), choices = elegibles, selected = sel,
                   multiple = TRUE, width = "100%", options = list(maxItems = MULTIFIRMA_REGLAS$max_firmantes)),
    div(class = "d-flex flex-wrap gap-2",
      selectInput(ns("mfc_m"), tr("tablas.ajustes.multifirma.form.m"), choices = seq(MULTIFIRMA_REGLAS$min_m, MULTIFIRMA_REGLAS$max_firmantes - 1L),
                  selected = if (is.null(cfg) || is.na(cfg$m)) MULTIFIRMA_REGLAS$min_m else cfg$m, width = "160px"),
      selectInput(ns("mfc_obligatorio"), tr("tablas.ajustes.multifirma.form.obligatorio"),
                  choices = c(stats::setNames("", tr("tablas.ajustes.multifirma.form.sin_obligatorio")), elegibles),
                  selected = oblig, width = "240px")),
    checkboxGroupInput(ns("mfc_acciones"), tr("tablas.ajustes.multifirma.form.acciones"),
                       choices = stats::setNames(acciones, vapply(acciones, .mfc_nombre_accion, character(1))),
                       selected = if (is.null(cfg)) acciones else intersect(cfg$acciones, acciones)),
    if (con_quien) radioButtons(ns("mfc_quien"), tr("tablas.ajustes.multifirma.form.quien"),
                                choices = stats::setNames(MULTIFIRMA_QUIEN_CAMBIA, vapply(MULTIFIRMA_QUIEN_CAMBIA,
                                  function(q) tr(paste0("tablas.ajustes.multifirma.quien.", q)), character(1))),
                                selected = cfg$quien_cambia %||% "firmantes"),
    if (con_quien) checkboxInput(ns("mfc_apagar"), tr("tablas.ajustes.multifirma.form.apagar"), value = FALSE),
    tags$p(class = "small text-muted mb-0", tr("tablas.ajustes.multifirma.form.regla",
                                               min = MULTIFIRMA_REGLAS$min_firmantes, max = MULTIFIRMA_REGLAS$max_firmantes))
  )
}

# Signing: the password typed now. `resumen` says what is being signed.
.mfc_modal_firma <- function(titulo, resumen, con_huella = FALSE) hd_modal(
  titulo = tagList(icon("signature"), " ", titulo),
  easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
  tags$p(class = "mb-2", tags$strong(resumen)),
  if (con_huella) div(class = "hd-passkey-boton mb-2",
    actionButton("mfc_huella", tagList(icon("fingerprint"), " ", tr("tablas.ajustes.multifirma.firma.huella")),
                 class = "btn btn-sm btn-outline-primary")),
  tags$p(class = "small text-muted", tr("tablas.ajustes.multifirma.firma.ayuda")),
  passwordInput("mfc_pwd", tr("tablas.ajustes.multifirma.firma.contrasena"), width = "100%"),
  div(class = "d-flex gap-2 justify-content-end mt-2",
    actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
    actionButton("mfc_firma_ok", tagList(icon("signature"), " ", tr("tablas.ajustes.multifirma.firma.boton")), class = "btn btn-sm btn-primary"))
)

settings_multifirma_observer <- function(input, output, session, shared) {
  version   <- reactiveVal(0L)
  pendiente <- reactiveVal(NULL)   # what the open signing dialog signs: list(tipo, id, resumen)
  refrescar <- function() version(version() + 1L)

  vista <- reactive({ version(); .mfc_vista(shared) })
  cid_de <- function() .mfc_cid(shared)
  login_de <- function() .mfc_login(shared)

  evento <- function(accion, descripcion, metadata = list())
    list(usuario = login_de(), modulo = "multifirma", accion = accion, descripcion = descripcion,
         metadata = metadata, home = tryCatch(shared$home_client_id(), error = function(e) NULL))
  avisar <- function(r) {
    if (isTRUE(r$ok)) return(TRUE)
    showNotification(multifirma_motivo_texto(r$motivo %||% "otro"), type = "warning", duration = 6)
    FALSE
  }
  # Every write goes through here: own session and the right role, again.
  permitido <- function(rol = c("ver", "gestiona", "firmante")) {
    rol <- match.arg(rol)
    v <- .mfc_vista(shared)
    ok <- switch(rol, ver = v$ve, gestiona = v$ve && v$gestiona, firmante = v$ve && v$firmante)
    if (!isTRUE(ok)) showNotification(tr("tablas.ajustes.multifirma.motivo.sin_acceso"), type = "warning", duration = 5)
    isTRUE(ok)
  }
  usuarios_de <- function() tryCatch(auth_load_usuarios(client_id = cid_de()), error = function(e) NULL)
  elegibles <- function(usuarios) multifirma_elegibles_nombrados(usuarios)
  firmantes_de <- function(cfg) .mf_usuario(cfg$firmantes$usuario)

  props <- reactive({
    version()
    v <- vista()
    if (!isTRUE(v$ve) || is.null(v$cfg)) return(NULL)
    tryCatch(multifirma_propuestas_leer(cid_de()), error = function(e) NULL)
  })
  filas <- reactive({
    v <- vista()
    if (!isTRUE(v$ve)) return(multifirma_filas(NULL, NULL))
    multifirma_filas(props(), v$cfg)
  })
  t_prop <- hd_table_server("mfc_propuestas_t", tabla = "multifirma_propuestas", datos = filas,
                            columnas = .mfc_columnas(), piezas = c("sel_fila", "buscar"),
                            vacio = "tablas.ajustes.multifirma.propuestas.vacio")
  # The client's interventions. A read that fails says so; it is never an empty list.
  intervenciones <- reactive({
    version()
    v <- vista()
    if (!isTRUE(v$ve) || is.null(v$cfg)) return(list(df = NULL, error = FALSE))
    tryCatch(list(df = multifirma_intervenciones_de(cid_de()), error = FALSE),
             error = function(e) list(df = NULL, error = TRUE))
  })
  filas_int <- reactive(multifirma_intervencion_filas(if (isTRUE(vista()$ve)) intervenciones()$df))
  t_int <- hd_table_server("mfc_intervenciones_t", tabla = "multifirma_intervenciones", datos = filas_int,
                           columnas = .mfc_columnas_int(), piezas = c("sel_fila", "buscar"),
                           vacio = "tablas.ajustes.multifirma.intervencion.vacio")
  abierta <- function() any(intervenciones()$df$estado %in% MULTIFIRMA_INTERVENCION_ABIERTAS)
  int_seleccionada <- function() {
    d <- intervenciones()$df; id <- t_int$seleccion()
    if (!is.data.frame(d) || !length(id)) return(NULL)
    i <- match(id[1], d$id)
    if (is.na(i)) NULL else d[i, , drop = FALSE]
  }
  seleccionada <- function() {
    p <- props(); id <- t_prop$seleccion()
    if (!is.data.frame(p) || !length(id)) return(NULL)
    i <- match(id[1], p$id)
    if (is.na(i)) NULL else p[i, , drop = FALSE]
  }

  observeEvent(input$stg_btn_multifirma, {
    if (!isTRUE(.mfc_vista(shared)$ve)) return()   # silent: the button was never drawn for them
    refrescar()
    output$settings_panel <- renderUI({ if (isTRUE(.mfc_vista(shared)$ve)) .mfc_panel_ui() })
  }, ignoreInit = TRUE)

  output$mfc_estado <- renderUI({
    v <- vista()
    if (!isTRUE(v$ve)) return(NULL)
    if (isTRUE(v$error)) return(tags$div(class = "alert alert-warning py-1 px-2 small", tr("tablas.ajustes.multifirma.lectura_fallida")))
    cfg <- v$cfg; login <- login_de()
    if (identical(cfg$estado, "apagada")) {
      if (!v$gestiona) return(tags$p(class = "small", tr("tablas.ajustes.multifirma.estado.apagada")))
      return(tagList(
        tags$p(class = "small", tr("tablas.ajustes.multifirma.estado.apagada_armar")),
        .mfc_form_config(elegibles(usuarios_de())),
        actionButton("mfc_armar", tagList(icon("play"), " ", tr("tablas.ajustes.multifirma.boton.armar")), class = "btn btn-sm btn-primary mt-2")))
    }
    f <- cfg$firmantes
    lista_firmantes <- tags$ul(class = "small mb-2", lapply(seq_len(nrow(f)), function(i) tags$li(
      f$usuario[i],
      if (isTRUE(f$obligatorio[i])) tags$span(class = "badge bg-secondary ms-1", tr("tablas.ajustes.multifirma.obligatorio")),
      if (identical(cfg$estado, "armando"))
        tags$span(class = "ms-1 text-muted", if (is.na(f$acepto_en[i])) tr("tablas.ajustes.multifirma.falta_aceptar") else tr("tablas.ajustes.multifirma.acepto")),
      if (!is.na(f$suspendido_en[i])) tags$span(class = "ms-1 text-danger", tr("tablas.ajustes.multifirma.suspendido")))))
    if (identical(cfg$estado, "armando")) {
      i <- match(login, .mf_usuario(f$usuario))
      return(tagList(
        tags$p(class = "small", tr("tablas.ajustes.multifirma.estado.armando", m = cfg$m, n = nrow(f),
                                   vence = format(cfg$armado_vence_en, "%Y-%m-%d", tz = zona_navegador()))),
        lista_firmantes,
        div(class = "d-flex gap-2",
          if (!is.na(i) && is.na(f$acepto_en[i]))
            actionButton("mfc_aceptar", tagList(icon("signature"), " ", tr("tablas.ajustes.multifirma.boton.aceptar")), class = "btn btn-sm btn-primary"),
          actionButton("mfc_cancelar_armado", tr("tablas.ajustes.multifirma.boton.cancelar_armado"), class = "btn btn-sm btn-outline-danger"))))
    }
    tagList(
      tags$p(class = "small", tr("tablas.ajustes.multifirma.estado.encendida", m = cfg$m, n = nrow(f),
                                 quien = tr(paste0("tablas.ajustes.multifirma.quien.", cfg$quien_cambia)))),
      if (!multifirma_alcanzable(cfg)) tags$div(class = "alert alert-warning py-1 px-2 small", tr("tablas.ajustes.multifirma.no_alcanzable")),
      lista_firmantes,
      div(class = "d-flex flex-wrap gap-2",
        if (v$gestiona && identical(cfg$quien_cambia, "firmantes"))
          actionButton("mfc_proponer", tagList(icon("pen"), " ", tr("tablas.ajustes.multifirma.boton.proponer")), class = "btn btn-sm btn-outline-primary"),
        if (identical(cfg$quien_cambia, "nadie")) tags$span(class = "small text-muted", tr("tablas.ajustes.multifirma.nadie_ayuda")),
        if (identical(cfg$quien_cambia, "nadie") && v$firmante && multifirma_alcanzable(cfg))
          actionButton("mfc_intervencion", tagList(icon("life-ring"), " ", tr("tablas.ajustes.multifirma.boton.intervencion")),
                       class = "btn btn-sm btn-outline-primary"),
        if (v$firmante && login %in% .mf_vigentes(cfg))
          actionButton("mfc_suspender", tr("tablas.ajustes.multifirma.boton.suspender"), class = "btn btn-sm btn-outline-danger")),
      # Who asks for an intervention: a signer with M signatures (case A), or
      # the legal representative's signed PDF when M can no longer sign (case B).
      if (identical(cfg$quien_cambia, "nadie"))
        tags$p(class = "small text-muted mt-2 mb-0", tr(
          if (!multifirma_alcanzable(cfg)) "tablas.ajustes.multifirma.intervencion.solo_b"
          else if (v$firmante) "tablas.ajustes.multifirma.intervencion.ayuda_a"
          else "tablas.ajustes.multifirma.intervencion.quien_pide", m = cfg$m)))
  })

  output$mfc_propuestas_bloque <- renderUI({
    v <- vista()
    if (!isTRUE(v$ve) || is.null(v$cfg) || identical(v$cfg$estado, "apagada")) return(NULL)
    tagList(
      tags$h6(class = "fw-semibold mt-3 mb-1", tr("tablas.ajustes.multifirma.propuestas.titulo")),
      hd_table_ui("mfc_propuestas_t", alto = "32vh"),
      uiOutput("mfc_detalle"),
      if (v$firmante) div(class = "d-flex gap-2 mt-2",
        actionButton("mfc_firmar", tagList(icon("signature"), " ", tr("tablas.ajustes.multifirma.boton.firmar")), class = "btn btn-sm btn-primary"),
        actionButton("mfc_rechazar", tr("tablas.ajustes.multifirma.boton.rechazar"), class = "btn btn-sm btn-outline-danger")))
  })

  output$mfc_intervenciones_bloque <- renderUI({
    v <- vista()
    if (!isTRUE(v$ve) || is.null(v$cfg) || identical(v$cfg$estado, "apagada")) return(NULL)
    li <- intervenciones()
    if (!identical(v$cfg$quien_cambia, "nadie") && !isTRUE(li$error) && !NROW(li$df)) return(NULL)
    tagList(
      tags$h6(class = "fw-semibold mt-3 mb-1", tr("tablas.ajustes.multifirma.intervencion.titulo")),
      if (isTRUE(li$error)) tags$div(class = "alert alert-warning py-1 px-2 small", tr("tablas.ajustes.multifirma.intervencion.lectura_fallida")),
      hd_table_ui("mfc_intervenciones_t", alto = "24vh"),
      if (v$firmante) div(class = "d-flex gap-2 mt-2",
        actionButton("mfc_objetar", tagList(icon("hand"), " ", tr("tablas.ajustes.multifirma.boton.objetar")),
                     class = "btn btn-sm btn-outline-danger")))
  })

  output$mfc_detalle <- renderUI({
    p <- seleccionada()
    if (is.null(p)) return(NULL)
    tags$div(class = "border rounded p-2 mt-2 small",
      tags$p(class = "mb-1", tags$strong(multifirma_resumen(p))),
      tags$p(class = "mb-0 text-muted", tr("tablas.ajustes.multifirma.detalle.huella", sha = substr(p$cambio_sha256, 1, 12))))
  })

  # ── Arm ──
  observeEvent(input$mfc_armar, {
    if (!permitido("gestiona")) return()
    cid <- cid_de()
    usuarios <- usuarios_de()   # the signers are checked against them: unreadable = nothing written
    if (is.null(usuarios)) { avisar(.mf_res(FALSE, "error_leer")); return() }
    r <- tryCatch(modificar_multifirma_armar(cid, input$mfc_firmantes %||% character(), as.integer(input$mfc_m %||% NA),
                                   obligatorio = input$mfc_obligatorio %||% NA_character_,
                                   acciones = input$mfc_acciones %||% character(), por = login_de(),
                                   usuarios = usuarios,
                                   evento = evento("multifirma_armar", tr("tablas.ajustes.multifirma.log.armar", idioma = "es"))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (!isTRUE(r$ok) && identical(r$motivo, "config_invalida"))
      r$motivo <- r$detalle[1] %||% "config_invalida"
    if (!avisar(r)) return()
    cfg <- multifirma_leer(cid)
    multifirma_avisar(cid, firmantes_de(cfg), "aceptar", .mfc_resumen_config(cfg), usuarios)
    showNotification(tr("tablas.ajustes.multifirma.aviso.armada"), type = "message", duration = 5)
    refrescar()
  }, ignoreInit = TRUE)

  observeEvent(input$mfc_cancelar_armado, {
    if (!permitido("ver")) return()
    v <- .mfc_vista(shared)
    if (!(v$gestiona || v$firmante)) return()
    r <- tryCatch(modificar_multifirma_cancelar_armado(cid_de(), login_de(),
                    evento = evento("multifirma_cancelada", tr("tablas.ajustes.multifirma.log.cancelada", idioma = "es"))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (avisar(r)) refrescar()
  }, ignoreInit = TRUE)

  # ── Signing dialog: accept, sign a proposal ──
  # contexto: what a passkey signature is bound to -- the proposal's
  # cambio_sha256, or the configuration's hash when accepting it.
  abrir_firma <- function(tipo, id, resumen, titulo, contexto) {
    pendiente(list(tipo = tipo, id = id, resumen = resumen, contexto = contexto))
    showModal(.mfc_modal_firma(titulo, resumen, con_huella = huella_disponible()))
  }
  # The hooks of other screens open this same step when whoever proposes is a signer.
  session$userData$multifirma_firmar <- function(id, resumen, contexto) {
    if (!isTRUE(.mfc_vista(shared)$firmante)) return(invisible(FALSE))
    abrir_firma("firmar", id, resumen, tr("tablas.ajustes.multifirma.firma.titulo_firmar"), contexto)
    invisible(TRUE)
  }
  huella_disponible <- function() {
    if (!isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) return(FALSE)
    t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
    !is.null(t) && nrow(passkey_listar(login_de(), t)) > 0L
  }
  observeEvent(input$mfc_aceptar, {
    if (!permitido("firmante")) return()
    cfg <- vista()$cfg
    abrir_firma("aceptar", NA_character_, .mfc_resumen_config(cfg), tr("tablas.ajustes.multifirma.firma.titulo_aceptar"),
                multifirma_config_sha256(cfg))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_firmar, {
    if (!permitido("firmante")) return()
    p <- seleccionada()
    if (is.null(p)) { showNotification(tr("tablas.ajustes.multifirma.motivo.sin_seleccion"), type = "warning"); return() }
    abrir_firma("firmar", p$id, multifirma_resumen(p), tr("tablas.ajustes.multifirma.firma.titulo_firmar"), p$cambio_sha256)
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_firma_cancelar, { pendiente(NULL); removeModal() }, ignoreInit = TRUE)

  firma_lista <- function() {
    pd <- pendiente()
    if (is.null(pd) || !pd$tipo %in% c("aceptar", "firmar") || !permitido("firmante")) return(NULL)
    pd
  }
  observeEvent(input$mfc_firma_ok, {
    pd <- firma_lista()
    if (is.null(pd)) return()
    login <- login_de()
    pwd <- input$mfc_pwd %||% ""
    updateTextInput(session, "mfc_pwd", value = "")
    if (!isTRUE(tryCatch(sesion_reautenticar(login, pwd), error = function(e) FALSE))) {
      showNotification(tr("tablas.ajustes.multifirma.motivo.contrasena_incorrecta"), type = "error", duration = 5)
      return()
    }
    completar_firma(pd, "contrasena")
  }, ignoreInit = TRUE)

  # The passkey: a challenge bound to this person and to pd$contexto.
  observeEvent(input$mfc_huella, {
    pd <- firma_lista()
    if (is.null(pd)) return()
    t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
    op <- if (is.null(t)) NULL else tryCatch(passkey_opciones_firma("multifirma", login_de(), tabla = t, contexto = pd$contexto),
                                             error = function(e) NULL)
    if (is.null(op)) { showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5); return() }
    session$sendCustomMessage("hdPasskeyFirmar", list(opciones = op, input = "mfc_huella_firma"))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_huella_firma, {
    pd <- firma_lista()
    if (is.null(pd)) return()
    r <- input$mfc_huella_firma
    if (!is.null(r$error)) {
      if (!identical(r$error, "NotAllowedError")) showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5)
      return()
    }
    if (!isTRUE(tryCatch(passkey_confirmar_multifirma(login_de(), r, pd$contexto), error = function(e) FALSE))) {
      showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5)
      return()
    }
    completar_firma(pd, "huella")
  }, ignoreInit = TRUE)

  # After the person proved it is them (password typed now, or the passkey
  # bound to this change): record the acceptance or the signature.
  completar_firma <- function(pd, metodo) {
    login <- login_de(); cid <- cid_de()
    usuarios <- usuarios_de()
    if (is.null(usuarios)) { avisar(.mf_res(FALSE, "error_leer")); return() }
    cambiada <- usuarios$password_changed_at[match(login, .mf_usuario(usuarios$username))]
    pendiente(NULL); removeModal()
    if (identical(pd$tipo, "aceptar")) {
      r <- tryCatch(modificar_multifirma_aceptar(cid, login, metodo, cambiada,
                      evento = evento("multifirma_aceptar", tr("tablas.ajustes.multifirma.log.aceptar", idioma = "es"))),
                    error = function(e) .mf_res(FALSE, "error_guardar"))
      if (!avisar(r)) { refrescar(); return() }
      if (isTRUE(r$encendida)) {
        cfg <- multifirma_leer(cid)
        multifirma_avisar(cid, firmantes_de(cfg), "encendida", .mfc_resumen_config(cfg), usuarios)
        showNotification(tr("tablas.ajustes.multifirma.aviso.encendida"), type = "message", duration = 6)
      } else showNotification(tr("tablas.ajustes.multifirma.aviso.aceptada"), type = "message", duration = 5)
      refrescar(); return()
    }
    r <- tryCatch(modificar_multifirma_firmar(cid, pd$id, login, metodo, cambiada,
                    evento = evento("multifirma_firmar", tr("tablas.ajustes.multifirma.log.firmar", idioma = "es", resumen = pd$resumen),
                                    list(propuesta = pd$id))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (!avisar(r)) { refrescar(); return() }
    if (isTRUE(r$lista)) {
      p <- tryCatch({ x <- multifirma_propuestas_leer(cid); x[x$id == pd$id, , drop = FALSE] }, error = function(e) NULL)
      es_int <- !is.null(p) && nrow(p) > 0L && identical(p$accion, "intervencion")
      ev <- if (es_int) evento("multifirma_intervencion_pedir", tr("tablas.ajustes.multifirma.log.int_pedir", idioma = "es", resumen = pd$resumen),
                               list(propuesta = pd$id))
            else evento("multifirma_aplicar", tr("tablas.ajustes.multifirma.log.aplicar", idioma = "es", resumen = pd$resumen),
                        list(propuesta = pd$id, accion = p$accion))
      a <- if (is.null(p) || !nrow(p)) .mf_res(FALSE, "error_leer") else
        tryCatch(modificar_multifirma_aplicar_lista(cid, pd$id, p$accion, p$objetivo, evento = ev),
                 error = function(e) .mf_res(FALSE, "error_aplicar"))
      if (es_int) {
        if (avisar(a)) {
          showNotification(tr("tablas.ajustes.multifirma.intervencion.aviso.pedida"), type = "message", duration = 8)
          nueva <- tryCatch({ d <- multifirma_intervenciones_de(cid); d[d$estado %in% "pedida", , drop = FALSE] }, error = function(e) NULL)
          if (is.data.frame(nueva) && nrow(nueva) == 1L) {
            multifirma_intervencion_avisar(nueva, "int_pedida", usuarios = usuarios)
            # The request's line in hd-admin too (its write there carried the /parte only).
            multifirma_intervencion_registro_cliente(.HD_ADMIN_CID, modifyList(ev, list(metadata = c(ev$metadata, list(folio = nueva$folio)))))
          }
        }
      } else if (avisar(a)) {
        cfg <- tryCatch(multifirma_leer(cid), error = function(e) vista()$cfg)
        multifirma_avisar(cid, unique(c(firmantes_de(cfg), p$propuesta_por)), "aplicada", pd$resumen, usuarios)
        showNotification(tr("tablas.ajustes.multifirma.aviso.aplicada"), type = "message", duration = 6)
      }
    } else showNotification(tr("tablas.ajustes.multifirma.aviso.firmada", faltan = r$faltan), type = "message", duration = 5)
    refrescar()
  }

  # ── Reject ──
  observeEvent(input$mfc_rechazar, {
    if (!permitido("firmante")) return()
    p <- seleccionada()
    if (is.null(p)) { showNotification(tr("tablas.ajustes.multifirma.motivo.sin_seleccion"), type = "warning"); return() }
    pendiente(list(tipo = "rechazar", id = p$id, resumen = multifirma_resumen(p)))
    showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.rechazo.titulo"), easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
      tags$p(tags$strong(multifirma_resumen(p))),
      textInput("mfc_motivo", tr("tablas.ajustes.multifirma.rechazo.motivo"), width = "100%"),
      div(class = "d-flex gap-2 justify-content-end mt-2",
        actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        actionButton("mfc_rechazo_ok", tr("tablas.ajustes.multifirma.boton.rechazar"), class = "btn btn-sm btn-danger"))))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_rechazo_ok, {
    pd <- pendiente()
    if (is.null(pd) || !identical(pd$tipo, "rechazar") || !permitido("firmante")) return()
    pendiente(NULL); removeModal()
    cid <- cid_de()
    motivo <- substr(trimws(input$mfc_motivo %||% ""), 1L, 300L)
    r <- tryCatch(modificar_multifirma_rechazar(cid, pd$id, login_de(), motivo,
                    evento = evento("multifirma_rechazar", tr("tablas.ajustes.multifirma.log.rechazar", idioma = "es", resumen = pd$resumen),
                                    list(propuesta = pd$id))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (avisar(r)) {
      p <- tryCatch({ x <- multifirma_propuestas_leer(cid); x[x$id == pd$id, , drop = FALSE] }, error = function(e) NULL)
      cfg <- vista()$cfg
      multifirma_avisar(cid, unique(c(firmantes_de(cfg), p$propuesta_por)), "rechazada", pd$resumen)
      showNotification(tr("tablas.ajustes.multifirma.aviso.rechazada"), type = "message", duration = 5)
    }
    refrescar()
  }, ignoreInit = TRUE)

  # ── Suspend one's own signature (closes: no signature) ──
  observeEvent(input$mfc_suspender, {
    if (!permitido("firmante")) return()
    showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.suspender.titulo"), easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
      tags$p(tr("tablas.ajustes.multifirma.suspender.texto")),
      div(class = "d-flex gap-2 justify-content-end mt-2",
        actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        actionButton("mfc_suspender_ok", tr("tablas.ajustes.multifirma.boton.suspender"), class = "btn btn-sm btn-danger"))))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_suspender_ok, {
    if (!permitido("firmante")) return()
    removeModal()
    cid <- cid_de()
    r <- tryCatch(modificar_multifirma_suspender_firma(cid, login_de(),
                    evento = evento("multifirma_suspender_firma", tr("tablas.ajustes.multifirma.log.suspender", idioma = "es"))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (avisar(r)) {
      cfg <- vista()$cfg
      multifirma_avisar(cid, firmantes_de(cfg), "suspendida", login_de())
      showNotification(tr(if (isTRUE(r$alcanzable)) "tablas.ajustes.multifirma.aviso.suspendida" else "tablas.ajustes.multifirma.no_alcanzable"),
                       type = if (isTRUE(r$alcanzable)) "message" else "warning", duration = 8)
    }
    refrescar()
  }, ignoreInit = TRUE)

  # ── Propose a configuration change ──
  observeEvent(input$mfc_proponer, {
    if (!permitido("gestiona")) return()
    cfg <- vista()$cfg
    showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.proponer.titulo"), easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
      .mfc_form_config(elegibles(usuarios_de()), cfg, con_quien = TRUE),
      div(class = "d-flex gap-2 justify-content-end mt-2",
        actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        actionButton("mfc_proponer_ok", tr("tablas.ajustes.multifirma.boton.proponer"), class = "btn btn-sm btn-primary"))))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_proponer_ok, {
    if (!permitido("gestiona")) return()
    proponer_config("multifirma")
  }, ignoreInit = TRUE)

  # ── Ask for a HopDesk intervention (case A): a signer, under "nadie" ──
  observeEvent(input$mfc_intervencion, {
    if (!permitido("firmante")) return()
    cfg <- vista()$cfg
    if (!identical(cfg$quien_cambia, "nadie")) { avisar(.mf_res(FALSE, "no_nadie")); return() }
    if (abierta()) { showNotification(multifirma_intervencion_motivo_texto("ya_hay_una"), type = "warning", duration = 6); return() }
    showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.intervencion.pedir.titulo"), easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
      tags$p(class = "small", tr("tablas.ajustes.multifirma.intervencion.pedir.texto", m = cfg$m)),
      .mfc_form_config(elegibles(usuarios_de()), cfg, con_quien = TRUE),
      div(class = "d-flex gap-2 justify-content-end mt-2",
        actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        actionButton("mfc_intervencion_ok", tr("tablas.ajustes.multifirma.intervencion.pedir.boton"), class = "btn btn-sm btn-primary"))))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_intervencion_ok, {
    if (!permitido("firmante")) return()
    proponer_config("intervencion")
  }, ignoreInit = TRUE)

  # ── Object during the 72 h notice (any signer, suspended too) ──
  observeEvent(input$mfc_objetar, {
    if (!permitido("firmante")) return()
    p <- int_seleccionada()
    if (is.null(p)) { showNotification(tr("tablas.ajustes.multifirma.motivo.sin_seleccion"), type = "warning"); return() }
    if (!identical(p$estado, "autorizada")) {
      showNotification(multifirma_intervencion_motivo_texto("fuera_de_aviso"), type = "warning", duration = 6); return()
    }
    pendiente(list(tipo = "objetar", id = p$id, folio = p$folio))
    showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.intervencion.objetar.titulo"), easyClose = FALSE, cerrar_id = "mfc_firma_cancelar",
      tags$p(tr(paste0("tablas.ajustes.multifirma.intervencion.objetar.texto_", tolower(p$caso)), folio = p$folio)),
      div(class = "d-flex gap-2 justify-content-end mt-2",
        actionButton("mfc_firma_cancelar", tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        actionButton("mfc_objetar_ok", tr("tablas.ajustes.multifirma.boton.objetar"), class = "btn btn-sm btn-danger"))))
  }, ignoreInit = TRUE)
  observeEvent(input$mfc_objetar_ok, {
    pd <- pendiente()
    if (is.null(pd) || !identical(pd$tipo, "objetar") || !permitido("firmante")) return()
    pendiente(NULL); removeModal()
    r <- tryCatch(modificar_multifirma_intervencion_objetar(cid_de(), pd$id, login_de(),
                    evento = evento("multifirma_intervencion_objetar",
                                    tr("tablas.ajustes.multifirma.log.int_objetar", idioma = "es", folio = pd$folio),
                                    list(folio = pd$folio))),
                  error = function(e) .mfi_res(FALSE, "error_guardar"))
    if (isTRUE(r$ok)) {
      showNotification(tr(if (identical(r$estado, "cancelada")) "tablas.ajustes.multifirma.intervencion.aviso.objetada_cancelada"
                          else "tablas.ajustes.multifirma.intervencion.aviso.objetada_pausa"), type = "message", duration = 8)
      fila <- tryCatch({ d <- multifirma_intervenciones_de(cid_de()); d[d$id %in% pd$id, , drop = FALSE] }, error = function(e) NULL)
      if (is.data.frame(fila) && nrow(fila) == 1L) multifirma_intervencion_avisar(fila, "int_objetada")
      multifirma_intervencion_registro_cliente(cid_de(), evento("multifirma_intervencion_objetar",
        tr("tablas.ajustes.multifirma.log.int_objetar", idioma = "es", folio = pd$folio), list(folio = pd$folio)))
    } else showNotification(multifirma_intervencion_motivo_texto(r$motivo %||% "otro"), type = "warning", duration = 6)
    refrescar()
  }, ignoreInit = TRUE)

  # The configuration in the form, as a proposal of `accion`: "multifirma"
  # (quien_cambia = "firmantes") or "intervencion" (case A, under "nadie").
  # The proposer, when a signer, signs it right away.
  proponer_config <- function(accion) {
    # One open intervention per client: checked here too, where it is written.
    if (identical(accion, "intervencion") && abierta()) {
      showNotification(multifirma_intervencion_motivo_texto("ya_hay_una"), type = "warning", duration = 6); return()
    }
    cid <- cid_de()
    actual <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
    usuarios <- usuarios_de()
    if (is.null(actual) || is.null(usuarios)) { avisar(.mf_res(FALSE, "error_leer")); return() }
    nueva <- multifirma_config_del_form(input$mfc_firmantes, input$mfc_m, input$mfc_obligatorio, input$mfc_acciones,
                                        input$mfc_quien %||% actual$quien_cambia, input$mfc_apagar, actual$firmantes)
    resumen <- .mfc_resumen_config(.mf_config_de_cambio(list(config = nueva)))
    r <- tryCatch(modificar_multifirma_proponer(cid, accion, NA, list(config = nueva), por = login_de(), usuarios = usuarios,
                    evento = evento("multifirma_proponer", tr("tablas.ajustes.multifirma.log.proponer", idioma = "es", resumen = resumen),
                                    list(accion = accion))),
                  error = function(e) .mf_res(FALSE, "error_guardar"))
    if (!isTRUE(r$ok) && identical(r$motivo, "config_invalida")) r$motivo <- r$detalle[1] %||% "config_invalida"
    if (!avisar(r)) return()
    removeModal()
    multifirma_avisar(cid, firmantes_de(actual), "por_firmar", resumen, usuarios)
    showNotification(tr("tablas.ajustes.multifirma.aviso.propuesta"), type = "message", duration = 5)
    if (login_de() %in% firmantes_de(actual)) session$userData$multifirma_firmar(r$id, resumen, r$cambio_sha256)
    refrescar()
  }

  invisible(NULL)
}
