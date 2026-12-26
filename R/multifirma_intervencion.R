# =============================================================================
# R/multifirma_intervencion.R
# The HopDesk intervention in a client's multifirma (INT_multifirma_paso0b.md).
# Pure core, no UI: the requests, the intervention key, the 72 h notice, the
# objection and applying. The client's card, Niveles › Solicitudes and the
# internal screen call only these functions.
#
# One path, three people:
#   - the client ASKS: case A, M signers sign the request (a proposal with the
#     internal action "intervencion", R/multifirma.R); case B, a staff member
#     uploads the legal representative's signed PDF (its folio and SHA-256);
#   - the top tier AUTHORIZES and picks the staff member who applies;
#   - that staff member APPLIES, once, after 72 h without an objection.
# Nobody holds two of those roles in one intervention. Every intervention
# applies exactly the change written when it was asked (cambio_sha256).
#
# Where: hd-admin/multifirma_intervenciones.rds -- NEVER hop_grants.rds. The
# key gives no access to the client's data; no reader of hop_grants.rds reads
# this file (tests/test_multifirma_intervencion.R, the guardian).
# Visible text: none. Results are codes; the UI shows
# tr("tablas.ajustes.multifirma.intervencion.motivo.<code>").
# Writes: modificar_hd_admin() (strict read, If-Match); the configuration with
# modificar_multifirma_config() (If-Match on <cid>/multifirma.rds).
# =============================================================================

MULTIFIRMA_INTERVENCION_KEY <- "multifirma_intervenciones.rds"   # under hd-admin/
MULTIFIRMA_INTERVENCION_REGLAS <- list(aviso_horas = 72, llave_horas = 48, solicitud_dias = 30)
# pedida -> autorizada -> (aplicada | vencida | revocada | cancelada)
#        -> negada | vencida;  autorizada -> objetada (case B) -> autorizada | revocada
MULTIFIRMA_INTERVENCION_ABIERTAS <- c("pedida", "autorizada", "objetada")

.schema_multifirma_intervenciones <- function() data.frame(
  id              = character(),
  folio           = character(),   # MF-<client>-<n>
  client_id       = character(),
  caso            = character(),   # A (signatures) | B (legal representative's PDF)
  cambio          = character(),   # JSON: list(config = <the new configuration>)
  cambio_sha256   = character(),
  objetivo_sha256 = character(),   # the configuration's hash when asked (If-Match when applying)
  pedida_por      = character(),   # A: the signer who started it; B: the staff who uploaded the PDF
  pedida_en       = as.POSIXct(character(), tz = "UTC"),
  respaldo        = character(),   # JSON. A: the signatures (usuario, en, metodo) and the proposal's id; B: pdf_sha256, pdf_folio
  estado          = character(),
  decidida_por    = character(),   # who authorized or denied (top tier)
  decidida_en     = as.POSIXct(character(), tz = "UTC"),
  grantee         = character(),   # the staff member who applies
  aviso_hasta     = as.POSIXct(character(), tz = "UTC"),
  expires_at      = as.POSIXct(character(), tz = "UTC"),
  usada_at        = as.POSIXct(character(), tz = "UTC"),
  objetada_por    = character(),
  objetada_en     = as.POSIXct(character(), tz = "UTC"),
  motivo          = character(),   # denial, resume or cancel reason
  cerrada_en      = as.POSIXct(character(), tz = "UTC"),
  stringsAsFactors = FALSE
)

.mfi_res <- function(ok, motivo = if (ok) "ok" else NA_character_, ...) c(list(ok = ok, motivo = motivo), list(...))

# Expired requests and keys read as "vencida" even before a write records it.
.mfi_vencer <- function(df, ahora) {
  if (!nrow(df)) return(df)
  a <- .mf_utc(ahora)
  sin_atender <- df$estado %in% "pedida" & !is.na(df$pedida_en) &
    .mf_utc(df$pedida_en) + MULTIFIRMA_INTERVENCION_REGLAS$solicitud_dias * 86400 <= a
  llave_vieja <- df$estado %in% "autorizada" & is.na(df$usada_at) & !is.na(df$expires_at) & .mf_utc(df$expires_at) <= a
  v <- sin_atender | llave_vieja
  df$estado[v] <- "vencida"
  df$cerrada_en[v] <- a
  df
}

# Strict read (a failed read stop()s), with the expiries applied.
multifirma_intervenciones_leer <- function(ahora = Sys.time())
  .mfi_vencer(leer_hd_admin(MULTIFIRMA_INTERVENCION_KEY, .schema_multifirma_intervenciones), ahora)

# A client's own requests, for its card (folio, state, dates; the change's
# summary is the caller's). Strict too.
multifirma_intervenciones_de <- function(cid, ahora = Sys.time()) {
  cid <- .mf_cid(cid)
  df <- multifirma_intervenciones_leer(ahora)
  df[df$client_id %in% cid, , drop = FALSE]
}

# Every write: the expiries a read applies (.mfi_vencer) are written here,
# and each one that this write leaves written gets its own log line
# (multifirma_intervencion_vencer) in both classes: hd-admin and the client.
modificar_multifirma_intervenciones <- function(cambio, evento = NULL) {
  vencidas <- NULL
  out <- modificar_hd_admin(MULTIFIRMA_INTERVENCION_KEY, .schema_multifirma_intervenciones, function(df) {
    nuevo <- cambio(df)
    antes <- df$estado[match(nuevo$id, df$id)]
    vencidas <<- nuevo[nuevo$estado %in% "vencida" & !(antes %in% "vencida") & !is.na(antes), , drop = FALSE]
    nuevo
  }, evento = evento)
  if (is.data.frame(vencidas) && nrow(vencidas)) .mfi_registrar_vencidas(vencidas)
  out
}

.mfi_registrar_vencidas <- function(vencidas) {
  for (i in seq_len(nrow(vencidas))) for (cid in unique(c(.HD_ADMIN_CID, vencidas$client_id[i]))) tryCatch(
    log_action(user = "sistema", module = "multifirma", action = "multifirma_intervencion_vencer",
               description = tr("tablas.ajustes.multifirma.log.int_vencer", idioma = "es", folio = vencidas$folio[i]),
               metadata = list(folio = vencidas$folio[i], client_id = vencidas$client_id[i], cambio_sha256 = vencidas$cambio_sha256[i]),
               client_id = cid, viewer_home_client_id = cid),
    error = function(e) message("[multifirma] vencimiento no registrado: ", conditionMessage(e)))
  invisible(NULL)
}

.mfi_folio <- function(df, cid) sprintf("MF-%s-%d", cid, sum(df$client_id %in% cid) + 1L)

.mfi_fila <- function(cid, caso, texto, objetivo_sha256, por, respaldo, ahora) data.frame(
  id = uuid::UUIDgenerate(), folio = NA_character_, client_id = cid, caso = caso,
  cambio = texto, cambio_sha256 = .mf_sha_texto(texto), objetivo_sha256 = objetivo_sha256,
  pedida_por = .mf_usuario(por), pedida_en = .mf_utc(ahora), respaldo = respaldo, estado = "pedida",
  decidida_por = NA_character_, decidida_en = as.POSIXct(NA, tz = "UTC"), grantee = NA_character_,
  aviso_hasta = as.POSIXct(NA, tz = "UTC"), expires_at = as.POSIXct(NA, tz = "UTC"),
  usada_at = as.POSIXct(NA, tz = "UTC"), objetada_por = NA_character_, objetada_en = as.POSIXct(NA, tz = "UTC"),
  motivo = NA_character_, cerrada_en = as.POSIXct(NA, tz = "UTC"), stringsAsFactors = FALSE)

# One open request per client at a time: two could undo each other.
modificar_mfi_agregar <- function(fila, ahora, evento) {
  res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    df <- .mfi_vencer(df, ahora)
    if (any(df$client_id %in% fila$client_id & df$estado %in% MULTIFIRMA_INTERVENCION_ABIERTAS)) {
      res <<- .mfi_res(FALSE, "ya_hay_una"); return(df)
    }
    fila$folio <- .mfi_folio(df, fila$client_id)
    res <<- .mfi_res(TRUE, id = fila$id, folio = fila$folio, cambio_sha256 = fila$cambio_sha256)
    .hd_admin_agregar(df, fila)
  }, evento = evento)
  res
}

# ── Asking ───────────────────────────────────────────────────────────────────

# Case A, from a signed proposal (accion "intervencion", R/multifirma.R): its
# change and its hash as they are -- the signatures were bound to that hash.
modificar_multifirma_intervencion_desde_propuesta <- function(cid, prop, ahora = Sys.time(), evento = NULL) {
  cid <- .mf_cid(cid)
  firmas <- .mf_de_json_filas(prop$firmas, .mf_firmas_vacias())
  respaldo <- as.character(jsonlite::toJSON(list(propuesta = prop$id, firmas = firmas), auto_unbox = TRUE,
                                             dataframe = "rows", na = "null", null = "null"))
  fila <- .mfi_fila(cid, "A", prop$cambio, prop$objetivo_sha256, prop$propuesta_por, respaldo, ahora)
  if (!identical(fila$cambio_sha256, prop$cambio_sha256)) stop("[multifirma] el cambio de la propuesta no coincide con su huella", call. = FALSE)
  r <- modificar_mfi_agregar(fila, ahora, evento)
  if (!isTRUE(r$ok)) stop("[multifirma] intervención no creada: ", r$motivo, call. = FALSE)
  invisible(r)
}

# Case B: a staff member uploads the legal representative's signed PDF. Only
# its folio and SHA-256 are kept here. `cambio` = list(config = <new config>).
modificar_multifirma_intervencion_pedir_b <- function(cid, cambio, pdf_sha256, pdf_folio, por, usuarios = NULL,
                                                      ahora = Sys.time(), evento = NULL) {
  cid <- .mf_cid(cid)
  if (!is.character(pdf_sha256) || length(pdf_sha256) != 1L || !grepl("^[0-9a-f]{64}$", pdf_sha256)) return(.mfi_res(FALSE, "sin_pdf"))
  if (!is.character(pdf_folio) || length(pdf_folio) != 1L || is.na(pdf_folio) || !nzchar(trimws(pdf_folio))) return(.mfi_res(FALSE, "sin_folio"))
  cfg <- multifirma_leer(cid)
  if (!identical(cfg$estado, "encendida")) return(.mfi_res(FALSE, "no_encendida"))
  nueva <- .mf_config_de_cambio(cambio)
  cod <- if (!nueva$estado %in% c("encendida", "apagada")) "estado"
         else if (identical(nueva$estado, "apagada")) character() else multifirma_validar(nueva, usuarios)
  if (length(cod)) return(.mfi_res(FALSE, "config_invalida", detalle = cod))
  texto <- as.character(jsonlite::toJSON(cambio, auto_unbox = TRUE, digits = NA, na = "null", null = "null", dataframe = "rows"))
  respaldo <- as.character(jsonlite::toJSON(list(pdf_sha256 = pdf_sha256, pdf_folio = trimws(pdf_folio)), auto_unbox = TRUE))
  modificar_mfi_agregar(.mfi_fila(cid, "B", texto, multifirma_config_sha256(cfg), por, respaldo, ahora), ahora, evento)
}

# ── The top tier: authorize, deny, revoke, resume ────────────────────────────

.mfi_buscar <- function(df, id) { if (length(id) != 1L) return(NULL); i <- match(id, df$id); if (is.na(i)) NULL else i }

# `staff`: the accounts that may receive the key (the caller's list: staff,
# live, not the top tier). The caller verified the top tier, its permission
# and the fresh signature (contexto = cambio_sha256); `metodo` says which.
modificar_multifirma_intervencion_autorizar <- function(id, por, grantee, staff, metodo, contrasena_cambiada_en = NA,
                                                        ahora = Sys.time(), evento = NULL) {
  por <- .mf_usuario(por); grantee <- .mf_usuario(grantee)
  if (!metodo %in% MULTIFIRMA_METODOS) return(.mfi_res(FALSE, "metodo"))
  m <- .mf_motivo_contrasena(metodo, contrasena_cambiada_en, ahora)
  if (!identical(m, "ok")) return(.mfi_res(FALSE, m))
  res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    df <- .mfi_vencer(df, ahora)
    i <- .mfi_buscar(df, id)
    if (is.null(i)) { res <<- .mfi_res(FALSE, "no_existe"); return(df) }
    if (!identical(df$estado[i], "pedida")) { res <<- .mfi_res(FALSE, "no_pendiente"); return(df) }
    # Three different people: who asked, who authorizes, who applies.
    if (identical(por, df$pedida_por[i])) { res <<- .mfi_res(FALSE, "misma_persona"); return(df) }
    if (is.na(grantee) || !grantee %in% .mf_usuario(staff)) { res <<- .mfi_res(FALSE, "staff_no_valido"); return(df) }
    if (grantee %in% c(por, df$pedida_por[i])) { res <<- .mfi_res(FALSE, "misma_persona"); return(df) }
    a <- .mf_utc(ahora)
    df$estado[i] <- "autorizada"; df$decidida_por[i] <- por; df$decidida_en[i] <- a; df$grantee[i] <- grantee
    df$aviso_hasta[i] <- a + MULTIFIRMA_INTERVENCION_REGLAS$aviso_horas * 3600
    df$expires_at[i] <- df$aviso_hasta[i] + MULTIFIRMA_INTERVENCION_REGLAS$llave_horas * 3600
    res <<- .mfi_res(TRUE, aviso_hasta = df$aviso_hasta[i], client_id = df$client_id[i], folio = df$folio[i])
    df
  }, evento = evento)
  res
}

modificar_mfi_cerrar <- function(id, de, a_estado, por, motivo = NA_character_, ahora = Sys.time(), evento = NULL, exige_motivo = FALSE) {
  if (isTRUE(exige_motivo) && (!is.character(motivo) || length(motivo) != 1L || is.na(motivo) || !nzchar(trimws(motivo))))
    return(.mfi_res(FALSE, "sin_motivo"))
  res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    df <- .mfi_vencer(df, ahora)
    i <- .mfi_buscar(df, id)
    if (is.null(i)) { res <<- .mfi_res(FALSE, "no_existe"); return(df) }
    if (!df$estado[i] %in% de) { res <<- .mfi_res(FALSE, "no_pendiente"); return(df) }
    df$estado[i] <- a_estado
    if (!is.na(motivo)) df$motivo[i] <- trimws(as.character(motivo))
    if (identical(a_estado, "negada")) { df$decidida_por[i] <- .mf_usuario(por); df$decidida_en[i] <- .mf_utc(ahora) }
    df$cerrada_en[i] <- .mf_utc(ahora)
    res <<- .mfi_res(TRUE, client_id = df$client_id[i], folio = df$folio[i], caso = df$caso[i])
    df
  }, evento = evento)
  res
}

modificar_multifirma_intervencion_negar <- function(id, por, motivo, ahora = Sys.time(), evento = NULL)
  modificar_mfi_cerrar(id, "pedida", "negada", por, motivo, ahora, evento, exige_motivo = TRUE)

modificar_multifirma_intervencion_revocar <- function(id, por, ahora = Sys.time(), evento = NULL)
  modificar_mfi_cerrar(id, c("autorizada", "objetada"), "revocada", por, ahora = ahora, evento = evento)

# Case B objected: the top tier resumes it with a reason (it goes to the
# client's log); the notice starts again, whole.
modificar_multifirma_intervencion_reanudar <- function(id, por, motivo, ahora = Sys.time(), evento = NULL) {
  if (!is.character(motivo) || length(motivo) != 1L || is.na(motivo) || !nzchar(trimws(motivo))) return(.mfi_res(FALSE, "sin_motivo"))
  res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    i <- .mfi_buscar(df, id)
    if (is.null(i)) { res <<- .mfi_res(FALSE, "no_existe"); return(df) }
    if (!identical(df$estado[i], "objetada") || !identical(df$caso[i], "B")) { res <<- .mfi_res(FALSE, "no_pendiente"); return(df) }
    a <- .mf_utc(ahora)
    df$estado[i] <- "autorizada"; df$motivo[i] <- trimws(motivo)
    df$aviso_hasta[i] <- a + MULTIFIRMA_INTERVENCION_REGLAS$aviso_horas * 3600
    df$expires_at[i] <- df$aviso_hasta[i] + MULTIFIRMA_INTERVENCION_REGLAS$llave_horas * 3600
    df$cerrada_en[i] <- as.POSIXct(NA, tz = "UTC")
    res <<- .mfi_res(TRUE, aviso_hasta = df$aviso_hasta[i], client_id = df$client_id[i], folio = df$folio[i])
    df
  }, evento = evento)
  res
}

# ── The client: object during the notice ─────────────────────────────────────
# Any signer of the client, suspended or not. Case A: the backing was the
# signatures and there is no agreement any more, so it is cancelled. Case B:
# it pauses until the top tier resumes or revokes it.
modificar_multifirma_intervencion_objetar <- function(cid, id, usuario, ahora = Sys.time(), evento = NULL) {
  cid <- .mf_cid(cid); u <- .mf_usuario(usuario)
  cfg <- multifirma_leer(cid)
  if (!u %in% .mf_usuario(cfg$firmantes$usuario)) return(.mfi_res(FALSE, "no_firmante"))
  res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    df <- .mfi_vencer(df, ahora)
    i <- .mfi_buscar(df, id)
    if (is.null(i) || !identical(df$client_id[i], cid)) { res <<- .mfi_res(FALSE, "no_existe"); return(df) }
    if (!identical(df$estado[i], "autorizada") || .mf_utc(ahora) >= .mf_utc(df$aviso_hasta[i])) {
      res <<- .mfi_res(FALSE, "fuera_de_aviso"); return(df)
    }
    df$objetada_por[i] <- u; df$objetada_en[i] <- .mf_utc(ahora)
    if (identical(df$caso[i], "A")) { df$estado[i] <- "cancelada"; df$cerrada_en[i] <- .mf_utc(ahora) }
    else df$estado[i] <- "objetada"
    res <<- .mfi_res(TRUE, estado = df$estado[i], folio = df$folio[i], grantee = df$grantee[i], caso = df$caso[i])
    df
  }, evento = evento)
  res
}

# ── The staff member with the key: apply, once ───────────────────────────────
# The caller verified the permission and the fresh signature (contexto =
# cambio_sha256). Claim (usada_at), then the configuration with If-Match on
# its hash when asked: if it moved, the intervention is cancelled.
modificar_multifirma_intervencion_aplicar <- function(id, por, metodo, contrasena_cambiada_en = NA,
                                                      ahora = Sys.time(), evento = NULL) {
  force(ahora); por <- .mf_usuario(por)
  if (!metodo %in% MULTIFIRMA_METODOS) return(.mfi_res(FALSE, "metodo"))
  m <- .mf_motivo_contrasena(metodo, contrasena_cambiada_en, ahora)
  if (!identical(m, "ok")) return(.mfi_res(FALSE, m))
  fila <- NULL; res <- NULL
  modificar_multifirma_intervenciones(function(df) {
    fila <<- NULL
    df <- .mfi_vencer(df, ahora)
    i <- .mfi_buscar(df, id)
    if (is.null(i)) { res <<- .mfi_res(FALSE, "no_existe"); return(df) }
    if (!identical(df$grantee[i], por)) { res <<- .mfi_res(FALSE, "sin_llave"); return(df) }
    if (!identical(df$estado[i], "autorizada") || !is.na(df$usada_at[i])) { res <<- .mfi_res(FALSE, "llave_no_vigente"); return(df) }
    if (.mf_utc(ahora) < .mf_utc(df$aviso_hasta[i])) { res <<- .mfi_res(FALSE, "en_aviso"); return(df) }
    if (!identical(.mf_sha_texto(df$cambio[i]), df$cambio_sha256[i])) {
      res <<- .mfi_res(FALSE, "cambio_alterado")
      df$estado[i] <- "cancelada"; df$motivo[i] <- "cambio_alterado"; df$cerrada_en[i] <- .mf_utc(ahora)
      return(df)
    }
    df$usada_at[i] <- .mf_utc(ahora)
    fila <<- df[i, , drop = FALSE]
    df
  })
  if (is.null(fila)) return(res)
  cambio <- jsonlite::fromJSON(fila$cambio, simplifyVector = TRUE)
  nueva <- .mf_config_de_cambio(cambio)
  cambio_cfg <- tryCatch({
    modificar_multifirma_config(fila$client_id, function(cfg, df) {
      if (!identical(multifirma_config_sha256(cfg), fila$objetivo_sha256)) stop("config_cambio", call. = FALSE)
      n <- if (identical(nueva$estado, "apagada")) multifirma_config_apagada() else nueva
      n$cambiada_por <- por; n$cambiada_en <- .mf_utc(ahora)
      .mf_config_a_fila(n)
    }, evento = if (is.list(evento)) evento_parte_de(evento$accion, evento$modulo, evento$usuario, evento$home))
    "ok"
  }, error = function(e) if (identical(conditionMessage(e), "config_cambio")) "config_cambio" else {
    message("[multifirma] intervención ", fila$folio, " no aplicada: ", conditionMessage(e)); "error" })
  modificar_multifirma_intervenciones(function(df) {
    i <- .mfi_buscar(df, id)
    if (is.null(i)) return(df)
    a <- .mf_utc(ahora)
    if (identical(cambio_cfg, "ok")) { df$estado[i] <- "aplicada"; df$cerrada_en[i] <- a }
    else if (identical(cambio_cfg, "config_cambio")) { df$estado[i] <- "cancelada"; df$motivo[i] <- "config_cambio"; df$cerrada_en[i] <- a }
    else df$usada_at[i] <- as.POSIXct(NA, tz = "UTC")   # a failed write: the key is still good
    df
  }, evento = if (identical(cambio_cfg, "ok")) evento else NULL)
  switch(cambio_cfg,
         ok = .mfi_res(TRUE, client_id = fila$client_id, folio = fila$folio),
         config_cambio = .mfi_res(FALSE, "config_cambio"),
         .mfi_res(FALSE, "error_aplicar"))
}
