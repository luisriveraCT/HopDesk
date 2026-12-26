# =============================================================================
# R/multifirma.R
# Multi-signature for a client's most critical changes. Pure core, no UI:
# the configuration, the proposals, who may sign, and applying a signed
# change. The Ajustes card, the hooks in each protected module and the
# HopDesk intervention come later and call only these functions.
#
# Rules this file holds (each has its own test and mutant in
# tests/test_multifirma_nucleo.R):
#   - 3 to 5 signers, 2 <= M <= N - 1, at most one mandatory signer;
#   - every signature is its own step, bound to cambio_sha256. The caller
#     verifies the passkey (contexto = cambio_sha256) or the password typed
#     then, and says which method it was;
#   - nobody signs a proposal about themselves, each person signs once, and
#     a password changed less than 48 h ago does not sign;
#   - a proposal expires after 72 h; one rejection kills only that proposal;
#   - applying re-reads the target: if its hash changed, the proposal lapses
#     and nothing is applied; the stored change is re-hashed before use;
#   - quien_cambia = "nadie": no proposal may change the configuration
#     (only a HopDesk intervention can);
#   - a signer may suspend their own signature at once (it closes);
#   - a failed read is never "multifirma off": multifirma_estado_accion()
#     answers "error" and the caller denies.
# Visible text: none. Results are codes; the UI shows tr("tablas.ajustes.multifirma.motivo.<code>").
# Writes: modificar_tabla_completa() (strict read, If-Match, explicit client_id).
# =============================================================================

MULTIFIRMA_KEY            <- "multifirma.rds"
MULTIFIRMA_PROPUESTAS_KEY <- "multifirma_propuestas.rds"

# The closed list of protected actions. "multifirma" (its own configuration)
# is always protected while it is on, whatever `acciones` says.
MULTIFIRMA_ACCIONES <- c("cuentas_bancarias", "asesor_autorizado", "usuarios", "desbloqueo", "multifirma")
# Actions whose `objetivo` is a user name (nobody signs about themselves).
MULTIFIRMA_OBJETIVO_USUARIO <- c("usuarios", "desbloqueo")
# Internal actions, never in the card's list: "intervencion" is case A of the
# HopDesk intervention (R/multifirma_intervencion.R) -- with quien_cambia =
# "nadie", M signers sign the REQUEST; once signed it becomes the request.
MULTIFIRMA_ACCIONES_INTERNAS <- c("intervencion")
# The actions on the configuration itself: always protected while it is on.
MULTIFIRMA_ACCIONES_CONFIG <- c("multifirma", "intervencion")
# Permissions that, given to an account (by its tier or by hand), wait for
# the signatures when "usuarios" is protected. A key the app does not have
# yet is ignored.
MULTIFIRMA_PERMISOS_CRITICOS <- c("can_edit_accounts", "can_confirm_payments", "can_manage_bancos",
                                  "can_designate_asesor_receptor", "can_manage_multifirma")

MULTIFIRMA_REGLAS <- list(min_firmantes = 3L, max_firmantes = 5L, min_m = 2L,
                          vence_horas = 72, armado_dias = 7,
                          espera_contrasena_horas = 48, reclamo_minutos = 15)
MULTIFIRMA_QUIEN_CAMBIA <- c("firmantes", "nadie")
MULTIFIRMA_METODOS      <- c("huella", "contrasena")

.schema_multifirma <- function() data.frame(
  id              = character(),
  estado          = character(),   # apagada | armando | encendida
  m               = integer(),
  acciones        = character(),   # JSON array
  quien_cambia    = character(),   # firmantes | nadie
  firmantes       = character(),   # JSON rows: usuario, obligatorio, acepto_en, suspendido_en
  armado_vence_en = as.POSIXct(character(), tz = "UTC"),
  cambiada_por    = character(),
  cambiada_en     = as.POSIXct(character(), tz = "UTC"),
  stringsAsFactors = FALSE
)

.schema_multifirma_propuestas <- function() data.frame(
  id              = character(),
  accion          = character(),
  objetivo        = character(),
  cambio          = character(),   # JSON, exactly what is applied
  cambio_sha256   = character(),   # sha256 of `cambio` (the passkey challenge's contexto)
  objetivo_sha256 = character(),   # the target's hash when proposed
  propuesta_por   = character(),
  propuesta_en    = as.POSIXct(character(), tz = "UTC"),
  vence_en        = as.POSIXct(character(), tz = "UTC"),
  firmas          = character(),   # JSON rows: usuario, en, metodo
  rechazada_por   = character(),
  motivo          = character(),
  estado          = character(),   # pendiente | aplicando | aplicada | rechazada | vencida | caducada
  cerrada_en      = as.POSIXct(character(), tz = "UTC"),
  stringsAsFactors = FALSE
)

# ── Small pieces ─────────────────────────────────────────────────────────────

# NULL is "nobody" (NA); an empty vector stays empty. Not with %||%: the
# app's (R/global.R) treats character(0) as NULL too, and then "no mandatory
# signer" read as one mandatory NA, which never signs -- nothing applied.
.mf_usuario <- function(x) if (is.null(x)) NA_character_ else tolower(trimws(as.character(x)))
.mf_utc     <- function(x) as.POSIXct(x, tz = "UTC")
.mf_iso     <- function(x) if (is.null(x) || all(is.na(x))) NA_character_ else format(.mf_utc(x), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
.mf_de_iso  <- function(s) {
  s <- as.character(s)
  out <- rep(as.POSIXct(NA, tz = "UTC"), length(s))
  ok <- !is.na(s) & nzchar(s)
  if (any(ok)) out[ok] <- as.POSIXct(s[ok], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  out
}
.mf_cid <- function(cid) {
  cid <- tolower(trimws(cid %||% ""))
  if (!nzchar(cid)) stop("[multifirma] client_id es obligatorio", call. = FALSE)
  cid
}

.mf_firmantes_vacios <- function() data.frame(usuario = character(), obligatorio = logical(),
                                              acepto_en = character(), suspendido_en = character(),
                                              stringsAsFactors = FALSE)
.mf_firmas_vacias <- function() data.frame(usuario = character(), en = character(), metodo = character(),
                                           stringsAsFactors = FALSE)

.mf_a_json <- function(df) as.character(jsonlite::toJSON(df, dataframe = "rows", na = "null", null = "null"))
.mf_de_json_filas <- function(s, vacia) {
  if (is.null(s) || length(s) != 1L || is.na(s) || !nzchar(s)) return(vacia)
  x <- jsonlite::fromJSON(s, simplifyVector = TRUE)
  if (!is.data.frame(x) || !nrow(x)) return(vacia)
  for (col in setdiff(names(vacia), names(x))) x[[col]] <- rep(vacia[[col]][NA_integer_], nrow(x))
  x <- x[, names(vacia), drop = FALSE]
  for (col in names(vacia)) storage.mode(x[[col]]) <- storage.mode(vacia[[col]])
  x
}

# Canonical hash of an R value (its JSON). The stored `cambio` is hashed as
# the text it is, so what is signed is byte for byte what is applied.
multifirma_sha256 <- function(x)
  .mf_sha_texto(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, na = "null", null = "null", dataframe = "rows"))
.mf_sha_texto <- function(texto) as.character(openssl::sha256(enc2utf8(as.character(texto))))

# ── Configuration ────────────────────────────────────────────────────────────

multifirma_config_apagada <- function() list(
  estado = "apagada", m = NA_integer_, acciones = character(), quien_cambia = "firmantes",
  firmantes = .mf_firmantes_vacios(), armado_vence_en = as.POSIXct(NA, tz = "UTC"),
  cambiada_por = NA_character_, cambiada_en = as.POSIXct(NA, tz = "UTC"))

.mf_fila_a_config <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(multifirma_config_apagada())
  f <- df[1, , drop = FALSE]
  acc <- if (is.na(f$acciones) || !nzchar(f$acciones)) character() else as.character(unlist(jsonlite::fromJSON(f$acciones)))
  list(estado = as.character(f$estado), m = as.integer(f$m), acciones = acc,
       quien_cambia = if (is.na(f$quien_cambia)) "firmantes" else as.character(f$quien_cambia),
       firmantes = .mf_de_json_filas(f$firmantes, .mf_firmantes_vacios()),
       armado_vence_en = .mf_utc(f$armado_vence_en), cambiada_por = as.character(f$cambiada_por),
       cambiada_en = .mf_utc(f$cambiada_en))
}

.mf_config_a_fila <- function(cfg) data.frame(
  id = "config", estado = cfg$estado, m = as.integer(cfg$m),
  acciones = as.character(jsonlite::toJSON(as.character(cfg$acciones))),
  quien_cambia = cfg$quien_cambia, firmantes = .mf_a_json(cfg$firmantes),
  armado_vence_en = .mf_utc(cfg$armado_vence_en), cambiada_por = as.character(cfg$cambiada_por %||% NA),
  cambiada_en = .mf_utc(cfg$cambiada_en), stringsAsFactors = FALSE)

# What a configuration change is compared against: everything but the
# bookkeeping (who changed it last and when).
multifirma_config_sha256 <- function(cfg) {
  f <- cfg$firmantes
  multifirma_sha256(list(estado = cfg$estado, m = cfg$m, acciones = sort(as.character(cfg$acciones)),
                         quien_cambia = cfg$quien_cambia,
                         firmantes = if (nrow(f)) f[order(f$usuario), , drop = FALSE] else f))
}

# Accounts that may sign: the client's own, live, at a client tier.
multifirma_elegibles <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(character())
  activo  <- if ("activo"  %in% names(usuarios)) !(usuarios$activo  %in% FALSE) else rep(TRUE, nrow(usuarios))
  borrado <- if ("deleted" %in% names(usuarios))   usuarios$deleted %in% TRUE   else rep(FALSE, nrow(usuarios))
  cliente <- as.character(usuarios$tier) %in% niveles_cliente()
  unique(.mf_usuario(usuarios$username[activo & !borrado & cliente]))
}

# Codes of what is wrong with a configuration that is on or being armed
# (character(0) = valid). `usuarios` (optional) checks the signers exist.
multifirma_validar <- function(cfg, usuarios = NULL) {
  r <- MULTIFIRMA_REGLAS
  out <- character()
  if (!identical(length(cfg$quien_cambia), 1L) || !cfg$quien_cambia %in% MULTIFIRMA_QUIEN_CAMBIA) out <- c(out, "quien_cambia")
  if (!cfg$estado %in% c("apagada", "armando", "encendida")) out <- c(out, "estado")
  if (identical(cfg$estado, "apagada")) return(out)
  if (length(setdiff(cfg$acciones, MULTIFIRMA_ACCIONES))) out <- c(out, "accion_desconocida")
  f <- cfg$firmantes
  u <- .mf_usuario(f$usuario)
  n <- length(u)
  if (n < r$min_firmantes) out <- c(out, "firmantes_pocos")
  if (n > r$max_firmantes) out <- c(out, "firmantes_muchos")
  if (anyDuplicated(u) || any(is.na(u) | !nzchar(u))) out <- c(out, "firmante_repetido")
  if (sum(f$obligatorio %in% TRUE) > 1L) out <- c(out, "obligatorio_varios")
  m <- suppressWarnings(as.integer(cfg$m))
  if (length(m) != 1L || is.na(m) || m < r$min_m || m > n - 1L) out <- c(out, "m_invalido")
  if (!is.null(usuarios) && length(setdiff(u, multifirma_elegibles(usuarios)))) out <- c(out, "firmante_no_elegible")
  unique(out)
}

multifirma_protege <- function(cfg, accion) {
  if (!accion %in% c(MULTIFIRMA_ACCIONES, MULTIFIRMA_ACCIONES_INTERNAS)) stop("[multifirma] acción desconocida: ", accion, call. = FALSE)
  identical(cfg$estado, "encendida") && (accion %in% MULTIFIRMA_ACCIONES_CONFIG || accion %in% cfg$acciones)
}

# Signers whose signature counts now (not suspended).
.mf_vigentes <- function(cfg) {
  f <- cfg$firmantes
  .mf_usuario(f$usuario[is.na(f$suspendido_en) | !nzchar(f$suspendido_en)])
}

# Valid signatures in `firmas` under `cfg`, and whether they are enough:
# M of the signers whose signature counts, including the mandatory one.
multifirma_conteo <- function(cfg, firmas) {
  quienes <- unique(.mf_usuario(firmas$usuario))
  validas <- intersect(quienes, .mf_vigentes(cfg))
  oblig <- .mf_usuario(cfg$firmantes$usuario[cfg$firmantes$obligatorio %in% TRUE])
  lista <- length(validas) >= as.integer(cfg$m) && all(oblig %in% validas)
  list(validas = validas, faltan = max(0L, as.integer(cfg$m) - length(validas)),
       falta_obligatorio = length(oblig) > 0L && !all(oblig %in% validas), lista = isTRUE(lista))
}

# Can M signatures still be gathered? FALSE -> only a HopDesk intervention.
multifirma_alcanzable <- function(cfg) {
  if (!identical(cfg$estado, "encendida")) return(TRUE)
  vig <- .mf_vigentes(cfg)
  oblig <- .mf_usuario(cfg$firmantes$usuario[cfg$firmantes$obligatorio %in% TRUE])
  length(vig) >= as.integer(cfg$m) && all(oblig %in% vig)
}

# Why `usuario` may not sign `prop` now ("ok" if they may).
multifirma_motivo_firma <- function(cfg, prop, usuario, metodo, contrasena_cambiada_en = NA, ahora = Sys.time()) {
  u <- .mf_usuario(usuario)
  if (!metodo %in% MULTIFIRMA_METODOS) return("metodo")
  if (!identical(prop$estado, "pendiente")) return("no_pendiente")
  if (!is.na(prop$vence_en) && .mf_utc(ahora) >= .mf_utc(prop$vence_en)) return("vencida")
  if (!u %in% .mf_usuario(cfg$firmantes$usuario)) return("no_firmante")
  if (!u %in% .mf_vigentes(cfg)) return("suspendido")
  if (prop$accion %in% MULTIFIRMA_OBJETIVO_USUARIO && identical(u, .mf_usuario(prop$objetivo))) return("es_objetivo")
  firmas <- .mf_de_json_filas(prop$firmas, .mf_firmas_vacias())
  if (u %in% .mf_usuario(firmas$usuario)) return("ya_firmo")
  .mf_motivo_contrasena(metodo, contrasena_cambiada_en, ahora)
}

.mf_motivo_contrasena <- function(metodo, contrasena_cambiada_en, ahora) {
  cambio <- if (inherits(contrasena_cambiada_en, "POSIXct")) contrasena_cambiada_en else .mf_de_iso(contrasena_cambiada_en)
  if (identical(metodo, "contrasena") && length(cambio) == 1L && !is.na(cambio) &&
      as.numeric(difftime(.mf_utc(ahora), cambio, units = "hours")) < MULTIFIRMA_REGLAS$espera_contrasena_horas)
    return("contrasena_reciente")
  "ok"
}

# ── Reads (strict: a failed read stop()s) ────────────────────────────────────

multifirma_leer <- function(cid) {
  x <- .s3_leer_para_escribir(MULTIFIRMA_KEY, .mf_cid(cid))
  .mf_fila_a_config(if (is.null(x)) NULL else .hd_admin_completar(x, .schema_multifirma))
}

# "libre" | "protegida" | "error". The hooks deny on "error".
# ── Accounts: which change needs the signatures ─────────────────────────────
# One account as multifirma looks at it (NULL = there is none): its tier,
# whether it is live, and the critical permissions it ends up with (tier
# defaults, the client's tier settings and its own, as permisos_resueltos()).
.mf_cuenta <- function(fila, config = NULL) {
  if (is.null(fila) || (is.data.frame(fila) && !nrow(fila))) return(NULL)
  g <- function(k) { x <- fila[[k]]; if (is.null(x) || !length(x)) NA else x[[1]] }
  tier <- as.character(g("tier"))
  perm <- permisos_resueltos(tier, if (is.na(g("permisos"))) "{}" else as.character(g("permisos")), config)
  list(usuario = .mf_usuario(g("username")), tier = tier,
       viva = isTRUE(as.logical(g("activo"))) && !isTRUE(as.logical(g("deleted"))),
       criticos = intersect(names(perm)[perm %in% TRUE], MULTIFIRMA_PERMISOS_CRITICOS))
}

# antes / despues: the account's row before and after (NULL = none).
# Waits for the signatures: creating, or reactivating, a live account of a
# "firmas" tier or with a critical permission; reactivating any account;
# raising one to a "firmas" tier; giving it a critical permission it did not
# have; and deactivating, deleting or demoting a signer. Pure.
multifirma_usuario_requiere <- function(antes, despues, firmantes = character(), config = NULL) {
  a <- .mf_cuenta(antes, config); d <- .mf_cuenta(despues, config)
  if (!is.null(a) && a$viva && a$usuario %in% .mf_usuario(firmantes)) {
    if (is.null(d) || !d$viva) return(TRUE)
    if (!isTRUE(tier_rank(d$tier) >= tier_rank(a$tier))) return(TRUE)
  }
  if (is.null(d) || !d$viva) return(FALSE)
  if (is.null(a)) return(nivel_pide_firmas(d$tier) || length(d$criticos) > 0L)
  if (!a$viva) return(TRUE)
  (nivel_pide_firmas(d$tier) && !nivel_pide_firmas(a$tier)) || length(setdiff(d$criticos, a$criticos)) > 0L
}

# A client tier's settings change (tiers_config.rds): it waits when the tier
# gains a critical permission. antes / despues: the tier's stored lists.
multifirma_nivel_requiere <- function(tier, antes, despues)
  length(multifirma_nivel_criticos(tier, antes, despues)) > 0L
# The critical permissions the tier gains.
multifirma_nivel_criticos <- function(tier, antes, despues) {
  ca <- function(cfg) { p <- permisos_resueltos(tier, "{}", if (is.null(cfg)) NULL else stats::setNames(list(cfg), tier))
                        intersect(names(p)[p %in% TRUE], MULTIFIRMA_PERMISOS_CRITICOS) }
  setdiff(ca(despues), ca(antes))
}

# An invitation of this tier would create an account that needs the
# signatures: it is not sent, and an older one is not activated. A failed
# read stops (the send says so; the activation page says "try again").
multifirma_invitacion_bloqueada <- function(cid, tier) {
  cfg <- multifirma_leer(cid)
  if (!multifirma_protege(cfg, "usuarios")) return(FALSE)
  config <- .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)
  multifirma_usuario_requiere(NULL, list(username = "", tier = tier, permisos = "{}", activo = TRUE, deleted = FALSE),
                              config = if (is.list(config)) config else NULL)
}

multifirma_estado_accion <- function(cid, accion) {
  cfg <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
  if (is.null(cfg)) return("error")
  if (multifirma_protege(cfg, accion)) "protegida" else "libre"
}

# Expired proposals are shown as "vencida" even before a write records it.
.mf_vencer <- function(props, ahora) {
  if (!nrow(props)) return(props)
  v <- props$estado %in% "pendiente" & !is.na(props$vence_en) & .mf_utc(props$vence_en) <= .mf_utc(ahora)
  props$estado[v] <- "vencida"
  props$cerrada_en[v] <- .mf_utc(props$vence_en[v])
  props
}

multifirma_propuestas_leer <- function(cid, ahora = Sys.time()) {
  x <- .s3_leer_para_escribir(MULTIFIRMA_PROPUESTAS_KEY, .mf_cid(cid))
  .mf_vencer(.hd_admin_completar(x, .schema_multifirma_propuestas), ahora)
}

# ── Writes ───────────────────────────────────────────────────────────────────

modificar_multifirma_config <- function(cid, cambio, evento = NULL)
  modificar_tabla_completa(MULTIFIRMA_KEY, .mf_cid(cid), .schema_multifirma,
                           function(df) cambio(.mf_fila_a_config(df), df), evento = evento)

modificar_multifirma_propuestas <- function(cid, cambio, evento = NULL)
  modificar_tabla_completa(MULTIFIRMA_PROPUESTAS_KEY, .mf_cid(cid), .schema_multifirma_propuestas, cambio, evento = evento)

.mf_res <- function(ok, motivo = if (ok) "ok" else NA_character_, ...) c(list(ok = ok, motivo = motivo), list(...))

# Arm it: apagada -> armando. Every signer then accepts within 7 days.
modificar_multifirma_armar <- function(cid, firmantes, m, obligatorio = NA_character_, acciones = setdiff(MULTIFIRMA_ACCIONES, "multifirma"),
                             por, usuarios, ahora = Sys.time(), evento = NULL) {
  res <- NULL
  modificar_multifirma_config(cid, function(cfg, df) {
    if (!identical(cfg$estado, "apagada")) { res <<- .mf_res(FALSE, "no_apagada"); return(df) }
    u <- .mf_usuario(firmantes)
    nuevo <- multifirma_config_apagada()
    nuevo$estado <- "armando"; nuevo$m <- as.integer(m); nuevo$acciones <- as.character(acciones)
    nuevo$firmantes <- data.frame(usuario = u, obligatorio = u %in% .mf_usuario(obligatorio),
                                  acepto_en = NA_character_, suspendido_en = NA_character_, stringsAsFactors = FALSE)
    nuevo$armado_vence_en <- .mf_utc(ahora) + MULTIFIRMA_REGLAS$armado_dias * 86400
    nuevo$cambiada_por <- .mf_usuario(por); nuevo$cambiada_en <- .mf_utc(ahora)
    cod <- multifirma_validar(nuevo, usuarios)
    if (length(cod)) { res <<- .mf_res(FALSE, "config_invalida", detalle = cod); return(df) }
    res <<- .mf_res(TRUE)
    .mf_config_a_fila(nuevo)
  }, evento = evento)
  res
}

# A signer accepts by signing (huella or password typed now). When all
# have, it is on. Past the 7 days, it goes back to apagada.
modificar_multifirma_aceptar <- function(cid, usuario, metodo, contrasena_cambiada_en = NA, ahora = Sys.time(), evento = NULL) {
  res <- NULL
  u <- .mf_usuario(usuario)
  modificar_multifirma_config(cid, function(cfg, df) {
    if (!identical(cfg$estado, "armando")) { res <<- .mf_res(FALSE, "no_armando"); return(df) }
    if (.mf_utc(ahora) >= .mf_utc(cfg$armado_vence_en)) {
      res <<- .mf_res(FALSE, "armado_vencido")
      apagada <- multifirma_config_apagada(); apagada$cambiada_por <- "sistema"; apagada$cambiada_en <- .mf_utc(ahora)
      return(.mf_config_a_fila(apagada))
    }
    if (!metodo %in% MULTIFIRMA_METODOS) { res <<- .mf_res(FALSE, "metodo"); return(df) }
    i <- match(u, .mf_usuario(cfg$firmantes$usuario))
    if (is.na(i)) { res <<- .mf_res(FALSE, "no_firmante"); return(df) }
    if (!is.na(cfg$firmantes$acepto_en[i])) { res <<- .mf_res(FALSE, "ya_firmo"); return(df) }
    m <- .mf_motivo_contrasena(metodo, contrasena_cambiada_en, ahora)
    if (!identical(m, "ok")) { res <<- .mf_res(FALSE, m); return(df) }
    cfg$firmantes$acepto_en[i] <- .mf_iso(ahora)
    if (all(!is.na(cfg$firmantes$acepto_en))) { cfg$estado <- "encendida"; cfg$armado_vence_en <- as.POSIXct(NA, tz = "UTC") }
    cfg$cambiada_por <- u; cfg$cambiada_en <- .mf_utc(ahora)
    res <<- .mf_res(TRUE, encendida = identical(cfg$estado, "encendida"))
    .mf_config_a_fila(cfg)
  }, evento = evento)
  res
}

# Cancel while arming: closes, so no signature.
modificar_multifirma_cancelar_armado <- function(cid, por, ahora = Sys.time(), evento = NULL) {
  res <- NULL
  modificar_multifirma_config(cid, function(cfg, df) {
    if (!identical(cfg$estado, "armando")) { res <<- .mf_res(FALSE, "no_armando"); return(df) }
    apagada <- multifirma_config_apagada(); apagada$cambiada_por <- .mf_usuario(por); apagada$cambiada_en <- .mf_utc(ahora)
    res <<- .mf_res(TRUE)
    .mf_config_a_fila(apagada)
  }, evento = evento)
  res
}

# A signer suspends their own signature at once (it closes). It only comes
# back through a signed change or an intervention.
modificar_multifirma_suspender_firma <- function(cid, usuario, ahora = Sys.time(), evento = NULL) {
  res <- NULL
  u <- .mf_usuario(usuario)
  modificar_multifirma_config(cid, function(cfg, df) {
    if (!identical(cfg$estado, "encendida")) { res <<- .mf_res(FALSE, "no_encendida"); return(df) }
    i <- match(u, .mf_usuario(cfg$firmantes$usuario))
    if (is.na(i)) { res <<- .mf_res(FALSE, "no_firmante"); return(df) }
    if (!is.na(cfg$firmantes$suspendido_en[i])) { res <<- .mf_res(TRUE, alcanzable = multifirma_alcanzable(cfg)); return(df) }
    cfg$firmantes$suspendido_en[i] <- .mf_iso(ahora)
    cfg$cambiada_por <- u; cfg$cambiada_en <- .mf_utc(ahora)
    res <<- .mf_res(TRUE, alcanzable = multifirma_alcanzable(cfg))
    .mf_config_a_fila(cfg)
  }, evento = evento)
  res
}

# Propose a protected change. `cambio` is an R value, stored as JSON and
# applied as read back from that JSON. For "multifirma", `cambio` is
# list(config = <the new configuration>) and the target hash is computed
# here. Returns list(ok, motivo, id, cambio_sha256).
modificar_multifirma_proponer <- function(cid, accion, objetivo, cambio, objetivo_sha256 = NA_character_, por,
                                ahora = Sys.time(), usuarios = NULL, evento = NULL) {
  cfg <- multifirma_leer(cid)
  if (!multifirma_protege(cfg, accion)) return(.mf_res(FALSE, "no_protegida"))
  if (accion %in% MULTIFIRMA_ACCIONES_CONFIG) {
    # "nadie": the configuration changes only through an intervention, whose
    # case A is this same proposal under the internal action "intervencion".
    if (identical(accion, "multifirma") && identical(cfg$quien_cambia, "nadie")) return(.mf_res(FALSE, "nadie"))
    if (identical(accion, "intervencion") && !identical(cfg$quien_cambia, "nadie")) return(.mf_res(FALSE, "no_nadie"))
    nueva <- .mf_config_de_cambio(cambio)
    cod <- if (!nueva$estado %in% c("encendida", "apagada")) "estado"
           else if (identical(nueva$estado, "apagada")) character() else multifirma_validar(nueva, usuarios)
    if (length(cod)) return(.mf_res(FALSE, "config_invalida", detalle = cod))
    objetivo <- "config"
    objetivo_sha256 <- multifirma_config_sha256(cfg)
  }
  if (is.na(objetivo_sha256) || !nzchar(objetivo_sha256)) return(.mf_res(FALSE, "sin_objetivo"))
  texto <- as.character(jsonlite::toJSON(cambio, auto_unbox = TRUE, digits = NA, na = "null", null = "null", dataframe = "rows"))
  fila <- data.frame(id = uuid::UUIDgenerate(), accion = accion, objetivo = as.character(objetivo),
                     cambio = texto, cambio_sha256 = .mf_sha_texto(texto), objetivo_sha256 = objetivo_sha256,
                     propuesta_por = .mf_usuario(por), propuesta_en = .mf_utc(ahora),
                     vence_en = .mf_utc(ahora) + MULTIFIRMA_REGLAS$vence_horas * 3600,
                     firmas = .mf_a_json(.mf_firmas_vacias()), rechazada_por = NA_character_, motivo = NA_character_,
                     estado = "pendiente", cerrada_en = as.POSIXct(NA, tz = "UTC"), stringsAsFactors = FALSE)
  modificar_multifirma_propuestas(cid, function(df) .hd_admin_agregar(df, fila), evento = evento)
  .mf_res(TRUE, id = fila$id, cambio_sha256 = fila$cambio_sha256)
}

# A multifirma change's new configuration, from the R value or its JSON.
.mf_config_de_cambio <- function(cambio) {
  c0 <- cambio$config
  f <- c0$firmantes
  f <- if (is.data.frame(f)) f else if (length(f)) as.data.frame(do.call(rbind, lapply(f, as.data.frame)), stringsAsFactors = FALSE) else .mf_firmantes_vacios()
  for (col in setdiff(names(.mf_firmantes_vacios()), names(f))) f[[col]] <- rep(NA, nrow(f))
  f <- f[, names(.mf_firmantes_vacios()), drop = FALSE]
  f$usuario <- .mf_usuario(f$usuario); f$obligatorio <- f$obligatorio %in% TRUE
  f$acepto_en <- as.character(f$acepto_en); f$suspendido_en <- as.character(f$suspendido_en)
  list(estado = as.character(c0$estado %||% "encendida"), m = as.integer(c0$m %||% NA),
       acciones = as.character(unlist(c0$acciones %||% character())),
       quien_cambia = as.character(c0$quien_cambia %||% "firmantes"), firmantes = f,
       armado_vence_en = as.POSIXct(NA, tz = "UTC"), cambiada_por = NA_character_,
       cambiada_en = as.POSIXct(NA, tz = "UTC"))
}

.mf_fila_prop <- function(df, id) {
  i <- match(id, df$id)
  if (is.na(i)) NULL else i
}

# Sign. The caller has already verified the passkey (contexto =
# cambio_sha256) or the password typed now; `metodo` says which.
# Returns list(ok, motivo, lista, faltan).
modificar_multifirma_firmar <- function(cid, propuesta_id, usuario, metodo, contrasena_cambiada_en = NA, ahora = Sys.time(), evento = NULL) {
  force(propuesta_id); force(ahora)   # evaluated now, never inside the write
  cfg <- multifirma_leer(cid)
  res <- NULL
  modificar_multifirma_propuestas(cid, function(df) {
    i <- .mf_fila_prop(df, propuesta_id)
    if (is.null(i)) { res <<- .mf_res(FALSE, "no_existe"); return(df) }
    motivo <- multifirma_motivo_firma(cfg, df[i, , drop = FALSE], usuario, metodo, contrasena_cambiada_en, ahora)
    if (identical(motivo, "vencida")) {
      res <<- .mf_res(FALSE, "vencida")
      df$estado[i] <- "vencida"; df$cerrada_en[i] <- .mf_utc(df$vence_en[i])
      return(df)
    }
    if (!identical(motivo, "ok")) { res <<- .mf_res(FALSE, motivo); return(df) }
    firmas <- .mf_de_json_filas(df$firmas[i], .mf_firmas_vacias())
    firmas <- rbind(firmas, data.frame(usuario = .mf_usuario(usuario), en = .mf_iso(ahora), metodo = metodo, stringsAsFactors = FALSE))
    df$firmas[i] <- .mf_a_json(firmas)
    cu <- multifirma_conteo(cfg, firmas)
    res <<- .mf_res(TRUE, lista = cu$lista, faltan = cu$faltan, falta_obligatorio = cu$falta_obligatorio)
    df
  }, evento = evento)
  res
}

# Reject: any signer, suspended or not (it closes). Kills this proposal only.
modificar_multifirma_rechazar <- function(cid, propuesta_id, usuario, motivo = NA_character_, ahora = Sys.time(), evento = NULL) {
  force(propuesta_id); force(ahora)   # evaluated now, never inside the write
  cfg <- multifirma_leer(cid)
  u <- .mf_usuario(usuario)
  res <- NULL
  modificar_multifirma_propuestas(cid, function(df) {
    i <- .mf_fila_prop(df, propuesta_id)
    if (is.null(i)) { res <<- .mf_res(FALSE, "no_existe"); return(df) }
    if (!identical(df$estado[i], "pendiente")) { res <<- .mf_res(FALSE, "no_pendiente"); return(df) }
    if (!u %in% .mf_usuario(cfg$firmantes$usuario)) { res <<- .mf_res(FALSE, "no_firmante"); return(df) }
    df$estado[i] <- "rechazada"; df$rechazada_por[i] <- u
    df$motivo[i] <- as.character(motivo); df$cerrada_en[i] <- .mf_utc(ahora)
    res <<- .mf_res(TRUE)
    df
  }, evento = evento)
  res
}

# Apply a fully signed proposal. `objetivo_sha256_actual` is the target's
# hash read right now by the caller; `aplicar(cambio, evento)` is the
# module's own single writer (it re-reads with If-Match itself); its evento
# is the second write of this action (T72-E, a "/parte" of `evento`). For "multifirma" both
# are internal. Steps: claim (pendiente -> aplicando, If-Match: only one
# session wins), check, apply, mark aplicada; a failed apply gives the
# claim back. Returns list(ok, motivo).
modificar_multifirma_aplicar <- function(cid, propuesta_id, objetivo_sha256_actual = NA_character_, aplicar = NULL,
                               ahora = Sys.time(), evento = NULL) {
  force(propuesta_id); force(ahora)   # evaluated now, never inside the write
  cfg <- multifirma_leer(cid)
  prop <- NULL; res <- NULL
  marcar <- function(df, i, estado) { df$estado[i] <- estado; df$cerrada_en[i] <- .mf_utc(ahora); df }
  modificar_multifirma_propuestas(cid, function(df) {
    prop <<- NULL
    i <- .mf_fila_prop(df, propuesta_id)
    if (is.null(i)) { res <<- .mf_res(FALSE, "no_existe"); return(df) }
    reclamo_viejo <- identical(df$estado[i], "aplicando") && !is.na(df$cerrada_en[i]) &&
      as.numeric(difftime(.mf_utc(ahora), .mf_utc(df$cerrada_en[i]), units = "mins")) > MULTIFIRMA_REGLAS$reclamo_minutos
    if (!identical(df$estado[i], "pendiente") && !reclamo_viejo) { res <<- .mf_res(FALSE, "no_pendiente"); return(df) }
    if (.mf_utc(ahora) >= .mf_utc(df$vence_en[i])) { res <<- .mf_res(FALSE, "vencida"); return(marcar(df, i, "vencida")) }
    if (!identical(cfg$estado, "encendida")) { res <<- .mf_res(FALSE, "no_encendida"); return(marcar(df, i, "caducada")) }
    firmas <- .mf_de_json_filas(df$firmas[i], .mf_firmas_vacias())
    if (!multifirma_conteo(cfg, firmas)$lista) { res <<- .mf_res(FALSE, "faltan_firmas"); return(df) }
    if (!identical(.mf_sha_texto(df$cambio[i]), df$cambio_sha256[i])) { res <<- .mf_res(FALSE, "cambio_alterado"); return(marcar(df, i, "caducada")) }
    actual <- if (df$accion[i] %in% MULTIFIRMA_ACCIONES_CONFIG) multifirma_config_sha256(cfg) else objetivo_sha256_actual
    if (!identical(as.character(actual), df$objetivo_sha256[i])) { res <<- .mf_res(FALSE, "caducada"); return(marcar(df, i, "caducada")) }
    prop <<- df[i, , drop = FALSE]
    marcar(df, i, "aplicando")
  })
  if (is.null(prop)) return(res)
  cambio <- jsonlite::fromJSON(prop$cambio, simplifyVector = TRUE)
  parte <- if (is.list(evento)) evento_parte_de(evento$accion, evento$modulo, evento$usuario, evento$home) else NULL
  aplicado <- tryCatch({
    if (identical(prop$accion, "multifirma")) modificar_multifirma_aplicar_config(cid, prop, cambio, ahora, evento = parte)
    # Case A of the intervention: «applying» the signed request creates it
    # in hd-admin (R/multifirma_intervencion.R); the configuration waits.
    else if (identical(prop$accion, "intervencion")) modificar_multifirma_intervencion_desde_propuesta(cid, prop, ahora, evento = parte)
    else aplicar(cambio, parte)
    TRUE
  }, error = function(e) { message("[multifirma] no se aplicó ", prop$id, ": ", conditionMessage(e)); FALSE })
  final <- if (isTRUE(aplicado)) "aplicada" else "pendiente"
  modificar_multifirma_propuestas(cid, function(df) {
    i <- .mf_fila_prop(df, propuesta_id)
    if (is.null(i) || !identical(df$estado[i], "aplicando")) return(df)
    df$estado[i] <- final
    df$cerrada_en[i] <- if (identical(final, "aplicada")) .mf_utc(ahora) else as.POSIXct(NA, tz = "UTC")
    df
  }, evento = if (isTRUE(aplicado)) evento else NULL)
  if (isTRUE(aplicado)) .mf_res(TRUE) else .mf_res(FALSE, "error_aplicar")
}

# The configuration change itself, with If-Match: if the configuration moved
# since the check, nothing is written and the caller's claim is given back.
modificar_multifirma_aplicar_config <- function(cid, prop, cambio, ahora, evento = NULL) {
  nueva <- .mf_config_de_cambio(cambio)
  modificar_multifirma_config(cid, function(cfg, df) {
    if (!identical(multifirma_config_sha256(cfg), prop$objetivo_sha256))
      stop("la configuración cambió", call. = FALSE)
    if (identical(nueva$estado, "apagada")) nueva <- multifirma_config_apagada()
    nueva$cambiada_por <- .mf_usuario(prop$propuesta_por); nueva$cambiada_en <- .mf_utc(ahora)
    .mf_config_a_fila(nueva)
  }, evento = evento)
  invisible(TRUE)
}
