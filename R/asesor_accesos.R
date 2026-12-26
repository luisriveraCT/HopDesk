# =============================================================================
# R/asesor_accesos.R -- temporary access to «Bitácora del asesor» for HopDesk
# staff (E2_asesor_contexto_bitacora_paso0.md §2.4 and §3; paso 1, part 3).
#
# Its own table, hd-admin/asesor_accesos.rds, with hop_grants' columns but
# never in hop_grants: a row here must never open a visit to the client
# (hop_grants has at least 8 readers that decide visits). Given by whoever
# holds can_read_asesor_bitacora AND can_manage_hopdesk_perms, to one staff
# account, for one client, for 1, 8, 24 or 72 hours: there is no "never
# expires". Revoked, it ends at once: the screen asks again with a strict read
# on every read, and a failed read is no access.
#
# What is done with an access (conversations opened, copy groups, print
# attempts) is counted in its own row (an If-Match write per event, right
# after the screen logs the action; asesor_bitacora_registrar()). When it ends, the top
# tier gets a summary in HopDesk's notifications: revoked, at once; expired,
# from the first screen that notices (Accesos, or the viewer of whoever held
# it). resumen_enviado, written with If-Match, sends it once. Nothing is read
# at the app's start. Everything is class S with home hd-admin: the client
# sees nothing (Luis, 2026-12-25 PM; the Coordinador, 12-25 19:15).
# =============================================================================

ASESOR_ACCESOS_LLAVE <- "asesor_accesos.rds"
ASESOR_ACCESOS_HORAS <- c(1L, 8L, 24L, 72L)
.ASESOR_ACCESOS_CONTADORES <- c("abiertas", "copias", "impresiones")

.schema_asesor_accesos <- function() data.frame(
  id = character(), grantee = character(), client_id = character(), granted_by = character(),
  granted_at = as.POSIXct(character(), tz = "UTC"), expires_at = as.POSIXct(character(), tz = "UTC"),
  revoked = logical(), revoked_by = character(), revoked_at = as.POSIXct(character(), tz = "UTC"),
  abiertas = integer(), copias = integer(), impresiones = integer(), resumen_enviado = logical(),
  stringsAsFactors = FALSE)

# Strict: a failed read stop()s (never "no accesses"); no file yet is empty.
asesor_accesos_leer <- function() leer_hd_admin(ASESOR_ACCESOS_LLAVE, .schema_asesor_accesos)

# Live: not revoked, with an expiry still ahead (a row without one is never live).
.asesor_acceso_vivo <- function(a, ahora = Sys.time()) {
  if (!is.data.frame(a) || !nrow(a)) return(logical())
  exp <- as.POSIXct(a$expires_at)
  !(a$revoked %in% TRUE) & !is.na(exp) & exp > ahora
}
# Ended: revoked, or its expiry has passed.
.asesor_acceso_terminado <- function(a, ahora = Sys.time()) {
  if (!is.data.frame(a) || !nrow(a)) return(logical())
  exp <- as.POSIXct(a$expires_at)
  (a$revoked %in% TRUE) | (!is.na(exp) & exp <= ahora)
}

# The id of `me`'s live access to `cid` (the one that lasts longest), or NA.
asesor_acceso_vigente <- function(accesos, me, cid, ahora = Sys.time()) {
  if (!is.data.frame(accesos) || !nrow(accesos) || !length(me) || !length(cid)) return(NA_character_)
  i <- which(.asesor_acceso_vivo(accesos, ahora) & accesos$grantee %in% me & accesos$client_id %in% cid)
  if (!length(i)) return(NA_character_)
  as.character(accesos$id[i[which.max(as.numeric(as.POSIXct(accesos$expires_at[i])))]])
}

# The clients `me` has a live access to.
asesor_accesos_clientes <- function(accesos, me, ahora = Sys.time()) {
  if (!is.data.frame(accesos) || !nrow(accesos) || !length(me)) return(character())
  unique(as.character(accesos$client_id[.asesor_acceso_vivo(accesos, ahora) & accesos$grantee %in% me]))
}

# Gives one access; returns its id. A failed read or write stop()s.
asesor_acceso_dar <- function(grantee, cid, horas, por, ahora = Sys.time()) {
  horas <- suppressWarnings(as.integer(horas))
  if (length(horas) != 1L || !horas %in% ASESOR_ACCESOS_HORAS) stop("asesor_acceso_dar: duracion no valida", call. = FALSE)
  for (x in list(grantee, cid, por))
    if (length(x) != 1L || is.na(x) || !nzchar(x)) stop("asesor_acceso_dar: falta quien o el cliente", call. = FALSE)
  if (identical(cid, .HD_ADMIN_CID)) stop("asesor_acceso_dar: la bitacora interna no se presta", call. = FALSE)
  ahora <- as.POSIXct(ahora, tz = "UTC")
  fila <- data.frame(id = uuid::UUIDgenerate(), grantee = grantee, client_id = cid, granted_by = por,
                     granted_at = ahora, expires_at = ahora + horas * 3600, revoked = FALSE,
                     revoked_by = NA_character_, revoked_at = as.POSIXct(NA, tz = "UTC"),
                     abiertas = 0L, copias = 0L, impresiones = 0L, resumen_enviado = FALSE, stringsAsFactors = FALSE)
  modificar_hd_admin(ASESOR_ACCESOS_LLAVE, .schema_asesor_accesos, function(a) .hd_admin_agregar(a, fila),
    evento = list(usuario = por, modulo = "asesor_bitacora", accion = "asesor_acceso_dar", target_id = fila$id,
                  descripcion = tr("niveles.asesor_accesos.log.dar", usuario = grantee, cliente = cid, horas = horas),
                  home = .T87_CASA_STAFF))
  fila$id
}

# Revokes one access (already revoked: nothing changes). Returns its row as
# written, NULL when the id is not there. A failed read or write stop()s.
asesor_acceso_revocar <- function(id, por, ahora = Sys.time()) {
  if (length(id) != 1L || is.na(id) || !nzchar(id)) stop("asesor_acceso_revocar: sin id", call. = FALSE)
  d <- modificar_hd_admin(ASESOR_ACCESOS_LLAVE, .schema_asesor_accesos, function(a) {
    i <- which(a$id %in% id & !(a$revoked %in% TRUE))
    if (length(i)) {
      a$revoked[i] <- TRUE; a$revoked_by[i] <- por; a$revoked_at[i] <- as.POSIXct(ahora, tz = "UTC")
    }
    a
  }, evento = list(usuario = por, modulo = "asesor_bitacora", accion = "asesor_acceso_revocar", target_id = id,
                   descripcion = tr("niveles.asesor_accesos.log.revocar"), home = .T87_CASA_STAFF))
  f <- d[d$id %in% id, , drop = FALSE]
  if (nrow(f)) f[1, , drop = FALSE] else NULL
}

# One action on «Bitácora del asesor», logged: class S with home hd-admin
# (the client sees nothing). Under a temporary access (`acceso`, its id),
# its counter `campo` then goes up by `n`, a write with its own event
# (asesor_acceso_contar, class S in hd-admin: which action, which access).
# Neither failure stops the screen: each leaves a line in stderr.
asesor_bitacora_registrar <- function(quien, accion, cid, descripcion, target_id = NA_character_, metadata = NULL,
                                      acceso = NA_character_, campo = NULL, n = 1L) {
  quien <- quien %||% "desconocido"
  if (!is.null(campo) && !isTRUE(campo %in% .ASESOR_ACCESOS_CONTADORES))
    stop("asesor_bitacora_registrar: contador no valido", call. = FALSE)
  tryCatch(log_action(quien, module = "asesor_bitacora", action = accion, description = descripcion,
                      target_id = target_id, metadata = metadata, client_id = cid,
                      viewer_home_client_id = .T87_CASA_STAFF),
           error = function(e) cat(sprintf("[ASESOR] bitacora: registro %s fallido: %s\n", accion, conditionMessage(e)), file = stderr()))
  n <- suppressWarnings(as.integer(n))
  if (length(acceso) != 1L || is.na(acceso) || !nzchar(acceso) || is.null(campo) ||
      length(n) != 1L || is.na(n) || n < 1L) return(invisible(NULL))
  tryCatch(modificar_hd_admin(ASESOR_ACCESOS_LLAVE, .schema_asesor_accesos, function(a) {
    i <- which(a$id %in% acceso)
    if (length(i)) a[[campo]][i] <- (ifelse(is.na(a[[campo]][i]), 0L, as.integer(a[[campo]][i]))) + n
    a
  }, evento = list(usuario = quien, modulo = "asesor_bitacora", accion = "asesor_acceso_contar", target_id = acceso,
                   descripcion = tr("niveles.asesor_accesos.log.contar", accion = accion, n = n),
                   metadata = list(accion = accion, campo = campo, n = n, cliente = cid), home = .T87_CASA_STAFF)),
  error = function(e) cat(sprintf("[ASESOR] acceso: contador %s no guardado (acceso %s): %s\n", campo, acceso, conditionMessage(e)),
                          file = stderr()))
  invisible(NULL)
}

# The summary of an ended access, for HopDesk's notifications.
asesor_acceso_resumen_texto <- function(f, cliente = f$client_id) {
  ent <- function(x) { x <- suppressWarnings(as.integer(x)); if (length(x) != 1L || is.na(x)) 0L else x }
  tr("niveles.asesor_accesos.resumen", usuario = f$grantee, cliente = cliente,
     motivo = tr(if (isTRUE(f$revoked)) "niveles.asesor_accesos.motivo.revocado" else "niveles.asesor_accesos.motivo.vencido"),
     abiertas = ent(f$abiertas), copias = ent(f$copias), impresiones = ent(f$impresiones))
}

# Sends the summary of every ended access that has not had one, once: the
# rows are marked with If-Match first, then announced. Returns the ids
# announced. A failed read or write stop()s (callers say nothing and try at
# the next look). nombre_cliente(cid): the name to show.
asesor_accesos_resumir <- function(ahora = Sys.time(), nombre_cliente = function(cid) cid,
                                   avisar = append_hd_notification) {
  a <- asesor_accesos_leer()
  if (!any(.asesor_acceso_terminado(a, ahora) & !(a$resumen_enviado %in% TRUE))) return(invisible(character()))
  marcados <- character()
  d <- modificar_hd_admin(ASESOR_ACCESOS_LLAVE, .schema_asesor_accesos, function(x) {
    i <- which(.asesor_acceso_terminado(x, ahora) & !(x$resumen_enviado %in% TRUE))
    marcados <<- as.character(x$id[i])
    x$resumen_enviado[i] <- TRUE
    x
  }, evento = evento_sistema("asesor_accesos", "asesor_acceso_resumen"))
  for (id in marcados) {
    f <- d[d$id %in% id, , drop = FALSE][1, , drop = FALSE]
    nombre <- tryCatch(nombre_cliente(f$client_id), error = function(e) f$client_id)
    avisar(type = "asesor_acceso_fin", client_id = .HD_ADMIN_CID,
           message_text = asesor_acceso_resumen_texto(f, nombre %||% f$client_id),
           metadata = list(acceso = id, grantee = f$grantee, client_id = f$client_id, revocado = isTRUE(f$revoked),
                           abiertas = f$abiertas, copias = f$copias, impresiones = f$impresiones))
  }
  invisible(marcados)
}
