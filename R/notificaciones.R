# =============================================================================
# R/notificaciones.R -- T138 F3: the Notificaciones email
#
# Putting an A/B/C tag on a requisition (requisiciones_etiquetar(), R/
# requisiciones_persistence.R) adds one row per requisition to a queue,
# <cliente>/avisos/notificaciones_pendientes.rds. A job (scripts/
# notificaciones_job.R, every 15 minutes) emails each row once it is at
# least NOTIF_ESPERA_MIN old -- only if, at that moment, the requisition
# still carries THAT tag (the same tag row) and is not in the trash;
# otherwise the row is dropped without an email. So a tag put by mistake
# and fixed within the half hour never reaches anyone.
#
# One writer per file: the app only appends to the queue (.s3_modificar,
# rebase); the job never writes it and keeps its own record,
# <cliente>/avisos/notificaciones_enviadas.rds (both only grow): one row per
# recipient sent to, and one closing row per queue row (usuario NA) once it
# is done -- descartada, procesada or vencida. A re-run sends nothing twice.
#
# Who gets it (notif_destinatarios, R/notificaciones_correo.R): live client
# users who may see Requisiciones and hold can_receive_notifications
# (deduced from the weekly email's permission while nobody set it,
# R/permisos.R), plus whoever asked for the requisition unless they turned
# it off on purpose; never who put the tag (nobody is told of their own
# action).
#
# Staff and the TI tier see a Panorama aviso while a queue row is more than
# NOTIF_VIGIA_HORAS overdue (notif_vigia_avisos): a stopped job is noticed.
#
# Two files: this one, which app.R sources (the queue's keys and schemas,
# notif_cola_agregar(), the vigía), and R/notificaciones_correo.R, only the
# job's (the decision, the recipients and the email: they use the weekly
# email's helpers of R/avisos_correos.R, which only the job loads). The job
# loads both (NOTIF_JOB_ARCHIVOS, no shiny, no bslib).
# Pure but for notif_vigia_avisos() (a strict read); nothing runs at load.
# Never prints but the vigía's one line: the job's log is public.
# =============================================================================

NOTIF_PENDIENTES_KEY <- "avisos/notificaciones_pendientes.rds"
NOTIF_ENVIADAS_KEY   <- "avisos/notificaciones_enviadas.rds"
NOTIF_ESPERA_MIN     <- 30    # minutes a tag waits before its email
NOTIF_VENCE_HORAS    <- 24    # a row still not fully sent by then is closed (vencida)
NOTIF_VIGIA_HORAS    <- 2     # Panorama tells staff / TI once a row is this late
NOTIF_ESTADOS_CIERRE <- c("descartada", "procesada", "vencida")

.notif_t0 <- function() as.POSIXct(character(), tz = "UTC")
.schema_notif_pendientes <- function() tibble::tibble(
  id               = character(),   # notif_clave(): requisition | tag | when it was put
  requisicion_id   = character(),
  etiqueta         = character(),   # REQ_ETIQUETAS
  etiqueta_fila_id = character(),   # the tag's row in requisiciones_etiquetas.rds
  por              = character(),
  en               = .notif_t0(),
  # T165 §2: what the row is about. NA (every row written before) = "etiqueta".
  tipo             = character(),   # NOTIF_TIPOS
  ref_id           = character())   # por_aprobar: "alta" or the "reenviada" decision's id; decision: its id
.schema_notif_enviadas <- function() tibble::tibble(
  id        = character(),
  clave     = character(),          # the queue row's id
  usuario   = character(),          # NA on the row's closing
  estado    = character(),          # enviada | descartada | procesada | vencida
  motivo    = character(),
  en        = .notif_t0(),
  resend_id = character())

# T165 §2: the approval emails ride the same queue, wait and job.
#   por_aprobar -- a requisition waits for a decision: to whoever may approve
#                  (never its creator); sent only if it still waits, in the
#                  same round (ref_id).
#   decision    -- approved / returned / rejected: to its requester, with the
#                  comment; sent only if that decision is still the last one.
NOTIF_TIPOS <- c("etiqueta", "por_aprobar", "decision")
notif_tipo <- function(tipo) { t <- as.character(tipo); t[is.na(t) | !nzchar(t)] <- "etiqueta"; t }

# The queue with one approval row (por_aprobar or decision) for one
# requisition; idempotent by tipo | requisition | ref_id. Pure: the caller writes it.
notif_cola_agregar_aprob <- function(cola, requisicion_id, tipo, ref_id, por, en) {
  cola <- if (is.data.frame(cola)) cola else .schema_notif_pendientes()
  stopifnot(length(tipo) == 1L, tipo %in% setdiff(NOTIF_TIPOS, "etiqueta"))
  clave <- paste(tipo, requisicion_id, ref_id, sep = "|")
  if (clave %in% cola$id) return(cola)
  dplyr::bind_rows(cola, tibble::tibble(id = clave, requisicion_id = as.character(requisicion_id), etiqueta = NA_character_,
                                        etiqueta_fila_id = NA_character_, por = por %||% NA_character_,
                                        en = as.POSIXct(en, tz = "UTC"), tipo = tipo, ref_id = as.character(ref_id)))
}

# The idempotence key: requisition + tag + the moment it was put.
notif_clave <- function(requisicion_id, etiqueta, en)
  paste(requisicion_id, etiqueta, format(as.POSIXct(en, tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"), sep = "|")

# The queue with the tags just put (one row per requisition); a row already
# there (same key) is not added again. Pure: the caller writes it.
notif_cola_agregar <- function(cola, requisicion_ids, filas, etiqueta, por, en) {
  cola <- if (is.data.frame(cola)) cola else .schema_notif_pendientes()
  if (!length(requisicion_ids)) return(cola)
  en <- as.POSIXct(en, tz = "UTC")
  nuevas <- tibble::tibble(id = notif_clave(requisicion_ids, etiqueta, en), requisicion_id = as.character(requisicion_ids),
                           etiqueta = etiqueta, etiqueta_fila_id = as.character(filas), por = por %||% NA_character_, en = en)
  nuevas <- nuevas[!nuevas$id %in% cola$id, , drop = FALSE]
  if (!nrow(nuevas)) return(cola)
  dplyr::bind_rows(cola, nuevas)
}

# The queue rows whose wait is over and that no closing row ended. Pure.
notif_por_procesar <- function(cola, enviadas, ahora = Sys.time()) {
  if (!is.data.frame(cola) || !nrow(cola)) return(.schema_notif_pendientes())
  cerradas <- if (is.data.frame(enviadas) && nrow(enviadas))
    enviadas$clave[is.na(enviadas$usuario) & enviadas$estado %in% NOTIF_ESTADOS_CIERRE] else character()
  listo <- !is.na(cola$en) & cola$en <= as.POSIXct(ahora, tz = "UTC") - NOTIF_ESPERA_MIN * 60
  cola[listo & !cola$id %in% cerradas, , drop = FALSE]
}

# ── Vigía (Panorama) ─────────────────────────────────────────────────────────

# How many queue rows are more than NOTIF_VIGIA_HORAS past their send time
# and still open. Pure.
notif_atrasadas <- function(cola, enviadas, ahora = Sys.time()) {
  pend <- notif_por_procesar(cola, enviadas, ahora)
  if (!nrow(pend)) return(0L)
  limite <- as.POSIXct(ahora, tz = "UTC") - (NOTIF_ESPERA_MIN * 60 + NOTIF_VIGIA_HORAS * 3600)
  sum(pend$en < limite)
}

# The aviso, as an avisos row for avisos_visibles(client_id, usuario, df =),
# only for HopDesk staff and the TI tier (P-F3d); nobody else reads S3 for
# it. Computed when read, never stored: it goes away once the job catches
# up. A failed read shows nothing (it cannot tell) and says so in the log.
notif_vigia_avisos <- function(client_id, usuario, ahora = Sys.time()) {
  vacio <- .schema_avisos()
  niveles <- c(nivel_ti(), niveles_staff())
  if (is.null(usuario) || !isTRUE(usuario$tier %in% niveles)) return(vacio)
  leer <- function(k, s) tryCatch(leer_tabla_para_escribir(k, client_id, s), error = function(e) NULL)
  cola <- leer(NOTIF_PENDIENTES_KEY, .schema_notif_pendientes)
  env  <- if (!is.null(cola) && nrow(cola)) leer(NOTIF_ENVIADAS_KEY, .schema_notif_enviadas) else .schema_notif_enviadas()
  if (is.null(cola) || is.null(env)) { message("[notificaciones] vigía: no se pudo leer la cola"); return(vacio) }
  n <- notif_atrasadas(cola, env, ahora)
  if (!n) return(vacio)
  ahora_utc <- as.POSIXct(ahora, tz = "UTC")
  dplyr::bind_rows(vacio, tibble::tibble(
    id = "notif_vigia", tipo = "automatico", clase = NA_character_,
    titulo = tr_n("avisos.notif.vigia.titulo", n),
    cuerpo = tr("avisos.notif.vigia.cuerpo", horas = NOTIF_VIGIA_HORAS),
    severidad = "atencion", niveles = .json(niveles), usuarios = NA_character_, permiso = NA_character_,
    clave = "notif_vigia", contador = as.integer(n), enlace = NA_character_, creado_por = "sistema",
    creado = ahora_utc, actualizado = ahora_utc, vence = ahora_utc + 86400,
    retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
    hechos = .json(character())))
}
