# =============================================================================
# R/asesor_staff_contexto.R -- what the staff advisor's tools read
# (reportes/VEL_asesor_staff_paso0.md §3.1)
#
# asesor_staff_contexto(usuario, memo) builds the `ctx` that
# R/asesor_staff_herramientas.R reads. Every source:
#   - is read only when a tool asks for it, and kept in `memo` (one per
#     session, session$userData) for ASESOR_STAFF_MEMO_S: a conversation
#     never pays the same S3 read twice in that time;
#   - is a STRICT read: a failed read stop()s, and the tool says
#     «no_disponible». A missing object is an empty table (S3 said 404);
#   - keeps only the columns a tool uses. Password hashes, tokens, emails,
#     display names of people, notes and texts never reach the ctx.
#   - writes nothing, and never takes a version for a later write
#     (sin_previa, as .pk_tabla_leer() does).
# Client users live in each client's folder (<cid>/usuarios.rds): usuarios()
# reads the active clients of the registry; one unreadable folder makes the
# whole source unreadable (never a count without that client).
# Passkeys are kept by fingerprint (.pk_huella()); huellas() answers which of
# those users have one, computing their fingerprints here.
# =============================================================================

ASESOR_STAFF_MEMO_S <- 600

# The pilot: dev only. Who uses it is the permission's (the top tier at
# first); no user name is written here.
ASESOR_STAFF_PILOTO <- list(buckets = "antiguedad-rds-dev")
# The NAME of the staff key's variable (workspace «hopdesk-staff»). Its value
# is only checked with nzchar() here and read by the request's child
# process; the client advisor's key never stands in for it.
ASESOR_STAFF_VAR_LLAVE <- "ANTHROPIC_API_KEY_STAFF"

# Is the staff advisor on for `u` (usuario_sesion())? A staff session, the
# pilot's bucket, the staff key present, can_use_asesor_staff and a tool.
asesor_staff_activo <- function(u, bucket = tryCatch(.s3_bucket(), error = function(e) NA_character_),
                                con_llave = nzchar(Sys.getenv(ASESOR_STAFF_VAR_LLAVE))) {
  if (is.null(u) || !isTRUE(u$is_staff)) return(FALSE)
  if (!is.character(bucket) || length(bucket) != 1L || is.na(bucket) || !bucket %in% ASESOR_STAFF_PILOTO$buckets) return(FALSE)
  if (!isTRUE(con_llave)) return(FALSE)
  if (!isTRUE(puede(u, "can_use_asesor_staff"))) return(FALSE)
  length(asesor_staff_herramientas_ofrecidas(u)) > 0L
}

# A strict read of `key` in `cid`'s folder: the object, NULL when S3 says it
# does not exist, stop() on any other failure.
.asc_leer <- function(key, cid) {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op)) { previo <- op$sin_previa; op$sin_previa <- TRUE; on.exit(op$sin_previa <- previo, add = TRUE) }
  suppressMessages(.s3_leer_para_escribir(key, cid))
}
.asc_tabla <- function(key, cid, schema_fn, columnas) {
  raw <- .asc_leer(key, cid)
  df <- if (is.data.frame(raw)) raw else schema_fn()
  for (cl in setdiff(columnas, names(df))) df[[cl]] <- rep(NA, nrow(df))
  as.data.frame(df[, columnas, drop = FALSE], stringsAsFactors = FALSE)
}

# The client's live audit chunk (<cid>/app_audit.rds), without description,
# target, key or metadata. Missing (a new client): its empty schema.
.asc_actividad <- function(cid) {
  key <- .audit_current_key(cid)
  err <- NULL
  x <- tryCatch(suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
                error = function(e) { err <<- e; NULL })
  if (is.null(x)) {
    if (!identical(s3_objeto_existe(key, .s3_bucket()), FALSE))
      stop("[asesor_staff] could not read the activity of a client", call. = FALSE)
    x <- .APP_AUDIT_SCHEMA()
  }
  x <- .audit_normalizar(x)
  as.data.frame(x[, c("ts", "user", "module", "action"), drop = FALSE], stringsAsFactors = FALSE)
}

asesor_staff_contexto <- function(usuario, memo = new.env(parent = emptyenv()), ahora = Sys.time(),
                                  memo_s = ASESOR_STAFF_MEMO_S) {
  ahora_num <- as.numeric(ahora)
  # The source `nombre`, from memo while fresh; a failure is never kept.
  fuente <- function(nombre, leer) function(...) {
    e <- memo[[nombre]]
    if (!is.null(e) && ahora_num - e$t <= memo_s && ahora_num >= e$t) return(e$v)
    v <- leer(...)
    assign(nombre, list(t = ahora_num, v = v), envir = memo)
    v
  }
  hd <- function(key, schema_fn, columnas) function() .asc_tabla(key, .HD_ADMIN_CID, schema_fn, columnas)
  registro <- fuente("registro", hd("client_registry.rds", .schema_client_registry,
                                    c("client_id", "display_name", "max_users", "current_users", "status", "created_at")))
  usuarios <- fuente("usuarios", function() {
    reg <- registro()
    cids <- unique(tolower(trimws(as.character(reg$client_id[!reg$status %in% "archived"]))))
    cids <- cids[!is.na(cids) & nzchar(cids)]
    cols <- c("username", "tier", "client_id", "last_login", "activo", "deleted")
    partes <- lapply(cids, function(cid) {
      df <- .asc_tabla("usuarios.rds", cid, .schema_usuarios_init, cols)
      df$client_id <- rep(cid, nrow(df))
      df
    })
    if (!length(partes)) return(.asc_tabla("usuarios.rds", .HD_ADMIN_CID, .schema_usuarios_init, cols)[0, , drop = FALSE])
    do.call(rbind, partes)
  })
  list(
    ahora = ahora, usuario = tolower(trimws(as.character(usuario %||% ""))),
    registro = registro,
    usuarios = usuarios,
    invitaciones = fuente("invitaciones", hd("pending_invites.rds", .schema_pending_invites, c("client_id", "status", "expires_at"))),
    huellas = fuente("huellas", function() {
      cfg <- .pk_cfg()
      if (is.null(cfg)) stop("[asesor_staff] passkeys are off", call. = FALSE)
      raw <- .asc_leer(PASSKEY_TABLA_KEY, .HD_ADMIN_CID)
      llaves <- .pk_completar(raw)$llaves
      us <- unique(tolower(trimws(as.character(usuarios()$username))))
      us <- us[!is.na(us) & nzchar(us)]
      h <- vapply(us, function(u) .pk_huella(u, cfg$llave), character(1))
      data.frame(username = us[h %in% llaves$huella[llaves$rp %in% cfg$rp]], stringsAsFactors = FALSE)
    }),
    bloqueos = fuente("bloqueos", hd(LOGIN_INTENTOS_KEY, .login_intentos_schema, c("bloqueado_hasta"))),
    actividad = function(cid) {
      cid <- tolower(trimws(as.character(cid)))
      fuente(paste0("actividad:", cid), function() .asc_actividad(cid))()
    },
    solicitudes_cliente = fuente("solicitudes_cliente", hd("client_requests.rds", .schema_client_requests, c("status"))),
    solicitudes_salto = fuente("solicitudes_salto", hd("hop_requests.rds", .schema_hop_requests, c("status"))),
    accesos = fuente("accesos", hd("hop_grants.rds", .schema_hop_grants, c("expires_at", "revoked"))),
    correos = fuente("correos", hd("email_queue.rds", .schema_email_queue, c("status"))),
    emergencia = fuente("emergencia", hd("emergency_lock.rds", .schema_emergency_lock, c("username"))),
    avisos = fuente("avisos", hd("notifications.rds", .schema_notifications, c("read_by"))),
    consumo_clientes = fuente("consumo_clientes", hd(ASESOR_CONSUMO_LLAVE, .schema_asesor_consumo, c("mes", "client_id", "preguntas", "usd"))),
    consumo_staff = fuente("consumo_staff", hd(ASESOR_STAFF_CONSUMO_LLAVE, .schema_asesor_consumo, c("mes", "client_id", "preguntas", "usd"))))
}

ASESOR_STAFF_CONSUMO_LLAVE <- "asesor_staff/consumo.rds"
