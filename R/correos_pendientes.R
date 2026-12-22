# =============================================================================
# R/correos_pendientes.R — the e-mails of an account with no e-mail
#
# An account with no valid e-mail (Nueva cuenta lets it be empty) used to be
# dropped from the weekly e-mail and the requisition notifications with no
# trace. Now the jobs keep what it would have received here, per user, in
# the client's correos_pendientes.rds, and it is delivered when the user
# registers an address (Mi correo, or the account editor).
#
#   - One row per (usuario, clave): the same clave replaces the one before
#     (the weekly e-mail of a new week, "semanal|lunes", takes the old one's
#     place), never a duplicate.
#   - Up to CORREOS_PENDIENTES_MAX per user: past that, the oldest leave.
#   - Each row carries `vence`: on delivery only the ones still valid are
#     sent; the expired ones are dropped with their line in the log.
#   - Delivery goes through send_email(queue_on_fail = TRUE): a failed send
#     falls into the retry queue (email_queue.rds) that already exists.
#
# The queue is a different thing from that retry queue: that one holds an
# address to retry, is global and never expires; an account with no e-mail
# has no address to retry.
# Strict reads and writes (modificar_tabla), explicit client_id.
# =============================================================================

# Under avisos/: the jobs' role writes only there (scripts/avisos_job.R).
CORREOS_PENDIENTES_KEY <- "avisos/correos_pendientes.rds"
CORREOS_PENDIENTES_MAX <- 10L
# How long a kept e-mail stays valid: the weekly one until the next of its
# kind, a requisition notification a week (the jobs set `vence` with it).
CORREOS_PENDIENTES_DIAS <- 7L

.schema_correos_pendientes <- function() tibble::tibble(
  usuario = character(),
  clave   = character(),   # what it is: semanal|lunes, notif|<id>, ...
  asunto  = character(),
  html    = character(),
  creado  = as.POSIXct(character(), tz = "UTC"),
  vence   = as.POSIXct(character(), tz = "UTC")
)

.cp_usuario <- function(u) tolower(trimws(as.character(u %||% "")))[1]

# Keeps, per user, the CORREOS_PENDIENTES_MAX newest rows (pure).
.cp_tope <- function(df, max = CORREOS_PENDIENTES_MAX) {
  if (!nrow(df)) return(df)
  df <- df[order(df$usuario, -as.numeric(df$creado)), , drop = FALSE]
  n  <- stats::ave(seq_len(nrow(df)), df$usuario, FUN = seq_along)
  df[n <= max, , drop = FALSE]
}

# Keeps one e-mail for `usuario` (pure part: the table after it). The same
# (usuario, clave) is replaced and the cap holds. An expired row is NOT
# dropped here: it leaves on delivery, with its line in the log (`ahora` is
# only the new row's creado).
correos_pendientes_agregar <- function(df, usuario, clave, asunto, html, vence, ahora = Sys.time()) {
  u <- .cp_usuario(usuario)
  if (!nzchar(u) || is.na(clave) || !nzchar(clave)) stop("correos_pendientes: sin usuario o clave", call. = FALSE)
  ahora <- as.POSIXct(ahora, tz = "UTC")
  df <- df[!(df$usuario == u & df$clave == clave), , drop = FALSE]
  fila <- tibble::tibble(usuario = u, clave = as.character(clave), asunto = as.character(asunto),
                         html = as.character(html), creado = ahora,
                         vence = as.POSIXct(vence, tz = "UTC"))
  .cp_tope(dplyr::bind_rows(df, fila))
}

# Keeps one e-mail in the client's queue (strict re-read and write). The
# write carries its own log row (T72-G): the jobs call it, as "sistema".
correos_pendientes_guardar <- function(client_id, usuario, clave, asunto, html, vence, ahora = Sys.time(),
                                       quien = "sistema") {
  u <- .cp_usuario(usuario)
  evento <- list(accion = "correo_pendiente_guardado", modulo = "usuarios", usuario = quien,
                 descripcion = tr("cuentas.correos_pendientes.guardado", usuario = u, idioma = "es"),
                 target_id = u, metadata = list(clave = as.character(clave)))
  modificar_tabla(CORREOS_PENDIENTES_KEY, client_id, .schema_correos_pendientes, function(df)
    correos_pendientes_agregar(df, usuario, clave, asunto, html, vence, ahora), evento = evento)
  invisible(TRUE)
}

# The user's still-valid rows, newest first (pure).
correos_pendientes_vigentes <- function(df, usuario, ahora = Sys.time()) {
  u <- .cp_usuario(usuario)
  if (!is.data.frame(df) || !nrow(df)) return(.schema_correos_pendientes())
  x <- df[df$usuario == u & (is.na(df$vence) | df$vence > as.POSIXct(ahora, tz = "UTC")), , drop = FALSE]
  x[order(-as.numeric(x$creado)), , drop = FALSE]
}

# How many e-mails wait for `usuario` (Panorama's notice). Strict read: a
# failed read stop()s; the caller decides what to show.
correos_pendientes_cuantos <- function(client_id, usuario, ahora = Sys.time()) {
  df <- leer_tabla_para_escribir(CORREOS_PENDIENTES_KEY, client_id, .schema_correos_pendientes)
  nrow(correos_pendientes_vigentes(df, usuario, ahora))
}

# Delivers the user's queue to `correos` (their address(es)) and empties it.
# Read first (strict) to know what leaves; then ONE write takes exactly those
# rows out (one that arrived in between stays) and carries its own log row
# (evento, T72-G): how many go out and which expired. Then each valid one is
# sent, oldest first, with send_email(queue_on_fail = TRUE): a failed send
# is retried from email_queue.rds, nothing is lost. `quien`: who saved the
# address (the user, or the admin in the account editor). Returns
# list(enviados, fallidos, vencidos).
correos_pendientes_entregar <- function(client_id, usuario, correos, ahora = Sys.time(), quien = usuario,
                                        home = NULL) {
  nada <- list(enviados = 0L, fallidos = 0L, vencidos = 0L)
  u <- .cp_usuario(usuario)
  correos <- correos[!is.na(correos) & nzchar(correos)]
  if (!nzchar(u) || !length(correos)) return(nada)
  df <- leer_tabla_para_escribir(CORREOS_PENDIENTES_KEY, client_id, .schema_correos_pendientes)
  suyas <- df[df$usuario == u, , drop = FALSE]
  if (!nrow(suyas)) return(nada)
  vig <- correos_pendientes_vigentes(suyas, u, ahora)
  vig <- vig[order(as.numeric(vig$creado)), , drop = FALSE]   # oldest first: the order they would have come
  vencidas <- setdiff(suyas$clave, vig$clave)
  llave <- function(x) paste(x$usuario, x$clave, format(x$creado, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"))
  salen <- llave(suyas)
  evento <- list(accion = "correos_pendientes_entregados", modulo = "usuarios", usuario = quien, home = home,
                 descripcion = tr("cuentas.correos_pendientes.log", usuario = u, enviar = as.character(nrow(vig)),
                                  vencidos = as.character(length(vencidas)), idioma = "es"),
                 target_id = u,
                 metadata = list(por_enviar = nrow(vig), vencidos = length(vencidas), claves_vencidas = vencidas))
  modificar_tabla(CORREOS_PENDIENTES_KEY, client_id, .schema_correos_pendientes,
                  function(df) df[!(llave(df) %in% salen), , drop = FALSE],
                  permitir_reduccion = TRUE, evento = evento)
  ok <- vapply(seq_len(nrow(vig)), function(i)
    isTRUE(tryCatch(send_email(correos, vig$asunto[i], vig$html[i], queue_on_fail = TRUE),
                    error = function(e) FALSE)), logical(1))
  list(enviados = sum(ok), fallidos = sum(!ok), vencidos = length(vencidas))
}
