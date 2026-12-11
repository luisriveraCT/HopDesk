# =============================================================================
# R/login_intentos.R
# T162: a real limit on failed sign-ins.
#
# One table for the whole deployment, hd-admin/login_intentos.rds, one row per
# fingerprint of the user name AS TYPED (whether that account exists or not:
# counting only real accounts would tell which ones exist). The fingerprint is
# an HMAC-SHA256 keyed with a subkey of HOPDESK_SECRETS_KEY
# (.secrets_login_key(), R/secrets_encryption.R): people type their password
# into the user field by mistake, so the typed text is never stored or logged.
#
# Rules (Coordinador, 2026-12-10):
#   - 5 failures in a row: wait 30 s; each failure after a wait ends climbs the
#     ladder 2 min, 10 min, 30 min, and stays at 30 min;
#   - during a wait the attempt is refused WITHOUT checking the password (a
#     check would say whether it was right), is not counted, and does not
#     make the wait longer;
#   - a success removes the row; an empty attempt never gets here (T161);
#   - a row with no failure in 24 h is forgotten; at most 5000 rows (a spray
#     of made-up names cannot grow the file without bound);
#   - availability first: a failed read never denies the sign-in. The process
#     uses its last good copy, or its own counter from 0, and never WRITES on
#     top of a failed read (rule 16: a failed read is not "0 failures");
#   - a failed write never breaks the sign-in: the row stays in the process
#     ("sin subir"), so the limit still holds inside it;
#   - the write is a conditional PUT of its own (AWS1: If-Match / If-None-
#     Match, a 412 reads again, 3 tries) and never goes through .s3_write():
#     its offline queue would replay an old counter and lock again an account
#     an administrator had just unlocked.
# =============================================================================

LOGIN_INTENTOS_KEY <- "login_intentos.rds"
LOGIN_FALLOS_N     <- 5L
LOGIN_ESPERAS_S    <- c(30, 120, 600, 1800)
LOGIN_OLVIDO_S     <- 24 * 3600
LOGIN_MAX_FILAS    <- 5000L

.login_intentos_schema <- function() data.frame(
  huella          = character(),
  fallos          = integer(),
  ultimo_fallo    = as.POSIXct(character(), tz = "UTC"),
  bloqueado_hasta = as.POSIXct(character(), tz = "UTC"),
  stringsAsFactors = FALSE)

# The process's memory: $tabla, the last table read well from S3 (NULL: none
# yet); $local, rows whose write failed ("sin subir"), by fingerprint.
.login_mem <- new.env(parent = emptyenv())
.login_mem$tabla <- NULL
.login_mem$local <- NULL

# HMAC hex of the normalised name, or NA when the key is missing (no
# HOPDESK_SECRETS_KEY): then the counter lives only in this process.
login_huella <- function(usuario) {
  u <- tolower(trimws(as.character(usuario %||% "")))
  tryCatch(as.character(openssl::sha256(enc2utf8(u), key = .secrets_login_key(.secrets_master_key()))),
           error = function(e) {
             message("[AUTH] login counter without its key: this process only (T162)")
             paste0("local:", as.character(openssl::sha256(enc2utf8(u))))
           })
}

# Fingerprint as the log may show it: never the typed name.
.login_huella_corta <- function(h) substr(sub("^local:", "", h), 1L, 8L)

.login_completar <- function(raw) {
  s <- .login_intentos_schema()
  if (!is.data.frame(raw) || !nrow(raw)) return(s)
  for (cl in setdiff(names(s), names(raw))) raw[[cl]] <- s[[cl]][rep(NA_integer_, nrow(raw))]
  raw$fallos <- as.integer(raw$fallos)
  raw[, names(s), drop = FALSE]
}

# PERF11: a read that only decides (the wait at sign-in, the panel) asks S3
# now, never the session's read-ahead (R/s3_lote.R): a wait set after the
# batch must count. sin_previa is the flag .s3_write()'s net uses -- no batch
# copy, no batch ETag noted, no HEAD. The reads a write starts from run in
# their own operation instead (.login_modificar), where the read-ahead never
# answers (rule 15) and the HEAD notes the write's own If-Match.
.login_leer_s3 <- function() {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op)) {
    previo <- op$sin_previa
    op$sin_previa <- TRUE
    on.exit(op$sin_previa <- previo, add = TRUE)
  }
  .s3_leer_para_escribir(LOGIN_INTENTOS_KEY, .HD_ADMIN_CID)
}

# The table as S3 has it now: list(tabla, fresca). A failed read: the last
# good copy (or the empty table) with fresca = FALSE -- usable to DECIDE,
# never to write on.
login_intentos_leer <- function() {
  raw <- tryCatch(suppressMessages(.login_leer_s3()), error = function(e) e)
  if (inherits(raw, "error")) {
    message("[AUTH] login counter unreadable; using this process's copy (T162): ", conditionMessage(raw))
    return(list(tabla = .login_mem$tabla %||% .login_intentos_schema(), fresca = FALSE))
  }
  tabla <- .login_completar(raw)
  .login_mem$tabla <- tabla
  list(tabla = tabla, fresca = TRUE)
}

# The row that decides for huella: S3's (or the copy), merged with this
# process's unsent one (the larger count and the later wait win).
.login_fila <- function(tabla, huella) {
  f <- tabla[tabla$huella == huella, , drop = FALSE]
  l <- .login_mem$local
  if (!is.null(l) && nrow(l)) {
    l <- l[l$huella == huella, , drop = FALSE]
    if (nrow(l)) {
      if (!nrow(f)) return(l[1, , drop = FALSE])
      f <- f[1, , drop = FALSE]
      f$fallos <- max(f$fallos, l$fallos[1], na.rm = TRUE)
      f$ultimo_fallo    <- max(f$ultimo_fallo, l$ultimo_fallo[1], na.rm = TRUE)
      f$bloqueado_hasta <- suppressWarnings(max(f$bloqueado_hasta, l$bloqueado_hasta[1], na.rm = TRUE))
      if (!is.finite(as.numeric(f$bloqueado_hasta))) f$bloqueado_hasta <- as.POSIXct(NA, tz = "UTC")
    }
  }
  if (nrow(f)) f[1, , drop = FALSE] else f
}

# Seconds left of huella's wait at `ahora` (0: none).
.login_restante <- function(fila, ahora) {
  if (!nrow(fila) || is.na(fila$bloqueado_hasta)) return(0)
  max(0, as.numeric(difftime(fila$bloqueado_hasta, ahora, units = "secs")))
}

# The row after one more failure at `ahora`.
.login_con_fallo <- function(fila, huella, ahora) {
  ahora <- as.POSIXct(ahora, tz = "UTC")
  previos <- if (nrow(fila) && !is.na(fila$ultimo_fallo) &&
                 as.numeric(difftime(ahora, fila$ultimo_fallo, units = "secs")) < LOGIN_OLVIDO_S)
    fila$fallos else 0L
  n <- as.integer(previos) + 1L
  hasta <- if (n >= LOGIN_FALLOS_N)
    ahora + LOGIN_ESPERAS_S[min(n - LOGIN_FALLOS_N + 1L, length(LOGIN_ESPERAS_S))] else as.POSIXct(NA, tz = "UTC")
  data.frame(huella = huella, fallos = n, ultimo_fallo = ahora, bloqueado_hasta = hasta,
             stringsAsFactors = FALSE)
}

# Forget rows with no failure in 24 h; at most LOGIN_MAX_FILAS (the oldest
# rows that are not waiting go first).
.login_limpiar <- function(tabla, ahora) {
  edad <- as.numeric(difftime(ahora, tabla$ultimo_fallo, units = "secs"))
  tabla <- tabla[!is.na(edad) & edad < LOGIN_OLVIDO_S, , drop = FALSE]
  if (nrow(tabla) <= LOGIN_MAX_FILAS) return(tabla)
  esperando <- !is.na(tabla$bloqueado_hasta) & tabla$bloqueado_hasta > ahora
  orden <- order(esperando, tabla$ultimo_fallo, decreasing = TRUE)
  tabla[sort(orden[seq_len(LOGIN_MAX_FILAS)]), , drop = FALSE]
}

# cambio(tabla) -> tabla on S3's current table, with a conditional PUT of its
# own (never .s3_write: no offline queue). A 412, or a 404 under If-Match,
# reads again and repeats, up to 3 times. A failed read or write stop()s.
.login_modificar <- function(cambio) {
  full_key <- .s3_key(LOGIN_INTENTOS_KEY, client_id = .HD_ADMIN_CID)
  for (i in 1:3) {
    cerrar <- s3_op_abrir()   # this try's read notes the ETag its write sends
    r <- tryCatch({
      tabla <- .login_completar(.s3_leer_para_escribir(LOGIN_INTENTOS_KEY, .HD_ADMIN_CID))
      nueva <- cambio(tabla)
      if (!identical(nueva, tabla)) {
        cab <- s3_condicion_cabeceras(full_key)
        w <- tryCatch(aws.s3::s3saveRDS(nueva, object = full_key, bucket = .s3_bucket(), headers = cab),
                      error = function(e) e)
        if (inherits(w, "error")) {
          if (isTRUE(s3_es_412(w, cab))) "conflicto" else stop(w)
        } else nueva
      } else nueva
    }, finally = cerrar())
    if (!identical(r, "conflicto")) {
      .login_mem$tabla <- r
      return(invisible(r))
    }
    message(sprintf("[AWS1] someone wrote %s in between: read again and retry (%d/3)", LOGIN_INTENTOS_KEY, i))
  }
  stop("[AUTH] login counter: 3 conflicts in a row, nothing written", call. = FALSE)
}

.login_local_poner <- function(fila) {
  l <- .login_mem$local %||% .login_intentos_schema()
  .login_mem$local <- rbind(l[l$huella != fila$huella, , drop = FALSE], fila)
}
.login_local_quitar <- function(huella) {
  l <- .login_mem$local
  if (!is.null(l)) .login_mem$local <- l[l$huella != huella, , drop = FALSE]
}

# ── What auth_check_credentials() calls ──────────────────────────────────────
# Seconds the typed name must still wait (0: try now). Never denies on a
# failed read: the copy, or this process's own counter, decides.
login_espera <- function(usuario, ahora = Sys.time()) {
  h <- login_huella(usuario)
  .login_restante(.login_fila(login_intentos_leer()$tabla, h), ahora)
}

# One failure for the typed name. Returns the seconds of the wait it starts
# (0: none yet). Never stop()s: a write that fails keeps the row in this
# process and the sign-in goes on.
login_registrar_fallo <- function(usuario, ahora = Sys.time()) {
  h <- login_huella(usuario)
  nueva <- NULL
  escrito <- if (startsWith(h, "local:")) FALSE else tryCatch({
    .login_modificar(function(tabla) {
      fila <- .login_con_fallo(.login_fila(tabla, h), h, ahora)
      nueva <<- fila
      .login_limpiar(rbind(tabla[tabla$huella != h, , drop = FALSE], fila), ahora)
    })
    TRUE
  }, error = function(e) {
    message("[AUTH] login counter not saved (", .login_huella_corta(h), "), kept in this process (T162): ",
            conditionMessage(e))
    FALSE
  })
  if (escrito) .login_local_quitar(h)
  else {
    nueva <- .login_con_fallo(.login_fila(.login_mem$tabla %||% .login_intentos_schema(), h), h, ahora)
    .login_local_poner(nueva)
  }
  s <- .login_restante(nueva, ahora)
  if (s > 0) message(sprintf("[AUTH] sign-in wait started for %s: %d failures, %d s (T162)",
                             .login_huella_corta(h), nueva$fallos, as.integer(round(s))))
  s
}

# A success: the typed name's row goes (here and in S3). Writes only when
# there was a row. Never stop()s.
login_registrar_exito <- function(usuario, ahora = Sys.time()) {
  h <- login_huella(usuario)
  habia_local <- !is.null(.login_mem$local) && any(.login_mem$local$huella == h)
  .login_local_quitar(h)
  copia <- .login_mem$tabla
  if (startsWith(h, "local:") || (!habia_local && !is.null(copia) && !any(copia$huella == h)))
    return(invisible(FALSE))
  tryCatch({
    .login_modificar(function(tabla) tabla[tabla$huella != h, , drop = FALSE])
    invisible(TRUE)
  }, error = function(e) {
    message("[AUTH] login counter reset not saved (", .login_huella_corta(h), ") (T162): ", conditionMessage(e))
    invisible(FALSE)
  })
}

# ── The Cuentas bloqueadas panel (Principal) ─────────────────────────────────
# The accounts waiting now, among `usuarios` (the real accounts, from
# usuarios.rds as the sign-in reads them -- T103c): data.frame(usuario,
# ultimo_fallo, bloqueado_hasta). A made-up name never shows: it expires by itself. Strict:
# a failed read stop()s (the panel shows its notice, never "nobody").
login_esperas_vigentes <- function(usuarios, ahora = Sys.time()) {
  vacia <- data.frame(usuario = character(), ultimo_fallo = as.POSIXct(character(), tz = "UTC"),
                      bloqueado_hasta = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
  tabla <- .login_completar(.login_leer_s3())
  .login_mem$tabla <- tabla
  tabla <- tabla[!is.na(tabla$bloqueado_hasta) & tabla$bloqueado_hasta > ahora, , drop = FALSE]
  u <- unique(tolower(trimws(as.character(usuarios))))
  u <- u[!is.na(u) & nzchar(u)]
  if (!nrow(tabla) || !length(u)) return(vacia)
  h <- vapply(u, login_huella, character(1))
  i <- match(tabla$huella, h)
  tabla <- tabla[!is.na(i), , drop = FALSE]
  if (!nrow(tabla)) return(vacia)
  data.frame(usuario = unname(u[i[!is.na(i)]]), ultimo_fallo = tabla$ultimo_fallo,
             bloqueado_hasta = tabla$bloqueado_hasta, stringsAsFactors = FALSE)
}

# The administrator's unlock: the account's row goes. stop()s on a failed
# read or write (the panel says so).
login_desbloquear <- function(usuario) {
  h <- login_huella(usuario)
  .login_local_quitar(h)
  .login_modificar(function(tabla) tabla[tabla$huella != h, , drop = FALSE])
  invisible(TRUE)
}

# ── The sign-in page's notice ────────────────────────────────────────────────
# shinymanager shows only its own fixed texts, never the user_info$message
# returned to it (T162 paso 0): the notice goes to www/login_guardia.js,
# which puts it in the red alert. tipo: "espera" (with segundos), "bloqueada"
# or "sin_verificar". Outside a session (a test, a script): nothing.
login_aviso <- function(tipo, segundos = 0) {
  s <- tryCatch(shiny::getDefaultReactiveDomain(), error = function(e) NULL)
  if (is.null(s)) return(invisible(FALSE))
  tryCatch({
    s$sendCustomMessage("hd_login_aviso", list(tipo = tipo, segundos = as.integer(ceiling(segundos))))
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# Equal time for a name that does not exist: shinymanager returns at once for
# an unknown user and runs scrypt for a known one, so the time told which
# names exist. This runs one scrypt check against a real hash of the
# deployment (same cost parameters as the accounts'), its result ignored;
# with none, against a fixed hash. Never throws.
.LOGIN_HASH_RELLENO <- "c2NyeXB0AA4AAAAIAAAAAROSFzduXe/VmOq+3/3na9sRc1Pfo9rwDhG3Qwc2GP9sDpu6f/zlujfg+z7IMN0DHuHC5o1EPk5uYu08b2WjYFLj+7DF/Yg/4xvYmd8rF4+1"
login_relleno_scrypt <- function(password, creds) {
  h <- tryCatch({
    p <- as.character(creds$password)
    p <- p[!is.na(p) & nchar(p) == 128L & startsWith(p, "c2NyeXB0")]
    if (length(p)) p[1] else .LOGIN_HASH_RELLENO
  }, error = function(e) .LOGIN_HASH_RELLENO)
  tryCatch(invisible(scrypt::verifyPassword(h, as.character(password %||% ""))), error = function(e) invisible(FALSE))
}
