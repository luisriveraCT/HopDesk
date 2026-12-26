# =============================================================================
# R/sesion_pase.R
# Sesión persistente: the "session pass" (pase de sesión).
#
# Why: shinymanager keeps its tokens in this R process's memory. shinyapps
# stops the process 60 s after its last connection closes (Idle Timeout, 60 s
# at most), and a phone closes the websocket of a page in the background: the
# user comes back after a minute and the ?token= no longer exists -- the
# sign-in form again (reportes/VEL_sesion_persistente_paso0.md).
#
# What: after a sign-in WITH the password, the browser gets a signed pass in a
# cookie (HttpOnly; Secure; SameSite=Lax; Path = the app's -- JavaScript
# never sees it). When
# a page arrives without a live shinymanager token, ui() checks the pass and,
# if it holds, mints a shinymanager token with shinymanager's own API (.tok:
# generate + add, exactly what its sign-in does) and answers 302 to
# ?token=... with a NEW pass (rotation). shinymanager's validation is not
# touched (Integrador, 2026-12-18).
#
# Rules (Integrador, 2026-12-18; OK of Luis, same day):
#   - the pass carries IDENTITY only: user, home folder, jti, the password
#     moment (pwd_at) and when it was issued. Never a tier or permissions:
#     each use reads the account again (auth_entrada(): active account,
#     active client; the emergency lock; the password change, T133);
#   - lifetime: 12 h since its last use (sliding) and 24 h since the password
#     was typed (absolute). PASE_DESLIZANTE_S / PASE_ABSOLUTO_S;
#   - a pass born of a passkey (R/passkeys.R) lives 7 days since its last use
#     and 30 days since that passkey (PASE_HUELLA_*; Luis, 2026-12-25,
#     reportes/VEL_sesion_telefono_paso0.md). Its origin travels SIGNED, as
#     a sixth field "h"; a pass of five fields is a password's (the format
#     passes had before, so a browser holding one keeps it). Rotating keeps
#     the origin and the credential moment: it never stretches the 30 days;
#   - rotation: a use of a pass older than PASE_ROTAR_S issues a new jti
#     and marks the old one replaced (its sucesor). A replaced jti that
#     comes back after PASE_GRACIA_S (two tabs opening at once get that
#     much) is a stolen copy when its sucesor was already presented: every
#     pass of that user is revoked. When the sucesor was never presented
#     the rotation's answer was lost: the browser gets the sucesor again;
#   - renewal: the signed-in page fetches ?renovar_pase=1 every hour when
#     someone used it in that hour, then ?pase_ok=1 (marks it seen), so
#     the 12 h count from the last activity (E2, 2026-12-22);
#   - revocation: deleting the user's rows. "Salir" revokes them; a password
#     change or reset (pwd_at older than password_changed_at), a deactivated
#     account, an archived client and the emergency lock are checked on each
#     use, so they need no write;
#   - fail closed: ANY read that fails (the pass table, the account, the
#     lock) is an invalid pass -- the sign-in form, never "not revoked";
#   - never restores a "jump" or a "view as": the pass knows only the home;
#   - the secret is HOPDESK_PASE_KEY (never in the repo, never printed).
#     Without it the whole feature is off: nothing is issued or accepted;
#   - log_action on every entry by pass, never the pass itself;
#   - ?invite=, ?reset=, ?olvide= and the sign-in page do not change.
#
# Storage: hd-admin/sesion_pases.rds, one row per live or replaced jti. The
# user is stored as an HMAC fingerprint (as login_intentos.R), never as text.
# Writes are conditional PUTs of their own (If-Match, PASE_INTENTOS tries), never
# .s3_write(): its offline queue would replay a revoked pass.
# =============================================================================

PASE_KEY_ENV      <- "HOPDESK_PASE_KEY"
PASE_COOKIE       <- "hd_pase"
PASE_TABLA_KEY    <- "sesion_pases.rds"
PASE_DESLIZANTE_S <- 12 * 3600
PASE_ABSOLUTO_S   <- 24 * 3600
PASE_HUELLA_DESLIZANTE_S <- 7 * 86400
PASE_HUELLA_ABSOLUTO_S   <- 30 * 86400
# A table row is kept while a pass of it could still verify: the longest
# sliding life of either origin (a row is re-born at each rotation).
PASE_GUARDAR_S    <- max(PASE_ABSOLUTO_S, PASE_HUELLA_DESLIZANTE_S)
PASE_GRACIA_S     <- 120
PASE_CODIGO_S     <- 60
# A pass younger than this is not rotated on use (E2, 2026-12-22, point 3):
# eight tabs restored at once, or an F5 storm, read the table and write
# nothing. getOption() lets the browser tests shorten it.
PASE_ROTAR_S      <- 600
.pase_rotar_s <- function() as.numeric(getOption("hopdesk.pase_rotar_s", PASE_ROTAR_S))
# The signed-in page renews its pass this often (E2, point 2): the sliding
# 12 h then counts from the last activity, not from the last page load.
PASE_RENOVAR_MS   <- 3600 * 1000

.pase_mem <- new.env(parent = emptyenv())
.pase_mem$codigos  <- list()   # one-time ?emitir= codes: code -> list(info, at)
.pase_mem$emitidos <- character()   # shinymanager tokens whose pass was already issued

# The secret, or NULL (feature off). Never printed.
.pase_llave <- function() {
  k <- Sys.getenv(PASE_KEY_ENV, "")
  if (nzchar(k)) k else NULL
}
sesion_pase_activo <- function() !is.null(.pase_llave())

.pase_utc <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
.pase_leer_utc <- function(x) {
  x <- as.character(x %||% NA_character_)[1]
  if (is.na(x) || !nzchar(x)) return(as.POSIXct(NA, tz = "UTC"))
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
.pase_b64 <- function(s) gsub("=+$", "", chartr("+/", "-_", openssl::base64_encode(charToRaw(enc2utf8(s)))))
.pase_unb64 <- function(s) {
  s <- chartr("-_", "+/", s)
  s <- paste0(s, strrep("=", (4L - nchar(s) %% 4L) %% 4L))
  rawToChar(openssl::base64_decode(s))
}
.pase_hmac <- function(texto, llave) as.character(openssl::sha256(enc2utf8(texto), key = llave))

# The user's fingerprint for the table (never the name as text).
.pase_huella <- function(usuario, llave) {
  .pase_hmac(paste0("usuario|", tolower(trimws(as.character(usuario)))), llave)
}

# ── The pass itself ──────────────────────────────────────────────────────────
# campos: list(u, casa, jti, pwd_at, emitido[, org]) -- all text, the times
# ISO UTC. org "h": born of a passkey; absent: of the password.
pase_firmar <- function(campos, llave) {
  cuerpo <- paste(campos$u, campos$casa, campos$jti, campos$pwd_at, campos$emitido, sep = "|")
  if (identical(campos$org, "h")) cuerpo <- paste(cuerpo, "h", sep = "|")
  datos  <- .pase_b64(cuerpo)
  paste0(datos, ".", .pase_hmac(datos, llave))
}

# The pass's fields if its signature holds and it is inside both lifetimes at
# `ahora`; NULL otherwise. Constant work for any bad input; never stop()s.
pase_verificar <- function(texto, llave, ahora = Sys.time()) tryCatch({
  if (!is.character(texto) || length(texto) != 1L || is.na(texto) || nchar(texto) > 2048L) return(NULL)
  partes <- strsplit(texto, ".", fixed = TRUE)[[1]]
  if (length(partes) != 2L) return(NULL)
  esperada <- .pase_hmac(partes[1], llave)
  # constant-time comparison of the two hex strings
  a <- utf8ToInt(esperada); b <- utf8ToInt(partes[2])
  if (length(a) != length(b) || sum(bitwXor(a, b)) != 0L) return(NULL)
  v <- strsplit(.pase_unb64(partes[1]), "|", fixed = TRUE)[[1]]
  if (!length(v) %in% c(5L, 6L) || (length(v) == 6L && !identical(v[6], "h"))) return(NULL)
  campos <- list(u = v[1], casa = v[2], jti = v[3], pwd_at = v[4], emitido = v[5])
  if (length(v) == 6L) campos$org <- "h"
  vida <- .pase_vida(campos)
  pwd <- .pase_leer_utc(campos$pwd_at); emi <- .pase_leer_utc(campos$emitido)
  if (is.na(pwd) || is.na(emi) || !nzchar(campos$u) || !nzchar(campos$jti)) return(NULL)
  ahora <- as.POSIXct(ahora, tz = "UTC")
  if (as.numeric(difftime(ahora, pwd, units = "secs")) > vida[["absoluto"]]) return(NULL)
  if (as.numeric(difftime(ahora, emi, units = "secs")) > vida[["deslizante"]]) return(NULL)
  if (emi > ahora + 300) return(NULL)   # issued "in the future": not ours
  campos
}, error = function(e) NULL)

.pase_jti <- function() paste(as.character(openssl::rand_bytes(16)), collapse = "")

# The two lifetimes of a pass, by its origin.
.pase_vida <- function(campos) {
  if (identical(campos$org, "h")) c(deslizante = PASE_HUELLA_DESLIZANTE_S, absoluto = PASE_HUELLA_ABSOLUTO_S)
  else c(deslizante = PASE_DESLIZANTE_S, absoluto = PASE_ABSOLUTO_S)
}
# The cookie's Max-Age: what is left of the absolute life at `ahora`.
.pase_restante <- function(campos, ahora) {
  .pase_vida(campos)[["absoluto"]] - as.numeric(difftime(ahora, .pase_leer_utc(campos$pwd_at), units = "secs"))
}

# SameSite=Lax, not Strict (Integrador, 2026-12-18): with Strict, a link
# from another site (the weekly email) reaches ui() without the cookie and
# always shows the sign-in form. A cross-site GET of ui() gives a third party
# nothing: it cannot read the answer, and at most rotates the victim's jti.
# HttpOnly and Secure stay.
PASE_SAMESITE <- "Lax"

# The app's own path for the cookie's Path, from the request ui() gets.
# shinyapps.io strips the app's prefix (PATH_INFO "/", SCRIPT_NAME "") and
# says it only in X-Redx-Frontend-Name ("<account>.shinyapps.io/Hopdesk/",
# read on shinyapps 2026-12-18). All the account's apps share that domain:
# Path=/ would hand the pass to every one of them. Without that header (local,
# or a host of its own such as the EC2: one subdomain per app) it is "/".
# A header that does not look like a plain path: NULL -- no cookie is set.
pase_ruta <- function(request) {
  f <- tryCatch(request$HTTP_X_REDX_FRONTEND_NAME, error = function(e) NULL)
  if (is.null(f) || !is.character(f) || length(f) != 1L || is.na(f) || !nzchar(f)) return("/")
  r <- sub("^[^/]*", "", f)
  if (!endsWith(r, "/")) r <- paste0(r, "/")
  if (!grepl("^/([A-Za-z0-9._~-]+/)+$", r)) return(NULL)
  r
}

# The cookie's Set-Cookie value, with the app's Path (pase_ruta()).
pase_cookie_valor <- function(texto, max_age, ruta) {
  sprintf("%s=%s; Path=%s; HttpOnly; Secure; SameSite=%s; Max-Age=%d",
          PASE_COOKIE, texto, ruta, PASE_SAMESITE, as.integer(max(0, max_age)))
}
pase_cookie_borrar <- function(ruta) sprintf("%s=; Path=%s; HttpOnly; Secure; SameSite=%s; Max-Age=0", PASE_COOKIE, ruta, PASE_SAMESITE)

# The pass text in a Cookie header ("" when none).
pase_de_cookie <- function(cabecera) {
  if (!is.character(cabecera) || length(cabecera) != 1L || is.na(cabecera)) return("")
  for (p in strsplit(cabecera, ";", fixed = TRUE)[[1]]) {
    kv <- trimws(p)
    if (startsWith(kv, paste0(PASE_COOKIE, "="))) return(substring(kv, nchar(PASE_COOKIE) + 2L))
  }
  ""
}

# ── The table (hd-admin/sesion_pases.rds) ────────────────────────────────────
# sucesor: the jti that replaced this one. visto: when this jti was first
# presented back (so its cookie reached a browser). A replaced jti that comes
# back after the grace is a theft only when its sucesor was seen; when it was
# not, the rotation's answer was lost and the browser gets the sucesor
# (E2, 2026-12-22, point 4). reentregado: when this jti was handed over
# again that way. A jti that itself came by a re-handover and comes back
# replaced with an unseen sucesor is a theft: a second lost answer in a row
# is rare, while a thief's script that rotates first and never calls
# ?pase_ok= would otherwise win every time (E2, 3rd review C).
.pase_tabla_schema <- function() data.frame(
  huella = character(), jti = character(), emitido = character(),
  reemplazado = character(), sucesor = character(), visto = character(),
  reentregado = character(), stringsAsFactors = FALSE)
.pase_fila <- function(h, jti, emitido) data.frame(
  huella = h, jti = jti, emitido = emitido, reemplazado = NA_character_,
  sucesor = NA_character_, visto = NA_character_, reentregado = NA_character_,
  stringsAsFactors = FALSE)

.pase_completar <- function(raw) {
  s <- .pase_tabla_schema()
  if (!is.data.frame(raw) || !nrow(raw)) return(s)
  for (cl in setdiff(names(s), names(raw))) raw[[cl]] <- NA_character_
  raw <- raw[, names(s), drop = FALSE]
  for (cl in names(s)) raw[[cl]] <- as.character(raw[[cl]])
  raw
}

# Rows of jtis issued more than the absolute lifetime ago go away.
.pase_limpiar <- function(tabla, ahora) {
  emi <- as.POSIXct(tabla$emitido, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  tabla[!is.na(emi) & as.numeric(difftime(ahora, emi, units = "secs")) <= PASE_GUARDAR_S, , drop = FALSE]
}

# The table as S3 has it now, or NULL when the read failed (fail closed). A
# 404 (no table yet) is an empty table.
.pase_tabla_leer <- function() {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op)) { previo <- op$sin_previa; op$sin_previa <- TRUE; on.exit(op$sin_previa <- previo, add = TRUE) }
  raw <- tryCatch(suppressMessages(.s3_leer_para_escribir(PASE_TABLA_KEY, .HD_ADMIN_CID)), error = function(e) e)
  if (inherits(raw, "error")) {
    message("[PASE] table unreadable: pass refused (fail closed): ", conditionMessage(raw))
    return(NULL)
  }
  .pase_completar(raw)
}

# cambio(tabla) -> tabla on S3's current table, conditional PUT of its own
# (.tabla_admin_modificar below, shared with the passkeys table): a 412 (or a
# 404 under If-Match) reads again, up to PASE_INTENTOS times with a fresh read
# each time. No pause: R serves one request at a time, so a sleep here would
# stall every user of the process, and requests of the same process never
# collide with each other -- conflicts come only from other processes (E2,
# 2nd review). TRUE when written (or nothing to change), FALSE on any failure.
PASE_INTENTOS <- 6L
.pase_tabla_modificar <- function(cambio) .tabla_admin_modificar(PASE_TABLA_KEY, .pase_completar, cambio)

# A conditional read-change-write of an hd-admin table: cambio(tabla) -> the
# new table, or NULL to give up (nothing written, FALSE). A 412 reads again,
# up to PASE_INTENTOS times, and cambio() runs again on the fresh read -- so a
# rule checked inside it (a challenge not yet spent) holds across processes.
# TRUE when written or nothing to change; FALSE on give-up or any failure.
# `guardar(objeto, full_key, cabeceras)` writes; the tests pass their own (no S3).
.tabla_admin_guardar <- function(objeto, full_key, cabeceras)
  aws.s3::s3saveRDS(objeto, object = full_key, bucket = .s3_bucket(), headers = cabeceras)
.tabla_admin_modificar <- function(key, completar, cambio, guardar = .tabla_admin_guardar) tryCatch({
  full_key <- .s3_key(key, client_id = .HD_ADMIN_CID)
  for (i in seq_len(PASE_INTENTOS)) {
    cerrar <- s3_op_abrir()
    r <- tryCatch({
      tabla <- completar(.s3_leer_para_escribir(key, .HD_ADMIN_CID))
      nueva <- cambio(tabla)
      if (is.null(nueva)) "nada" else if (identical(nueva, tabla)) "igual" else {
        cab <- s3_condicion_cabeceras(full_key)
        w <- tryCatch(guardar(nueva, full_key, cab), error = function(e) e)
        if (inherits(w, "error")) { if (isTRUE(s3_es_412(w, cab))) "conflicto" else stop(w) } else "escrita"
      }
    }, finally = cerrar())
    if (identical(r, "nada")) return(FALSE)
    if (!identical(r, "conflicto")) return(TRUE)
    message(sprintf("[AWS1] someone wrote %s in between: read again and retry (%d/%d)", key, i, PASE_INTENTOS))
  }
  message(sprintf("[AWS1] %d conflicts in a row on %s: nothing written", PASE_INTENTOS, key))
  FALSE
}, error = function(e) { message("[AWS1] write of ", key, " failed: ", conditionMessage(e)); FALSE })

# ── The account, read again on every use ─────────────────────────────────────
# The account's row (one, in its home folder) when it may still sign in, NULL
# otherwise -- also when any read failed. `piezas` lets the tests replace the
# readers; app code passes nothing.
.pase_cuenta <- function(campos, piezas = list()) tryCatch({
  entrada <- piezas$entrada %||% auth_entrada
  lock_f  <- piezas$lock %||% read_emergency_lock
  ruta <- entrada(campos$u)
  if (!identical(ruta$estado, "ok")) return(NULL)
  filas <- ruta$filas
  if (!is.data.frame(filas) || nrow(filas) != 1L) return(NULL)
  if (!identical(tolower(as.character(filas$client_id)), tolower(campos$casa))) return(NULL)
  lock <- lock_f()
  if (is.null(lock)) return(NULL)   # unverifiable lock: fail closed (CM14)
  if (is.data.frame(lock) && nrow(lock) && any(tolower(lock$username) == tolower(campos$u))) return(NULL)
  # T133: a password changed (or reset) after the pass's password moment.
  if ("password_changed_at" %in% names(filas) && isTRUE(sesion_vieja(campos$pwd_at, filas$password_changed_at)))
    return(NULL)
  filas
}, error = function(e) NULL)

# ── Issuing (after a sign-in with the password) ──────────────────────────────
# A one-time code for this session's ?emitir= fetch. info: the token's
# user_info (user, client_id, login_at). NULL when the feature is off.
sesion_pase_codigo <- function(info, token, ahora = Sys.time()) {
  if (!sesion_pase_activo() || is.null(info$user) || is.null(info$client_id)) return(NULL)
  if (isTRUE(info$hd_via_pase) || token %in% .pase_mem$emitidos) return(NULL)
  .pase_mem$emitidos <- c(utils::tail(.pase_mem$emitidos, 499L), token)
  cod <- .pase_jti()
  vivos <- Filter(function(x) as.numeric(difftime(ahora, x$at, units = "secs")) <= PASE_CODIGO_S, .pase_mem$codigos)
  if (!grepl("^[0-9a-f]{32}$", cod)) return(NULL)   # it goes into a runjs(): only hex, always
  vivos[[cod]] <- list(info = info, at = ahora)
  .pase_mem$codigos <- vivos
  cod
}

.pase_respuesta <- function(location, cookie) {
  shiny::httpResponse(302L, content_type = "text/plain", content = "",
                      headers = list(Location = location, `Set-Cookie` = cookie, `Cache-Control` = "no-store"))
}

# ?emitir=<code> (a fetch from the signed-in page): 204 with the pass's
# cookie, once. Any problem: 204 with no cookie (the code is spent either way).
sesion_pase_emitir <- function(codigo, request, ahora = Sys.time(), modificar = .pase_tabla_modificar) {
  llave <- .pase_llave()
  ruta  <- pase_ruta(request)
  e <- .pase_mem$codigos[[codigo]]
  if (!is.null(e)) .pase_mem$codigos[[codigo]] <- NULL
  nada <- shiny::httpResponse(204L, content_type = "text/plain", content = "", headers = list(`Cache-Control` = "no-store"))
  if (is.null(llave) || is.null(ruta) || is.null(e) || as.numeric(difftime(ahora, e$at, units = "secs")) > PASE_CODIGO_S) return(nada)
  pwd_at <- as.character(e$info$login_at %||% .pase_utc(ahora))
  campos <- list(u = tolower(trimws(e$info$user)), casa = tolower(trimws(e$info$client_id)),
                 jti = .pase_jti(), pwd_at = pwd_at, emitido = .pase_utc(ahora))
  h <- .pase_huella(campos$u, llave)
  ok <- modificar(function(t) rbind(.pase_limpiar(t, ahora), .pase_fila(h, campos$jti, campos$emitido)))
  if (!isTRUE(ok)) return(nada)
  restante <- .pase_restante(campos, ahora)
  message("[PASE] issued after a sign-in with the password")
  shiny::httpResponse(204L, content_type = "text/plain", content = "",
                      headers = list(`Set-Cookie` = pase_cookie_valor(pase_firmar(campos, llave), restante, ruta),
                                     `Cache-Control` = "no-store"))
}

# ── Entering with the pass (ui(), page without a live token) ─────────────────
# list(estado, campos, nuevo): estado "ok" (nuevo: the pass the browser must
# hold from now on), "robo" (a replaced jti whose sucesor was seen, after the
# grace: all revoked) or "no".
#
# Which row decides: the presented jti's, or -- when it was replaced -- its
# sucesor's (following the chain). Within the grace (two tabs at once), or
# when the sucesor was never presented (the rotation's answer was lost), the
# browser simply gets the sucesor's pass again: no new row, no revocation.
#
# Writes (E2, point 3): a pass younger than PASE_ROTAR_S is not rotated; its
# first use marks it `visto` (one write), later uses write nothing. Older: the
# rotation (old row replaced -> sucesor, plus the new row).
pase_decidir <- function(texto, ahora = Sys.time(), piezas = list()) {
  llave <- .pase_llave()
  if (is.null(llave)) return(list(estado = "no"))
  campos <- pase_verificar(texto, llave, ahora)
  if (is.null(campos)) return(list(estado = "no"))
  leer      <- piezas$leer %||% .pase_tabla_leer
  modificar <- piezas$modificar %||% .pase_tabla_modificar
  tabla <- leer()
  if (is.null(tabla)) return(list(estado = "no"))
  ahora <- as.POSIXct(ahora, tz = "UTC")
  h <- .pase_huella(campos$u, llave)
  mias <- tabla[tabla$huella == h, , drop = FALSE]
  fila <- mias[mias$jti == campos$jti, , drop = FALSE]
  if (nrow(fila) != 1L) return(list(estado = "no"))   # revoked, expired or never ours
  robo <- function() {
    modificar(function(t) t[t$huella != h, , drop = FALSE])
    message("[PASE] a replaced pass came back: every pass of that user revoked")
    list(estado = "robo")
  }
  for (salto in 1:5) {
    if (is.na(fila$reemplazado)) break
    edad <- as.numeric(difftime(ahora, .pase_leer_utc(fila$reemplazado), units = "secs"))
    suc  <- mias[mias$jti == (fila$sucesor %||% NA_character_), , drop = FALSE]
    if (nrow(suc) != 1L) {
      # A replaced row with no sucesor to hand over (revoked meanwhile, or a
      # row written before the sucesor column): within the grace just "no".
      if (is.na(edad) || edad > PASE_GRACIA_S) return(robo())
      return(list(estado = "no"))
    }
    if (is.na(edad) || edad > PASE_GRACIA_S) {
      if (!is.na(suc$visto)) return(robo())
      if (!is.na(fila$reentregado %||% NA_character_)) {
        message("[PASE] a re-handed pass lost its answer again: treated as a theft")
        return(robo())
      }
      message("[PASE] lost answer: the browser gets its unseen sucesor again (not a theft)")
      marca <- .pase_utc(ahora); js <- suc$jti
      okm <- tryCatch(modificar(function(t) {
        t$reentregado[t$huella == h & t$jti == js & is.na(t$reentregado)] <- marca
        t
      }), error = function(e) FALSE)
      if (!isTRUE(okm)) message("[PASE] could not mark the re-handover (entry goes on)")
      suc$reentregado <- marca
    }
    fila <- suc
  }
  if (!is.na(fila$reemplazado)) return(list(estado = "no"))   # a chain longer than 5: never ours
  presentado <- identical(fila$jti, campos$jti)
  vigente <- campos
  vigente$jti <- fila$jti; vigente$emitido <- fila$emitido
  # The sucesor handed over must still be inside both lifetimes.
  if (!presentado && is.null(pase_verificar(pase_firmar(vigente, llave), llave, ahora))) return(list(estado = "no"))
  filas <- .pase_cuenta(campos, piezas)
  if (is.null(filas)) return(list(estado = "no"))
  edad_pase <- as.numeric(difftime(ahora, .pase_leer_utc(fila$emitido), units = "secs"))
  ahora_txt <- .pase_utc(ahora)
  if (!is.na(edad_pase) && edad_pase < .pase_rotar_s()) {
    if (presentado && is.na(fila$visto)) {
      ok <- modificar(function(t) {
        t$visto[t$huella == h & t$jti == fila$jti & is.na(t$visto)] <- ahora_txt
        t
      })
      if (!isTRUE(ok)) message("[PASE] could not mark the pass as seen (entry goes on)")
    }
    return(list(estado = "ok", campos = campos, nuevo = vigente, filas = filas))
  }
  nuevo <- vigente
  nuevo$jti <- .pase_jti(); nuevo$emitido <- ahora_txt
  aplicado <- FALSE
  ok <- modificar(function(t) {
    t <- .pase_limpiar(t, ahora)
    k <- t$huella == h & t$jti == fila$jti & is.na(t$reemplazado)
    aplicado <<- any(k)
    if (!aplicado) return(t)   # revoked or rotated meanwhile: nothing new
    t$reemplazado[k] <- ahora_txt
    t$sucesor[k] <- nuevo$jti
    if (presentado) t$visto[k & is.na(t$visto)] <- ahora_txt
    rbind(t, .pase_fila(h, nuevo$jti, nuevo$emitido))
  })
  if (!isTRUE(ok) || !aplicado) return(list(estado = "no"))
  list(estado = "ok", campos = campos, nuevo = nuevo, filas = filas)
}

# The 302's Location: the request's own query (a mail's ?ir=solicitudes, ...)
# without its token and language, then token and language as shinymanager's
# addAuthToQuery() writes them. The other values are URL-encoded again.
pase_destino <- function(query_string, token) {
  q <- tryCatch(shiny::parseQueryString(query_string %||% ""), error = function(e) list())
  q <- q[setdiff(names(q), c("token", "language"))]
  enc <- function(x) utils::URLencode(as.character(x), reserved = TRUE)
  otros <- if (length(q)) paste0(enc(names(q)), "=", vapply(q, function(v) enc(v[1]), character(1)), "&") else ""
  sprintf("./?%stoken=\"%s\"&language=\"es\"", paste(otros, collapse = ""), token)
}

# A run of entries with one pass (the browser asking again and again before
# a page holds its token; 2026-12-25: 20 in 6 s after a cold start, the
# browser's redirect cap). Kept in this process, by the pass's jti and its
# sucesor's: within PASE_RAFAGA_S the first entry writes the audit row, the
# next ones up to PASE_RAFAGA_TOPE only enter, and past it the request gets
# the sign-in page (NULL) without reading the table or minting a token.
PASE_RAFAGA_S    <- 30
PASE_RAFAGA_TOPE <- 5L
.PASE_RAFAGAS <- new.env(parent = emptyenv())
.pase_rafaga <- function(jtis, ahora) {
  t <- as.numeric(ahora)
  for (k in ls(.PASE_RAFAGAS)) if (t - .PASE_RAFAGAS[[k]]$t0 > PASE_RAFAGA_S) rm(list = k, envir = .PASE_RAFAGAS)
  for (j in jtis) if (is.character(j) && length(j) == 1L && !is.na(j) && nzchar(j) && exists(j, envir = .PASE_RAFAGAS, inherits = FALSE))
    return(get(j, envir = .PASE_RAFAGAS, inherits = FALSE))
  NULL
}
.pase_rafaga_anotar <- function(jtis, rec) {
  for (j in unique(jtis)) if (is.character(j) && length(j) == 1L && !is.na(j) && nzchar(j)) assign(j, rec, envir = .PASE_RAFAGAS)
}
# What the request was, for the log line (no token, no pass): whether its
# address carried a ?token=, its path, and what the browser said it was for.
.pase_diagnostico <- function(request) {
  q <- tryCatch(shiny::parseQueryString(request$QUERY_STRING %||% ""), error = function(e) list())
  limpio <- function(x, n) { x <- as.character(x %||% "-")[1]; if (is.na(x) || !nzchar(x)) "-" else substr(gsub("[^A-Za-z0-9_/.-]", "", x), 1, n) }
  sprintf("url_token=%s path=%s dest=%s purpose=%s", if (nzchar(q$token %||% "")) "yes" else "no",
          limpio(request$PATH_INFO, 60), limpio(request$HTTP_SEC_FETCH_DEST, 20),
          limpio(request$HTTP_SEC_PURPOSE %||% request$HTTP_PURPOSE, 20))
}

# ui()'s hook: an httpResponse (302 to ?token=... with the new pass) when the
# request's pass lets it in; NULL to go on to secure_app as always. `registro`
# is shinymanager's .tok (the tests pass their own).
sesion_pase_entrar <- function(request, ahora = Sys.time(), piezas = list(), registro = NULL) {
  if (!sesion_pase_activo()) return(NULL)
  texto <- pase_de_cookie(request$HTTP_COOKIE %||% "")
  if (!nzchar(texto)) return(NULL)
  ruta <- pase_ruta(request)
  if (is.null(ruta)) return(NULL)
  previo <- tryCatch({ ll <- .pase_llave(); if (is.null(ll)) NULL else pase_verificar(texto, ll, ahora) }, error = function(e) NULL)
  rafaga <- .pase_rafaga(previo$jti, ahora)
  if (!is.null(rafaga) && rafaga$n >= PASE_RAFAGA_TOPE) {
    rafaga$n <- rafaga$n + 1L
    .pase_rafaga_anotar(previo$jti, rafaga)
    message(sprintf("[PASE] %d entries with one pass in %d s: the sign-in page, not another token (%s)",
                    rafaga$n, as.integer(PASE_RAFAGA_S), .pase_diagnostico(request)))
    return(NULL)
  }
  d <- tryCatch(pase_decidir(texto, ahora, piezas), error = function(e) list(estado = "no"))
  # A stolen copy: the cookie goes too. Any other "no" (expired, revoked, a
  # read that failed): the sign-in form as always; the cookie is left alone
  # (it dies with its Max-Age, and the next sign-in replaces it).
  if (identical(d$estado, "robo")) return(.pase_respuesta("./", pase_cookie_borrar(ruta)))
  if (!identical(d$estado, "ok")) return(NULL)
  llave <- .pase_llave()
  if (is.null(registro)) registro <- shinymanager:::.tok
  fila <- d$filas[1, , drop = FALSE]
  info <- as.list(fila[, setdiff(names(fila), "password"), drop = FALSE])
  info$user        <- d$campos$u
  info$login_at    <- d$campos$pwd_at        # T133 keeps working on the PASSWORD moment
  info$hd_via_pase <- TRUE
  token <- registro$generate(info$user)
  registro$add(token, info)
  restante <- .pase_restante(d$campos, ahora)
  vez <- (rafaga$n %||% 0L) + 1L
  .pase_rafaga_anotar(c(d$campos$jti, d$nuevo$jti), list(t0 = rafaga$t0 %||% as.numeric(ahora), n = vez))
  if (vez == 1L)
    tryCatch(log_action(user = info$user, module = "acceso", action = "entrar_con_pase",
                        description = "Entró con la sesión guardada en este dispositivo",
                        client_id = info$client_id, viewer_home_client_id = info$client_id),
             error = function(e) message("[PASE] log_action failed: ", conditionMessage(e)))
  message(sprintf("%s vez=%d %s", if (identical(d$nuevo$jti, d$campos$jti)) "[PASE] entered with the pass (young: not rotated)"
                                  else "[PASE] entered with the pass (rotated)", vez, .pase_diagnostico(request)))
  .pase_respuesta(pase_destino(request$QUERY_STRING %||% "", token),
                  pase_cookie_valor(pase_firmar(d$nuevo, llave), restante, ruta))
}

# "Salir": every pass of the user goes (all devices). FALSE when the write
# failed (the cookie is cleared anyway by ?salir_pase=).
sesion_pase_revocar <- function(usuario, modificar = .pase_tabla_modificar) {
  llave <- .pase_llave()
  if (is.null(llave) || is.null(usuario) || !nzchar(usuario)) return(FALSE)
  h <- .pase_huella(usuario, llave)
  ok <- modificar(function(t) t[t$huella != h, , drop = FALSE])
  message(sprintf("[PASE] revoked at sign-out: %s", if (isTRUE(ok)) "ok" else "WRITE FAILED"))
  isTRUE(ok)
}

# ?salir_pase=1: clears the cookie (the server rows go in sesion_pase_revocar()).
sesion_pase_borrar_respuesta <- function(request) {
  ruta <- pase_ruta(request) %||% "/"
  shiny::httpResponse(204L, content_type = "text/plain", content = "",
                      headers = list(`Set-Cookie` = pase_cookie_borrar(ruta), `Cache-Control` = "no-store"))
}

# ?pase_ok=1 (a fetch from the signed-in page, after EVERY new pass: the
# issue, the entry by pass and each renewal). 200 "ok" only when the request
# CARRIES a pass that verifies (signature and lifetimes) AND whose row is in
# the table and not replaced -- i.e. this browser holds the current pass
# (E2 point 1; a revoked pass of another user of the same browser is not
# enough, E2 2nd review B). 204 otherwise (no key, cookies blocked, no pass,
# table unreadable). Only on that 200 does the page take ?token= out of the
# address bar.
#
# It also marks that jti `visto` (one conditional write, only while NA): the
# sucesor is "seen" seconds after the browser got it, so "a replaced jti
# whose sucesor was never seen" really means a lost answer, and a stolen
# copy of the previous jti is a theft at once (E2, 2nd review A). A lost
# answer leaves the browser with the OLD pass: its ?pase_ok=1 finds that row
# replaced, answers 204 and marks nothing.
sesion_pase_ok_respuesta <- function(request, ahora = Sys.time(), piezas = list()) {
  nada <- shiny::httpResponse(204L, content_type = "text/plain", content = "",
                              headers = list(`Cache-Control` = "no-store"))
  llave <- .pase_llave()
  if (is.null(llave)) return(nada)
  campos <- pase_verificar(pase_de_cookie(request$HTTP_COOKIE %||% ""), llave, ahora)
  if (is.null(campos)) return(nada)
  leer      <- piezas$leer %||% .pase_tabla_leer
  modificar <- piezas$modificar %||% .pase_tabla_modificar
  tabla <- tryCatch(leer(), error = function(e) NULL)
  if (is.null(tabla)) return(nada)
  h <- .pase_huella(campos$u, llave)
  fila <- tabla[tabla$huella == h & tabla$jti == campos$jti, , drop = FALSE]
  if (nrow(fila) != 1L || !is.na(fila$reemplazado)) return(nada)
  if (is.na(fila$visto)) {
    ok <- tryCatch(modificar(function(t) {
      t$visto[t$huella == h & t$jti == campos$jti & is.na(t$visto)] <- .pase_utc(ahora)
      t
    }), error = function(e) FALSE)
    if (!isTRUE(ok)) message("[PASE] could not mark the pass as seen at ?pase_ok=")
  }
  shiny::httpResponse(200L, content_type = "text/plain", content = "ok",
                      headers = list(`Cache-Control` = "no-store"))
}

# ?renovar_pase=1 (the signed-in page, every PASE_RENOVAR_MS; E2 point 2):
# the same decision as an entry -- rotation, theft, revocation, the account
# read again -- but no token is minted and nothing is logged. ok: 204 with
# the pass the browser must hold; robo: 204 that clears the cookie; anything
# else: 204 with nothing (the pass ages out as before).
sesion_pase_renovar <- function(request, ahora = Sys.time(), piezas = list()) {
  nada <- shiny::httpResponse(204L, content_type = "text/plain", content = "", headers = list(`Cache-Control` = "no-store"))
  if (!sesion_pase_activo()) return(nada)
  texto <- pase_de_cookie(request$HTTP_COOKIE %||% "")
  ruta <- pase_ruta(request)
  if (!nzchar(texto) || is.null(ruta)) return(nada)
  d <- tryCatch(pase_decidir(texto, ahora, piezas), error = function(e) list(estado = "no"))
  if (identical(d$estado, "robo"))
    return(shiny::httpResponse(204L, content_type = "text/plain", content = "",
                               headers = list(`Set-Cookie` = pase_cookie_borrar(ruta), `Cache-Control` = "no-store")))
  if (!identical(d$estado, "ok")) return(nada)
  restante <- .pase_restante(d$campos, ahora)
  shiny::httpResponse(204L, content_type = "text/plain", content = "",
                      headers = list(`Set-Cookie` = pase_cookie_valor(pase_firmar(d$nuevo, .pase_llave()), restante, ruta),
                                     `Cache-Control` = "no-store"))
}

# ── Asking for the password again (Permisos) ─────────────────────────────────
# TRUE when `password` is the signed-in user's, by the sign-in's own check
# (auth_check_credentials(): the attempt limit, the emergency lock, the
# folder routing). `verificar` lets the tests pass their own. Never logs the
# password.
sesion_reautenticar <- function(usuario, password, verificar = NULL) {
  if (!is.character(usuario) || length(usuario) != 1L || !nzchar(trimws(usuario))) return(FALSE)
  if (is.null(verificar)) verificar <- auth_check_credentials()
  r <- tryCatch(verificar(usuario, password), error = function(e) list(result = FALSE))
  isTRUE(r$result) && identical(tolower(trimws(as.character(r$user_info$user %||% ""))), tolower(trimws(usuario)))
}

# ── A fresh credential for what moves money or access (Luis, 2026-12-25) ─────
# A session may come in by a pass whose credential (password or passkey) is
# days old (a pass born of a passkey lives 30 days). Confirming payments, the
# PPL file, bank accounts and users, tiers, permissions and access grants
# then ask for the fingerprint (or the password) again when that credential
# is older than CREDENCIAL_FRESCA_S. A confirmation counts for this session
# for the next CREDENCIAL_FRESCA_S (reportes/VEL_sesion_telefono_paso0.md §2).
#
# The credential moment is session$userData$hd_credencial_at (POSIXct): the
# token's login_at at sign-in (the password, the passkey, or -- entering by
# pass -- the pass's own credential moment), then each confirmation here.
# Missing or unreadable: not fresh (fail closed).
CREDENCIAL_FRESCA_S <- 12 * 3600
# The end-to-end test shortens it (options(hopdesk.credencial_fresca_s = 20)), as
# hopdesk.pase_rotar_s does for the rotation; production never sets it.
.credencial_fresca_s <- function() as.numeric(getOption("hopdesk.credencial_fresca_s", CREDENCIAL_FRESCA_S))

credencial_fresca_vigente <- function(session, ahora = Sys.time()) {
  m <- tryCatch(session$userData$hd_credencial_at, error = function(e) NULL)
  if (!inherits(m, "POSIXct") || length(m) != 1L || is.na(m)) return(FALSE)
  edad <- as.numeric(difftime(ahora, m, units = "secs"))
  edad >= -300 && edad <= .credencial_fresca_s()
}

# The credential moment from the token's login_at (ISO UTC text).
credencial_momento_de <- function(login_at) {
  m <- .pase_leer_utc(as.character(login_at %||% NA_character_)[1])
  if (length(m) != 1L || is.na(m)) NULL else m
}

# At the top of an action's observer, after its permission check:
#   if (!credencial_fresca(session, "confirmar_pagos", "boton")) return()
# TRUE: go on. FALSE: the action stops; a window asks for the fingerprint or
# the password and, once confirmed, fires the input `input_id` (of the
# calling module's session) again with the value it had, so the action runs
# from its start -- now fresh. Without the window wired (credencial_fresca_
# servidor() not run for this session): FALSE and a notice, never TRUE.
credencial_fresca <- function(session, accion, input_id, ahora = Sys.time()) {
  if (credencial_fresca_vigente(session, ahora)) return(TRUE)
  pedir <- tryCatch(session$userData$hd_cf_pedir, error = function(e) NULL)
  if (!is.function(pedir)) {
    tryCatch(shiny::showNotification(tr("sesion.fresca.no_disponible"), type = "error", duration = 8, session = session),
             error = function(e) NULL)
    return(FALSE)
  }
  valor <- tryCatch(shiny::isolate(session$input[[input_id]]), error = function(e) NULL)
  pedir(accion, session$ns(input_id), valor)
  FALSE
}

# The JavaScript that fires an input again: id and value as JSON (never
# pasted text). An action button's value goes back as the plain number.
.cf_reenviar_js <- function(id, valor) {
  v <- if (is.null(valor)) 1L else unclass(valor)
  sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});",
          jsonlite::toJSON(id, auto_unbox = TRUE),
          jsonlite::toJSON(v, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
}

# Once per session, in server() (app.R): the window, its checks and the log.
# usuario(): the signed-in person (the login's, never a visit's); cliente()
# and casa(): for log_action. `piezas` lets the tests replace the checks and
# the JavaScript: reautenticar(usuario, pwd), firma(usuario, respuesta),
# opciones(usuario), huella(usuario), runjs(js), log(...).
credencial_fresca_servidor <- function(input, output, session, usuario, cliente = function() NULL,
                                       casa = function() NULL, piezas = list()) {
  reautenticar <- piezas$reautenticar %||% function(u, p) sesion_reautenticar(u, p)
  firma        <- piezas$firma %||% function(u, r) passkey_confirmar(u, r)
  opciones     <- piezas$opciones %||% function(u) {
    t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
    if (is.null(t)) NULL else passkey_opciones_firma("permisos", u, tabla = t)
  }
  huella       <- piezas$huella %||% function(u) {
    if (!isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) return(FALSE)
    t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
    !is.null(t) && nrow(passkey_listar(u, t)) > 0L
  }
  runjs        <- piezas$runjs %||% shinyjs::runjs
  registrar    <- piezas$log %||% log_action
  ud <- session$userData
  pendiente <- NULL
  error <- shiny::reactiveVal(FALSE)
  quien <- function() tryCatch(as.character(usuario() %||% "")[1], error = function(e) "")

  ud$hd_cf_pedir <- function(accion, id, valor) {
    pendiente <<- list(accion = accion, id = id, valor = valor)
    error(FALSE)
    con_huella <- isTRUE(tryCatch(huella(quien()), error = function(e) FALSE))
    shiny::showModal(shiny::modalDialog(
      title = tr("sesion.fresca.titulo"),
      shiny::tags$p(tr("sesion.fresca.texto")),
      if (con_huella)
        shiny::tags$div(class = "mb-3", shiny::actionButton("hd_cf_huella",
          shiny::tagList(shiny::icon("fingerprint"), " ", tr("sesion.fresca.huella")),
          class = "btn btn-primary hd-passkey-boton")),
      shiny::passwordInput("hd_cf_pwd", tr("sesion.fresca.campo"), width = "100%"),
      shiny::uiOutput("hd_cf_error"),
      footer = shiny::tagList(shiny::modalButton(tr("sesion.fresca.cancelar")),
                              shiny::actionButton("hd_cf_ok", tr("sesion.fresca.confirmar"), class = "btn btn-outline-primary")),
      easyClose = TRUE), session = session)
  }
  output$hd_cf_error <- shiny::renderUI({
    e <- error()
    if (identical(e, "huella")) shiny::tags$div(class = "text-danger small mt-2", tr("sesion.fresca.huella_mal"))
    else if (isTRUE(e)) shiny::tags$div(class = "text-danger small mt-2", tr("sesion.fresca.incorrecta"))
  })
  exito <- function(via) {
    p <- pendiente; pendiente <<- NULL
    ud$hd_credencial_at <- Sys.time()
    error(FALSE)
    shiny::removeModal(session = session)
    tryCatch(registrar(user = quien(), module = "seguridad", action = "credencial_fresca",
                       description = tr("sesion.fresca.log", accion = (p$accion %||% "-"),
                                        via = tr(paste0("sesion.fresca.via.", via))),
                       client_id = tryCatch(cliente(), error = function(e) NULL),
                       viewer_home_client_id = tryCatch(casa(), error = function(e) NULL)),
             error = function(e) message("[SESION] log_action failed"))
    if (!is.null(p) && is.character(p$id) && length(p$id) == 1L && grepl("^[A-Za-z0-9_.-]+$", p$id))
      runjs(.cf_reenviar_js(p$id, p$valor))
  }
  shiny::observeEvent(input$hd_cf_huella, {
    op <- tryCatch(opciones(quien()), error = function(e) NULL)
    if (is.null(op)) { error("huella"); return() }
    session$sendCustomMessage("hdPasskeyFirmar", list(opciones = op, input = "hd_cf_firma"))
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$hd_cf_firma, {
    r <- input$hd_cf_firma
    if (!is.null(r$error)) { if (!identical(r$error, "NotAllowedError")) error("huella"); return() }
    if (isTRUE(tryCatch(firma(quien(), r), error = function(e) FALSE))) exito("huella") else error("huella")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$hd_cf_ok, {
    pwd <- shiny::isolate(input$hd_cf_pwd) %||% ""
    shiny::updateTextInput(session, "hd_cf_pwd", value = "")
    if (isTRUE(tryCatch(reautenticar(quien(), pwd), error = function(e) FALSE))) exito("contrasena") else error(TRUE)
  }, ignoreInit = TRUE)
  invisible(NULL)
}
