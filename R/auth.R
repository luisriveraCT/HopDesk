# =============================================================================
# R/auth.R
# Authentication helpers for shinymanager.
# Credentials stored in S3 as usuarios.rds.
# No reactives, no UI. Called once at startup and once per login attempt.
#
# Password storage (Stage 7 password hashing): passwords are stored as scrypt
# hashes, never plaintext. Contrary to what an earlier version of this
# comment claimed, shinymanager's data.frame credential path (which this app
# uses) natively supports hashed passwords via an `is_hashed_password` column
# + scrypt::verifyPassword() — no SQLite backend required, no custom
# comparator needed. See hash_password()/verify_password()/.is_scrypt_hash()
# below, and .migrate_legacy_passwords() for the transparent one-time
# upgrade of any pre-Stage-7 plaintext rows.
# =============================================================================

# ── Password hashing (Stage 7) ────────────────────────────────────────────────
# scrypt, not a custom scheme — well-understood, one well-known R package
# (already a shinymanager dependency, so nothing new to install), and it's
# the exact algorithm shinymanager's own hashed-password support expects.

# scrypt's own default (maxtime = 1) calibrates cost to ~1s of compute per
# call — deliberate, since scrypt is meant to resist brute force, but at
# ~0.8s measured on this hardware it made every login and every legacy-
# password migration noticeably slow. maxtime = 0.05 (~50ms measured)
# targets a level Mouse chose explicitly after seeing the real tradeoff:
# still real scrypt protection, far beyond the plaintext status quo either
# way, just tuned for a small known internal team rather than scrypt's
# default assumption of a mass public login surface. Cost parameters are
# baked into the hash string itself, so verify_password() below needs no
# matching setting — it always verifies at whatever cost the hash was
# created with.
hash_password <- function(plain) {
  scrypt::hashPassword(plain, maxtime = 0.05)
}

# Never throws — a malformed/legacy hash should fail verification, not crash
# the login attempt.
verify_password <- function(plain, hash) {
  tryCatch(isTRUE(scrypt::verifyPassword(hash, plain)), error = function(e) FALSE)
}

# scrypt hashes from this package always start with the base64 encoding of
# the literal string "scrypt" — a version/magic header baked into the hash
# format itself — and are always 128 chars long (both verified empirically:
# every hashPassword() output is exactly this). Checking both, not just the
# prefix, matters: a legacy plaintext password that happens to start with
# "c2NyeXB0" (e.g. literally "c2NyeXB0!2025") would otherwise be misclassified
# as already hashed, never migrated, and permanently lock its owner out.
.is_scrypt_hash <- function(x) {
  !is.na(x) & nzchar(x) & nchar(x) == 128L & startsWith(x, "c2NyeXB0")
}

# Transparently upgrades any legacy plaintext password_hash values in a raw
# usuarios data.frame to scrypt hashes, in place, and persists the upgrade
# back to S3 immediately if anything changed. No user-facing effect, no
# forced reset — the next login attempt authenticates exactly as before,
# just against a hash now.
#
# This is a deliberate safety net, not just a one-time migration: if a
# future password-write site is ever added without hashing (a mistake, not
# something to rely on), the very next time that row is loaded here it gets
# auto-corrected instead of staying broken forever. Do not remove this
# check as "redundant" — see docs/saas_rebuild/STAGE_7_PASSWORD_HASHING.md.
.migrate_legacy_passwords <- function(raw, cid) {
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw) ||
      !"password_hash" %in% names(raw)) return(raw)

  legacy <- !.is_scrypt_hash(raw$password_hash)
  if (!any(legacy)) return(raw)

  raw$password_hash[legacy] <- vapply(raw$password_hash[legacy], hash_password, character(1))

  # Re-read the freshest S3 state immediately before writing, and apply the
  # migration to THAT instead of the `raw` the caller already had (which may
  # have been read a while ago, e.g. inside auth_load_usuarios() after other
  # backfill steps already did their own slow S3 round trips). Without this,
  # writing the caller's stale `raw` back can silently clobber a concurrent
  # auth_save_usuarios() write on a different row -- a password reset, a
  # tier change -- that landed after `raw` was read but before this write.
  # This narrows that window to just this call's own round trip, matching
  # the risk level already accepted elsewhere in this app.
  key   <- paste0(cid, "/usuarios.rds")
  get0("s3_condicion_anotar", mode = "function", ifnotfound = function(k) NULL)(key)   # AWS1
  fresh <- tryCatch(
    suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
    error = function(e) NULL
  )
  if (is.data.frame(fresh) && nrow(fresh) && "password_hash" %in% names(fresh)) {
    fresh_legacy <- !.is_scrypt_hash(fresh$password_hash)
    if (any(fresh_legacy)) {
      fresh$password_hash[fresh_legacy] <- vapply(fresh$password_hash[fresh_legacy], hash_password, character(1))
      tryCatch({
        aws.s3::s3saveRDS(fresh, object = key, bucket = .s3_bucket(), headers = get0("s3_condicion_cabeceras", mode = "function", ifnotfound = function(k) list())(key))   # AWS1: a 412 is a failed backfill; the next login retries
        auth_invalidate_credentials(cid)
        message(sprintf("[AUTH] Migrated %d legacy plaintext password(s) -> scrypt hash for %s",
                        sum(fresh_legacy), cid))
      }, error = function(e) {
        message("[AUTH] Legacy password migration save failed (", cid, "): ", e$message)
      })
    }
  }

  raw
}

# Returns a data.frame in the exact format shinymanager expects:
# columns: user, password, admin (logical), name, tier
# On first run (no S3 record), seeds a default Dev account.
.normalize_credentials <- function(raw, default_client_id) {
  if ("deleted" %in% names(raw))
    raw <- raw[is.na(raw$deleted) | raw$deleted != TRUE, , drop = FALSE]
  if (!nrow(raw)) return(NULL)
  data.frame(
    user            = tolower(trimws(raw$username)),
    password        = raw$password_hash,
    is_hashed_password = TRUE,   # Stage 7 — migration below guarantees this by the time we get here
    admin           = unname(vapply(raw$tier, nivel_es_ti, logical(1))),
    name            = raw$display_name,
    tier            = raw$tier,
    account_code    = raw$account_code    %||% NA_character_,
    group_ids       = raw$group_ids       %||% "[]",
    client_id       = {
      cid_raw <- raw$client_id %||% default_client_id
      ifelse(is.na(cid_raw) | !nzchar(trimws(as.character(cid_raw))),
             default_client_id, cid_raw)
    },
    allowed_clients = raw$allowed_clients %||% "[]",
    # T133: when the password last changed (ISO UTC, NA if never), so an
    # open session can be checked against it from this cache (sesion_vieja()).
    password_changed_at = raw$password_changed_at %||% NA_character_,
    stringsAsFactors = FALSE
  )
}

# ── T166 (A): one credential read, telling "failed" from "absent" ────────────
# Rule 16: a failed read is not an empty table. ok = FALSE unless S3 answered
# with the object or CONFIRMED a 404 (its status, "(HTTP 404)", or its code,
# NoSuchKey): a 403, a timeout, a network error or a 5xx are failures, never
# "absent" (Coordinador, 2026-12-11). A 404 (no usuarios.rds yet) and an object
# with 0 rows (a client created but not yet activated: its first invitation
# must still go through) are ok, with no rows. Not .usuarios_leer_estricto():
# that one stop()s on a table that exists and is empty.
.cred_leer <- function(key) {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
    error = function(e) e)
  if (inherits(raw, "error")) {
    if (inherits(raw, "http_404") || grepl("\\(HTTP 404\\)|NoSuchKey", conditionMessage(raw)))
      return(list(ok = TRUE, df = NULL))
    message("[AUTH] credentials: could not read ", key, ": ", conditionMessage(raw))
    return(list(ok = FALSE, df = NULL))
  }
  if (is.null(raw)) return(list(ok = TRUE, df = NULL))
  if (!is.data.frame(raw)) {
    message("[AUTH] credentials: ", key, " is not a table")
    return(list(ok = FALSE, df = NULL))
  }
  list(ok = TRUE, df = as.data.frame(raw, stringsAsFactors = FALSE))   # T124: never a tibble
}

# The credential table shinymanager logs in against. attr "completa" (T166):
# FALSE when any read it needed failed (rule 16) -- the table then lacks some
# accounts, so reservar_usuario() must not take a name's absence from it as
# "free" (.usuarios_en_credenciales()). The table itself is used as before.
.load_or_init_credentials <- function() {
  cid <- tolower(Sys.getenv("CLIENT_ID"))
  completa <- TRUE
  leer <- function(key) {
    r <- .cred_leer(key)
    if (!isTRUE(r$ok)) completa <<- FALSE
    r$df
  }

  # Primary: this deployment's own users.
  # Use direct S3 read (not .s3_read) to bypass the missing-key blacklist and
  # avoid the CLIENT_ID env-var dependency inside .s3_key() — the same pattern
  # used for the hd-admin staff overlay below.
  raw <- if (nzchar(cid)) {
    leer(paste0(cid, "/", S3_KEYS$usuarios))
  } else {
    message("[AUTH] CLIENT_ID not set — skipping client credential load")
    NULL
  }
  if (!is.null(raw) && nrow(raw) > 0) raw <- .migrate_legacy_passwords(raw, cid)
  client_creds <- if (!is.null(raw) && nrow(raw) > 0)
    .normalize_credentials(raw, cid) else NULL

  # Staff overlay: when running as a client deployment (not hd-admin itself),
  # also load hd-admin principal + hopdesk accounts so they can log in here.
  # Stage 4 will formalize cross-client access; this is the credential layer.
  staff_creds <- NULL
  if (cid != "hd-admin") {
    hd_raw <- leer("hd-admin/usuarios.rds")   # T124: a plain data.frame (hd-admin's is a tibble in prod)
    if (!is.null(hd_raw) && nrow(hd_raw))
      hd_raw <- .migrate_legacy_passwords(hd_raw, "hd-admin")
    if (!is.null(hd_raw) && nrow(hd_raw)) {
      hd_staff <- hd_raw[hd_raw$tier %in% niveles_staff(), , drop = FALSE]
      if (nrow(hd_staff))
        staff_creds <- .normalize_credentials(hd_staff, "hd-admin")
    }
  }

  merged <- do.call(rbind, Filter(Negate(is.null), list(client_creds, staff_creds)))

  # Stage 4: when running as the shared hd-admin deployment, also load credentials
  # from every active client folder so client users can log in here. The
  # registry is read strictly too (T166): read_client_registry() answers an
  # empty registry when S3 fails, which would look like "no clients".
  if (cid == "hd-admin") {
    registry <- leer("hd-admin/client_registry.rds")
    if (!is.null(registry) && nrow(registry)) {
      active_clients <- registry[registry$status %in% "active", , drop = FALSE]
      client_creds_list <- lapply(active_clients$client_id, function(ccid) {
        raw_c <- leer(paste0(ccid, "/usuarios.rds"))
        if (is.null(raw_c) || !nrow(raw_c)) return(NULL)
        raw_c <- .migrate_legacy_passwords(raw_c, ccid)
        raw_c <- raw_c[!raw_c$tier %in% niveles_staff(), , drop = FALSE]
        if (!nrow(raw_c)) return(NULL)
        .normalize_credentials(raw_c, ccid)
      })
      client_creds_list <- Filter(Negate(is.null), client_creds_list)
      if (length(client_creds_list))
        merged <- do.call(rbind, c(list(merged), client_creds_list))
    }
  }
  if (!completa) message("[AUTH] credentials loaded INCOMPLETE: a read failed (T166)")

  if (!is.null(merged) && nrow(merged) > 0) {
    message(sprintf("[AUTH] Credentials loaded: %d client, %d staff",
                    nrow(client_creds %||% data.frame()),
                    nrow(staff_creds  %||% data.frame())))
    attr(merged, "completa") <- completa
    return(merged)
  }

  message("[AUTH] No credentials found in S3. Login will be rejected until accounts are created.")
  vacia <- data.frame(
    user     = character(),
    password = character(),
    admin    = logical(),
    name     = character(),
    tier     = character(),
    stringsAsFactors = FALSE
  )
  attr(vacia, "completa") <- completa
  vacia
}

# Cached at startup — avoids S3 read on every login attempt. Bounded by a TTL
# (not just explicit invalidation): auth_invalidate_credentials() only clears
# THIS process's copy, so a write from a genuinely separate process — the
# emergency recovery scripts (recover_mouse.R/add_bunny.R write straight to
# S3, deliberately not depending on this file at all), or another replica in
# a future horizontally-scaled deployment — has no way to signal this one to
# refresh. Without a TTL, "emergency recovery" on a live process could
# silently not take effect until an unrelated write or a restart. A 60s TTL
# bounds that to "at most a minute," at the cost of one extra credential
# refresh per minute of active use — on a plain client deployment that's one
# S3 read; on the shared hd-admin deployment it's one read per active client
# folder (.load_or_init_credentials() loops over the registry) — still a good
# trade given what it fixes.
# T166b: on the shared deployment this full table is only the fallback for a
# sign-in with no copy of the index (auth_entrada()); the sign-in, T133 and
# the user-name net read one folder at a time (auth_credenciales_carpeta()).
.auth_credentials    <- NULL
.auth_credentials_at <- NULL
.AUTH_CREDENTIALS_TTL <- 60   # seconds

auth_get_credentials <- function() {
  age   <- if (is.null(.auth_credentials_at)) Inf
           else as.numeric(Sys.time() - .auth_credentials_at, units = "secs")
  stale <- is.null(.auth_credentials) || age > .AUTH_CREDENTIALS_TTL

  if (stale) {
    message("[AUTH] Fetching credentials from S3 (usuarios.rds)...")
    t0 <- proc.time()
    .auth_credentials    <<- .load_or_init_credentials()
    .auth_credentials_at <<- Sys.time()
    message(sprintf("[AUTH] Credentials loaded (%d user(s)) in %.1fs",
                    nrow(.auth_credentials),
                    (proc.time() - t0)[["elapsed"]]))
  } else {
    message(sprintf("[AUTH] Credentials from cache (%d user(s), %.0fs old)",
                    nrow(.auth_credentials), age))
  }
  .auth_credentials
}

# Call after a successful save to force reload on next login attempt.
# T166b: with client_id, only that folder's cached credentials go (plus the
# full table, which holds every folder); without it, every folder. Saving
# client A's accounts never drops client B's copy.
auth_invalidate_credentials <- function(client_id = NULL) {
  .auth_credentials    <<- NULL
  .auth_credentials_at <<- NULL
  carpetas <- get0(".auth_carpetas", ifnotfound = NULL)   # a fixture may take this function alone
  if (is.environment(carpetas)) {
    quitar <- if (is.null(client_id)) ls(carpetas, all.names = TRUE)
              else intersect(tolower(trimws(as.character(client_id))), ls(carpetas, all.names = TRUE))
    if (length(quitar)) rm(list = quitar, envir = carpetas)
  }
  invisible(NULL)
}

# ── T166b: the sign-in routed by the index (shared hd-admin deployment) ─────
# The full load above reads every active client's usuarios.rds in series:
# 2 + N reads per refresh, 25-75 s with R blocked for N = 1,000
# (tareas/T166b_paso0.md §1). On the shared deployment the sign-in now reads
# hd-admin's accounts, the index (hd-admin/username_index.rds), the registry
# and ONLY the folder of the name typed, each cached on its own:
#   - a folder's credentials: 60 s (as before), let go after 10 min unused;
#   - the index and the registry: 60 s. A read that fails keeps the copy
#     there was (rule 16: never "empty") and is tried again at most every
#     10 s; with no copy at all, the sign-in falls back to the full load.
# Only a read that worked is cached (T171). A single-client deployment
# (CLIENT_ID other than hd-admin) keeps the full load: 2 reads.
.AUTH_HD_ADMIN        <- "hd-admin"
.AUTH_INDICE_KEY      <- "hd-admin/username_index.rds"
.AUTH_REGISTRO_KEY    <- "hd-admin/client_registry.rds"
.AUTH_CARPETA_SUELTA  <- 600   # s without a request before a folder's copy is let go
.AUTH_REF_REINTENTO   <- 10    # s between reads of an index/registry that failed
.auth_carpetas <- new.env(parent = emptyenv())   # folder -> list(tabla, at, usado)
.auth_ref      <- new.env(parent = emptyenv())   # "indice" / "registro" -> list(df, at, intento)
.auth_soltado_at <- NULL

auth_compartido <- function() identical(tolower(trimws(Sys.getenv("CLIENT_ID"))), .AUTH_HD_ADMIN)

# The credential columns .normalize_credentials() gives, with no rows.
.cred_vacia <- function() data.frame(
  user = character(), password = character(), is_hashed_password = logical(), admin = logical(),
  name = character(), tier = character(), account_code = character(), group_ids = character(),
  client_id = character(), allowed_clients = character(), password_changed_at = character(),
  stringsAsFactors = FALSE)

.auth_ms <- function(t0) 1000 * (proc.time()[["elapsed"]] - t0)

# One folder's accounts as the sign-in takes them (the rules of the full
# load): hd-admin's whole table; a client's without staff tiers. Deleted
# rows dropped, legacy passwords migrated. NULL or 0 rows: an empty table.
.cred_carpeta_preparar <- function(cid, raw) {
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) return(.cred_vacia())
  raw <- .migrate_legacy_passwords(raw, cid)
  if (cid != .AUTH_HD_ADMIN) raw <- raw[!raw$tier %in% niveles_staff(), , drop = FALSE]
  if (!nrow(raw)) return(.cred_vacia())
  .normalize_credentials(raw, cid) %||% .cred_vacia()
}

# The folders nobody asked for in 10 min are let go (looked at once a minute).
.auth_carpetas_soltar <- function(ahora) {
  if (!is.null(.auth_soltado_at) && as.numeric(difftime(ahora, .auth_soltado_at, units = "secs")) < 60) return(invisible())
  .auth_soltado_at <<- ahora
  for (cid in ls(.auth_carpetas, all.names = TRUE)) {
    e <- get(cid, envir = .auth_carpetas)
    if (as.numeric(difftime(ahora, e$usado, units = "secs")) > .AUTH_CARPETA_SUELTA) rm(list = cid, envir = .auth_carpetas)
  }
  invisible()
}

# One folder's credentials, cached 60 s. Always a table: attr "completa"
# FALSE (0 rows, nothing cached) when the read failed; attr "origen"
# "cache" or "read". Never a stale copy: a password changed or an account
# deleted must not sign in from an old table (the sign-in then goes on with
# no rows of that folder, auth_entrada()).
auth_credenciales_carpeta <- function(client_id, ahora = Sys.time()) {
  cid <- tolower(trimws(as.character(client_id)))
  marcar <- function(t, completa, origen) { attr(t, "completa") <- completa; attr(t, "origen") <- origen; t }
  if (length(cid) != 1L || is.na(cid) || !nzchar(cid)) return(marcar(.cred_vacia(), FALSE, "read"))
  .auth_carpetas_soltar(ahora)
  e <- get0(cid, envir = .auth_carpetas, inherits = FALSE)
  if (!is.null(e) && as.numeric(difftime(ahora, e$at, units = "secs")) <= .AUTH_CREDENTIALS_TTL) {
    e$usado <- ahora
    assign(cid, e, envir = .auth_carpetas)
    return(marcar(e$tabla, TRUE, "cache"))
  }
  t0 <- proc.time()[["elapsed"]]
  # get0(): a fixture may load auth.R alone, without global.R's S3_KEYS.
  r  <- .cred_leer(paste0(cid, "/", get0("S3_KEYS", ifnotfound = list())$usuarios %||% "usuarios.rds"))
  message(sprintf("[AUTH] folder read in %.3f s (T166b)", .auth_ms(t0) / 1000))
  if (!isTRUE(r$ok)) return(marcar(.cred_vacia(), FALSE, "read"))
  tabla <- .cred_carpeta_preparar(cid, r$df)
  assign(cid, list(tabla = tabla, at = ahora, usado = ahora), envir = .auth_carpetas)
  marcar(tabla, TRUE, "read")
}

# The index's ACTIVE rows: u (user name) and casa (home folder), trimmed and
# lower-case. A table without those columns is read as empty.
.auth_indice_preparar <- function(df) {
  vacia <- data.frame(u = character(), casa = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(df) || !nrow(df) || !all(c("username", "home_folder", "active") %in% names(df))) return(vacia)
  act <- df$active %in% TRUE
  data.frame(u = tolower(trimws(as.character(df$username[act]))),
             casa = tolower(trimws(as.character(df$home_folder[act]))), stringsAsFactors = FALSE)
}

# The registry's active client folders (sorted), hd-admin left out.
.auth_registro_preparar <- function(df) {
  if (!is.data.frame(df) || !nrow(df) || !all(c("client_id", "status") %in% names(df))) return(character())
  cid <- tolower(trimws(as.character(df$client_id[df$status %in% "active"])))
  sort(unique(cid[!is.na(cid) & nzchar(cid) & cid != .AUTH_HD_ADMIN]))
}

.auth_ref_guardar <- function(nombre, df, ahora) assign(nombre, list(df = df, at = ahora, intento = NULL), envir = .auth_ref)

# The index ("indice") or the registry ("registro"), cached 60 s.
# list(df, estado): estado "cache" (the copy, fresh), "read" (read now),
# "stale" (the read failed: the copy there was) or "none" (failed, and no
# copy: df NULL). A confirmed 404 reads as an empty table.
.auth_ref_leer <- function(nombre, key, preparar, ahora = Sys.time()) {
  e <- get0(nombre, envir = .auth_ref, inherits = FALSE)
  edad <- if (is.null(e$at)) Inf else as.numeric(difftime(ahora, e$at, units = "secs"))
  if (!is.null(e$df) && edad <= .AUTH_CREDENTIALS_TTL) return(list(df = e$df, estado = "cache"))
  viejo <- function() {
    if (is.null(e$df)) return(list(df = NULL, estado = "none"))
    message(sprintf("[AUTH] %s: kept the copy from %.0f s ago (T166b)", nombre, edad))
    list(df = e$df, estado = "stale")
  }
  if (!is.null(e$intento) && as.numeric(difftime(ahora, e$intento, units = "secs")) < .AUTH_REF_REINTENTO)
    return(viejo())
  t0 <- proc.time()[["elapsed"]]
  r  <- .cred_leer(key)
  message(sprintf("[AUTH] %s read in %.3f s (T166b)", nombre, .auth_ms(t0) / 1000))
  if (isTRUE(r$ok)) {
    df <- preparar(r$df)
    .auth_ref_guardar(nombre, df, ahora)
    return(list(df = df, estado = "read"))
  }
  e$intento <- ahora
  assign(nombre, e, envir = .auth_ref)
  viejo()
}
.auth_indice   <- function(ahora = Sys.time()) .auth_ref_leer("indice", .AUTH_INDICE_KEY, .auth_indice_preparar, ahora)
.auth_registro <- function(ahora = Sys.time()) .auth_ref_leer("registro", .AUTH_REGISTRO_KEY, .auth_registro_preparar, ahora)

# After this process writes the index (an account added or removed), its
# next sign-in reads it again: a new account signs in at once.
auth_invalidar_indice <- function() {
  ref <- get0(".auth_ref", ifnotfound = NULL)
  if (is.environment(ref) && exists("indice", envir = ref, inherits = FALSE)) rm(list = "indice", envir = ref)
  invisible(NULL)
}

# At process start (R/global.R): hd-admin's accounts, the index and the
# registry, in parallel where forking exists. Only a read that worked is
# kept (T171). The folder is prepared here, not in the forked worker: a
# password migration writes, and must invalidate this process's cache.
auth_precargar_entrada <- function() {
  if (!auth_compartido()) return(invisible(FALSE))
  claves <- c(.AUTH_INDICE_KEY, .AUTH_REGISTRO_KEY, paste0(.AUTH_HD_ADMIN, "/usuarios.rds"))
  leer <- function(k) tryCatch(.cred_leer(k), error = function(e) list(ok = FALSE, df = NULL))
  t0 <- proc.time()[["elapsed"]]
  r  <- if (.Platform$OS.type != "windows") parallel::mclapply(as.list(claves), leer, mc.cores = 3L)
        else lapply(as.list(claves), leer)
  bien  <- function(x) is.list(x) && isTRUE(x$ok)
  ahora <- Sys.time()
  if (bien(r[[1]])) .auth_ref_guardar("indice", .auth_indice_preparar(r[[1]]$df), ahora)
  if (bien(r[[2]])) .auth_ref_guardar("registro", .auth_registro_preparar(r[[2]]$df), ahora)
  if (bien(r[[3]]))
    assign(.AUTH_HD_ADMIN, list(tabla = .cred_carpeta_preparar(.AUTH_HD_ADMIN, r[[3]]$df), at = ahora, usado = ahora),
           envir = .auth_carpetas)
  message(sprintf("[AUTH] sign-in preload: %d of 3 read in %.3f s (T166b)",
                  sum(vapply(r, bien, logical(1))), .auth_ms(t0) / 1000))
  invisible(TRUE)
}

# The folder an unknown name reads, so its time matches a real one's (T162,
# §2.4): an active client chosen by a hash of the name typed. Always the
# same folder for the same name; NULL with no active client. The hash is the
# sign-in counter's keyed one (login_huella(), HMAC with the deployment's
# secret) when it is loaded: the repo is public, and with a plain hash anyone
# could tell which folder a made-up name warms. Without it (a test by
# pieces), md5.
.auth_carpeta_relleno <- function(u, activos) {
  if (!length(activos)) return(NULL)
  huella <- get0("login_huella", mode = "function", ifnotfound = NULL)
  h <- if (is.null(huella)) as.character(openssl::md5(enc2utf8(u)))
       else sub("^local:", "", suppressMessages(huella(u)))
  activos[(strtoi(substr(h, 1L, 7L), 16L) %% length(activos)) + 1L]
}

# The rows the sign-in checks for the name `u`. list(filas, estado,
# relleno, indice, carpeta):
#   estado "ok": filas are the name's rows (none: not an account here);
#          "sin_verificar": refuse with "could not verify", not counted;
#   relleno: a table with a real hash, for the equal-time scrypt;
#   indice / carpeta: what the sign-in's log line says.
# Nothing in the answer or its time may tell whether the name exists
# (Coordinador, 2026-12-13):
#   - "could not verify" depends ONLY on reads every name makes, before any
#     lookup by name: hd-admin's accounts (no copy) or the registry (no
#     copy). Then every name gets it, staff, client or made-up, after the
#     same reads;
#   - every name looks up exactly one client folder (its own, or the filler
#     one); when that read fails the name goes on with no rows of it -- the
#     usual "wrong user or password", counted, with the filler scrypt --,
#     exactly as a made-up name whose filler folder failed. The log line
#     says "folder failed". (Before T166b a folder that failed was left out
#     of the full load: the same answer.)
auth_entrada <- function(u, ahora = Sys.time()) {
  u <- tolower(trimws(as.character(u)))
  if (!auth_compartido()) {
    creds <- auth_get_credentials()
    return(list(filas = creds[!is.na(creds$user) & creds$user == u, , drop = FALSE], estado = "ok",
                relleno = creds, indice = "-", carpeta = "full"))
  }
  staff <- auth_credenciales_carpeta(.AUTH_HD_ADMIN, ahora)
  idx   <- .auth_indice(ahora)
  reg   <- .auth_registro(ahora)
  if (identical(attr(staff, "completa"), FALSE) || is.null(reg$df))   # §5.3, §5.5: for every name alike
    return(list(filas = .cred_vacia(), estado = "sin_verificar", relleno = staff, indice = idx$estado, carpeta = "-"))
  if (is.null(idx$df) || !nrow(idx$df)) {   # §5.2: no copy of the index (or an empty one): today's full load
    message("[AUTH] index unreadable and no copy: full load (T166b)")
    creds <- auth_get_credentials()
    return(list(filas = creds[!is.na(creds$user) & creds$user == u, , drop = FALSE], estado = "ok",
                relleno = creds, indice = idx$estado, carpeta = "full"))
  }
  leer <- function(cid) {   # one client folder: its rows of u, and what the log says
    cc <- auth_credenciales_carpeta(cid, ahora)
    if (identical(attr(cc, "completa"), FALSE)) return(list(filas = NULL, origen = "failed"))
    list(filas = cc[!is.na(cc$user) & cc$user == u, , drop = FALSE], origen = attr(cc, "origen"))
  }
  # hd-admin's accounts sign in against hd-admin's table, index or not (§5.3);
  # a suspended or archived client's accounts never sign in.
  filas   <- staff[!is.na(staff$user) & staff$user == u, , drop = FALSE]
  propias <- intersect(setdiff(unique(idx$df$casa[idx$df$u == u]), .AUTH_HD_ADMIN), reg$df)
  carpeta <- NULL
  for (casa in propias) {
    r <- leer(casa)
    filas   <- rbind(filas, r$filas)
    carpeta <- r$origen
  }
  if (is.null(carpeta)) {   # §2.4: no folder of its own looked up -> the filler folder, rows ignored
    relleno <- .auth_carpeta_relleno(u, reg$df)
    carpeta <- if (is.null(relleno)) "none" else leer(relleno)$origen
  }
  list(filas = filas, estado = "ok", relleno = staff, indice = idx$estado, carpeta = carpeta)
}

# T133 (T166b): the credentials a session's check needs -- hd-admin's
# accounts (always cached) and its own folder's. Elsewhere, the
# deployment's table as before.
auth_credenciales_de <- function(client_id) {
  if (!auth_compartido()) return(auth_get_credentials())
  staff <- auth_credenciales_carpeta(.AUTH_HD_ADMIN)
  cid   <- tolower(trimws(as.character(client_id %||% "")))
  if (length(cid) != 1L || is.na(cid) || !nzchar(cid) || cid == .AUTH_HD_ADMIN) return(staff)
  propia <- auth_credenciales_carpeta(cid)
  out <- rbind(staff, propia)
  attr(out, "completa") <- !identical(attr(staff, "completa"), FALSE) && !identical(attr(propia, "completa"), FALSE)
  out
}

# Every user name that can sign in here, for the sign-in waits in Bloqueadas
# (tiers_module.R). Shared deployment: hd-admin's accounts and the index's
# active names (cached); with no copy of the index, the full load.
auth_nombres_entrada <- function() {
  if (!auth_compartido()) return(as.character(auth_get_credentials()$user))
  idx <- .auth_indice()
  if (is.null(idx$df) || !nrow(idx$df)) return(as.character(auth_get_credentials()$user))
  unique(c(as.character(auth_credenciales_carpeta(.AUTH_HD_ADMIN)$user), idx$df$u))
}

# T166 (C): the emergency scripts (scripts/add_bunny.R, scripts/recover_mouse.R)
# write hd-admin/usuarios.rds outside the app, and recover_mouse.R even brings
# a deleted account back. Before either writes, the name must not be held in
# the index by ANOTHER folder: a staff account and a client account with the
# same name make shinymanager fail for both. The name's own row (home_folder
# hd-admin) is fine. The index is read strictly (.read_username_index()): a
# failed read stops the script too (rule 16), never "free".
nombre_libre_para_hd_admin <- function(username, leer_indice = .read_username_index) {
  u   <- tolower(trimws(username))
  idx <- leer_indice()
  casa <- tolower(trimws(as.character(idx$home_folder %||% rep(NA_character_, nrow(idx)))))
  otra <- which(tolower(trimws(idx$username)) == u & idx$active %in% TRUE & !casa %in% "hd-admin")
  if (length(otra))
    stop(sprintf("[UINDEX] '%s' is held in the index by folder '%s': nothing written", u, casa[otra[1]]),
         call. = FALSE)
  invisible(TRUE)
}

# Load raw usuarios.rds as a data.frame (all columns, not shinymanager format).
# client_id: explicit S3 folder slug (e.g. "networks", "hd-admin"). Defaults to
# Sys.getenv("CLIENT_ID") for backwards compatibility. Passing this explicitly
# is the Stage 4 mechanism for reading another client's folder without mutating
# the global env var (which would affect all concurrent sessions).
# ── Strict read of <cid>/usuarios.rds ─────────────────────────────────────────
# Returns the table, or NULL only when the object really does not exist (a
# new client). A read that fails, or comes back empty for an object that
# exists, is retried and then stop()s. It used to return an EMPTY table on
# any read error, which every caller took for "this client has no users":
# accepting an invitation, creating a user or lowering the user limit then
# saved that empty table plus their change, erasing every account of the
# client (found 2026-11-01, CM07/CM08). If S3 cannot say whether the object
# exists, it is assumed to exist (fail closed).
# TRUE / FALSE (only a 404) / NA (a 403, the network...): s3_objeto_existe()
# in R/persistence.R.
.usuarios_existe <- function(key) s3_objeto_existe(key, .s3_bucket())

# An object that exists but reads empty is legit only for a client whose
# accounts are all accounted for: every name the index (read strictly; a
# failed read stop()s) has ACTIVE with this folder as its home must be in
# `conocidas` (the names the caller already holds). A new client's first
# account: the index has none yet (load), or only the ones this save brings
# (save), so nothing indexed can be lost. A folder with accounts that reads
# empty still stop()s: its indexed names are not in `conocidas`.
.usuarios_vacio_legitimo <- function(key, conocidas) {
  if (is.null(conocidas)) return(FALSE)
  cid  <- tolower(trimws(sub("/usuarios\\.rds$", "", key)))
  idx  <- .read_username_index()
  casa <- tolower(trimws(as.character(idx$home_folder)))
  vivas <- tolower(trimws(as.character(idx$username)))[idx$active %in% TRUE & casa %in% cid]
  all(vivas %in% tolower(trimws(as.character(conocidas))))
}

# conocidas: NULL (default) keeps "exists but empty" a failed read; a
# character vector lets .usuarios_vacio_legitimo() take it as "no users".
.usuarios_leer_estricto <- function(key, intentos = 3L, espera = 0.5, conocidas = NULL) {
  ultimo_error <- NULL
  for (i in seq_len(intentos)) {
    raw <- tryCatch(
      suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
      error = function(e) { ultimo_error <<- e; NULL })
    # T124: always a plain data.frame. hd-admin's usuarios.rds is a tibble in
    # prod, where x[i, "col"] is a 1x1 table: editing or deleting a staff
    # account said "saved" and wrote nothing.
    if (is.data.frame(raw) && nrow(raw)) return(as.data.frame(raw, stringsAsFactors = FALSE))
    if (identical(.usuarios_existe(key), FALSE)) return(NULL)
    # Read fine (no error), a table with no rows: an empty seed of a new client
    # (initialize_client_folder wrote one until 2026-12-18).
    if (is.null(ultimo_error) && is.data.frame(raw) && i == intentos &&
        .usuarios_vacio_legitimo(key, conocidas)) return(NULL)
    if (i < intentos) Sys.sleep(espera)
  }
  stop(sprintf("[AUTH] could not read %s (%s)", key,
               if (is.null(ultimo_error)) "it exists but came back empty" else conditionMessage(ultimo_error)),
       call. = FALSE)
}

auth_load_usuarios <- function(client_id = NULL) {
  cid <- tolower(trimws(client_id %||% Sys.getenv("CLIENT_ID")))
  key <- paste0(cid, "/usuarios.rds")

  # A seeded empty file of a client with no indexed accounts is "no users".
  raw <- .usuarios_leer_estricto(key, conocidas = character(0))   # stop()s on a failed read: never "no users"
  if (is.null(raw)) {                   # no file yet: a client with no users
    return(data.frame(
      id                       = character(),
      account_code             = character(),
      username                 = character(),
      password_hash            = character(),
      display_name             = character(),
      tier                     = character(),
      client_id                = character(),
      permisos                 = character(),
      group_ids                = character(),
      allowed_clients          = character(),
      email                    = character(),
      emails_extra             = character(),   # T124: other addresses, JSON list
      requires_password_change = logical(),
      puesto                   = character(),
      password_changed_at      = character(),
      activo                   = logical(),
      created_at               = character(),
      last_login               = character(),
      deleted                  = logical(),
      deleted_at               = character(),
      desactivada_por_limite   = logical(),     # T166b: deleted by a limit change, name kept
      stringsAsFactors = FALSE
    ))
  }
  # Ensure all columns exist (forward compatibility)
  defaults <- list(permisos = "{}", activo = TRUE,
                   last_login = NA_character_, client_id = "",
                   deleted = FALSE, deleted_at = NA_character_,
                   account_code = NA_character_, group_ids = "[]",
                   allowed_clients = "[]",
                   email = NA_character_, emails_extra = "[]", requires_password_change = FALSE,
                   # T31: job title, and when the password last changed (a session
                   # older than that is closed). NA for accounts that predate them;
                   # nothing is rewritten in S3 to add them.
                   puesto = NA_character_, password_changed_at = NA_character_)
  # (T166b: desactivada_por_limite is completed at the end, after the backfills.)
  for (col in names(defaults))
    if (!col %in% names(raw)) raw[[col]] <- defaults[[col]]

  # Back-fill account_code for accounts created before this field existed.
  #
  # Re-reads the freshest S3 state immediately before writing (rather than
  # writing the `raw` snapshot read at the top of this function) so this
  # best-effort backfill can't silently clobber a concurrent
  # auth_save_usuarios() write on a different row -- e.g. an admin resetting
  # a password via tiers_module.R -- that landed after `raw` was read but
  # before this write. auth_load_usuarios() is called from several
  # read-looking sites (audit log viewer, email service, settings modules)
  # that can be in flight for a while, so this narrows the lost-update
  # window to just this write's own round trip, matching the risk level
  # already accepted elsewhere in the app (register_username(), tier edits).
  needs_code <- is.na(raw$account_code) | !nzchar(trimws(raw$account_code))
  if (any(needs_code)) {
    get0("s3_condicion_anotar", mode = "function", ifnotfound = function(k) NULL)(key)   # AWS1
    fresh <- tryCatch(
      suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
      error = function(e) NULL
    )
    if (is.data.frame(fresh) && nrow(fresh)) {
      for (col in names(defaults)) if (!col %in% names(fresh)) fresh[[col]] <- defaults[[col]]
      needs_code_fresh <- is.na(fresh$account_code) | !nzchar(trimws(fresh$account_code))
      if (any(needs_code_fresh)) {
        existing_nums <- suppressWarnings(as.integer(
          sub("^U0*", "", fresh$account_code[grepl("^U\\d+$", fresh$account_code)])))
        existing_nums <- existing_nums[!is.na(existing_nums)]
        next_n <- if (length(existing_nums)) max(existing_nums) + 1L else 1L
        for (i in which(needs_code_fresh)) {
          fresh$account_code[i] <- sprintf("U%04d", next_n)
          next_n <- next_n + 1L
        }
        tryCatch({
          aws.s3::s3saveRDS(fresh, object = key, bucket = .s3_bucket(), headers = get0("s3_condicion_cabeceras", mode = "function", ifnotfound = function(k) list())(key))   # AWS1: a 412 is a failed backfill; the next login retries
          auth_invalidate_credentials(cid)
        }, error = function(e) message("[AUTH] account_code backfill save failed: ", e$message))
      }
      raw <- fresh
    }
  }

  # Back-fill client_id for accounts that predate the multi-tenant model.
  # Same re-read-immediately-before-write reasoning as account_code above.
  needs_cid <- is.na(raw$client_id) | !nzchar(trimws(raw$client_id %||% ""))
  if (any(needs_cid)) {
    get0("s3_condicion_anotar", mode = "function", ifnotfound = function(k) NULL)(key)   # AWS1
    fresh <- tryCatch(
      suppressMessages(suppressWarnings(aws.s3::s3readRDS(object = key, bucket = .s3_bucket()))),
      error = function(e) NULL
    )
    if (is.data.frame(fresh) && nrow(fresh)) {
      for (col in names(defaults)) if (!col %in% names(fresh)) fresh[[col]] <- defaults[[col]]
      needs_cid_fresh <- is.na(fresh$client_id) | !nzchar(trimws(fresh$client_id %||% ""))
      if (any(needs_cid_fresh)) {
        fresh$client_id[needs_cid_fresh] <- cid
        tryCatch({
          aws.s3::s3saveRDS(fresh, object = key, bucket = .s3_bucket(), headers = get0("s3_condicion_cabeceras", mode = "function", ifnotfound = function(k) list())(key))   # AWS1: a 412 is a failed backfill; the next login retries
          auth_invalidate_credentials(cid)
        }, error = function(e) message("[AUTH] client_id backfill save failed: ", e$message))
        message(sprintf("[AUTH] client_id backfilled for %d user(s) → %s", sum(needs_cid_fresh), cid))
      }
      raw <- fresh
    }
  }

  # Stage 7: transparently upgrade any legacy plaintext passwords. Every
  # real caller of this function (Settings ▸ Usuarios, tiers_module.R,
  # etc.) goes through here, so this is the other natural choke point
  # alongside .load_or_init_credentials()'s own read sites (the login path).
  raw <- .migrate_legacy_passwords(raw, cid)

  # T166b: desactivada_por_limite is TRUE on a row a limit change deleted
  # (its name stays reserved, see usuarios_cambios_nombre). A table older
  # than the column, or a row saved before it existed (the rebase leaves NA
  # on S3's older rows once a newer row brings it), reads FALSE. Only what is
  # returned: S3 is not rewritten for it.
  raw$desactivada_por_limite <- if ("desactivada_por_limite" %in% names(raw))
    raw$desactivada_por_limite %in% TRUE else rep(FALSE, nrow(raw))
  raw
}

# Live accounts of `tier` in one client's user table: not deleted and not
# deactivated (an inactive account cannot log in, so it does not count).
usuarios_vivos_nivel <- function(df, tier) {
  if (!is.data.frame(df) || !nrow(df) || !"tier" %in% names(df)) return(0L)
  activo  <- if ("activo"  %in% names(df)) !(df$activo  %in% FALSE) else rep(TRUE, nrow(df))
  borrado <- if ("deleted" %in% names(df))   df$deleted %in% TRUE   else rep(FALSE, nrow(df))
  sum(df$tier %in% tier & activo & !borrado)
}

# unico_vivo tiers that have a live account in `antes` and none in `despues`.
# A tier the client never had (a new client before its first dev) is not lost.
# Luis 2026-12-21: accounts that END UP at a staff tier in `despues` and were
# not at that same tier in `antes` (new rows, or a tier changed to a staff
# one), by username. Pure; NULL or no rows in `antes` = every staff row.
usuarios_promovidos_a_staff <- function(antes, despues) {
  if (!is.data.frame(despues) || !nrow(despues) || !"tier" %in% names(despues)) return(character())
  u <- tolower(trimws(as.character(despues[["username"]])))
  t <- as.character(despues[["tier"]])
  # get0: some tests load this file without R/tier_registry.R (as auth_resolve_perms below).
  es <- !is.na(t) & t %in% get0("niveles_staff", mode = "function", ifnotfound = function() character())()
  if (!any(es)) return(character())
  previo <- if (is.data.frame(antes) && nrow(antes) && "tier" %in% names(antes))
    setNames(as.character(antes[["tier"]]), tolower(trimws(as.character(antes[["username"]])))) else character()
  antes_t <- unname(previo[u])
  unique(u[es & (is.na(antes_t) | antes_t != t)])
}

usuarios_niveles_perdidos <- function(antes, despues) {
  Filter(function(t) usuarios_vivos_nivel(antes, t) > 0L && usuarios_vivos_nivel(despues, t) == 0L,
         niveles_unico_vivo())
}

# T166b (§4): what a save does to the user names, `antes` (S3 now; NULL for
# a first table) against `despues`. A name is live while its row is not
# deleted: a deactivated account keeps its name. A name is reserved while its
# row is live, or deleted by a limit change (desactivada_por_limite: the
# screen promises those accounts keep their data, and the limit's rollback
# brings them back); only Usuarios' delete, or a row that disappears, frees
# it. altas: live after and not before (an account brought back included: it
# must still be reserved for this folder); bajas: reserved before and not
# after; renombradas: ids present in both whose user name differs.
usuarios_cambios_nombre <- function(antes, despues) {
  marca <- function(d, col) if (col %in% names(d)) d[[col]] %in% TRUE else rep(FALSE, nrow(d))
  nombres <- function(d, conserva) {
    if (!is.data.frame(d) || !nrow(d) || !"username" %in% names(d)) return(character())
    fila <- !marca(d, "deleted") | (conserva & marca(d, "desactivada_por_limite"))
    u <- tolower(trimws(as.character(d$username[fila])))
    unique(u[!is.na(u) & nzchar(u)])
  }
  vivos      <- function(d) nombres(d, FALSE)
  reservados <- function(d) nombres(d, TRUE)
  ren <- character()
  tiene <- function(d) is.data.frame(d) && nrow(d) && all(c("id", "username") %in% names(d))
  if (tiene(antes) && tiene(despues)) {
    ids <- as.character(despues$id)
    m   <- match(ids, as.character(antes$id))
    nu  <- tolower(trimws(as.character(despues$username)))
    au  <- tolower(trimws(as.character(antes$username)))[m]
    otro <- !is.na(ids) & !is.na(m) & !is.na(nu) & !is.na(au) & nu != au
    ren <- unique(ids[otro])
  }
  # T179: names live before and after whose main e-mail changed (compared as
  # the reset compares it; no e-mail and "" are the same).
  correo <- function(d, u) {
    if (!"email" %in% names(d)) return(rep("", length(u)))
    vivo <- !marca(d, "deleted")
    e <- tolower(trimws(as.character(d$email[vivo])))[match(u, tolower(trimws(as.character(d$username[vivo]))))]
    ifelse(is.na(e), "", e)
  }
  ambos <- intersect(vivos(antes), vivos(despues))
  cambio_correo <- if (length(ambos)) ambos[correo(antes, ambos) != correo(despues, ambos)] else character()
  list(altas = setdiff(vivos(despues), vivos(antes)),
       bajas = setdiff(reservados(antes), reservados(despues)), renombradas = ren,
       correos = cambio_correo)
}

# T166b: no save loses the limit mark. A row sent without it (a table built
# before the column existed, or a caller that never read it: NA) keeps S3's
# TRUE while the row stays deleted; FALSE is only written on purpose
# (Usuarios' delete). Rows match by user name, as the rebase does.
usuarios_conservar_limite <- function(df, actual) {
  col <- "desactivada_por_limite"
  if (!is.data.frame(df) || !nrow(df) || !is.data.frame(actual) || !nrow(actual) ||
      !col %in% names(actual) || !"username" %in% names(df)) return(df)
  if (!col %in% names(df)) df[[col]] <- NA
  m <- match(tolower(trimws(as.character(df$username))), tolower(trimws(as.character(actual$username))))
  borrada <- if ("deleted" %in% names(df)) df$deleted %in% TRUE else rep(FALSE, nrow(df))
  hereda <- is.na(df[[col]]) & !is.na(m) & actual[[col]][m] %in% TRUE & borrada
  df[[col]][hereda] <- TRUE
  df
}

# Every name in `altas` must be ACTIVE in the index with this folder as its
# home: reserved (reservar_usuario()) before the save, so a new account can
# always sign in (the sign-in is routed by the index). The index is read
# strictly: a failed read stop()s as well. The error names no account.
usuarios_altas_en_indice <- function(altas, cid) {
  idx  <- .read_username_index()
  u    <- tolower(trimws(as.character(idx$username)))
  casa <- tolower(trimws(as.character(idx$home_folder)))
  falta <- !altas %in% u[idx$active %in% TRUE & casa %in% cid]
  if (any(falta))
    stop(sprintf("[UINDEX] refusing to save users for %s: %d new account(s) not reserved in the index for this folder (T166b)",
                 cid, sum(falta)), call. = FALSE)
  invisible(TRUE)
}

# Save usuarios data.frame to S3 and invalidate the login cache.
# client_id: explicit folder slug — same Stage 4 override as auth_load_usuarios().
# Throws on failure — callers must wrap in tryCatch and surface the error to the user.
# Last safety net: refuses to write an empty table, or one that drops more
# than half of the accounts that are active in S3 right now, unless
# alta_inicial = TRUE. Deactivating keeps the row (activo/deleted), so a
# legitimate limit change still passes; what it stops is a save built on a
# table that was read empty. It reads S3 first, strictly: if that read fails,
# the save fails too (fail closed).
# base: the table the caller started from. With it, only the caller's own
# changes (rows added, changed or removed against base, by username) are
# applied on S3's current table, so another session's accounts saved since
# are kept (lost update, CM15). The checks below then run on that result.
# evento (T72-G): the action's log row, written by the write layer once the
# write worked (.t72_entrada, as .s3_write does); without it the write leaves
# its sin_evento entry. The write itself (s3saveRDS, its strict read, the
# rebase and the locks) is the one of always.
# acceso_staff (Luis 2026-12-21): an account that ends up at a staff tier it
# did not have (usuarios_promovidos_a_staff) is refused unless the folder is
# hd-admin AND the caller says it checked and confirmed it (TRUE, only from
# Usuarios after nivel_staff_permitido() and the typed confirmation). In a
# client folder it is refused always. hd-admin's very first table
# (alta_inicial) is the bootstrap and passes.
auth_save_usuarios <- function(df, client_id = NULL, alta_inicial = FALSE, base = NULL, evento = NULL,
                               acceso_staff = FALSE) {
  cid <- tolower(trimws(client_id %||% Sys.getenv("CLIENT_ID")))
  key <- paste0(cid, "/usuarios.rds")
  # AWS1: usuarios.rds goes up with If-Match (the strict read takes its ETag
  # first). Another save in between is a 412: with `base` (the screen's
  # rebase) it reads again, rebases and checks again, up to 3 times; without
  # it the table would go over whole, so the 412 is the error the screen
  # shows. A first table (alta_inicial) never goes over an existing one.
  anotar   <- get0("s3_condicion_anotar", mode = "function", ifnotfound = function(k) invisible(NULL))
  cabecera <- get0("s3_condicion_cabeceras", mode = "function", ifnotfound = function(k) list())
  es_412   <- get0("s3_es_412", mode = "function", ifnotfound = function(e, cabeceras = NULL) FALSE)
  df_sesion <- df
  for (intento in 1:3) {
  df <- df_sesion
  actual <- NULL
  if (!isTRUE(alta_inicial)) {
    if (!is.data.frame(df) || !nrow(df))
      stop("[AUTH] refusing to save an empty user table for ", cid,
           " (alta_inicial = TRUE if that is really intended)", call. = FALSE)
    anotar(key)
    # Empty is taken only if every indexed account of the folder is in df.
    actual <- .usuarios_leer_estricto(key, conocidas = as.character(df$username))
    if (is.data.frame(base) && is.data.frame(actual) && nrow(actual))
      df <- rebase_por_id(df, base, actual, "username")
    df <- usuarios_conservar_limite(df, actual)
    # Every path (demote, deactivate, delete, limit change, a stale table
    # from another session) ends here, so the "last live account of a
    # unico_vivo tier" lock lives here too, against S3 as it is now.
    perdidos <- usuarios_niveles_perdidos(actual, df)
    if (length(perdidos))
      stop(sprintf("[AUTH] refusing to save users for %s: no live %s account would remain",
                   cid, paste(perdidos, collapse = ", ")), call. = FALSE)
    if (is.data.frame(actual) && nrow(actual)) {
      activo  <- if ("activo"  %in% names(actual)) !(actual$activo  %in% FALSE) else rep(TRUE, nrow(actual))
      borrado <- if ("deleted" %in% names(actual))   actual$deleted %in% TRUE   else rep(FALSE, nrow(actual))
      activas <- unique(tolower(trimws(actual$username[activo & !borrado])))
      quedan  <- sum(activas %in% tolower(trimws(df$username)))
      if (length(activas) && quedan < length(activas) / 2)
        stop(sprintf("[AUTH] refusing to save users for %s: only %d of its %d active accounts would remain",
                     cid, quedan, length(activas)), call. = FALSE)
    }
  }
  promovidas <- usuarios_promovidos_a_staff(actual, df)
  if (length(promovidas) && !(identical(cid, "hd-admin") && (isTRUE(acceso_staff) || isTRUE(alta_inicial))))
    stop(structure(class = c("acceso_staff_negado", "error", "condition"), list(
      message = sprintf("[AUTH] refusing to save users for %s: %d account(s) would get a staff tier without the staff grant",
                        cid, length(promovidas)), call = NULL)))
  # T166b (§4): the index follows the accounts in this same call. A name
  # that changes is refused; a new live name must already be reserved for
  # this folder (strict read; a failed read stops too: nothing written).
  nombres <- usuarios_cambios_nombre(actual, df)
  if (length(nombres$renombradas))
    stop(sprintf("[UINDEX] refusing to save users for %s: an account's user name changed (T166b)", cid), call. = FALSE)
  if (length(nombres$altas)) usuarios_altas_en_indice(nombres$altas, cid)
  # T179: an account whose e-mail changes loses its fingerprint BEFORE the
  # write (NA, "unknown": a reset reads this folder), so a save that fails
  # never leaves a fingerprint of an e-mail the account does not have. A
  # failed index write stops the save: nothing written. The index writes are
  # the second write of this save's action (T72-E: a staff-only "/parte").
  parte_indice <- if (!is.list(evento)) NULL else if (!is.null(evento$.parte_de)) evento else
    evento_parte_de(evento$accion, evento$modulo, evento$usuario, evento$home)
  if (length(nombres$correos))
    modificar_indice_huellas(nombres$correos, rep(cid, length(nombres$correos)),
                         rep(NA_character_, length(nombres$correos)), evento = parte_indice)
  cab <- if (isTRUE(alta_inicial)) list(`If-None-Match` = "*") else cabecera(key)
  subio <- tryCatch({
    utils::capture.output(aws.s3::s3saveRDS(df, object = key, bucket = .s3_bucket(), headers = cab), type = "output")
    TRUE
  }, error = function(e) e)
  if (isTRUE(subio)) break
  if (!es_412(subio, cab)) stop(subio)
  if (!is.data.frame(base) || isTRUE(alta_inicial) || intento == 3L)
    stop(structure(class = c("s3_conflicto", "error", "condition"), list(
      message = tryCatch(tr("comun.guardado_conflicto"), error = function(e) "Alguien más guardó este dato hace un momento. Recarga y vuelve a intentar."),
      call = NULL, tabla = "usuarios.rds")))
  message("[AWS1] usuarios.rds changed in between (", cid, "): read again and rebase (", intento, "/3)")
  }
  if (exists(".t72_entrada", mode = "function"))
    tryCatch(.t72_entrada("usuarios.rds", key, df, if (is.data.frame(actual)) nrow(actual) else NA_integer_,
                          evento = evento),
             error = function(e) message("[T72] write not logged: ", conditionMessage(e)))
  # T166b (§4): a name no longer reserved in this folder (Usuarios' delete,
  # or its row gone; never a limit change's) is given back in the index right
  # after the save (only its row for this folder). If that write
  # fails the account stays deleted and the name stays taken, as before T166b:
  # attr "indice_pendiente" says so (the screen's T74 warning), and the daily
  # reconciliation reports it.
  pendiente <- character()
  if (length(nombres$bajas))
    pendiente <- tryCatch({ unregister_username(nombres$bajas, home_folder = cid); character() },
                          error = function(e) {
                            message("[UINDEX] names not given back after the save (", cid, "): ", conditionMessage(e))
                            nombres$bajas
                          })
  # T179: the fingerprints of the new accounts and of the changed e-mails,
  # after the write. If this fails (or there is no key) those rows stay NA:
  # the reset reads this folder, slower but never wrong.
  poner <- unique(c(nombres$altas, nombres$correos))
  if (length(poner)) {
    vivo  <- if ("deleted" %in% names(df)) !(df$deleted %in% TRUE) else rep(TRUE, nrow(df))
    email <- if ("email" %in% names(df)) as.character(df$email[vivo]) else rep(NA_character_, sum(vivo))
    email <- email[match(poner, tolower(trimws(as.character(df$username[vivo]))))]
    tryCatch(modificar_indice_huellas(poner, rep(cid, length(poner)), indice_huella_correo(email), evento = parte_indice),
             error = function(e) message("[UINDEX] e-mail fingerprints not written after the save (", cid,
                                         "), left unknown: ", conditionMessage(e)))
  }
  auth_invalidate_credentials(cid)
  if ((length(nombres$altas) || length(nombres$bajas)) && exists("auth_invalidar_indice", mode = "function"))
    auth_invalidar_indice()   # a cache: outside the app (a job, a test by pieces) there is none
  if (exists("avisar_senal", mode = "function")) avisar_senal("usuarios_db", cid)   # T83: open Usuarios tabs re-read
  res <- TRUE
  if (length(pendiente)) attr(res, "indice_pendiente") <- pendiente
  invisible(res)
}

# ── T83: signals for lists that are not sync-bus tables ─────────────────────
# Usuarios (usuarios.rds, saved above with its own s3saveRDS) and Invitaciones
# (hd-admin/pending_invites.rds) were read once per session: an account
# activated or changed in another session never showed until a reload.
# avisar_senal() bumps the sync bus's version for `nombre` in each client's
# stamp (a session polls its own client's, staff at home hd-admin's); the
# app registers the two names with no table of their own (app.R). Never makes
# the save fail; outside the app (the emails job, a test by pieces, nothing
# registered) it does nothing.
SENAL_USUARIOS     <- "senal:usuarios"
SENAL_INVITACIONES <- "senal:invitaciones"
avisar_senal <- function(nombre, clientes) {
  if (!exists("bump_sync_version", mode = "function")) return(invisible(FALSE))
  if (!nombre %in% names(get0(".SYNC_REGISTRY", ifnotfound = list()))) return(invisible(FALSE))
  clientes <- unique(tolower(trimws(as.character(clientes))))
  clientes <- clientes[!is.na(clientes) & nzchar(clientes)]
  for (cid in clientes)
    tryCatch(bump_sync_version(nombre, client_id = cid),
             error = function(e) message("[T83] signal ", nombre, " not sent (", cid, "): ", conditionMessage(e)))
  invisible(length(clientes) > 0L)
}

# auth_resolve_perms() lives in R/permisos.R (registry-driven).

# Case-insensitive credential checker for shinymanager.
# Resolves credentials fresh on every login attempt so accounts created during
# the running session are immediately usable without a server restart.
#
# Stage 7: no custom password comparison lives here. `creds` (below) carries
# is_hashed_password = TRUE on every row (.normalize_credentials()), and
# every real read path hashes any legacy plaintext before it reaches here
# (.migrate_legacy_passwords()) — so shinymanager's own check_credentials()
# already does the right thing via its native scrypt::verifyPassword()
# support. Nothing to change here when the hashing scheme itself changes.
# ── T166 (B): one user name in two folders ───────────────────────────────────
# shinymanager takes every row of the name typed and fails on two ("the
# condition has length > 1"), so auth_check_credentials() hands it only that
# name's row, and two or more rows never sign in: the rest of the app assumes
# a user name is unique.
# TRUE when the password matches ANY of the rows. Every row is checked (no
# early exit): the time does not depend on which one matches.
.auth_alguna_coincide <- function(filas, password) {
  hash <- if ("is_hashed_password" %in% names(filas)) filas$is_hashed_password %in% TRUE else rep(FALSE, nrow(filas))
  ok <- vapply(seq_len(nrow(filas)), function(i)
    if (hash[i]) verify_password(password, filas$password[i])
    else identical(as.character(filas$password[i]), password), logical(1))
  any(ok)
}

# Tells hd-admin's staff (Panorama) once per name and process: an aviso with
# clave login_repetido|<name> and repetir = FALSE, never a password or hash.
# The process remembers the names it already told, so attempts never add
# writes. Never throws: the sign-in is refused all the same.
.auth_repetidos_avisados <- new.env(parent = emptyenv())
.auth_avisar_repetido <- function(usuario, carpetas) {
  if (exists(usuario, envir = .auth_repetidos_avisados, inherits = FALSE)) return(invisible(FALSE))
  assign(usuario, TRUE, envir = .auth_repetidos_avisados)
  agregar <- get0("avisos_agregar", mode = "function", ifnotfound = NULL)
  staff   <- get0("niveles_staff", mode = "function", ifnotfound = NULL)
  if (is.null(agregar) || is.null(staff)) return(invisible(FALSE))
  tryCatch({
    agregar("hd-admin", list(
      tipo = "automatico", severidad = "atencion", niveles = staff(),
      titulo = tr("cuentas.aviso_repetido.titulo", usuario = usuario),
      cuerpo = tr("cuentas.aviso_repetido.cuerpo", usuario = usuario,
                  carpetas = paste(unique(as.character(carpetas)), collapse = ", ")),
      clave = paste0("login_repetido|", usuario), repetir = FALSE))
    invisible(TRUE)
  }, error = function(e) {
    message("[AUTH] the repeated user name aviso failed (T166): ", conditionMessage(e))
    invisible(FALSE)
  })
}

auth_check_credentials <- function() {
  # T161: an empty user or password is never an attempt. It returns FALSE
  # before the credentials are read and before scrypt runs, so it costs
  # nothing and can never add to an attempt counter. The user is trimmed
  # (as below), a password never is. The log line names no user.
  vacio <- function(x, recortar) {
    !is.character(x) || length(x) != 1L || is.na(x) || !nzchar(if (recortar) trimws(x) else x)
  }
  function(user, password) {
    if (vacio(user, TRUE) || vacio(password, FALSE)) {
      message("[AUTH] intento vacío ignorado (T161)")
      return(list(result = FALSE, user_info = NULL))
    }
    # T162: the attempt limit (R/login_intentos.R). During a wait the attempt
    # is refused before the credentials and before scrypt (a check would say
    # whether the password was right) and is not counted. A name that does
    # not exist runs one scrypt too, so the time never tells which exist.
    # Each piece via get0(): a fixture that takes this function alone runs
    # it as before (app.R sources the file; test_t162 checks it does).
    pieza  <- function(f, otra) get0(f, mode = "function", ifnotfound = otra)
    ahora  <- Sys.time()
    espera <- tryCatch(pieza("login_espera", function(u, a) 0)(user, ahora), error = function(e) 0)
    if (espera > 0) {
      message("[AUTH] attempt during a sign-in wait refused, not counted (T162)")
      pieza("login_aviso", function(...) NULL)("espera", espera)
      return(list(result = FALSE, user_info = NULL))
    }
    u     <- tolower(trimws(user))
    # T166b: on the shared deployment only this name's folder is read, routed
    # by the index (auth_entrada()); elsewhere the deployment's table. Via
    # pieza(): a fixture that takes this function alone gets the full table
    # as before. "Could not verify" (hd-admin's accounts or the registry
    # unreadable, for every name alike) is not counted, as the lock list
    # (CM14). The log line names no user.
    t_ruta <- proc.time()[["elapsed"]]
    ruta  <- pieza("auth_entrada", function(u) {
      cr <- auth_get_credentials()
      list(filas = cr[!is.na(cr$user) & cr$user == u, , drop = FALSE], estado = "ok", relleno = cr,
           indice = "-", carpeta = "full")
    })(u)
    message(sprintf("[AUTH] sign-in: index %s, folder %s, %.0f ms (T166b)", ruta$indice %||% "-",
                    ruta$carpeta %||% "-", 1000 * (proc.time()[["elapsed"]] - t_ruta)))
    if (identical(ruta$estado, "sin_verificar")) {
      message("[AUTH] sign-in refused: hd-admin's accounts or the registry could not be read (T166b)")
      pieza("login_aviso", function(...) NULL)("sin_verificar")
      return(list(result = FALSE, user_info = list(user = user, message = tr("niveles.hdadmin.login_sin_verificar"))))
    }
    creds <- ruta$relleno   # a table with a real hash, for the filler scrypt
    # T166 (B): shinymanager gets only this name's row. With two or more (one
    # name in two folders) nobody signs in on it. A password that matches no
    # row is an ordinary failure: counted (T162) and the usual answer, so
    # nobody learns the name is repeated. One that matches is refused with
    # its own notice, hd-admin is told, and it is NOT counted as a failure.
    # The log names no user (T162: the typed text is never logged).
    filas <- ruta$filas
    if (nrow(filas) > 1L) {
      if (!.auth_alguna_coincide(filas, password)) {
        s <- tryCatch(pieza("login_registrar_fallo", function(u, a) 0)(user, ahora), error = function(e) 0)
        if (s > 0) pieza("login_aviso", function(...) NULL)("espera", s)
        return(list(result = FALSE, user_info = NULL))
      }
      message(sprintf("[AUTH] sign-in refused: one user name in %d folders (T166)", nrow(filas)))
      .auth_avisar_repetido(u, filas$client_id)
      pieza("login_aviso", function(...) NULL)("repetido")
      return(list(result = FALSE, user_info = list(user = user, message = tr("cuentas.entrar.repetido"))))
    }
    inner <- shinymanager::check_credentials(filas)
    if (!nrow(filas))
      pieza("login_relleno_scrypt", function(p, c) NULL)(password, creds)
    res   <- inner(u, password)
    if (!isTRUE(res$result)) {
      s <- tryCatch(pieza("login_registrar_fallo", function(u, a) 0)(user, ahora), error = function(e) 0)
      if (s > 0) pieza("login_aviso", function(...) NULL)("espera", s)
      return(res)
    }

    # Emergency lock check — runs only after a successful credential match.
    # The lock file is cached for 60s; a compromised active session is terminated
    # separately via the app.R session observer.
    if (isTRUE(res$result)) {
      lock <- tryCatch(read_emergency_lock(), error = function(e) NULL)
      # Unreadable and no list read before: deny rather than let a locked
      # account in because S3 failed (CM14). A stale list is used as is.
      if (is.null(lock)) {
        message("[AUTH] Login denied: the lock list could not be verified for ", user)
        get0("login_aviso", mode = "function", ifnotfound = function(...) NULL)("sin_verificar")   # T162: shinymanager never shows user_info$message
        return(list(result = FALSE,
                    user_info = list(user = user, message = tr("niveles.hdadmin.login_sin_verificar"))))
      }
      if (is.data.frame(lock) && nrow(lock) > 0 &&
          any(tolower(lock$username) == tolower(trimws(user)))) {
        message("[AUTH] Login blocked by emergency lock: ", user)
        get0("login_aviso", mode = "function", ifnotfound = function(...) NULL)("bloqueada")       # T162: idem
        return(list(
          result    = FALSE,
          user_info = list(
            user    = user,
            message = "Esta cuenta ha sido bloqueada. Contacta a tu administrador."
          )
        ))
      }
    }

    # T162: in, so the typed name's failures are forgotten (a write only when
    # it had a row; a failed write never stops the sign-in).
    if (isTRUE(res$result))
      tryCatch(get0("login_registrar_exito", mode = "function", ifnotfound = function(u, a) NULL)(user, ahora),
               error = function(e) NULL)

    # T133: the login moment rides in the token's user_info (.tok) and in
    # res_auth, so a password changed after it closes this session.
    if (isTRUE(res$result) && !is.null(res$user_info))
      res$user_info$login_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    res
  }
}

# ── T133: a session opened before the account's last password change ───────
# TRUE only when both times read (ISO UTC, "%Y-%m-%dT%H:%M:%SZ") and the
# change is strictly later than the login. NA, unreadable or a tie: FALSE --
# an account that never changed its password, or a session with no login
# moment, is never closed by this.
sesion_vieja <- function(login_at, changed_at) {
  leer <- function(x) {
    x <- as.character(x %||% NA_character_)[1]
    if (is.na(x) || !nzchar(x)) return(as.POSIXct(NA))
    as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }
  l <- leer(login_at); c <- leer(changed_at)
  !is.na(l) && !is.na(c) && c > l
}

# The decision for one session: its account's row in the credentials cache
# (`creds`, auth_credenciales_de(client_id) since T166b: hd-admin's accounts
# and the session's own folder; user and client_id, the account's own
# folder -- staff by their home), and sesion_vieja() on it. No row, two rows
# or no times: FALSE.
sesion_debe_cerrarse <- function(usuario, client_id, login_at, creds) {
  if (!is.data.frame(creds) || !nrow(creds) || is.null(usuario) || !nzchar(usuario %||% "")) return(FALSE)
  if (!"password_changed_at" %in% names(creds)) return(FALSE)
  fila <- creds[tolower(creds$user) == tolower(usuario) & creds$client_id %in% client_id, , drop = FALSE]
  nrow(fila) == 1L && isTRUE(sesion_vieja(login_at, fila$password_changed_at))
}

# The token's login moment, set after THIS session changed its own password
# (to the same password_changed_at it wrote), so sesion_vieja() keeps it.
# shinymanager keeps its tokens in a private field of its R6 registry
# (.tok, shinymanager 1.0.410: private$tokens and private$tokens_user); this
# is the one place that reaches in (tests/test_t133_sesiones.R pins the
# fields). Any failure: FALSE, nothing changed.
.tok_renovar_login <- function(token, login_at) tryCatch({
  priv <- shinymanager:::.tok$.__enclos_env__$private
  if (!is.character(token) || length(token) != 1L || !nzchar(token) || !token %in% priv$tokens) return(FALSE)
  priv$tokens_user[[token]]$login_at <- login_at
  TRUE
}, error = function(e) FALSE)

# The session's token as its URL carries it (?token="..."), without the
# quotes shinymanager puts around it; "" when there is none or on any error.
# One reader for app.R: T133's renewal and T148's check at the start.
sesion_token <- function(session) tryCatch({
  qs <- session$clientData$url_search
  if (is.null(qs)) qs <- ""
  tk <- shiny::parseQueryString(qs)$token
  if (is.null(tk)) "" else gsub("\"", "", tk)
}, error = function(e) "")

# T148: TRUE only while `token` is still in shinymanager's registry of live
# tokens. "Salir" (.tok$remove) takes it out of there but leaves its user row
# (tokens_user), and secure_server() fills res_auth from that row without
# asking -- app.R's current_user_info() asks here first. is_valid_server(),
# never is_valid(): is_valid() is single use (it counts each call).
# `registro`: shinymanager's .tok (tests pass a broken one). Anything that is
# not one live token, or any error: FALSE (fail closed: the login's "unknown").
tok_sesion_vigente <- function(token, registro = NULL) tryCatch({
  if (!is.character(token) || length(token) != 1L || is.na(token) || !nzchar(token)) return(FALSE)
  if (is.null(registro)) registro <- shinymanager:::.tok
  isTRUE(registro$is_valid_server(token))
}, error = function(e) FALSE)
