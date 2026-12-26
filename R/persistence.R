# =============================================================================
# R/persistence.R
# All S3 read/write operations in one place.
# Every public function follows the same pattern:
#   load_*()  → returns a normalized tibble (never NULL, never errors to caller)
#   save_*()  → writes to S3, returns invisible(TRUE)
# =============================================================================

# ── Internal S3 helpers ────────────────────────────────────────────────────────
#
# Credential convention (set in .Renviron, never commit to git):
#
#   CLIENT_ID=networks           ← unique slug for this deployment (only this changes per client)
#   S3_BUCKET=my-bucket          ← shared bucket name
#   AWS_ACCESS_KEY_ID=AKIAxx     ← standard AWS env vars (picked up automatically by aws.s3)
#   AWS_SECRET_ACCESS_KEY=xxxx
#   AWS_DEFAULT_REGION=us-east-1
#
# All S3 objects are stored under a "<client_id>/" prefix inside the bucket.
# Client isolation is enforced at the prefix level via IAM policy (see Stage 7).
#
# Adding a new client = new .Renviron changing only CLIENT_ID. Zero code changes required.
#
# Future IAM migration path: when per-client IAM keys are available, .s3_bucket()
# and s3_init() accept an optional `client_id` override. The calling convention
# stays identical — only the credential lookup changes. Until then, one shared key
# covers all prefixes, scoped by IAM prefix-level policy.
# ─────────────────────────────────────────────────────────────────────────────

# Returns the CLIENT_ID slug (lowercased for S3 prefix use)
.client_id <- function() {
  id <- Sys.getenv("CLIENT_ID")
  if (!nzchar(id))
    stop("CLIENT_ID environment variable is not set. ",
         "Set it in .Renviron (e.g. CLIENT_ID=networks).", call. = FALSE)
  toupper(trimws(id))
}

# Returns the S3 bucket name.
# Future per-client IAM migration: accept optional client_id param and look up
# a client-specific S3_BUCKET_{CLIENT_ID} var here if present.
.s3_bucket <- function() {
  b <- Sys.getenv("S3_BUCKET")
  if (!nzchar(b))
    stop("S3_BUCKET environment variable is not set.", call. = FALSE)
  b
}

# Keys owned by the DEPLOYMENT itself (the hd-admin control plane) rather than
# by any tenant. Only these may still resolve their prefix from CLIENT_ID when
# no client_id is passed -- see .s3_key() below. The forecasting entries are
# catalogs (definitions of sources/methods/indicators, plus the fetch
# diagnostics log), shared config rather than anyone's financial data, and they
# are reached through .s3_read(), which takes no client_id at all.
.DEPLOYMENT_OWNED_KEYS <- c(
  "client_registry.rds", "username_index.rds", "emergency_lock.rds",
  "hop_grants.rds", "hop_requests.rds", "notifications.rds",
  "pending_invites.rds",
  "forecasting_sources.rds", "forecasting_methods.rds",
  "forecasting_indicators.rds"
)
# T190: forecasting_fetch_log.rds left this list -- each client keeps its own
# download log (the series are the client's since T172). Off the list, a call
# without client_id stops on the shared deployment instead of writing to hd-admin/.

# Prefixes every S3 key with "<client_id>/" for logical isolation within the bucket.
# e.g. "invoice_moves.rds" → "networks/invoice_moves.rds"
# client_id: optional override — used by cross-client staff access (Stage 4).
#
# FAIL-CLOSED (2026-09-25). CLIENT_ID answers "which deployment am I". On a
# single-tenant deployment that is also "whose data is this" -- the two
# coincide, so defaulting to it there is correct and is left untouched. On the
# shared hd-admin deployment they are different questions, and CLIENT_ID is the
# control plane's own identity, never a tenant's. Defaulting to it silently is
# what wrote Networks' manual invoices, SAP snapshots and audit rows under
# hd-admin/, where they then sat as a frozen July snapshot that later sessions
# read back as if it were live Networks data -- showing invoices users had
# already deleted and making a finished cleanup look undone. A wrong guess here
# is invisible by inspection, so refuse to guess: the error below names the
# exact call that forgot to thread client_id.
.s3_key <- function(key, client_id = NULL) {
  if (!is.null(client_id) && nzchar(client_id))
    return(paste0(tolower(trimws(client_id)), "/", key))

  # Computed from the env var rather than reusing global.R's
  # IS_ADMIN_DEPLOYMENT so this file stays sourceable on its own, the way
  # every script in scripts/ sources it (without global.R).
  is_shared_deployment <- tolower(trimws(Sys.getenv("CLIENT_ID"))) == "hd-admin"

  if (is_shared_deployment && !(key %in% .DEPLOYMENT_OWNED_KEYS)) {
    stop("[.s3_key] refusing to guess a tenant for '", key, "': no client_id was passed, ",
         "and CLIENT_ID='", Sys.getenv("CLIENT_ID"), "' is this shared deployment's own ",
         "identity, not a tenant's. Thread the session's effective_client_id() through ",
         "to this call.", call. = FALSE)
  }
  paste0(tolower(.client_id()), "/", key)
}

# Attempts one S3 read with a bounded, synchronous retry -- shared by
# .s3_read() and .s3_read_with(). Found 2026-09-06: both used to call
# aws.s3::s3readRDS() exactly once and treat ANY error identically to a
# genuine "this object doesn't exist" — a transient timeout/blip (exactly
# what's likely right after a cold app-process boot, when connection pools
# haven't warmed up yet) got marked "confirmed missing" in
# .s3_missing_cache for a full 60 seconds (.S3_MISSING_CACHE_TTL below),
# with NO retry and no self-heal except some UNRELATED later read of the
# same key happening to fire after the TTL expired. A real, reported
# incident: a provision converted to a real item just before an app
# relaunch was invisible everywhere (Agenda de hoy AND Calendario) right
# after the relaunch, until converting a third, unrelated item forced a
# fresh read of the same file and the "missing" item reappeared alongside
# it — consistent with exactly this mechanism, not a genuine data-loss bug.
# Mirrors the same bounded-retry shape the WRITE side already has
# (save_pagar_hoy_with_retry(), s3_save_with_retry(), 2026-08-05/
# 2026-09-03) rather than trying to distinguish a real 404 from a
# transient network error by parsing aws.s3's error object -- this
# codebase has never needed to do that reliably, and guessing at its
# exact error shape risks a different, subtler bug.
# T88-3: a key S3 CONFIRMS does not exist (s3_objeto_existe() FALSE: a 404,
# never a 403 or a network error -- those are NA) is not retried: three GETs
# and a second of sleep for a file that is not there cost ~1.1 s per missing
# key on every sign-in. The answer is the same ok = FALSE as before (A2: a
# failed read is never an empty table; "does not exist" only where S3 says
# so), plus no_existe = TRUE so the caller does not ask S3 a second time.
# Anything else -- a 403, a timeout, an object that exists but failed to
# read -- retries exactly as before.
.s3_read_raw_with_retry <- function(full_key, bucket,
                                     max_attempts = 3, retry_delay = 0.5) {
  last_err <- NULL
  for (attempt in seq_len(max_attempts)) {
    out <- NULL
    ok <- tryCatch({
      suppressMessages(capture.output(
        out <- aws.s3::s3readRDS(object = full_key, bucket = bucket),
        type = "output"
      ))
      TRUE
    }, error = function(e) { last_err <<- e; FALSE })
    if (ok) return(list(ok = TRUE, value = out, error = NULL, attempts = attempt))
    if (attempt == 1L && exists("s3_objeto_existe", mode = "function") &&   # absent in a fixture by pieces: retry as before
        identical(s3_objeto_existe(full_key, bucket), FALSE))
      return(list(ok = FALSE, value = NULL, error = last_err, attempts = 1L, no_existe = TRUE))
    if (attempt < max_attempts) Sys.sleep(retry_delay)
  }
  list(ok = FALSE, value = NULL, error = last_err, attempts = max_attempts, no_existe = FALSE)
}

# .s3_read_with(): like .s3_read() but accepts an explicit client_id override.
# Checks the preload cache under the FULL prefix key (e.g. "networks/movimientos.rds")
# so that Phase-2 batch fetches benefit subsequent load_*() calls without the
# cross-session cross-client collision that the bare-suffix key scheme had.
.s3_read_with <- function(key, client_id = NULL) {
  full_key <- .s3_key(key, client_id = client_id)
  bucket   <- .s3_bucket()
  # Preload cache hit — keyed by full_key to isolate different clients.
  if (exists(full_key, envir = .s3_preload_cache, inherits = FALSE)) {
    .s3_filas_registrar(full_key, .s3_preload_cache[[full_key]])
    return(.s3_preload_cache[[full_key]])
  }
  # PERF11: this session's read-ahead (R/s3_lote.R) -- never inside a write
  # operation (.s3_previa_buscar() answers NULL there). "falta" is S3's own
  # NoSuchKey from the batch: noted as missing, as a 404 here would be.
  previa <- if (is.function(get0(".s3_previa_buscar", mode = "function"))) .s3_previa_buscar(full_key) else NULL
  if (!is.null(previa)) {
    if (identical(previa$estado, "ok")) {
      .s3_filas_registrar(full_key, previa$valor)
      return(previa$valor)
    }
    .s3_missing_cache_set(full_key)
    return(NULL)
  }
  if (.s3_missing_cache_hit(full_key)) return(NULL)
  result <- .s3_read_raw_with_retry(full_key, bucket)
  if (!isTRUE(result$ok)) {
    if (isTRUE(result$no_existe)) .s3_missing_cache_set(full_key)   # T88-3: S3 already said 404
    else if (!isTRUE(.s3_missing_si_no_existe(full_key, bucket)) &&
             is.function(get0("s3_fallo_anotar", mode = "function")))   # absent in a fixture by pieces
      s3_fallo_anotar(full_key)   # PERF16 (5/5): not "does not exist" -- a read that failed
    return(NULL)
  }
  .s3_filas_registrar(full_key, result$value)
  result$value
}

# ── "Does not exist" only when S3 says so (CM09, 2026-11-01) ─────────────────
# A failed read used to mark the key missing for .S3_MISSING_CACHE_TTL
# seconds whatever the cause, so one transient error became a minute of empty
# reads for the whole process -- and any save in that minute started from
# nothing. Now only a key S3 confirms does not exist is cached as missing;
# if S3 cannot answer, nothing is cached (the next read tries again).
# Does an S3 object exist? TRUE, FALSE or NA -- the one function every "may I
# start from an empty table?" check asks (here, auth.R, app_audit.R and
# pasivos_audit.R). aws.s3::object_exists() is a HEAD that returns FALSE for
# ANY non-success answer: 404 (no such object) and 403 (no permission)
# alike, and the strict reads before a write took that FALSE for "a new
# file" -- credentials that lost read access would have saved a table with
# only the new rows over the real one (found 2026-11-11). aws.s3 says the
# status only in a message ("Client error: (403) Forbidden"), so it is read:
#   TRUE   the object exists;
#   FALSE  S3 answered 404 / NoSuchKey: it really does not exist;
#   NA     anything else -- 403, another status, a network error, or a FALSE
#          with no status at all. Callers take NA as "it may exist": a write
#          stops, nothing is cached as missing.
# Assumption: the roles that read prod (the app's key and D's OIDC role) have
# s3:ListBucket. Without it S3 answers 403 even for a key that does not
# exist; that is NA here: fail closed, so a first file could not be created
# -- the safe side (tests/test_s3_existe.R). Calls nothing of another file:
# tests that load auth.R or app_audit.R alone take it by name.
s3_objeto_existe <- function(full_key, bucket, cabeza = aws.s3::object_exists) {
  avisos <- character()
  r <- tryCatch(
    withCallingHandlers(cabeza(full_key, bucket = bucket),
                        message = function(m) {
                          avisos <<- c(avisos, conditionMessage(m))
                          invokeRestart("muffleMessage")
                        }),
    error = function(e) NA)
  if (isTRUE(r)) return(TRUE)
  if (identical(as.logical(r)[1], FALSE) && any(grepl("\\(404\\)|NoSuchKey|Not Found", avisos)))
    return(FALSE)
  NA
}
.s3_existe_full <- function(full_key, bucket = .s3_bucket()) s3_objeto_existe(full_key, bucket)
# Answers (invisibly) whether S3 confirmed the key does not exist.
.s3_missing_si_no_existe <- function(full_key, bucket = .s3_bucket()) {
  no_existe <- identical(.s3_existe_full(full_key, bucket), FALSE)
  if (no_existe) .s3_missing_cache_set(full_key)
  invisible(no_existe)
}

# ── PERF16 (5/5): the reads that did not come out ────────────────────────────
# .s3_read_with() and .s3_read() answer NULL both for a key S3 confirms does
# not exist and for a read that failed three times (a timeout, a 403, an
# object that would not read) -- and most loaders turn either one into an
# empty table. A caller that must tell them apart (the sync bus's reload; the
# opening's phase 2, T171) takes a mark before a SYNCHRONOUS call and asks
# after it:
#   m <- s3_fallos_marca(); x <- load_algo(client_id = cid)
#   if (s3_fallos_marca() > m) ...   # a read under it failed: x is not the table
#   s3_fallos_desde(m)               # which keys (attribute "n": how many failures)
# Counted: a failed read S3 did not confirm absent -- a 403 counts unless S3
# also answered 404. Not counted: a confirmed 404, a key cached as missing,
# the read-ahead's "falta". Process-wide and never reset: a mark is only
# compared with a later one, around a call that does not yield to Shiny (no
# promises, no later::), so no other session's read falls in between.
# One expression with a plain name on the left: the fixtures that load this
# file by pieces walk its top-level `name <- ...` and read e[[2]] as a name.
.s3_fallos <- local({
  e <- new.env(parent = emptyenv())
  e$n <- 0L
  e$ultimos <- list()   # the last .S3_FALLOS_ANILLO: list(n, llave, t)
  e
})
.S3_FALLOS_ANILLO <- 200L
s3_fallo_anotar <- function(full_key) {
  n <- .s3_fallos$n + 1L
  u <- c(.s3_fallos$ultimos, list(list(n = n, llave = full_key, t = Sys.time())))
  if (length(u) > .S3_FALLOS_ANILLO) u <- u[seq.int(length(u) - .S3_FALLOS_ANILLO + 1L, length(u))]
  .s3_fallos$ultimos <- u
  .s3_fallos$n <- n
  invisible(n)
}
s3_fallos_marca <- function() .s3_fallos$n
s3_fallos_desde <- function(marca) {
  u <- Filter(function(f) f$n > marca, .s3_fallos$ultimos)
  structure(unique(vapply(u, function(f) f$llave, character(1))), n = .s3_fallos$n - marca)
}

# ── Row counts last seen per key, for the write net in .s3_write() ───────────
.s3_filas <- new.env(parent = emptyenv())
# Each count carries the time it was seen and is trusted for .S3_FILAS_TTL
# seconds only: another process or worker may have grown the table since
# (10 -> 100), and a count left at 10 would let a write of 9 through without
# a look at S3 (review of f95b42d, 2026-11-01). Past the TTL the net reads S3.
.S3_FILAS_TTL <- 60   # seconds
.s3_filas_registrar <- function(full_key, x) {
  if (is.data.frame(x))
    assign(full_key, list(n = nrow(x), t = proc.time()[["elapsed"]]), envir = .s3_filas)
  invisible(NULL)
}
.s3_filas_vigente <- function(full_key) {
  r <- if (exists(full_key, envir = .s3_filas, inherits = FALSE)) get(full_key, envir = .s3_filas) else NULL
  if (is.null(r) || proc.time()[["elapsed"]] - r$t > .S3_FILAS_TTL) NA_integer_ else r$n
}

# ── Write net: a save may not silently shrink a table (CM09) ─────────────────
# On by default for every key (opt-out), so a save added tomorrow is covered
# without anyone remembering to ask for it:
#   - tables that only grow (.S3_SOLO_CRECEN): any shrink is refused;
#   - every other data.frame: refused if it would keep fewer than half of the
#     rows S3 holds (tables of 4+ rows), or none at all.
# A shrink the registry flags is confirmed against a strict fresh read before
# refusing, so a stale count never blocks a legitimate save. Intended shrinks
# ("Vaciar agenda", purges, log rotation) pass permitir_reduccion = TRUE.
# options(hopdesk.s3_red = "aviso") logs instead of refusing (an operational
# escape hatch if a false positive ever shows up in production).
# Abonos and Bancos' papelera too (CM19): voiding is a status and restoring
# adds an event; neither removes rows. A client's contacts too (CM20):
# deactivating is a status.
# The hd-admin control-plane tables (CM13) only grow too: rows change status
# (approved, revoked, read...) but are never removed.
# Requisiciones' 6 tables too (front E): trashing is a mark, never a removal.
# REQ_KEYS lives in R/requisiciones_persistence.R; scripts that source this
# file alone simply do not have it.
.S3_SOLO_CRECEN <- function() c(unname(unlist(S3_KEYS[c("pasivos_audit", "papelera", "bancos_confirmados", "abonos", "bancos_papelera", "pasivos_proveedores", "revisiones")])),
                                "contacts.rds",
                                "adjuntos_documentos.rds",   # T106: documents are trashed by a mark, never removed
                                .HD_ADMIN_SOLO_CRECEN,
                                if (exists("REQ_KEYS")) unname(unlist(REQ_KEYS)),
                                # T138 F3: the Notificaciones queue and the job's record.
                                if (exists("NOTIF_PENDIENTES_KEY")) c(NOTIF_PENDIENTES_KEY, NOTIF_ENVIADAS_KEY))
# Keys outside the net, each for a reason:
#   pagar_hoy*: Agenda is a queue -- confirming the day's payments empties it;
#               its writes rebase on strict reads since A2 (CM10).
#   sap_snapshot_*: replaced wholesale from the ERP on every fetch.
#   agenda_sync_config / sync_versions: one-row or list state, not tables.
#   emergency_lock*: hd-admin's list of locked accounts -- unlocking removes the
#               row by design (the last one empties it); writes rebase on
#               strict reads since CM13.
.S3_SIN_RED <- function() c(unname(unlist(S3_KEYS[c("pagar_hoy", "pagar_hoy_sync",
                                                     "agenda_sync_config", "sync_versions")])),
                            "sap_snapshot_AR.rds", "sap_snapshot_AP.rds", "emergency_lock.rds")
.s3_sin_red <- function(key) key %in% .S3_SIN_RED() || grepl("^pagar_hoy_user_.*\\.rds$", key)

# Why a shrink from `antes` to `despues` rows is refused, or NULL if it is fine.
.s3_motivo_reduccion <- function(key, antes, despues) {
  if (is.na(antes) || antes == 0L || despues >= antes) return(NULL)
  if (key %in% .S3_SOLO_CRECEN())
    return(sprintf("%s only grows: %d -> %d rows", key, antes, despues))
  if (despues == 0L)
    return(sprintf("%s would be emptied: %d -> 0 rows", key, antes))
  if (antes >= 4L && despues < antes / 2)
    return(sprintf("%s would lose more than half its rows: %d -> %d", key, antes, despues))
  NULL
}

.s3_red_revisar <- function(obj, key, client_id, full_key) {
  if (!is.data.frame(obj) || .s3_sin_red(key)) return(invisible(NULL))
  despues <- nrow(obj)
  antes   <- .s3_filas_vigente(full_key)
  # Unknown, or the registry says this shrinks: ask S3 itself (strict read).
  if (is.na(antes) || !is.null(.s3_motivo_reduccion(key, antes, despues))) {
    # AWS1b: a count, not the read this write starts from -- outside the
    # write operation, so it never notes the ETag of what is there NOW (the
    # PUT would then match it: a false If-Match) and never pays a HEAD.
    # PERF11: and never from the session's read-ahead (sin_previa): the net
    # counts what S3 holds now, and its read notes nothing either.
    op <- get0(".s3_escritura_op", mode = "environment")
    if (!is.null(op)) {
      op_previo <- op$id; sin_previo <- op$sin_previa
      op$id <- NULL; op$sin_previa <- TRUE
      on.exit({ op$id <- op_previo; op$sin_previa <- sin_previo }, add = TRUE)
    }
    actual <- .s3_leer_para_escribir(key, client_id)   # stop()s on a failed read
    antes  <- if (is.data.frame(actual)) nrow(actual) else NA
  }
  motivo <- .s3_motivo_reduccion(key, antes, despues)
  if (is.null(motivo)) return(invisible(NULL))
  if (identical(getOption("hopdesk.s3_red", "bloquear"), "aviso")) {
    message("[S3_RED] would refuse (aviso mode, written anyway): ", motivo)
    return(invisible(NULL))
  }
  stop("[S3_RED] refusing to write: ", motivo,
       " (pass permitir_reduccion = TRUE if this is intended)", call. = FALSE)
}

# Read for a read-modify-write. .s3_read_with() returns NULL both for "no
# such object" and for a read that failed after its retries, and a write
# built on that NULL replaces the whole file with only its own new rows (the
# usuarios.rds incident of 2026-11-01, in every other table). This one reads
# past the caches and stop()s unless S3 says the object really does not
# exist; if S3 cannot say, it assumes it exists (fail closed). A 403 is
# "cannot say" too (s3_objeto_existe() above): object_exists() alone took it
# for "does not exist".
.s3_existe <- function(key, client_id) {
  full_key <- .s3_key(key, client_id = client_id)
  # PERF11: the session's read-ahead already asked S3 (never inside a write
  # operation: .s3_previa_buscar() is NULL there, and S3 is asked).
  previa <- if (is.function(get0(".s3_previa_buscar", mode = "function"))) .s3_previa_buscar(full_key) else NULL
  if (!is.null(previa)) return(identical(previa$estado, "ok"))
  s3_objeto_existe(full_key, .s3_bucket())
}

# ── AWS1: writes with a condition (If-Match / If-None-Match) ─────────────────
# "Read again and write" (rule 15) is GET -> change -> PUT: never atomic. One R
# process runs one thing at a time, so it never collided with itself; two
# writers (a job, a second process, staging next to prod) could each read the
# same version and the second PUT would wipe the first's change. Now the read
# made to write (.s3_leer_para_escribir) takes the object's ETag with a HEAD
# BEFORE its GET -- after it, the ETag could be newer than the content read
# -- and .s3_write() sends If-Match with it (If-None-Match: * when the object
# did not exist). If someone wrote in between, S3 answers 412, nothing is
# written, and .s3_write() raises an "s3_conflicto": never the unconditional
# fallback, never the offline queue. modificar_tabla(), modificar_tabla_completa(),
# .s3_modificar() and the sync stamp read again and repeat cambio()
# (.s3_con_reintento()); other callers show the error, as any failed save.
#
# The ETag goes from the read to the write through this registry, keyed by the
# full key AND the context (Velocidad's condition): the modificar_*() call
# running (one id per call), else the Shiny session, else "proceso" (a job or
# script runs one thing at a time). So session B reading the same key after
# session A never hands A an ETag of something A did not see. One use, and
# only within .S3_ETAG_TTL seconds.
.s3_etag_escritura <- new.env(parent = emptyenv())
.s3_escritura_op   <- new.env(parent = emptyenv())   # $id while a modificar_*() call runs
.S3_ETAG_TTL <- 120
.s3_contexto_escritura <- function() {
  op <- .s3_escritura_op$id
  if (!is.null(op)) return(paste0("op:", op))
  tok <- tryCatch(shiny::getDefaultReactiveDomain()$token, error = function(e) NULL)
  if (is.character(tok) && length(tok) == 1L && nzchar(tok)) paste0("sesion:", tok) else "proceso"
}
.s3_etag_llave <- function(full_key) paste(full_key, .s3_contexto_escritura(), sep = "\x1f")
.s3_etag_anotar <- function(full_key, existe, etag = NA_character_)
  assign(.s3_etag_llave(full_key), list(existe = existe, etag = etag, en = Sys.time()), envir = .s3_etag_escritura)
# The headers for this write of full_key (and the entry is used up): If-Match,
# If-None-Match, or none (no read before it in this context, or too old).
.s3_etag_cabeceras <- function(full_key) {
  k <- .s3_etag_llave(full_key)
  e <- get0(k, envir = .s3_etag_escritura, inherits = FALSE)
  if (is.null(e)) return(list())
  rm(list = k, envir = .s3_etag_escritura)
  if (as.numeric(difftime(Sys.time(), e$en, units = "secs")) > .S3_ETAG_TTL) return(list())
  if (identical(e$existe, FALSE)) return(list(`If-None-Match` = "*"))
  if (isTRUE(e$existe) && is.character(e$etag) && !is.na(e$etag) && nzchar(e$etag)) return(list(`If-Match` = e$etag))
  list()
}
# HEAD with its ETag: estado TRUE (etag), FALSE (S3 said 404) or NA (403,
# network...: no condition, the write goes as before). A test that swapped
# aws.s3's reads for an in-memory S3 but not head_object gets NA without a
# request: the HEAD never reaches the network from a test.
.s3_cabeza_etag <- function(full_key, bucket) {
  ns <- asNamespace("aws.s3")
  propia <- function(f) identical(environment(get(f, envir = ns)), ns)
  if (!propia("s3readRDS") && propia("head_object")) return(list(estado = NA, etag = NA_character_))
  avisos <- character()
  r <- tryCatch(withCallingHandlers({
      out <- NULL
      utils::capture.output(out <- aws.s3::head_object(full_key, bucket = bucket), type = "output")
      out
    }, message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") }),
    error = function(e) NA)
  if (isTRUE(as.logical(r)[1])) {
    et <- attr(r, "etag")
    return(list(estado = TRUE, etag = if (is.null(et)) NA_character_ else gsub('"', "", as.character(et)[1], fixed = TRUE)))
  }
  if (identical(as.logical(r)[1], FALSE) && any(grepl("\\(404\\)|NoSuchKey|Not Found", avisos)))
    return(list(estado = FALSE, etag = NA_character_))
  list(estado = NA, etag = NA_character_)
}
# For writers outside .s3_write() (auth, pagos, app_audit): note the version
# of full_key before reading it, and the headers for writing it. With any
# AWS1 piece missing (a fixture by pieces) they do nothing: as before.
s3_condicion_anotar <- function(full_key) {
  if (!(all(vapply(c(".s3_cabeza_etag", ".s3_etag_anotar", ".s3_etag_llave", ".s3_contexto_escritura"),
                   exists, logical(1), mode = "function")) &&
        exists(".s3_etag_escritura", mode = "environment") && exists(".s3_escritura_op", mode = "environment")))
    return(invisible(NULL))
  cab <- tryCatch(.s3_cabeza_etag(full_key, .s3_bucket()), error = function(e) list(estado = NA, etag = NA_character_))
  if (!is.na(cab$estado)) .s3_etag_anotar(full_key, cab$estado, cab$etag)
  else suppressWarnings(rm(list = .s3_etag_llave(full_key), envir = .s3_etag_escritura))
  invisible(cab$estado)
}
s3_condicion_cabeceras <- function(full_key) {
  if (!(all(vapply(c(".s3_etag_cabeceras", ".s3_etag_llave", ".s3_contexto_escritura"), exists, logical(1), mode = "function")) &&
        exists(".s3_etag_escritura", mode = "environment") && exists(".s3_escritura_op", mode = "environment")))
    return(list())
  .s3_etag_cabeceras(full_key)
}
# TRUE for S3's 412 (Precondition Failed) as aws.s3/httr raise it.
# With If-Match sent, S3 answers 404 (not 412) when the object was deleted
# after the read (dev sonda 2026-12-08): someone changed it in between too.
s3_es_412 <- function(e, cabeceras = NULL)
  inherits(e, "http_412") || grepl("(HTTP 412)", conditionMessage(e), fixed = TRUE) ||
    (!is.null(cabeceras[["If-Match"]]) && (inherits(e, "http_404") || grepl("\\(HTTP 404\\)|NoSuchKey", conditionMessage(e))))

# Run f() and, on an s3_conflicto (someone wrote between the read and the
# write), run it again from its read, up to `intentos` times; then the
# conflict goes up. Each try is one "operation": its read and its write share
# one context in the ETag registry.
.s3_con_reintento <- function(f, intentos = 3L) {
  previo <- .s3_escritura_op$id
  on.exit(.s3_escritura_op$id <- previo, add = TRUE)
  ultimo <- NULL
  for (i in seq_len(intentos)) {
    .s3_escritura_op$id <- paste0(sample(c(letters, 0:9), 12, TRUE), collapse = "")
    r <- tryCatch(list(ok = TRUE, v = f()), s3_conflicto = function(e) list(ok = FALSE, e = e))
    if (isTRUE(r$ok)) return(r$v)
    ultimo <- r$e
    message(sprintf("[AWS1] someone wrote %s in between: read again and retry (%d/%d)", r$e$tabla %||% "?", i, intentos))
  }
  stop(ultimo)
}

# AWS1b: one write operation WITHOUT a retry. f() must do its strict read
# (.s3_leer_para_escribir), its change and its write inside: the read takes
# the ETag, the write sends If-Match, and someone else's write in between is
# an s3_conflicto for the caller -- f() never runs twice (a cambio() with side
# effects stays safe). A writer that reads at load time and writes minutes
# later must not use this to "protect" the write: a HEAD right before the PUT
# would match whatever is there now (a false protection). Such a writer
# re-reads and rebases inside, or writes as before AWS1 (and says so in the log).
s3_en_escritura <- function(f) {
  cerrar <- s3_op_abrir()
  on.exit(cerrar(), add = TRUE)
  f()
}
# The same operation for a writer whose read and write sit in a loop or a
# branch: `cerrar <- s3_op_abrir(); on.exit(cerrar(), add = TRUE)` ONCE, before
# the loop (each try's re-read notes the ETag again under the same id). Never
# once per try: on.exit evaluates `cerrar` at exit, so every restore would be
# the last try's and the operation would stay open after the function.
s3_op_abrir <- function() {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (is.null(op)) return(function() invisible(NULL))
  previo <- op$id
  op$id <- paste0(sample(c(letters, 0:9), 12, TRUE), collapse = "")
  function() { op$id <- previo; invisible(NULL) }
}

# AWS1b: «revisar sin HEAD, operar solo si cambia». leer() runs OUTSIDE any
# write operation (no HEAD, no ETag noted); list(falta = TRUE if cambio()
# would change what it read, fresco). Only for a writer that usually finds
# nothing to do (a seed): the write itself still goes in its operation, with
# its own re-read -- this read never protects anything.
s3_revisar_sin_head <- function(leer, cambio) {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op)) { previo <- op$id; op$id <- NULL; on.exit(op$id <- previo, add = TRUE) }
  fresco <- leer()
  list(falta = !identical(cambio(fresco), fresco), fresco = fresco)
}

.s3_leer_para_escribir <- function(key, client_id) {
  full_key <- .s3_key(key, client_id = client_id)
  for (env in list(.s3_preload_cache, .s3_missing_cache))
    suppressWarnings(rm(list = intersect(full_key, ls(env)), envir = env))
  # AWS1: the version this write starts from, BEFORE reading it. A fixture
  # that takes this function without AWS1's pieces reads as before.
  # AWS1b: only inside a write operation (.s3_con_reintento / s3_en_escritura).
  # This is also A2's strict reader for what a screen SHOWS: those reads (31
  # of a session's 111 at sign-in, ~7 s) never pay the HEAD.
  if (!is.null(get0(".s3_escritura_op", mode = "environment")$id) && all(vapply(c(".s3_cabeza_etag", ".s3_etag_anotar", ".s3_etag_cabeceras", ".s3_etag_llave", ".s3_contexto_escritura"), exists, logical(1), mode = "function")) && exists(".s3_etag_escritura", mode = "environment") && exists(".s3_escritura_op", mode = "environment")) {
    cab <- tryCatch(.s3_cabeza_etag(full_key, .s3_bucket()), error = function(e) list(estado = NA, etag = NA_character_))
    if (!is.na(cab$estado)) .s3_etag_anotar(full_key, cab$estado, cab$etag)
    else suppressWarnings(rm(list = .s3_etag_llave(full_key), envir = .s3_etag_escritura))   # never an older one
  } else if (!isTRUE(get0(".s3_escritura_op", mode = "environment")$sin_previa) &&
             is.function(get0(".s3_previa_buscar", mode = "function")) && exists(".s3_etag_escritura", mode = "environment") &&
             all(vapply(c(".s3_etag_anotar", ".s3_etag_llave"), exists, logical(1), mode = "function"))) {
    # PERF11: outside an operation, a strict read served by the session's
    # read-ahead notes the batch's version for this session's next write of
    # the key (AWS1's If-Match / If-None-Match): a change made since the
    # batch is a conflict, never overwritten. Read from S3 instead: no note
    # from the batch (an older one the batch left is dropped -- it would not
    # match what was read); a writer's OWN note (s3_condicion_anotar() just
    # before this read) is never touched, as in AWS1b.
    previa <- .s3_previa_buscar(full_key)
    et <- if (!is.null(previa) && identical(previa$estado, "ok")) as.character(previa$etag %||% NA_character_)[1] else NA_character_
    if (!is.null(previa) && identical(previa$estado, "falta")) {
      .s3_etag_anotar(full_key, FALSE); .s3_previa_nota_marcar(full_key)
    } else if (!is.null(previa) && !is.na(et) && nzchar(et)) {
      .s3_etag_anotar(full_key, TRUE, et); .s3_previa_nota_marcar(full_key)
    } else if (is.function(get0(".s3_previa_nota_quitar", mode = "function"))) .s3_previa_nota_quitar(full_key)
  }
  x <- .s3_read_with(key, client_id = client_id)
  if (!is.null(x)) return(x)
  # PERF11: the caches were cleared above, so a "missing" mark now was set by
  # THIS read -- S3's own 404 (T88-3, CM09) or the read-ahead's NoSuchKey: the
  # second HEAD below would only ask again.
  # (get0: a fixture that takes this function alone has no missing cache.)
  if (is.function(get0(".s3_missing_cache_hit", mode = "function")) && .s3_missing_cache_hit(full_key)) return(NULL)
  if (identical(.s3_existe(key, client_id), FALSE)) return(NULL)
  suppressWarnings(rm(list = intersect(full_key, ls(.s3_missing_cache)), envir = .s3_missing_cache))
  stop("[S3] could not read ", full_key, " before writing it; nothing was saved", call. = FALSE)
}

# A table to change and save: strict, normalised. NULL from S3 (no file yet)
# comes back as the empty schema; a failed read stop()s.
leer_tabla_para_escribir <- function(key, client_id, schema) {
  .normalize(.s3_leer_para_escribir(key, client_id), schema)
}

# Three-way merge by a unique id column. `nuevo` is what the session wants,
# `base` what it started from, `fresco` what S3 holds now:
#   - rows the session added or changed (not in base, or different from it):
#     its version wins;
#   - rows the session removed (in base, not in nuevo): stay removed;
#   - every other row: S3's current version (other sessions' work kept).
rebase_por_id <- function(nuevo, base, fresco, id_col) {
  # A time compares as its instant: as.character() of the same POSIXct reads
  # differently under a different tzone attribute.
  firma <- function(d) if (!nrow(d)) character() else
    do.call(paste, c(lapply(d, function(x)
      if (inherits(x, "POSIXt")) as.character(as.numeric(x)) else as.character(x)), sep = "\x1f"))
  ids_n <- as.character(nuevo[[id_col]]); ids_b <- as.character(base[[id_col]])
  base_firma <- stats::setNames(firma(base[, intersect(names(nuevo), names(base)), drop = FALSE]), ids_b)
  nuevo_comun <- nuevo[, intersect(names(nuevo), names(base)), drop = FALSE]
  cambiada <- !(ids_n %in% ids_b) | firma(nuevo_comun) != unname(base_firma[ids_n])
  cambiada[is.na(cambiada)] <- TRUE
  quitadas <- setdiff(ids_b, ids_n)
  mias     <- nuevo[cambiada, , drop = FALSE]
  ids_f    <- as.character(fresco[[id_col]])
  resto    <- fresco[!(ids_f %in% c(as.character(mias[[id_col]]), quitadas)), , drop = FALSE]
  # S3's row order is kept: a changed row stays where it was, new rows go last.
  out <- dplyr::bind_rows(resto, mias)
  pos <- match(as.character(out[[id_col]]), ids_f); pos[is.na(pos)] <- Inf
  out[order(pos, seq_len(nrow(out))), , drop = FALSE]
}

# ── hd-admin control-plane tables (CM13) ─────────────────────────────────────
# Client registry, client requests, hop requests and grants, invites, staff
# notifications and emergency locks live under hd-admin/ for every
# deployment. They used to be saved with aws.s3::s3saveRDS() over a lenient
# read (a failed read was an empty table), so approving a request with S3
# unreachable left the registry with that one client. Every change now goes
# through modificar_hd_admin(): strict read, cambio(fresco), .s3_write (net
# included). Unlike modificar_tabla, no column is dropped: these files carry
# columns added over time that their schema does not list.
.HD_ADMIN_CID <- "hd-admin"
.HD_ADMIN_SOLO_CRECEN <- c("client_registry.rds", "client_requests.rds", "hop_requests.rds",
                           "hop_grants.rds", "pending_invites.rds", "notifications.rds",
                           "username_index.rds", "email_queue.rds",
                           "mercado/inhabiles.rds",   # T116 F2: voided, never removed
                           "mercado/bce.rds", "mercado/tasas.rds")   # T116 F3: one row per date, only added

.hd_admin_completar <- function(df, schema_fn) {
  if (is.null(df) || !is.data.frame(df)) return(schema_fn())
  s <- schema_fn()
  # One NA per row, typed as the schema (rep() keeps POSIXct's class): a
  # single NA on a 0-row table threw "replacement has 1 row, data has 0".
  for (col in setdiff(names(s), names(df))) df[[col]] <- rep(s[[col]][NA_integer_], nrow(df))
  df
}

# `filas` appended to `df` the way the old saves did (rbind: base R
# coercion, so a <json> or POSIXct value lands as before), after lining up
# columns: S3's table may carry columns the new rows do not, and vice versa.
.hd_admin_agregar <- function(df, filas) {
  for (col in setdiff(names(df), names(filas))) filas[[col]] <- rep(NA, nrow(filas))
  for (col in setdiff(names(filas), names(df))) df[[col]] <- rep(NA, nrow(df))
  rbind(df, filas[, names(df), drop = FALSE])
}

# Strict read (a failed read stop()s), for a check made right before a change.
leer_hd_admin <- function(key, schema_fn)
  .hd_admin_completar(.s3_leer_para_escribir(key, .HD_ADMIN_CID), schema_fn)

# Returns the table written (or S3's, unchanged, when cambio changed nothing).
# A failed read or write stop()s: callers say so and change nothing else.
# evento (T72-C): passed on to modificar_tabla_completa(); without it the call
# is exactly the one before.
modificar_hd_admin <- function(key, schema_fn, cambio, evento = NULL, revisar = FALSE) {
  leer <- function() leer_hd_admin(key, schema_fn)   # what modificar_tabla_completa() reads
  # AWS1b: «revisar sin HEAD, operar solo si cambia» (start-up seeds): a plain
  # strict read first; nothing to change, nothing else (0 HEAD). Else the
  # operation as always: HEAD, re-read, cambio() again, write.
  if (isTRUE(revisar)) {
    previa <- get0("s3_revisar_sin_head", mode = "function", ifnotfound = function(leer, cambio) list(falta = TRUE))(leer, cambio)
    if (!isTRUE(previa$falta)) return(invisible(previa$fresco))
  }
  if (is.null(evento)) modificar_tabla_completa(key, .HD_ADMIN_CID, schema_fn, cambio)
  else modificar_tabla_completa(key, .HD_ADMIN_CID, schema_fn, cambio, evento = evento)
}

# modificar_tabla() for any client's table that may carry columns its schema
# does not list (ctas_*, CM12): strict read, cambio(fresco), .s3_write; the
# schema only adds missing columns, none is dropped. permitir_reduccion is
# for a change that removes rows on purpose (listed in the net's guardian).
modificar_tabla_completa <- function(key, client_id, schema_fn, cambio, permitir_reduccion = FALSE, evento = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("modificar_tabla_completa: sin client_id", call. = FALSE)
  # T72-B: what changed, by id, for the log (vectorized). Defined HERE, inside
  # the function, on purpose: tests and fixtures take this function alone
  # (cargar() by pieces, the T69b lesson). Up to 50 rows and 300 characters a
  # value in the detail; the counts are always whole. A column whose name
  # looks like a secret is only "(cambió)", never copied; usuarios,
  # username_index, pending_invites and erp_connections give counts only.
  .t72_diferencia <- function(key, antes, despues) {
    if (grepl("usuarios\\.rds$|username_index|pending_invites|erp_connections|calendar_notes|asesor/contexto|asesor/conversaciones", key)) return(NULL)   # calendar_notes: T72-G, a personal note is its author's; asesor/contexto keeps its own history (no note text in hd-admin); asesor/conversaciones: no conversation text in any log
    if (!is.data.frame(antes) || !is.data.frame(despues) || !"id" %in% names(antes) || !"id" %in% names(despues))
      return(NULL)
    secreta <- function(cl) grepl("password|passw|contrase|credencial|llave|private|hash|pwd|token|secret|api_key|clave", cl, ignore.case = TRUE) ||
      # Multifirma: a proposal's `cambio` is exactly what gets applied (a whole
      # account, an invitation): its log entry carries the summary, not that.
      (grepl("multifirma_propuestas", key, fixed = TRUE) && identical(cl, "cambio"))
    # An account number or a CLABE: only its last 4 digits, as everywhere else.
    bancaria <- function(cl) grepl("clabe|^cuenta$|numero_cuenta", cl, ignore.case = TRUE)
    corta <- function(v, cl) {
      if (secreta(cl)) return("(cambi\u00f3)")
      if (bancaria(cl) && is.character(v) && length(v) == 1L && !is.na(v) && nchar(gsub("\\s", "", v)) > 4L) {
        v <- gsub("\\s", "", v); return(paste0("\u2022\u2022\u2022\u2022", substr(v, nchar(v) - 3L, nchar(v))))
      }
      if (is.null(v) || !length(v)) return(NULL)
      if (is.list(v)) v <- v[[1]]
      if (inherits(v, "POSIXct")) return(format(v, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
      if (inherits(v, "Date")) return(format(v))
      if (is.character(v) && length(v) == 1L && !is.na(v) && nchar(v) > 300L) return(paste0(substr(v, 1L, 300L), "\u2026"))
      v
    }
    ids_a <- as.character(antes$id); ids_d <- as.character(despues$id)
    nuevas   <- which(!ids_d %in% ids_a)
    quitadas <- ids_a[!ids_a %in% ids_d]
    id_c <- which(ids_d %in% ids_a); ia <- match(ids_d[id_c], ids_a)
    cols <- setdiff(intersect(names(despues), names(antes)), "id")
    cambia <- matrix(FALSE, length(id_c), length(cols), dimnames = list(NULL, cols))
    for (cl in cols) {
      a <- antes[[cl]][ia]; b <- despues[[cl]][id_c]
      cambia[, cl] <- if (is.list(a) || is.list(b)) !vapply(seq_along(a), function(i) identical(a[[i]], b[[i]]), logical(1)) else {
        na_a <- is.na(a); na_b <- is.na(b)
        # In their own type when both share it (fast); as text otherwise.
        if (!identical(class(a), class(b)) || is.factor(a)) { a <- as.character(a); b <- as.character(b) }
        (na_a != na_b) | (!na_a & !na_b & a != b)
      }
    }
    filas_c <- which(rowSums(cambia) > 0L)
    cambiadas <- list()
    for (r in utils::head(filas_c, 50L)) {
      d <- list()
      for (cl in cols[cambia[r, ]])
        d[[cl]] <- list(antes = corta(antes[[cl]][ia[r]], cl), despues = corta(despues[[cl]][id_c[r]], cl))
      cambiadas[[ids_d[id_c[r]]]] <- d
    }
    fila <- function(i) { x <- as.list(despues[i, , drop = FALSE]); stats::setNames(lapply(names(x), function(cl) corta(x[[cl]], cl)), names(x)) }
    list(n = c(nuevas = length(nuevas), cambiadas = length(filas_c), quitadas = length(quitadas)),
         nuevas = lapply(utils::head(nuevas, 50L), fila), cambiadas = cambiadas,
         quitadas = utils::head(quitadas, 50L))
  }
  # AWS1: read, change and write again if someone wrote in between (412).
  reintentar <- get0(".s3_con_reintento", mode = "function", ifnotfound = function(f, ...) f())
  reintentar(function() {
  fresco <- .hd_admin_completar(.s3_leer_para_escribir(key, client_id), schema_fn)
  nuevo  <- cambio(fresco)
  if (identical(nuevo, fresco)) return(invisible(fresco))
  # T72-B: with an event, what changed goes with it -- one log entry, written
  # by .s3_write() only after the upload worked (a refused write logs none).
  # Without one, the call is exactly the one before T72-B (a test's own
  # .s3_write() stand-in, with no `evento`, keeps working).
  if (is.null(evento)) {
    if (isTRUE(permitir_reduccion)) .s3_write(nuevo, key, client_id = client_id, permitir_reduccion = TRUE)
    else .s3_write(nuevo, key, client_id = client_id)
  } else {
    evento$.diferencia <- tryCatch(.t72_diferencia(key, fresco, nuevo), error = function(e) NULL)
    if (isTRUE(permitir_reduccion)) .s3_write(nuevo, key, client_id = client_id, permitir_reduccion = TRUE, evento = evento)
    else .s3_write(nuevo, key, client_id = client_id, evento = evento)
  }
  invisible(nuevo)
  })
}

# Change a table starting from what S3 holds right now, never from a
# session's copy: strict read, cambio(fresco), write. The generic form of
# modificar_bancos_confirmados(). Returns the table written.
modificar_tabla <- function(key, client_id, schema, cambio, permitir_reduccion = FALSE, evento = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("modificar_tabla: sin client_id", call. = FALSE)
  # T72-B: what changed, by id, for the log (vectorized). Defined HERE, inside
  # the function, on purpose: tests and fixtures take this function alone
  # (cargar() by pieces, the T69b lesson). Up to 50 rows and 300 characters a
  # value in the detail; the counts are always whole. A column whose name
  # looks like a secret is only "(cambió)", never copied; usuarios,
  # username_index, pending_invites and erp_connections give counts only.
  .t72_diferencia <- function(key, antes, despues) {
    if (grepl("usuarios\\.rds$|username_index|pending_invites|erp_connections|calendar_notes|asesor/contexto|asesor/conversaciones", key)) return(NULL)   # calendar_notes: T72-G, a personal note is its author's; asesor/contexto keeps its own history (no note text in hd-admin); asesor/conversaciones: no conversation text in any log
    if (!is.data.frame(antes) || !is.data.frame(despues) || !"id" %in% names(antes) || !"id" %in% names(despues))
      return(NULL)
    secreta <- function(cl) grepl("password|passw|contrase|credencial|llave|private|hash|pwd|token|secret|api_key|clave", cl, ignore.case = TRUE) ||
      # Multifirma: a proposal's `cambio` is exactly what gets applied (a whole
      # account, an invitation): its log entry carries the summary, not that.
      (grepl("multifirma_propuestas", key, fixed = TRUE) && identical(cl, "cambio"))
    # An account number or a CLABE: only its last 4 digits, as everywhere else.
    bancaria <- function(cl) grepl("clabe|^cuenta$|numero_cuenta", cl, ignore.case = TRUE)
    corta <- function(v, cl) {
      if (secreta(cl)) return("(cambi\u00f3)")
      if (bancaria(cl) && is.character(v) && length(v) == 1L && !is.na(v) && nchar(gsub("\\s", "", v)) > 4L) {
        v <- gsub("\\s", "", v); return(paste0("\u2022\u2022\u2022\u2022", substr(v, nchar(v) - 3L, nchar(v))))
      }
      if (is.null(v) || !length(v)) return(NULL)
      if (is.list(v)) v <- v[[1]]
      if (inherits(v, "POSIXct")) return(format(v, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
      if (inherits(v, "Date")) return(format(v))
      if (is.character(v) && length(v) == 1L && !is.na(v) && nchar(v) > 300L) return(paste0(substr(v, 1L, 300L), "\u2026"))
      v
    }
    ids_a <- as.character(antes$id); ids_d <- as.character(despues$id)
    nuevas   <- which(!ids_d %in% ids_a)
    quitadas <- ids_a[!ids_a %in% ids_d]
    id_c <- which(ids_d %in% ids_a); ia <- match(ids_d[id_c], ids_a)
    cols <- setdiff(intersect(names(despues), names(antes)), "id")
    cambia <- matrix(FALSE, length(id_c), length(cols), dimnames = list(NULL, cols))
    for (cl in cols) {
      a <- antes[[cl]][ia]; b <- despues[[cl]][id_c]
      cambia[, cl] <- if (is.list(a) || is.list(b)) !vapply(seq_along(a), function(i) identical(a[[i]], b[[i]]), logical(1)) else {
        na_a <- is.na(a); na_b <- is.na(b)
        # In their own type when both share it (fast); as text otherwise.
        if (!identical(class(a), class(b)) || is.factor(a)) { a <- as.character(a); b <- as.character(b) }
        (na_a != na_b) | (!na_a & !na_b & a != b)
      }
    }
    filas_c <- which(rowSums(cambia) > 0L)
    cambiadas <- list()
    for (r in utils::head(filas_c, 50L)) {
      d <- list()
      for (cl in cols[cambia[r, ]])
        d[[cl]] <- list(antes = corta(antes[[cl]][ia[r]], cl), despues = corta(despues[[cl]][id_c[r]], cl))
      cambiadas[[ids_d[id_c[r]]]] <- d
    }
    fila <- function(i) { x <- as.list(despues[i, , drop = FALSE]); stats::setNames(lapply(names(x), function(cl) corta(x[[cl]], cl)), names(x)) }
    list(n = c(nuevas = length(nuevas), cambiadas = length(filas_c), quitadas = length(quitadas)),
         nuevas = lapply(utils::head(nuevas, 50L), fila), cambiadas = cambiadas,
         quitadas = utils::head(quitadas, 50L))
  }
  # AWS1: read, change and write again if someone wrote in between (412).
  reintentar <- get0(".s3_con_reintento", mode = "function", ifnotfound = function(f, ...) f())
  reintentar(function() {
  fresco <- leer_tabla_para_escribir(key, client_id, schema)
  nuevo  <- .normalize(cambio(fresco), schema)
  if (isTRUE(all.equal(nuevo, fresco, check.attributes = FALSE))) return(invisible(fresco))
  # T72-B: with an event, what changed goes with it -- one log entry, written
  # by .s3_write() only after the upload worked (a refused write logs none).
  # Without one, the call is exactly the one before T72-B (a test's own
  # .s3_write() stand-in, with no `evento`, keeps working).
  if (is.null(evento)) {
    if (isTRUE(permitir_reduccion)) .s3_write(nuevo, key, client_id = client_id, permitir_reduccion = TRUE)
    else .s3_write(nuevo, key, client_id = client_id)
  } else {
    evento$.diferencia <- tryCatch(.t72_diferencia(key, fresco, nuevo), error = function(e) NULL)
    if (isTRUE(permitir_reduccion)) .s3_write(nuevo, key, client_id = client_id, permitir_reduccion = TRUE, evento = evento)
    else .s3_write(nuevo, key, client_id = client_id, evento = evento)
  }
  invisible(nuevo)
  })
}

# T72-B: the event of a write made with no person behind it (the emails job,
# Banxico's rates, the forecasts, the offline queue's replay): the user is
# "sistema:<origen>", the module the origen.
evento_sistema <- function(origen, accion, descripcion = NULL)
  list(usuario = paste0("sistema:", origen), modulo = origen, accion = accion, descripcion = descripcion)

# T72-E: the event of the SECOND write of one user action (Eliminar writes the
# movements, then the papelera): it leaves a staff-only "<accion>/parte" entry
# with the table and its counts, hidden from clients like sin_evento (T72-D),
# and never alarms; the client sees the action's one row, its first write's.
# tests/test_t72e_bancos.R checks every evento_parte_de("X") sits in the same
# function as an event with accion = "X".
evento_parte_de <- function(accion, modulo = NULL, usuario = NULL, home = NULL)
  list(.parte_de = accion, modulo = modulo, usuario = usuario, home = home)

# T72-B commit 2: the write sites that still save WITHOUT evento=, frozen:
# "archivo::funcion" = calls to modificar_tabla / modificar_tabla_completa /
# .s3_write / .s3_write_with without `evento =` (app.R and R/). It can only go
# down (tests/test_t72b_deuda_evento.R): new code is born with an event, and a
# module that passes its evento= lowers its count in the same commit. The
# alarm in .s3_write reads it: a write without an event whose call stack has
# none of these functions is outside the known debt (a dynamic path).
# T72-C: wrappers that pass `evento` on (modificar_hd_admin, the forecasting
# save_*/modificar_*) are writers: their callers without evento= are listed
# instead of them (tests/test_t72b_deuda_evento.R, envoltorios()).
T72_DEUDA_EVENTO <- c(
  "app.R::server" = 5L,
  "R/auth_reset.R::.reset_modificar" = 1L,
  "R/avisos.R::.s3_modificar" = 1L,
  # Debt ON PURPOSE (decided 2026-12-01, T95d): only the avisos job calls it,
  # and the job has no log_action() (AVISOS_JOB_ARCHIVOS does not load
  # R/app_audit.R) and its AWS role cannot write <cliente>/app_audit* -- an
  # evento= here would never reach Actividad and would only make this list
  # say "covered". The archive's real trace: every aviso, whole, in
  # avisos/historial/<año>.rds, and archivados=N in the job's public log.
  "R/avisos_archivo.R::avisos_archivar" = 2L,
  "R/avisos_datos.R::correo_historial_guardar" = 1L,
  "R/avisos_datos.R::correo_partidas_guardar" = 1L,
  "R/avisos_datos.R::correo_semana_guardar" = 1L,
  "R/avisos_umbrales.R::umbral_serie_guardar" = 1L,
  "R/bancos_module.R::.bnc_deshacer_abono" = 1L,
  "R/bancos_module.R::.bnc_deshacer_confirmacion" = 2L,
  "R/email_service.R::modificar_email_queue" = 1L,
  "R/empresas_module.R::.save_and_broadcast" = 1L,
  "R/empresas_module.R::confirmar_renombre_empresa" = 1L,
  "R/empresas_module.R::reservar_renombre_empresa" = 1L,
  "R/forecasting_module.R::.guardar_subs" = 1L,
  "R/forecasting_persistence.R::append_forecasting_fetch_log" = 1L,
  "R/forecasting_persistence.R::save_forecasting_indicators" = 1L,
  "R/forecasting_persistence.R::save_forecasting_manual_curves" = 1L,
  "R/forecasting_persistence.R::save_forecasting_series_observations" = 1L,
  "R/fx_banxico.R::.fx_divisas_bajar" = 1L,
  "R/fx_tipos.R::fx_escrito_guardar" = 1L,
  "R/interco_module.R::.ic_send_rows" = 1L,
  "R/ledger_module.R::.borrar_no_sap" = 2L,
  "R/ledger_module.R::.dia_agregar" = 1L,
  "R/ledger_module.R::.dia_eliminar" = 1L,
  "R/ledger_module.R::.dia_quitar" = 1L,
  "R/ledger_module.R::.sync_staged" = 1L,
  "R/pagar_hoy_module.R::pagarHoyServer" = 4L,
  "R/pasivos_module.R::.pasivos_perform_conversion" = 2L,
  "R/pasivos_module.R::pasivos_admin_purge_closed" = 1L,
  "R/pasivos_module.R::setup_pasivos_module" = 8L,
  "R/pasivos_persistence.R::save_pasivos_audit" = 1L,
  "R/pasivos_persistence.R::save_pasivos_card_expenses" = 1L,
  "R/pasivos_persistence.R::save_pasivos_estimates" = 1L,
  "R/pasivos_persistence.R::save_pasivos_liabilities" = 1L,
  "R/pasivos_persistence.R::save_pasivos_modifiers" = 1L,
  "R/pasivos_persistence.R::save_pasivos_provisions" = 3L,
  "R/pasivos_wizard_module.R::.pasivos_fin_a_papelera" = 1L,
  "R/persistence.R::.proveedores_guardar" = 2L,
  "R/persistence.R::load_empresas" = 1L,
  "R/persistence.R::load_grupos" = 1L,
  "R/persistence.R::modificar_contacts" = 1L,
  "R/persistence.R::modificar_emergency_lock" = 1L,
  "R/persistence.R::modificar_hd_notifications" = 1L,
  "R/persistence.R::modificar_hop_grants" = 1L,
  "R/persistence.R::modificar_hop_requests" = 1L,
  "R/persistence.R::modificar_parte_alias_map" = 1L,
  "R/persistence.R::modificar_partner_policies" = 1L,
  "R/persistence.R::modificar_policy_catalog" = 1L,
  "R/persistence.R::modificar_policy_moves" = 1L,
  "R/persistence.R::purgar_invitaciones_vencidas" = 1L,
  # 2026-12-21: modificar_pending_invites took evento= (Dev por cliente), so its one
  # write without an event moved out to its callers that pass none yet.
  "R/persistence.R::accept_invite" = 1L,
  "R/persistence.R::resolve_invite" = 1L,
  "R/tiers_module.R::tiersServer" = 2L,
  "R/usuarios_cuentas.R::.devolver_invitacion" = 1L,
  "R/usuarios_cuentas.R::.tomar_invitacion" = 1L,
  "R/persistence.R::register_username" = 1L,
  "R/persistence.R::rename_empresa_initials" = 7L,
  "R/persistence.R::save_agenda_sync_config" = 1L,
  "R/persistence.R::save_conciliacion" = 1L,
  "R/persistence.R::save_empresas" = 1L,
  "R/persistence.R::save_erp_connections" = 1L,
  "R/persistence.R::save_grupos" = 1L,
  "R/persistence.R::save_holiday_overrides" = 1L,
  "R/persistence.R::save_interco" = 1L,
  "R/persistence.R::save_interco_v2" = 1L,
  "R/persistence.R::save_moves" = 1L,
  "R/persistence.R::save_pagar_hoy_sync" = 1L,
  "R/persistence.R::save_pagar_hoy_user" = 1L,
  "R/persistence.R::save_policy_moves" = 1L,
  "R/persistence.R::save_saldos_apertura_user" = 1L,
  "R/persistence.R::save_sap_overrides" = 2L,
  "R/persistence.R::save_sap_snapshot" = 3L,
  "R/persistence.R::save_tags" = 2L,
  "R/persistence.R::unregister_username" = 1L,
  "R/requisiciones_persistence.R::.req_modificar" = 1L,
  "R/search_module.R::handle_invoice_action" = 3L,
  "R/settings/settings_companies.R::.auto_aplicar_politicas" = 1L,
  "R/settings/settings_helpers.R::modificar_ctas_bancos" = 1L,
  "R/settings/settings_helpers.R::modificar_ctas_cuentas" = 1L,
  "R/staging_browse_module.R::setup_abono_browse" = 1L,
  "R/sync_bus.R::bump_sync_version" = 1L,
  "R/tiers_module.R::.tiers_guardar_inline" = 1L,   # its observer's inline write, named so the stack finds it (integrador, 2026-11-21)
  "R/treasury_map_module.R::treasuryMapServer" = 1L,
  "R/usuarios_cuentas.R::reservar_usuario" = 1L
)

# Validates AWS credentials are present at startup. aws.s3 reads AWS_* vars
# automatically — this function just warns early if they are missing.
# Future per-client IAM migration: accept optional client_id and load a
# client-scoped credential set here before calling Sys.setenv().
s3_init <- function() {
  missing <- c(
    if (!nzchar(Sys.getenv("AWS_ACCESS_KEY_ID")))     "AWS_ACCESS_KEY_ID",
    if (!nzchar(Sys.getenv("AWS_SECRET_ACCESS_KEY"))) "AWS_SECRET_ACCESS_KEY",
    if (!nzchar(Sys.getenv("AWS_DEFAULT_REGION")))    "AWS_DEFAULT_REGION"
  )
  if (length(missing))
    warning("Missing AWS credentials: ", paste(missing, collapse = ", "),
            "\nS3 persistence will not work.", call. = FALSE)
  invisible(TRUE)
}

# Cache of known-missing S3 keys — avoids repeated round-trips within a session.
# Values are the timestamp (proc.time() elapsed seconds) the miss was recorded,
# not TRUE — a bare flag never expires, so a key created by another process
# (an emergency-recovery script, a future second replica) would stay
# "missing" here forever even after it exists in S3. A bounded TTL, same
# pattern as auth_get_credentials()'s cache, bounds that staleness instead.
.s3_missing_cache     <- new.env(parent = emptyenv())
.S3_MISSING_CACHE_TTL <- 60   # seconds

.s3_missing_cache_hit <- function(full_key) {
  ts <- .s3_missing_cache[[full_key]]
  if (is.null(ts)) return(FALSE)
  if (proc.time()[["elapsed"]] - ts > .S3_MISSING_CACHE_TTL) {
    rm(list = full_key, envir = .s3_missing_cache)
    return(FALSE)
  }
  TRUE
}

.s3_missing_cache_set <- function(full_key) {
  .s3_missing_cache[[full_key]] <- proc.time()[["elapsed"]]
}

# ── Emergency lock (hd-admin/emergency_lock.rds) ─────────────────────────────
#
# These functions bypass .s3_key() intentionally — the lock file lives in the
# hd-admin/ prefix regardless of the current CLIENT_ID deployment.
#
# Schema: data.frame(username, locked_at [POSIXct], locked_by, reason)
#
# Future IAM note: with per-client IAM keys, a cross-client read role would be
# needed here (same note as username_index.rds functions in Stage 2).
.emergency_lock_cache <- new.env(parent = emptyenv())

# The lock list as a data.frame (0 rows: nobody is locked, also when the file
# does not exist). It used to return NULL both for "no file" and for a failed
# read, and callers let a locked account in (CM14). Now, if S3 cannot be read,
# it returns the last list read well in this process, with attr "vieja" =
# TRUE (a failure never replaces it); with none, it stop()s and the login is
# denied. Decided by Luis, 2026-11-04.
read_emergency_lock <- function() {
  now <- proc.time()[["elapsed"]]
  if (!is.null(.emergency_lock_cache$data) &&
      !is.null(.emergency_lock_cache$ts)   &&
      (now - .emergency_lock_cache$ts) < 60) {
    return(.emergency_lock_cache$data)
  }
  raw <- tryCatch(suppressMessages(.s3_leer_para_escribir("emergency_lock.rds", .HD_ADMIN_CID)),
                  error = function(e) e)
  if (inherits(raw, "error")) {
    message("[LOCK] could not read the lock list: ", conditionMessage(raw))
    if (is.null(.emergency_lock_cache$data))
      stop("[LOCK] lock list unreadable and none read before in this process", call. = FALSE)
    return(structure(.emergency_lock_cache$data, vieja = TRUE))
  }
  df <- .hd_admin_completar(raw, .schema_emergency_lock)
  .emergency_lock_cache$data <- df
  .emergency_lock_cache$ts   <- now
  df
}

# cambio(locks) -> locks, on S3's current list (CM13). Unlocking removes a
# row, so this key is outside the write net (.S3_SIN_RED); the strict read
# keeps a failed read from saving a list without the other locks.
modificar_emergency_lock <- function(cambio) {
  df <- modificar_hd_admin("emergency_lock.rds", .schema_emergency_lock, cambio)
  .emergency_lock_cache$data <- df
  .emergency_lock_cache$ts   <- proc.time()[["elapsed"]]
  invisible(df)
}

.schema_emergency_lock <- function() {
  data.frame(
    username  = character(),
    locked_at = as.POSIXct(character()),
    locked_by = character(),
    reason    = character(),
    stringsAsFactors = FALSE
  )
}

# ── Global Username Registry ────────────────────────────────────────────────────
# Lives at hd-admin/username_index.rds — bypasses .s3_key() intentionally so
# every client deployment can check global uniqueness against the same index.
#
# Future IAM hardening: this function needs read access to the hd-admin/ prefix
# regardless of the current CLIENT_ID. With per-client IAM keys, this would
# require a dedicated cross-client IAM role.

.schema_username_index <- function() {
  data.frame(
    username     = character(),
    home_folder  = character(),
    account_code = character(),
    created_at   = character(),
    active       = logical(),
    # T179: the account's e-mail fingerprint (indice_huella_correo()), so a
    # password reset reads only the folders that hold that e-mail. NA means
    # "unknown": the reset reads that folder. "" means no e-mail.
    correo_huella = character(),
    stringsAsFactors = FALSE
  )
}

# Strict (CM18): a failed read stop()s. It used to come back empty, so
# check_username_available() said every name was free and register/unregister
# saved an index holding only their own row (s3saveRDS, outside the net).
.read_username_index <- function() leer_hd_admin("username_index.rds", .schema_username_index)

# Returns TRUE when the username is free to claim (absent or previously deleted),
# NA when the index could not be read: not verified, the caller refuses.
# IAM note: this reads hd-admin/username_index.rds regardless of CLIENT_ID.
# With per-client IAM keys this requires a dedicated cross-client read role —
# see scripts/iam_policy_client.json "HdAdminSharedReadOnly" for the current
# read-only workaround that grants the client key access to specific hd-admin files.
check_username_available <- function(username) {
  username <- tolower(trimws(username))
  idx <- tryCatch(.read_username_index(), error = function(e) {
    message("[UINDEX] could not read the index: ", conditionMessage(e)); NULL })
  if (is.null(idx)) return(NA)
  if (!nrow(idx)) return(TRUE)
  active_matches <- idx[tolower(idx$username) == username & idx$active %in% TRUE, ]
  nrow(active_matches) == 0
}

#' Claim a username in the global index. Reactivates a soft-deleted entry if one exists.
#' On S3's current index (CM18); a failed read or write stop()s.
register_username <- function(username, home_folder, account_code) {
  username <- tolower(trimws(username))
  modificar_hd_admin("username_index.rds", .schema_username_index, function(idx) {
    existing <- which(tolower(idx$username) == username)
    if (length(existing)) {
      idx$active[existing]       <- TRUE
      idx$home_folder[existing]  <- home_folder
      idx$account_code[existing] <- account_code
      idx$correo_huella[existing] <- NA_character_   # T179: not the old account's e-mail
      idx
    } else {
      .hd_admin_agregar(idx, data.frame(
        username     = username,
        home_folder  = home_folder,
        account_code = account_code,
        created_at   = as.character(Sys.time()),
        active       = TRUE,
        stringsAsFactors = FALSE
      ))
    }
  })
  invisible(TRUE)
}

#' Soft-deactivate a username. Never hard-deletes — preserves the audit trail.
#' On S3's current index (CM18); FALSE when the name is not in it.
#' T166b: `username` may hold several names (one write for all), and
#' home_folder, when given, frees only the rows of that folder: a deleted
#' account of client A never frees a row held by another folder.
unregister_username <- function(username, home_folder = NULL) {
  username <- tolower(trimws(username))
  casa <- if (is.null(home_folder)) NULL else tolower(trimws(home_folder))
  estaba <- FALSE
  modificar_hd_admin("username_index.rds", .schema_username_index, function(idx) {
    matches <- tolower(idx$username) %in% username
    if (!is.null(casa)) matches <- matches & tolower(trimws(as.character(idx$home_folder))) %in% casa
    estaba <<- any(matches)
    idx$active[matches] <- FALSE
    idx
  })
  invisible(estaba)
}

# T179: an account's e-mail fingerprint for the index: correo_huella()
# (R/auth_reset.R) of the e-mail as the reset compares it (lower case,
# trimmed). "" without an e-mail: it never matches a request. NA when it
# cannot be computed (no HOPDESK_SECRETS_KEY, or correo_huella() not loaded):
# "unknown", so the reset reads that folder -- slower, never wrong.
indice_huella_correo <- function(email) {
  h <- get0("correo_huella", mode = "function", ifnotfound = NULL)
  vapply(tolower(trimws(as.character(email))), function(e) {
    if (is.na(e) || !nzchar(e)) return("")
    if (is.null(h)) return(NA_character_)
    tryCatch(h(e), error = function(err) NA_character_)
  }, character(1), USE.NAMES = FALSE)
}

# T179: writes the e-mail fingerprint `huella` on the row of username[k] in
# home_folder[k] (vectors of one length; one write for all, none when nothing
# changes). solo_na = TRUE (the reset's fill) only writes rows still NA, so it
# never overwrites one a save wrote. On S3's current index; a failed read or
# write stop()s. A modificar_* writer: its callers log. evento (T72): a save
# passes evento_parte_de() of its own action (the index is its second write;
# NULL when the save has none); the reset's fill passes its own event.
modificar_indice_huellas <- function(username, home_folder, huella, solo_na = FALSE, evento) {
  u    <- tolower(trimws(as.character(username)))
  casa <- tolower(trimws(as.character(home_folder)))
  modificar_hd_admin("username_index.rds", .schema_username_index, evento = evento, cambio = function(idx) {
    iu <- tolower(trimws(as.character(idx$username)))
    ic <- tolower(trimws(as.character(idx$home_folder)))
    for (k in seq_along(u)) {
      fila <- iu %in% u[k] & ic %in% casa[k]
      if (isTRUE(solo_na)) fila <- fila & is.na(idx$correo_huella)
      idx$correo_huella[fila] <- huella[k]
    }
    idx
  })
  invisible(TRUE)
}

# Pre-load cache — populated at startup (global.R) and by Phase-2 per-session.
# Two key formats coexist:
#  - Bare suffix  ("invoice_moves.rds")           ← global.R startup; .s3_read()
#  - Full prefix  ("networks/invoice_moves.rds")  ← Phase-2 batch; .s3_read_with()
# Full-prefix keys isolate clients so sessions never see each other's cached data.
.s3_preload_cache <- new.env(parent = emptyenv())

.s3_read <- function(key) {
  # Pre-load hit — no S3 round-trip needed on first read of every key.
  if (exists(key, envir = .s3_preload_cache, inherits = FALSE))
    return(.s3_preload_cache[[key]])

  full_key <- .s3_key(key)
  bucket   <- .s3_bucket()

  if (.s3_missing_cache_hit(full_key)) return(NULL)

  # See .s3_read_raw_with_retry()'s own header comment (above, in
  # .s3_read_with()) for why this retries before marking the key missing.
  result <- .s3_read_raw_with_retry(full_key, bucket)
  if (!isTRUE(result$ok)) {
    if (isTRUE(result$no_existe)) .s3_missing_cache_set(full_key)   # T88-3: S3 already said 404
    else if (!isTRUE(.s3_missing_si_no_existe(full_key, bucket)) &&
             is.function(get0("s3_fallo_anotar", mode = "function")))   # absent in a fixture by pieces
      s3_fallo_anotar(full_key)   # PERF16 (5/5): not "does not exist" -- a read that failed
    return(NULL)
  }
  .s3_filas_registrar(full_key, result$value)
  result$value
}

# ── T72: the write layer's log entry (Step 4 of .s3_write) ──────────────────
# One app_audit entry per write (log_action() only queues in memory; the
# queue never writes through .s3_write(), so no recursion). With an event:
# who, what, and the table's rows before/after (and, from modificar_tabla,
# what changed). Without one: a "sin_evento" entry with its origin -- the
# nearest app functions in sys.calls(), by NAME only (never the arguments).
# Not logged: the log itself, sync_versions, backups, and preferencias.rds
# (its writer logs what matters, ultima_visita never: PREFS_SIN_LOG).
# Never makes a save fail; with no log_action() (the emails job) it is skipped.
# key: the table's key (usuarios.rds); full_key: <client>/<key>; n_antes:
# its rows before, NA if unknown. T72-G: a top-level function so that
# auth_save_usuarios() -- its own s3saveRDS, outside .s3_write() -- logs the
# same entry; fixtures that load .s3_write() by pieces load it too.
.t72_entrada <- function(key, full_key, obj, n_antes, evento) {
  if (grepl("(^|/)(app_audit|sync_versions)|_backup_|preferencias\\.rds$", key)) return(invisible(FALSE))
  if (isTRUE(getOption("hopdesk.t72_registrando", FALSE))) return(invisible(FALSE))
  if (!exists("log_action", mode = "function")) return(invisible(FALSE))
  viejo <- options(hopdesk.t72_registrando = TRUE); on.exit(options(viejo), add = TRUE)
  cid <- sub("^([^/]+)/.*$", "\\1", full_key)
  n_desp <- if (is.data.frame(obj)) nrow(obj) else NA_integer_
  filas <- sprintf("%s -> %s", if (is.na(n_antes)) "?" else n_antes, if (is.na(n_desp)) "?" else n_desp)
  meta <- list(tabla = key, filas_antes = n_antes, filas_despues = n_desp)
  # T72-E: the second write of one action (evento_parte_de()): a staff-only
  # trace, "<accion>/parte", with the table and the counts. The action's
  # one row for the client is its first write's event. Never alarms.
  if (!is.null(evento$.parte_de)) {
    if (!is.null(evento$.diferencia)) meta$diferencia <- evento$.diferencia
    log_action(user = evento$usuario %||% "sistema", module = evento$modulo %||% "registro",
               action = paste0(evento$.parte_de, "/parte"), description = "",
               target_id = key, metadata = meta, client_id = cid, viewer_home_client_id = evento$home %||% cid)
    return(invisible(TRUE))
  }
  if (is.null(evento)) {
    nombre <- function(cl) { f <- cl[[1]]
      if (is.name(f)) as.character(f)
      else if (is.call(f) && length(f) == 3L && as.character(f[[1]]) %in% c("::", ":::")) as.character(f[[3]])
      else "" }
    fuera <- c("", ".s3_write", ".s3_write_with", "modificar_tabla", "modificar_tabla_completa", ".t72_registrar", ".t72_entrada",
               "tryCatch", "tryCatchList", "tryCatchOne", "doTryCatch", "withCallingHandlers", "suppressMessages",
               "suppressWarnings", "force", "eval", "evalq", "isolate", "withReactiveDomain", "do.call", "FUN",
               "lapply", "vapply", "sapply", "Map", "mapply", "local", "withVisible", "handler", "invisible")
    pila <- vapply(sys.calls(), nombre, "")
    pila <- rev(pila[!pila %in% fuera])
    origen <- substr(paste(utils::head(unique(pila), 4L), collapse = " < "), 1L, 160L)
    meta$origen <- origen
    log_action(user = "sistema", module = "registro", action = "sin_evento",
               description = sprintf("tabla=%s filas %s origen=%s", key, filas, if (nzchar(origen)) origen else "?"),
               target_id = key, metadata = meta, client_id = cid, viewer_home_client_id = cid)
    # Commit 2: staff hear of a write OUTSIDE the known debt (no function of
    # T72_DEUDA_EVENTO in the whole stack: a path the static guard can't
    # see), once per client per hour -- in memory first, so S3 is not read
    # on every write, then avisos_agregar's own ventana_min. Its write runs
    # under the reentry option above: it logs nothing and never alarms. No
    # list or no avisos_agregar (the emails job, a test by pieces): no alarm.
    deuda <- get0("T72_DEUDA_EVENTO", ifnotfound = NULL)
    if (!is.null(deuda) && exists("avisos_agregar", mode = "function") && exists("niveles_staff", mode = "function") &&
        exists("tr", mode = "function") && !any(pila %in% unique(sub("^.*::", "", names(deuda))))) {
      frenos <- getOption("hopdesk.t72_alarmas", list())
      ultima <- frenos[[cid]]
      if (is.null(ultima) || difftime(Sys.time(), ultima, units = "mins") >= 60) {
        frenos[[cid]] <- Sys.time(); options(hopdesk.t72_alarmas = frenos)
        tryCatch(avisos_agregar("hd-admin", list(
          tipo = "automatico", severidad = "atencion", niveles = niveles_staff(),
          titulo = tr("comun.actividad.alerta.sin_evento_titulo"),
          cuerpo = tr("comun.actividad.alerta.sin_evento", cliente = cid, tabla = key,
                      origen = if (nzchar(origen)) origen else "?"),
          clave = paste("t72", "sin_evento", cid, sep = ":"),
          ventana_min = 60)),
          error = function(e) message("[T72] alarm failed (", cid, "): ", conditionMessage(e)))
      }
    }
  } else {
    if (!is.null(evento$.diferencia)) meta$diferencia <- evento$.diferencia
    # T72-E: the module's own metadata (Bancos' rows summary, a before/after)
    # rides with the event, so its viewer's bespoke detail still draws. The
    # write layer's keys always win; a module key with one of their names
    # is dropped, said in the log (T72-D hides those from clients).
    if (is.list(evento$metadata) && length(evento$metadata) && !is.null(names(evento$metadata))) {
      propia <- evento$metadata
      choca <- intersect(names(propia), c("tabla", "filas_antes", "filas_despues", "diferencia", "origen"))
      if (length(choca)) message("[T72] evento$metadata trae claves de la capa de escritura, descartadas: ", paste(choca, collapse = ", "))
      meta <- c(propia[setdiff(names(propia), choca)], meta)
    }
    desc <- evento$descripcion %||% ""
    log_action(user = evento$usuario %||% "unknown", module = evento$modulo %||% "registro",
               action = evento$accion %||% "guardar",
               # T72-D: the event's own words only; the table and the counts
               # are in metadata, which only staff see in the detail.
               description = trimws(desc),
               target_id = evento$target_id %||% key, metadata = meta,
               client_id = cid, viewer_home_client_id = evento$home %||% cid)
  }
  invisible(TRUE)
}


.s3_write <- function(obj, key, client_id = NULL, permitir_reduccion = FALSE, evento = NULL) {
  message(sprintf("[S3_WRITE] ── start key='%s'", key))

  if (!is.character(key) || !nzchar(key))
    stop("[S3_WRITE] key is NULL or empty — check that S3_KEYS contains this entry")
  # T69b: a session whose tier may not READ a treasury table reads it as its
  # empty start value (app.R), so it may not WRITE it either: a save of its
  # whole copy would wipe the table. Asked of the session running this write
  # (session$userData$hd_escritura_permitida, set in app.R from the effective
  # tier; nivel_escritura_permitida() in tier_registry.R). No session (jobs,
  # scripts) or no gate (fixtures): as before.
  # Defined here, inside .s3_write(), on purpose: a test or fixture that takes
  # .s3_write() alone (cargar() by pieces) takes the gate with it (TANDA51).
  .t69b_revisar_escritura <- function(key) {
    s <- tryCatch(shiny::getDefaultReactiveDomain(), error = function(e) NULL)
    f <- if (is.null(s)) NULL else tryCatch(s$userData$hd_escritura_permitida, error = function(e) NULL)
    if (!is.function(f)) return(invisible(TRUE))
    permitida <- tryCatch(shiny::isolate(f(key)), error = function(e) FALSE)
    if (isTRUE(permitida)) return(invisible(TRUE))
    # Refused: never a silent return. A classed error, so every caller that
    # already shows a failed save shows this one (and no "Guardado" stays on
    # screen), and a trail with the table and the tier: the server log always,
    # app_audit when log_action is there (T72's trail).
    nivel <- tryCatch(as.character(shiny::isolate(s$userData$hd_nivel_efectivo()))[1], error = function(e) NA_character_)
    usr   <- tryCatch(shiny::isolate(s$userData$usuario())$user %||% NA_character_, error = function(e) NA_character_)
    message(sprintf("[T69b] write refused: table=%s tier=%s", key, nivel))
    if (exists("log_action", mode = "function"))
      tryCatch(log_action(user = usr %||% "unknown", module = "t69b", action = "escritura_no_permitida",
                          description = sprintf("table=%s tier=%s", key, nivel), target_id = key,
                          client_id = tryCatch(shiny::isolate(s$userData$hd_cliente()), error = function(e) NULL),
                          viewer_home_client_id = tryCatch(shiny::isolate(s$userData$hd_cliente_casa()), error = function(e) NULL)),
               error = function(e) message("[T69b] refusal not logged: ", conditionMessage(e)))
    stop(structure(class = c("escritura_no_permitida", "error", "condition"),
                   list(message = sprintf("[T69b] this session's tier (%s) may not write %s: nothing was saved", nivel, key),
                        call = NULL, tabla = key, nivel = nivel)))
  }
  .t69b_revisar_escritura(key)
  full_key <- tryCatch(.s3_key(key, client_id = client_id),  error = function(e) stop("s3_key failed: ", e$message))
  message(sprintf("[S3_WRITE] full_key='%s'", full_key))
  # T171 (P4): a key this session could not read when it opened is not written
  # from the session's copy -- only inside a write operation, which re-read S3
  # (R/apertura_lecturas.R). Before the net and the offline queue: a refusal
  # queues nothing. (get0: a fixture that takes .s3_write() alone writes as before.)
  if (is.function(get0("apertura_escritura_permitida", mode = "function"))) apertura_escritura_permitida(full_key)

  bucket <- tryCatch(.s3_bucket(), error = function(e) stop("s3_bucket failed: ", e$message))
  message(sprintf("[S3_WRITE] bucket='%s'", bucket))

  # ── Step 1: write to local temp file ──────────────────────────────────────
  tf <- tempfile(fileext = ".rds")
  on.exit({ message("[S3_WRITE] cleanup tempfile"); unlink(tf) }, add = TRUE)
  message(sprintf("[S3_WRITE] tempfile='%s'", tf))

  tryCatch(
    saveRDS(obj, tf, compress = TRUE),
    error = function(e) stop("saveRDS failed: ", e$message)
  )
  sz <- file.info(tf)$size
  message(sprintf("[S3_WRITE] saveRDS OK — %d bytes written", sz))

  # ── Step 1b: write net (CM09) -- before anything touches S3 ───────────────
  # A refusal ([S3_RED]) stops here. If the net cannot verify because S3 did
  # not answer, the write is staged in the offline queue exactly as when the
  # upload itself fails (the replay applies the net again before uploading),
  # and the same error is raised.
  if (!isTRUE(permitir_reduccion)) {
    red <- tryCatch({ .s3_red_revisar(obj, key, client_id, full_key); NULL }, error = function(e) e)
    if (!is.null(red)) {
      if (!startsWith(conditionMessage(red), "[S3_RED]")) {
        resolved_client_id <- sub("^([^/]+)/.*$", "\\1", full_key)
        staged <- tryCatch(
          .queue_stage_entry(payload_path = tf, s3_key = full_key, key = key,
                             client_id = resolved_client_id),
          error = function(e3) FALSE)
        if (isTRUE(staged))
          message(sprintf("[S3_WRITE] net could not verify (S3 unreadable); write queued for replay (client_id='%s')", resolved_client_id))
      }
      stop(red)
    }
  }

  n_antes <- .s3_filas_vigente(full_key)   # T72-B: rows before, for the log (the count the net keeps)

  # ── Step 1c (AWS1): the condition from this context's read ────────────────
  # If-Match with the ETag the read saw, If-None-Match: * if it saw nothing,
  # none without a read before it (a blind write goes as before -- and says
  # so in the log, to find the ones left). Defined in this file; a fixture
  # that takes .s3_write() alone writes without a condition, as before.
  cabeceras <- if (all(vapply(c(".s3_cabeza_etag", ".s3_etag_anotar", ".s3_etag_cabeceras", ".s3_etag_llave", ".s3_contexto_escritura"), exists, logical(1), mode = "function")) && exists(".s3_etag_escritura", mode = "environment") && exists(".s3_escritura_op", mode = "environment")) .s3_etag_cabeceras(full_key) else list()
  if (!length(cabeceras)) message(sprintf("[AWS1] write without a read before it: %s", key))
  # 412: someone wrote since the read. Nothing was written; never the
  # unconditional fallback below (it would wipe that write) nor the queue.
  # A 404 with If-Match: deleted since the read -- a conflict too, never the queue.
  es_412 <- function(e) inherits(e, "http_412") || grepl("(HTTP 412)", conditionMessage(e), fixed = TRUE) ||
    (!is.null(cabeceras[["If-Match"]]) && (inherits(e, "http_404") || grepl("\\(HTTP 404\\)|NoSuchKey", conditionMessage(e))))
  conflicto <- function() {
    msg <- tryCatch(tr("comun.guardado_conflicto"), error = function(e)
      "Alguien más guardó este dato hace un momento. Recarga y vuelve a intentar.")
    message(sprintf("[AWS1] 412 on %s: nothing written", key))
    # PERF11: a retry reads S3, never the read-ahead's copy that lost.
    if (is.function(get0(".s3_previa_olvidar", mode = "function"))) .s3_previa_olvidar(full_key)
    stop(structure(class = c("s3_conflicto", "error", "condition"),
                   list(message = msg, call = NULL, tabla = key)))
  }

  # ── Step 2: upload via s3saveRDS (high-level API, handles key normalisation) ──
  # aws.s3 prints a failed request (its signature included) before raising:
  # captured, never in the log.
  message(sprintf("[S3_WRITE] calling s3saveRDS: object='%s' bucket='%s'", full_key, bucket))
  tryCatch({
    # s3saveRDS calls get_objectkey() + put_object(file=path) internally,
    # matching exactly how aws.s3 0.3.22 expects uploads.
    utils::capture.output(aws.s3::s3saveRDS(obj, object = full_key, bucket = bucket, headers = cabeceras), type = "output")
    message("[S3_WRITE] s3saveRDS OK")
  }, error = function(e) {
    if (es_412(e)) conflicto()
    message(sprintf("[S3_WRITE] s3saveRDS FAILED: %s", e$message))
    # Fallback: try put_object with the file path directly (same condition)
    message("[S3_WRITE] fallback → put_object(file=tf)")
    tryCatch({
      utils::capture.output(suppressMessages(
        aws.s3::put_object(file = tf, object = full_key, bucket = bucket, headers = cabeceras)
      ), type = "output")
      message("[S3_WRITE] put_object fallback OK")
    }, error = function(e2) {
      if (es_412(e2)) conflicto()
      message(sprintf("[S3_WRITE] put_object fallback FAILED: %s", e2$message))
      # Both upload attempts are exhausted. Durably stage the payload we
      # already wrote to `tf` into the local offline queue (Stage 1 -- see
      # R/offline_queue.R) before raising the same error this always raised.
      # resolved_client_id is read back out of full_key (not recomputed via
      # .client_id()/.s3_key()) so it can never drift from the prefix this
      # write actually attempted. Staging is best-effort and never changes
      # this function's outcome: on any failure inside it, this still stops
      # with e2$message exactly as before offline queuing existed.
      resolved_client_id <- sub("^([^/]+)/.*$", "\\1", full_key)
      staged <- tryCatch(
        .queue_stage_entry(payload_path = tf, s3_key = full_key, key = key,
                           client_id = resolved_client_id,
                           permitir_reduccion = permitir_reduccion),
        error = function(e3) FALSE
      )
      if (isTRUE(staged))
        message(sprintf("[S3_WRITE] upload failed but write was durably queued for later replay (client_id='%s')", resolved_client_id))
      stop(e2$message)
    })
  })

  # ── Step 3: invalidate caches ──────────────────────────────────────────────
  .s3_filas_registrar(full_key, obj)
  rm(list = intersect(full_key, ls(.s3_missing_cache)), envir = .s3_missing_cache)
  # Invalidate bare-suffix key (legacy .s3_read() cache) and full-prefix key
  # (used by .s3_read_with()) so stale preload data never survives a write.
  if (is.character(key) && length(key) == 1L && nzchar(key) &&
      exists(key, envir = .s3_preload_cache, inherits = FALSE))
    rm(list = key, envir = .s3_preload_cache)
  if (exists(full_key, envir = .s3_preload_cache, inherits = FALSE))
    rm(list = full_key, envir = .s3_preload_cache)
  if (is.function(get0(".s3_previa_olvidar", mode = "function"))) .s3_previa_olvidar(full_key)   # PERF11

  # ── Step 4 (T72-B): the log is born here, after the upload worked ─────────
  # .t72_entrada() (above): the event's row, or sin_evento with its origin.
  # Without it (a fixture that took .s3_write() alone) nothing is logged.
  .t72_registrar <- function()
    if (exists(".t72_entrada", mode = "function")) .t72_entrada(key, full_key, obj, n_antes, evento = evento) else invisible(FALSE)
  tryCatch(.t72_registrar(), error = function(e) message("[T72] write not logged: ", conditionMessage(e)))

  message(sprintf("[S3_WRITE] ── complete key='%s'", key))
  invisible(TRUE)
}

.s3_write_with <- function(obj, key, client_id = NULL, permitir_reduccion = FALSE) {
  if (isTRUE(permitir_reduccion)) .s3_write(obj, key, client_id = client_id, permitir_reduccion = TRUE)
  else .s3_write(obj, key, client_id = client_id)
}

# ── Schema definitions ─────────────────────────────────────────────────────────
# Each schema() returns an empty tibble with correct column types.
# Used for both validation and as fallback when the S3 key doesn't exist yet.

.schema_moves <- function() tibble(
  ledger               = character(),
  Empresa              = character(),
  Moneda               = character(),
  Documento            = character(),
  fecha_factura        = as.Date(character()),   # the invoice's posting date (T52b): Documento is reused across years
  parcialidad          = as.Date(character()),   # the installment's original due date, NA = the whole invoice (.parcialidad_filas())
  FechaVenc_Proyectada = as.Date(character()),
  notas                = character(),
  moved_by             = character(),
  last_updated         = as.POSIXct(character())
)

.schema_notes <- function() tibble(
  ledger      = character(),
  year        = integer(),
  month       = integer(),
  id          = character(),
  title       = character(),
  body        = character(),
  author      = character(),       # display_name for readability
  author_code = character(),       # account_code (U0001…) for traceability
  visibility  = character(),       # "public" | "personal"; NA treated as "public"
  created     = as.POSIXct(character()),
  updated     = as.POSIXct(character())
)

.schema_tags <- function() tibble(
  ledger    = character(),
  Empresa   = character(),
  Moneda    = character(),
  Documento = character(),
  tag       = character(),   # "important" | "urgent"
  tagged_by = character(),
  tagged_at = as.POSIXct(character()),
  # The invoice's posting date (T52d): a DocNum is reused in another year.
  # NA on rows written before; etiquetas_por_factura() (R/data_pipeline.R)
  # says which invoice those reach.
  fecha_factura = as.Date(character())
)

.schema_manual <- function() tibble(
  id            = character(),
  ledger        = character(),   # "AR" | "AP"
  Empresa       = character(),
  Moneda        = character(),
  Documento     = character(),   # user-assigned reference
  Factura       = character(),
  Parte         = character(),   # client or vendor name
  Codigo        = character(),
  Importe       = numeric(),
  `Abono futuro`= numeric(),
  `Fecha de vencimiento` = as.Date(character()),
  Notas         = character(),
  created_by    = character(),
  created_at    = as.POSIXct(character()),
  updated_at    = as.POSIXct(character()),
  provision_id  = character(),   # FK to pasivos_provisions; NA for non-provision items
  liability_id  = character(),   # FK to pasivos_liabilities; NA for non-provision items
  referencia    = character()    # Pasivos reference field; NA for non-provision items
)

# ── Payment-policy schemas ─────────────────────────────────────────────────────

.schema_policy_catalog <- function() tibble(
  id             = character(),   # uuid
  name           = character(),   # user-defined label
  type           = character(),   # "weekdays"|"skip_holidays"|"last_day"|"month_days"|"offset_days"
  params         = list(),        # named list; structure depends on type (see spec §3.1)
  roll_direction = character(),   # "forward" | "backward"
  created_by     = character(),
  created_at     = as.POSIXct(character()),
  updated_at     = as.POSIXct(character())
)

.schema_partner_policies <- function() tibble(
  parte        = character(),   # Parte name as stored in SAP / manual entries
  policy_id    = character(),   # FK → policy_catalog$id
  policy_order = integer(),     # execution order (1 = first applied)
  ledger       = character(),   # "AR" | "AP" | "" (both)
  is_interco   = logical(),     # TRUE = suggestion-only, Aplicar will not write moves
  is_manual    = logical(),     # TRUE = stack manually edited; scope "skip_manual" will skip these
  linked_by    = character(),
  linked_at    = as.POSIXct(character())
)

.schema_policy_moves <- function() tibble(
  ledger             = character(),
  Empresa            = character(),
  Moneda             = character(),
  Documento          = character(),
  Parte              = character(),   # carried from SAP — needed for scope/merge logic
  fecha_factura      = as.Date(character()),   # the invoice's posting date (T52): Documento is reused across years
  FechaVenc_Politica = as.Date(character()),
  policy_ids         = character(),   # comma-joined IDs that produced this date
  applied_by         = character(),
  applied_at         = as.POSIXct(character())
)

# Custom loaders for policy data — list column in policy_catalog requires
# special handling that .normalize() cannot do generically.
load_policy_catalog <- function(client_id = NULL) {
  obj <- tryCatch(.s3_read_with(S3_KEYS$policy_catalog, client_id = client_id), error = function(e) NULL)
  if (is.null(obj) || !is.data.frame(obj) || !nrow(obj)) return(.schema_policy_catalog())
  schema <- .schema_policy_catalog()
  for (col in setdiff(names(schema), "params")) {
    if (!col %in% names(obj)) obj[[col]] <- schema[[col]][NA_integer_]
  }
  if (!"params" %in% names(obj)) obj[["params"]] <- vector("list", nrow(obj))
  obj
}

load_partner_policies <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$partner_policies, client_id = client_id), .schema_partner_policies)
}

load_policy_moves <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$policy_moves, client_id = client_id), .schema_policy_moves)
}

# save_policy_catalog() and save_partner_policies() wrote the session's copy
# whole (CM34c): every write of these two tables is a cambio() on S3's
# current table, below.

# cambio(table) -> table on S3's current table, never the session's copy
# (CM12e: Revertir, a partner's policies and Aplicar wrote the copy whole).
# Same in-process cache as their save_*(). permitir_reduccion for the
# changes that remove rows on purpose (listed in the net's guardian).
modificar_policy_moves <- function(cambio, client_id, permitir_reduccion = FALSE) {
  escrito <- modificar_tabla(S3_KEYS$policy_moves, client_id, .schema_policy_moves, cambio,
                             permitir_reduccion = permitir_reduccion)
  if (exists(".cache_set", mode = "function")) .cache_set("policy_moves", escrito, client_id)
  invisible(escrito)
}
modificar_partner_policies <- function(cambio, client_id, permitir_reduccion = FALSE) {
  escrito <- modificar_tabla(S3_KEYS$partner_policies, client_id, .schema_partner_policies, cambio,
                             permitir_reduccion = permitir_reduccion)
  if (exists(".cache_set", mode = "function")) .cache_set("partner_policies", escrito, client_id)
  invisible(escrito)
}
# The catalog has a list column (params) that .normalize() cannot rebuild, so
# it goes through modificar_tabla_completa() (columns completed, none
# dropped) -- the strict read and the net are the same (CM34c).
modificar_policy_catalog <- function(cambio, client_id, permitir_reduccion = FALSE) {
  escrito <- modificar_tabla_completa(S3_KEYS$policy_catalog, client_id, .schema_policy_catalog, cambio,
                                      permitir_reduccion = permitir_reduccion)
  if (exists(".cache_set", mode = "function")) .cache_set("policy_catalog", escrito, client_id)
  invisible(escrito)
}

# T171 H4 · PARA BORRAR: no caller left; writes the copy it is given whole,
# with no strict re-read. Use modificar_policy_moves(). Deleting it also
# means its entry in T72_DEUDA_EVENTO and its mentions in
# test_ajustes_permiso_b.R, test_policy_apply_no_data_loss.R and
# test_sync_bus_coverage.R.
save_policy_moves <- function(df, client_id = NULL) {
  .s3_write(df, S3_KEYS$policy_moves, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("policy_moves", df, client_id)
}

.schema_holiday_overrides <- function() tibble(
  id          = character(),   # uuid
  country     = character(),   # "MX" | "US" | "FR"
  date        = as.Date(character()),
  action      = character(),   # "add" | "remove"
  description = character(),   # e.g. "Elección presidencial 2027"
  created_by  = character(),
  created_at  = as.POSIXct(character())
)

load_holiday_overrides <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$holiday_overrides, client_id = client_id), .schema_holiday_overrides)
}

# T171 H4 · PARA BORRAR: no caller left (test_sync_bus_coverage.R checks it
# stays so); writes the copy it is given whole, with no strict re-read.
# Deleting it also means its T72_DEUDA_EVENTO entry and that test's mentions.
save_holiday_overrides <- function(df, client_id = NULL) {
  norm <- .normalize(df, .schema_holiday_overrides)
  .s3_write(norm, S3_KEYS$holiday_overrides, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("holiday_overrides", norm, client_id)
}

# ── ERP Connections (Stage 3) ─────────────────────────────────────────────────
# Per-client, per-company ERP credential store, one erp_connections.rds per
# client at "<client_id>/erp_connections.rds". See R/erp_connector_registry.R
# for the supported erp_type shapes and R/secrets_encryption.R for how
# secrets_encrypted is produced/consumed — this file never sees a decrypted
# secret.
#
# Isolation guarantee (docs/saas_rebuild/STAGE_3_ERP_CREDENTIALS.md §4):
# unlike most load_*/save_* pairs above, client_id here is REQUIRED, not an
# optional override that falls back to Sys.getenv("CLIENT_ID") — these
# functions must be impossible to call without stating whose folder you mean.
# Every read/write also re-asserts that every row's own client_id column
# matches the folder it was read from / is being written to, and fails loudly
# (stop(), never a silent filter) on any mismatch — a mismatch means an S3 key
# or a caller upstream is already broken, and hiding that would be worse.

.schema_erp_connections <- function() tibble(
  id                = character(),   # uuid
  client_id         = character(),   # redundant w/ S3 folder; re-checked on every read/write
  label             = character(),
  short_name        = character(),   # compact display badge for this connection, e.g. "SAP" --
                                      # distinct from `label`'s full descriptive name; also what
                                      # a future multi-ERP UI would show in a tight space (a
                                      # table column, a pill) where `label` wouldn't fit
  erp_type          = character(),   # key into ERP_CONNECTOR_REGISTRY
  version           = character(),   # this specific installation's version (e.g. SAP B1 "10.0")
                                      # -- a property of the installation, not the erp_type, so
                                      # it lives here rather than in the connector registry
  company_initials  = character(),   # JSON array string, e.g. '["NG"]'
  config            = character(),   # JSON string — non-secret fields, shape per erp_type
  secrets_encrypted = character(),   # base64 ciphertext from encrypt_secret() — never plaintext
  created_at        = character(),
  created_by        = character(),
  updated_at        = character(),
  updated_by        = character(),
  last_tested_at    = character(),
  last_test_result  = character(),   # "ok" | "error" | NA
  last_test_message = character(),
  active            = logical(),
  deleted           = logical(),
  deleted_at        = character()
)

# Fails loudly if any row's client_id doesn't match `client_id` — see isolation
# guarantee above. `context` is only used to word the error message
# (read vs write) since the check is identical either direction.
.assert_erp_connections_isolated <- function(df, client_id, context) {
  if (nrow(df) == 0L) return(invisible(TRUE))
  bad <- is.na(df$client_id) | tolower(df$client_id) != tolower(client_id)
  if (any(bad)) {
    stop(sprintf(
      "erp_connections isolation violation on %s: %d row(s) have client_id != '%s' (found: %s). ",
      context, sum(bad), tolower(client_id),
      paste(unique(df$client_id[bad]), collapse = ", ")
    ), "This means an S3 key or a caller upstream is already broken — refusing to ",
       "silently filter or correct it.", call. = FALSE)
  }
  invisible(TRUE)
}

load_erp_connections <- function(client_id) {
  if (missing(client_id) || is.null(client_id) || !nzchar(client_id))
    stop("load_erp_connections: client_id is required and must be a non-empty string — ",
         "this function must never guess whose folder to read.", call. = FALSE)

  raw <- .normalize(.s3_read_with(S3_KEYS$erp_connections, client_id = client_id),
                     .schema_erp_connections)
  .assert_erp_connections_isolated(raw, client_id, "read")
  raw[is.na(raw$deleted) | raw$deleted != TRUE, , drop = FALSE]
}

# For a read-modify-write (CM31): the WHOLE table, rows in the trash
# included, read strictly -- a failed read stop()s, it is never an empty
# table; NULL from S3 (no file yet) is the empty schema.
leer_erp_connections_para_escribir <- function(client_id) {
  if (missing(client_id) || is.null(client_id) || !nzchar(client_id))
    stop("leer_erp_connections_para_escribir: client_id is required and must be a non-empty string.",
         call. = FALSE)
  df <- .normalize(.s3_leer_para_escribir(S3_KEYS$erp_connections, client_id), .schema_erp_connections)
  .assert_erp_connections_isolated(df, client_id, "read")
  df
}

# `df` is the whole table, trash included (CM31). With `base` (the table the
# caller started from), the session's changes are rebased by id over what
# S3 holds now, so a row another session changed or sent to the trash since
# is kept. Without `base`, a save that would leave S3 with fewer rows stops.
save_erp_connections <- function(df, client_id, base = NULL) {
  if (missing(client_id) || is.null(client_id) || !nzchar(client_id))
    stop("save_erp_connections: client_id is required and must be a non-empty string — ",
         "this function must never guess whose folder to write.", call. = FALSE)

  norm <- .normalize(df, .schema_erp_connections)
  .assert_erp_connections_isolated(norm, client_id, "write")
  # AWS1b: with `base` (rebase on the re-read) the read and the write are one
  # operation; without it the whole table goes up as before AWS1 (only the
  # never-shrinks check), so no If-Match: a HEAD here would be a false protection.
  if (!is.null(base)) {
    cerrar <- get0("s3_op_abrir", mode = "function", ifnotfound = function() function() invisible(NULL))()
    on.exit(cerrar(), add = TRUE)
  }
  fresco <- leer_erp_connections_para_escribir(client_id)   # stop()s on a failed read
  if (!is.null(base)) {
    norm <- rebase_por_id(norm, .normalize(base, .schema_erp_connections), fresco, "id")
    .assert_erp_connections_isolated(norm, client_id, "write")
  } else if (nrow(norm) < nrow(fresco)) {
    stop(sprintf("save_erp_connections: refusing to write %d row(s) over %d -- the table never shrinks; nothing was saved",
                 nrow(norm), nrow(fresco)), call. = FALSE)
  }
  # CM29b: a form opened before a rename never leaves the company without its
  # ERP -- company_initials only; config and secrets are never touched.
  norm <- iniciales_vigentes(norm, "erp_connections", client_id)

  .s3_write(norm, S3_KEYS$erp_connections, client_id = client_id)
  invisible(TRUE)
}

# ── Normalizers ────────────────────────────────────────────────────────────────
# Coerce loaded data to the correct schema; adds missing columns, drops nothing.

.normalize <- function(df, schema_fn) {
  if (is.null(df) || !is.data.frame(df)) return(schema_fn())
  schema <- schema_fn()
  for (col in names(schema)) {
    if (!col %in% names(df)) {
      df[[col]] <- schema[[col]][NA_integer_]
    } else {
      # coerce to expected type quietly; use [1L] because multi-class types
      # like POSIXct ("POSIXct" "POSIXt") would make methods::as() error
      # A time or date that lost its class (ifelse() returns the bare number)
      # is converted back: methods::as() has no numeric -> POSIXct/Date method,
      # and the whole column used to become NA (CM09).
      v <- df[[col]]
      df[[col]] <- tryCatch(
        methods::as(v, class(schema[[col]])[1L]),
        error = function(e) {
          if (is.numeric(v) && inherits(schema[[col]], "POSIXct")) .POSIXct(v)
          else if (is.numeric(v) && inherits(schema[[col]], "Date")) as.Date(v, origin = "1970-01-01")
          else schema[[col]][NA_integer_]
        }
      )
    }
  }
  dplyr::select(df, dplyr::any_of(names(schema)))
}

# ── Invoice moves ──────────────────────────────────────────────────────────────

load_moves <- function(client_id = NULL) {
  cached <- if (exists(".cache_get", mode = "function")) .cache_get("moves", client_id) else NULL
  df <- if (!is.null(cached)) cached else .s3_read_with(S3_KEYS$moves, client_id = client_id)
  .normalize(df, .schema_moves) |>
    filter(ledger %in% c("AR","AP"), !is.na(Empresa),
           !is.na(Moneda), !is.na(Documento))
}

save_moves <- function(df, client_id = NULL) {
  norm <- .normalize(df, .schema_moves)
  .s3_write(norm, S3_KEYS$moves, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("moves", norm, client_id)
}

# Upsert rows into the moves table, one row per invoice: matched on ledger +
# Empresa + Moneda + Documento + fecha_factura (the posting date, T52b: the
# ERP reuses a DocNum in another year). Rows without the date (written
# before T52b, or rows that are not ERP invoices) match each other as before.
# parcialidad (an invoice paid in installments, .parcialidad_filas()): a row
# with it replaces only its installment's row; a row without it is the whole
# invoice and replaces every row of the invoice, its installments' too --
# otherwise an installment's older row would still win over it
# (fila_por_factura()).
upsert_moves <- function(db, new_rows) {
  if (!nrow(new_rows)) return(db)
  sin_fecha <- function(d) as.Date(rep(NA_character_, nrow(d)))
  fecha <- function(d, col) if (col %in% names(d)) as.Date(d[[col]]) else sin_fecha(d)
  new_rows$fecha_factura <- fecha(new_rows, "fecha_factura"); new_rows$parcialidad <- fecha(new_rows, "parcialidad")
  db$fecha_factura       <- fecha(db, "fecha_factura");       db$parcialidad       <- fecha(db, "parcialidad")
  keys <- c("ledger","Empresa","Moneda","Documento","fecha_factura")
  # Dedup new_rows before upserting — if the same invoice appears twice (e.g.,
  # two Vencidos rows with different FechaVenc_Original), keep the latest date.
  new_rows <- dplyr::arrange(new_rows, dplyr::desc(FechaVenc_Proyectada))
  new_rows <- dplyr::distinct(new_rows, ledger, Empresa, Moneda, Documento, fecha_factura, parcialidad,
                               .keep_all = TRUE)
  entera <- is.na(new_rows$parcialidad)
  db <- anti_join(db, new_rows[entera, , drop = FALSE], by = keys)
  db <- anti_join(db, new_rows[!entera, , drop = FALSE], by = c(keys, "parcialidad"))
  bind_rows(db, new_rows)
}

# ── Calendar notes ─────────────────────────────────────────────────────────────

load_notes <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$notes, client_id = client_id), .schema_notes)
}

# `base`: as in save_manual() -- the session copy `df` was built from; with
# it only this action's notes are applied on S3's table as it is now (CM09).
# evento (T72-G): the action's log entry (crear/editar/eliminar_nota); without
# it each write is exactly the one before.
save_notes <- function(df, client_id = NULL, base = NULL, evento = NULL) {
  norm <- .normalize(df, .schema_notes)
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    cambio <- function(fresco) rebase_por_id(norm, .normalize(base, .schema_notes), fresco, "id")
    norm <- if (is.null(evento)) modificar_tabla(S3_KEYS$notes, client_id, .schema_notes, cambio)
            else modificar_tabla(S3_KEYS$notes, client_id, .schema_notes, cambio, evento = evento)
  }
  else if (is.null(evento)) .s3_write(norm, S3_KEYS$notes, client_id = client_id)
  else .s3_write(norm, S3_KEYS$notes, client_id = client_id, evento = evento)
  if (exists(".cache_set", mode = "function")) .cache_set("notes", norm, client_id)
  invisible(norm)
}

# ── Invoice tags ───────────────────────────────────────────────────────────────

load_tags <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$tags, client_id = client_id), .schema_tags) |>
    filter(tag %in% c("important","urgent"))
}

# `base`: as in save_notes(). A tag row has no id; it is keyed by invoice and
# tag (ledger, Empresa, Moneda, Documento, posting date, tag; T52d: two
# sessions tagging the two invoices of a reused number do not overwrite each
# other). A row without the date (written before T52d) keys it as "".
save_tags <- function(df, client_id = NULL, base = NULL) {
  norm <- .normalize(df, .schema_tags)
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    llave <- function(d) dplyr::mutate(d, .llave = paste(ledger, Empresa, Moneda, Documento,
      ifelse(is.na(fecha_factura), "", format(fecha_factura)), tag, sep = "\x1f"))
    norm <- modificar_tabla(S3_KEYS$tags, client_id, .schema_tags, function(fresco)
      dplyr::select(rebase_por_id(llave(norm), llave(.normalize(base, .schema_tags)), llave(fresco), ".llave"),
                    -".llave"))
  } else .s3_write(norm, S3_KEYS$tags, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("tags", norm, client_id)
  invisible(norm)
}

# Set tags for one invoice (replaces its existing tags).
# new_tags: character vector, e.g. c("urgent"), c("important","urgent"), character(0) to clear
# fecha_factura: the invoice's posting date (T52d). It replaces the rows of
# that invoice (same document and date) and the undated ones (before T52d)
# of the document only while the document is one invoice among `facturas`
# (the ledger's open invoices; .etiquetas_doc_unica(), the T52 rule): on a
# reused number an undated row could be the other invoice's, so it stays
# (and reaches neither, etiquetas_por_factura()). Without fecha_factura, as
# before: every row of the document.
set_invoice_tags <- function(tags_df, ledger, empresa, moneda, documento,
                              new_tags, tagged_by = "user", fecha_factura = NA, facturas = NULL) {
  tags_df <- .normalize(tags_df, .schema_tags)
  fecha_factura <- suppressWarnings(as.Date(fecha_factura))[1]
  del_doc <- tags_df$ledger == ledger & tags_df$Empresa == empresa &
             tags_df$Moneda == moneda & tags_df$Documento == documento
  del_doc[is.na(del_doc)] <- FALSE
  quitar <- if (is.na(fecha_factura)) del_doc else {
    unica <- .etiquetas_doc_unica(
      .politica_doc(paste(ledger, empresa, sep = "\r"), moneda, documento), fecha_factura, facturas, ledger)
    del_doc & ((!is.na(tags_df$fecha_factura) & tags_df$fecha_factura == fecha_factura) |
                 (is.na(tags_df$fecha_factura) & isTRUE(unica)))
  }
  tags_df <- tags_df[!quitar, , drop = FALSE]

  if (length(new_tags)) {
    new_rows <- tibble(
      ledger    = ledger,
      Empresa   = empresa,
      Moneda    = moneda,
      Documento = documento,
      tag       = new_tags,
      tagged_by = tagged_by,
      tagged_at = Sys.time(),
      fecha_factura = fecha_factura
    )
    tags_df <- bind_rows(tags_df, new_rows)
  }
  tags_df
}

# Summarise tags per invoice to a display label
# A, B or C (HD_ETIQUETAS in R/hd_columnas.R), "" without a tag.
tag_label <- function(tags) {
  k <- hd_etiqueta_clave(tags)
  if (nzchar(k)) tr(HD_ETIQUETAS[[k]]$texto) else ""
}

# Join tag labels onto an invoice data frame: each row's tags by
# etiquetas_por_factura() (T52d: its own invoice, not every invoice with its
# number). `facturas`: the ledger's open invoices when df is only part of
# them (a day), to tell a reused number.
add_tag_labels <- function(df, tags_df, ledger, facturas = NULL) {
  if (is.null(tags_df) || !nrow(tags_df)) {
    df[["Etiqueta"]] <- ""
    return(df)
  }
  et <- etiquetas_por_factura(df, tags_df, ledger, facturas)
  df[["Etiqueta"]] <- vapply(seq_len(nrow(df)), function(i)
    tag_label(c(if (et$urgent[i]) "urgent", if (et$important[i]) "important")), character(1))
  df
}

# ── Manual invoices ────────────────────────────────────────────────────────────

load_manual <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$manual, client_id = client_id), .schema_manual)
}

# `base`: the session copy `df` was built from. With it, only the rows this
# action added, changed or removed are applied on S3's table as it is now
# (rebase_por_id), so a manual item another session saved meanwhile is not
# dropped (CM09). Without it, `df` replaces the whole table, as before.
# quita (T85): the ids this action removes on purpose (Confirmar, a delete, a
# provision reverted). The write net ([S3_RED], CM09) refused a save that
# empties manual_invoices or takes more than half of it, so confirming the
# last manual invoice (or most of them) left it there -- able to count again.
# With quita, the rows that leave S3's current table must ALL be in quita
# (else stop(), as the net would), and then the shrink is allowed: exactly the
# rows the action named. Without quita the net is whole, as before. Only with
# `base` (the rebase is what makes "the rows that leave" this action's).
save_manual <- function(df, client_id = NULL, base = NULL, evento = NULL, quita = NULL) {
  quita <- unique(as.character(quita[!is.na(quita)]))
  cambio <- function(fresco) {
    nuevo <- rebase_por_id(.normalize(df, .schema_manual), .normalize(base, .schema_manual), fresco, "id")
    if (length(quita)) {
      ajenas <- setdiff(setdiff(as.character(fresco$id), as.character(nuevo$id)), quita)
      if (length(ajenas))
        stop("[S3_RED] refusing to write: manual_invoices.rds would lose rows this action did not name: ",
             paste(utils::head(ajenas, 5L), collapse = ", "), call. = FALSE)
    }
    nuevo
  }
  reducir <- length(quita) > 0L
  norm <- if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    if (is.null(evento)) modificar_tabla(S3_KEYS$manual, client_id, .schema_manual, cambio, permitir_reduccion = reducir)
    else modificar_tabla(S3_KEYS$manual, client_id, .schema_manual, cambio, permitir_reduccion = reducir, evento = evento)
  } else {
    norm <- .normalize(df, .schema_manual)
    if (is.null(evento)) .s3_write(norm, S3_KEYS$manual, client_id = client_id)
    else .s3_write(norm, S3_KEYS$manual, client_id = client_id, evento = evento)
    norm
  }
  if (exists(".cache_set", mode = "function")) .cache_set("manual", norm, client_id)
  if (exists("bump_sync_version", mode = "function")) bump_sync_version("manual_inv", client_id = client_id)
}

upsert_manual <- function(df, new_row) {
  if (is.null(df) || !is.data.frame(df)) df <- .schema_manual()
  df <- dplyr::filter(df, .data$id != new_row$id)
  dplyr::bind_rows(df, new_row)
}

# An edit replaces only the columns the form sends; every other column of the
# stored row (provision_id, liability_id, referencia, Abono futuro...) is
# kept. Rebuilding the row from the form alone cut a converted item off its
# provision (found 2026-10-31).
editar_manual <- function(existente, cambios) {
  if (is.null(existente) || !nrow(existente)) return(cambios)
  for (col in setdiff(names(existente), names(cambios)))
    cambios[[col]] <- existente[[col]][1]
  cambios
}

# bancos_confirmados rows that still mean "paid". recover_confirmacion()
# records an undo as its own row with eliminado = FALSE and action =
# "recovered": a record of the undo, never a confirmation. Readers that
# filtered on !eliminado alone counted it as one, so an undone confirmation
# stayed confirmed -- the invoice never reopened and its provision was marked
# paid again (found 2026-10-31). Ask this, never !eliminado alone.
confirmaciones_vigentes <- function(conf) {
  if (is.null(conf) || !is.data.frame(conf) || !nrow(conf)) return(conf)
  elim <- if ("eliminado" %in% names(conf)) conf[["eliminado"]] %in% TRUE else FALSE
  rec  <- if ("action" %in% names(conf)) conf[["action"]] %in% "recovered" else FALSE
  conf[!elim & !rec, , drop = FALSE]
}

delete_manual <- function(df, id) {
  filter(df, .data$id != !!id)
}

# ── Papelera — soft-delete archive ────────────────────────────────────────────
# All deleted invoices land here regardless of source (manual or SAP).
# SAP invoices are stored as a snapshot so they can be reviewed/restored.
# Manual invoices are removed from manual_inv and copied here.

.schema_papelera <- function() tibble(
  id           = character(),   # original invoice id (manual) or generated uuid (SAP)
  ledger       = character(),   # "AR" | "AP"
  source       = character(),   # "manual" | "provision" | an erp_type key (e.g. "sap_b1_service_layer") --
                                 # see is_erp_sourced() (R/global.R) for how "any value that isn't
                                 # manual/provision" is treated as ERP-sourced; historical rows may
                                 # still literally say "sap" from before erp_type-based values existed
  Empresa      = character(),
  Moneda       = character(),
  Documento    = character(),
  Parte        = character(),
  Importe      = numeric(),
  FechaEff     = as.Date(character()),
  deleted_by   = character(),
  deleted_at   = as.POSIXct(character()),
  original_data = list(),       # full row as a list for potential restore
  # ── Ledger-integrity master plan, Stage 3: permanent event log ────────────
  # Additive only — every field above is untouched, so every existing reader
  # (papelera_tbl render, df_combined()'s Source-2 SAP-ghost matching, the
  # existing test suite) keeps working unchanged. .normalize() backfills
  # missing columns with typed NA, not a semantic default — pre-Stage-3 rows
  # will have disposition=NA/action=NA. Any code reading these two fields
  # MUST treat NA the same as "deleted"/"archived" (exactly what every row
  # written before this stage always was) rather than assume they're always
  # populated.
  event_id           = character(),  # permanent unique id for THIS row/event, never reused or edited
  disposition        = character(),  # "deleted" | "confirmed" -- why the row left the live table
  action             = character(),  # "archived" | "recovered" -- is this row the original archive
                                      # event, or a later event reversing an earlier one
  reverses_event_id  = character()   # NA unless action=="recovered"; the archived row's own event_id
)

load_papelera <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$papelera, client_id = client_id), .schema_papelera)
}

# The papelera only grows (add_to_papelera and restore_from_papelera append;
# nothing removes rows). Callers pass their session's copy plus new events, so
# the save is a union on S3's table as it is now: S3's rows, plus this copy's
# rows S3 does not have yet (by event_id, or id for rows without one). A
# stale copy can no longer drop another session's archive events -- and the
# write net (CM09) would refuse that shrink anyway, failing the action.
.papelera_llave <- function(df) ifelse(is.na(df$event_id) | !nzchar(df$event_id %||% ""), paste0("id:", df$id), df$event_id)
save_papelera <- function(df, client_id = NULL, evento = NULL) {
  if (!is.null(client_id) && nzchar(client_id)) {
    cambio <- function(fresco) {
      mio <- .normalize(df, .schema_papelera)
      dplyr::bind_rows(fresco, mio[!.papelera_llave(mio) %in% .papelera_llave(fresco), , drop = FALSE])
    }
    norm <- if (is.null(evento)) modificar_tabla(S3_KEYS$papelera, client_id, .schema_papelera, cambio)
            else modificar_tabla(S3_KEYS$papelera, client_id, .schema_papelera, cambio, evento = evento)
    if (exists(".cache_set", mode = "function")) .cache_set("papelera", norm, client_id)
    if (exists("bump_sync_version", mode = "function")) bump_sync_version("papelera_rv", client_id = client_id)
    return(invisible(norm))
  }
  norm <- .normalize(df, .schema_papelera)
  if (is.null(evento)) .s3_write(norm, S3_KEYS$papelera, client_id = client_id)
  else .s3_write(norm, S3_KEYS$papelera, client_id = client_id, evento = evento)
  if (exists(".cache_set", mode = "function")) .cache_set("papelera", norm, client_id)
  if (exists("bump_sync_version", mode = "function")) bump_sync_version("papelera_rv", client_id = client_id)
}

# Add rows to papelera. detail_rows is a plain data.frame of invoice rows.
# disposition: "deleted" (default, matches every call site before Stage 3 of
# the ledger-integrity master plan) or "confirmed" (a manual/provision row
# being archived because it was confirmed, not deleted — Stage 4/5). Either
# way this is always an action="archived" event; recovering it later is a
# separate, permanent "recovered" event — see restore_from_papelera().
add_to_papelera <- function(papelera_df, detail_rows, ledger,
                             deleted_by = "user", disposition = "deleted") {
  if (!nrow(detail_rows)) return(papelera_df)
  new_rows <- tibble(
    id           = vapply(seq_len(nrow(detail_rows)),
                          function(i) {
                            existing <- detail_rows[["id"]]
                            if (!is.null(existing) && !is.na(existing[i]) && nzchar(existing[i]))
                              existing[i]
                            else
                              uuid::UUIDgenerate()
                          }, character(1)),
    ledger       = if ("ledger" %in% names(detail_rows) &&
                       !any(is.na(detail_rows[["ledger"]])) &&
                       all(nzchar(detail_rows[["ledger"]])))
                     detail_rows[["ledger"]]
                   else
                     ledger,
    source       = if ("source" %in% names(detail_rows))
                     detail_rows[["source"]] else SAP_B1_ERP_TYPE,
    Empresa      = detail_rows[["Empresa"]],
    Moneda       = detail_rows[["Moneda"]],
    Documento    = detail_rows[["Documento"]] %||% "",
    Parte        = detail_rows[["Parte"]]     %||% "",
    Importe      = detail_rows[["Importe"]]   %||% 0,
    FechaEff     = as.Date(detail_rows[["FechaEff"]] %||% NA),
    deleted_by   = deleted_by,
    deleted_at   = Sys.time(),
    original_data = lapply(seq_len(nrow(detail_rows)),
                           function(i) as.list(detail_rows[i, , drop = FALSE])),
    event_id           = vapply(seq_len(nrow(detail_rows)), function(i) uuid::UUIDgenerate(), character(1)),
    disposition        = disposition,
    action             = "archived",
    reverses_event_id  = NA_character_
  )
  dplyr::bind_rows(papelera_df, new_rows)
}

# Recover a single archived row by its permanent event_id. Never mutates or
# removes the original archived row (it stays exactly as written, forever,
# per the "permanent for compliance" requirement) — appends a NEW
# action="recovered" row instead, linked back via reverses_event_id, and
# returns the original row's data (from original_data) for the caller to
# reinsert into its live source table (manual_inv). Errors if event_id
# isn't found, isn't an "archived" event, or has already been recovered
# (each archived event can only be recovered once — recovering it again
# after a second archive of the same invoice produces a NEW event_id, so
# this is never a real-world blocker, just a guard against double-processing
# the same click).
restore_from_papelera <- function(papelera_df, event_id, actor = "user") {
  idx <- which(papelera_df[["event_id"]] == event_id & papelera_df[["action"]] == "archived")
  if (!length(idx)) {
    stop("[papelera] event_id not found or not an archived event: ", event_id)
  }
  if (length(idx) > 1L) {
    stop("[papelera] event_id is not unique (data integrity issue): ", event_id)
  }
  already <- papelera_df[["reverses_event_id"]] == event_id &
             !is.na(papelera_df[["reverses_event_id"]]) &
             papelera_df[["action"]] == "recovered"
  if (any(already, na.rm = TRUE)) {
    stop("[papelera] event_id already recovered: ", event_id)
  }

  archived_row  <- papelera_df[idx, , drop = FALSE]
  restored_data <- archived_row[["original_data"]][[1]]

  recovery_row <- archived_row
  recovery_row[["event_id"]]          <- uuid::UUIDgenerate()
  recovery_row[["action"]]            <- "recovered"
  recovery_row[["reverses_event_id"]] <- event_id
  recovery_row[["deleted_by"]]        <- actor
  recovery_row[["deleted_at"]]        <- Sys.time()

  list(
    papelera_df   = dplyr::bind_rows(papelera_df, recovery_row),
    restored_data = restored_data
  )
}

# ── Intercompany settings ──────────────────────────────────────────────────────
# Persisted to S3 (same bucket/prefix as all other data) so settings survive
# redeployments. Previously stored in tempdir() which reset on every deploy.

normalize_code <- function(x) gsub("[^A-Z0-9]", "", toupper(trimws(as.character(x))))   # toupper first: «c1027» is C1027, not 1027

# Legacy flat-list format — kept for reference, no longer called by the app.
load_interco <- function(client_id = NULL) {
  out <- .s3_read_with(S3_KEYS$interco, client_id = client_id)
  if (!is.list(out)) out <- list(ar_clients = character(), ap_suppliers = character())
  out$ar_clients   <- normalize_code(out$ar_clients   %||% character())
  out$ap_suppliers <- normalize_code(out$ap_suppliers %||% character())
  out
}

save_interco <- function(lst, client_id = NULL) {
  lst$ar_clients   <- normalize_code(lst$ar_clients   %||% character())
  lst$ap_suppliers <- normalize_code(lst$ap_suppliers %||% character())
  .s3_write(lst, S3_KEYS$interco, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("interco", lst, client_id)
}

# ── Intercompany v2 — per-empresa, per-ledger code registry ───────────────────
# Schema: list(ar_prefix, ap_prefix, companies = list(INIT = list(ar, ap)))
# ar/ap are character vectors of numeric code bases (no prefix stored).
# Prefix is prepended at match time, making it configurable per SAP installation.

.empty_interco_v2 <- function() {
  list(ar_prefix = "C", ap_prefix = "P", rfcs = character(), companies = list())
}

# One-time self-healing migration: promotes the old flat interco_settings.rds
# format to the per-empresa v2 format.  Since the old format had no per-empresa
# breakdown, all codes are assigned to every known empresa so filter behavior is
# preserved exactly.  The migrated registry is immediately saved to v2 S3 so the
# next startup skips this path entirely.
# cmap: the migrated client's own company map (from its empresas.rds), never the
# global COMPANY_MAP, which can hold another client's companies.
.migrate_interco_v1_to_v2 <- function(old, cmap) {
  strip_prefix <- function(codes, prefix) {
    codes <- toupper(trimws(codes[nzchar(trimws(codes))]))
    sub(paste0("^", toupper(prefix)), "", codes)
  }
  ar_bases <- strip_prefix(old$ar_clients   %||% character(), "C")
  ap_bases <- strip_prefix(old$ap_suppliers %||% character(), "P")

  companies <- if (length(cmap)) {
    setNames(lapply(names(cmap), function(ini) list(ar = ar_bases, ap = ap_bases)), names(cmap))
  } else {
    list(`ALL` = list(ar = ar_bases, ap = ap_bases))
  }
  list(ar_prefix = "C", ap_prefix = "P", rfcs = character(), companies = companies)
}

# Does an IC registry have any code at all (some company with ar or ap)?
.interco_v2_tiene_codigos <- function(reg) {
  is.list(reg) && is.list(reg$companies) && length(reg$companies) > 0 &&
    any(vapply(reg$companies, function(co) {
      length(co$ar %||% character()) > 0 || length(co$ap %||% character()) > 0
    }, logical(1)))
}

# v1 -> v2 migration (CM32): the legacy interco_settings.rds codes become the
# registry's, for an explicit client -- the one given, or with none the
# deployment's own (never the shared hd-admin deployment's). Idempotent: it
# rereads interco_v2.rds strictly and writes only while that still has no
# codes; the registry's prefixes, RFCs and companies are kept as they are,
# only the migrated codes are filled in. A failed read migrates nothing.
# Returns the registry now in S3 (migrated or already there), or NULL.
.interco_v2_migrar <- function(client_id = NULL) {
  cid <- if (!is.null(client_id) && nzchar(client_id)) tolower(trimws(client_id)) else {
    env <- tolower(trimws(Sys.getenv("CLIENT_ID")))
    if (!nzchar(env) || identical(env, "hd-admin")) return(NULL)
    env
  }
  old <- tryCatch(load_interco(client_id = cid), error = function(e) NULL)
  if (is.null(old) || (!length(old$ar_clients) && !length(old$ap_suppliers))) return(NULL)
  fresco <- tryCatch(.s3_leer_para_escribir(S3_KEYS$interco_v2, cid), error = function(e) {
    message("[IC] v1 -> v2 migration skipped for ", cid, ": ", conditionMessage(e)); FALSE })
  if (isFALSE(fresco)) return(NULL)
  if (.interco_v2_tiene_codigos(fresco)) return(fresco)   # migrated already (another session)
  message(sprintf("[IC] v2 has no codes — migrating legacy interco_settings.rds for %s (%d AR, %d AP codes)",
                  cid, length(old$ar_clients), length(old$ap_suppliers)))
  cmap <- tryCatch(.company_map_from_empresas(load_empresas(client_id = cid)), error = function(e) c())
  mig  <- .migrate_interco_v1_to_v2(old, cmap)
  out  <- if (is.list(fresco)) fresco else list()
  out$ar_prefix <- out$ar_prefix %||% mig$ar_prefix
  out$ap_prefix <- out$ap_prefix %||% mig$ap_prefix
  if (is.null(out$rfcs)) out$rfcs <- mig$rfcs
  comp <- if (is.list(out$companies)) out$companies else list()
  for (ini in names(mig$companies)) {
    co <- comp[[ini]] %||% list()
    co$ar <- mig$companies[[ini]]$ar; co$ap <- mig$companies[[ini]]$ap
    comp[[ini]] <- co
  }
  out$companies <- comp
  ok <- tryCatch({
    save_interco_v2(out, client_id = cid)
    if (exists("bump_sync_version", mode = "function")) bump_sync_version("interco_v2", client_id = cid)
    TRUE
  }, error = function(e) { message("[IC] v1 -> v2 migration save failed for ", cid, ": ", e$message); FALSE })
  if (ok) out else NULL
}

load_interco_v2 <- function(client_id = NULL) {
  # When a specific client_id is given (context-jump), bypass the in-memory cache
  # (which is keyed to the native deployment) and read directly from S3.
  dado <- !is.null(client_id) && nzchar(client_id)
  out <- if (dado) {
    raw <- tryCatch(.s3_read_with(S3_KEYS$interco_v2, client_id = client_id),
                    error = function(e) NULL)
    message(sprintf("[IC] load_interco_v2(client_id='%s') — %s from S3",
                    client_id,
                    if (is.list(raw)) paste(length(raw$companies %||% list()), "companies") else "NULL"))
    raw
  } else {
    # 1. Cross-session in-memory cache (fastest — populated by save or Phase 2 .cache_set)
    cached <- if (exists(".cache_get", mode = "function")) .cache_get("interco_v2", client_id) else NULL
    if (is.list(cached) && !is.null(cached$companies)) {
      message("[IC] load_interco_v2 — hit .app_data_cache")
      cached
    } else {
      # 2. Preload cache or live S3 read. client_id threaded through (2026-09-25):
      # this read used to go through .s3_read(), which takes no client_id at all,
      # so it resolved to CLIENT_ID -- reading hd-admin's intercompany settings on
      # the shared deployment even though the cache lookup one line above was
      # already correctly scoped per client.
      raw <- .s3_read_with(S3_KEYS$interco_v2, client_id = client_id)
      message(sprintf("[IC] load_interco_v2 — %s from S3/preload",
                      if (is.list(raw)) paste(length(raw$companies %||% list()), "companies") else "NULL"))
      raw
    }
  }

  # 3. Fallback: migrate the legacy flat interco_settings.rds when v2 has no
  #    IC codes yet -- for the client given (a jump too, CM32) or, with none,
  #    the deployment's own. See .interco_v2_migrar().
  if (!.interco_v2_tiene_codigos(out)) {
    migrado <- .interco_v2_migrar(if (dado) client_id else NULL)
    if (!is.null(migrado)) out <- migrado
  }
  if (!is.list(out) || is.null(out$companies)) return(.empty_interco_v2())

  out$ar_prefix <- out$ar_prefix %||% "C"
  out$ap_prefix <- out$ap_prefix %||% "P"
  # rfcs: named character vector full_code → RFC (e.g. c("C1027" = "NCS060103RF4"))
  # Absent in registries written before this field existed → default to empty.
  if (is.null(out$rfcs)) out$rfcs <- character()
  out
}

# Three-way merge of the IC registry (CM12c). `nuevo` is what the session
# saves, `base` what it started from, `fresco` what S3 holds now. Per company
# and side (ar/ap), the codes the session added or removed against base are
# applied to S3's; prefixes and RFCs it changed win; everything else stays
# as on S3 (another session's work is kept). A company it dropped against
# base is dropped. Pure: no I/O.
interco_v2_rebase <- function(nuevo, base, fresco) {
  base   <- if (is.list(base))   base   else .empty_interco_v2()
  fresco <- if (is.list(fresco)) fresco else .empty_interco_v2()
  fresco$ar_prefix <- fresco$ar_prefix %||% "C"   # as load_interco_v2() fills them
  fresco$ap_prefix <- fresco$ap_prefix %||% "P"
  out <- fresco
  for (p in c("ar_prefix", "ap_prefix"))
    if (!identical(nuevo[[p]], base[[p]])) out[[p]] <- nuevo[[p]]
  r_n <- nuevo$rfcs %||% character(); r_b <- base$rfcs %||% character(); r_f <- fresco$rfcs %||% character()
  quitadas  <- setdiff(names(r_b), names(r_n))
  cambiadas <- names(r_n)[!vapply(names(r_n), function(k) identical(unname(r_n[k]), unname(r_b[k])), logical(1))]
  r_f <- r_f[!names(r_f) %in% quitadas]
  r_f[cambiadas] <- r_n[cambiadas]
  out$rfcs <- r_f
  sin <- setdiff(names(base$companies), names(nuevo$companies))
  comp <- list()
  for (ini in setdiff(union(names(fresco$companies), names(nuevo$companies)), sin)) {
    n <- nuevo$companies[[ini]]; b <- base$companies[[ini]]; f <- fresco$companies[[ini]]
    if (is.null(n)) { comp[[ini]] <- f; next }
    lado <- function(s) {
      nn <- n[[s]] %||% character(); bb <- b[[s]] %||% character(); ff <- f[[s]] %||% character()
      unique(c(setdiff(ff, setdiff(bb, nn)), setdiff(nn, bb)))
    }
    x <- if (is.list(f)) f else list()
    x$ar <- lado("ar"); x$ap <- lado("ap")
    comp[[ini]] <- x
  }
  out$companies <- comp
  out
}

# base: the registry the caller started from. With it, the change is merged
# onto S3's current registry (strict read) by interco_v2_rebase(), so another
# session's codes saved since are kept (CM12c). Returns what was written.
save_interco_v2 <- function(registry, client_id = NULL, base = NULL) {
  # AWS1b: with `base`, the re-read, the rebase and the write are one operation
  # (If-Match of that re-read); without it the registry goes up as before AWS1.
  if (!is.null(base)) {
    cerrar <- get0("s3_op_abrir", mode = "function", ifnotfound = function() function() invisible(NULL))()
    on.exit(cerrar(), add = TRUE)
    fresco <- .s3_leer_para_escribir(S3_KEYS$interco_v2, client_id)
    registry <- interco_v2_rebase(registry, base, fresco)
  }
  .s3_write(registry, S3_KEYS$interco_v2, client_id = client_id)
  # The cross-session cache, per client. (.s3_write() above already dropped
  # this client's preload entry, so the next read goes to S3. The bare-key
  # assign that was here, CM32, put the registry under "interco_v2.rds" with
  # no client -- a key no reader asks for, shared by every client.)
  if (exists(".cache_set", mode = "function")) .cache_set("interco_v2", registry, client_id)
  message(sprintf("[IC] save_interco_v2 — S3 write OK (%d companies)",
                  length(registry$companies %||% list())))
  invisible(registry)
}
# ── Pagar Hoy — staged payment queue ──────────────────────────────────────────

.schema_pagar_hoy <- function() tibble(
  id           = character(),
  ledger       = character(),   # "AP" or "AR"
  Empresa      = character(),
  Moneda       = character(),
  Documento    = character(),
  Parte        = character(),
  Codigo       = character(),
  tipo_item    = character(),   # "factura" (default) | "abono"
  Importe      = numeric(),
  FechaVenc    = as.Date(character()),
  staged_by    = character(),
  staged_at    = as.POSIXct(character()),
  status       = character(),   # "pending" | "confirmed" | "cancelled"
  provision_id = character(),   # FK to pasivos_provisions; NA for non-provision items
  liability_id = character(),   # FK to pasivos_liabilities; NA for non-provision items
  source       = character(),   # "manual" | "provision" | an erp_type key (e.g. "sap_b1_service_layer");
                                 # NA/blank treated as SAP_B1_ERP_TYPE (see load_pagar_hoy() etc.) --
                                 # historical rows may still literally say "sap"
  confirmed_at = as.POSIXct(character()),
  fecha_factura = as.Date(character()),  # the invoice's posting date (agenda_filas_factura())
  saldo_erp_ref = numeric(),             # abono rows: what the ERP owed when sent (abonos etapa 1)
  parcialidad   = as.Date(character())   # the installment's original due date (.parcialidad_filas()); NA = the whole invoice
)

load_pagar_hoy <- function(client_id = NULL) {
  df <- .normalize(.s3_read_with(S3_KEYS$pagar_hoy, client_id = client_id), .schema_pagar_hoy)
  df$status[is.na(df$status) | !nzchar(trimws(df$status))] <- "pending"
  df$source[is.na(df$source) | !nzchar(trimws(df$source %||% ""))] <- SAP_B1_ERP_TYPE
  dplyr::filter(df, status %in% c("pending", "confirmed", "cancelled"))
}

# ── Agenda state is per client, and lives in S3 ───────────────────────────────
# Until 2026-10-31 the shared-agenda flag and a copy of the agenda lived in one
# process-global slot (.GlobalEnv$.agenda_sync), shared by EVERY client served
# by the process. One client with sync off switched it off for all, so a
# "Vaciar agenda" in networks went to a per-user file and never touched the
# shared one; and the in-memory copy could be another client's agenda or an
# old one, then written back (two processes against one bucket -- shinyapps.io
# plus a local production run -- each wrote its own stale copy). Now the flag
# is read from that client's agenda_sync_config.rds, and every write that
# passes `base` is rebased on what S3 holds right now.

# TRUE when this client's shared agenda is on. Live read: the toggle may have
# changed in another process.
agenda_sync_activa <- function(client_id) {
  cid <- tolower(trimws(client_id %||% ""))
  if (!nzchar(cid)) return(FALSE)
  # Strict (review CM10/C1): a failed read used to mean "sync off", and the
  # save then went to a per-user file nobody else sees. It stop()s instead;
  # only a config S3 says does not exist means off.
  df <- .normalize(.s3_leer_para_escribir(S3_KEYS$agenda_sync_config, cid),
                   .schema_agenda_sync_config)
  nrow(df) > 0 && isTRUE(df$is_enabled[1])
}

# Fresh read of the file a save would write, bypassing the read caches.
.pagar_hoy_vivo <- function(sync_on, username, client_id) {
  key <- if (sync_on) S3_KEYS$pagar_hoy_sync
         else if (nzchar(username %||% "")) s3_key_pagar_hoy_user(username)
         else S3_KEYS$pagar_hoy
  # Strict: a failed read stop()s instead of rebasing a save on an empty agenda.
  df <- .normalize(.s3_leer_para_escribir(key, client_id), .schema_pagar_hoy)
  # Same normalisation as load_pagar_hoy*(): a fresh read must look like a load.
  df$status[is.na(df$status) | !nzchar(trimws(df$status))] <- "pending"
  df$source[is.na(df$source) | !nzchar(trimws(df$source %||% ""))] <- SAP_B1_ERP_TYPE
  dplyr::filter(df, status %in% c("pending", "confirmed", "cancelled"))
}

# Row identity: id, or the business key for rows without one.
.ph_clave <- function(df) {
  if (!nrow(df)) return(character())
  sin_id <- is.na(df$id) | !nzchar(df$id %||% "")
  ifelse(sin_id, paste("k", df$ledger, df$Empresa, df$Moneda, df$Documento, sep = "|"), df$id)
}
.ph_firma <- function(df) {
  if (!nrow(df)) return(character())
  do.call(paste, c(lapply(df, function(x) as.character(x)), sep = "\x1f"))
}

# Three-way merge. `nuevo` is what this session wants, `base` what it started
# from, `fresco` what S3 holds now (other sessions' work included):
#   - rows this session added or changed: its version wins;
#   - rows it removed: stay removed;
#   - rows it left untouched: S3's current version, or gone if someone
#     else removed them;
#   - rows someone else added: kept.
rebase_pagar_hoy <- function(nuevo, base, fresco) {
  nuevo  <- .normalize(nuevo,  .schema_pagar_hoy)
  base   <- .normalize(base,   .schema_pagar_hoy)
  fresco <- .normalize(fresco, .schema_pagar_hoy)
  kn <- .ph_clave(nuevo); kb <- .ph_clave(base); kf <- .ph_clave(fresco)
  firma_base <- setNames(.ph_firma(base), kb)
  intacta <- kn %in% kb & .ph_firma(nuevo) == unname(firma_base[kn])
  intacta[is.na(intacta)] <- FALSE
  mias     <- nuevo[!intacta, , drop = FALSE]
  vigentes <- fresco[kf %in% kn[intacta], , drop = FALSE]
  ajenas   <- fresco[!(kf %in% kb) & !(kf %in% kn), , drop = FALSE]
  out <- dplyr::bind_rows(mias, vigentes, ajenas)
  # Two sessions staging the same invoice: keep one row, this session's first.
  # Importe is part of the key: Agenda legitimately holds two amounts of one
  # invoice (ledger_module.R stages with Importe in its upsert key), and both
  # must survive (review CM10/C3).
  # Two installments of one invoice with the same amount are two rows.
  negocio <- paste(out$ledger, out$Empresa, out$Moneda, out$Documento, out$tipo_item,
                   sprintf("%.2f", round(as.numeric(out$Importe), 2)),
                   ifelse(is.na(out$parcialidad), "", format(out$parcialidad)), sep = "|")
  out[!duplicated(negocio) | is.na(out$Documento), , drop = FALSE]
}

# T138 P7 (defense in depth; the first door is requisicion_ligar_provision):
# stop()s, writing nothing, when `norm` brings into the Agenda a provision
# whose requisition needs an approval it does not have (por aprobar,
# devuelta or rechazada). "Brings in" = its provision_id is in neither the
# session's base nor S3's current Agenda (read only when there is a
# candidate). A failed read of the requisitions stops the save (fail
# closed). Without Requisiciones loaded (a script, a fixture of the Agenda
# alone) there is no requisition to check.
.agenda_exigir_aprobadas <- function(norm, base, fresco, sync_on, username, client_id) {
  pid <- norm$provision_id
  pid <- unique(pid[!is.na(pid) & nzchar(pid)])
  if (!length(pid) || !exists("REQ_KEYS") || !exists("requisiciones_aprobacion_en", mode = "function"))
    return(invisible(TRUE))
  if (is.null(fresco)) fresco <- .pagar_hoy_vivo(sync_on, username, client_id)
  previas <- c(if (is.data.frame(base)) base$provision_id, if (is.data.frame(fresco)) fresco$provision_id)
  pid <- setdiff(pid, previas)
  if (!length(pid)) return(invisible(TRUE))
  reqs <- leer_tabla_para_escribir(REQ_KEYS$requisiciones, client_id, .REQ_SCHEMAS$requisiciones)
  r <- reqs[!is.na(reqs$provision_id) & reqs$provision_id %in% pid & is.na(reqs$papelera_en), , drop = FALSE]
  if (!nrow(r)) return(invisible(TRUE))
  ap <- requisiciones_aprobacion_en(
    r, leer_tabla_para_escribir(REQ_KEYS$aprobaciones, client_id, .REQ_SCHEMAS$aprobaciones), .req_config(client_id))
  malas <- r$folio[!is.na(ap) & ap != "aprobada"]
  if (length(malas))
    stop(structure(class = c("req_error", "error", "condition"), list(
      message = tr("requisiciones.error.agenda_no_aprobada", folios = paste(malas, collapse = ", ")),
      call = NULL, clave = "requisiciones.error.agenda_no_aprobada")))
  invisible(TRUE)
}

# `base`: the table this session derived `df` from (usually its
# pagar_hoy_db()). With it the write is rebased on S3's current content;
# without it the write replaces the file (old behaviour, last writer wins).
# evento (T72-F): the write's log entry (evento_parte_de() from Confirmar); without it
# every .s3_write() below is exactly the one before.
save_pagar_hoy <- function(df, username = NULL, client_id = NULL, base = NULL, evento = NULL) {
  sync_on <- agenda_sync_activa(client_id)
  por_usuario <- !sync_on && !is.null(username) && nzchar(username %||% "")
  # `evento` passed on: this is the save's own write, a wrapper like
  # save_pagar_hoy() itself (T72: its inner calls are not event debt).
  .ph_guardar_agenda <- function(evento = NULL) {
    nuevo <- df; fresco <- NULL
    if (!is.null(base)) {
      fresco <- .pagar_hoy_vivo(sync_on, username, client_id)
      nuevo <- rebase_pagar_hoy(nuevo, base, fresco)
    }
    norm <- .normalize(nuevo, .schema_pagar_hoy)
    # T138 P7: a provision that ENTERS the Agenda now must not belong to a
    # requisition waiting for (or refused) an approval. Rows already there
    # (confirming, archiving, rewriting) are never checked.
    .agenda_exigir_aprobadas(norm, base, fresco, sync_on, username, client_id)
    key <- if (sync_on) S3_KEYS$pagar_hoy_sync
           else if (por_usuario) s3_key_pagar_hoy_user(username)
           else S3_KEYS$pagar_hoy   # legacy fallback: shared file (callers without a username)
    if (is.null(evento)) .s3_write(norm, key, client_id = client_id)
    else .s3_write(norm, key, client_id = client_id, evento = evento)
    norm
  }
  # PERF11: with `base`, the re-read, the rebase and the write are ONE write
  # operation (AWS1b's (a)): the re-read goes to S3 (with its HEAD), never to
  # the session's read-ahead, and someone else's save between it and the PUT
  # is a 412 that save_pagar_hoy_with_retry() reads again for. Without `base`
  # the write replaces the file, as always.
  norm <- if (!is.null(base) && is.function(get0("s3_en_escritura", mode = "function")))
    s3_en_escritura(function() .ph_guardar_agenda(evento = evento)) else .ph_guardar_agenda(evento = evento)
  if (sync_on || por_usuario) {
    if (exists("bump_sync_version", mode = "function")) bump_sync_version("pagar_hoy_db", client_id = client_id)
  } else if (exists(".cache_set", mode = "function")) .cache_set("pagar_hoy", norm, client_id)
  invisible(norm)   # what was written (after the rebase): callers show this
}

# found 2026-08-05: pagar_hoy_module.R's AP/AR confirm handlers called
# save_pagar_hoy() with no error handling at all, unlike the bancos_confirmados
# write one step earlier in the same handlers (which already has its own
# tryCatch). A transient failure here (a flaky connection during the S3 PUT is
# exactly the reported case) aborted the observer uncaught: bancos_confirmados
# had already been written (so the action IS "confirmed" somewhere), but the
# item was never durably cleared from Agenda (S3 unchanged, even though the
# session's own in-memory reactiveVal had already optimistically updated one
# line earlier -- so the acting user saw nothing wrong), and log_action() --
# further down the same unprotected path -- never ran, so it never appeared
# in Actividad either. One root cause, both symptoms.
#
# Fix: a small synchronous retry, not a later::later()-deferred one like
# log_action()'s own flush queue. That fire-and-forget pattern is right for
# an audit entry nobody is blocked waiting on, but this call's caller needs a
# definitive yes/no before deciding whether to log success, activate abonos,
# or show an error -- a deferred retry would let the observer sail past that
# decision point still not knowing the outcome. Every S3 call in this app
# already blocks its calling process synchronously (this codebase's existing,
# accepted model, not something this function newly introduces) -- a couple
# of retry attempts a fraction of a second apart is a small, bounded extension
# of that same trade-off, not a new architectural risk, and it targets exactly
# the short-blip case a "wifi isn't always great" report describes.
save_pagar_hoy_with_retry <- function(df, username = NULL, client_id = NULL,
                                      max_attempts = 3, retry_delay = 0.5, base = NULL, evento = NULL) {
  last_err <- NULL
  for (attempt in seq_len(max_attempts)) {
    escrito <- NULL
    ok <- tryCatch({
      # `base` only when given: a call without it stays the exact call it was.
      # T72-F: an attempt that fails writes nothing, so it logs nothing; only
      # the attempt that wrote leaves the event's entry.
      escrito <- if (is.null(base) && is.null(evento))
        save_pagar_hoy(df, username = username, client_id = client_id)
      else if (is.null(evento))
        save_pagar_hoy(df, username = username, client_id = client_id, base = base)
      else
        save_pagar_hoy(df, username = username, client_id = client_id, base = base, evento = evento)
      TRUE
    }, error = function(e) { last_err <<- e; FALSE })
    if (ok) return(list(ok = TRUE, error = NULL, attempts = attempt, data = escrito))
    if (attempt < max_attempts) Sys.sleep(retry_delay)
  }
  list(ok = FALSE, error = last_err, attempts = max_attempts)
}

# Generic version of the retry above, for any S3 save call whose caller needs
# a definitive yes/no before deciding what to show/log -- not a fire-and-
# forget log_action()-style queue. See save_pagar_hoy_with_retry()'s own
# comment for the retry-vs-defer rationale; identical here, just not tied to
# one specific save function. Added 2026-09-03 to close the same
# silent-write-failure/dishonest-log bug class already fixed for
# .save_moves_deferred() (ledger_module.R), in the Calendario/Search modal's
# sibling actions: tagging and deleting an invoice.
s3_save_with_retry <- function(save_fn, max_attempts = 3, retry_delay = 0.5) {
  last_err <- NULL
  for (attempt in seq_len(max_attempts)) {
    ok <- tryCatch({ save_fn(); TRUE }, error = function(e) { last_err <<- e; FALSE })
    if (ok) return(list(ok = TRUE, error = NULL, attempts = attempt))
    if (attempt < max_attempts) Sys.sleep(retry_delay)
  }
  list(ok = FALSE, error = last_err, attempts = max_attempts)
}

# ── Per-user agenda helpers (sync OFF) ────────────────────────────────────────

s3_key_pagar_hoy_user <- function(username) {
  paste0("pagar_hoy_user_", tolower(trimws(username)), ".rds")
}

load_pagar_hoy_user <- function(username, client_id = NULL) {
  df <- .normalize(.s3_read_with(s3_key_pagar_hoy_user(username), client_id = client_id),
                   .schema_pagar_hoy)
  df$status[is.na(df$status) | !nzchar(trimws(df$status))] <- "pending"
  df$source[is.na(df$source) | !nzchar(trimws(df$source %||% ""))] <- SAP_B1_ERP_TYPE
  dplyr::filter(df, status %in% c("pending", "confirmed", "cancelled"))
}

save_pagar_hoy_user <- function(df, username, client_id = NULL) {
  norm <- .normalize(df, .schema_pagar_hoy)
  .s3_write(norm, s3_key_pagar_hoy_user(username), client_id = client_id)
  invisible(TRUE)
}

# ── Shared sync agenda helpers (sync ON) ──────────────────────────────────────

load_pagar_hoy_sync <- function(client_id = NULL) {
  df <- .normalize(.s3_read_with(S3_KEYS$pagar_hoy_sync, client_id = client_id), .schema_pagar_hoy)
  df$status[is.na(df$status) | !nzchar(trimws(df$status))] <- "pending"
  df$source[is.na(df$source) | !nzchar(trimws(df$source %||% ""))] <- SAP_B1_ERP_TYPE
  dplyr::filter(df, status %in% c("pending", "confirmed", "cancelled"))
}

save_pagar_hoy_sync <- function(df, client_id = NULL) {
  norm <- .normalize(df, .schema_pagar_hoy)
  .s3_write(norm, S3_KEYS$pagar_hoy_sync, client_id = client_id)
  invisible(TRUE)
}

# ── Saldos de apertura (opening balances) persistence ─────────────────────────
# Stored per-user always (each user has their own cash-position baseline).
# S3 key: saldos_apertura_user_<username>.rds inside the client prefix.

s3_key_saldos_apertura_user <- function(username) {
  paste0("saldos_apertura_user_", tolower(trimws(username)), ".rds")
}

load_saldos_apertura_user <- function(username, client_id = NULL) {
  obj <- tryCatch(
    .s3_read_with(s3_key_saldos_apertura_user(username), client_id = client_id),
    error = function(e) NULL)
  if (!is.list(obj)) return(list())
  obj
}

# estricto (T171 H2): from modificar_saldos_apertura_user() -- the error
# reaches the caller as it came (a 412 is retried there) instead of FALSE.
# The app saves only through modificar_saldos_apertura_user() now.
save_saldos_apertura_user <- function(sa, username, client_id = NULL, estricto = FALSE) {
  if (!is.list(sa)) return(invisible(FALSE))
  invisible(tryCatch({
    .s3_write(sa, s3_key_saldos_apertura_user(username), client_id = client_id)
    TRUE
  }, error = function(e) {
    if (isTRUE(estricto)) stop(e)
    message("[AGENDA] saldos_apertura save failed for '", username, "': ", e$message)
    FALSE
  }))
}

# T171 H2: the user's opening balances changed on S3's list as it is now. The
# list is written whole and the net only checks tables: a failed read used to
# load as list(), and the next edit wrote that one cell over all of the user's
# balances. Now `cambio(sa)` runs on a strict re-read; a failed read stop()s
# and nothing is written. Gives the list written (or S3's, if unchanged).
# The write is still save_saldos_apertura_user()'s one (its T72 debt; the
# callers log the action with log_action()).
modificar_saldos_apertura_user <- function(username, client_id, cambio) {
  key <- s3_key_saldos_apertura_user(username)
  en_escritura <- get0("s3_en_escritura", mode = "function", ifnotfound = function(f) f())
  en_escritura(function() {
    fresco <- .s3_leer_para_escribir(key, client_id)
    if (!is.list(fresco)) fresco <- list()
    nuevo <- cambio(fresco)
    if (identical(nuevo, fresco)) return(invisible(fresco))
    save_saldos_apertura_user(nuevo, username, client_id = client_id, estricto = TRUE)
    invisible(nuevo)
  })
}

# ── Agenda sync configuration ─────────────────────────────────────────────────

.schema_agenda_sync_config <- function() tibble::tibble(
  is_enabled = logical(),
  enabled_by = character(),
  enabled_at = as.POSIXct(character())
)

load_agenda_sync_config <- function(client_id = NULL) {
  df <- .normalize(.s3_read_with(S3_KEYS$agenda_sync_config, client_id = client_id),
                   .schema_agenda_sync_config)
  if (!nrow(df)) return(list(is_enabled = FALSE, enabled_by = NA_character_,
                             enabled_at = NA, .missing = TRUE))
  list(is_enabled = isTRUE(df$is_enabled[1]),
       enabled_by = df$enabled_by[1],
       enabled_at = df$enabled_at[1],
       .missing   = FALSE)
}

# Strict variant (CM34a), for the reads that decide whether to WRITE the
# Agenda (login and client switch). load_agenda_sync_config() above turns a
# failed read into .missing = TRUE, and at login .missing ran the first-run
# migration: the legacy pagar_hoy.rds (or nothing) written over the shared
# Agenda. Here only S3 saying "no such file" is .missing; a failed read
# stop()s. The display in Ajustes → Sincro keeps the lenient one.
leer_agenda_sync_config_estricta <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id))
    stop("leer_agenda_sync_config_estricta: sin client_id", call. = FALSE)
  x <- .s3_leer_para_escribir(S3_KEYS$agenda_sync_config, client_id)   # NULL = does not exist
  if (is.null(x)) return(list(is_enabled = FALSE, .missing = TRUE))
  df <- .normalize(x, .schema_agenda_sync_config)
  if (!nrow(df)) return(list(is_enabled = FALSE, .missing = TRUE))
  list(is_enabled = isTRUE(df$is_enabled[1]), .missing = FALSE)
}

save_agenda_sync_config <- function(is_enabled, enabled_by, client_id = NULL) {
  df <- tibble::tibble(
    is_enabled = isTRUE(is_enabled),
    enabled_by = as.character(enabled_by %||% "unknown"),
    enabled_at = Sys.time()
  )
  .s3_write(df, S3_KEYS$agenda_sync_config, client_id = client_id)
  invisible(TRUE)
}

# ── Add or update rows. ────────────────────────────────────────────────────────
# keys defaults to business key (Empresa+Moneda+Documento+ledger) for SAP rows.
# Pass keys = "id" for manual entries to avoid replacing entries that share a
# Documento but are different invoices (e.g. two manual entries for the same vendor).
# A row with parcialidad (one installment of an invoice, .parcialidad_filas())
# replaces only that installment's row: sending the 01-17 installment never
# takes the 12-17 one out of the Agenda. A row without it, as before.
upsert_pagar_hoy <- function(db, new_rows,
                             keys = c("ledger", "Empresa", "Moneda", "Documento")) {
  if (!nrow(new_rows)) return(db)
  parc <- if ("parcialidad" %in% names(new_rows)) !is.na(.agenda_parcialidad(new_rows$parcialidad))
          else rep(FALSE, nrow(new_rows))
  if (!any(parc) || "id" %in% keys) {
    db <- dplyr::anti_join(db, new_rows, by = keys)
  } else {
    new_rows$parcialidad <- .agenda_parcialidad(new_rows$parcialidad)
    db$parcialidad <- if ("parcialidad" %in% names(db)) .agenda_parcialidad(db$parcialidad)
                      else as.Date(rep(NA_character_, nrow(db)))
    db <- dplyr::anti_join(db, new_rows[!parc, , drop = FALSE], by = keys)
    db <- dplyr::anti_join(db, new_rows[parc, , drop = FALSE], by = c(keys, "parcialidad"))
  }
  dplyr::bind_rows(db, new_rows)
}

# An installment's date as Date, whatever it came as (Date, "YYYY-MM-DD",
# "" or NA from a payload): "" and unreadable are NA.
.agenda_parcialidad <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  x[is.na(x) | !nzchar(trimws(x))] <- NA_character_
  d <- tryCatch(as.Date(x), error = function(e) NULL)
  if (is.null(d) || length(d) != length(x)) as.Date(rep(NA_character_, length(x))) else d
}

# ── The Agenda row of a ledger invoice ────────────────────────────────────────
# Luis (2026-11-04): confirming a payment in the Agenda ALWAYS closes its
# invoice -- paid and locked, never sendable again. Every path that sends an
# ERP invoice (Vencidos, lupa, the day, Intercompany, the Mapa IC) builds its
# rows here, so the row carries the invoice's own identity: Empresa,
# Documento, Moneda and its posting date (fecha_factura), which the ERP never
# changes when the balance moves. The confirmation copies it and
# compute_confirmed_flags() closes the invoice on it.
#
# facturas: rows of the ledger as build_ledger_df() returns them (Empresa,
# Moneda, Documento, Parte, Codigo, Importe or "Saldo vencido", FechaEff or
# "Fecha de vencimiento", "Fecha de contabilizacion", source, confirmed),
# with a `ledger` column or the ledger argument. importe: what is paid, one
# per row; by default the invoice's balance.
# Refused, on the server whatever the view showed: invoices already confirmed
# (their `confirmed` flag, and again against `confirmaciones` when passed),
# rows without Documento, provisions and HopDesk-generated rows (manual and
# provisions have their own paths). attr(, "rechazadas") lists the Documento
# of the confirmed ones, for the caller to say so.
agenda_filas_factura <- function(facturas, usuario, ledger = NULL, importe = NULL,
                                 confirmaciones = NULL) {
  vacia <- .schema_pagar_hoy()
  attr(vacia, "rechazadas") <- character()
  if (!is.data.frame(facturas) || !nrow(facturas)) return(vacia)
  f <- as.data.frame(facturas, stringsAsFactors = FALSE)
  col <- function(n, def = NA) if (n %in% names(f)) f[[n]] else rep(def, nrow(f))
  led <- toupper(as.character(ledger %||% col("ledger")))
  led <- rep_len(led, nrow(f))
  imp <- if (!is.null(importe)) as.numeric(importe)
         else if ("Importe" %in% names(f)) abs(as.numeric(f$Importe))
         else abs(as.numeric(col("Saldo vencido")))
  venc <- if ("FechaEff" %in% names(f)) f$FechaEff else col("Fecha de vencimiento")
  src  <- as.character(col("source", SAP_B1_ERP_TYPE))
  src[is.na(src) | !nzchar(src)] <- SAP_B1_ERP_TYPE

  confirmada <- col("confirmed", FALSE) %in% TRUE
  if (!is.null(confirmaciones) && is.data.frame(confirmaciones) && nrow(confirmaciones))
    for (l in unique(led)) {
      i <- which(led == l)
      g <- f[i, , drop = FALSE]
      g$confirmed <- FALSE
      if (!"source" %in% names(g)) g$source <- src[i]
      confirmada[i] <- confirmada[i] | (compute_confirmed_flags(g, l, confirmaciones, NULL)$confirmed %in% TRUE)
    }
  doc <- trimws(as.character(col("Documento", "")))
  ok  <- !is.na(doc) & nzchar(doc) & is_erp_sourced(src) & !confirmada & led %in% c("AP", "AR")

  out <- tibble::tibble(
    id            = vapply(seq_len(sum(ok)), function(x) uuid::UUIDgenerate(), character(1)),
    ledger        = led[ok],
    Empresa       = as.character(col("Empresa"))[ok],
    Moneda        = as.character(col("Moneda"))[ok],
    Documento     = doc[ok],
    Parte         = as.character(col("Parte"))[ok],
    Codigo        = trimws(dplyr::coalesce(as.character(col("Codigo")), ""))[ok],
    tipo_item     = "factura",
    Importe       = imp[ok],
    FechaVenc     = as.Date(venc)[ok],
    staged_by     = as.character(usuario %||% ""),
    staged_at     = Sys.time(),
    status        = "pending",
    provision_id  = NA_character_,
    liability_id  = NA_character_,
    source        = src[ok],
    confirmed_at  = as.POSIXct(NA),
    fecha_factura = as.Date(col("Fecha de contabilización"))[ok],
    # its installment, when the invoice has several (.parcialidad_filas()):
    # the Agenda, the move of its date and its confirmation reach that one only
    parcialidad   = (function(p) if (inherits(p, "Date")) p else
                       as.Date(ifelse(is.na(p) | !nzchar(trimws(as.character(p))), NA_character_, as.character(p)),
                               optional = TRUE))(col("parcialidad"))[ok]
  )
  attr(out, "rechazadas") <- doc[confirmada & !is.na(doc) & nzchar(doc)]
  out
}

# Sync-aware load: reads from the correct source depending on sync state.
# Used as a fallback when the in-memory reactiveVal hasn't been populated yet
# (e.g., item added via Agregar before Phase 2 finishes loading).
# A failed read stop()s, never comes back as an empty agenda: every caller
# wraps this in tryCatch(..., error = NULL) %||% <its session copy>, and
# then saves the WHOLE table. Returning an empty table on error (as this did
# in A2 until review CM10/B1, 2026-11-01) skipped that fallback, so one
# transient S3 failure while confirming saved the shared agenda with 0 rows.
# Reads are strict (.pagar_hoy_vivo): only a file S3 says does not exist
# reads as empty.
safe_load_pagar_hoy <- function(username = NULL, client_id = NULL) {
  sync_on <- agenda_sync_activa(client_id)          # stop()s on a failed read too
  user    <- if (!is.null(username) && nzchar(username %||% "")) username else NULL
  .pagar_hoy_vivo(sync_on, user, client_id)
}

# Remove specific invoices from the queue entirely
unstage_pagar_hoy <- function(db, keys_df,
                              keys = c("ledger", "Empresa", "Moneda", "Documento")) {
  if (!nrow(keys_df)) return(db)
  dplyr::anti_join(db, keys_df, by = keys)
}

# ── SAP data snapshots (outage resilience + rotation) ─────────────────────────
# After each successful SAP fetch, save a snapshot to S3 and rotate the two
# previous snapshots as emergency backups.
#
# Rotation order (newest → oldest):
#   current  → sap_snapshot_{AR|AP}.rds           (the one Phase 1 uses)
#   prev1    → sap_snapshot_{AR|AP}_prev1.rds      (one fetch back)
#   prev2    → sap_snapshot_{AR|AP}_prev2.rds      (two fetches back, oldest kept)
#
# Only the CURRENT snapshot ever feeds the calendar.  prev1/prev2 are S3-only
# safety copies in case a fetch produces bad data — they are never loaded
# automatically and never bleed into the live calendar.
#
# assign() after every .s3_write() restores the preload cache entry so the next
# session's Phase 1 gets a cache hit (~0 ms) instead of a live S3 read (~35 s).

save_sap_snapshot <- function(df, ledger, client_id = NULL) {
  ledger    <- toupper(ledger)
  cur_key   <- if (ledger == "AR") S3_KEYS_CRITICAL$sap_snap_ar else S3_KEYS_CRITICAL$sap_snap_ap

  # Derive backup key names from the current key:
  #   "sap_snapshot_AR.rds" → "sap_snapshot_AR_prev1.rds" / "_prev2.rds"
  prev1_key <- sub("\\.rds$", "_prev1.rds", cur_key)
  prev2_key <- sub("\\.rds$", "_prev2.rds", cur_key)

  # CRITICAL FIX (found 2026-08-27, after this exact bug reproduced "bad
  # data" reappearing multiple times despite earlier, narrower fixes to
  # .app_data_cache): the in-memory preload-cache side of this rotation used
  # to key by the BARE suffix ("sap_snapshot_AR.rds"), not the full
  # client-prefixed key. .s3_write() below always wrote to the correct
  # per-client S3 path, but this cache is what load_sap_snapshot() actually
  # reads back (see its own matching fix) -- SAP snapshot data is what Phase
  # 1 seeds the calendar with on every session, upstream of moves/
  # proveedores/everything else, so a bare-key collision here reads as
  # "everything is randomly wrong" exactly as reported, not something
  # obviously snapshot-shaped. Full-prefix keys, matching .s3_read_with()'s
  # own convention, isolate clients from each other correctly.
  cur_full   <- .s3_key(cur_key,   client_id = client_id)
  prev1_full <- .s3_key(prev1_key, client_id = client_id)
  prev2_full <- .s3_key(prev2_key, client_id = client_id)

  # ── Step 1: rotate prev1 → prev2 ────────────────────────────────────────────
  tryCatch({
    prev1_obj <- if (exists(prev1_full, envir = .s3_preload_cache, inherits = FALSE))
      .s3_preload_cache[[prev1_full]]
    else
      .s3_read_with(prev1_key, client_id = client_id)
    if (!is.null(prev1_obj)) {
      .s3_write(prev1_obj, prev2_key, client_id = client_id)
      assign(prev2_full, prev1_obj, envir = .s3_preload_cache)
      message(sprintf("[SNAP] %s prev1→prev2 rotated (saved_at=%s)",
                      ledger, format(prev1_obj$saved_at, "%d/%m %H:%M")))
    }
  }, error = function(e)
    message("[SNAP] ", ledger, " rotate prev1→prev2 FAILED: ", e$message))

  # ── Step 2: rotate current → prev1 ─────────────────────────────────────────
  tryCatch({
    cur_obj <- if (exists(cur_full, envir = .s3_preload_cache, inherits = FALSE))
      .s3_preload_cache[[cur_full]]
    else
      .s3_read_with(cur_key, client_id = client_id)
    if (!is.null(cur_obj)) {
      .s3_write(cur_obj, prev1_key, client_id = client_id)
      assign(prev1_full, cur_obj, envir = .s3_preload_cache)
      message(sprintf("[SNAP] %s cur→prev1 rotated (saved_at=%s)",
                      ledger, format(cur_obj$saved_at, "%d/%m %H:%M")))
    }
  }, error = function(e)
    message("[SNAP] ", ledger, " rotate cur→prev1 FAILED: ", e$message))

  # ── Step 3: write new snapshot as current ───────────────────────────────────
  obj <- list(data = df, saved_at = Sys.time())
  # T103 C6: a failed write used to be only a warning, followed by the cache
  # assign and "snapshot saved" below -- a failure that read as a success.
  # Now it stops with a classed error (foto_no_guardada), and the cache keeps
  # nothing that S3 does not hold. fetch_all_companies() turns it into the
  # app's visible notice, or the script's exit != 0.
  error_guardar <- tryCatch({ .s3_write(obj, cur_key, client_id = client_id); NULL },
                            error = function(e) e)
  if (!is.null(error_guardar)) {
    message("[SNAP] ", ledger, " snapshot NOT saved: ", conditionMessage(error_guardar))
    stop(structure(class = c("foto_no_guardada", "error", "condition"),
                   list(message = sprintf("%s snapshot not saved: %s", ledger, conditionMessage(error_guardar)),
                        call = NULL, ledger = ledger)))
  }
  # Restore preload cache after .s3_write() cleared it (see comment above).
  assign(cur_full, obj, envir = .s3_preload_cache)
  message(sprintf("[SNAP] %s snapshot saved (%d rows, saved_at=%s) — prev1/prev2 rotated",
                  ledger, nrow(df), format(obj$saved_at, "%H:%M:%S")))
  invisible(obj)
}

# CRITICAL FIX (found 2026-08-27): this had NO client_id parameter at all --
# every call read via .s3_read(key), a bare (non-client-prefixed) key that
# (a) resolves its S3 read against Sys.getenv("CLIENT_ID"), always
# "hd-admin" in this shared deployment, and (b) checks/caches
# .s3_preload_cache under that same bare key, so ANY client's session that
# populated it first would silently serve ITS AR/AP data to every other
# client's session calling load_sap_snapshot() afterward in the same
# process. This function seeds Phase 1's sap_data() on every session --
# upstream of moves/proveedores/everything else built on top of it -- so
# this one bug reads as "unrelated, seemingly-random bad data" everywhere
# downstream, not as an obviously snapshot-shaped problem. Fixed by adding
# client_id and routing through .s3_read_with() (full-prefix keys), the
# same fix already applied to save_sap_snapshot()'s own cache-restore calls.
load_sap_snapshot <- function(ledger, client_id = NULL) {
  key      <- if (toupper(ledger) == "AR") S3_KEYS_CRITICAL$sap_snap_ar else S3_KEYS_CRITICAL$sap_snap_ap
  full_key <- .s3_key(key, client_id = client_id)
  cached   <- exists(full_key, envir = .s3_preload_cache, inherits = FALSE)
  t0_snap  <- proc.time()
  obj      <- .s3_read_with(key, client_id = client_id)
  elapsed  <- round((proc.time() - t0_snap)[["elapsed"]], 2)
  if (is.null(obj) || !is.list(obj)) {
    message(sprintf("[SNAP] %s — NULL (%s, %.2fs)", toupper(ledger),
                    if (cached) "cache-hit/NULL" else "live-miss/NULL", elapsed))
    return(NULL)
  }
  rows <- if (!is.null(obj$data)) nrow(obj$data) else 0L
  message(sprintf("[SNAP] %s — %d rows  %.2fs  [%s]  saved_at=%s",
                  toupper(ledger), rows, elapsed,
                  if (cached) "cache-hit" else "LIVE S3 READ",
                  format(obj$saved_at, "%d/%m %H:%M")))
  list(data = obj$data, saved_at = obj$saved_at)
}

# ── Conciliación — permanent payment ledger ────────────────────────────────────

.schema_conciliacion <- function() tibble(
  id                   = character(),
  tipo                 = character(),   # "pago" | "cobro"
  Empresa              = character(),
  Parte                = character(),
  Documento            = character(),
  Moneda               = character(),
  Importe              = numeric(),
  comision             = numeric(),
  FechaPago            = as.Date(character()),
  FechaContabilizacion = as.Date(character()),
  FechaVencimiento     = as.Date(character()),
  cuenta_id            = character(),
  notas                = character(),
  created_by           = character(),
  created_at           = as.POSIXct(character())
)

load_conciliacion <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$conciliacion, client_id = client_id), .schema_conciliacion)
}

# T171 H4 · PARA BORRAR: no caller left; writes the copy it is given whole,
# with no strict re-read. Deleting it also means its T72_DEUDA_EVENTO entry
# and its mention in test_confirmed_logic_stage_a.R.
save_conciliacion <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_conciliacion), S3_KEYS$conciliacion, client_id = client_id)
}

# ── Proveedores — supplier registry for Bajío file ────────────────────────────

# =============================================================================
# REPLACE the .schema_proveedores / load_proveedores / save_proveedores block
# in persistence.R with this version.
#
# Key changes vs old schema:
#   + alias      (char, max 15) — BanBajío catalog alias, the PPL key field
#   + medio_pago (char)         — "SPI" | "BCO"
#   + rfc        (char)         — RFC del beneficiario
# The old fields (codigo, tipo, banco_destino) are preserved for compatibility.
# =============================================================================

# ── Proveedores — supplier registry for BanBajío PPL file ────────────────────

.schema_proveedores <- function() tibble::tibble(
  id            = character(),
  Empresa       = character(),   # NCS / NTS / etc. (empty = all companies)
  codigo        = character(),   # SAP CardCode (future: link to AP invoices)
  nombre        = character(),   # Full legal name (max 40 chars for PPL)
  alias         = character(),   # BanBajío alias (max 15 chars) ← KEY FIELD
  clabe         = character(),   # 18-digit CLABE (SPI) or internal account (BCO)
  medio_pago    = character(),   # "SPI" | "BCO" | "SPD" | "TEF"
  rfc           = character(),   # RFC (used in SPEI concepto auto-match)
  tipo          = character(),   # legacy: "012" | "021" CECOBAN code
  banco_destino = character(),   # legacy: destination bank name
  activo        = logical(),
  no_cuenta    = character(),   # bank account number — dedup key
  banco        = character(),   # e.g. "012-BBVA BANCOMER"
  tipo_cuenta  = character(),   # e.g. "40"
  correo       = character(),   # comma-separated emails
  moneda       = character(),   # catalog currency code (MXN, USD...); rows saved before 9baa492b (2026-11-17) may say "Pesos"/"Dólares" -- readers normalize (.prov_moneda_mostrar, prov_moneda)
  tipo_relacion = character(),  # free text
  empresas     = character(),   # comma-separated: "NTS,NCS" etc.
  status       = character(),   # "completo" | "incompleto"
  fuente       = character(),   # "excel" | "manual"
  upload_batch = character(),   # UUID — import session identifier
  activo_hasta = character(),   # ISO date string or "indefinido"
  created_at   = character(),   # POSIXct as character for RDS portability
  updated_at   = character()
)

# Reads + normalizes proveedores.rds WITHOUT the active-only filter
# load_proveedores() applies below. In normal operation every row in this key
# already has activo==TRUE (the "Inactivar" UI flow moves a row OUT to
# proveedores_inactivos.rds the instant it's deactivated, never leaving it
# behind here) -- but any row that predates that split, or was ever written
# some other way with activo==FALSE still sitting in this key, must survive
# a resave. Any caller that reads-modifies-writes this whole table (e.g.
# rename_empresa_initials()) must use THIS, not load_proveedores(), or it
# silently and permanently drops such rows on every write (found 2026-08-27
# while investigating a "Sin proveedores activos" report).
.load_proveedores_raw <- function(client_id = NULL) {
  raw <- .s3_read_with(S3_KEYS$proveedores, client_id = client_id)
  df  <- .normalize(raw, .schema_proveedores)
  # Back-compat: if alias column is all NA, copy from nombre (trimmed to 15)
  if (nrow(df) > 0 && all(is.na(df$alias) | !nzchar(trimws(df$alias)))) {
    df$alias <- substr(toupper(trimws(df$nombre)), 1, 15)
  }
  # Back-compat: if medio_pago missing, default to SPI
  if (nrow(df) > 0 && all(is.na(df$medio_pago) | !nzchar(trimws(df$medio_pago)))) {
    df$medio_pago <- "SPI"
  }
  df
}

load_proveedores <- function(client_id = NULL) {
  .load_proveedores_raw(client_id = client_id) |> dplyr::filter(activo == TRUE)
}

# `base`: the session copy `df` was built from. With it, only this action's
# rows are applied on S3's catalog as it is now (CM09): a supplier another
# session added or edited meanwhile is kept, and so are legacy activo=FALSE
# rows that the session's active-only copy never had. Rows without a unique
# id cannot be rebased, so then the whole table is written, as before.
.proveedores_guardar <- function(df, key, client_id, base) {
  norm <- .normalize(df, .schema_proveedores)
  # CM29: never a company's earlier initials, translated AFTER the rebase
  # (base and norm are compared as they came; translating norm alone would
  # make every row look changed).
  tabla <- if (identical(key, S3_KEYS$proveedores_inactivos)) "proveedores_inactivos" else "proveedores"
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    base <- .normalize(base, .schema_proveedores)
    ids_ok <- function(d) !anyNA(d$id) && all(nzchar(d$id)) && !anyDuplicated(d$id)
    if (ids_ok(norm) && ids_ok(base))
      return(invisible(modificar_tabla(key, client_id, .schema_proveedores, function(fresco)
        iniciales_vigentes(rebase_por_id(norm, base, fresco, "id"), tabla, client_id))))
    message("[proveedores] rows without a unique id: whole-table save, no rebase")
  }
  .s3_write(iniciales_vigentes(norm, tabla, client_id), key, client_id = client_id)
}

save_proveedores <- function(df, client_id = NULL, base = NULL) {
  .proveedores_guardar(df, S3_KEYS$proveedores, client_id, base)
}

load_proveedores_inactivos <- function(client_id = NULL) {
  raw <- .s3_read_with(S3_KEYS$proveedores_inactivos, client_id = client_id)
  .normalize(raw, .schema_proveedores)
}

save_proveedores_inactivos <- function(df, client_id = NULL, base = NULL) {
  .proveedores_guardar(df, S3_KEYS$proveedores_inactivos, client_id, base)
}

# =============================================================================
# Parte → Alias override map
# Stores manual links between SAP Parte names and catalog aliases.
# Schema: Parte (chr), Empresa (chr — initials or "" for all), alias (chr),
#         linked_by (chr), linked_at (chr)
# =============================================================================
.schema_parte_alias_map <- function() tibble::tibble(
  Parte      = character(),
  Empresa    = character(),
  alias      = character(),
  linked_by  = character(),
  linked_at  = character()
)

load_parte_alias_map <- function(client_id = NULL) {
  obj <- tryCatch(.s3_read_with(S3_KEYS$parte_alias_map, client_id = client_id), error = function(e) NULL)
  if (is.null(obj) || !is.data.frame(obj)) return(.schema_parte_alias_map())
  schema <- .schema_parte_alias_map()
  for (col in names(schema))
    if (!col %in% names(obj)) obj[[col]] <- schema[[col]][NA_integer_]
  tibble::as_tibble(obj)
}

# Change the supplier links starting from S3's table as it is now (CM34c):
# strict read, cambio(fresco), the initials brought up to date (CM29), write.
# save_parte_alias_map() wrote the session's copy whole. permitir_reduccion
# only for removing a link (listed in the net's guardian). Returns the table
# written (or S3's, unchanged).
modificar_parte_alias_map <- function(cambio, client_id, permitir_reduccion = FALSE) {
  modificar_tabla_completa(S3_KEYS$parte_alias_map, client_id, .schema_parte_alias_map,
                           function(fresco) iniciales_vigentes(cambio(fresco), "parte_alias_map", client_id),
                           permitir_reduccion = permitir_reduccion)
}

# ── Empresas — company registry ────────────────────────────────────────────────
# Source of truth for all companies in the group.
# initials (e.g. "NCS") is the stable key used throughout the app.
# nombres_alt is a JSON array of alternative names for search/matching.

.schema_empresas <- function() tibble::tibble(
  id           = character(),
  account_code = character(),   # E0001, E0002, ...
  initials     = character(),   # NCS, NTS, NL, NRS, NG  (stable key)
  razon_social = character(),   # Full legal name
  nombre_corto = character(),   # Short display name
  nombres_alt  = character(),   # JSON: ["alias1", "alias2"]
  rfc          = character(),
  activa       = logical(),
  deleted      = logical(),
  deleted_at   = character(),
  created_at   = character(),
  updated_at   = character(),
  group_id     = character(),   # FK → grupos$id; which conglomerate owns this company
  iniciales_anteriores = character(),  # JSON: ["OLD"], the initials it had before a complete rename (CM29)
  # The initials a rename in progress reserved (CM40): written before the
  # cascade, cleared when the rename is confirmed; NA otherwise. Older files
  # without the column read as NA (.normalize), no migration.
  renombre_pendiente = character()
)

# Load empresas from S3. Returns the empty schema on first run (no auto-seeding).
# Companies are added via the Empresas module in Settings.
# initials -> nombre_corto for a client's active, non-deleted companies.
# Empty (c()) when the table is missing or has none: never another client's map.
.company_map_from_empresas <- function(df) {
  if (is.null(df) || !is.data.frame(df) ||
      !all(c("initials", "nombre_corto", "activa", "deleted") %in% names(df))) return(c())
  active <- df[
    (is.na(df$deleted) | df$deleted != TRUE) &
    (is.na(df$activa)  | df$activa  == TRUE), , drop = FALSE]
  if (nrow(active) > 0) setNames(active$nombre_corto, active$initials) else c()
}

load_empresas <- function(client_id = NULL) {
  raw <- tryCatch(suppressMessages(.s3_read_with(S3_KEYS$empresas, client_id = client_id)), error = function(e) NULL)

  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) {
    message("[EMP] No empresas.rds found — returning empty schema.")
    return(.schema_empresas())
  }

  df <- .normalize(raw, .schema_empresas)
  vacio <- function(x) is.na(x) | !nzchar(trimws(x))
  if (!any(vacio(df$account_code)) && !any(vacio(df$group_id))) return(df)

  # Records that pre-date account_code / group_id get them once. Records
  # without a group go to the first (normally only) group of the deployment;
  # with no group yet they stay empty, so a read never writes for nothing.
  default_gid <- NA_character_
  if (any(vacio(df$group_id))) {
    grp <- tryCatch(load_grupos(client_id = client_id), error = function(e) .schema_grupos())
    if (nrow(grp)) default_gid <- grp$id[1]
  }
  lleno <- .empresas_rellenar(df, default_gid)
  if (identical(lleno, df)) return(df)
  # The fill is applied on S3's current table, not on this read, so it never
  # undoes another session's write made since (modificar_tabla rereads).
  out <- tryCatch(
    modificar_tabla(S3_KEYS$empresas, client_id, .schema_empresas,
                    function(fresco) .empresas_rellenar(fresco, default_gid)),
    error = function(e) { message("[EMP] backfill save failed: ", e$message); lleno }
  )
  out
}

# Fills empty account_code (next free E0000 number) and, when default_gid is
# a real group, empty group_id. Pure: no I/O.
.empresas_rellenar <- function(df, default_gid) {
  vacio <- function(x) is.na(x) | !nzchar(trimws(x))
  needs_code <- vacio(df$account_code)
  if (any(needs_code)) {
    existing_nums <- suppressWarnings(as.integer(
      sub("^E0*", "", df$account_code[grepl("^E\\d+$", df$account_code)])))
    existing_nums <- existing_nums[!is.na(existing_nums)]
    next_n <- if (length(existing_nums)) max(existing_nums) + 1L else 1L
    df$account_code[needs_code] <- sprintf("E%04d", next_n - 1L + seq_len(sum(needs_code)))
  }
  if (!is.na(default_gid)) df$group_id[vacio(df$group_id)] <- default_gid
  df
}

# Throws on failure — callers must handle errors and notify the user.
save_empresas <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_empresas), S3_KEYS$empresas, client_id = client_id)
  invisible(TRUE)
}

# ── Grupos (conglomerate / client groups) ──────────────────────────────────────
# A "grupo" is a named conglomerate that owns a set of companies within one
# client deployment.  Each deployment (CLIENT_ID) can have multiple groups
# (though typically just one).  Users are assigned to one or more groups;
# they only see companies that belong to their groups.
#
# S3 path:  <client_id>/grupos.rds
# No client mixing can occur because each deployment has its own S3 prefix.

.schema_grupos <- function() tibble::tibble(
  id         = character(),   # UUID
  name       = character(),   # "Networks Group"
  # No `companies` list (CM30): which group a company belongs to is
  # empresas.group_id. The list was never read and the rename cascade did not
  # touch it; checked in prod before it went (it matched group_id).
  client_id  = character(),   # deployment slug e.g. "networks", "hopdesk"
  created_at = character(),
  updated_at = character()
)

load_grupos <- function(client_id = NULL) {
  raw <- tryCatch(suppressMessages(.s3_read_with(S3_KEYS$grupos, client_id = client_id)), error = function(e) NULL)

  if (!is.null(raw) && is.data.frame(raw) && nrow(raw)) {
    df <- .normalize(raw, .schema_grupos)

    # Grupos that pre-date client_id get it once. The tenant is the prefix of
    # the file just read, so it can never be another client's (a jump reads
    # with the jumped-to client_id, and NULL resolves like the read did).
    inquilino <- tryCatch(sub("/.*$", "", .s3_key(S3_KEYS$grupos, client_id = client_id)),
                          error = function(e) NA_character_)
    lleno <- .grupos_rellenar(df, inquilino)
    if (identical(lleno, df)) return(df)
    # The fill is applied on S3's current table, not on this read, so it never
    # undoes another session's write made since (modificar_tabla rereads; with
    # no client_id it refuses, and the read still returns the filled copy).
    out <- tryCatch(
      modificar_tabla(S3_KEYS$grupos, client_id, .schema_grupos,
                      function(fresco) .grupos_rellenar(fresco, inquilino)),
      error = function(e) { message("[GRP] client_id backfill save failed: ", e$message); lleno }
    )
    return(out)
  }

  # No grupos.rds — return empty schema. Groups are created via the UI.
  message("[GRP] No grupos.rds found — returning empty schema.")
  .schema_grupos()
}

# Fills empty client_id: a grupo named "hopdesk" is HopDesk's own; any other
# gets inquilino, and stays empty when inquilino is unknown. Pure: no I/O.
.grupos_rellenar <- function(df, inquilino) {
  falta <- is.na(df$client_id) | !nzchar(trimws(df$client_id))
  if (!any(falta)) return(df)
  es_hd <- falta & tolower(trimws(df$name)) %in% "hopdesk"
  df$client_id[es_hd] <- "hopdesk"
  resto <- falta & !es_hd
  if (any(resto)) {
    if (is.na(inquilino) || !nzchar(inquilino))
      message(sprintf("[GRP] %d grupo(s) without client_id left empty: tenant unknown", sum(resto)))
    else df$client_id[resto] <- tolower(inquilino)
  }
  df
}

save_grupos <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_grupos), S3_KEYS$grupos, client_id = client_id)
  if (exists("bump_sync_version", mode = "function")) bump_sync_version("grupos_db", client_id = client_id)
  invisible(TRUE)
}

# ── Group configuration (display name + logo) ──────────────────────────────────

.schema_group_config <- function() {
  # moneda_base: the client's presentation currency (R/monedas.R); NA until
  # someone chooses it in Ajustes generales.
  # tema: the client's theme (TEMA stage 5, R/tema_registro.R); NA = the
  # system's default. Read through tema_resolver(): anything unknown is the
  # default too, and nothing is written for it.
  # convencion_dias (T115): the day-count convention a NEW financiero starts
  # on (PASIVOS_CONVENCIONES); NA = PASIVOS_CONVENCION_OMISION. Copied into
  # each liability at creation, never read live by a saved one.
  # paises (T116 F2): the client's countries (MERCADO_PAISES, R/mercado.R);
  # empty = the country of its base currency (mercado_paises_cliente()).
  # req_aprobacion (T138): requisitions need an approval (TRUE) or not (NA or
  # FALSE = off). req_aprobacion_desde: when it was first turned on (POSIXct
  # UTC), set once and never moved; requisitions created before it count as
  # approved, nothing migrated. Read by .req_config() (R/requisiciones_persistence.R).
  # opciones_tema (TEMA 6-7): the themes the client's users may pick for
  # themselves; empty = every offered theme (temas_para_usuarios()). Never a
  # name starting with "tema": cfg$tema would partially match it.
  # req_recordar_dias (Panorama): every how many days a requisition with no
  # change of stage comes back to Panorama as a reminder; NA = the default
  # (REQ_RECORDAR_DIAS_OMISION). panorama_antes_max: how many seen items
  # Panorama's «Antes» shows at most; NA = PANORAMA_ANTES_N. Both read live.
  list(group_name = "", logo_raw = NULL, logo_ext = "png", moneda_base = NA_character_,
       tema = NA_character_, convencion_dias = NA_character_, paises = character(0),
       req_aprobacion = NA, req_aprobacion_desde = as.POSIXct(NA, tz = "UTC"),
       opciones_tema = character(0), req_recordar_dias = NA_integer_,
       panorama_antes_max = NA_integer_)
}

load_group_config <- function(client_id = NULL) {
  cfg <- tryCatch(.s3_read_with(S3_KEYS$group_config, client_id = client_id), error = function(e) NULL)
  if (is.null(cfg) || !is.list(cfg)) return(.schema_group_config())
  defaults <- .schema_group_config()
  for (nm in names(defaults)) if (is.null(cfg[[nm]])) cfg[[nm]] <- defaults[[nm]]
  cfg
}

# The config filled in with the defaults of the fields it lacks (an older
# file has no moneda_base). NULL (no file) is the empty schema; anything that
# is not a list stop()s: a write never replaces what it cannot understand.
.group_config_completar <- function(cfg) {
  if (is.null(cfg)) return(.schema_group_config())
  if (!is.list(cfg)) stop("[S3] group_config.rds is not a list; nothing was saved", call. = FALSE)
  d <- .schema_group_config()
  for (nm in names(d)) if (is.null(cfg[[nm]]) && !is.null(d[[nm]])) cfg[[nm]] <- d[[nm]]
  cfg
}

# What a save writes (CM36). Each field this session changed against the copy
# it started from (`base`) takes its new value; every other field stays as S3
# holds it now (`fresco`), so one session's name and another's base currency
# or logo both survive. The logo is one unit, raw bytes and extension
# together: never one session's bytes with another's extension. Fields this
# form does not know (a later stage's) are S3's.
.GROUP_CONFIG_UNIDADES <- list("group_name", "moneda_base", "tema", "convencion_dias", "paises", c("logo_raw", "logo_ext"),
                               c("req_aprobacion", "req_aprobacion_desde"),   # T138: switch and its date together
                               "opciones_tema",   # TEMA 6-7
                               "req_recordar_dias", "panorama_antes_max")   # Panorama: reminders and «Antes»
.group_config_rebase <- function(nuevo, base, fresco) {
  nuevo <- .group_config_completar(nuevo); base <- .group_config_completar(base)
  out   <- .group_config_completar(fresco)
  for (u in .GROUP_CONFIG_UNIDADES) {
    if (identical(lapply(u, function(c) nuevo[[c]]), lapply(u, function(c) base[[c]]))) next
    for (c in u) if (is.null(nuevo[[c]])) out[[c]] <- NULL else out[[c]] <- nuevo[[c]]
  }
  out
}

# Change the group config starting from what S3 holds right now (CM36): strict
# read (a failed read stop()s, nothing written; no file yet is the empty
# schema), cambio(fresco), write only if something changed. Returns the
# config written (or S3's, unchanged). The only way to write
# group_config.rds: save_group_config() wrote a session's whole copy over
# other sessions' changes.
# `evento` (T72): who saved and why. The fields that changed go with it, the
# logo as "changed" (never its bytes); .s3_write() logs one entry, only after
# the upload worked. NULL logs the write as before T72.
modificar_group_config <- function(cambio, client_id, evento = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("modificar_group_config: sin client_id", call. = FALSE)
  en_escritura <- get0("s3_en_escritura", mode = "function", ifnotfound = function(f) f())   # AWS1b: read + change + write, one operation
  en_escritura(function() {
  fresco <- .group_config_completar(.s3_leer_para_escribir(S3_KEYS$group_config, client_id))
  nuevo  <- .group_config_completar(cambio(fresco))
  if (identical(nuevo, fresco)) return(invisible(fresco))
  if (!is.null(evento)) evento$.diferencia <- .group_config_diferencia(fresco, nuevo)
  .s3_write(nuevo, S3_KEYS$group_config, client_id = client_id, evento = evento)
  invisible(nuevo)
  })
}

# T138: the date requisition approvals first went on. Set once -- the first
# save that turns them on -- and never moved: turning them off and on again
# keeps it, so what was created meanwhile needs an approval (nothing is
# approved by itself), and another session's earlier date always stays.
# `fresco` is S3's current copy (inside modificar_group_config()).
.group_config_fecha_aprobacion <- function(nuevo, fresco, ahora = Sys.time()) {
  fecha <- tryCatch(as.POSIXct(fresco[["req_aprobacion_desde"]], tz = "UTC"), error = function(e) NA)
  if (length(fecha) == 1L && !is.na(fecha)) nuevo[["req_aprobacion_desde"]] <- fecha
  else if (isTRUE(nuevo[["req_aprobacion"]])) nuevo[["req_aprobacion_desde"]] <- as.POSIXct(ahora, tz = "UTC")
  nuevo
}

# What a group_config save changed, unit by unit: list(<campo> = list(antes,
# despues)); the logo only says that it changed (its bytes stay out of the log).
.group_config_diferencia <- function(antes, despues) {
  out <- list()
  for (u in .GROUP_CONFIG_UNIDADES) {
    if (identical(lapply(u, function(c) antes[[c]]), lapply(u, function(c) despues[[c]]))) next
    if ("logo_raw" %in% u) { out$logo <- list(antes = !is.null(antes$logo_raw), despues = "cambiado"); next }
    # A unit of several fields (T138's switch and its date): one entry per field.
    for (c in u) out[[c]] <- list(antes = antes[[c]] %||% NA, despues = despues[[c]] %||% NA)
  }
  out
}

# ── Renaming a company's initials (CM26, 2026-11-17) ─────────────────────────
# Initials are a key in many tables. rename_empresa_initials() renames them
# in every live table that stores them:
#   ctas_cuentas (Empresa), bancos_cuentas (empresa), proveedores and
#   proveedores_inactivos (Empresa, and each element of the comma list
#   `empresas`), parte_alias_map (Empresa), interco_v2 (the `companies` list
#   is keyed by initials), pasivos_provisions and pasivos_liabilities
#   (empresa), erp_connections (one element of the JSON array
#   company_initials; config and secrets are not touched) and requisiciones
#   (empresa).
# pasivos_audit and app_audit keep the old initials: they are history.
#
# Every step changes S3's current table, read strictly (modificar_*): a stale
# session copy used to overwrite other sessions' rows, and the proveedores
# step read active rows only and dropped legacy activo = FALSE rows for good.
# Every step is idempotent: once a table has no OLD left, it writes nothing.
#
# Before any step, empresas.rds is read strictly: no reservation of OLD -> NEW
# there (CM40), or NEW already taken by another company, stops it with
# nothing written. Then every step runs even if one fails. If any failed, it stops
# with class hd_renombrar_incompleto ($hechos, $sin_cambios, $fallidos): the
# caller keeps the old initials in empresas.rds, and saving the same edit
# again finishes the job (the steps already done find no OLD). Messages carry
# table keys and initials only, never a company's name or a client's data.
# Returns (invisibly) the keys of the tables it changed.

# An exact value -> NEW; anything else as it is.
.rni_valor <- function(x, old_ini, new_ini) {
  hits <- !is.na(x) & x == old_ini
  x[hits] <- new_ini
  x
}

# A comma list ("NTS,NCS", "NTS, NCS"): an element equal to OLD becomes NEW,
# whole elements only ("NTSX" is not "NTS"); order and the spaces around each
# element are kept.
.rni_lista_comas <- function(x, old_ini, new_ini) {
  vapply(x, function(v) {
    if (is.na(v) || !nzchar(v)) return(v)
    partes <- strsplit(v, ",", fixed = TRUE)[[1]]
    cambia <- trimws(partes) == old_ini
    if (!any(cambia)) return(v)
    partes[cambia] <- sub(old_ini, new_ini, partes[cambia], fixed = TRUE)
    paste(partes, collapse = ",")
  }, character(1), USE.NAMES = FALSE)
}

# A JSON array of initials ('["NG","NTS"]'): the element OLD becomes NEW; a
# value without OLD (or that is not a JSON array) is returned as it is.
.rni_json <- function(x, old_ini, new_ini) {
  vapply(x, function(v) {
    if (is.na(v) || !nzchar(v)) return(v)
    a <- tryCatch(jsonlite::fromJSON(v), error = function(e) NULL)
    if (!is.character(a) || !old_ini %in% a) return(v)
    a[a == old_ini] <- new_ini
    as.character(jsonlite::toJSON(a, auto_unbox = FALSE))
  }, character(1), USE.NAMES = FALSE)
}

# cambio(df) for modificar_*: the columns named, renamed with `f`; df itself
# when nothing changes (so nothing is written).
.rni_cambio <- function(columnas, old_ini, new_ini, f = .rni_valor) {
  function(df) {
    nuevo <- df
    for (col in intersect(columnas, names(df))) nuevo[[col]] <- f(df[[col]], old_ini, new_ini)
    if (identical(nuevo, df)) df else nuevo
  }
}

.rni_condicion <- function(old_ini, new_ini, hechos, sin_cambios, fallidos) {
  structure(class = c("hd_renombrar_incompleto", "error", "condition"),
            list(message = sprintf("[EMP rename] %s -> %s incomplete; failed: %s; done: %s",
                                   old_ini, new_ini, paste(fallidos, collapse = ", "),
                                   if (length(hechos)) paste(hechos, collapse = ", ") else "none"),
                 call = NULL, hechos = hechos, sin_cambios = sin_cambios, fallidos = fallidos))
}

# The initials columns of every table the rename handles, and the form of
# each (an exact value, a comma list, a JSON array): ONE list for the cascade
# below and for iniciales_vigentes() (CM29). interco_v2 is keyed by initials
# in a list, not in a column: its own step in the cascade.
.INICIALES_COLUMNAS <- list(
  ctas_cuentas          = c(Empresa = ".rni_valor"),
  bancos_cuentas        = c(empresa = ".rni_valor"),
  proveedores           = c(Empresa = ".rni_valor", empresas = ".rni_lista_comas"),
  proveedores_inactivos = c(Empresa = ".rni_valor", empresas = ".rni_lista_comas"),
  parte_alias_map       = c(Empresa = ".rni_valor"),
  pasivos_provisions    = c(empresa = ".rni_valor"),
  pasivos_liabilities   = c(empresa = ".rni_valor"),
  erp_connections       = c(company_initials = ".rni_json"),
  requisiciones         = c(empresa = ".rni_valor"))

# cambio(df) for `tabla`: OLD -> NEW in its initials columns; df itself when
# nothing changes (so nothing is written).
.rni_tabla <- function(tabla, old_ini, new_ini) {
  cols <- .INICIALES_COLUMNAS[[tabla]]
  function(df) {
    for (col in names(cols)) df <- .rni_cambio(col, old_ini, new_ini, match.fun(cols[[col]]))(df)
    df
  }
}

# empresas.rds `iniciales_anteriores` (CM29): the JSON array of initials a
# company had before a complete rename. One character vector per row
# (character(0) when empty or not an array).
.iniciales_anteriores_de <- function(x) lapply(x, function(v) {
  if (is.null(v) || is.na(v) || !nzchar(trimws(v))) return(character(0))
  a <- tryCatch(jsonlite::fromJSON(v), error = function(e) NULL)
  if (is.character(a)) unique(toupper(trimws(a[!is.na(a)]))) else character(0)
})

# Earlier initials -> the company's current ones, from empresas.rds. Left out:
# an earlier one that is some company's current initials now, or that two
# companies had (never ambiguous; the Empresas edit refuses taking another
# company's earlier initials).
.iniciales_mapa <- function(empresas) {
  if (!is.data.frame(empresas) || !nrow(empresas) || !"iniciales_anteriores" %in% names(empresas))
    return(character(0))
  vivas <- trimws(as.character(empresas$initials))
  ant   <- .iniciales_anteriores_de(empresas$iniciales_anteriores)
  old   <- unlist(ant); cur <- rep(vivas, lengths(ant))
  if (!length(old)) return(character(0))
  deja  <- !is.na(cur) & nzchar(cur) & !old %in% vivas & !old %in% old[duplicated(old)]
  stats::setNames(cur[deja], old[deja])
}

# The current map of earlier initials, read strictly from S3 (a failed read
# stop()s): what iniciales_vigentes() applies.
iniciales_mapa_vigente <- function(client_id)
  .iniciales_mapa(.s3_leer_para_escribir(S3_KEYS$empresas, client_id))

# The safety net of CM29: what is written to `tabla` (a key of
# .INICIALES_COLUMNAS) never carries a company's earlier initials -- a session
# that loaded before a rename (a stale copy, a form already open) writes them
# as the current ones. empresas.rds is read strictly from S3, never the
# session's copy (that is the stale one); a failed read stop()s and nothing is
# saved. Each translation is counted in a message (initials and table keys
# only). Returns df, translated.
#
# mapa (T108): the map iniciales_mapa_vigente() read, for a save that writes
# two tables (the wizard: liabilities and provisions) and so read empresas.rds
# twice a few milliseconds apart. Only within that one save, never kept
# between saves; NULL (the default) reads it here, as always.
iniciales_vigentes <- function(df, tabla, client_id, mapa = NULL) {
  cols <- .INICIALES_COLUMNAS[[tabla]]
  if (is.null(cols) || !is.data.frame(df) || !nrow(df) || !any(names(cols) %in% names(df))) return(df)
  if (is.null(mapa)) mapa <- iniciales_mapa_vigente(client_id)
  n <- 0L; pares <- character(0)
  for (old in names(mapa)) {
    nuevo <- .rni_tabla(tabla, old, mapa[[old]])(df)
    if (identical(nuevo, df)) next
    for (col in intersect(names(cols), names(df)))
      n <- n + sum(!is.na(df[[col]]) & df[[col]] != nuevo[[col]])
    pares <- c(pares, paste0(old, "->", mapa[[old]]))
    df <- nuevo
  }
  if (n) message(sprintf("[CM29] %s: %d value(s) with earlier initials written as the current ones (%s)",
                         tabla, n, paste(pares, collapse = ", ")))
  df
}

# After a step changed its table, its sync-bus name (register_synced() in
# app.R) is bumped so every open session reloads it (CM29). Without it they
# kept their copy with OLD -- the `base` their next rebased save works from,
# so editing another field of a renamed row wrote OLD back.
.rni_avisar <- function(tabla, client_id) {
  key <- if (identical(tabla, "requisiciones")) get0("REQ_KEYS")$requisiciones else S3_KEYS[[tabla]]
  nombre <- if (!is.null(key) && exists(".queue_table_name_for_key", mode = "function"))
    .queue_table_name_for_key(key)
  if (!is.null(nombre) && exists("bump_sync_version", mode = "function"))
    bump_sync_version(nombre, client_id = client_id)
  invisible(nombre)
}

rename_empresa_initials <- function(old_ini, new_ini, client_id = NULL) {
  if (is.null(client_id) || !nzchar(client_id))
    stop("[EMP rename] client_id is required", call. = FALSE)
  if (identical(old_ini, new_ini)) return(invisible(character(0)))

  # a. empresas.rds as S3 holds it now (not the session's copy). The rename
  #    must have been reserved there first (CM40, reservar_renombre_empresa()
  #    in R/empresas_module.R): ONE row whose renombre_pendiente is NEW and
  #    whose initials are OLD -- or NEW already (a retry after the row was
  #    confirmed, CM29b). NEW as the initials of any other row stops it.
  #    Without that, two sessions renaming to the same NEW, or the same
  #    company to two, both passed and their cascades mixed the tables.
  emp  <- .hd_admin_completar(.s3_leer_para_escribir(S3_KEYS$empresas, client_id), .schema_empresas)
  ini  <- toupper(trimws(emp$initials))
  pend <- toupper(trimws(emp$renombre_pendiente)); pend[is.na(pend)] <- ""
  suya <- which(pend == toupper(new_ini) & ini %in% toupper(c(old_ini, new_ini)))
  if (length(suya) != 1L)
    stop(sprintf("[EMP rename] %s -> %s was not reserved in empresas.rds; nothing was written", old_ini, new_ini),
         call. = FALSE)
  if (toupper(new_ini) %in% ini[-suya])
    stop(sprintf("[EMP rename] %s is already another company's initials; nothing was written", new_ini),
         call. = FALSE)

  cid <- client_id
  # Whether the running step changed its table: set by the step's cambio
  # (modificar_* write only when it returns something different).
  hubo <- FALSE
  marca <- function(f) function(df) { n <- f(df); if (!identical(n, df)) hubo <<- TRUE; n }
  pasos <- list(
    ctas_cuentas = function() modificar_ctas_cuentas(marca(.rni_tabla("ctas_cuentas", old_ini, new_ini)), client_id = cid),
    bancos_cuentas = function()
      modificar_tabla_completa(S3_KEYS$bancos_cuentas, cid, .schema_bancos_cuentas,
                               marca(.rni_tabla("bancos_cuentas", old_ini, new_ini))),
    proveedores = function()
      modificar_tabla_completa(S3_KEYS$proveedores, cid, .schema_proveedores,
                               marca(.rni_tabla("proveedores", old_ini, new_ini))),
    proveedores_inactivos = function()
      modificar_tabla_completa(S3_KEYS$proveedores_inactivos, cid, .schema_proveedores,
                               marca(.rni_tabla("proveedores_inactivos", old_ini, new_ini))),
    parte_alias_map = function()
      modificar_tabla_completa(S3_KEYS$parte_alias_map, cid, .schema_parte_alias_map,
                               marca(.rni_tabla("parte_alias_map", old_ini, new_ini))),
    interco_v2 = function() {
      reg <- .s3_leer_para_escribir(S3_KEYS$interco_v2, cid)
      if (!is.list(reg) || !old_ini %in% names(reg$companies)) return(invisible(reg))
      nuevo <- reg
      nuevo$companies[[new_ini]] <- nuevo$companies[[old_ini]]
      nuevo$companies[[old_ini]] <- NULL
      hubo <<- TRUE
      save_interco_v2(nuevo, client_id = cid, base = reg)   # onto S3's current (CM12c); bumped below
      invisible(nuevo)
    },
    pasivos_provisions = function()
      modificar_tabla(S3_KEYS$pasivos_provisions, cid, .schema_pasivos_provision,
                      marca(.rni_tabla("pasivos_provisions", old_ini, new_ini))),
    pasivos_liabilities = function()
      modificar_pasivos_liabilities(cid, marca(.rni_tabla("pasivos_liabilities", old_ini, new_ini))),
    erp_connections = function()
      modificar_tabla_completa(S3_KEYS$erp_connections, cid, .schema_erp_connections, marca(function(df) {
        .assert_erp_connections_isolated(df, cid, "rename")
        .rni_tabla("erp_connections", old_ini, new_ini)(df)
      })),
    requisiciones = function() {
      # Not loaded (a script, a load-order change): this step FAILS, like any
      # other whose function is missing -- it used to return quietly and the
      # rename completed with requisiciones still under the old initials (CM32).
      if (!exists("REQ_KEYS") || !exists(".REQ_SCHEMAS"))
        stop("R/requisiciones_persistence.R is not loaded (REQ_KEYS)", call. = FALSE)
      modificar_tabla_completa(REQ_KEYS$requisiciones, cid, .REQ_SCHEMAS$requisiciones,
                               marca(.rni_tabla("requisiciones", old_ini, new_ini)))
    }
  )

  hechos <- character(0); sin_cambios <- character(0); fallidos <- character(0)
  for (tabla in names(pasos)) {
    hubo <- FALSE
    r <- tryCatch({
      pasos[[tabla]]()
      list(ok = TRUE, cambio = hubo)
    }, error = function(e) {
      message(sprintf("[EMP rename] %s: %s", tabla, conditionMessage(e)))
      list(ok = FALSE)
    })
    if (!isTRUE(r$ok)) fallidos <- c(fallidos, tabla)
    else if (isTRUE(r$cambio)) {
      hechos <- c(hechos, tabla)
      .rni_avisar(tabla, cid)   # the open sessions reload it (CM29)
    }
    else sin_cambios <- c(sin_cambios, tabla)
  }

  message(sprintf("[EMP rename] %s -> %s: changed %s; unchanged %s; failed %s", old_ini, new_ini,
                  if (length(hechos)) paste(hechos, collapse = ", ") else "nothing",
                  if (length(sin_cambios)) paste(sin_cambios, collapse = ", ") else "nothing",
                  if (length(fallidos)) paste(fallidos, collapse = ", ") else "nothing"))
  if (length(fallidos)) stop(.rni_condicion(old_ini, new_ini, hechos, sin_cambios, fallidos))
  invisible(hechos)
}

# ── Abonos parciales — partial payment records ─────────────────────────────────
# Each row records one partial payment applied against a specific invoice.
# status: "active" (reduces displayed balance) | "voided" (ignored by pipeline)
# Key for upsert/void is `id` (UUID) — multiple abonos per invoice allowed.

.schema_abonos <- function() tibble(
  id          = character(),
  ledger      = character(),         # "AR" or "AP"
  Empresa     = character(),
  Moneda      = character(),
  Documento   = character(),         # SAP DocNum or manual invoice reference
  Parte       = character(),
  importe     = numeric(),           # payment amount (positive)
  fecha_abono = as.Date(character()),
  notas       = character(),
  created_by  = character(),
  created_at  = as.POSIXct(character()),
  status      = character(),         # "active" | "voided"
  # Abonos etapa 1 (H1/H3): the invoice's posting date (its identity, as the
  # confirmations since T52e) and what the ERP owed on it when the abono was
  # sent / confirmed. What the ERP has dropped since then counts as abonos it
  # already recorded: abonos_por_reflejar() (R/data_pipeline.R). NA on the
  # abonos made before this: they weigh in full, as before.
  fecha_factura = as.Date(character()),
  saldo_erp_ref = numeric()
)

# What the screens show: active and voided abonos. A filter for reading only,
# never applied to what is written (CM19).
.abonos_vista <- function(df)
  .normalize(df, .schema_abonos) |> dplyr::filter(status %in% c("active", "voided"))

load_abonos <- function(client_id = NULL) {
  .abonos_vista(.s3_read_with(S3_KEYS$abonos, client_id = client_id))
}

# cambio(abonos) -> abonos, on S3's whole current table (CM19): strict read
# (a failed read stop()s, nothing is written), no status filter and no column
# dropped. They used to save the session's filtered copy: a second session's
# abono, or any row of another status, was lost. Returns the screens' view of
# the table written (cached), for shared$abonos_db.
modificar_abonos <- function(cambio, client_id, evento = NULL) {
  escrita <- if (is.null(evento)) modificar_tabla_completa(S3_KEYS$abonos, client_id, .schema_abonos, cambio)
             else modificar_tabla_completa(S3_KEYS$abonos, client_id, .schema_abonos, cambio, evento = evento)
  vista <- .abonos_vista(escrita)
  if (exists(".cache_set", mode = "function")) .cache_set("abonos", vista, client_id)
  vista
}

# Add new abono records (each has a fresh UUID — never replaces existing)
upsert_abono <- function(db, new_rows) {
  if (!nrow(new_rows)) return(db)
  dplyr::bind_rows(db, new_rows)
}

# Soft-delete: mark an abono as voided by id
void_abono <- function(db, ids) {
  if (!length(ids)) return(db)
  db |> dplyr::mutate(
    status = dplyr::if_else(.data$id %in% ids, "voided", status)
  )
}

# ── SAP field overrides ────────────────────────────────────────────────────────
# Stores user-editable field values that paint on top of SAP data in the UI.
# The underlying sap_data() snapshot is NEVER modified; overrides are joined in
# build_ledger_df() at display time only.
# Key: ledger + Empresa + Moneda + Documento (mirrors the moves_db key convention).

.schema_sap_overrides <- function() tibble::tibble(
  id               = character(),
  ledger           = character(),
  Empresa          = character(),
  Moneda           = character(),
  Documento        = character(),
  Parte_override   = character(),
  Codigo_override  = character(),
  Factura_override = character(),
  Notas_override   = character(),
  Moneda_override  = character(),
  Importe_override = numeric(),
  updated_by       = character(),
  updated_at       = as.POSIXct(character()),
  # The invoice's posting date (T52e): an override belongs to one invoice,
  # not to its number, which SAP may reuse in another year. NA on rows
  # written before; sobrescrituras_por_factura() (R/data_pipeline.R) is the
  # only reader.
  fecha_factura    = as.Date(character())
)

load_sap_overrides <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$sap_overrides, client_id = client_id), .schema_sap_overrides)
}

# With `base` (the table the session started from, T52e): the change is
# rebased on what S3 holds now (modificar_tabla() + rebase_por_id(), as
# save_tags()), so two sessions editing different invoices keep both edits.
# Keyed per invoice: ledger, Empresa, Moneda, Documento, fecha_factura.
# Returns the table written. A failed read or write stop()s.
save_sap_overrides <- function(df, client_id = NULL, base = NULL) {
  norm <- .normalize(df, .schema_sap_overrides)
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    llave <- function(d) dplyr::mutate(d, .llave = paste(ledger, Empresa, Moneda, Documento,
      ifelse(is.na(fecha_factura), "", format(fecha_factura)), sep = "\x1f"))
    norm <- modificar_tabla(S3_KEYS$sap_overrides, client_id, .schema_sap_overrides, function(fresco)
      dplyr::select(rebase_por_id(llave(norm), llave(.normalize(base, .schema_sap_overrides)), llave(fresco), ".llave"),
                    -".llave"))
  } else .s3_write(norm, S3_KEYS$sap_overrides, client_id = client_id)
  if (exists(".cache_set", mode = "function")) .cache_set("sap_overrides", norm, client_id)
  invisible(norm)
}

# new_row with fecha_factura (T52e) replaces the row of that invoice (same
# document and posting date) and the undated row of its document only while
# the document is one invoice among `facturas` (the open invoices,
# politica_facturas(); .mudanza_viejas(), the T52 rule, not a copy of it): on
# a reused number the undated row may be the other invoice's, so it stays
# (and reaches neither). Without fecha_factura, as before: every row of the
# document.
upsert_sap_override <- function(db, new_row, facturas = NULL) {
  if (is.null(db) || !is.data.frame(db)) db <- .schema_sap_overrides()
  db      <- .normalize(db, .schema_sap_overrides)
  new_row <- .normalize(new_row, .schema_sap_overrides)
  mismo_doc <- db$ledger == new_row$ledger[1] & db$Empresa == new_row$Empresa[1] &
               db$Moneda == new_row$Moneda[1] & db$Documento == new_row$Documento[1]
  mismo_doc[is.na(mismo_doc)] <- FALSE
  f <- new_row$fecha_factura[1]
  quita <- if (is.na(f)) mismo_doc
           else (mismo_doc & db$fecha_factura %in% f) | .mudanza_viejas(db, new_row, facturas)
  dplyr::bind_rows(db[!quita, , drop = FALSE], new_row)
}

# Convenience: return only active abonos aggregated by invoice key
# Returns: (ledger, Empresa, Moneda, Documento, abono_total)
active_abonos_summary <- function(db) {
  if (is.null(db) || !nrow(db)) {
    return(tibble(
      ledger = character(), Empresa = character(),
      Moneda = character(), Documento = character(),
      abono_total = numeric()
    ))
  }
  db |>
    dplyr::filter(status == "active") |>
    dplyr::group_by(ledger, Empresa, Moneda, Documento) |>
    dplyr::summarise(abono_total = sum(importe, na.rm = TRUE), .groups = "drop")
}

# =============================================================================
# Client Management — Stage 3
# All files live under hd-admin/ and are read/written directly (no .s3_key()).
# =============================================================================

# ── Schemas ──────────────────────────────────────────────────────────────────

.schema_client_registry <- function() {
  data.frame(
    client_id     = character(),
    display_name  = character(),
    max_users     = integer(),
    current_users = integer(),
    contact_email = character(),
    status        = character(),   # "active" / "archived"
    created_at    = character(),
    created_by    = character(),
    stringsAsFactors = FALSE
  )
}

.schema_client_requests <- function() {
  data.frame(
    id                 = character(),
    requested_by       = character(),
    client_id_proposed = character(),
    display_name       = character(),
    contact_email      = character(),
    max_users          = integer(),
    notes              = character(),
    status             = character(),   # "pending" / "approved" / "rejected"
    requested_at       = character(),
    reviewed_by        = character(),
    reviewed_at        = character(),
    rejection_reason   = character(),
    stringsAsFactors   = FALSE
  )
}

.schema_notifications <- function() {
  data.frame(
    id         = character(),
    type       = character(),   # "user_limit_warning" / "user_limit_reached" / "user_request"
    client_id  = character(),
    message    = character(),
    created_at = character(),
    read_by    = character(),   # JSON array of usernames
    metadata   = character(),   # JSON
    stringsAsFactors = FALSE
  )
}

# Empty usuarios schema used when initializing a new client folder
.schema_usuarios_init <- function() {
  data.frame(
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
  )
}

# ── Read / Write helpers ──────────────────────────────────────────────────────

read_client_registry <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = "hd-admin/client_registry.rds", bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) return(.schema_client_registry())
  raw
}

# cambio(registry) -> registry, run on S3's current registry (CM13).
modificar_client_registry <- function(cambio, evento = NULL)
  modificar_hd_admin("client_registry.rds", .schema_client_registry, cambio, evento = evento)

read_client_requests <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = "hd-admin/client_requests.rds", bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) return(.schema_client_requests())
  raw
}

modificar_client_requests <- function(cambio, evento = NULL)
  modificar_hd_admin("client_requests.rds", .schema_client_requests, cambio, evento = evento)

read_hd_notifications <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = "hd-admin/notifications.rds", bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) return(.schema_notifications())
  raw
}

# cambio(notifications) -> notifications, on S3's current table (CM13).
modificar_hd_notifications <- function(cambio)
  modificar_hd_admin("notifications.rds", .schema_notifications, cambio)

# Adds `viewer` to read_by of the notifications whose id is in `ids` (all of
# them when ids is NULL). Pure: no I/O.
hd_notifications_marcar_leidas <- function(notifs, viewer, ids = NULL) {
  for (i in which(if (is.null(ids)) rep(TRUE, nrow(notifs)) else notifs$id %in% ids)) {
    # fromJSON("[]") is list(): unlist, or c(list(), viewer) saves [["viewer"]]
    ya <- tryCatch(as.character(unlist(jsonlite::fromJSON(notifs$read_by[i] %||% "[]"))),
                   error = function(e) character(0))
    if (!viewer %in% ya)
      notifs$read_by[i] <- as.character(jsonlite::toJSON(c(ya, viewer), auto_unbox = FALSE))
  }
  notifs
}

# ── initialize_client_folder() ───────────────────────────────────────────────
# Called on approval of a new client request. Writes four empty schema files
# directly to <client_id>/ prefix — does NOT go through .s3_key() to avoid
# mutating the global CLIENT_ID env var.
#
# Future IAM improvement: each client deployment should have its own IAM key
# scoped to its own prefix. When that's in place, this function would need to
# use a cross-client IAM role or the principal's admin key to write to
# arbitrary prefixes.
#
# Never over a client's data (CM25, 2026-11-17). The approval only checks the
# client registry, and a folder can exist without a registry row (a client
# removed from it, an id used again): writing the five empty tables there gave
# the new client nothing and erased the old one's accounts. So, before any
# write, all five are checked:
#   - one whose existence can't be told (403, HEAD failing like the network),
#     or that exists and can't be read: stop, class hd_init_no_comprobada;
#   - one that exists with rows: stop, class hd_init_con_datos (a folder with
#     data; giving it to a new client would hand it another client's users);
#   - the ones that exist and are empty (what an approval that failed after
#     this step leaves behind) are not touched, and only the missing ones are
#     written, so the approval can be tried again.
# Either stop happens before anything is written.

.init_cliente_condicion <- function(clase, cliente, archivos, que) {
  structure(class = c(clase, "error", "condition"),
            list(message = sprintf("[CLIENT] '%s': %s: %s; nothing was written", cliente, que,
                                   paste(archivos, collapse = ", ")),
                 call = NULL, cliente = cliente, archivos = archivos))
}

# The dictionary key for the notice of a failed initialize_client_folder(),
# by the condition's class; any other error is the generic error_folder.
init_cliente_aviso <- function(e) {
  if (inherits(e, "hd_init_con_datos"))     return("niveles.solicitudes.aviso.carpeta_con_datos")
  if (inherits(e, "hd_init_no_comprobada")) return("niveles.solicitudes.aviso.carpeta_no_comprobada")
  "niveles.solicitudes.aviso.error_folder"
}

initialize_client_folder <- function(client_id, created_by = "system") {
  stopifnot(nzchar(client_id), !grepl("[^a-z0-9_-]", client_id))
  bucket <- .s3_bucket()

  iniciales <- list(
    "usuarios.rds"  = .schema_usuarios_init(),
    "empresas.rds"  = as.data.frame(.schema_empresas()),
    "grupos.rds"    = as.data.frame(.schema_grupos()),
    "contacts.rds"  = .schema_contacts(),
    "app_audit.rds" = tibble::tibble(
      id = character(), ts = as.POSIXct(character()),
      user = character(), module = character(), action = character(),
      description = character(), target_id = character(), metadata = character()
    ))
  llave <- function(suffix) paste0(client_id, "/", suffix)

  # 1. Which exist: TRUE, FALSE or NA (cannot tell).
  existe <- vapply(names(iniciales), function(a) s3_objeto_existe(llave(a), bucket), logical(1))
  if (anyNA(existe))
    stop(.init_cliente_condicion("hd_init_no_comprobada", client_id, names(existe)[is.na(existe)],
                                 "could not check whether these exist"))

  # 2. The ones that exist, read strictly: empty, or the folder has data.
  filas <- vapply(names(existe)[existe], function(a) {
    r <- .s3_read_raw_with_retry(llave(a), bucket)
    if (!isTRUE(r$ok)) return(NA_integer_)
    v <- r$value
    if (is.null(v)) 0L else if (is.data.frame(v)) nrow(v) else length(v)
  }, integer(1))
  if (anyNA(filas))
    stop(.init_cliente_condicion("hd_init_no_comprobada", client_id, names(filas)[is.na(filas)],
                                 "exist but could not be read"))
  if (any(filas > 0L))
    stop(.init_cliente_condicion("hd_init_con_datos", client_id, names(filas)[filas > 0L],
                                 "the folder already has data in"))

  # 3. Only the missing ones; the empty ones already there stay as they are.
  faltan <- setdiff(names(existe)[!existe], "usuarios.rds")
  # usuarios.rds is checked above (a folder with accounts still stops) but
  # never written: "no file" is a client with no users, which every reader
  # takes; the first account writes it (auth_save_usuarios, alta_inicial).
  # AWS1: If-None-Match -- one created meanwhile (a 412) is kept as it is.
  for (a in faltan) tryCatch(
    utils::capture.output(aws.s3::s3saveRDS(iniciales[[a]], object = llave(a), bucket = bucket,
                                            headers = list(`If-None-Match` = "*")), type = "output"),
    error = function(e) if (!isTRUE(s3_es_412(e))) stop(e) else message("[CLIENT] ", a, " appeared meanwhile: kept"))

  message(sprintf("[CLIENT] Folder initialized for '%s' by '%s'%s", client_id, created_by,
                  if (any(existe)) sprintf(" (kept, already empty: %s)",
                                           paste(names(existe)[existe], collapse = ", ")) else ""))
  invisible(TRUE)
}

# ── update_client_user_count() ───────────────────────────────────────────────
# Recomputes current_users from the client's live usuarios.rds and updates
# client_registry.rds. Fire-and-forget — never throws.

# Luis 2026-12-21: one Dev account comes included with every client ("cortesía",
# never shown as a seat): the client's first live account of the IT tier does
# not count toward max_users. Its account_code, or NA when there is none.
# Only ONE: a second Dev takes a seat like any account. Pure.
cuenta_dev_incluida <- function(usuarios) {
  ti <- get0("nivel_ti", mode = "function", ifnotfound = function() NA_character_)()
  if (!is.data.frame(usuarios) || !nrow(usuarios) || is.na(ti)) return(NA_character_)
  vivo <- !(usuarios[["deleted"]] %in% TRUE) & !(usuarios[["activo"]] %in% FALSE)
  if (length(vivo) != nrow(usuarios)) vivo <- rep(TRUE, nrow(usuarios))
  i <- which(usuarios[["tier"]] %in% ti & vivo)
  if (!length(i) || is.null(usuarios[["account_code"]])) return(NA_character_)
  as.character(usuarios[["account_code"]][i[1]])
}

# The accounts that take a seat: not deleted, minus the included Dev.
cuentas_con_lugar <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(0L)
  vivas <- !(usuarios[["deleted"]] %in% TRUE)
  dev <- cuenta_dev_incluida(usuarios)
  as.integer(sum(vivas) - (!is.na(dev)))
}

update_client_user_count <- function(client_id) {
  tryCatch({
    bucket <- .s3_bucket()
    raw <- suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = paste0(client_id, "/usuarios.rds"), bucket = bucket)
    ))
    # The included Dev takes no seat (cuenta_dev_incluida, Luis 2026-12-21).
    n_active <- if (is.null(raw) || !is.data.frame(raw) || !nrow(raw)) 0L else cuentas_con_lugar(raw)
    found <- FALSE
    modificar_client_registry(function(registry) {
      idx <- which(registry$client_id == client_id)
      if (!length(idx)) return(registry)
      found <<- TRUE
      registry$current_users[idx] <- n_active
      registry
    }, evento = evento_sistema("clientes", "conteo_usuarios",
                               sprintf("Cuentas activas de '%s': %d", client_id, n_active)))
    invisible(found)
  }, error = function(e) {
    message("[CLIENT] update_client_user_count failed for '", client_id, "': ", e$message)
    invisible(FALSE)
  })
}

# ── append_hd_notification() ─────────────────────────────────────────────────
# Adds one notification row to hd-admin/notifications.rds. Fire-and-forget.

append_hd_notification <- function(type, client_id, message_text, metadata = list()) {
  tryCatch({
    new_row <- data.frame(
      id         = uuid::UUIDgenerate(),
      type       = type,
      client_id  = client_id,
      message    = message_text,
      created_at = as.character(Sys.time()),
      read_by    = "[]",
      metadata   = tryCatch(jsonlite::toJSON(metadata, auto_unbox = TRUE),
                             error = function(e) "{}"),
      stringsAsFactors = FALSE
    )
    modificar_hd_notifications(function(n) .hd_admin_agregar(n, new_row))
    invisible(TRUE)
  }, error = function(e) {
    message("[CLIENT] append_hd_notification failed: ", e$message)
    invisible(FALSE)
  })
}

# =============================================================================
# Stage 5 — Pending Invites
# Stored at hd-admin/pending_invites.rds
# =============================================================================
.INVITES_KEY <- "hd-admin/pending_invites.rds"

.schema_pending_invites <- function() {
  data.frame(
    token        = character(),
    email        = character(),
    display_name = character(),
    client_id    = character(),
    tier         = character(),
    invited_by   = character(),
    created_at   = character(),
    expires_at   = character(),
    accepted_at  = character(),
    status       = character(),  # "pending", "accepted", "expired", "revoked"
    multifirma   = character(),  # "firmada": sent by a signed multifirma proposal (NA otherwise)
    stringsAsFactors = FALSE
  )
}

read_pending_invites <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = .INVITES_KEY, bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw))
    return(.schema_pending_invites())
  for (col in names(.schema_pending_invites()))
    if (!col %in% names(raw)) raw[[col]] <- NA_character_
  raw
}

# cambio(invites) -> invites, on S3's current table (CM13).
# T83: once written, open Invitaciones tabs re-read: staff's (hd-admin) and
# those of each client whose invitations changed.
# evento: the action's log row (T72), when the caller has one.
modificar_pending_invites <- function(cambio, evento = NULL) {
  tocados <- character()
  r <- modificar_hd_admin("pending_invites.rds", .schema_pending_invites, function(inv) {
    nuevo <- cambio(inv)
    tocados <<- .invitaciones_clientes_tocados(inv, nuevo)
    nuevo
  }, evento = evento)
  if (exists("avisar_senal", mode = "function")) avisar_senal("invitaciones_db", c(.HD_ADMIN_CID, tocados))
  r
}
# The client_ids of the invitations added, removed or changed between two
# versions of pending_invites (by token; any column).
.invitaciones_clientes_tocados <- function(antes, despues) {
  clave <- function(df) if (is.data.frame(df) && nrow(df) && "token" %in% names(df))
    stats::setNames(apply(df, 1L, paste, collapse = "\r"), df$token) else character()
  cid <- function(df, tok) if (length(tok)) as.character(df$client_id[match(tok, df$token)]) else character()
  a <- clave(antes); d <- clave(despues)
  fuera  <- setdiff(names(a), names(d))
  dentro <- setdiff(names(d), names(a))
  comun  <- intersect(names(a), names(d))
  cambia <- comun[a[comun] != d[comun]]
  unique(c(cid(antes, c(fuera, cambia)), cid(despues, c(dentro, cambia))))
}

# ── The client's seats (PENDIENTES:289) ──────────────────────────────────────
# usadas: accounts not deleted -- the rule update_client_user_count() writes to
# the registry (an inactive account keeps its seat). tope: the registry's
# max_users. NULL when there is no limit (hd-admin, no registry row, no limit).
# Usuarios shows it (cupo_ui); cupo_comprobar() enforces it.
cupo_cliente <- function(usuarios, registro, cid) {
  if (is.null(cid) || !nzchar(cid %||% "") || identical(cid, "hd-admin")) return(NULL)
  if (!is.data.frame(registro) || !is.data.frame(usuarios)) return(NULL)
  fila <- registro[registro$client_id %in% cid, , drop = FALSE]
  if (nrow(fila) != 1L) return(NULL)
  tope <- suppressWarnings(as.integer(fila$max_users[1]))
  if (is.na(tope) || tope < 1L) return(NULL)
  # The included Dev takes no seat (Luis 2026-12-21; cuentas_con_lugar()).
  usadas <- cuentas_con_lugar(usuarios)
  list(usadas = usadas, tope = tope, quedan = max(0L, tope - usadas))
}

# stop()s with class cupo_lleno (its $cupo: usadas, tope, quedan, apartados)
# when `cid` has no seat left for one more account: its accounts (`usuarios`,
# read strictly by the caller) plus `apartados` (pending invitations) reach
# max_users. The registry is read strictly: a failed read stop()s (never "no
# limit"); a client with no row or no limit passes. `usuarios` may be a
# function that reads them: called only when there is a limit. Returns the
# seats.
cupo_comprobar <- function(usuarios, cid, apartados = 0L) {
  reg <- leer_hd_admin("client_registry.rds", .schema_client_registry)
  if (is.null(cupo_cliente(data.frame(), reg, cid))) return(invisible(NULL))   # no limit
  if (is.function(usuarios)) usuarios <- usuarios()
  c <- cupo_cliente(usuarios, reg, cid)
  if (is.null(c)) return(invisible(NULL))
  c$apartados <- as.integer(apartados)
  if (c$usadas + c$apartados >= c$tope)
    stop(structure(class = c("cupo_lleno", "error", "condition"),
                   list(message = sprintf("client '%s' has no seat left (%d accounts + %d invitations of %d)",
                                          cid, c$usadas, c$apartados, c$tope),
                        call = NULL, cupo = c)))
  invisible(c)
}

# The audit line of a refusal for want of a seat: <accion>_fallido, motivo
# cupo_lleno, the numbers. Never throws.
cupo_lleno_registrar <- function(accion, modulo, usuario, cid, home, cupo, target_id = NULL) {
  tryCatch(log_action(
    user = usuario %||% "", module = modulo, action = paste0(accion, "_fallido"),
    description = tr("niveles.cupo.log.lleno", usadas = cupo$usadas, tope = cupo$tope,
                     apartados = cupo$apartados %||% 0L),
    target_id = target_id, client_id = cid, viewer_home_client_id = home,
    metadata = list(motivo = "cupo_lleno", usadas = cupo$usadas, tope = cupo$tope,
                    apartados = cupo$apartados %||% 0L)),
    error = function(e) message("[CUPO] log_action failed: ", conditionMessage(e)))
  message(sprintf("[CUPO] %s refused: client '%s' full (%d+%d of %d)", accion, cid,
                  cupo$usadas, cupo$apartados %||% 0L, cupo$tope))
  invisible(NULL)
}

# PENDIENTES:289: an invitation takes a seat. Refused (stop(), class
# cupo_lleno, from cupo_comprobar()) when the client's accounts plus its
# pending, unexpired invitations already fill max_users -- counted inside the
# same change of pending_invites, so two invitations sent at once cannot both
# take the last seat. usuarios: the client's table, read strictly; NULL reads
# it here (auth_load_usuarios, which stop()s on a failed read), once and only
# if the client has a limit.
create_invite <- function(email, display_name, client_id, tier, invited_by,
                          expires_hours = 48, usuarios = NULL, evento = NULL, multifirma = NA_character_) {
  if (is.null(usuarios)) {
    leidos <- NULL
    usuarios <- function() {
      if (is.null(leidos)) leidos <<- auth_load_usuarios(client_id = client_id)
      leidos
    }
  }
  # 32 bytes from the operating system's generator, in hex (T31): sample() is
  # R's Mersenne Twister, predictable once a few outputs are seen.
  token    <- paste(as.character(openssl::rand_bytes(32)), collapse = "")
  now      <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  exp_time <- format(Sys.time() + expires_hours * 3600,
                     "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  new_row  <- data.frame(
    token        = token,
    email        = tolower(trimws(email)),
    display_name = display_name,
    client_id    = client_id,
    tier         = tier,
    invited_by   = invited_by,
    created_at   = now,
    expires_at   = exp_time,
    accepted_at  = NA_character_,
    status       = "pending",
    multifirma   = as.character(multifirma),
    stringsAsFactors = FALSE
  )
  modificar_pending_invites(function(inv) {
    vigentes <- inv$client_id %in% client_id & inv$status %in% "pending" &
                !(invitacion_vencida(inv$expires_at) %in% TRUE)
    # The included Dev (Luis 2026-12-21): while the client has no live Dev, ONE
    # Dev invitation is the included one -- it neither checks nor takes a seat.
    ti <- get0("nivel_ti", mode = "function", ifnotfound = function() NA_character_)()
    sin_dev <- !is.na(ti) && (function() {
      u <- if (is.function(usuarios)) tryCatch(usuarios(), error = function(e) NULL) else usuarios
      is.data.frame(u) && is.na(cuenta_dev_incluida(u))
    })()
    dev_pend <- vigentes & inv$tier %in% ti
    if (sin_dev && identical(tier, ti) && !any(dev_pend)) return(.hd_admin_agregar(inv, new_row))
    apartados <- sum(vigentes) - (sin_dev && any(dev_pend))
    cupo_comprobar(usuarios, client_id, apartados = apartados)
    .hd_admin_agregar(inv, new_row)
  }, evento = evento)
  token
}

# The login name an invitee gets, derived from their display name at
# activation time. Found 2026-10-27 while watching a real activation run end
# to end: the original was tolower(gsub("[^a-z0-9]", "", display_name)) --
# the strip ran BEFORE the lowercasing, so every capital letter was DELETED.
# "Prueba Activacion" became "ruebactivacion"; "Luis Rivera" would have become
# "uisivera". Nobody would have reported it as a bug, only as a confusing
# username, and it is mailed out as the one credential they cannot look up.
# Accents are folded rather than dropped, or "José Pérez" lands on "josprez".
derive_username <- function(display_name) {
  x <- tolower(trimws(display_name %||% ""))
  x <- chartr("áàäâãéèëêíìïîóòöôõúùüûñç",
              "aaaaaeeeeiiiiooooouuuunc", x)
  gsub("[^a-z0-9]", "", x)
}

# Is an invitation past its expires_at? (T57) The one rule, shared by the
# link (resolve_invite) and the Invitaciones pendientes table. Vectorized.
# expires_at as create_invite() writes it ("%Y-%m-%dT%H:%M:%SZ", UTC).
# TRUE: expired (now > expires_at). FALSE: still valid. NA: unreadable --
# the link stays closed (resolve_invite) and the table still shows it, so
# it can be revoked.
invitacion_vencida <- function(expires_at, ahora = Sys.time()) {
  exp <- suppressWarnings(as.POSIXct(as.character(expires_at), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  ahora > exp
}

# Deletes the expired invitations from pending_invites.rds (T57, Luis: "que se
# borre la invitación cuando expira"): the pending ones past their expiry
# (invitacion_vencida() TRUE) and the ones resolve_invite() already marked
# "expired". Never a valid one, one with an unreadable date (NA: shown, to
# be revoked by hand), an accepted or a revoked one.
# clientes: whose -- NULL every client's (staff), else only those client_ids
# (a client's user purges only its own). On S3's current file (strict read);
# writes only when something goes. Returns the count deleted per client_id.
purgar_invitaciones_vencidas <- function(clientes = NULL, ahora = Sys.time()) {
  borradas <- integer()
  modificar_tabla_completa("pending_invites.rds", .HD_ADMIN_CID, .schema_pending_invites, function(inv) {
    if (!nrow(inv)) return(inv)
    sale <- (inv$status %in% "pending" & invitacion_vencida(inv$expires_at, ahora) %in% TRUE) |
            inv$status %in% "expired"
    if (!is.null(clientes)) sale <- sale & inv$client_id %in% clientes
    if (!any(sale)) return(inv)
    borradas <<- c(table(ifelse(is.na(inv$client_id[sale]), "", inv$client_id[sale])))
    inv[!sale, , drop = FALSE]
  }, permitir_reduccion = TRUE)   # T57: only the expired invitations leave
  if (length(borradas) && exists("avisar_senal", mode = "function"))   # T83
    avisar_senal("invitaciones_db", c(.HD_ADMIN_CID, names(borradas)))
  borradas
}

# ahora: the clock, as purgar_invitaciones_vencidas() takes it (a test pins it).
resolve_invite <- function(token, ahora = Sys.time()) {
  invites <- read_pending_invites()
  idx <- which(invites$token == token & invites$status == "pending")
  if (!length(idx)) return(NULL)
  row <- invites[idx[1], ]
  vencida <- invitacion_vencida(row$expires_at, ahora)
  if (is.na(vencida)) {
    # No token nor email in the log (T57): only that the date is unreadable.
    message("[INVITE] ", row$client_id %||% "?", ": an invitation has an unreadable expiry; its link is refused")
    return(NULL)
  }
  if (vencida) {
    modificar_pending_invites(function(inv) {
      inv$status[inv$token == token & inv$status == "pending"] <- "expired"
      inv
    })
    return(NULL)
  }
  row
}

accept_invite <- function(token) {
  found <- FALSE
  modificar_pending_invites(function(invites) {
    i <- which(invites$token == token)[1]
    if (is.na(i)) return(invites)
    found <<- TRUE
    invites$status[i]      <- "accepted"
    invites$accepted_at[i] <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    invites
  })
  invisible(found)
}

# =============================================================================
# Stage 10 — Contacts Database
# Per-client external contacts stored at <client_id>/contacts.rds
# These are people who receive notifications but do NOT log in (e.g. a CFO).
# =============================================================================

.schema_contacts <- function() {
  data.frame(
    id                       = character(),
    name                     = character(),
    email                    = character(),
    role                     = character(),
    receives_limit_alerts    = logical(),
    receives_audit_summaries = logical(),
    active                   = logical(),
    created_at               = character(),
    stringsAsFactors         = FALSE
  )
}

# For showing and for the limit alerts only: lenient (a failed read is the
# empty schema). Same key as the writes and T28's table (.s3_key: client id
# in lower case), and the cache .s3_write() clears.
read_contacts <- function(client_id = Sys.getenv("CLIENT_ID")) {
  raw <- .s3_read_with("contacts.rds", client_id = client_id)
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw))
    return(.schema_contacts())
  schema <- .schema_contacts()
  for (col in names(schema)) {
    if (!col %in% names(raw)) {
      raw[[col]] <- if (is.logical(schema[[col]])) NA else NA_character_
    }
  }
  raw
}

# CM20: every change to a client's contacts starts from what S3 holds right
# now (strict read: a failed read stop()s and nothing is saved) and is saved
# through .s3_write (the net: contacts only grow, deactivating is a status).
# No column S3's table carries is dropped. They used to be read leniently and
# saved with s3saveRDS(): with S3 unreachable, adding one contact left the
# client with only that one.
modificar_contacts <- function(client_id, cambio)
  modificar_tabla_completa("contacts.rds", client_id, .schema_contacts, cambio)

add_contact <- function(client_id, name, email, role = "",
                        receives_limit_alerts    = FALSE,
                        receives_audit_summaries = FALSE) {
  new_row  <- data.frame(
    id                       = uuid::UUIDgenerate(),
    name                     = trimws(name),
    email                    = tolower(trimws(email)),
    role                     = trimws(role),
    receives_limit_alerts    = isTRUE(receives_limit_alerts),
    receives_audit_summaries = isTRUE(receives_audit_summaries),
    active                   = TRUE,
    created_at               = as.character(Sys.time()),
    stringsAsFactors         = FALSE
  )
  modificar_contacts(client_id, function(df) .hd_admin_agregar(df, new_row))
  invisible(new_row$id)
}

# TRUE if the contact was active and is now saved inactive; FALSE (nothing
# written) if there was nothing to deactivate: already inactive, or no such
# id. Element-wise: isTRUE() on the column was one FALSE for 2+ contacts, so
# it never deactivated anything.
deactivate_contact <- function(client_id, contact_id) {
  cambio_hecho <- FALSE
  modificar_contacts(client_id, function(df) {
    idx <- which(df$id %in% contact_id & df$active %in% TRUE)
    if (!length(idx)) return(df)
    df$active[idx] <- FALSE
    cambio_hecho <<- TRUE
    df
  })
  invisible(cambio_hecho)
}

# ── get_limit_alert_recipients() ─────────────────────────────────────────────
# Returns deduplicated email addresses for user-limit warning notifications:
#   1. client_registry.contact_email for the client
#   2. active contacts with receives_limit_alerts = TRUE
#   3. hd-admin staff with can_manage_invites = TRUE and a non-NA email

get_limit_alert_recipients <- function(client_id) {
  emails <- character(0)

  registry <- tryCatch(read_client_registry(), error = function(e) NULL)
  if (!is.null(registry)) {
    row <- registry[registry$client_id == client_id, , drop = FALSE]
    if (nrow(row) && nzchar(row$contact_email[1] %||% ""))
      emails <- c(emails, tolower(trimws(row$contact_email[1])))
  }

  contacts <- tryCatch(read_contacts(client_id), error = function(e) NULL)
  if (!is.null(contacts) && nrow(contacts)) {
    # isTRUE() collapses to a single FALSE on a length>1 vector, which made
    # this filter return zero rows for every client with more than one
    # contact. Element-wise test, NA-safe.
    alert_contacts <- contacts[
      !is.na(contacts$active) & contacts$active &
      !is.na(contacts$receives_limit_alerts) & contacts$receives_limit_alerts,
      , drop = FALSE
    ]
    if (nrow(alert_contacts))
      emails <- c(emails, tolower(trimws(alert_contacts$email)))
  }

  emails <- c(emails, hd_staff_emails_with_perm("can_manage_invites"))

  unique(emails[nzchar(emails)])
}

# ── hd_staff_emails_with_perm() ───────────────────────────────────────────────
# Email addresses of live hd-admin staff holding a given permission.
#
# The two call sites used to filter on `hd_staff$can_manage_invites`, but that
# is NOT a column on usuarios.rds — it is a permission resolved from the tier
# (see auth_resolve_perms() in R/auth.R). `hd_staff$can_manage_invites` was
# therefore NULL, `isTRUE(NULL)` is FALSE, and the filter returned zero staff
# every single time: no user-limit alert or "solicito mas usuarios" mail has
# ever reached anyone. Resolve the permission per row instead.
hd_staff_emails_with_perm <- function(perm_key) {
  staff <- tryCatch(auth_load_usuarios(client_id = "hd-admin"), error = function(e) NULL)
  if (is.null(staff) || !nrow(staff)) return(character(0))

  live <- staff[
    (is.na(staff$deleted) | !staff$deleted) &
    (is.na(staff$activo)  |  staff$activo)  &
    !is.na(staff$email) & nzchar(staff$email),
    , drop = FALSE
  ]
  if (!nrow(live)) return(character(0))

  keep <- vapply(seq_len(nrow(live)), function(i) {
    perms <- tryCatch(
      auth_resolve_perms(live$tier[i], live$permisos[i] %||% "{}"),
      error = function(e) list()
    )
    isTRUE(perms[[perm_key]])
  }, logical(1))

  unique(tolower(trimws(live$email[keep])))
}

# =============================================================================
# Stage 11 — Hop Permissions
# Staff access requests and time-limited grants. Both files are stored at
# hd-admin/ (admin deployment only) and are never per-client.
# =============================================================================

.HOP_REQUESTS_KEY <- "hd-admin/hop_requests.rds"
.HOP_GRANTS_KEY   <- "hd-admin/hop_grants.rds"

.schema_hop_requests <- function() {
  data.frame(
    id             = character(),
    requester      = character(),
    requester_name = character(),
    clients_json   = character(),    # JSON array: '["networks","hopdesk"]'
    decisions_json = character(),    # JSON object per-client: '{"networks":"approved","hopdesk":"pending"}'
    message        = character(),
    requested_at   = as.POSIXct(character()),
    status         = character(),    # "pending" | "resolved"
    stringsAsFactors = FALSE
  )
}

.schema_hop_grants <- function() {
  data.frame(
    id         = character(),
    request_id = character(),
    grantee    = character(),
    client_id  = character(),
    granted_by = character(),
    granted_at = as.POSIXct(character()),
    expires_at = as.POSIXct(character()),
    revoked    = logical(),
    stringsAsFactors = FALSE
  )
}

load_hop_requests <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = .HOP_REQUESTS_KEY, bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw)) return(.schema_hop_requests())
  schema <- .schema_hop_requests()
  for (col in names(schema)) if (!col %in% names(raw)) raw[[col]] <- NA
  raw[, names(schema), drop = FALSE]
}

# cambio(requests) -> requests, on S3's current table (CM13); a failed save
# reaches the caller (it used to be a warning).
modificar_hop_requests <- function(cambio)
  modificar_hd_admin("hop_requests.rds", .schema_hop_requests, cambio)

# Records `decision` for client `cid` on request `req_id` of `requests`, and
# resolves it when every client in clients_v is decided. Pure: no I/O. Run
# inside modificar_hop_requests() so it applies to S3's current request.
hop_request_decidir <- function(requests, req_id, cid, clients_v, decision) {
  i <- which(requests$id == req_id)[1]
  if (is.na(i)) return(list(requests = requests, decisions = list(), all_done = FALSE))
  d <- tryCatch(as.list(jsonlite::fromJSON(requests$decisions_json[i] %||% "{}")),
                error = function(e) list())
  d[[cid]] <- decision
  requests$decisions_json[i] <- as.character(jsonlite::toJSON(d, auto_unbox = TRUE))
  done <- all(vapply(clients_v, function(c) (d[[c]] %||% "pending") != "pending", logical(1)))
  if (done) requests$status[i] <- "resolved"
  list(requests = requests, decisions = d, all_done = done)
}

load_hop_grants <- function() {
  raw <- tryCatch(
    suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = .HOP_GRANTS_KEY, bucket = .s3_bucket())
    )),
    error = function(e) NULL
  )
  if (is.null(raw) || !is.data.frame(raw)) return(.schema_hop_grants())
  schema <- .schema_hop_grants()
  for (col in names(schema)) if (!col %in% names(raw)) raw[[col]] <- NA
  raw[, names(schema), drop = FALSE]
}

# cambio(grants) -> grants, on S3's current table (CM13). It used to swallow
# a failed save (a warning), so the caller announced a grant never saved.
modificar_hop_grants <- function(cambio)
  modificar_hd_admin("hop_grants.rds", .schema_hop_grants, cambio)