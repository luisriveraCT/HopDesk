# =============================================================================
# R/sync_bus.R
# Registry-based cross-session sync for shared mutable state.
#
# Every reactiveVal that must propagate across user sessions is registered once.
# A single polling observer per session checks all registered keys every N s;
# on version bump it re-reads from S3 and pushes to the local reactiveVal.
#
# Writers MUST call bump_sync_version(name) after every save_*() that mutates
# a registered key, otherwise other sessions stay stale.
#
# Cross-process compatibility: bump_sync_version() writes a tiny version stamp
# to S3 ("sync_versions.rds") so workers in OTHER R processes (e.g. multi-worker
# Shiny Server) can detect changes too.  The poller merges the S3 stamp with the
# in-memory counter before doing the per-key diff.
#
# Usage:
#   register_synced(name, s3_key, loader)   # call before setup_sync_bus()
#   bump_sync_version(name)                 # call after save_*()
#   setup_sync_bus(session, shared)         # call once per session from server()
# =============================================================================

.SYNC_REGISTRY <- list()

# Registered tables whose loader answers from .app_data_cache (.cache_get)
# before S3, and the cache key it uses. A reload must drop that entry first.
# tests/test_sync_cache.R fails if a .cache_get() key is missing here.
.SYNC_CACHE_KEYS <- c(moves_db = "moves", interco_v2 = "interco_v2")

# PERF16 (f): when this process last READ each client's stamp (cid -> time),
# so the sessions of one client share one read per window (half the poll: 4 s)
# instead of one read each per poll -- at most two per client every 8 s,
# however many sessions it has. Per client, never shared between clients
# (T163). Only a read that answered a stamp is kept; this process's own bump
# drops its client's entry (bump_sync_version()). Used by .sync_sondeo().
.sync_leido <- new.env(parent = emptyenv())

.sync_olvidar_cache <- function(name, client_id = NULL) {
  ck <- .SYNC_CACHE_KEYS[name]
  if (is.na(ck) || !exists(".app_data_cache", envir = .GlobalEnv)) return(invisible(FALSE))
  k <- tryCatch(.cache_scoped_key(ck, client_id), error = function(e) NULL)
  if (is.null(k) || is.null(.GlobalEnv$.app_data_cache[[k]])) return(invisible(FALSE))
  .GlobalEnv$.app_data_cache[[k]] <- NULL
  invisible(TRUE)
}

# T108: two values of a synced table are the same content when, as plain
# data frames ordered by id (a stable order: rows that share an id keep
# theirs), they are identical(). Anything else -- no id column, not a data
# frame, a signal like usuarios_db's time -- compares with identical() as is.
.sync_mismo_contenido <- function(a, b) {
  canon <- function(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    x <- x[order(as.character(x$id), method = "radix"), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  if (is.data.frame(a) && is.data.frame(b) && "id" %in% names(a) && "id" %in% names(b))
    return(identical(canon(a), canon(b)))
  identical(a, b)
}

# PERF-MEM: the registry is process-global and outlives every session, but
# server() registers its loaders on each session start, several as anonymous
# functions -- whose environment is that session's server() frame. Kept as is,
# the registry held whole closed sessions alive (measured: 207 MB after four
# closed). A loader gets everything through its arguments, so it is re-enclosed
# in its top-level environment: globalenv for app code, its namespace for a
# package function (unchanged). tests/test_perf_mem_registro.R fails if a loader
# written inside server() reads a name of server(), which this would break.
# Inline on purpose: several tests load register_synced() alone from this file.
register_synced <- function(name, s3_key, loader, per_session_loader = NULL) {
  sin_marco <- function(f) {
    if (is.function(f) && !is.primitive(f)) environment(f) <- topenv(environment(f))
    f
  }
  .SYNC_REGISTRY[[name]] <<- list(s3_key = s3_key, loader = sin_marco(loader),
                                   per_session_loader = sin_marco(per_session_loader))
  invisible(NULL)
}

# T163: the versions this process knows are PER CLIENT,
# .sync_versiones[[cid]][[table]] (a table not there is 0). They used to be one
# list for the whole process (.sync_versions): every client's stamp merged into
# it with max(), and every bump uploaded the whole list -- so a client whose
# numbers were lower than another's never saw a bump that came from another
# process (actualizar_erp's 13 < the other client's 57: the old ERP photo until
# an F5), and each client's stamp carried the other's numbers. cid is the prefix
# where the client's stamp lives in S3, taken from .s3_key() itself, so the
# memory and the file never name the client differently; NULL when .s3_key()
# refuses to guess (no client_id on the shared deployment).
.sync_cid <- function(client_id = NULL) {
  k <- tryCatch(.s3_key(S3_KEYS$sync_versions, client_id = client_id), error = function(e) NULL)
  if (!is.character(k) || length(k) != 1L || !grepl("/", k, fixed = TRUE)) return(NULL)
  sub("/.*$", "", k)
}
.sync_versiones_de <- function(cid) {
  if (is.null(cid)) return(list())
  todo <- get0(".sync_versiones", envir = .GlobalEnv, inherits = FALSE)
  if (is.null(todo)) list() else (todo[[cid]] %||% list())
}
.sync_versiones_poner <- function(cid, versiones) {
  todo <- get0(".sync_versiones", envir = .GlobalEnv, inherits = FALSE) %||% list()
  todo[[cid]] <- versiones
  assign(".sync_versiones", todo, envir = .GlobalEnv)
  invisible(versiones)
}
# The version this process knows for one table of one client; `si_no` when it
# knows none (the offline queue wants NA there, the seed's mark 0).
sync_version <- function(name, client_id = NULL, si_no = 0L) {
  v <- .sync_versiones_de(.sync_cid(client_id))[[name]]
  if (is.null(v)) si_no else as.integer(v)
}

# Returns invisibly whether ITS OWN version-stamp write to S3 succeeded --
# TRUE/FALSE, not just NULL. Every existing caller (~90 call sites across the
# app) ignores this return value already, so this is purely additive: it
# exists so a caller that DOES care (R/offline_queue.R's replay path, added
# alongside this) can tell "the data saved fine, but the cross-session
# staleness broadcast for it didn't" apart from "everything worked," instead
# of that distinction being silently swallowed here.
#
# T108: `name` may be several tables changed by one save (the wizard writes
# liabilities and provisions): the stamp is read, merged and written ONCE for
# all of them -- the same merge per name, the same "not read, not written".
# One name behaves exactly as before. An unregistered name warns and is
# left out; with none left, FALSE.
bump_sync_version <- function(name, client_id = NULL) {
  fuera <- name[!name %in% names(.SYNC_REGISTRY)]
  for (nm in fuera) warning("[sync_bus] bump_sync_version called for unregistered key: ", nm)
  name <- setdiff(name, fuera)
  if (!length(name)) return(invisible(FALSE))
  # T103 (F2): the stamp is ONE file holding every table's version, and this
  # used to upload this process's whole list as it stood. A process that had
  # not merged S3's lately -- a fresh one (a script, a job, an app that saves
  # or replays its offline queue before its first 8 s poll) or a worker
  # between polls -- wrote back older numbers for the tables it had not seen
  # move: those versions went back in S3 and the bumps behind them were never
  # seen by anyone else; from a fresh process its own name restarted at 1 too.
  # Now S3's stamp is merged first (strict read, the larger number per name)
  # and only then incremented and uploaded. A read that fails is never an
  # empty stamp (T72's rule): the bump stays in this process's memory (its
  # own sessions see it) and nothing is uploaded -- FALSE, as for a failed
  # write. Fixtures that take this file without R/persistence.R (no strict
  # reader) keep the old path.
  # AWS1: the stamp goes up with If-Match (the read below takes its ETag).
  # Another writer between the read and the write is a 412: read, merge and
  # bump again (up to 3 times), so neither bump is lost. A higher number than
  # strictly needed is harmless: readers only compare.
  # T163: all of it on this client's own versions -- the stamp it uploads
  # holds only its numbers. Without a tenant (.s3_key() refuses: no client_id
  # on the shared deployment; tests/test_sync_bump_cid.R keeps every call
  # naming one) there is no client to bump for: nothing in memory, FALSE.
  cid <- .sync_cid(client_id)
  if (is.null(cid)) {
    message("[sync_bus] version stamp: no tenant to bump (", paste(name, collapse = ", "), ") for -- client_id missing")
    return(invisible(FALSE))
  }
  # PERF16 (f): the bump is in this process's memory at once (its sessions
  # compare against it); it also drops the client's kept stamp read, so the
  # next tick of any of its sessions reads S3 again instead of waiting out
  # the window. Inline: several tests load this function alone.
  on.exit({
    leido <- get0(".sync_leido", envir = .GlobalEnv, inherits = FALSE)
    if (is.environment(leido) && exists(cid, envir = leido, inherits = FALSE)) rm(list = cid, envir = leido)
  }, add = TRUE)
  ok <- FALSE
  # AWS1b: the tries are one write operation (each re-read notes the ETag again).
  cerrar <- get0("s3_op_abrir", mode = "function", ifnotfound = function() function() invisible(NULL))()
  on.exit(cerrar(), add = TRUE)
  for (intento in 1:3) {
  v <- .sync_versiones_de(cid)
  if (exists(".s3_leer_para_escribir", mode = "function")) {
    en_s3 <- tryCatch(.s3_leer_para_escribir(S3_KEYS$sync_versions, cid), error = function(e) e)
    if (inherits(en_s3, "error")) {
      for (nm in name) v[[nm]] <- (v[[nm]] %||% 0L) + 1L
      .sync_versiones_poner(cid, v)
      message("[sync_bus] version stamp not read, so not written (", paste(name, collapse = ", "), "): ", conditionMessage(en_s3))
      return(invisible(FALSE))
    }
    if (is.list(en_s3))
      for (nm in names(en_s3)) {
        x <- suppressWarnings(as.integer(en_s3[[nm]]))
        if (length(x) == 1L && !is.na(x) && x > (v[[nm]] %||% 0L))
          v[[nm]] <- x
      }
  }
  for (nm in name)
    v[[nm]] <- (v[[nm]] %||% 0L) + 1L
  .sync_versiones_poner(cid, v)

  # Write a cross-process stamp to S3 so other R workers detect this bump.
  # Suppress the verbose .s3_write log and swallow errors so a transient S3
  # failure never breaks the save that triggered this bump.
  ok <- tryCatch({
    suppressMessages(.s3_write(v, S3_KEYS$sync_versions, client_id = cid))
    TRUE
  }, s3_conflicto = function(e) NA, error = function(e) {
    message("[sync_bus] version stamp write failed: ", e$message)
    FALSE
  })
  if (!is.na(ok)) break
  ok <- FALSE
  message("[sync_bus] version stamp changed in between (412): read again (", intento, "/3)")
  }

  invisible(ok)
}

# PERF16: the line of a poll that reloaded something -- never of an empty poll.
#   [SYNC] utc=2026-12-10T15:07:59.512Z recarga=2 tablas=moves_db:57>58:igual,manual_inv:3>4:cambio s=8 cid=networks
# Per table: the version this session held > the one it reloaded to, and what the
# reload did -- cambio: new content, the reactive was written (all that reads it
# recomputes); igual: the same content, nothing invalidated (T108); falla: the
# loader answered NULL. Only table names and numbers. s= and cid= close the line
# as in [TIEMPO] and [SALIDAS] (R/diagnostico_cliente.R), so vel_prod.R joins it
# to its session the same way; utc= is the line's own time. Inline fallbacks keep
# this file loadable alone (several tests source only R/sync_bus.R).
.sync_linea <- function(recargas, sesion_n = NA, cid = NULL) {
  utc <- if (is.function(get0(".diag_utc", mode = "function"))) .diag_utc() else
    format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
  sfx <- if (is.function(get0(".diag_sfx", mode = "function"))) .diag_sfx(sesion_n, function() cid) else
    sprintf(" s=%s cid=%s",
            if (is.numeric(sesion_n) && length(sesion_n) == 1L && !is.na(sesion_n)) as.integer(sesion_n) else "-",
            if (is.character(cid) && length(cid) == 1L && !is.na(cid) && nzchar(cid)) cid else "-")
  sprintf("[SYNC] utc=%s recarga=%d tablas=%s%s", utc, length(recargas), paste(recargas, collapse = ","), sfx)
}

# One poll of one session. PERF16: out of the observer, so a test drives it
# directly. `local`: the versions this session holds for client `cid` (table ->
# version); `cid`: the tenant whose stamp is read and whose versions compare
# (T163: .sync_cid(), never NULL here); `cargar_cid`: the client_id the
# loaders and the caches get (the jumped-to client, or NULL); `ventana_s`:
# PERF16 (f)'s window, 0 = read the stamp every time; `ahora`: this tick's time.
# Returns list(local = the new local versions, recargas = "table:local>global:what"
# for each table reloaded, as .sync_linea() writes them).
.sync_sondeo <- function(local, shared, cid, cargar_cid = NULL, ventana_s = 0, ahora = Sys.time()) {
  # ── PERF16 (f): one stamp read per process and client in the window ─────
  # A session of the same client in this process read it less than ventana_s
  # ago: its numbers are already merged into this process's versions (below),
  # so this tick compares against them without a GET of its own. A bump from
  # another process is then seen at most ventana_s + poll after it (4 + 8 =
  # 12 s; it was 8); one of this process's own, at once (bump_sync_version()
  # drops the kept read and its number is already in memory).
  leido <- get0(".sync_leido", envir = .GlobalEnv, inherits = FALSE)
  hace  <- if (ventana_s > 0 && is.environment(leido)) leido[[cid]] else NULL
  hace  <- if (is.null(hace)) Inf else as.numeric(difftime(ahora, hace, units = "secs"))

  # ── Cross-process merge ─────────────────────────────────────────────────
  # The missing-key cache in .s3_read() permanently marks absent keys so
  # subsequent reads return NULL without hitting S3.  sync_versions.rds is
  # created lazily on the first bump, so we must clear that gate before
  # every poll to allow discovery once the file appears in S3.
  # cid is effective_client_id (see setup_sync_bus()'s caller in app.R),
  # so it is the tenant this tick belongs to. Passing it explicitly -- rather
  # than letting .s3_key() fall back to CLIENT_ID -- is what keeps a session on
  # the shared deployment from polling (and merging) hd-admin's version stamps
  # instead of its own. Before auth resolves there is no tenant: the observer
  # (setup_sync_bus) does not call this tick at all.
  s3_versions <- NULL
  if (!(hace >= 0 && hace < ventana_s)) {
    sv_full_key <- tryCatch(.s3_key(S3_KEYS$sync_versions, client_id = cid), error = function(e) NULL)
    if (!is.null(sv_full_key))
      suppressWarnings(
        rm(list = intersect(sv_full_key, ls(.s3_missing_cache)),
           envir  = .s3_missing_cache)
      )

    s3_versions <- tryCatch(
      suppressWarnings(.s3_read_with(S3_KEYS$sync_versions, client_id = cid)),
      error = function(e) NULL
    )
    # Kept only when it answered a stamp: after a failure (or with no stamp
    # yet) the next tick reads again.
    if (is.list(s3_versions) && ventana_s > 0 && is.environment(leido)) assign(cid, ahora, envir = leido)
  }
  # T163: merged into THIS client's versions only (the larger number per name).
  v <- .sync_versiones_de(cid)
  if (!is.null(s3_versions) && is.list(s3_versions)) {
    movio <- FALSE
    for (nm in names(s3_versions)) {
      s3_ver <- suppressWarnings(as.integer(s3_versions[[nm]]))
      if (length(s3_ver) == 1L && !is.na(s3_ver) && s3_ver > (v[[nm]] %||% 0L)) {
        v[[nm]] <- s3_ver; movio <- TRUE
      }
    }
    if (movio) .sync_versiones_poner(cid, v)
  }

  recargas <- character()
  # ── Per-key reload ──────────────────────────────────────────────────────
  for (name in names(.SYNC_REGISTRY)) {
    entry      <- .SYNC_REGISTRY[[name]]
    global_ver <- v[[name]] %||% 0L
    local_ver  <- local[[name]] %||% 0L
    if (global_ver == local_ver) next

    # .s3_read_with()/.s3_read() (what every loader() ultimately calls)
    # check the process-global preload cache BEFORE touching S3, and that
    # cache is only cleared by THIS process's own .s3_write() for the
    # exact key -- so a version-triggered reload here would otherwise
    # keep serving a stale preloaded snapshot forever, even for a change
    # made out-of-band (a direct S3 edit, or another R worker process)
    # that correctly bumped the version stamp. Clear it explicitly so this
    # reload is always a guaranteed S3 hit (found 2026-07-24, a real
    # incident: an out-of-band manual_inv repair was never picked up by
    # any already-running session even after adding manual_inv here).
    key_full <- tryCatch(
      .s3_key(entry$s3_key, client_id = cargar_cid),
      error = function(e) NULL
    )
    if (!is.null(key_full))
      suppressWarnings(rm(list = intersect(key_full, ls(.s3_preload_cache)), envir = .s3_preload_cache))
    # PERF11: nor this session's read-ahead (a version moved: S3, never the batch).
    if (!is.null(key_full) && is.function(get0(".s3_previa_olvidar", mode = "function")))
      .s3_previa_olvidar(key_full)
    # And .app_data_cache, which some loaders read first (see .SYNC_CACHE_KEYS).
    .sync_olvidar_cache(name, cargar_cid)

    # When in a jump context, pass the jumped-to client so the reload fetches
    # data from the correct prefix (not the env-var CLIENT_ID prefix).
    new_value <- tryCatch(
      if (!is.null(cargar_cid))
        entry$loader(client_id = cargar_cid)
      else
        entry$loader(),
      error = function(e) NULL
    )
    # If global loader returned NULL and a per-session loader is registered,
    # try it with the shared reactive list (has access to current_user() etc.)
    if (is.null(new_value) && is.function(entry$per_session_loader)) {
      new_value <- tryCatch(entry$per_session_loader(shared), error = function(e) NULL)
    }

    # T108: the reload invalidates only when the content changed. A save
    # leaves the saving session holding what it wrote, as a load returns
    # it; its own bump used to reload that same table in another row
    # order, which recomputed the whole app a second time. Another
    # session's bump brings different content, so it always lands.
    que <- "falla"
    if (!is.null(new_value)) {
      que <- "igual"
      rv <- shared[[name]]
      if (is.function(rv)) {
        actual <- tryCatch(shiny::isolate(rv()), error = function(e) NULL)
        if (!.sync_mismo_contenido(actual, new_value)) { rv(new_value); que <- "cambio" }
      }
    }
    # Always advance local_ver even on load failure to avoid hammering S3
    # every tick when a key is persistently unreadable.
    local[[name]] <- global_ver
    recargas <- c(recargas, sprintf("%s:%s>%s:%s", name, format(local_ver), format(global_ver), que))
  }
  list(local = local, recargas = recargas)
}

# active_client_rv: optional reactive (function) that returns the current session
# client context slug when a staff member has jumped to another client.
# When non-NULL and returning a non-empty string different from CLIENT_ID, the
# per-key loaders are called with client_id = active_cid so the reload fetches
# data from the correct prefix rather than the env-var default.
# sesion_n: this process's session number (app.R's .sn), for [SYNC]'s s=.
# PERF16 (f): the sessions of one client in this process share the stamp read
# for half the poll (.sync_sondeo()'s ventana_s).
setup_sync_bus <- function(session, shared, poll_ms = 8000,
                           active_client_rv = NULL, sesion_n = NA) {
  # T163: what this process knew of EVERY client when the session was born. A
  # client's part becomes the session's own versions the first time it polls
  # for that client -- its home, or a client staff jumps to -- as the whole
  # list used to be copied at birth (a bump after birth still reloads).
  nacimiento <- get0(".sync_versiones", envir = .GlobalEnv, inherits = FALSE) %||% list()
  local_versions <- list()   # cid -> table -> the version this session holds

  observe({
    invalidateLater(poll_ms, session)

    # Resolve current client context for this session tick.
    active_cid <- tryCatch(
      if (is.function(active_client_rv)) active_client_rv() else NULL,
      error = function(e) NULL
    )
    env_cid <- tolower(trimws(Sys.getenv("CLIENT_ID")))
    in_jump_context <- !is.null(active_cid) && nzchar(active_cid) &&
                       tolower(active_cid) != env_cid

    # No tenant yet (before sign-in on the shared deployment, .s3_key()
    # refuses to guess): nothing to sync this tick.
    cid <- .sync_cid(active_cid)
    if (is.null(cid)) return(invisible(NULL))
    if (is.null(local_versions[[cid]])) local_versions[[cid]] <<- nacimiento[[cid]] %||% list()

    r <- .sync_sondeo(local_versions[[cid]], shared, cid = cid,
                      cargar_cid = if (in_jump_context) active_cid else NULL,
                      ventana_s = poll_ms / 2000)   # PERF16 (f): half the poll
    local_versions[[cid]] <<- r$local
    if (length(r$recargas)) message(.sync_linea(r$recargas, sesion_n, cid))
  })

  invisible(NULL)
}
