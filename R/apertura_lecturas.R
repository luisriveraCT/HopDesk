# =============================================================================
# R/apertura_lecturas.R -- T171 (P1-P4): the tables a session could not read
# when it opened; T175: the same when a staff member jumps to a client.
#
# Most loaders turn a failed S3 read into an empty table: .s3_read_with()
# answers NULL both for "does not exist" and for "could not be read", and the
# loader normalises either into the empty schema. Phase 2 of the opening
# (app.R) still puts that empty table in the session -- the modules expect a
# data frame -- but now it knows. PERF16's register of failed reads
# (s3_fallos_marca() / s3_fallos_desde(), R/persistence.R) is asked around
# each load, and a table whose read failed is marked in the session
# (session$userData$hd_no_leidas). A load that stop()s is marked too (T175:
# the strict reads of a jump, and a SAP snapshot, which the register does not
# see). Then:
#   P2  when Phase 2 ends: one notice naming the tables, and one log line
#       "[LOAD] no leídas (T171): <full keys>";
#   P3  one retry 10 s later. A table that reads then goes into the session
#       and loses its mark ("ya se leyó"); one that fails again stays marked
#       and the notice asks for a reload. No more tries: never S3 in a loop.
#       A client jump before the retry cancels it (apertura_salto());
#   P4  .s3_write() refuses a write of a marked key made OUTSIDE a write
#       operation -- a save of the session's whole copy, which may be the
#       empty table -- with class s3_no_leida (apertura_escritura_permitida(),
#       below). INSIDE an operation (modificar_*() or a save with `base`) the
#       write re-read S3 strictly and applied only its own change, so it goes.
# T175 -- the client jump (app.R, Stage 4.4) goes through the same: it starts
# with apertura_salto() (the previous context's marks go, its retry is
# cancelled), loads every table with salto_cargar() (marked with the keys of
# the client jumped to), and ends with apertura_fin_salto(): one notice, one
# log line "[CTX] no leídas (T175): ...", one retry. shared$tabla_no_leida()
# (app.R) answers the screens that must not save from a table not read.
# The mark goes only when the session's copy is read again (the retry, or the
# next jump). A write inside an operation does not take it away: that write
# re-read S3, but the session's copy of the table is still the one that came
# out empty, and a later save of that copy would write it over S3.
# Only the session that failed: nothing here is process-wide. (Phase 2 also
# keeps a table that was not read out of the process cache, .cache_set();
# apertura_leida() answers that.)
# The window between a mark and the question is synchronous: apertura_cargar()
# calls the loader without yielding to Shiny, so no other session's read
# falls in between (the register is process-wide).
# =============================================================================

.APERTURA_REINTENTO_S <- 10

# The session's marks: an environment in session$userData, made on first use
# (crear = TRUE). Each entry, by table: list(tabla, llaves, error, cargar,
# poner, t, reintentada). NULL without a session (a job, a script, a fixture).
.apertura_registro <- function(session, crear = FALSE) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  if (!is.environment(ud)) return(NULL)
  if (!is.environment(ud$hd_no_leidas)) {
    if (!isTRUE(crear)) return(NULL)
    ud$hd_no_leidas <- new.env(parent = emptyenv())
  }
  ud$hd_no_leidas
}

# cargar() under a mark of PERF16's register: its value, the full keys whose
# read failed under it (character(0) if none, or if the register is not
# loaded), and the message of its error if it stop()ped (else NULL; the value
# is NULL then).
.apertura_medir <- function(cargar) {
  marca <- get0("s3_fallos_marca", mode = "function")
  desde <- get0("s3_fallos_desde", mode = "function")
  m <- if (is.function(marca) && is.function(desde)) marca() else NULL
  error <- NULL
  v <- tryCatch(cargar(), error = function(e) { error <<- conditionMessage(e); NULL })
  llaves <- if (is.null(m)) character() else as.character(desde(m))
  list(valor = v, llaves = unique(llaves[!is.na(llaves) & nzchar(llaves)]), error = error)
}

# P1 -- one table. cargar(): the load (Phase 2's carry their own tryCatch);
# poner(v): puts the value in the session, as always, read or not. A read
# that failed under it, or a load that stop()ped, marks the table. On a stop,
# al_fallar() runs instead of poner(NULL) when given (the jump's empty copy,
# CM38). Returns the value.
apertura_cargar <- function(session, tabla, cargar, poner, al_fallar = NULL) {
  r <- .apertura_medir(cargar)
  if (!is.null(r$error) && is.function(al_fallar)) al_fallar() else poner(r$valor)
  if (length(r$llaves) || !is.null(r$error)) {
    reg <- .apertura_registro(session, crear = TRUE)
    if (!is.null(reg))
      assign(tabla, list(tabla = tabla, llaves = r$llaves, error = r$error, cargar = cargar, poner = poner,
                         t = Sys.time(), reintentada = FALSE), envir = reg)
  }
  invisible(r$valor)
}

# FALSE when the session has `tabla` marked (its read failed); TRUE otherwise.
apertura_leida <- function(session, tabla) {
  reg <- .apertura_registro(session)
  is.null(reg) || !exists(tabla, envir = reg, inherits = FALSE)
}

# The session's marked tables (sorted) and their full keys.
apertura_no_leidas <- function(session) {
  reg <- .apertura_registro(session)
  if (is.null(reg)) return(character())
  sort(ls(reg, all.names = TRUE))
}
.apertura_llaves <- function(session) {
  reg <- .apertura_registro(session)
  if (is.null(reg)) return(character())
  unique(unlist(lapply(ls(reg, all.names = TRUE), function(t) get(t, envir = reg)$llaves), use.names = FALSE))
}
# For the log line: every full key, and the tables marked by an error with no
# key in the register (a SAP snapshot; an error that was not a read).
.apertura_linea <- function(session) {
  reg <- .apertura_registro(session)
  if (is.null(reg)) return("")
  sin <- Filter(function(t) !length(get(t, envir = reg)$llaves), sort(ls(reg, all.names = TRUE)))
  paste(c(.apertura_llaves(session), if (length(sin)) paste0(sin, " (sin llave)")), collapse = ", ")
}

# The tables' names for the user, from the dictionary (comun.carga.tabla.*).
.apertura_nombres <- function(tablas)
  paste(vapply(tablas, function(t) tr(paste0("comun.carga.tabla.", t)), character(1)), collapse = ", ")

# One notice to the session. Its own function so a test can watch it.
.apertura_avisar <- function(session, texto, tipo = "warning", duracion = 15)
  tryCatch(shiny::showNotification(texto, type = tipo, duration = duracion, session = session),
           error = function(e) message("[LOAD] T171 notice not shown: ", conditionMessage(e)))

# P2 + P3 -- when a set of loads ends (Phase 2, or a jump). Nothing marked:
# nothing at all. Else one log line, one notice and ONE retry in
# .APERTURA_REINTENTO_S seconds (later::; programar() is for a test), which
# does nothing if the session jumped since. Returns the marked tables.
.apertura_fin <- function(session, linea, programar) {
  tablas <- apertura_no_leidas(session)
  if (!length(tablas)) return(invisible(character()))
  message(sprintf("%s: %s", linea, .apertura_linea(session)))
  .apertura_avisar(session, tr("comun.carga.aviso.no_leidas", tablas = .apertura_nombres(tablas)))
  saltos <- .apertura_saltos(session)
  programar(function() {
    cerrada <- tryCatch(isTRUE(session$isClosed()), error = function(e) FALSE)
    if (cerrada) return(invisible())
    if (!identical(.apertura_saltos(session), saltos)) {
      message("[LOAD] T171 retry skipped: the session switched client since these loads")
      return(invisible())
    }
    tryCatch(apertura_reintentar(session),
             error = function(e) message("[LOAD] T171 retry failed: ", conditionMessage(e)))
  }, .APERTURA_REINTENTO_S)
  invisible(tablas)
}
apertura_fin_fase2 <- function(session, programar = function(f, s) later::later(f, s))
  .apertura_fin(session, "[LOAD] no leídas (T171)", programar)
# T175 -- the end of a jump: the same, with the jump's own log line.
apertura_fin_salto <- function(session, programar = function(f, s) later::later(f, s))
  .apertura_fin(session, "[CTX] no leídas (T175)", programar)
# T188 -- the session's permission sources read again after a save in
# Usuarios (app.R, .permisos_releer_obs): the same, with its own log line.
apertura_fin_permisos <- function(session, programar = function(f, s) later::later(f, s))
  .apertura_fin(session, "[LOAD] no leídas (T188)", programar)

# A client jump (app.R, Stage 4.4) puts another client's tables in the
# session. The marks there were of the context left: their keys and their
# loads (which close over that client) are another client's. The jump
# observer calls apertura_salto() before any load: the jump is counted, so a
# retry programmed before it does nothing (it would put the other client's
# table under this one -- the CM38 mix-up), and the marks go (T175): every
# table that can be marked is loaded again by the jump, and marked again if
# its read fails.
apertura_salto <- function(session) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  if (is.environment(ud)) ud$hd_saltos <- .apertura_saltos(session) + 1L
  reg <- .apertura_registro(session)
  if (!is.null(reg)) rm(list = ls(reg, all.names = TRUE), envir = reg)
  invisible(NULL)
}
.apertura_saltos <- function(session) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  n <- if (is.environment(ud)) ud$hd_saltos else NULL
  if (is.null(n)) 0L else n
}

# T175 -- one table of a jump. cargar(): the load of the client jumped to,
# with no tryCatch of its own (a stop() marks it); rv: its reactiveVal.
# Read: rv gets valor(v) (NULL = this client has no data -- clears the
# previous client's). Not read: a failed read the loader swallowed gives its
# empty table, as before; a stop() gives an empty copy, never the previous
# client's value (CM38) -- `vacio`, or the current table with no rows (its
# columns, so every reader still works), or NULL. Either way it is marked.
salto_cargar <- function(session, tabla, cargar, rv, vacio = NULL, valor = function(v) v) {
  vaciar <- function() {
    actual <- shiny::isolate(rv())
    rv(if (!is.null(vacio)) vacio else if (is.data.frame(actual)) actual[0, , drop = FALSE] else NULL)
  }
  apertura_cargar(session, tabla, cargar, function(v) rv(valor(v)), al_fallar = vaciar)
  reg <- .apertura_registro(session)
  e <- if (!is.null(reg) && exists(tabla, envir = reg, inherits = FALSE)) get(tabla, envir = reg) else NULL
  if (is.null(e)) message(sprintf("[CTX]   %s OK", tabla))
  else message(sprintf("[CTX]   %s WARN: %s", tabla, e$error %||% paste("not read:", paste(e$llaves, collapse = ", "))))
  invisible(is.null(e))
}

# P3 -- the one retry. Each marked table not tried yet is loaded again under
# its own mark: read, it goes into the session and loses its mark; failed
# again (a failed read or a stop()), it stays marked (with the keys of both
# tries) and is not tried again. Run in the session's domain (its write gate,
# its language). Returns list(ya, siguen).
apertura_reintentar <- function(session) {
  correr <- function() {
    reg <- .apertura_registro(session)
    ya <- character(); siguen <- character()
    if (is.null(reg)) return(list(ya = ya, siguen = siguen))
    for (tabla in sort(ls(reg, all.names = TRUE))) {
      e <- get(tabla, envir = reg)
      if (isTRUE(e$reintentada)) next
      # From S3, never a copy another session's batch left in the preload
      # cache: for a synced table that copy may be older than the version the
      # session's bus already holds, and the bus would never reload it (the
      # 2026-08-20 incident; Phase 2 clears those keys before its loads too).
      pre <- get0(".s3_preload_cache", mode = "environment")
      if (!is.null(pre)) suppressWarnings(rm(list = intersect(e$llaves, ls(pre, all.names = TRUE)), envir = pre))
      r <- .apertura_medir(e$cargar)
      if (length(r$llaves) || !is.null(r$error)) {
        e$llaves <- union(e$llaves, r$llaves); e$error <- r$error %||% e$error; e$reintentada <- TRUE
        assign(tabla, e, envir = reg)
        siguen <- c(siguen, tabla)
      } else {
        e$poner(r$valor)
        rm(list = tabla, envir = reg)
        ya <- c(ya, tabla)
      }
    }
    if (length(ya)) {
      message(sprintf("[LOAD] leídas al reintentar (T171): %s", paste(ya, collapse = ", ")))
      .apertura_avisar(session, tr("comun.carga.aviso.ya_leidas", tablas = .apertura_nombres(ya)), tipo = "message", duracion = 8)
    }
    if (length(siguen)) {
      message(sprintf("[LOAD] siguen sin leerse (T171): %s", .apertura_linea(session)))
      .apertura_avisar(session, tr("comun.carga.aviso.siguen_no_leidas", tablas = .apertura_nombres(siguen)), tipo = "error", duracion = NULL)
    }
    list(ya = ya, siguen = siguen)
  }
  if (inherits(session, c("ShinySession", "session_proxy", "MockShinySession")))
    shiny::withReactiveDomain(session, shiny::isolate(correr()))
  else correr()
}

# P4 -- asked by .s3_write() before anything touches S3. A write of a key the
# running session has marked, made outside a write operation, stops with
# class s3_no_leida: nothing is written, nothing is queued, and every caller
# that shows a failed save shows this one. No session, no mark, or inside an
# operation (.s3_escritura_op$id, the marker of modificar_*() and of the
# saves with `base`): it goes.
apertura_escritura_permitida <- function(full_key) {
  s <- tryCatch(shiny::getDefaultReactiveDomain(), error = function(e) NULL)
  if (is.null(s)) return(invisible(TRUE))
  reg <- .apertura_registro(s)
  if (is.null(reg) || !length(ls(reg, all.names = TRUE))) return(invisible(TRUE))
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op) && !is.null(op$id)) return(invisible(TRUE))
  marcada <- Filter(function(t) full_key %in% get(t, envir = reg)$llaves, ls(reg, all.names = TRUE))
  if (!length(marcada)) return(invisible(TRUE))
  message(sprintf("[T171] write refused: %s was not read by this session (%s)", full_key, marcada[1]))
  msg <- tryCatch(tr("comun.carga.no_guardado"), error = function(e)
    "No se guardó: esta tabla no se pudo leer y lo que ves puede estar incompleto. Recarga la página.")
  stop(structure(class = c("s3_no_leida", "error", "condition"),
                 list(message = msg, call = NULL, llave = full_key, tabla = marcada[1])))
}
