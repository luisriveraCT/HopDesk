# =============================================================================
# R/apertura_lecturas.R -- T171 (P1-P4): the tables a session could not read
# when it opened.
#
# Most loaders turn a failed S3 read into an empty table: .s3_read_with()
# answers NULL both for "does not exist" and for "could not be read", and the
# loader normalises either into the empty schema. Phase 2 of the opening
# (app.R) still puts that empty table in the session -- the modules expect a
# data frame -- but now it knows. PERF16's register of failed reads
# (s3_fallos_marca() / s3_fallos_desde(), R/persistence.R) is asked around
# each load, and a table whose read failed is marked in the session
# (session$userData$hd_no_leidas). Then:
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
# The mark goes only when the session's copy is read again (the retry). A
# write inside an operation does not take it away: that write re-read S3, but
# the session's copy of the table is still the one that came out empty, and a
# later save of that copy would write it over S3.
# Only the session that failed: nothing here is process-wide. (Phase 2 also
# keeps a table that was not read out of the process cache, .cache_set();
# apertura_leida() answers that.)
# The window between a mark and the question is synchronous: apertura_cargar()
# calls the loader without yielding to Shiny, so no other session's read
# falls in between (the register is process-wide).
# =============================================================================

.APERTURA_REINTENTO_S <- 10

# The session's marks: an environment in session$userData, made on first use
# (crear = TRUE). Each entry, by table: list(tabla, llaves, cargar, poner, t,
# reintentada). NULL without a session (a job, a script, a fixture).
.apertura_registro <- function(session, crear = FALSE) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  if (!is.environment(ud)) return(NULL)
  if (!is.environment(ud$hd_no_leidas)) {
    if (!isTRUE(crear)) return(NULL)
    ud$hd_no_leidas <- new.env(parent = emptyenv())
  }
  ud$hd_no_leidas
}

# cargar() under a mark of PERF16's register: the full keys whose read failed
# under it (character(0) if none, or if the register is not loaded).
.apertura_medir <- function(cargar) {
  marca <- get0("s3_fallos_marca", mode = "function")
  desde <- get0("s3_fallos_desde", mode = "function")
  m <- if (is.function(marca) && is.function(desde)) marca() else NULL
  v <- tryCatch(cargar(), error = function(e) NULL)
  llaves <- if (is.null(m)) character() else as.character(desde(m))
  list(valor = v, llaves = unique(llaves[!is.na(llaves) & nzchar(llaves)]))
}

# P1 -- one table of Phase 2. cargar(): the load as Phase 2 always did it
# (its own tryCatch); poner(v): puts the value in the session, as always,
# read or not. A read that failed under it marks the table. Returns the value.
apertura_cargar <- function(session, tabla, cargar, poner) {
  r <- .apertura_medir(cargar)
  poner(r$valor)
  if (length(r$llaves)) {
    reg <- .apertura_registro(session, crear = TRUE)
    if (!is.null(reg))
      assign(tabla, list(tabla = tabla, llaves = r$llaves, cargar = cargar, poner = poner,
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

# The tables' names for the user, from the dictionary (comun.carga.tabla.*).
.apertura_nombres <- function(tablas)
  paste(vapply(tablas, function(t) tr(paste0("comun.carga.tabla.", t)), character(1)), collapse = ", ")

# One notice to the session. Its own function so a test can watch it.
.apertura_avisar <- function(session, texto, tipo = "warning", duracion = 15)
  tryCatch(shiny::showNotification(texto, type = tipo, duration = duracion, session = session),
           error = function(e) message("[LOAD] T171 notice not shown: ", conditionMessage(e)))

# P2 + P3 -- when Phase 2 ends. Nothing marked: nothing at all. Else one log
# line, one notice and ONE retry in .APERTURA_REINTENTO_S seconds (later::;
# programar() is for a test). Returns the marked tables.
apertura_fin_fase2 <- function(session, programar = function(f, s) later::later(f, s)) {
  tablas <- apertura_no_leidas(session)
  if (!length(tablas)) return(invisible(character()))
  message(sprintf("[LOAD] no leídas (T171): %s", paste(.apertura_llaves(session), collapse = ", ")))
  .apertura_avisar(session, tr("comun.carga.aviso.no_leidas", tablas = .apertura_nombres(tablas)))
  saltos <- .apertura_saltos(session)
  programar(function() {
    cerrada <- tryCatch(isTRUE(session$isClosed()), error = function(e) FALSE)
    if (cerrada) return(invisible())
    if (!identical(.apertura_saltos(session), saltos)) {
      message("[LOAD] T171 retry skipped: the session switched client since Phase 2")
      return(invisible())
    }
    tryCatch(apertura_reintentar(session),
             error = function(e) message("[LOAD] T171 retry failed: ", conditionMessage(e)))
  }, .APERTURA_REINTENTO_S)
  invisible(tablas)
}

# A client jump (app.R, Stage 4.4) puts another client's tables in the
# session. Phase 2's loads close over the HOME client, so a retry Phase 2
# programmed would put a home table into the session under the client jumped
# to, and lift its mark (the CM38 mix-up). The jump observer calls
# apertura_salto() first; a retry programmed before a jump does nothing. The
# marks stay, on the safe side: back home, the gate still refuses the whole
# copy until the page is reloaded.
apertura_salto <- function(session) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  if (is.environment(ud)) ud$hd_saltos <- .apertura_saltos(session) + 1L
  invisible(NULL)
}
.apertura_saltos <- function(session) {
  ud <- tryCatch(session$userData, error = function(e) NULL)
  n <- if (is.environment(ud)) ud$hd_saltos else NULL
  if (is.null(n)) 0L else n
}

# P3 -- the one retry. Each marked table not tried yet is loaded again under
# its own mark: read, it goes into the session and loses its mark; failed
# again, it stays marked (with the keys of both tries) and is not tried
# again. Run in the session's domain (its write gate, its language).
# Returns list(ya, siguen).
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
      if (length(r$llaves)) {
        e$llaves <- union(e$llaves, r$llaves); e$reintentada <- TRUE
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
      message(sprintf("[LOAD] siguen sin leerse (T171): %s", paste(.apertura_llaves(session), collapse = ", ")))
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
  message(sprintf("[T171] write refused: %s was not read when the session opened (%s)", full_key, marcada[1]))
  msg <- tryCatch(tr("comun.carga.no_guardado"), error = function(e)
    "No se guardó: esta tabla no se pudo leer al abrir y lo que ves puede estar incompleto. Recarga la página.")
  stop(structure(class = c("s3_no_leida", "error", "condition"),
                 list(message = msg, call = NULL, llave = full_key, tabla = marcada[1])))
}
