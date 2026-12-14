# =============================================================================
# R/perfil_apertura.R  (PERF19a)
# Where R spends a real opening in prod, measured by R itself: the profiler
# (utils::Rprof) runs from the start of an app session until its data are on
# screen, and ONE line goes to the log:
#   [PERFIL] utc=2026-12-14T17:02:11.120Z frio=no motivo=quieta dur=31.6s
#     muestras=1580 ocupado=20.1s app=12.0s shiny=4.1s s3=4.0s espera=11.5s
#     top=.load_ic_data:3.1,compute_confirmed_flags:2.0 top_s3=s3_lote_leer:2.0
#     tira=SSAAAa--AA... vivas=1 concurrencia=no resumen_ms=120 s=8
# Why (tablas/reportes/PERF19_paso0.md): a warm opening takes 21 s after
# Phase 2 in prod and ~6 s in the lab, and the browser's numbers cannot say
# what R was doing in that time ([SALIDAS] bloqueado is not R's busy time).
#
# The rules it keeps (approved with them, 2026-12-14):
#   1. One switch: HOPDESK_PERFIL_APERTURA=0 (or no/false/off) turns it off.
#      If any part fails, the opening goes on as if it did not exist: every
#      entry point is inside tryCatch, and the profiler is stopped
#      (Rprof(NULL)) in `finally`.
#   2. One profile at a time per process (Rprof is one per process), and at
#      most one every `hopdesk.perfil_cada_s` seconds (600). A profile lasts
#      at most `hopdesk.perfil_tope_s` seconds (120): then it closes by itself.
#   3. The profiler's file goes to tempdir() and is ALWAYS deleted (closing,
#      failing, or the process ending). The line carries only the names of the
#      app's own functions (read from its source files, never from data),
#      seconds and counts: no client, no user, no key, no value.
# Which samples are which (as in the lab, tablas/scripts/vel_esperas.R):
#   s3     a curl frame on the stack: R waiting on an S3 request;
#   espera only Shiny's/later's loop: R free, waiting for something to do;
#   app    a function of the app's own code on the stack (labelled with it);
#   shiny  anything else: Shiny's own work (rendering, sending, flushing).
# tira = one character per second from the session's start: the class with
# most samples in it (S s3, A app, a shiny, - espera).
# s= is the session number of [TIEMPO]/[SALIDAS]: tablas/scripts/vel_perfiles.R
# joins them. frio=si: the first app session of this R process.
# Off in a process that already runs its own Rprof (the lab's full profile):
# its runner sets HOPDESK_PERFIL_APERTURA=0.
# =============================================================================

PERFIL_INTERVALO_S <- 0.02
PERFIL_TIRA_MAX <- 120L

# The process's state: numbers and a file name, nothing that holds a session.
.perfil <- new.env(parent = emptyenv())
.perfil$activo <- NULL          # the session number being profiled, or NULL
.perfil$archivo <- NULL         # the profiler's file while one runs
.perfil$t_ini <- NA_real_
.perfil$ultimo <- NA_real_      # when the last profile started
.perfil$n_app <- 0L             # app sessions started in this process
.perfil$frio <- FALSE
.perfil$vivas <- 0L             # other sessions open when it started
.perfil$otras <- 0L             # app sessions started while it ran
.perfil$cancelar_tope <- NULL
.perfil$funciones <- NULL       # the app's function names (cached)
# The app's folder, taken now: app.R sources this file with a relative path,
# so the working directory is the app's here -- later it may not be (the T15
# harness moves it; the first run showed app=0.0s because of that).
.perfil$raiz <- getwd()
# Seams for the tests: the profiler, the clock, the timer.
.perfil$rprof <- function(...) utils::Rprof(...)
.perfil$ahora <- function() as.numeric(Sys.time())
.perfil$despues <- function(f, s) later::later(f, s)

# The process ends with a profile open (no close came): stop it and delete
# the file. (R also deletes tempdir() when it exits normally.)
reg.finalizer(.perfil, function(e) {
  try(if (!is.null(e$archivo)) { try(e$rprof(NULL), silent = TRUE); unlink(e$archivo) }, silent = TRUE)
}, onexit = TRUE)

perfil_apertura_encendido <- function() {
  v <- tolower(trimws(Sys.getenv("HOPDESK_PERFIL_APERTURA", "")))
  !v %in% c("0", "no", "false", "off", "apagado")
}

.perfil_num_opcion <- function(nombre, defecto) {
  v <- suppressWarnings(as.numeric(getOption(nombre, defecto)))
  if (length(v) != 1L || is.na(v) || v < 0) defecto else v
}

# Stop the profiler; never an error.
.perfil_detener <- function() try(.perfil$rprof(NULL), silent = TRUE)

# Back to "no profile running": the file deleted, the cap cancelled.
.perfil_limpiar <- function() {
  .perfil_detener()
  if (!is.null(.perfil$archivo)) try(unlink(.perfil$archivo), silent = TRUE)
  if (is.function(.perfil$cancelar_tope)) try(.perfil$cancelar_tope(), silent = TRUE)
  .perfil$archivo <- NULL
  .perfil$activo <- NULL
  .perfil$cancelar_tope <- NULL
  .perfil$otras <- 0L
  invisible(NULL)
}

# An app session started (never the sign-in page: app.R passes puerta).
# Returns TRUE when this session is now being profiled.
perfil_apertura_iniciar <- function(sesion_n, escribir = function(linea) message(linea), vivas = 0L) {
  mio <- FALSE   # only a profile this call started is cleaned up on an error
  tryCatch({
    .perfil$n_app <- .perfil$n_app + 1L
    if (!perfil_apertura_encendido()) return(invisible(FALSE))
    if (!is.null(.perfil$activo)) {          # one at a time: Rprof is one per process
      .perfil$otras <- .perfil$otras + 1L
      return(invisible(FALSE))
    }
    ahora <- .perfil$ahora()
    if (!is.na(.perfil$ultimo) && ahora - .perfil$ultimo < .perfil_num_opcion("hopdesk.perfil_cada_s", 600))
      return(invisible(FALSE))
    .perfil$ultimo <- ahora                  # a failing profiler is tried again only after N minutes
    mio <- TRUE
    .perfil$archivo <- tempfile("perfil_", tmpdir = tempdir(), fileext = ".out")
    .perfil$activo <- sesion_n
    .perfil$t_ini <- ahora
    .perfil$frio <- .perfil$n_app == 1L
    .perfil$vivas <- max(0L, as.integer(vivas))
    .perfil$otras <- 0L
    if ("event" %in% names(formals(utils::Rprof)))   # R >= 4.4: wall clock on Linux too (S3 waits count)
      .perfil$rprof(.perfil$archivo, interval = PERFIL_INTERVALO_S, event = "elapsed")
    else .perfil$rprof(.perfil$archivo, interval = PERFIL_INTERVALO_S)
    tope <- .perfil_num_opcion("hopdesk.perfil_tope_s", 120)
    .perfil$cancelar_tope <- .perfil$despues(function() perfil_apertura_cerrar(sesion_n, "tope", escribir), tope)
    invisible(TRUE)
  }, error = function(e) {
    if (mio) .perfil_limpiar()
    invisible(FALSE)
  })
}

# The opening is over (motivo: quieta | final | cierre | tope). Only the
# session being profiled closes it; any other call does nothing.
perfil_apertura_cerrar <- function(sesion_n, motivo = "quieta", escribir = function(linea) message(linea)) {
  tryCatch({
    if (is.null(.perfil$activo) || !identical(.perfil$activo, sesion_n)) return(invisible(FALSE))
    tryCatch({
      .perfil_detener()
      t0 <- .perfil$ahora()
      r <- .perfil_resumir(.perfil$archivo, t0 - .perfil$t_ini, .perfil_funciones_app(.perfil$raiz))
      escribir(.perfil_linea(r, motivo, sesion_n, round(1000 * (.perfil$ahora() - t0))))
      invisible(TRUE)
    }, error = function(e) invisible(FALSE),
    finally = .perfil_limpiar())
  }, error = function(e) invisible(FALSE))
}

# The app's own function names, read from its source files (app.R and R/*.R
# in the app's folder) -- never from globalenv, whose lazy data a lookup
# could force. Once per process.
.perfil_funciones_app <- function(raiz = .perfil$raiz) {
  if (!is.null(.perfil$funciones)) return(.perfil$funciones)
  if (!is.character(raiz) || length(raiz) != 1L || !file.exists(file.path(raiz, "app.R"))) raiz <- getwd()
  fu <- c(file.path(raiz, "app.R"), list.files(file.path(raiz, "R"), "\\.R$", full.names = TRUE))
  n <- unique(unlist(lapply(fu[file.exists(fu)], function(f) {
    l <- readLines(f, warn = FALSE, encoding = "UTF-8")
    l <- l[grepl("function", l, fixed = TRUE)]   # the regex only on the lines that can match
    m <- regmatches(l, regexec("^\\s*`?([.A-Za-z_][.A-Za-z0-9_]*)`?\\s*(<-|<<-|=)\\s*function\\b", l))
    v <- vapply(m[lengths(m) > 0], `[`, "", 2)
    v[nchar(v) > 2L]   # f, g...: local closures, and shiny has its own f
  })))
  .perfil$funciones <- n
  n
}

PERFIL_BUCLE <- c("execCallbacks", "run_now", "service", "serviceApp", "flushReact", "hasPendingFlush",
                  "<Anonymous>", ".pendingFlush$isEmpty", "==", ".getReactiveEnvironment", "flushPendingSessions",
                  "lapply", "$", "non_hole_idxs_", "map$as_list", "appsNeedingFlush$values", "match.fun",
                  "timerCallbacks$executeElapsed", "takeElapsed", "[.data.frame", "[", "..stacktracefloor..",
                  "withCallingHandlers", "domain$wrapSync", "promises::with_promise_domain", "captureStackTraces",
                  "..stacktraceoff..", ".POSIXct", "Sys.time", "later::run_now", "httpuv::service")
# Generic S3 plumbing: an S3 wait is labelled with the first app function above these (who asked).
PERFIL_S3_GENERICOS <- c(".s3_read_raw_with_retry", ".s3_read_with", ".s3_leer_para_escribir", "s3_objeto_existe",
                         "reintentar", "leer", ".s3_lote_peticion", ".s3_lote_leer_rds", "transporte",
                         "s3_lote_leer", ".normalize")

# The profiler's file -> seconds per class, the top functions and the strip.
# `dur`: the profile's wall-clock seconds (samples are spread over it: on
# Windows the clock ticks every ~15.5 ms, not every 20).
.perfil_resumir <- function(archivo, dur, app) {
  x <- if (!is.null(archivo) && file.exists(archivo)) readLines(archivo, warn = FALSE) else character()
  x <- x[!startsWith(x, "sample.interval") & !startsWith(x, "#")]
  # A frame name can hold newlines (a deparsed label): a line that is not empty
  # and does not start with a quote is the tail of the sample before it.
  nueva <- startsWith(x, "\"") | !nzchar(x)
  if (length(x) && !nueva[1]) { x <- x[cumsum(nueva) > 0]; nueva <- nueva[cumsum(nueva) > 0] }
  x <- vapply(split(x, cumsum(nueva)), paste, "", collapse = "\n", USE.NAMES = FALSE)
  pil <- lapply(regmatches(x, gregexpr("\"[^\"]*\"", x)), function(m) gsub("\"", "", m, fixed = TRUE))
  n <- length(pil)
  dur <- if (is.numeric(dur) && length(dur) == 1L && !is.na(dur) && dur > 0) dur else n * PERFIL_INTERVALO_S
  dt <- if (n) dur / n else 0
  # Only the frames inside Shiny's loop say what R was doing (the launcher's
  # frames sit outside it, and differ between the lab, shinyapps and AWS).
  inner <- lapply(pil, function(m) {
    k <- match(TRUE, m %in% c("serviceApp", "shiny::runApp", "runApp"))
    if (is.na(k)) m else head(m, k - 1L)
  })
  clase <- vapply(inner, function(m) {
    if (!length(m) || all(m %in% PERFIL_BUCLE)) "espera"
    else if (any(startsWith(m, "curl::"))) "s3"
    else if (any(m %in% app)) "app"
    else "shiny"
  }, "")
  etq <- vapply(seq_len(n), function(i) {
    m <- inner[[i]]
    if (clase[i] == "s3") { a <- m[m %in% app & !(m %in% PERFIL_S3_GENERICOS)]; return(if (length(a)) a[1] else "?") }
    if (clase[i] == "app") return(m[m %in% app][1])
    ""
  }, "")
  seg <- function(cl) sum(clase == cl) * dt
  top <- function(cl, k) {
    e <- etq[clase == cl]
    if (!length(e)) return("-")
    s <- sort(table(e) * dt, decreasing = TRUE)
    s <- head(s[s >= 0.05], k)
    if (!length(s)) return("-")
    paste(sprintf("%s:%.1f", .perfil_nombre(names(s)), as.numeric(s)), collapse = ",")
  }
  tira <- ""
  if (n) {
    segundo <- pmin(floor((seq_len(n) - 0.5) * dt), PERFIL_TIRA_MAX - 1L)
    letra <- c(s3 = "S", app = "A", shiny = "a", espera = "-")
    tira <- paste(vapply(split(clase, factor(segundo, levels = 0:max(segundo))), function(cl) {
      if (!length(cl)) return("-")
      t <- table(factor(cl, levels = names(letra)))
      letra[[names(t)[which.max(t)]]]
    }, ""), collapse = "")
  }
  list(dur = dur, muestras = n, app = seg("app"), shiny = seg("shiny"), s3 = seg("s3"),
       espera = seg("espera"), top = top("app", 8L), top_s3 = top("s3", 4L), tira = tira)
}

# A function name, safe for one log line: identifier characters only, no
# runs of digits, at most 40 characters.
.perfil_nombre <- function(x) {
  x <- sub("\n.*$", "", x)
  x <- gsub("[^A-Za-z0-9._]", "", x)
  x <- gsub("[0-9]{4,}", "#", x)
  x[!nzchar(x)] <- "?"
  substr(x, 1L, 40L)
}

.perfil_linea <- function(r, motivo, sesion_n, resumen_ms) {
  s <- function(v) sprintf("%.1fs", v)
  motivo <- if (is.character(motivo) && length(motivo) == 1L && motivo %in% c("quieta", "final", "cierre", "tope")) motivo else "?"
  sn <- suppressWarnings(as.integer(sesion_n))
  sprintf("[PERFIL] utc=%s frio=%s motivo=%s dur=%s muestras=%d ocupado=%s app=%s shiny=%s s3=%s espera=%s top=%s top_s3=%s tira=%s vivas=%d concurrencia=%s resumen_ms=%d s=%s",
          format(as.POSIXct(.perfil$ahora(), origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
          if (isTRUE(.perfil$frio)) "si" else "no", motivo, s(r$dur), as.integer(r$muestras),
          s(r$app + r$shiny + r$s3), s(r$app), s(r$shiny), s(r$s3), s(r$espera), r$top, r$top_s3,
          if (nzchar(r$tira)) r$tira else "-", as.integer(.perfil$vivas),
          if (.perfil$otras > 0L) sprintf("si/%d", .perfil$otras) else "no",
          as.integer(resumen_ms), if (length(sn) == 1L && !is.na(sn)) sn else "-")
}
