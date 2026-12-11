# =============================================================================
# tests/test_perf_mem_registro.R
# PERF-MEM: a closed session must not stay in memory.
#   C1. register_synced() runs inside server(); a loader written there as an
#       anonymous function had that session's server() frame as environment,
#       and the process-global .SYNC_REGISTRY kept whole closed sessions alive
#       (measured: 207 MB after four closed). register_synced() now re-encloses
#       every loader in its top-level environment.
#   C2. shiny 1.11's reactiveTimer() registers onEnded() with its FIRST handle:
#       once it fired, closing the session no longer unschedules it, and the
#       pending callback holds the whole session until it fires again (30 min
#       for autoInvalidate). The app uses reactive() + invalidateLater(), which
#       unschedules on onEnded() every time.
# Parts:
#   A. register_synced() lets go of the caller's frame (50 MB), with the old
#      version as a mutant that must keep it.
#   B. Static guard over app.R and R/: a loader passed to register_synced() is
#      a top-level function or a literal that reads no local name of the
#      function around it (re-enclosing would break it silently: the reload's
#      tryCatch turns the error into NULL), and there is no reactiveTimer().
#      The guard is run on wrong code first, so it is known to bite.
#   C. The four timers still fire as before with a session open: the REAL
#      expressions from app.R / R/panorama_module.R, in testServer().
# The session-level check with the real app is test_perf_mem_sesiones_chromote.R.
# Run from project root:  Rscript --vanilla tests/test_perf_mem_registro.R
# =============================================================================
cat("=== test_perf_mem_registro ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressMessages(library(shiny))
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("R/sync_bus.R")

# ── A. register_synced() does not keep the caller's frame ───────────────────
cat("-- A. register_synced() lets go of the frame it was called from --\n")
vivo_mb <- function() { invisible(gc()); sum(gc()[, 2]) }
retenido <- function(reg) {
  .SYNC_REGISTRY <<- list()
  antes <- vivo_mb()
  como_server <- function() {
    grande <- numeric(50 * 2^20 / 8); grande[1] <- 1   # 50 MB that only this frame holds
    reg("t_mem", "t_mem.rds", function(client_id = NULL) NULL,
        per_session_loader = function(shared) NULL)
    invisible(NULL)
  }
  como_server()
  vivo_mb() - antes
}
# The version before PERF-MEM, as the mutant: it must keep the 50 MB.
version_anterior <- function(name, s3_key, loader, per_session_loader = NULL) {
  .SYNC_REGISTRY[[name]] <<- list(s3_key = s3_key, loader = loader, per_session_loader = per_session_loader)
  invisible(NULL)
}
mb_mutante <- retenido(version_anterior)
mb_actual  <- retenido(register_synced)
cat(sprintf("   retenido: versión anterior %.1f MB, actual %.1f MB\n", mb_mutante, mb_actual))
ok("A1 mutant (old register_synced) keeps the caller's 50 MB -- the measurement bites", mb_mutante > 40)
ok("A2 register_synced() keeps < 5 MB of the caller's frame", mb_actual < 5)
ok("A3 a literal loader is re-enclosed in globalenv",
   identical(environment(.SYNC_REGISTRY$t_mem$loader), globalenv()) &&
     identical(environment(.SYNC_REGISTRY$t_mem$per_session_loader), globalenv()))
cargador_global <- function(client_id = NULL) "global"
register_synced("t_global", "t_global.rds", cargador_global)
register_synced("t_paquete", "t_paquete.rds", utils::head)
register_synced("t_nulo", "t_nulo.rds", cargador_global, per_session_loader = NULL)
ok("A4 a top-level function is registered unchanged", identical(.SYNC_REGISTRY$t_global$loader, cargador_global))
ok("A5 a package function keeps its namespace", identical(environment(.SYNC_REGISTRY$t_paquete$loader), asNamespace("utils")))
ok("A6 per_session_loader = NULL stays NULL", is.null(.SYNC_REGISTRY$t_nulo$per_session_loader))
ok("A7 the re-enclosed loader still runs", identical(.SYNC_REGISTRY$t_global$loader(), "global") &&
     is.null(.SYNC_REGISTRY$t_mem$loader(client_id = "x")))

# ── B. Static guard ──────────────────────────────────────────────────────────
cat("\n-- B. guard: loaders that can be re-enclosed, and no reactiveTimer() --\n")
# Names a function's own frame gets: its formals plus everything assigned in
# its body, not descending into nested function literals.
.locales_de <- function(fn_literal) {
  nombres <- names(fn_literal[[2]])
  caminar <- function(x) {
    if (!is.call(x)) return(invisible())
    f <- x[[1]]
    if (identical(f, as.name("function"))) return(invisible())
    if ((identical(f, as.name("<-")) || identical(f, as.name("=")) || identical(f, as.name("<<-"))) && is.name(x[[2]]))
      nombres <<- c(nombres, as.character(x[[2]]))
    for (a in as.list(x)[-1]) if (!missing(a)) caminar(a)
  }
  caminar(fn_literal[[3]])
  unique(nombres)
}
.es_funcion_literal <- function(x) is.call(x) && identical(x[[1]], as.name("function"))
.es_llamada_a <- function(x, nombre) is.call(x) && (identical(x[[1]], as.name(nombre)) ||
  (is.call(x[[1]]) && identical(x[[1]][[1]], as.name("::")) && identical(x[[1]][[3]], as.name(nombre))))
# exprs: a list of parsed files (name -> expressions). Returns problems found.
revisar <- function(exprs) {
  # top-level functions anywhere: the only names a loader may be passed as
  globales <- character()
  for (ex in exprs) for (e in ex)
    if (is.call(e) && (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
        is.name(e[[2]]) && .es_funcion_literal(e[[3]])) globales <- c(globales, as.character(e[[2]]))
  problemas <- character(); n_reg <- 0L
  caminar <- function(x, locales, archivo) {
    if (!is.call(x)) return(invisible())
    if (.es_llamada_a(x, "reactiveTimer"))
      problemas <<- c(problemas, sprintf("%s: reactiveTimer() (shiny 1.11 keeps a closed session scheduled)", archivo))
    if (.es_llamada_a(x, "register_synced")) {
      n_reg <<- n_reg + 1L
      args <- as.list(x)[-1]; nm <- names(args) %||% rep("", length(args))
      posicionales <- which(!nzchar(nm))
      cargadores <- c(args[intersect(posicionales, posicionales[-(1:2)])], args[nm %in% c("loader", "per_session_loader")])
      etiqueta <- if (length(args) && is.character(args[[1]])) args[[1]] else "?"
      for (a in cargadores) {
        if (is.null(a)) next                 # per_session_loader = NULL: nothing to keep
        if (.es_funcion_literal(a)) {
          f <- eval(a, new.env(parent = baseenv()))
          g <- codetools::findGlobals(f, merge = FALSE)
          malos <- intersect(c(g$variables, g$functions), locales)
          if (length(malos)) problemas <<- c(problemas, sprintf("%s: loader of %s reads local name(s) %s",
                                                               archivo, etiqueta, paste(malos, collapse = ", ")))
        } else if (is.name(a)) {
          if (!as.character(a) %in% globales)
            problemas <<- c(problemas, sprintf("%s: loader of %s is %s, not a top-level function", archivo, etiqueta, as.character(a)))
        } else problemas <<- c(problemas, sprintf("%s: loader of %s is an expression, not a function", archivo, etiqueta))
      }
    }
    if (.es_funcion_literal(x)) {           # a new frame: its locals add to the ones around it
      caminar(x[[3]], unique(c(locales, .locales_de(x))), archivo); return(invisible())
    }
    for (a in as.list(x)[-1]) if (!missing(a)) caminar(a, locales, archivo)
  }
  for (archivo in names(exprs)) for (e in exprs[[archivo]]) caminar(e, character(), archivo)
  list(problemas = problemas, n_reg = n_reg)
}
leer <- function(txt) list(prueba = parse(text = txt, keep.source = FALSE))
# The guard on wrong code first (its mutants).
m1 <- revisar(leer('server <- function(input, output, session) { x <- 1
  register_synced("a", "a.rds", function(client_id = NULL) x) }'))
m2 <- revisar(leer('server <- function(input, output, session) {
  register_synced("a", "a.rds", NULL, per_session_loader = function(shared) session$token) }'))
m3 <- revisar(leer('fabrica <- function(k) function(client_id = NULL) k
  server <- function(input, output, session) { cargar_k <- fabrica(1); register_synced("a", "a.rds", cargar_k) }'))
m4 <- revisar(leer('m <- function(id) shiny::moduleServer(id, function(input, output, session) { r <- shiny::reactiveTimer(5) })'))
m5 <- revisar(leer('cargar_a <- function(client_id = NULL) 1
  server <- function(input, output, session) { register_synced("a", "a.rds", cargar_a)
    register_synced("b", "b.rds", function(client_id = NULL) cargar_a(client_id)) }'))
# A factory's loader: topenv() would drop the closure that holds `a`.
m6 <- revisar(leer('hacer_loader <- function(a) function(client_id = NULL) a
  server <- function(input, output, session) { register_synced("x", "x.rds", hacer_loader(1)) }'))
m7 <- revisar(leer('hacer_loader <- function(a) function(client_id = NULL) a
  cargar_x <- hacer_loader(1)
  server <- function(input, output, session) { register_synced("x", "x.rds", cargar_x) }'))
ok("B0a guard bites: a literal loader that reads a local of server()", length(m1$problemas) == 1L)
ok("B0f guard bites: a loader that is a call (a factory's result) passed directly", length(m6$problemas) == 1L)
ok("B0g guard bites: a factory's result assigned at top level and passed by name", length(m7$problemas) == 1L)
ok("B0b guard bites: a per_session_loader that reads session", length(m2$problemas) == 1L)
ok("B0c guard bites: a loader passed by name that is not top-level (a factory's closure)", length(m3$problemas) == 1L)
ok("B0d guard bites: shiny::reactiveTimer() inside a module", length(m4$problemas) == 1L)
ok("B0e guard passes correct code (top-level name, literal reading only globals)", length(m5$problemas) == 0L && m5$n_reg == 2L)
# The real code.
archivos <- c("app.R", sort(list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE)))
reales <- lapply(archivos, function(f) parse(f, keep.source = FALSE, encoding = "UTF-8")); names(reales) <- archivos
r <- revisar(reales)
if (length(r$problemas)) cat(paste0("   ", r$problemas, "\n"), sep = "")
ok(sprintf("B1 every register_synced() loader can be re-enclosed and there is no reactiveTimer() (%d registrations)", r$n_reg),
   length(r$problemas) == 0L)
ok("B2 the scan saw the app's registrations (>= 30)", r$n_reg >= 30L)
cuerpo <- paste(deparse(body(register_synced)), collapse = "\n")
ok("B3 register_synced() re-encloses with topenv()", grepl("topenv(environment(f))", cuerpo, fixed = TRUE))

# ── C. The four timers fire as before ────────────────────────────────────────
cat("\n-- C. the four timers, real expressions, with a session open --\n")
# The assignment `nombre <- <expr>` and the observer that reads it, taken from
# the real file (inside server() / panoramaServer()).
.buscar <- function(archivo, pred) {
  hallado <- list()
  caminar <- function(x) {
    if (!is.call(x)) return(invisible())
    if (pred(x)) hallado[[length(hallado) + 1L]] <<- x
    for (a in as.list(x)[-1]) if (!missing(a)) caminar(a)
  }
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8")) caminar(e)
  hallado
}
asignacion <- function(archivo, nombre) {
  h <- .buscar(archivo, function(x) identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(nombre)))
  stopifnot(length(h) == 1L); h[[1]]
}
lector <- function(archivo, nombre, tipo) {
  h <- .buscar(archivo, function(x) identical(x[[1]], as.name(tipo)) &&
                 any(vapply(all.names(x[[2]]), identical, logical(1), nombre)))
  stopifnot(length(h) == 1L); h[[1]]
}
SERVIDOR <- NULL
hacer_srv <- function(exprs) {
  function(input, output, session) {
    SERVIDOR <<- environment()
    .sn <- 2L; .sap_triggered <- FALSE; .t_session <- proc.time()
    .es_puerta <- FALSE   # PERF14: the app's session (a live token), not the sign-in page
    n <- c(dispatch = 0L, latido = 0L, sap = 0L, reloj = 0L)
    .dispatch_sap <- function() n[["dispatch"]] <<- n[["dispatch"]] + 1L
    message <- function(...) if (grepl("^\\[WAIT\\]", paste0(...))) n[["latido"]] <<- n[["latido"]] + 1L
    load_sap_data <- function(...) n[["sap"]] <<- n[["sap"]] + 1L
    for (e in exprs) eval(e)
    .yo <- environment()
    observe({ if (exists("reloj", envir = .yo, inherits = FALSE)) { reloj(); n[["reloj"]] <<- n[["reloj"]] + 1L } })
  }
}
cuenta <- function(k) get("n", envir = SERVIDOR)[[k]]
# sap_trigger: the fallback fires ONCE at 10 s (observeEvent once + ignoreInit), never before.
testServer(hacer_srv(list(asignacion("app.R", "sap_trigger"), lector("app.R", "sap_trigger", "observeEvent"))), {
  session$flushReact()   # the session's first flush, as in the app: the 10 s count starts here
  session$elapse(9000);  a <- cuenta("dispatch")
  session$elapse(1500);  b <- cuenta("dispatch")
  session$elapse(60000); c <- cuenta("dispatch")
  ok("C1 sap_trigger: nothing at 9 s, the fallback at 10 s, once only", a == 0L && b == 1L && c == 1L)
})
# .hb_timer: a heartbeat every 5 s while waiting, silent once SAP was triggered.
testServer(hacer_srv(list(asignacion("app.R", ".hb_timer"), lector("app.R", ".hb_timer", "observe"))), {
  session$flushReact(); a <- cuenta("latido")
  session$elapse(5100); b <- cuenta("latido")
  session$elapse(5100); c <- cuenta("latido")
  assign(".sap_triggered", TRUE, envir = SERVIDOR)
  session$elapse(20000); d <- cuenta("latido")
  ok("C2 .hb_timer: one beat at start and one every 5 s, then silent", a == 1L && b == 2L && c == 3L && d == 3L)
})
# autoInvalidate: load_sap_data() at start and again every 30 min.
testServer(hacer_srv(list(asignacion("app.R", "autoInvalidate"), lector("app.R", "autoInvalidate", "observeEvent"))), {
  session$flushReact(); a <- cuenta("sap")
  session$elapse(29 * 60 * 1000); b <- cuenta("sap")
  session$elapse(2 * 60 * 1000);  c <- cuenta("sap")
  session$elapse(30 * 60 * 1000); d <- cuenta("sap")
  ok("C3 autoInvalidate: load_sap_data() at start, again at 30 min and at 60 min, not before", a == 1L && b == 1L && c == 2L && d == 3L)
})
# Panorama's reloj: its readers re-run every PANORAMA_REFRESCO_MS.
PANORAMA_REFRESCO_MS <- local({ e <- new.env(); for (x in parse("R/panorama_module.R", keep.source = FALSE))
  if (is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("PANORAMA_REFRESCO_MS"))) eval(x, e)
  e$PANORAMA_REFRESCO_MS })
testServer(hacer_srv(list(asignacion("R/panorama_module.R", "reloj"))), {
  session$flushReact(); a <- cuenta("reloj")
  session$elapse(PANORAMA_REFRESCO_MS - 1000); b <- cuenta("reloj")
  session$elapse(1500); c <- cuenta("reloj")
  session$elapse(PANORAMA_REFRESCO_MS); d <- cuenta("reloj")
  ok(sprintf("C4 Panorama reloj: its reader re-runs every %d s", PANORAMA_REFRESCO_MS / 1000), a == 1L && b == 1L && c == 2L && d == 3L)
})

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
