# =============================================================================
# tests/test_perf16_sync.R
# PERF16: what the sync bus reloads, and when (R/sync_bus.R).
#   L  the [SYNC] line: only from a poll that reloaded something (an empty
#      poll writes nothing); per table "table:local>global:what", with what =
#      cambio (new content: the reactive is written), igual (the same content,
#      nothing invalidated: T108) or falla (the loader answered NULL); utc=
#      first, s= and cid= last, as [TIEMPO]; the inline fallbacks when
#      R/diagnostico_cliente.R is not loaded
#   T  T163: the versions are each client's. Two clients in one process: a
#      bump of the client with the low numbers reaches its sessions, not the
#      other's; each stamp goes up with only its client's numbers; a staff
#      jump compares against what the session holds OF THAT client; no
#      tenant, nothing bumped
#   F  PERF16 (f): one stamp read per process and client in the window (half
#      the poll): N sessions of a client, one GET; another client, its own; a
#      bump from another process within 12 s; this process's own bump seen at
#      once and the next tick reads S3; a failed read is not kept; through the
#      real observer, two sessions opened one after the other read once
#   W  app.R passes the session number to setup_sync_bus()
# Real sync bus in testServer, in-memory S3 (tests/helpers/s3_memoria.R).
# Mutants (by hand): writing the line on every poll fails L1; never writing
# it fails L2; one process store for every client (.sync_versiones_de/_poner
# with a fixed key) fails T1-T3; one session list for every client
# (setup_sync_bus's local_versions with a fixed key) fails T4; (f) --
# setup_sync_bus without the window fails F8, a poll that always reads F1-F4
# and F8, the kept read without client (fixed key) T4b, F3 and F6, an own bump
# that keeps the read F6, a failed read kept F7.
#
# Run from project root:  Rscript tests/test_perf16_sync.R
# =============================================================================
cat("=== test_perf16_sync ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")                       # CLIENT_ID = acme; R/persistence.R; S3_KEYS
suppressMessages(sys.source("R/sync_bus.R", envir = globalenv()))
if (!exists(".s3_missing_cache")) .s3_missing_cache <- new.env(parent = emptyenv())
if (!exists(".s3_preload_cache")) .s3_preload_cache <- new.env(parent = emptyenv())

CID   <- "acme"
SELLO <- paste0(CID, "/sync_versions.rds")
# Another process bumped `tabla` to v in this client's stamp.
otro_proceso <- function(tabla, v, cid = CID) {
  k <- paste0(cid, "/sync_versions.rds"); s <- .mem[[k]] %||% list(); s[[tabla]] <- v; .mem[[k]] <- s
}
# The lines a block wrote (message()), and its value.
lineas <- function(expr) {
  out <- character()
  withCallingHandlers(expr, message = function(m) { out <<- c(out, sub("\n$", "", conditionMessage(m))); invokeRestart("muffleMessage") })
  out
}
sync_de <- function(l) l[startsWith(l, "[SYNC]")]

# Two tables: t_cambia's loader returns what S3 holds (another process's save
# changes it); t_igual's always the same; t_falla's NULL.
DATOS <- new.env()
# A new process: nothing in memory, no stamp read kept (PERF16 (f)).
olvidar_lecturas <- function() rm(list = ls(.sync_leido, all.names = TRUE), envir = .sync_leido)
reiniciar <- function() {
  s3_memoria_reset(); olvidar_lecturas()
  .SYNC_REGISTRY <<- list(); .GlobalEnv$.sync_versiones <- list()
  DATOS$t_cambia <- data.frame(id = "a", x = 1)
  register_synced("t_cambia", "t_cambia.rds", function(client_id = NULL)
    if (is.null(client_id)) DATOS$t_cambia else DATOS[[paste0("t_cambia_", client_id)]])
  register_synced("t_igual",  "t_igual.rds",  function(client_id = NULL) data.frame(id = "z", x = 0))
  register_synced("t_falla",  "t_falla.rds",  function(client_id = NULL) NULL)
}
# A session of client `cliente` (CID: the deployment's own; another one is a
# staff jump) with the bus, session number 7; `cuerpo(session, sh)` runs inside,
# session$userData$cli() is its client (a reactiveVal: the jump).
sesion <- function(cuerpo, sesion_n = 7, cliente = CID) {
  L <- character()
  L <- lineas(testServer(function(input, output, session) {
    cli <- reactiveVal(cliente)
    ini <- if (identical(cliente, CID)) DATOS$t_cambia else DATOS[[paste0("t_cambia_", cliente)]]
    sh <- list(t_cambia = reactiveVal(ini), t_igual = reactiveVal(data.frame(id = "z", x = 0)),
               t_falla = reactiveVal(NULL))
    session$userData$sh <- sh; session$userData$cli <- cli
    setup_sync_bus(session, sh, poll_ms = 8000, active_client_rv = cli, sesion_n = sesion_n)
  }, { session$flushReact(); cuerpo(session, session$userData$sh) }))
  L
}
# The next poll, 8.1 s later. Shiny's test clock moves, Sys.time() does not:
# the stamp read kept for the 4 s window (PERF16 (f)) has expired by then.
sondear <- function(session) { olvidar_lecturas(); session$elapse(8100); session$flushReact() }

cat("== L. La línea [SYNC] ==\n")
reiniciar()
L <- sesion(function(session, sh) { sondear(session); sondear(session) })
ok("L1 sondeos sin versiones nuevas: ninguna línea [SYNC]", length(sync_de(L)) == 0L, paste(sync_de(L), collapse = " | "))

reiniciar()
L <- sesion(function(session, sh) {
  DATOS$t_cambia <- data.frame(id = "a", x = 2); otro_proceso("t_cambia", 1L)
  sondear(session)
  ok("L2b la recarga escribió el contenido nuevo en el reactivo", identical(isolate(sh$t_cambia())$x, 2))
  sondear(session)
})
s <- sync_de(L)
ok("L2 un bump de otro proceso: una sola línea, aunque haya otro sondeo después", length(s) == 1L, paste(s, collapse = " | "))
ok("L3 la tabla dice local>global y cambio", length(s) == 1L && grepl(" tablas=t_cambia:0>1:cambio ", s), s)
ok("L4 recarga= cuenta las tablas", length(s) == 1L && grepl(" recarga=1 ", s), s)
ok("L5 utc= va primero, con milisegundos", length(s) == 1L &&
     grepl("^\\[SYNC\\] utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z ", s), s)
ok("L6 s= y cid= cierran la línea (fallback sin R/diagnostico_cliente.R)", length(s) == 1L && grepl(" s=7 cid=acme$", s), s)

reiniciar()
L <- sesion(function(session, sh) { otro_proceso("t_igual", 3L); otro_proceso("t_falla", 2L); sondear(session) })
s <- sync_de(L)
ok("L7 el mismo contenido dice igual y una carga NULL dice falla, en una sola línea",
   length(s) == 1L && grepl(" recarga=2 ", s) && grepl("t_igual:0>3:igual", s) && grepl("t_falla:0>2:falla", s), s)

suppressMessages(sys.source("R/diagnostico_cliente.R", envir = globalenv()))
reiniciar()
L <- sesion(function(session, sh) { DATOS$t_cambia <- data.frame(id = "a", x = 5); otro_proceso("t_cambia", 4L); sondear(session) },
            sesion_n = 12)
s <- sync_de(L)
ok("L8 con R/diagnostico_cliente.R, el sufijo es el de [TIEMPO] (.diag_sfx)", length(s) == 1L && grepl(" s=12 cid=acme$", s), s)
ok("L9 .sync_linea() sin sesión ni cliente válidos: s=- cid=-",
   grepl(" s=- cid=-$", .sync_linea("t:1>2:igual", NA, NULL)) && grepl(" s=- cid=-$", .sync_linea("t:1>2:igual", NA, "NO VALE")))

cat("== T. T163: las versiones son de cada cliente ==\n")
# One process, two clients: .sync_versiones outlives each testServer, as the
# process's memory outlives its sessions. beta's numbers are high, acme's low
# (actualizar_erp's 13 against the other client's 57).
reiniciar()
DATOS$t_cambia_beta <- data.frame(id = "b", x = 1)
otro_proceso("t_cambia", 57L, cid = "beta")
L <- sesion(function(session, sh) sondear(session), cliente = "beta")
ok("T0 una sesión de beta une el sello de beta (preparación)", identical(sync_version("t_cambia", "beta"), 57L))
L <- sesion(function(session, sh) {
  DATOS$t_cambia <- data.frame(id = "a", x = 2); otro_proceso("t_cambia", 1L)
  sondear(session)
  ok("T1b ...y la sesión tiene el contenido nuevo", identical(isolate(sh$t_cambia())$x, 2))
})
s <- sync_de(L)
ok("T1 dos clientes en un proceso: el bump de acme a 1 llega a su sesión aunque beta vaya en 57",
   length(s) == 1L && grepl("t_cambia:0>1:cambio", s) && grepl(" cid=acme$", s), paste(s, collapse = " | "))
L <- sesion(function(session, sh) { otro_proceso("t_cambia", 60L); sondear(session) }, cliente = "beta")
ok("T2 el bump de acme (60, más que el 57 de beta) no recarga las sesiones de beta",
   length(sync_de(L)) == 0L && identical(sync_version("t_cambia", "beta"), 57L), paste(sync_de(L), collapse = " | "))
q <- function(expr) suppressWarnings(suppressMessages(expr))
q(bump_sync_version("t_falla", client_id = CID))
q(bump_sync_version("t_igual", client_id = "beta"))
sa <- .mem[[SELLO]]; sb <- .mem[["beta/sync_versions.rds"]]
ok("T3 cada sello sube solo con los números de su cliente",
   identical(sb$t_cambia, 57L) && identical(sb$t_igual, 1L) && is.null(sb$t_falla) &&
   identical(sa$t_cambia, 60L) && identical(sa$t_falla, 1L) && is.null(sa$t_igual),
   sprintf("acme: %s · beta: %s", paste(names(sa), unlist(sa), collapse = ","), paste(names(sb), unlist(sb), collapse = ",")))
ok("T3b y la memoria del proceso guarda cada cliente aparte",
   identical(sync_version("t_falla", CID), 1L) && identical(sync_version("t_falla", "beta"), 0L) &&
   identical(sync_version("t_igual", "beta"), 1L) && identical(sync_version("t_igual", CID), 0L))

# Staff jumps: the session follows the stamp of the client it is on.
reiniciar()
DATOS$t_cambia_beta <- data.frame(id = "b", x = 9)
otro_proceso("t_cambia", 7L); otro_proceso("t_cambia", 5L, cid = "beta")   # acme above beta
L <- sesion(function(session, sh) {
  sondear(session)                                       # home: acme's 7 (reloaded at the first tick)
  session$userData$cli("beta"); session$flushReact()     # the jump: first tick for beta
  ok("T4b ...con el cargador de beta", identical(isolate(sh$t_cambia())$x, 9))
  otro_proceso("t_cambia", 8L)                           # acme moves while the session is on beta
  sondear(session)
})
s <- sync_de(L)
ok("T4 al saltar a beta la sesión compara contra lo que tiene DE BETA (0>5), no lo de acme (7), y no ve el 8 de acme",
   length(s) == 2L && grepl("t_cambia:0>7:", s[1], fixed = TRUE) && grepl(" cid=acme$", s[1]) &&
     grepl("t_cambia:0>5:cambio", s[2]) && grepl(" cid=beta$", s[2]), paste(s, collapse = " | "))

# No tenant (the shared deployment, no client_id): nothing to bump, in memory either.
reiniciar()
cid_antes <- Sys.getenv("CLIENT_ID"); Sys.setenv(CLIENT_ID = "hd-admin")
r <- q(bump_sync_version("t_igual"))
Sys.setenv(CLIENT_ID = cid_antes)
ok("T5 sin cliente: FALSE, nada en memoria y ningún sello",
   identical(r, FALSE) && length(.GlobalEnv$.sync_versiones) == 0L && !any(grepl("sync_versions", ls(.mem))))

cat("== F. (f): una lectura del sello por proceso y cliente en la ventana ==\n")
# The stamp reads that reach S3, by client (a wrapper of the in-memory store's
# reader, local to this test: aws.s3 is not touched again).
LEIDAS <- character()
.mem_leer_real <- .mem_leer
.mem_leer <- function(object) {
  if (endsWith(object, "/sync_versions.rds")) LEIDAS <<- c(LEIDAS, object)
  .mem_leer_real(object)
}
lecturas <- function(cid = CID) sum(LEIDAS == paste0(cid, "/sync_versions.rds"))
# One session's tick at t0 + s seconds, straight to .sync_sondeo() with the
# bus's window (poll_ms / 2 = 4 s); returns the reloads.
t0 <- as.POSIXct("2026-12-11 10:00:00", tz = "UTC")
tic <- function(s, cid = CID, local = list()) invisible(.sync_sondeo(local, list(), cid = cid, ventana_s = 4, ahora = t0 + s))

reiniciar(); LEIDAS <- character()
otro_proceso("t_igual", 1L); otro_proceso("t_igual", 1L, cid = "beta")
for (s in c(0, 0.5, 1, 2, 3.9)) tic(s)
ok("F1 cinco sesiones del mismo cliente dentro de la ventana: una lectura del sello", lecturas() == 1L, lecturas())
tic(4.1)
ok("F2 pasada la ventana se vuelve a leer", lecturas() == 2L, lecturas())
tic(4.2, cid = "beta"); tic(4.3, cid = "beta")
ok("F3 otro cliente en el mismo proceso lee SU sello (su propia ventana)", lecturas("beta") == 1L && lecturas() == 2L,
   sprintf("acme %d, beta %d", lecturas(), lecturas("beta")))

reiniciar(); LEIDAS <- character()
otro_proceso("t_igual", 1L)                      # a stamp exists (a missing one is not kept)
r0 <- tic(0)                                     # a neighbor reads at t0
otro_proceso("t_cambia", 1L)                     # another process bumps right after
r1 <- tic(3.9, local = r0$local)                 # a session ticking just before the window ends: not yet
r2 <- tic(11.9, local = r1$local)                # its next tick (8 s later)
ok("F4 un bump de otro proceso llega en 12 s o menos (ventana 4 + sondeo 8)",
   length(r1$recargas) == 0L && any(startsWith(r2$recargas, "t_cambia:0>1:")), paste(c(r1$recargas, "|", r2$recargas), collapse = " "))

reiniciar(); LEIDAS <- character()
otro_proceso("t_igual", 1L)
r0 <- tic(0)                                     # read and kept
q(bump_sync_version("t_cambia", client_id = CID))   # this process saves at t0 + ...
n_antes <- lecturas()
r1 <- tic(0.5, local = r0$local)                 # ...and a neighbor ticks half a second later
ok("F5 un bump propio lo ve la vecina al momento, sin esperar la ventana", any(startsWith(r1$recargas, "t_cambia:0>1:")),
   paste(r1$recargas, collapse = " "))
ok("F6 ...y el bump propio borra la lectura guardada: el siguiente sondeo lee S3", lecturas() == n_antes + 1L,
   sprintf("%d -> %d", n_antes, lecturas()))

reiniciar(); LEIDAS <- character()
.mem_falla <- SELLO
tic(0); n1 <- lecturas(); tic(0.5)
.mem_falla <- character()
ok("F7 una lectura que falla no se guarda: el siguiente sondeo vuelve a intentar", n1 >= 1L && lecturas() > n1,
   sprintf("%d -> %d", n1, lecturas()))

# Through the real observer: two sessions of the same client opened one after
# the other (real time, well inside 4 s) -- the second one does not read.
reiniciar(); LEIDAS <- character()
otro_proceso("t_igual", 1L)
invisible(sesion(function(session, sh) NULL))
invisible(sesion(function(session, sh) NULL))
ok("F8 dos sesiones del mismo cliente por el observer: una lectura (setup_sync_bus pasa la ventana)",
   lecturas() == 1L, lecturas())
.mem_leer <- .mem_leer_real

cat("== W. app.R ==\n")
app <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
llamada <- regmatches(app, regexpr("setup_sync_bus\\(session, shared[^)]*\\)", app))
ok("W1 app.R pasa el número de sesión (.sn) a setup_sync_bus()", length(llamada) == 1L && grepl("sesion_n = \\.sn", llamada), llamada)

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
