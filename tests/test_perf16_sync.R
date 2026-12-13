# =============================================================================
# tests/test_perf16_sync.R
# PERF16: what the sync bus reloads, and when (R/sync_bus.R).
#   L  the [SYNC] line: only from a poll that reloaded something (an empty
#      poll writes nothing); per table "table:local>global:what", with what =
#      cambio (new content: the reactive is written), igual (the same content,
#      nothing invalidated: T108) or falla (the loader answered NULL, or a
#      read under it failed: nothing written, the version stays --
#      tests/test_perf16_recarga_fallida.R); utc=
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
#   B  PERF16 (b): the session's base, read BEFORE its data. A new process
#      with a base reloads nothing (without one, everything with a version);
#      a bump after the base is one line with base=si; a bump between the
#      base and the data is reloaded (and, base after the data, lost: the
#      trap W2 keeps out); no base yet: the poll neither reads, merges nor
#      reloads, and after 60 s goes the way before (base=no); a base that
#      cannot be read is never an empty stamp; a signal keeps the process's
#      number; the copies kept from before the base go (process preload,
#      the session's read-ahead); staff jumps fix their own base (also back
#      home); PERF11: an own bump drops the batch's key, and a reload reads
#      S3, not the batch
#   W  app.R passes the session number to setup_sync_bus(); (b): the bus
#      waits 60 s, the base goes before PERF11's batch and before a jump's
#      first load; the three signals are registered as signals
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

cat("== B. (b): la base de la sesión, leída antes que sus datos ==\n")
suppressMessages(sys.source("R/s3_lote.R", envir = globalenv()))   # PERF11's read-ahead (session$userData)
RELOJ <- new.env(); RES <- new.env()
reiniciar_b <- function() {
  reiniciar(); LEIDAS <<- character(); RELOJ$t <- t0
  register_synced("t_senal", "t_senal.rds", function(client_id = NULL) as.numeric(Sys.time()), senal = TRUE)
  register_synced("t_s3", "t_s3.rds", function(client_id = NULL) .s3_read_with("t_s3.rds", client_id = client_id))
}
# What runs once at sign-in, by priority (as app.R's observers): the base at
# 100 is PERF11's observer; each step gets (session, sh, fijar, client).
BASE <- function(session, sh, fijar, c) RES$base <- fijar(c)
# A session with the bus as app.R sets it (espera_base_s = 60) on the test's clock.
sesion_b <- function(cuerpo, cliente = CID, espera = 60, al_entrar = list(`100` = BASE)) {
  lineas(testServer(function(input, output, session) {
    cli <- reactiveVal(cliente)
    sh <- list(t_cambia = reactiveVal(DATOS$t_cambia), t_igual = reactiveVal(data.frame(id = "z", x = 0)),
               t_falla = reactiveVal(NULL), t_senal = reactiveVal(0), t_s3 = reactiveVal(NULL))
    session$userData$sh <- sh; session$userData$cli <- cli
    fijar <- setup_sync_bus(session, sh, poll_ms = 8000, active_client_rv = cli, sesion_n = 7,
                            espera_base_s = espera, reloj = function() RELOJ$t)
    session$userData$fijar <- fijar
    for (p in names(al_entrar)) local({
      f <- al_entrar[[p]]; hecho <- FALSE
      observe({ if (hecho) return(); hecho <<- TRUE; isolate(f(session, sh, fijar, cliente)) }, priority = as.numeric(p))
    })
  }, { session$flushReact(); cuerpo(session, session$userData$sh) }))
}
# A poll `s` seconds after sign-in (t0), on the test's clock.
tic_b <- function(session, s) { RELOJ$t <- t0 + s; session$elapse(8100); session$flushReact() }

# B1: a new process (nothing in memory), three tables with a version in S3.
reiniciar_b()
otro_proceso("t_cambia", 3L); otro_proceso("t_igual", 2L); otro_proceso("t_falla", 1L)
L <- sesion_b(function(session, sh) { tic_b(session, 8); tic_b(session, 16) })
ok("B1 proceso nuevo con base: ningún sondeo recarga nada", isTRUE(RES$base) && length(sync_de(L)) == 0L,
   paste(sync_de(L), collapse = " | "))
reiniciar_b()
otro_proceso("t_cambia", 3L); otro_proceso("t_igual", 2L); otro_proceso("t_falla", 1L)
L <- sesion_b(function(session, sh) tic_b(session, 8), espera = 0, al_entrar = list())
s <- sync_de(L)
# PERF16 (5/5): t_falla (NULL) does not advance, so the next poll tries it
# again (tests/test_perf16_recarga_fallida.R): any later line is only that.
ok("B1b ...y sin base (como antes de (b)) el primer sondeo recarga las 3, con base=no",
   length(s) >= 1L && grepl(" recarga=3 ", s[1]) && grepl(" base=no s=7 cid=acme$", s[1]) &&
     all(grepl(" recarga=1 tablas=t_falla:0>1:falla base=no ", s[-1])), paste(s, collapse = " | "))

# B2: a bump after the base: reloaded, with its line.
reiniciar_b()
otro_proceso("t_cambia", 3L)
L <- sesion_b(function(session, sh) {
  DATOS$t_cambia <- data.frame(id = "a", x = 4); otro_proceso("t_cambia", 4L)
  tic_b(session, 8); tic_b(session, 16)
})
s <- sync_de(L)
ok("B2 un bump después de la base: una sola línea, 3>4, cambio, base=si",
   length(s) == 1L && grepl(" tablas=t_cambia:3>4:cambio base=si s=7 cid=acme$", s), paste(s, collapse = " | "))

# B3: base, then another process's bump, then the session's data read.
CARGA <- function(session, sh, fijar, c) sh$t_cambia(DATOS$t_cambia)
BUMP4 <- function(session, sh, fijar, c) { DATOS$t_cambia <- data.frame(id = "a", x = 4); otro_proceso("t_cambia", 4L) }
reiniciar_b(); otro_proceso("t_cambia", 3L); DATOS$t_cambia <- data.frame(id = "a", x = 3)
L <- sesion_b(function(session, sh) {
  tic_b(session, 8)
  RES$x <- isolate(sh$t_cambia())$x
}, al_entrar = list(`100` = BASE, `75` = BUMP4, `50` = CARGA))
s <- sync_de(L)
ok("B3 un bump entre la lectura de la base y la de los datos se recarga: la sesión tiene el 4",
   identical(RES$x, 4) && length(s) == 1L && grepl("t_cambia:3>4:", s, fixed = TRUE), paste(c(RES$x, s), collapse = " | "))
reiniciar_b(); otro_proceso("t_cambia", 3L); DATOS$t_cambia <- data.frame(id = "a", x = 3)
L <- sesion_b(function(session, sh) {
  tic_b(session, 8)
  RES$x <- isolate(sh$t_cambia())$x
}, al_entrar = list(`100` = CARGA, `75` = BUMP4, `50` = BASE))
ok("B3b la trampa que evita W2: con la base DESPUÉS de los datos, ese bump se pierde (la sesión se queda en 3)",
   identical(RES$x, 3) && length(sync_de(L)) == 0L, paste(c(RES$x, sync_de(L)), collapse = " | "))

# B4: no base yet -- the poll neither reads nor reloads; at 60 s, the way before.
.mem_leer <- function(object) {
  if (endsWith(object, "/sync_versions.rds")) LEIDAS <<- c(LEIDAS, object)
  .mem_leer_real(object)
}
reiniciar_b()
otro_proceso("t_cambia", 3L); otro_proceso("t_igual", 2L)
L <- sesion_b(function(session, sh) {
  for (s in seq(8, 56, by = 8)) tic_b(session, s)
  RES$b4 <- list(leidas = lecturas(), memoria = length(.sync_versiones_de(CID)), x = isolate(sh$t_cambia())$x)
  tic_b(session, 64)
}, al_entrar = list())
s <- sync_de(L)
ok("B4 sin base: en 56 s ni lee el sello ni lo une a la memoria ni recarga",
   identical(RES$b4$leidas, 0L) && identical(RES$b4$memoria, 0L) && identical(RES$b4$x, 1),
   paste(unlist(RES$b4), collapse = " "))
ok("B4b ...y a los 60 s sin base, como antes: recarga las 2, con base=no y un aviso en el log",
   length(s) == 1L && grepl(" recarga=2 ", s) && grepl(" base=no ", s) && any(grepl("no base for acme after 60 s", L, fixed = TRUE)),
   paste(L, collapse = " | "))

# B5: the base cannot be read -- never an empty stamp (T72): the way before.
reiniciar_b()
otro_proceso("t_cambia", 3L); otro_proceso("t_igual", 2L)
.sync_versiones_poner(CID, list(t_cambia = 3L))            # what the process already knew
FALLA <- function(session, sh, fijar, c) {
  .mem_falla <<- SELLO; RES$base <- fijar(c); .mem_falla <<- character()
  RES$leido <- exists(CID, envir = .sync_leido, inherits = FALSE)
}
L <- sesion_b(function(session, sh) tic_b(session, 8), al_entrar = list(`100` = FALLA))
s <- sync_de(L)
ok("B5 una base que no se pudo leer: FALSE, no cuenta como lectura del sello, y el primer sondeo va como antes (base=no)",
   identical(RES$base, FALSE) && identical(RES$leido, FALSE) && length(s) == 1L &&
     grepl("tablas=t_igual:0>2:igual base=no ", s, fixed = TRUE), paste(c(RES$base, RES$leido, s), collapse = " | "))

# B6: a signal keeps the process's number in the base -- it still reloads.
reiniciar_b()
otro_proceso("t_senal", 5L); otro_proceso("t_cambia", 3L)
L <- sesion_b(function(session, sh) tic_b(session, 8))
s <- sync_de(L)
ok("B6 una señal (senal = TRUE) no toma el número de S3: el primer sondeo la recarga, y nada más",
   length(s) == 1L && grepl(" tablas=t_senal:0>5:cambio base=si ", s), paste(s, collapse = " | "))

# B7: the copies kept from before the base go -- the data read after it are S3's.
reiniciar_b()
.mem[["acme/t_s3.rds"]] <- data.frame(id = "s", x = 2); otro_proceso("t_s3", 2L)
assign("acme/t_s3.rds", data.frame(id = "s", x = 1), envir = .s3_preload_cache)   # the process's older copy
LOTE_VIEJO <- function(session, sh, fijar, c) {
  e <- new.env(); assign("acme/t_s3.rds", list(estado = "ok", valor = data.frame(id = "s", x = 1), etag = "e1"), envir = e)
  session$userData$hd_s3_previa <- e
}
LEER_S3 <- function(session, sh, fijar, c) sh$t_s3(.s3_read_with("t_s3.rds", client_id = c))
L <- sesion_b(function(session, sh) {
  RES$b7 <- list(x = isolate(sh$t_s3())$x, previa = is.null(session$userData$hd_s3_previa))
}, al_entrar = list(`200` = LOTE_VIEJO, `100` = BASE, `50` = LEER_S3))
ok("B7 la base tira las copias de antes (la del proceso y el lote de la sesión): los datos leídos después son los de S3",
   identical(RES$b7$x, 2) && isTRUE(RES$b7$previa), paste(unlist(RES$b7), collapse = " "))

# B8: staff jumps. app.R's jump observer is priority -3: the bus's tick sees
# the new client first, waits, and the jump fixes the base before its loads.
reiniciar_b()
DATOS$t_cambia_beta <- data.frame(id = "b", x = 5)
otro_proceso("t_cambia", 7L); otro_proceso("t_cambia", 5L, cid = "beta")
L <- sesion_b(function(session, sh) {
  tic_b(session, 8)                                                     # home, base 7: nothing
  session$userData$cli("beta"); session$flushReact()                    # the jump: the tick waits
  session$userData$fijar("beta"); sh$t_cambia(DATOS$t_cambia_beta)      # the jump: base, then loads
  tic_b(session, 16)                                                    # nothing
  DATOS$t_cambia_beta <- data.frame(id = "b", x = 6); otro_proceso("t_cambia", 6L, cid = "beta")
  tic_b(session, 24)                                                    # beta's bump: reloaded
  DATOS$t_cambia <- data.frame(id = "a", x = 8); otro_proceso("t_cambia", 8L)   # acme moves meanwhile
  session$userData$cli(CID); session$flushReact()                       # back home: the tick waits
  session$userData$fijar(CID); sh$t_cambia(DATOS$t_cambia)              # base 8, then loads
  tic_b(session, 32)                                                    # nothing
  RES$x <- isolate(sh$t_cambia())$x
})
s <- sync_de(L)
ok("B8 saltos: entrar a beta y volver a casa no recargan nada (cada salto fija su base); el bump de beta, una línea con base=si",
   identical(RES$x, 8) && length(s) == 1L && grepl(" tablas=t_cambia:5>6:cambio base=si s=7 cid=beta$", s),
   paste(c(RES$x, s), collapse = " | "))

# B9 / B10: PERF11's batch and the bus.
reiniciar_b()
L <- sesion_b(function(session, sh) {
  e <- new.env(); assign("acme/t_s3.rds", list(estado = "ok", valor = data.frame(id = "s", x = 1), etag = "e1"), envir = e)
  session$userData$hd_s3_previa <- e
  assign("acme/t_s3.rds", data.frame(id = "s", x = 1), envir = .s3_preload_cache)
  q(bump_sync_version("t_s3", client_id = CID))                         # this session saved and bumps
  RES$b9 <- c(lote = exists("acme/t_s3.rds", envir = e, inherits = FALSE),
              proceso = exists("acme/t_s3.rds", envir = .s3_preload_cache, inherits = FALSE))
}, al_entrar = list())
ok("B9 un bump propio tira la llave del lote de la sesión y la copia del proceso", identical(unname(RES$b9), c(FALSE, FALSE)),
   paste(names(RES$b9), RES$b9, collapse = " "))
reiniciar_b()
.mem[["acme/t_s3.rds"]] <- data.frame(id = "s", x = 1); otro_proceso("t_s3", 1L)
L <- sesion_b(function(session, sh) {
  sh$t_s3(data.frame(id = "s", x = 1))
  e <- new.env(); assign("acme/t_s3.rds", list(estado = "ok", valor = data.frame(id = "s", x = 1), etag = "e1"), envir = e)
  session$userData$hd_s3_previa <- e                                    # the batch, read after the base
  .mem[["acme/t_s3.rds"]] <- data.frame(id = "s", x = 2); otro_proceso("t_s3", 2L)   # another process saves
  tic_b(session, 8)
  RES$x <- isolate(sh$t_s3())$x
})
ok("B10 la recarga por un bump de otro proceso lee S3, no el lote (PERF11): la sesión tiene el 2",
   identical(RES$x, 2) && any(grepl("t_s3:1>2:cambio", sync_de(L), fixed = TRUE)), paste(c(RES$x, sync_de(L)), collapse = " | "))
.mem_leer <- .mem_leer_real

cat("== W. app.R ==\n")
app <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
llamada <- regmatches(app, regexpr("setup_sync_bus\\(session, shared[^)]*\\)", app))
ok("W1 app.R pasa el número de sesión (.sn) a setup_sync_bus()", length(llamada) == 1L && grepl("sesion_n = \\.sn", llamada), llamada)
# (b) in app.R: the bus waits for a base; it is fixed BEFORE the data at
# sign-in (before PERF11's batch) and on every jump (before its first load);
# the three signals say so.
tramo <- function(desde, hasta) {
  i <- regexpr(desde, app, fixed = TRUE); if (i < 0) return("")
  r <- substring(app, i); j <- regexpr(hasta, r, fixed = TRUE); if (j < 0) "" else substring(r, 1, j)
}
pos <- function(txt, p) { i <- regexpr(p, txt, fixed = TRUE); if (i < 0) Inf else as.numeric(i) }
entrada <- tramo(".previa_abierta <- FALSE", "}, priority = 100)")
salto   <- tramo("observeEvent(jump_client_id(), {\n    jcid", "ignoreInit = TRUE, ignoreNULL = FALSE, priority = -3)")
ok("W2 la base va antes que los datos: al entrar antes del lote de la PERF11, y en el salto antes de su primera carga",
   grepl("espera_base_s = 60", llamada, fixed = TRUE) &&
     pos(entrada, ".sync_fijar_base(cid_pv)") < pos(entrada, "s3_previa_abrir(") && is.finite(pos(entrada, "s3_previa_abrir(")) &&
     pos(salto, ".sync_fijar_base(effective_cid)") < pos(salto, ".ctx_load(") && is.finite(pos(salto, ".ctx_load(")),
   sprintf("entrada %s/%s salto %s/%s", pos(entrada, ".sync_fijar_base(cid_pv)"), pos(entrada, "s3_previa_abrir("),
           pos(salto, ".sync_fijar_base(effective_cid)"), pos(salto, ".ctx_load(")))
ok("W3 las tres señales se registran con senal = TRUE",
   all(vapply(c("usuarios_db", "invitaciones_db", "erp_foto_db"), function(n)
     grepl(sprintf('register_synced\\("%s",[^\n]*senal = TRUE\\)', n), app), logical(1))))

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
