# =============================================================================
# tests/test_perf16_sync.R
# PERF16: what the sync bus reloads, and when (R/sync_bus.R).
#   L  the [SYNC] line: only from a poll that reloaded something (an empty
#      poll writes nothing); per table "table:local>global:what", with what =
#      cambio (new content: the reactive is written), igual (the same content,
#      nothing invalidated: T108) or falla (the loader answered NULL); utc=
#      first, s= and cid= last, as [TIEMPO]; the inline fallbacks when
#      R/diagnostico_cliente.R is not loaded
#   W  app.R passes the session number to setup_sync_bus()
# Real sync bus in testServer, in-memory S3 (tests/helpers/s3_memoria.R).
# Mutants (tests/helpers/perf16_mutantes.R, by hand): writing the line on
# every poll fails L1; never writing it fails L2.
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
reiniciar <- function() {
  s3_memoria_reset()
  .SYNC_REGISTRY <<- list(); .GlobalEnv$.sync_versions <- list()
  DATOS$t_cambia <- data.frame(id = "a", x = 1)
  register_synced("t_cambia", "t_cambia.rds", function(client_id = NULL) DATOS$t_cambia)
  register_synced("t_igual",  "t_igual.rds",  function(client_id = NULL) data.frame(id = "z", x = 0))
  register_synced("t_falla",  "t_falla.rds",  function(client_id = NULL) NULL)
}
# A session of client CID with the bus, session number 7; `cuerpo(session, sh)` runs inside.
sesion <- function(cuerpo, sesion_n = 7) {
  L <- character()
  L <- lineas(testServer(function(input, output, session) {
    sh <- list(t_cambia = reactiveVal(DATOS$t_cambia), t_igual = reactiveVal(data.frame(id = "z", x = 0)),
               t_falla = reactiveVal(NULL))
    session$userData$sh <- sh
    setup_sync_bus(session, sh, poll_ms = 8000, active_client_rv = function() CID, sesion_n = sesion_n)
  }, { session$flushReact(); cuerpo(session, session$userData$sh) }))
  L
}
sondear <- function(session) { session$elapse(8100); session$flushReact() }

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

cat("== W. app.R ==\n")
app <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
llamada <- regmatches(app, regexpr("setup_sync_bus\\(session, shared[^)]*\\)", app))
ok("W1 app.R pasa el número de sesión (.sn) a setup_sync_bus()", length(llamada) == 1L && grepl("sesion_n = \\.sn", llamada), llamada)

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
