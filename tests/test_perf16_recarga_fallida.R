# =============================================================================
# tests/test_perf16_recarga_fallida.R
# PERF16 (5/5): a reload whose read did not come out writes nothing and does
# not advance (R/sync_bus.R, .sync_sondeo(); R/persistence.R, s3_fallos_*()).
# Before, the bus advanced the version on any reload, and most loaders turn a
# failed read into an EMPTY table -- which the reload wrote into the session
# as the table's new content (a failed read is never an empty table).
#   R1  a failed read (a timeout) under a real loader (load_notes: a failed
#       read is an empty tibble, not NULL): the session keeps its copy, the
#       version stays, the line says :falla; the next poll reloads (:cambio)
#   R2  a loader that reads two keys and gets a table from the first: the
#       second one failing still makes the whole reload :falla
#   R3  a 404 S3 confirms is no failure: the table really is empty now, the
#       reload writes it and advances; a key cached as missing, the same
#   R4  the brakes: one failed reload per poll (the rest wait); a table that
#       failed for a client in this process is not tried again by any session
#       of that client for ventana_s (it stays pending) -- other tables still
#       reload, another client's same table is tried; failed tables go last
#   R5  the readers' register: a timeout and a 403 count (in .s3_read_with and
#       .s3_read); a 404 S3 confirms -- at the first try, or by the HEAD after
#       three failed tries -- does not, nor a missing-cache hit; a HEAD that
#       answers 403 or fails like the network after the tries does count;
#       s3_fallos_desde() names each key once, with how many failures; the
#       ring keeps the last .S3_FALLOS_ANILLO
# In-memory S3 (tests/helpers/s3_memoria.R), .sync_sondeo() driven directly.
# Mutants (by hand): advancing on a failure fails R1; not noting the failed
# read in the readers fails R1, R2 and R5; writing the failed value into the
# session fails R1; no brakes (no break, no window) fails R4.
#
# Run from project root:  Rscript tests/test_perf16_recarga_fallida.R
# =============================================================================
cat("=== test_perf16_recarga_fallida ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")                       # CLIENT_ID = acme; R/persistence.R; S3_KEYS
suppressMessages(sys.source("R/sync_bus.R", envir = globalenv()))

CID   <- "acme"
full  <- function(key, cid = CID) paste0(cid, "/", key)
SELLO <- full(S3_KEYS$sync_versions)
NOTAS <- full(S3_KEYS$notes)
notas <- function(ids) .normalize(tibble::tibble(id = ids, ledger = "AR", title = paste("nota", ids)), .schema_notes)
q <- function(expr) suppressWarnings(suppressMessages(expr))

# Another process bumped `tabla` to v in client cid's stamp.
otro_proceso <- function(tabla, v, cid = CID) {
  k <- full(S3_KEYS$sync_versions, cid); s <- .mem[[k]] %||% list(); s[[tabla]] <- v; .mem[[k]] <- s
}
# A new process: empty store, nothing in memory, no stamp read or failure kept.
reiniciar <- function() {
  s3_memoria_reset()
  for (e in list(.sync_leido, .sync_fallo)) rm(list = ls(e, all.names = TRUE), envir = e)
  .SYNC_REGISTRY <<- list(); .GlobalEnv$.sync_versiones <- list()
}
# One poll of one session; returns .sync_sondeo()'s list.
# cargar_cid: a staff jump's client (the loaders get it), as setup_sync_bus() passes it.
sondeo <- function(local, sh, cid = CID, ventana_s = 0, ahora = Sys.time(), cargar_cid = NULL)
  q(.sync_sondeo(local, sh, cid = cid, cargar_cid = cargar_cid, ventana_s = ventana_s, ahora = ahora))
filas <- function(rv) nrow(isolate(rv()))

cat("== R1. Una lectura fallida: la sesion conserva su copia y la version no avanza ==\n")
reiniciar()
register_synced("notes_df", S3_KEYS$notes, load_notes)
.mem[[NOTAS]] <- notas(c("n1", "n2", "n3"))            # another process saved a third note...
otro_proceso("notes_df", 2L)                           # ...and bumped
sh <- list(notes_df = reactiveVal(notas(c("n1", "n2"))))
.mem_falla <- NOTAS                                    # the reload's read times out (3 tries)
r1 <- sondeo(list(notes_df = 1L), sh)
ok("R1a :falla en la linea", identical(r1$recargas, "notes_df:1>2:falla"), paste(r1$recargas, collapse = ","))
ok("R1b la version local no avanza (sigue en 1)", identical(r1$local$notes_df, 1L), format(r1$local$notes_df))
ok("R1c la sesion conserva sus 2 notas (no la tabla vacia que devolvio load_notes)",
   filas(sh$notes_df) == 2L, filas(sh$notes_df))
.mem_falla <- character()
r1b <- sondeo(r1$local, sh)
ok("R1d el siguiente sondeo recarga: :cambio, version 2, 3 notas",
   identical(r1b$recargas, "notes_df:1>2:cambio") && identical(r1b$local$notes_df, 2L) && filas(sh$notes_df) == 3L,
   paste(c(r1b$recargas, filas(sh$notes_df)), collapse = " · "))

cat("== R2. Un loader que lee dos llaves: si una falla, la recarga entera es :falla ==\n")
reiniciar()
EXTRA <- full("t_extra.rds")
register_synced("t_doble", "t_doble.rds", function(client_id = NULL) {
  a <- .s3_read_with("t_doble.rds", client_id = client_id)
  b <- .s3_read_with("t_extra.rds", client_id = client_id)
  rbind(a, if (is.null(b)) a[0, , drop = FALSE] else b)
})
.mem[[full("t_doble.rds")]] <- data.frame(id = "a", x = 1)
.mem[[EXTRA]] <- data.frame(id = "b", x = 2)
otro_proceso("t_doble", 5L)
sh <- list(t_doble = reactiveVal(data.frame(id = c("a", "b"), x = c(0, 0))))
.mem_prohibido <- EXTRA                                # the second key answers 403
r2 <- sondeo(list(t_doble = 4L), sh)
ok("R2a una tabla de una fila (no NULL, no vacia) y aun asi :falla",
   identical(r2$recargas, "t_doble:4>5:falla"), paste(r2$recargas, collapse = ","))
ok("R2b nada escrito y sin avanzar", identical(r2$local$t_doble, 4L) && identical(isolate(sh$t_doble())$x, c(0, 0)))

cat("== R3. Un 404 que S3 confirma no es falla: la tabla de verdad esta vacia ==\n")
reiniciar()
register_synced("notes_df", S3_KEYS$notes, load_notes)
otro_proceso("notes_df", 3L)                           # the file is gone (nothing at NOTAS)
sh <- list(notes_df = reactiveVal(notas("n1")))
m0 <- s3_fallos_marca()
r3 <- sondeo(list(notes_df = 2L), sh)
ok("R3a :cambio, avanza a 3 y la sesion queda vacia", identical(r3$recargas, "notes_df:2>3:cambio") &&
     identical(r3$local$notes_df, 3L) && filas(sh$notes_df) == 0L, paste(r3$recargas, collapse = ","))
ok("R3b y el registro no se movio", s3_fallos_marca() == m0)
sh$notes_df(notas("n1")); otro_proceso("notes_df", 4L)  # again, now served from the missing cache
r3b <- sondeo(r3$local, sh)
ok("R3c una llave en el cache de faltantes (un 404 de hace poco), igual: :cambio",
   identical(r3b$recargas, "notes_df:3>4:cambio") && s3_fallos_marca() == m0, paste(r3b$recargas, collapse = ","))

cat("== R4. Los frenos: una recarga fallida por sondeo, la ventana y el orden ==\n")
reiniciar()
LLAMADAS <- new.env()
# Literal loaders: register_synced() re-encloses each one in .GlobalEnv
# (PERF-MEM), so a closure's own variables would be lost.
leer_t <- function(tb, client_id) {
  LLAMADAS[[tb]] <- (LLAMADAS[[tb]] %||% 0L) + 1L
  .s3_read_with(paste0(tb, ".rds"), client_id = client_id)
}
register_synced("t_a", "t_a.rds", function(client_id = NULL) leer_t("t_a", client_id))
register_synced("t_b", "t_b.rds", function(client_id = NULL) leer_t("t_b", client_id))
register_synced("t_c", "t_c.rds", function(client_id = NULL) leer_t("t_c", client_id))
for (tb in c("t_a", "t_b", "t_c")) {
  .mem[[full(paste0(tb, ".rds"))]] <- data.frame(id = tb, x = 1)
  .mem[[full(paste0(tb, ".rds"), "beta")]] <- data.frame(id = tb, x = 1)
  otro_proceso(tb, 1L); otro_proceso(tb, 1L, cid = "beta")
}
nuevo_sh <- function() list(t_a = reactiveVal(NULL), t_b = reactiveVal(NULL), t_c = reactiveVal(NULL))
cero <- list(t_a = 0L, t_b = 0L, t_c = 0L)
.mem_falla <- c(full("t_a.rds"), full("t_b.rds"))      # acme's t_a and t_b time out
t0 <- as.POSIXct("2026-12-12 10:00:00", tz = "UTC")
s1 <- sondeo(cero, nuevo_sh(), ventana_s = 4, ahora = t0)
ok("R4a primer sondeo: t_a falla y ahi para; t_b y t_c esperan (una lectura fallida por sondeo)",
   identical(s1$recargas, "t_a:0>1:falla") && is.null(LLAMADAS$t_b) && is.null(LLAMADAS$t_c),
   paste(s1$recargas, collapse = ","))
s2 <- sondeo(cero, nuevo_sh(), ventana_s = 4, ahora = t0 + 1)   # another session, 1 s later
ok("R4b otra sesion del cliente 1 s despues: no toca t_a (fallo hace < 4 s); prueba t_b, falla y para",
   identical(s2$recargas, "t_b:0>1:falla") && identical(LLAMADAS$t_a, 1L), paste(s2$recargas, collapse = ","))
s3 <- sondeo(cero, nuevo_sh(), ventana_s = 4, ahora = t0 + 2)
ok("R4c a los 2 s: t_a y t_b siguen pendientes sin leerse y t_c recarga",
   identical(s3$recargas, "t_c:0>1:cambio") && identical(LLAMADAS$t_a, 1L) && identical(LLAMADAS$t_b, 1L) &&
     identical(s3$local, list(t_a = 0L, t_b = 0L, t_c = 1L)), paste(s3$recargas, collapse = ","))
sb <- sondeo(cero, nuevo_sh(), cid = "beta", cargar_cid = "beta", ventana_s = 4, ahora = t0 + 2)   # a staff jump to beta
ok("R4d la ventana es por cliente: una sesion en beta recarga sus tres en ese mismo segundo",
   identical(sb$recargas, c("t_a:0>1:cambio", "t_b:0>1:cambio", "t_c:0>1:cambio")), paste(sb$recargas, collapse = ","))
s4 <- sondeo(cero, nuevo_sh(), ventana_s = 4, ahora = t0 + 5)
ok("R4e pasada la ventana, las que fallaron van al final: t_c primero, luego t_a (falla y para)",
   identical(s4$recargas, c("t_c:0>1:cambio", "t_a:0>1:falla")), paste(s4$recargas, collapse = ","))
.mem_falla <- character()
s5 <- sondeo(s4$local, nuevo_sh(), ventana_s = 4, ahora = t0 + 13)
ok("R4f cuando S3 responde, las dos se recargan en el siguiente sondeo y se olvida su falla",
   identical(sort(s5$recargas), c("t_a:0>1:cambio", "t_b:0>1:cambio")) && length(ls(.sync_fallo)) == 0L,
   paste(c(s5$recargas, ls(.sync_fallo)), collapse = ","))

cat("== R5. El registro de los lectores ==\n")
reiniciar()
.mem[["acme/existe.rds"]] <- data.frame(id = "e")
.mem[["acme/lento.rds"]]  <- data.frame(id = "l")   # it exists (else the HEAD confirms a 404)
cuenta <- function(expr) { m <- s3_fallos_marca(); q(expr); s3_fallos_marca() - m }
.mem_falla <- "acme/lento.rds"; .mem_prohibido <- "acme/prohibido.rds"
ok("R5a .s3_read_with: un tiempo agotado cuenta 1", cuenta(.s3_read_with("lento.rds", client_id = CID)) == 1L)
ok("R5b .s3_read_with: un 403 cuenta 1", cuenta(.s3_read_with("prohibido.rds", client_id = CID)) == 1L)
ok("R5c .s3_read: un tiempo agotado y un 403 cuentan", cuenta(.s3_read("lento.rds")) == 1L &&
     cuenta(.s3_read("prohibido.rds")) == 1L)
ok("R5d un 404 que S3 confirma al primer intento no cuenta (en los dos lectores)",
   cuenta(.s3_read_with("no_hay.rds", client_id = CID)) == 0L && cuenta(.s3_read("tampoco.rds")) == 0L)
ok("R5e un faltante en cache no cuenta", cuenta(.s3_read_with("no_hay.rds", client_id = CID)) == 0L)
ok("R5f una lectura que sale no cuenta", cuenta(.s3_read_with("existe.rds", client_id = CID)) == 0L)
# After three failed tries, the HEAD decides (.s3_missing_si_no_existe()).
tres_fallos <- function(full_key, bucket, ...) list(ok = FALSE, value = NULL, error = NULL, attempts = 3L, no_existe = FALSE)
orig_retry <- .s3_read_raw_with_retry; .s3_read_raw_with_retry <- tres_fallos
ok("R5g tres intentos fallidos y luego el HEAD dice 404: no cuenta",
   cuenta(.s3_read_with("borrado.rds", client_id = CID)) == 0L)
ok("R5h tres intentos fallidos y el HEAD responde 403: cuenta",
   cuenta(.s3_read_with("prohibido.rds", client_id = CID)) == 1L)
.mem_falla_cabeza <- "acme/sin_red.rds"
ok("R5i tres intentos fallidos y el HEAD falla como la red: cuenta",
   cuenta(.s3_read_with("sin_red.rds", client_id = CID)) == 1L)
.s3_read_raw_with_retry <- orig_retry
m <- s3_fallos_marca()
q(.s3_read_with("lento.rds", client_id = CID)); q(.s3_read_with("prohibido.rds", client_id = CID))
q(.s3_read_with("lento.rds", client_id = CID))
d <- s3_fallos_desde(m)
ok("R5j s3_fallos_desde(): cada llave una vez, attr n = cuantas fallas",
   setequal(d, c("acme/lento.rds", "acme/prohibido.rds")) && length(d) == 2L && identical(attr(d, "n"), 3L),
   paste(c(d, attr(d, "n")), collapse = ","))
for (i in seq_len(.S3_FALLOS_ANILLO + 5L)) s3_fallo_anotar(sprintf("acme/k%03d.rds", i))
ok("R5k el anillo guarda los ultimos .S3_FALLOS_ANILLO (el contador sigue)",
   length(.s3_fallos$ultimos) == .S3_FALLOS_ANILLO &&
     identical(.s3_fallos$ultimos[[.S3_FALLOS_ANILLO]]$llave, sprintf("acme/k%03d.rds", .S3_FALLOS_ANILLO + 5L)) &&
     s3_fallos_marca() - m == 3L + .S3_FALLOS_ANILLO + 5L)

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
