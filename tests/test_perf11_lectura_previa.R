# =============================================================================
# tests/test_perf11_lectura_previa.R
# PERF11 (2026-12-10): the session's read-ahead (R/s3_lote.R). One batch at
# sign-in fills an environment of THIS session; the opening's reads find
# their tables there. The Coordinador's conditions, each with its own case:
#   L1 the batch fills it and a read is served from it (no GET)
#   L2 inside a write operation a read ALWAYS goes to S3 (rule 15)
#        (mutant: .s3_previa_buscar without the operation check -> L2 fails)
#   L3 "no_se" is never kept: the reader goes to S3 and gets the table
#        (rule 16; mutant: "no_se" kept as "falta" -> L3 fails)
#   L4 "falta" (S3's NoSuchKey) answers a strict read with no HEAD
#   L5 a strict read served from it notes the batch's ETag: a blind write
#        built on it, after someone else wrote, is a conflict (AWS1), and
#        with no one in between it is written
#   L6 a write drops the key: the next read goes to S3
#   L7 dropped at the 100 % (listo), at its timer, or when the session ends;
#        no timer left behind (PERF-MEM)
#   L8 the keys: the opening's, without sync_versions/notes/the tables
#        written outside .s3_write(); hd-admin's market caches in
#   L9 Phase 1/2's batch (s3_lote_precargar) does not read again what the
#        read-ahead holds
#   L10 a sync_bus reload drops the key (code guard)
# Over S3 in memory (tests/helpers/s3_memoria.R), never dev nor prod.
# Run from the repo root: Rscript --vanilla tests/test_perf11_lectura_previa.R
# =============================================================================
cat("=== test_perf11_lectura_previa ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressMessages({
  library(shiny)
  source("R/i18n.R"); source("R/sync_bus.R"); source("R/s3_lote.R")
})
CID <- "networks"
full <- function(k, cid = CID) .s3_key(k, client_id = cid)
silencio <- function(expr) suppressMessages(suppressWarnings(expr))
colas <- 0L; .queue_stage_entry <- function(...) { colas <<- colas + 1L; TRUE }
df_ids <- function(ids) data.frame(id = ids, v = ids, stringsAsFactors = FALSE)
cabezas <- function() sum(unlist(s3_memoria_cabezas()) %||% 0L)
# object_exists (what .s3_existe() asks with) is a HEAD too: counted here
.n_existe <- 0L; .s3_objeto_existe_orig <- s3_objeto_existe
s3_objeto_existe <- function(...) { .n_existe <<- .n_existe + 1L; .s3_objeto_existe_orig(...) }
cabezas <- function() sum(unlist(s3_memoria_cabezas()) %||% 0L) + .n_existe
# GETs that reached the store
orig_leer <- .mem_leer; n_get <- 0L
.mem_leer <- function(object) { n_get <<- n_get + 1L; orig_leer(object) }
en_sesion <- function(sess, expr) shiny::withReactiveDomain(sess, expr)
nueva <- function() shiny::MockShinySession$new()

A <- "conciliacion.rds"; B <- "ctas_cuentas.rds"; NADA <- "papelera.rds"
preparar <- function() {
  s3_memoria_reset(); n_get <<- 0L
  s3_memoria_escribir_otro(full(A), df_ids("a1")); s3_memoria_escribir_otro(full(B), df_ids("b1"))
}

# ── L1 · fills, and serves ───────────────────────────────────────────────────
preparar(); s <- nueva()
silencio(s3_previa_llenar(full(c(A, B, NADA)), session = s))
g0 <- n_get
x <- en_sesion(s, silencio(.s3_read_with(A, client_id = CID)))
ok(sprintf("L1 el lote llena el entorno de la sesión y la lectura sale de ahí (GET %d)", n_get - g0),
   identical(x$id, "a1") && n_get == g0 && is.environment(s$userData$hd_s3_previa))
otra <- nueva(); g0 <- n_get
y <- en_sesion(otra, silencio(.s3_read_with(A, client_id = CID)))
ok("L1 ... y es solo de esa sesión: otra sesión lee S3", identical(y$id, "a1") && n_get == g0 + 1L)

# ── L2 · never inside a write operation (rule 15) ───────────────────────────
s3_memoria_escribir_otro(full(A), df_ids(c("a1", "a2")))   # changed since the batch
g0 <- n_get
dentro <- en_sesion(s, silencio(s3_en_escritura(function() .s3_leer_para_escribir(A, CID))))
ok(sprintf("L2 dentro de una operación de escritura siempre va a S3 (GET %d) y ve lo nuevo", n_get - g0),
   n_get - g0 >= 1L && identical(sort(dentro$id), c("a1", "a2")))
ok("L2 ... y la operación se cierra", is.null(.s3_escritura_op$id))

# ── L3 · "no_se" is never kept (rule 16) ─────────────────────────────────────
preparar(); s <- nueva()
.mem_falla <- full(B)                       # the batch's read of B fails (not a 404)
silencio(s3_previa_llenar(full(c(A, B)), session = s))
ok("L3 un «no sé» del lote no se guarda en el entorno", !exists(full(B), envir = s$userData$hd_s3_previa, inherits = FALSE))
.mem_falla <- character(); g0 <- n_get
z <- en_sesion(s, silencio(.s3_read_with(B, client_id = CID)))
ok("L3 ... y su lector va a S3 y trae la tabla (nunca vacía)", identical(z$id, "b1") && n_get > g0)

# ── L4 · "falta" answers a strict read without a HEAD ───────────────────────
preparar(); s <- nueva()
silencio(s3_previa_llenar(full(c(A, NADA)), session = s))
h0 <- cabezas(); g0 <- n_get
w <- en_sesion(s, silencio(.s3_leer_para_escribir(NADA, CID)))
ok(sprintf("L4 una llave que no existe: la lectura estricta da NULL sin GET ni HEAD (GET %d, HEAD %d)", n_get - g0, cabezas() - h0),
   is.null(w) && n_get == g0 && cabezas() == h0)
ok("L4 ... y .s3_existe() responde FALSE sin HEAD", identical(en_sesion(s, .s3_existe(NADA, CID)), FALSE) && cabezas() == h0)
# Without the read-ahead (S3's own 404): one HEAD at most, not two
s3_memoria_reset(); h0 <- cabezas()
w2 <- silencio(.s3_leer_para_escribir(NADA, CID))
ok(sprintf("L4 sin lectura previa, un 404 se confirma con un solo HEAD, no dos (HEAD %d)", cabezas() - h0),
   is.null(w2) && cabezas() - h0 == 1L)

# ── L5 · the batch's ETag protects a blind write built on it ────────────────
etag_de <- function(k) get0(k, envir = .mem_etag, inherits = FALSE)
poner_etags <- function(s) { e <- s$userData$hd_s3_previa
  for (k in ls(e)) { v <- get(k, envir = e); if (identical(v$estado, "ok")) { v$etag <- etag_de(k); assign(k, v, envir = e) } } }
preparar(); s <- nueva()
silencio(s3_previa_llenar(full(A), session = s)); poner_etags(s)
base <- en_sesion(s, silencio(.s3_leer_para_escribir(A, CID)))   # strict, served by the batch
s3_memoria_escribir_otro(full(A), df_ids(c("a1", "del_otro")))   # someone writes after the batch
r <- tryCatch(en_sesion(s, silencio(.s3_write(rbind(base, df_ids("mio")), A, client_id = CID))), error = function(e) e)
ok("L5 escritura ciega sobre lo leído del lote, con otro escritor después: conflicto, lo del otro intacto",
   inherits(r, "s3_conflicto") && "del_otro" %in% get(full(A), envir = .mem)$id)
preparar(); s <- nueva()
silencio(s3_previa_llenar(full(A), session = s)); poner_etags(s)
base <- en_sesion(s, silencio(.s3_leer_para_escribir(A, CID)))
r <- tryCatch(en_sesion(s, silencio(.s3_write(rbind(base, df_ids("mio")), A, client_id = CID))), error = function(e) e)
ok("L5 ... y sin nadie en medio se escribe", !inherits(r, "error") && "mio" %in% get(full(A), envir = .mem)$id)

# ── L6 · a write drops the key ──────────────────────────────────────────────
ok("L6 la escritura saca la llave del entorno de la sesión", !exists(full(A), envir = s$userData$hd_s3_previa, inherits = FALSE))
g0 <- n_get
v <- en_sesion(s, silencio(.s3_read_with(A, client_id = CID)))
ok("L6 ... y la siguiente lectura va a S3", n_get > g0 && "mio" %in% v$id)

# ── L7 · dropped at the 100 %, at its timer, at the session's end ───────────
timers_previa <- function() sum(vapply(later:::list_queue(), function(x)
  exists("hecho", envir = environment(x$callback), inherits = FALSE) &&
    exists("cancelar", envir = environment(x$callback), inherits = FALSE), logical(1)))
preparar()
s <- nueva(); listo <- shiny::reactiveVal(FALSE)
en_sesion(s, silencio(s3_previa_abrir(full(A), session = s, listo = listo, segundos = 600)))
ok("L7 abierto: entorno lleno y un timer de respaldo", is.environment(s$userData$hd_s3_previa) && timers_previa() == 1L)
listo(TRUE); s$flushReact()
ok("L7 al 100 % se vacía y el timer se cancela", is.null(s$userData$hd_s3_previa) && timers_previa() == 0L)
s2 <- nueva()
en_sesion(s2, silencio(s3_previa_abrir(full(A), session = s2, listo = NULL, segundos = 0.3)))
Sys.sleep(0.5); later::run_now(0)
ok("L7 sin llegar al 100 %, el timer lo vacía", is.null(s2$userData$hd_s3_previa) && timers_previa() == 0L)
s3 <- nueva(); listo3 <- shiny::reactiveVal(FALSE)
en_sesion(s3, silencio(s3_previa_abrir(full(A), session = s3, listo = listo3, segundos = 600)))
s3$close()
ok("L7 la sesión que se cierra antes del 100 % no deja timer ni entorno", is.null(s3$userData$hd_s3_previa) && timers_previa() == 0L)

# ── L8 · the keys ───────────────────────────────────────────────────────────
for (f in c("R/avisos.R", "R/fx_banxico.R", "R/mercado_datos.R", "R/mercado.R"))
  if (file.exists(f)) suppressMessages(sys.source(f, envir = globalenv()))
for (e in parse("R/global.R"))   # the SAP snapshots' keys, as s3_memoria.R takes S3_KEYS
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "S3_KEYS_CRITICAL")) eval(e, globalenv())
ll <- s3_previa_llaves("Networks", "Luis")
ok("L8 las llaves de la apertura, con el prefijo del cliente en minúsculas",
   all(full(c(A, B, "pagar_hoy_sync.rds", "agenda_sync_config.rds", "sap_snapshot_AR.rds")) %in% ll) &&
     full("avisos/avisos.rds") %in% ll && full("saldos_apertura_user_luis.rds") %in% ll)
ok("L8 sin sync_versions, notes ni las tablas que se escriben fuera de .s3_write()",
   !any(full(c("sync_versions.rds", "calendar_notes.rds", "usuarios.rds", "app_audit.rds", "pagos_generados.rds", "pasivos_audit.rds")) %in% ll))
ok("L8 con los cachés de mercado de hd-admin", all(c("hd-admin/fx/banxico_fix.rds", "hd-admin/mercado/bce.rds", "hd-admin/mercado/inhabiles.rds") %in% ll))
ok("L8 sin cliente: ninguna", !length(s3_previa_llaves("")))

# ── L9 · the phases' batch does not read again ──────────────────────────────
preparar(); s <- nueva()
silencio(s3_previa_llenar(full(c(A, NADA)), session = s))
g0 <- n_get
puestas <- en_sesion(s, silencio(s3_lote_precargar(full(c(A, NADA, B)), cache = .s3_preload_cache)))
ok(sprintf("L9 el lote de las fases solo lee lo que la lectura previa no tiene (GET %d)", n_get - g0),
   n_get - g0 == 1L && identical(puestas, full(B)))

# ── L10 · a sync reload drops the key (code guard) ─────────────────────────
sb <- paste(deparse(setup_sync_bus), collapse = "\n")
ok("L10 la recarga del sync_bus saca la llave de la lectura previa", grepl(".s3_previa_olvidar(key_full)", sb, fixed = TRUE))

.mem_leer <- orig_leer
s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
