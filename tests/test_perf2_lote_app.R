# =============================================================================
# tests/test_perf2_lote_app.R  (PERF2)
# The S3 batch (R/s3_lote.R) wired into the app: app.R's Phase 2 batch and its
# Phase 1 reads (R/global.R's preload is dead code PERF6 removes: untouched).
# The real blocks are taken from the
# files by their AST and run on the in-memory S3 (tests/helpers/s3_memoria.R);
# the batch reads through the fake aws.s3::s3readRDS via the same hook
# tests/helpers/arranque_app.R uses (option hopdesk.s3_lote_lector).
#   S  three states in the app: only a 200 is cached; a timeout or a 403 is
#      neither cached nor "missing"; a 404 is "missing" with T88-3's TTL.
#   R  sync-registered tables: read fresh in this session's batch (an older
#      session's leftover is never served) and handed back for release;
#      notes / sync_versions stay out.
#   C  two clients and a staff jump: nothing crosses.
#   Q  rule 15: a read-before-write never takes the batch's copy.
#   T  text guards on app.R / arranque_app.R / persistence.R.
# Run from project root:  Rscript tests/test_perf2_lote_app.R
# =============================================================================
cat("=== test_perf2_lote_app ===\n\n")
source("tests/helpers/s3_memoria.R")
source("R/s3_lote.R")
lecturas <- character()
options(hopdesk.s3_lote_lector = function(llave, bucket) { lecturas <<- c(lecturas, llave); aws.s3::s3readRDS(object = llave, bucket = bucket) },
        hopdesk.s3_lote_cubeta_permitida = NULL)

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
en_cache <- function(k) exists(k, envir = .s3_preload_cache, inherits = FALSE)
falta <- function(k) isTRUE(.s3_missing_cache_hit(k))
buscar <- function(ex, cabeza, pista) {
  hallado <- NULL
  visitar <- function(e) {
    if (!is.null(hallado) || !is.call(e)) return(invisible())
    if (is.name(e[[1]]) && identical(as.character(e[[1]]), cabeza) &&
        any(grepl(pista, deparse(e, width.cutoff = 500L), fixed = TRUE))) { hallado <<- e; return(invisible()) }
    for (i in seq_along(e)[-1]) tryCatch({ s <- e[[i]]; if (!is.null(s)) visitar(s) }, error = function(err) NULL)
  }
  for (e in ex) visitar(e)
  hallado
}
ex_a <- parse("app.R", keep.source = FALSE)
lote_f2 <- buscar(ex_a, "local", "Fetching deferred S3 objects")
ok("S0 the Phase 2 batch block is found", !is.null(lote_f2))
correr_f2 <- function(cid, sincronizadas = character()) {
  en <- new.env(parent = globalenv()); en$cid_lo <- cid; en$.synced_s3_keys <- sincronizadas
  suppressMessages(eval(lote_f2, en))
}

# ── S: three states in the app ──────────────────────────────────────────────
s3_memoria_reset(); lecturas <- character()
CID <- "acme"; full <- function(n, cid = CID) paste0(cid, "/", S3_KEYS[[n]])
nombres <- setdiff(names(S3_KEYS), c("sync_versions", "notes"))
n_ok <- nombres[1]; n_timeout <- nombres[2]; n_403 <- nombres[3]; n_404 <- nombres[4]
for (n in c(n_ok, n_timeout, n_403)) assign(full(n), data.frame(id = 1:3), envir = .mem)
.mem_falla <- full(n_timeout); .mem_prohibido <- full(n_403)
tr0 <- correr_f2(CID)
ok("S1 the batch read every needed key in one go", all(vapply(nombres, full, "") %in% lecturas))
ok("S2 a 200 is cached under the full key", en_cache(full(n_ok)))
ok("S3 a timeout: not cached and not marked missing (A2)", !en_cache(full(n_timeout)) && !falta(full(n_timeout)))
ok("S4 a 403 (no ListBucket / no permission): not cached and not missing -- it falls to today's path",
   !en_cache(full(n_403)) && !falta(full(n_403)))
ok("S5 a 404: marked missing (T88-3's TTL), never cached as NULL", falta(full(n_404)) && !en_cache(full(n_404)))
.mem_falla <- character(); .mem_prohibido <- character()
ok("S6 the timeout key's load_*() then reads S3 (with retries) and gets the table",
   identical(nrow(suppressMessages(.s3_read_with(S3_KEYS[[n_timeout]], client_id = CID))), 3L))
lecturas <- character()
ok("S7 the 404 key's load_*() answers NULL from the missing cache, no S3 trip",
   is.null(suppressMessages(.s3_read_with(S3_KEYS[[n_404]], client_id = CID))) && !length(lecturas))
ok("S8 no sync-registered table in this run: nothing to release", identical(tr0, character()))

# ── R: sync-registered tables ───────────────────────────────────────────────
s3_memoria_reset(); lecturas <- character()
sinc <- c(S3_KEYS$moves, S3_KEYS$tags, S3_KEYS$notes, S3_KEYS$sync_versions)
assign(full("moves"), data.frame(v = "fresco"), envir = .mem)
assign(full("tags"), data.frame(v = "fresco"), envir = .mem)
assign(full("proveedores"), data.frame(v = "no registrada"), envir = .mem)
assign(full("moves"), data.frame(v = "VIEJO de otra sesion"), envir = .s3_preload_cache)   # a leftover
tr <- correr_f2(CID, sincronizadas = sinc)
ok("R1 a registered table is read in this session's batch", full("moves") %in% lecturas && full("tags") %in% lecturas)
ok("R2 ... an older session's leftover is NEVER served: the fresh copy replaced it",
   identical(.s3_preload_cache[[full("moves")]]$v, "fresco"))
ok("R3 the registered ones it stored come back for release", setequal(tr, c(full("moves"), full("tags"))))
ok("R4 notes and sync_versions stay out of the batch (always a direct read)",
   !any(c(full("notes"), full("sync_versions")) %in% lecturas))
s3_lote_soltar(tr)
ok("R5 once released, they are out of the cache: a later reader goes to S3", !en_cache(full("moves")) && !en_cache(full("tags")))
ok("R6 a non-registered table read in the same batch stays cached after the release (as today)",
   en_cache(full("proveedores")) && !(full("proveedores") %in% tr))

# ── C: two clients, a staff jump ────────────────────────────────────────────
s3_memoria_reset(); lecturas <- character()
assign(full(n_ok, "acme"), data.frame(c = "acme"), envir = .mem)
assign(full(n_ok, "beta"), data.frame(c = "beta"), envir = .mem)
invisible(correr_f2("acme")); invisible(correr_f2("beta"))
ok("C1 the same file of two clients: two entries, each with its own data",
   identical(.s3_preload_cache[[full(n_ok, "acme")]]$c, "acme") && identical(.s3_preload_cache[[full(n_ok, "beta")]]$c, "beta"))
ok("C2 every request carried its own client's prefix", all(grepl("^(acme|beta)/", lecturas)))
s3_memoria_reset(); lecturas <- character()
Sys.setenv(CLIENT_ID = "hd-admin")   # the shared deployment; staff jumps to beta
assign(full(n_ok, "beta"), data.frame(c = "beta"), envir = .mem)
assign(full(n_ok, "hd-admin"), data.frame(c = "hd-admin"), envir = .mem)
invisible(correr_f2("beta"))
ok("C3 staff jumping to beta reads beta's keys only, never hd-admin's",
   all(startsWith(lecturas, "beta/")) && identical(.s3_preload_cache[[full(n_ok, "beta")]]$c, "beta") &&
   !en_cache(full(n_ok, "hd-admin")))
Sys.setenv(CLIENT_ID = "acme")

# ── Q: rule 15 -- a read-before-write never takes the batch's copy ──────────
s3_memoria_reset()
assign(full("moves"), data.frame(v = "S3 ahora"), envir = .mem)
assign(full("moves"), data.frame(v = "copia del lote"), envir = .s3_preload_cache)
ok("Q1 .s3_leer_para_escribir() reads S3, not the batch's copy",
   identical(.s3_leer_para_escribir(S3_KEYS$moves, CID)$v, "S3 ahora"))
cuerpo <- paste(deparse(.s3_leer_para_escribir), collapse = "\n")
ok("Q2 guard: .s3_leer_para_escribir() names no s3_lote_* and clears the preload cache first",
   !grepl("s3_lote", cuerpo) && grepl(".s3_preload_cache", cuerpo, fixed = TRUE))
ok("Q3 guard: R/persistence.R never calls the batch (its reads keep today's path)",
   !any(grepl("s3_lote_", readLines("R/persistence.R", warn = FALSE))))

# ── T: text guards ──────────────────────────────────────────────────────────
app_txt <- readLines("app.R", warn = FALSE)
i_lote <- which(startsWith(app_txt, 'source("R/s3_lote.R")'))
ok("T1 app.R sources R/s3_lote.R once, at top level", length(i_lote) == 1L)
ok("T1b R/global.R does not use the batch (its preload is PERF6's)",
   !any(grepl("s3_lote_", readLines("R/global.R", warn = FALSE), fixed = TRUE)))
i_solt <- grep("s3_lote_soltar(.perf2_transitorias)", app_txt, fixed = TRUE)
i_done <- grep("[LOAD] Phase 2 done", app_txt, fixed = TRUE)
i_seed <- grep("forecasting_seed_if_empty(client_id = cid_lo)", app_txt, fixed = TRUE)
ok("T2 Phase 2 releases the registered tables after its last read and before 'Phase 2 done'",
   length(i_solt) >= 2L && any(i_solt > max(i_seed) & i_solt < min(i_done)))
ok("T3 ... and later() releases them even if the observer aborts",
   any(grepl("later::later(function() s3_lote_soltar(.perf2_transitorias), 0)", app_txt, fixed = TRUE)))
i_p1 <- grep("s3_lote_soltar(.p1_lote)", app_txt, fixed = TRUE)
i_pm <- grep("pm_snap <- tryCatch(load_policy_moves(client_id = cid_p1)", app_txt, fixed = TRUE)
ok("T4 Phase 1's batch is released right after its three reads (and by later())",
   length(i_pm) == 1L && any(i_p1 == i_pm + 1L) && any(grepl("later::later(function() s3_lote_soltar(.p1_lote), 0)", app_txt, fixed = TRUE)))
arr <- paste(readLines("tests/helpers/arranque_app.R", warn = FALSE), collapse = "\n")
ok("T5 the start test's net hooks the batch (lector = its patched s3readRDS)",
   grepl("hopdesk.s3_lote_lector = function(llave, bucket) aws.s3::s3readRDS(object = llave, bucket = bucket)", arr, fixed = TRUE))
ok("T6 the new code builds keys with .s3_key(..., client_id = ...)",
   any(grepl("vapply(k, .s3_key, character(1), client_id = cid_lo", app_txt, fixed = TRUE)) &&
   any(grepl(".s3_key, character(1), client_id = cid_p1", app_txt, fixed = TRUE)))

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
