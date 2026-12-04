# =============================================================================
# tests/test_perf2_a2_precarga.R  (PERF2, commit A2)
# app.R's Phase 2 batch caught every read error as NULL and STORED that NULL
# in .s3_preload_cache. (R/global.R's process-start preload had the same
# shape; it is dead code and PERF6 removes it, so it is not tested here.)
# A timeout or a 403 at the start of a session left that table as NULL (an empty table) for every session of the process, until
# the process wrote that key or died: A2 says a failed read is never an
# empty table. Now only a read that worked is cached; a failed one leaves
# the key out and the next read goes to S3 the usual way, with retries.
#
# The real code block is taken from app.R by its AST and run on the
# in-memory S3 (tests/helpers/s3_memoria.R; aws.s3 restored at the end).
# PERF2_RAIZ: the checkout whose app.R to take (the counter-test
# runs this same file against master's: it must fail there).
# Run from project root:  Rscript tests/test_perf2_a2_precarga.R
# =============================================================================
cat("=== test_perf2_a2_precarga ===\n\n")
source("tests/helpers/s3_memoria.R")
raiz <- Sys.getenv("PERF2_RAIZ", ".")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
en_cache <- function(k) exists(k, envir = .s3_preload_cache, inherits = FALSE)

# Find, anywhere in a parsed file, the first call whose deparse matches `pista`
# and whose head is `cabeza` (a name).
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

# ── F: app.R's Phase 2 batch ────────────────────────────────────────────────
ex_a <- parse(file.path(raiz, "app.R"), keep.source = FALSE)
bloque_a <- buscar(ex_a, "local", "Fetching deferred S3 objects")
ok("F0 the Phase 2 batch block is found in app.R", !is.null(bloque_a))
s3_memoria_reset()
CID <- "acme"
nombres <- setdiff(names(S3_KEYS), c("sync_versions", "notes"))
n_ok <- nombres[1]; n_falla <- nombres[2]; n_prohibido <- nombres[3]
full <- function(n) paste0(CID, "/", S3_KEYS[[n]])
assign(full(n_ok), data.frame(id = 1:3), envir = .mem)
assign(full(n_falla), data.frame(id = 1:7), envir = .mem)
assign(full(n_prohibido), data.frame(id = 1:4), envir = .mem)
.mem_falla <- full(n_falla); .mem_prohibido <- full(n_prohibido)
entorno <- new.env(parent = globalenv())
entorno$cid_lo <- CID; entorno$.synced_s3_keys <- character()
suppressMessages(eval(bloque_a, entorno))
ok("F1 a read that worked is cached under the full key", en_cache(full(n_ok)) && identical(nrow(.s3_preload_cache[[full(n_ok)]]), 3L))
ok("F2 a timeout is not cached -- it used to be NULL for every later session", !en_cache(full(n_falla)))
ok("F3 a 403 is not cached either", !en_cache(full(n_prohibido)))
ok("F4 a key that does not exist is not cached as NULL", !en_cache(full(nombres[4])))
.mem_falla <- character(); .mem_prohibido <- character()
v2 <- suppressMessages(.s3_read_with(S3_KEYS[[n_falla]], client_id = CID))
ok("F5 the next read of the failed key retries S3 and gets the table", is.data.frame(v2) && nrow(v2) == 7L)
v3 <- suppressMessages(.s3_read_with(S3_KEYS[[n_prohibido]], client_id = CID))
ok("F6 ... and the 403 one too, once S3 lets it", is.data.frame(v3) && nrow(v3) == 4L)

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
