# =============================================================================
# tests/test_aws1b_moves_rebase.R
# AWS1b (2026-12-09): a treasury move ("se pierden las maniobras de
# tesorería") with AWS1's conditions. The Calendario's Mover button calls
# .apply_move() (R/ledger_module.R), which saves through
# .save_moves_deferred(rebase =): the re-read (.moves_read_live), the rebase
# and save_moves() are ONE write operation, so the PUT carries the If-Match of
# that re-read.
#   M1 B saves a move while A works on its old copy: A's save keeps B's move
#      (the rebase, as before AWS1)
#   M2 B writes BETWEEN A's re-read and A's PUT: the 412 sends A to its retry
#      (later(), 2 s), which re-reads and rebases again -- both moves stay; no
#      offline queue, no operation left open
# Counter-proof: without the operation around the rebase (ledger_module.R),
# M2 fails -- the PUT goes blind and wipes B's move.
# Why not a testServer of ledgerModuleServer: the Mover button needs
# modal_ctx() (a Calendario click with its day's detail) and the server reads
# some 30 pieces of `shared` plus the policy and pasivos pipelines; this runs
# the same code the button runs from .apply_move() down, over S3 in memory.
# Run from the repo root: Rscript --vanilla tests/test_aws1b_moves_rebase.R
# =============================================================================
cat("=== test_aws1b_moves_rebase ===\n\n")
suppressPackageStartupMessages(library(shiny))
source("tests/helpers/s3_memoria.R")
.app_data_cache <- list()
for (e in parse("R/global.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c(".cache_get", ".cache_set", ".cache_scoped_key"))
    eval(e, globalenv())
for (e in parse("R/ledger_module.R", encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c(".moves_read_live", ".save_moves_deferred", ".apply_move"))
    eval(e, globalenv())
for (f in c("R/data_pipeline.R", "R/policy_engine.R"))
  for (e in parse(f, encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% c("politica_facturas", ".politica_normalizar_facturas", ".politica_fecha",
                                    ".politica_doc", ".politica_doc_unica", ".mudanza_doc", ".mudanza_fecha",
                                    ".mudanza_docs_unicos", ".mudanza_viejas", "mudanzas_mover", "mudanzas_restaurar"))
      eval(e, globalenv())
showNotification  <- function(...) invisible(NULL)
tr                <- function(clave, ...) clave
log_action        <- function(...) invisible(NULL)
bump_sync_version <- function(...) invisible(NULL)
colas <- 0L; .queue_stage_entry <- function(...) { colas <<- colas + 1L; TRUE }

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

CID <- "networks"; MK <- paste0(CID, "/", S3_KEYS$moves)
mov <- function(docs, fecha, quien) .normalize(tibble::tibble(
  ledger = "AP", Empresa = "NCS", Moneda = "MXN", Documento = docs,
  FechaVenc_Proyectada = as.Date(fecha), moved_by = quien, last_updated = Sys.time()), .schema_moves)
sesion <- function(usuario, copia) {
  moves <- copia
  list(moves_db = function(v) if (missing(v)) moves else moves <<- v,
       current_user = function() usuario, effective_client_id = function() CID,
       home_client_id = function() CID, sap_data = function() list())
}
llave <- function(doc) data.frame(Empresa = "NCS", Moneda = "MXN", Documento = doc, stringsAsFactors = FALSE)
s3 <- function() get(MK, envir = .mem)
fecha_de <- function(doc) as.character(s3()$FechaVenc_Proyectada[s3()$Documento == doc])
# later(): the first try at once, a retry 2 s later.
correr <- function(seg = 0) { later::run_now(); if (seg > 0) for (i in seq_len(seg * 2L)) { Sys.sleep(0.5); later::run_now() } }
silencio <- function(expr) suppressMessages(suppressWarnings(expr))
inicio <- function() {
  s3_memoria_reset(); colas <<- 0L
  s3_memoria_escribir_otro(MK, mov(c("A1", "A2", "A3", "A4"), "2026-11-25", "inicio"))
  list(A = sesion("a", s3()), B = sesion("b", s3()))
}

# ── M1 · B saved while A worked on its old copy ─────────────────────────────
s <- inicio()
silencio({ .apply_move(llave("A2"), as.Date("2026-12-01"), "AP", s$B); correr() })
ok("M1 setup: el movimiento de B (A2) llegó a S3", identical(fecha_de("A2"), "2026-12-01"))
silencio({ .apply_move(llave("A1"), as.Date("2026-12-15"), "AP", s$A); correr() })
ok("M1 se guarda el de A (A1) y el de B (A2) sigue ahí", identical(fecha_de("A1"), "2026-12-15") && identical(fecha_de("A2"), "2026-12-01"))

# ── M2 · B writes between A's re-read and A's PUT ────────────────────────────
s <- inicio()
orig_leer <- .mem_leer; n_get <- 0L
.mem_leer <- function(object) {
  x <- orig_leer(object)
  if (identical(object, MK)) {
    n_get <<- n_get + 1L
    if (n_get == 1L) {   # right after A's re-read: B's move lands on S3
      y <- x; y$FechaVenc_Proyectada[y$Documento == "A2"] <- as.Date("2026-12-01"); y$moved_by[y$Documento == "A2"] <- "b"
      s3_memoria_escribir_otro(MK, y)
    }
  }
  x
}
avisos <- character()
withCallingHandlers({ .apply_move(llave("A1"), as.Date("2026-12-15"), "AP", s$A); correr(3) },
                    message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") },
                    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
.mem_leer <- orig_leer
ok("M2 B escribió entre la relectura de A y su PUT: hubo un 412", any(grepl("[AWS1] 412", avisos, fixed = TRUE)))
ok(sprintf("M2 el reintento de A relee y rebasa: quedan los dos movimientos (A1 %s, A2 %s)", fecha_de("A1"), fecha_de("A2")),
   identical(fecha_de("A1"), "2026-12-15") && identical(fecha_de("A2"), "2026-12-01"))
ok("M2 nada a la cola offline y ninguna operación abierta", identical(colas, 0L) && is.null(.s3_escritura_op$id))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
