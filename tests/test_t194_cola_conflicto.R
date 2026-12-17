# =============================================================================
# tests/test_t194_cola_conflicto.R
# T194 (PENDIENTES 312, case C): the offline queue replays a confirmation
# over the retry that already saved it.
#   1. beto confirms a payment; S3 answers the read, but both uploads fail:
#      the caller gets the error («reintentar», Agenda) and the table is
#      staged in the offline queue (R/persistence.R -> R/offline_queue.R);
#   2. beto confirms again, as the screen asks: the retry saves, with its
#      own confirmacion_id, and its «pagada» goes out;
#   3. S3 answers again and the queue replays the first attempt.
# Until T194 (d518d675 and before) the replay saw the conflict (the version
# moved), backed up what S3 held and uploaded anyway (last write wins): the
# retry's row was gone, the first attempt's was back, and Panorama's observer
# published a SECOND «pagada» for the same payment. bancos_confirmados only
# grows (S3_RED), so that net let it through only when the row count was the
# same -- exactly a retry. On d518d675 sections 1 and 2 fail: the damage.
# T194 (Luis, 2026-12-17; OFFLINE_WRITE_QUEUE_DESIGN.md «Replay policy»): a
# conflict is "blocked", nothing is written over the retry, and the audit row
# names both versions and where the staged copy stays. With someone else's
# confirmation in between it is blocked too (section 3).
#   Part A: the real queue, .s3_write and modificar_bancos_confirmados() on
#           the in-memory S3 of tests/helpers/s3_memoria.R.
#   Part B: the real panoramaServer and requisitions code (the t135 fixture),
#           in a child R process (its own fake S3), fed the tables of part A.
# Run from project root:  Rscript --vanilla tests/test_t194_cola_conflicto.R
# =============================================================================
cat("=== test_t194_cola_conflicto ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
q <- function(expr) suppressWarnings(suppressMessages(expr))

source("tests/helpers/s3_memoria.R")
q(source("R/offline_queue.R"))
q(source("R/bancos_persistence.R"))
for (e in parse("R/sync_bus.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c(".SYNC_REGISTRY", "register_synced"))
    eval(e, globalenv())
if (!exists(".SYNC_REGISTRY")) .SYNC_REGISTRY <- list()
register_synced("bancos_confirmados_db", S3_KEYS$bancos_confirmados, function(client_id = NULL) NULL)   # app.R:2094

CID <- "acme"
CK  <- paste0(CID, "/", S3_KEYS$bancos_confirmados)
VK  <- paste0(CID, "/", S3_KEYS$sync_versions)
TABLA <- "bancos_confirmados_db"
.LOG <- list()
log_action <- function(user, module, action, description, ...) {
  .LOG[[length(.LOG) + 1L]] <<- list(action = action, description = description); invisible(NULL)
}
acciones <- function() vapply(.LOG, `[[`, character(1), "action")
# The bus: the stamp lives in the store; the session knows the version it last saw.
bump_sync_version <- function(table_name, client_id) {
  v <- get(VK, envir = .mem); v[[table_name]] <- (v[[table_name]] %||% 0L) + 1L
  assign(VK, v, envir = .mem); TRUE
}
sync_version <- function(name, client_id = NULL, si_no = 0L) {
  v <- .GlobalEnv$.sync_versiones[[client_id]][[name]]
  if (is.null(v)) si_no else as.integer(v)
}
options(hopdesk.queue_dir = file.path(tempdir(), paste0("t194_cola_", Sys.getpid())))

fila <- function(id, por, provision = "P1", documento = "F-100", importe = 2000, cuando = Sys.time())
  tibble::tibble(confirmacion_id = id, agenda_item_id = paste0("A-", documento), empresa = "NCS", parte = "AMAZON",
                 documento = documento, importe = importe, moneda = "MXN", fecha = Sys.Date(), tipo = "pago",
                 confirmado_at = cuando, confirmado_por = por, eliminado = FALSE, provision_id = provision)
INICIO <- tibble::tibble()
empezar <- function() {
  s3_memoria_reset(); .LOG <<- list()
  unlink(.queue_root_dir(), recursive = TRUE)
  inicio <- dplyr::bind_rows(fila("C0a", "ana", NA, "F-001", 500, Sys.time() - 7200),
                             fila("C0b", "ana", NA, "F-002", 750, Sys.time() - 3600))
  assign(CK, .normalize(inicio, .schema_bancos_confirmados), envir = .mem)
  assign(VK, list(bancos_confirmados_db = 5L), envir = .mem)
  .GlobalEnv$.sync_versiones <- list(acme = list(bancos_confirmados_db = 5L))   # what beto's session last saw
}
confirmar <- function(id, por, ...) {   # Agenda's Confirmar: append to what S3 holds now, then bump (pagar_hoy_module.R:386-394)
  r <- tryCatch(q(modificar_bancos_confirmados(CID, function(c) dplyr::bind_rows(c, fila(id, por, ...)))),
                error = function(e) e)
  if (!inherits(r, "error")) bump_sync_version(TABLA, CID)
  r
}
# put_object (the replay) stores bytes, as S3 does: read back through s3readRDS (as test_cola_sesion).
leer <- function() aws.s3::s3readRDS(object = CK, bucket = "fake-bucket")
en_s3 <- function() leer()$confirmacion_id
estado <- function() .queue_read_manifest(CID)$status

# ── 1 · Case C: the retry, then the replay ──────────────────────────────────
cat("== 1. case C: a retry, then the queue replays the first attempt ==\n")
empezar()
.mem_falla_escritura <- CK
t1 <- Sys.time()
r1 <- confirmar("C1", "beto", cuando = t1)
.mem_falla_escritura <- character()
ok("1.1 setup: the first attempt fails for the caller (it shows «reintentar») and its table waits in the queue",
   inherits(r1, "error") && identical(estado(), "pending") && !"C1" %in% en_s3())
r2 <- confirmar("C2", "beto", cuando = t1 + 5)
reintento <- leer()
ok("1.2 setup: the retry saves, with its own confirmacion_id", !inherits(r2, "error") && "C2" %in% en_s3())
subidas_antes <- .mem_subidas
q(.queue_flush_client(CID))
final <- leer()
ok("1.3 after the replay S3 still holds the retry (C2)", "C2" %in% final$confirmacion_id)
ok("1.4 ...and not the first attempt (C1): the payment is confirmed once",
   is.data.frame(final) && !"C1" %in% final$confirmacion_id)
ok("1.5 the queue uploaded nothing over it", .mem_subidas == subidas_antes)
ok("1.6 the entry is \"blocked\", never retried, and its payload stays on disk",
   identical(estado(), "blocked") && file.exists(file.path(.queue_entries_dir(CID), sprintf("%012d.rds", 1L))))
bloqueo <- vapply(Filter(function(x) identical(x$action, "_queue_conflict_blocked"), .LOG), `[[`, character(1), "description")
ok("1.7 the conflict is logged once as blocked (_queue_conflict_blocked), with both versions and the copy's path; not replayed (_conflict_replay)",
   length(bloqueo) == 1L && grepl("expected=5, now=6", bloqueo, fixed = TRUE) &&
     grepl(file.path(.queue_entries_dir(CID), sprintf("%012d.rds", 1L)), bloqueo, fixed = TRUE) &&
     !"_conflict_replay" %in% acciones())
cat(sprintf("      | S3 after the replay: %s · queue: %s · uploads by the queue: %d · log: %s\n",
            paste(final$confirmacion_id, collapse = ", "), paste(estado(), collapse = ", "),
            .mem_subidas - subidas_antes, paste(acciones(), collapse = ", ")))

# ── 2 · The second «pagada» (part B, real Panorama observer) ────────────────
cat("\n== 2. Panorama's observer, fed the retry and then what the replay left ==\n")
avisos <- tryCatch(callr::r(function(wd, tablas) {
  setwd(wd)
  source("tests/helpers/t194_observador_pagos.R")
  observador_pagadas(tablas, desde = tablas$desde)
}, args = list(wd = getwd(), tablas = list(reintento = reintento, final = final, desde = t1 - 60))),
error = function(e) { message("  ERROR (child): ", conditionMessage(e)); NULL })
ok("2.1 setup: the retry's «pagada» reaches ana (who asked for the requisition)", identical(avisos$tras_reintento, 1L))
ok("2.2 after the replay ana still has ONE «pagada», not a second one for the same payment",
   identical(avisos$tras_reproduccion, 1L))
cat(sprintf("      | «pagada» notices for ana: %s after the retry, %s after the replay\n",
            avisos$tras_reintento %||% "?", avisos$tras_reproduccion %||% "?"))

# ── 3 · Someone else's confirmation in between: blocked too ──────────────────
# Before T194 the row-count net (S3_RED) refused this one already: the replay
# would remove C2 and C3. Now the conflict blocks it first.
cat("\n== 3. with someone else's confirmation in between, it is blocked too ==\n")
empezar()
.mem_falla_escritura <- CK
r1 <- confirmar("C1", "beto", cuando = t1)
.mem_falla_escritura <- character()
r3 <- confirmar("C3", "ana", provision = NA, documento = "F-300", importe = 90, cuando = t1 + 2)
r2 <- confirmar("C2", "beto", cuando = t1 + 5)
subidas_antes <- .mem_subidas
q(.queue_flush_client(CID))
final3 <- en_s3()
ok("3.1 ana's C3 and beto's retry C2 stay; nothing uploaded; the entry is blocked",
   all(c("C2", "C3") %in% final3) && !"C1" %in% final3 && .mem_subidas == subidas_antes && identical(estado(), "blocked"))
cat(sprintf("      | S3: %s · log: %s\n", paste(final3, collapse = ", "), paste(acciones(), collapse = ", ")))

s3_memoria_restaurar()
unlink(getOption("hopdesk.queue_dir"), recursive = TRUE)
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
