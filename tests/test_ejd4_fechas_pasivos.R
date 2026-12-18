# =============================================================================
# tests/test_ejd4_fechas_pasivos.R
# EJD4: a liability's created_at never changes and its updated_at never goes
# back to NA once S3 holds it, whatever the change of a save does. T22 lost
# both for every liability (each save wrote NA); this is the guard on the one
# write path, modificar_pasivos_liabilities(). Each restored date leaves one
# [PASIVOS_FECHA_RESTAURADA] line on stderr. On the in-memory S3 of
# tests/helpers/s3_memoria.R (never a real bucket).
#   A  created_at: NA, another value or a dropped column -> S3's value back
#   B  updated_at: NA -> S3's value back; a new value is kept
#   C  what the guard leaves alone: new rows, rows S3 had with NA, removed rows
#   D  the stderr line (client, liability, field; never a name or an amount)
#   E  the wizard: editing a liability no longer on S3 gets created_at = now
#      (already so: `edita` needs a previous row; kept as a fence)
# Mutant: without the guard's call in modificar_pasivos_liabilities(),
# A1-A4, B1 and D1 fail (checked on d518d675).
# Run from project root:  Rscript tests/test_ejd4_fechas_pasivos.R
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(tibble); library(lubridate); library(uuid)
})
source("tests/helpers/s3_memoria.R")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/monedas.R")
source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R",
            "R/pasivos_capabilities.R", "R/pasivos_audit.R", "R/forecasting_resolve.R",
            "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_wizard_validate.R",
            "R/pasivos_wizard_module.R", "R/i18n.R"))
  suppressMessages(source(f))

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
callado <- function(expr) invisible(utils::capture.output(suppressMessages(expr)))
# The guard's stderr lines of one call (and nothing else of it on screen).
lineas_err <- function(expr) {
  tf <- tempfile(); con <- file(tf, open = "wt")
  sink(con, type = "message")
  on.exit({ sink(type = "message"); close(con) }, add = TRUE)
  callado(expr)
  sink(type = "message"); close(con); on.exit()
  grep("PASIVOS_FECHA_RESTAURADA", readLines(tf, warn = FALSE), value = TRUE)
}

CID <- "acme"
CREADO   <- as.POSIXct("2026-08-01 10:00:00", tz = "UTC")
CAMBIADO <- as.POSIXct("2026-09-01 12:30:00", tz = "UTC")
pasivo <- function(id, nombre, categoria = "regular") {
  l <- pasivos_wizard_draft_to_liability(list(
    categoria = "regular", nombre = nombre, empresa = "NG", parte = paste("Parte", id),
    moneda_pago = "MXN", recurrence_type = "monthly_day", recurrence_params = list(day = 15L),
    fecha_inicio = as.Date("2026-08-01"), amount_default = 100), mode = "create", user = "ana")
  l$id <- id; l$categoria <- categoria; l$created_at <- CREADO; l$updated_at <- CAMBIADO; l
}
LIABS0 <- dplyr::bind_rows(pasivo("L1", "Renta"), pasivo("L2", "Credito Banco X", "financiero"), pasivo("L3", "Seguro"))
sembrar <- function(liabs = LIABS0) { s3_memoria_reset(); callado(save_pasivos_liabilities(liabs, client_id = CID)) }
en_s3 <- function() load_pasivos_liabilities(client_id = CID)
fila <- function(df, id) df[df$id %in% id, , drop = FALSE]
num <- function(x) as.numeric(x)

# ── A: created_at never changes ───────────────────────────────────────────────
sembrar()
err <- lineas_err(modificar_pasivos_liabilities(CID, function(f) { f$created_at[2] <- NA; f$notas[2] <- "x"; f }))
ok(num(fila(en_s3(), "L2")$created_at) == num(CREADO), "A1: a change that sets created_at to NA gets S3's value back")
ok(identical(fila(en_s3(), "L2")$notas, "x"), "A1b: the rest of the change is saved")

sembrar()
callado(modificar_pasivos_liabilities(CID, function(f) { f$created_at[1] <- Sys.time(); f }))
ok(num(fila(en_s3(), "L1")$created_at) == num(CREADO), "A2: a change that moves created_at gets S3's value back")

sembrar()
callado(modificar_pasivos_liabilities(CID, function(f) { f$created_at <- NULL; f$notas[3] <- "y"; f }))
ok(all(num(en_s3()$created_at) == num(CREADO)), "A3: a change that drops the column gets every created_at back")

sembrar()
callado(modificar_pasivos_liabilities(CID, function(f) { f$created_at <- NA; f$updated_at <- NA; f$notas[1] <- "z"; f }))
ok(all(num(en_s3()$created_at) == num(CREADO)) && all(num(en_s3()$updated_at) == num(CAMBIADO)),
   "A4: T22's bug itself (every date NA, logical) writes no NA")

# ── B: updated_at never goes back to NA ───────────────────────────────────────
sembrar()
callado(modificar_pasivos_liabilities(CID, function(f) { f$updated_at[3] <- NA; f$notas[3] <- "w"; f }))
ok(num(fila(en_s3(), "L3")$updated_at) == num(CAMBIADO), "B1: a change that sets updated_at to NA gets S3's value back")

sembrar()
NUEVA <- as.POSIXct("2026-12-17 10:00:00", tz = "UTC")
callado(modificar_pasivos_liabilities(CID, function(f) { f$updated_at[3] <- NUEVA; f }))
ok(num(fila(en_s3(), "L3")$updated_at) == num(NUEVA), "B2: a new updated_at is kept (it may move)")

# ── C: what the guard leaves alone ────────────────────────────────────────────
sembrar()
nueva <- pasivo("L4", "Nueva"); nueva$created_at <- NUEVA; nueva$updated_at <- NUEVA
callado(modificar_pasivos_liabilities(CID, function(f) dplyr::bind_rows(f, nueva)))
ok(num(fila(en_s3(), "L4")$created_at) == num(NUEVA), "C1: a new row keeps its own created_at")

x <- LIABS0; x$created_at[2] <- NA; x$updated_at[2] <- NA
sembrar(x)
err <- lineas_err(modificar_pasivos_liabilities(CID, function(f) { f$notas[2] <- "v"; f }))
ok(is.na(fila(en_s3(), "L2")$created_at) && !length(err),
   "C2: a row S3 already had with NA stays NA, silently (nothing to restore)")

sembrar()
x <- LIABS0; x$created_at[2] <- NA; x$updated_at[2] <- NA
sembrar(x)
callado(modificar_pasivos_liabilities(CID, function(f) { f$created_at[2] <- CREADO; f }))
ok(num(fila(en_s3(), "L2")$created_at) == num(CREADO), "C3: filling an NA created_at is allowed (the EJD4 rebuild)")

sembrar()
callado(modificar_pasivos_liabilities(CID, function(f) f[f$id != "L1", , drop = FALSE]))
ok(!"L1" %in% en_s3()$id && nrow(en_s3()) == 2L, "C4: a removed row stays removed")

sembrar()
antes <- en_s3()
err <- lineas_err(r <- modificar_pasivos_liabilities(CID, function(f) f))
ok(identical(en_s3(), antes) && !length(err), "C5: a change that changes nothing writes nothing and says nothing")

sembrar()
escrituras <- 0L
trace("save_pasivos_liabilities", quote(escrituras <<- escrituras + 1L), print = FALSE, where = globalenv())
callado(modificar_pasivos_liabilities(CID, function(f) { f$created_at[1] <- NA; f$updated_at[2] <- NA; f }))
untrace("save_pasivos_liabilities", where = globalenv())
ok(escrituras == 0L && all(num(en_s3()$created_at) == num(CREADO)),
   "C6: a change that only dropped dates writes nothing (the guard runs before the identical check)")

# ── D: the stderr line ────────────────────────────────────────────────────────
sembrar()
err <- lineas_err(modificar_pasivos_liabilities(CID, function(f) { f$created_at[2] <- NA; f$updated_at[2] <- NA; f$notas[2] <- "u"; f }))
ok(length(err) == 2L && all(grepl("cliente=acme", err)) && all(grepl("pasivo=L2", err)) &&
     any(grepl("campo=created_at", err)) && any(grepl("campo=updated_at", err)),
   "D1: one line per restored date, with client, liability and field")
ok(!any(grepl("Credito|Banco|100", err)), "D2: no name and no amount in the line")

# ── E: the wizard, editing a liability that is no longer on S3 ────────────────
draft <- list(categoria = "regular", nombre = "Renta", empresa = "NG", parte = "Parte L9",
              moneda_pago = "MXN", recurrence_type = "monthly_day", recurrence_params = list(day = 15L),
              fecha_inicio = as.Date("2026-08-01"), amount_default = 100)
antes_t <- Sys.time() - 1
l <- pasivos_wizard_draft_to_liability(draft, mode = "edit", edit_target_id = "L9", user = "ana",
                                       previo = LIABS0[0, , drop = FALSE])
ok(!is.na(l$created_at[1]) && num(l$created_at[1]) >= num(antes_t),
   "E1: editing with no previous row on S3 gets created_at = now, never NA")
l <- pasivos_wizard_draft_to_liability(draft, mode = "edit", edit_target_id = "L1", user = "ana",
                                       previo = fila(LIABS0, "L1"))
ok(num(l$created_at[1]) == num(CREADO), "E2: editing an existing one keeps its created_at")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
s3_memoria_restaurar()
if (.fail > 0L) quit(status = 1L)
