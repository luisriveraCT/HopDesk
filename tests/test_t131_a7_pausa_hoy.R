# =============================================================================
# tests/test_t131_a7_pausa_hoy.R
# T131 (A7): pausing a liability drops its future provisional provisions
# (pasivos_cambiar_pausa, R/pasivos_list_module.R). "Future" counted from
# Sys.Date(), the server's day: on a UTC server from 18:00 to 23:59 in Mexico
# that is tomorrow, so today's provision survived the pause, provisional, of a
# paused liability. It now counts from the client's day (hoy_cliente(), CM27).
# The server is simulated: Sys.time() reads 05:30 UTC on the 11th (23:30 on
# the 10th in Mexico City) and Sys.Date() the server's UTC day, the 11th.
# On the in-memory S3 of tests/helpers/s3_memoria.R (never a real bucket).
#   1. pausing at that hour drops the provisions of the 10th and the 11th
#   2. it keeps the one of the 9th (past), and the confirmed one of the 10th
#   3. each dropped provision is logged as provision.deleted
# Run from project root:  Rscript tests/test_t131_a7_pausa_hoy.R
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(tibble); library(lubridate); library(uuid)
})
cat("=== test_t131_a7_pausa_hoy ===\n\n")
source("tests/helpers/s3_memoria.R")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/monedas.R")
source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R",
            "R/pasivos_capabilities.R", "R/pasivos_audit.R", "R/forecasting_resolve.R",
            "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_wizard_validate.R",
            "R/pasivos_wizard_module.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/pasivos_list_module.R"))
  suppressMessages(source(f))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
callado <- function(expr) invisible(utils::capture.output(suppressMessages(expr)))

CID <- "acme"
l1 <- pasivos_wizard_draft_to_liability(list(
  categoria = "regular", nombre = "Renta", empresa = "NG", parte = "Parte L1",
  moneda_pago = "MXN", recurrence_type = "monthly_day", recurrence_params = list(day = 15L),
  fecha_inicio = as.Date("2026-08-01"), amount_default = 100), mode = "create", user = "ana")
l1$id <- "L1"; l1$estado <- "active"
LIABS <- l1

# Four provisions of L1, built from one the engine makes: the 9th, the 10th,
# the 11th (provisional) and the 10th already confirmed.
base_p <- pasivos_generate_provisions(l1, window_start = as.Date("2026-11-01"))[1, ]
fila <- function(id, fecha, estado = "provisional") {
  p <- base_p; p$id <- id; p$fecha_efectiva <- as.Date(fecha); p$estado <- estado; p
}
PROVS <- dplyr::bind_rows(fila("P09", "2026-11-09"), fila("P10", "2026-11-10"),
                          fila("P11", "2026-11-11"), fila("C10", "2026-11-10", "confirmed"))

auditorias <- list()
bump_sync_version <- function(name, client_id = NULL) invisible(NULL)
pasivos_log_audit <- function(...) { auditorias[[length(auditorias) + 1L]] <<- list(...); invisible(NULL) }

s3_memoria_reset()
callado(save_pasivos_liabilities(LIABS, client_id = CID))
callado(.s3_write(PROVS, S3_KEYS$pasivos_provisions, client_id = CID))
L <- reactiveVal(LIABS); P <- reactiveVal(PROVS)
sh <- list(pasivos_liabilities_db = L, pasivos_provisions_db = P,
           effective_client_id = function() CID,
           suppress_ledger_prov_refresh = function(...) invisible(NULL))

# The server: UTC, 05:30 on the 11th = 23:30 on the 10th in Mexico City.
NOCHE <- as.POSIXct("2026-11-11 05:30:00", tz = "UTC")
assign("Sys.time", function() NOCHE, envir = globalenv())
assign("Sys.Date", function() as.Date(format(NOCHE, "%Y-%m-%d", tz = "UTC")), envir = globalenv())
ok(identical(Sys.Date(), as.Date("2026-11-11")) && identical(hoy_en(ZONA_OMISION), as.Date("2026-11-10")),
   "0: the simulated server is on the 11th (UTC), the client on the 10th (Mexico)")

callado(testServer(function(input, output, session) NULL, {
  pasivos_cambiar_pausa(sh, "L1", "beto", "paused")
}))
rm("Sys.time", "Sys.Date", envir = globalenv())

quedan <- load_pasivos_provisions(client_id = CID)$id
ok(!"P10" %in% quedan && !"P11" %in% quedan,
   "1: pausing at 23:30 MX on the 10th drops the provisional ones of the 10th and the 11th")
ok(all(c("P09", "C10") %in% quedan),
   "2: it keeps the past one (9th) and the confirmed one of the 10th")
ok(setequal(isolate(P())$id, quedan), "2: and the session holds what S3 holds")
borradas <- vapply(Filter(function(a) identical(a$action_type, "provision.deleted"), auditorias),
                   function(a) a$target_id, character(1))
ok(setequal(borradas, c("P10", "P11")), "3: provision.deleted logged for the 10th and the 11th, and only them")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
