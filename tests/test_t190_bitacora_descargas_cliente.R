# =============================================================================
# tests/test_t190_bitacora_descargas_cliente.R
# T190 (2026-12-17, PENDIENTES 368): Pronósticos' download log was ONE file for
# the whole deployment (hd-admin/forecasting_fetch_log.rds on the shared one):
# every client saw every client's downloads, and a metric's badge said
# "OK" after ANOTHER client's fetch while this client's series (its own since
# T172) was old. Its append read softly and wrote blind: a failed read left it
# with only the last row, and two clicks at once lost rows. Now each client
# has its own log, written as one operation with If-Match (T186's pattern).
# Over the real persistence on s3_memoria (shared deployment, CLIENT_ID =
# hd-admin), the real fcs_fetch_and_store() and the real Pronósticos module
# (testServer), two clients acme and beta:
#   1. acme's download writes acme's log only -- nothing in beta/ nor hd-admin/.
#   2. Without client_id the log is neither read nor written (it stops).
#   3. The module: beta's badge and table do not see acme's click; acme's do.
#   4. Another session writes acme's log in the middle: both rows are kept.
#   5. A read that fails: the log is not rewritten (its rows stay), and a
#      server-log line says so.
# Run from project root:  Rscript --vanilla tests/test_t190_bitacora_descargas_cliente.R
# =============================================================================
cat("=== test_t190_bitacora_descargas_cliente ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
source("tests/helpers/s3_memoria.R")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
for (f in c("R/i18n.R", "R/zona.R", "R/tier_registry.R", "R/permisos.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R", "R/forecasting_schemas.R", "R/forecasting_persistence.R",
            "R/forecasting_sources.R", "R/forecasting_module.R"))
  suppressMessages(source(f))
.i18n_dir <- file.path("www", "i18n")
log_action <- function(...) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(cond, label, detalle = NULL) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L; if (length(detalle)) cat("        ", detalle, "\n") }
}

fcs_fetch_prueba <- function(metric, date_from, date_to) {
  f <- seq(as.Date(date_to) - 2L, as.Date(date_to), by = "day")
  list(status = "ok", rows = tibble::tibble(metric_id = metric$metric_id, fecha = f, value = c(17.1, 17.2, 17.3),
       source_id = "prueba", observation_type = "official", fetched_at = Sys.time(), fetched_by = NA_character_,
       notes = NA_character_))
}
FUENTES <- tibble::tibble(source_id = "prueba", label = "Prueba", adapter_fn = "fcs_fetch_prueba", is_official = TRUE,
                          base_url = NA_character_, rate_limit_per_min = 60L, api_key_env_var = NA_character_,
                          active = TRUE, notes = NA_character_)
METRICAS <- tibble::tibble(metric_id = c("usd_mxn_fix", "tiie_28"), label = c("USD", "TIIE"), category = c("fx", "interest_rate"),
                           unit = c("MXN", "%"), is_legal_metric = FALSE, primary_source_id = "prueba",
                           fallback_source_ids = list(list(), list()), fetch_params = list(list(), list()),
                           default_method_id = "spot", active = TRUE, created_at = as.POSIXct("2026-11-01 10:00:00"),
                           notes = NA_character_)
load_forecasting_methods <- function() tibble::tibble(method_id = "spot", label = "Spot", kind = "deterministic_rule",
                                                      apply_fn = "f", description = "", params_schema = list(list()),
                                                      active = TRUE)
local({   # the module's notifications, silenced
  ns_shiny <- asNamespace("shiny"); unlockBinding("showNotification", ns_shiny)
  assign("showNotification", function(ui, ...) invisible(NULL), envir = ns_shiny)
})

LOG <- S3_KEYS$forecasting_fetch_log
bitacora <- function(cliente) { k <- paste0(cliente, "/", LOG); if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL }
preparar <- function() {
  s3_memoria_reset(); Sys.setenv(CLIENT_ID = "hd-admin"); fcs_flush_caches(); .mem_antes_de_escribir <<- NULL
  assign(paste0("hd-admin/", S3_KEYS$forecasting_sources), FUENTES, envir = .mem)   # the deployment's own
  for (c in c("acme", "beta")) invisible(utils::capture.output(save_forecasting_metrics(METRICAS, client_id = c)))
}
descargar <- function(cliente) invisible(utils::capture.output(suppressMessages(suppressWarnings(
  fcs_fetch_and_store("usd_mxn_fix", triggered_by = "manual_ui", user = "u_finance", client_id = cliente)))))
# The calls go through tryCatch so the same file also runs on the code before
# T190 (where these functions take no client_id) and shows each defect there.
leer <- function(cliente) tryCatch(load_forecasting_fetch_log(cliente), error = function(e) NULL)
agregar <- function(f, cliente) tryCatch(append_forecasting_fetch_log(f, client_id = cliente), error = function(e) NULL)
fila <- function(id) tibble::tibble(fetch_id = id, metric_id = "usd_mxn_fix", source_id = "prueba", attempted_at = Sys.time(),
                                    status = "ok", rows_added = 1L, duration_ms = 1L, error_msg = NA_character_,
                                    triggered_by = "manual_ui")

cat("1. acme's download writes acme's log only\n")
preparar(); descargar("acme")
ok(is.data.frame(bitacora("acme")) && nrow(bitacora("acme")) == 1L && identical(bitacora("acme")$status, "ok"),
   "1.1 acme/forecasting_fetch_log.rds has the download (1 row, ok)")
ok(is.null(bitacora("beta")) && is.null(bitacora("hd-admin")), "1.2 nothing in beta/ nor in hd-admin/ (the old shared log)",
   sprintf("beta=%s hd-admin=%s", NROW(bitacora("beta")), NROW(bitacora("hd-admin"))))
ok(identical(NROW(leer("beta")), 0L) && identical(NROW(leer("acme")), 1L),
   "1.3 load_forecasting_fetch_log(client) reads that client's log")

cat("2. Without client_id: it stops\n")
ok(inherits(tryCatch(load_forecasting_fetch_log(NULL), error = function(e) e), "error") &&
     inherits(tryCatch(append_forecasting_fetch_log(fila("X"), client_id = ""), error = function(e) e), "error"),
   "2.1 load / append without client_id stop")
ok(!("forecasting_fetch_log.rds" %in% .DEPLOYMENT_OWNED_KEYS) &&
     inherits(tryCatch(.s3_key(LOG), error = function(e) e), "error"),
   "2.2 the key is no longer the deployment's: on the shared deployment .s3_key() without client_id stops")

cat("3. The module: each client's badge and table\n")
ver <- function(cliente) {
  shared <- list(
    forecasting_metrics_db             = reactiveVal(METRICAS),
    forecasting_subscriptions_db       = reactiveVal(.schema_forecasting_subscriptions()),
    forecasting_series_observations_db = reactiveVal(.schema_forecasting_series_observations()),
    effective_client_id = function() cliente, home_client_id = function() cliente,
    current_user = function() "u_finance",
    usuario = reactiveVal(list(user = "u_finance", tier = "finance", permisos = permisos_resueltos("finance"))))
  r <- list()
  invisible(utils::capture.output(suppressMessages(suppressWarnings(
    testServer(forecastingServer, args = list(shared = shared), {
      session$flushReact()
      session$setInputs(metric_sel = "usd_mxn_fix", period_sel = "30")
      r$insignia <<- paste(unlist(output$fetch_status_badge), collapse = " ")
      r$tabla <<- tryCatch(nrow(.consultas_tabla()), error = function(e) NA_integer_)
    })))))
  r
}
preparar(); descargar("acme")
b <- ver("beta"); a <- ver("acme")
ok(grepl("Sin historial", b$insignia, fixed = TRUE) && !grepl("OK", b$insignia, fixed = TRUE),
   "3.1 beta's badge says «Sin historial» after acme's click (it said «OK» before T190)", b$insignia)
ok(grepl("OK", a$insignia, fixed = TRUE), "3.2 acme's badge says «OK»", a$insignia)
ok(identical(b$tabla, 0L) && identical(a$tabla, 1L), "3.3 the downloads table: beta sees 0 rows, acme sees its 1",
   sprintf("beta=%s acme=%s", b$tabla, a$tabla))

cat("4. Two appends at once\n")
preparar(); descargar("acme")
k <- paste0("acme/", LOG); hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (!hecho && identical(object, k)) {
  hecho <<- TRUE; s3_memoria_escribir_otro(object, dplyr::bind_rows(get(object, envir = .mem), fila("AJENA")))
}
invisible(utils::capture.output(agregar(fila("MIA"), "acme"), type = "message"))
.mem_antes_de_escribir <- NULL
ids <- bitacora("acme")$fetch_id %||% character()
ok(hecho && all(c("AJENA", "MIA") %in% ids) && length(ids) == 3L,
   "4.1 another session wrote in the middle: its row and ours are both kept (3 rows)", paste(ids, collapse = ", "))

cat("5. A read that fails\n")
preparar(); descargar("acme"); descargar("acme")
.mem_falla <- k
err <- utils::capture.output(agregar(fila("PERDIDA"), "acme"), type = "message")
.mem_falla <- character()
ok(identical(NROW(bitacora("acme")), 2L) && !("PERDIDA" %in% bitacora("acme")$fetch_id),
   "5.1 nothing written: the 2 rows stay (it used to keep only the last one)", sprintf("rows=%d", NROW(bitacora("acme"))))
ok(any(grepl("^\\[PRONOSTICOS_BITACORA_NO_ESCRITA\\] cliente=acme metrica=usd_mxn_fix fuente=prueba hora=\\S+ motivo=falla_s3$", err)),
   "5.2 a server-log line says the row was not written", paste(err, collapse = " | "))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
