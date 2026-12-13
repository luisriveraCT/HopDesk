# =============================================================================
# tests/test_t172_pronosticos_client_id.R
# T172: Pronósticos' «Actualizar» (btn_refresh) and «Actualizar todas»
# (btn_refresh_all) write the series in the folder of the client on screen --
# shared$effective_client_id(), which during a staff jump is the client jumped
# to -- and never in another client's. Before, both called
# fcs_fetch_and_store() without client_id: on the shared deployment
# (CLIENT_ID = "hd-admin") .s3_key() refused, the metric lookup swallowed the
# error, and the button said "0 nuevas" without writing anything; on a
# single-client deployment the series went to CLIENT_ID's folder, also while
# staff was looking at another client.
# The real module (testServer) and the real fcs_fetch_and_store() /
# fcs_fetch_metric(), on the in-memory S3 of tests/helpers/s3_memoria.R. Only
# the source's adapter is a fake (no network).
#   C  shared deployment, a client at home: the series land in its folder;
#   S  shared deployment, staff jumped to another client: both buttons write
#      in the jumped client's folder, never in staff's home;
#   U  single-client deployment, jumped: the jumped client's folder, never
#      CLIENT_ID's;
#   A  what the person sees: "N nuevas" with N > 0, and no error;
#   G  fcs_fetch_and_store() without client_id refuses and writes nothing,
#      also where CLIENT_ID would have given it a folder;
#   T  text: both calls in R/forecasting_module.R pass the client on screen.
# "Never in another folder": every key written outside the client's folder
# must be one of the deployment's own (.DEPLOYMENT_OWNED_KEYS: the fetch log).
# Run from project root:  Rscript tests/test_t172_pronosticos_client_id.R
# =============================================================================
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
ok <- function(cond, label) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}

# ── What the module reaches outside itself ──────────────────────────────────
# The source's adapter: three days of a rate, ending on date_to. Looked up by
# name in globalenv() by .try_fetch().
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
avisos <- character()
local({
  ns_shiny <- asNamespace("shiny")
  unlockBinding("showNotification", ns_shiny)
  assign("showNotification", function(ui, ...) { avisos <<- c(avisos, paste(as.character(ui), collapse = " ")); invisible(NULL) },
         envir = ns_shiny)
})

CLIENTES <- c("acme", "beta", "hd-admin")
OBS <- S3_KEYS$forecasting_series_observations
foto <- function() { k <- ls(.mem, all.names = TRUE); stats::setNames(lapply(k, function(x) get(x, envir = .mem)), k) }
escritas <- function(antes) {
  ahora <- foto()
  names(ahora)[vapply(names(ahora), function(k) !identical(ahora[[k]], antes[[k]]), logical(1))]
}
# keys written outside `cliente`'s folder that are not the deployment's own
ajenas <- function(llaves, cliente)
  llaves[!startsWith(llaves, paste0(cliente, "/")) & !(sub("^[^/]*/", "", llaves) %in% .DEPLOYMENT_OWNED_KEYS)]
serie <- function(cliente) { k <- paste0(cliente, "/", OBS); if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL }

# One session: deployment CLIENT_ID = `despliegue`, the person's home `casa`,
# the client on screen `ver` (a staff jump when casa != ver); presses `botones`.
correr <- function(despliegue, casa, ver, botones) {
  s3_memoria_reset(); Sys.setenv(CLIENT_ID = despliegue); fcs_flush_caches()
  assign(paste0(despliegue, "/", S3_KEYS$forecasting_sources), FUENTES, envir = .mem)   # the deployment's own
  for (c in CLIENTES) invisible(utils::capture.output(save_forecasting_metrics(METRICAS, client_id = c)))
  antes <- foto(); avisos <<- character()
  usr <- list(user = "u_finance", tier = "finance", permisos = permisos_resueltos("finance"))
  shared <- list(
    forecasting_metrics_db             = reactiveVal(METRICAS),
    forecasting_subscriptions_db       = reactiveVal(.schema_forecasting_subscriptions()),
    forecasting_series_observations_db = reactiveVal(.schema_forecasting_series_observations()),
    effective_client_id = function() ver, home_client_id = function() casa,
    current_user = function() usr$user, usuario = reactiveVal(usr))
  r <- tryCatch({
    invisible(utils::capture.output(suppressMessages(suppressWarnings(
      testServer(forecastingServer, args = list(shared = shared), {
        session$flushReact()   # observers created first, or ignoreInit eats the first click
        session$setInputs(metric_sel = "usd_mxn_fix", period_sel = "30")
        if ("uno" %in% botones)   session$setInputs(btn_refresh = 1)
        if ("todas" %in% botones) session$setInputs(btn_refresh_all = 1)
      })))))
    "ok"
  }, error = function(e) conditionMessage(e))
  list(r = r, escritas = escritas(antes), avisos = avisos)
}
nuevas_uno   <- function(n) tr("tablas.pronosticos.aviso.observaciones_metrica", n = as.character(n), metrica = "usd_mxn_fix")
nuevas_todas <- function(n, m) tr("tablas.pronosticos.aviso.observaciones_total", n = as.character(n), m = as.character(m))
prefijo_error <- sub("\\{error\\}.*$", "", tr("tablas.pronosticos.aviso.error", error = "{error}"))
sin_error <- function(av) !any(startsWith(av, prefijo_error)) && !any(av == tr("comun.error_guardar"))

# ── C + A: shared deployment, a client at home ──────────────────────────────
x <- correr("hd-admin", casa = "acme", ver = "acme", botones = "uno")
cat("    avisos:", paste(x$avisos, collapse = " | "), "\n")   # what the person saw (texts of the dictionary)
s <- serie("acme")
ok(identical(x$r, "ok") && is.data.frame(s) && nrow(s) == 3L && all(s$metric_id == "usd_mxn_fix"),
   "C compartido: «Actualizar» escribe las 3 observaciones en acme/")
ok(paste0("acme/", OBS) %in% x$escritas && !length(ajenas(x$escritas, "acme")),
   sprintf("C compartido: nada fuera de acme/ salvo lo del despliegue (%s)", paste(ajenas(x$escritas, "acme"), collapse = ", ")))
ok(nuevas_uno(3L) %in% x$avisos && sin_error(x$avisos),
   "A compartido: la persona ve «3 observación(es) nuevas» y ningún error")

# ── S: shared deployment, staff jumped from its home to beta ────────────────
x <- correr("hd-admin", casa = "hd-admin", ver = "beta", botones = c("uno", "todas"))
s <- serie("beta")
ok(identical(x$r, "ok") && is.data.frame(s) && nrow(s) == 6L && setequal(s$metric_id, c("usd_mxn_fix", "tiie_28")),
   "S salto: «Actualizar» y «Actualizar todas» escriben en beta/ (3 + 3 tras quitar duplicados)")
ok(is.null(serie("hd-admin")) && is.null(serie("acme")) && !length(ajenas(x$escritas, "beta")),
   sprintf("S salto: nada en la casa de staff ni en otro cliente (%s)", paste(ajenas(x$escritas, "beta"), collapse = ", ")))
ok(nuevas_todas(6L, 2L) %in% x$avisos && sin_error(x$avisos), "S salto: «6 nuevas en 2 métricas» y ningún error")

# ── U: single-client deployment (CLIENT_ID = acme), jumped to beta ──────────
for (b in list("uno", "todas")) {
  x <- correr("acme", casa = "acme", ver = "beta", botones = b)
  ok(identical(x$r, "ok") && is.data.frame(serie("beta")) && nrow(serie("beta")) >= 3L && is.null(serie("acme")) &&
       !length(ajenas(x$escritas, "beta")),
     sprintf("U un cliente: «%s» escribe en beta/, nunca en la carpeta de CLIENT_ID", if (b == "uno") "Actualizar" else "Actualizar todas"))
}

# ── G: no client_id, no write ───────────────────────────────────────────────
for (cid in list(NULL, "")) {
  s3_memoria_reset(); Sys.setenv(CLIENT_ID = "acme"); fcs_flush_caches()
  assign(paste0("acme/", S3_KEYS$forecasting_sources), FUENTES, envir = .mem)
  invisible(utils::capture.output(save_forecasting_metrics(METRICAS, client_id = "acme")))
  antes <- foto()
  e <- tryCatch({ suppressWarnings(fcs_fetch_and_store("usd_mxn_fix", client_id = cid)); "sin error" },
                error = function(e) conditionMessage(e))
  ok(grepl("sin client_id", e, fixed = TRUE) && !length(escritas(antes)),
     sprintf("G client_id = %s: se niega y no escribe nada, aunque CLIENT_ID le daría carpeta", if (is.null(cid)) "NULL" else "\"\""))
}

# ── T: the two calls in the module pass the client on screen ────────────────
llamadas <- list(); asignan_cid <- list()
visitar <- function(e) {
  if (!is.call(e)) return(invisible(NULL))
  if (identical(e[[1]], as.name("fcs_fetch_and_store"))) llamadas[[length(llamadas) + 1L]] <<- e
  if (identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("cid"))) asignan_cid[[length(asignan_cid) + 1L]] <<- e[[3]]
  for (i in seq_along(e)[-1]) if (!identical(e[[i]], quote(expr = ))) visitar(e[[i]])
}
for (e in parse("R/forecasting_module.R", keep.source = FALSE, encoding = "UTF-8")) visitar(e)
que_cid <- vapply(llamadas, function(e) paste(deparse(e$client_id %||% quote(NULL)), collapse = ""), "")
ok(length(llamadas) == 2L && setequal(que_cid, c("shared$effective_client_id()", "cid")) &&
     length(asignan_cid) == 1L && identical(asignan_cid[[1]], quote(shared$effective_client_id())),
   sprintf("T las 2 llamadas de forecasting_module.R pasan el cliente que se ve (%s)", paste(que_cid, collapse = " · ")))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
