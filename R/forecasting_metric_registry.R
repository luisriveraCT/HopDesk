# =============================================================================
# R/forecasting_metric_registry.R
# Seed data for metrics and sources catalogs.
# Called on first app start if the stores are empty.
# =============================================================================

.seed_forecasting_sources <- function() {
  tibble::tibble(
    source_id          = c("banxico", "yahoo", "fred", "inegi", "manual", "ecb", "nyfed"),
    label              = c("Banxico SIE", "Yahoo Finance", "FRED (St. Louis Fed)",
                           "INEGI", "Entrada manual", "BCE (Banco Central Europeo)",
                           "Fed de Nueva York"),
    adapter_fn         = c("fcs_fetch_banxico", "fcs_fetch_yahoo", "fcs_fetch_fred",
                           "fcs_fetch_inegi",   "fcs_fetch_manual", "fcs_fetch_ecb",
                           "fcs_fetch_nyfed"),
    is_official        = c(TRUE,  FALSE, TRUE,  TRUE,  FALSE, TRUE, TRUE),
    base_url           = c("https://www.banxico.org.mx/SieAPIRest/service/v1/",
                           "https://finance.yahoo.com",
                           "https://api.stlouisfed.org/fred/",
                           "https://www.inegi.org.mx/",
                           NA_character_,
                           "https://data-api.ecb.europa.eu",
                           "https://markets.newyorkfed.org"),
    rate_limit_per_min = c(30L, 60L, 120L, 10L, 0L, 60L, 60L),
    api_key_env_var    = c("BANXICO_TOKEN", NA_character_, "FRED_API_KEY",
                           NA_character_, NA_character_, NA_character_, NA_character_),
    # yahoo (T116 F3): retired, never called again -- an unofficial source
    # without a licence. The row stays: old observations still name it.
    active             = c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE),
    notes              = c(NA_character_, FCS_YAHOO_RETIRADA, NA_character_,
                           "INEGI adapter not implemented in 6.1",
                           NA_character_, NA_character_, NA_character_)
  )
}

.seed_forecasting_methods <- function() {
  tibble::tibble(
    method_id     = c("spot", "yesterday_spot", "manual_curve"),
    label         = c("Spot (más reciente)", "Spot del día anterior", "Curva manual"),
    kind          = c("deterministic_rule", "deterministic_rule", "deterministic_rule"),
    apply_fn      = c("fcs_method_spot", "fcs_method_yesterday_spot", "fcs_method_manual_curve"),
    description   = c(
      "Valor observado más reciente en o antes de la fecha objetivo.",
      "Valor observado el día hábil anterior a la fecha objetivo.",
      "Valores futuros definidos por el usuario; pasado usa spot."
    ),
    params_schema = list(list(), list(n_days_back = 1L), list(subscription_id = NA_character_)),
    active        = c(TRUE, TRUE, TRUE)
  )
}

# One row per metric. Its 8th element names its series in the market catalog
# (R/catalogo_mercado.R; `divide` = the ECB series it is divided by, a cross):
# .seed_forecasting_metrics() turns it into fetch_params, the keys of EVERY
# source the metric may use (primary and fallbacks): each adapter reads its
# own (banxico/fred: serie; ecb: flujo, llave, divide; nyfed: tipo, tasa).
# T116 F3: the six that Yahoo gave now come from Banxico SIE (pesos per unit,
# the same series as fx_divisas()) or the ECB (dollars per euro / pound);
# fed_funds, estr and cetes28 are new. Confirmed by the Coordinador's
# read-only script, 2026-11-27.
.FCS_METRICAS_SEMILLA <- list(
  #        id           label          category         unit                     legal  primary    fallbacks  series (R/catalogo_mercado.R)        method
  list("usd_mxn",   "USD/MXN FIX", "fx",            "currency_per_currency", TRUE,  "banxico", list(),    "usd_mxn",                        "yesterday_spot"),
  list("tiie28",    "TIIE 28d",    "interest_rate", "percent_annual",        TRUE,  "banxico", list(),    "tiie28",                         "yesterday_spot"),
  list("tiie91",    "TIIE 91d",    "interest_rate", "percent_annual",        TRUE,  "banxico", list(),    "tiie91",                         "yesterday_spot"),
  list("tiie182",   "TIIE 182d",   "interest_rate", "percent_annual",        TRUE,  "banxico", list(),    "tiie182",                        "yesterday_spot"),
  list("inpc",      "INPC",        "inflation",     "index",                 TRUE,  "banxico", list(),    "inpc",                           "spot"),
  list("udis",      "UDIS",        "inflation",     "currency_per_currency", TRUE,  "banxico", list(),    "udis",                           "spot"),
  list("sofr",      "SOFR",        "interest_rate", "percent_annual",        FALSE, "nyfed",   list("fred"), "sofr",                           "yesterday_spot"),
  list("prime",     "PRIME",       "interest_rate", "percent_annual",        FALSE, "fred",    list(),    "prime",                          "yesterday_spot"),
  list("eur_usd",   "EUR/USD",     "fx",            "currency_per_currency", FALSE, "ecb",     list(),    "bce_usd",                        "yesterday_spot"),
  list("eur_mxn",   "EUR/MXN",     "fx",            "currency_per_currency", FALSE, "banxico", list(),    "eur_mxn",                        "yesterday_spot"),
  list("gbp_usd",   "GBP/USD",     "fx",            "currency_per_currency", FALSE, "ecb",     list(),    c("bce_usd", divide = "bce_gbp"), "yesterday_spot"),
  list("gbp_mxn",   "GBP/MXN",     "fx",            "currency_per_currency", FALSE, "banxico", list(),    "gbp_mxn",                        "yesterday_spot"),
  list("jpy_mxn",   "JPY/MXN",     "fx",            "currency_per_currency", FALSE, "banxico", list(),    "jpy_mxn",                        "yesterday_spot"),
  list("cad_mxn",   "CAD/MXN",     "fx",            "currency_per_currency", FALSE, "banxico", list(),    "cad_mxn",                        "yesterday_spot"),
  list("fed_funds", "EFFR",        "interest_rate", "percent_annual",        FALSE, "nyfed",   list("fred"), "fed_funds",                      "yesterday_spot"),
  list("estr",      "€STR",        "interest_rate", "percent_annual",        FALSE, "ecb",     list(),    "estr",                           "yesterday_spot"),
  list("cetes28",   "CETES 28d",   "interest_rate", "percent_annual",        FALSE, "banxico", list(),    "cetes28",                        "spot")
)

.seed_forecasting_metrics <- function() {
  now <- Sys.time()
  col <- function(k) lapply(.FCS_METRICAS_SEMILLA, `[[`, k)
  n <- length(.FCS_METRICAS_SEMILLA)
  tibble::tibble(
    metric_id           = unlist(col(1)),
    label               = unlist(col(2)),
    category            = unlist(col(3)),
    unit                = unlist(col(4)),
    is_legal_metric     = unlist(col(5)),
    primary_source_id   = unlist(col(6)),
    fallback_source_ids = col(7),
    fetch_params        = lapply(col(8), mercado_fetch_params),
    default_method_id   = unlist(col(9)),
    active              = rep(TRUE, n),
    created_at          = rep(now, n),
    notes               = rep(NA_character_, n)
  )
}

# Seed global-default subscriptions (one per metric, method = metric's default).
.seed_forecasting_global_subscriptions <- function(metrics) {
  now <- Sys.time()
  tibble::tibble(
    subscription_id = vapply(seq_len(nrow(metrics)), function(i) uuid::UUIDgenerate(),
                             character(1)),
    consumer_type   = rep("global_default", nrow(metrics)),
    consumer_id     = rep(NA_character_,    nrow(metrics)),
    metric_id       = metrics$metric_id,
    method_id       = metrics$default_method_id,
    method_params   = rep(list(list()), nrow(metrics)),
    active          = rep(TRUE, nrow(metrics)),
    created_by      = rep("system", nrow(metrics)),
    created_at      = rep(now, nrow(metrics)),
    updated_at      = rep(now, nrow(metrics)),
    notes           = rep(NA_character_, nrow(metrics))
  )
}

# T63: adds the seed's metrics this client's catalog lacks (by metric_id), and a
# global-default subscription for each one that has none. Never changes or
# removes a metric or a subscription that is there. Strict: a failed read
# stop()s before anything is written. Returns the metric_ids it added.
FCS_MOTIVO_NUEVAS <- "se agregaron métricas nuevas de la siembra"
FCS_MOTIVO_YAHOO  <- "métricas de Yahoo pasan a Banxico o al BCE"

# The seed's metrics a non-empty catalog lacks (by metric_id); 0 rows if none
# or if the catalog is empty (an empty one is seeded whole, never here).
.fcs_faltan_de_semilla <- function(m, semilla) {
  if (!nrow(m)) return(semilla[0, , drop = FALSE])
  semilla[!semilla$metric_id %in% m$metric_id, , drop = FALSE]
}

# Global-default subscriptions for the `nuevas` metrics that have none;
# `subs` as it was when nothing is missing (or the table is empty).
# `de_nuevas`: their rows, generated BEFORE (.seed_forecasting_global_
# subscriptions(nuevas): random ids, the time), so a retried cambio() gives
# the same table (AWS1); only the missing ones are kept.
.fcs_subs_para_nuevas <- function(subs, de_nuevas) {
  tiene <- subs$metric_id[subs$consumer_type %in% "global_default"]
  falta <- de_nuevas[!de_nuevas$metric_id %in% tiene, , drop = FALSE]
  if (!nrow(subs) || !nrow(falta)) return(subs)
  dplyr::bind_rows(subs, falta)
}

forecasting_completar_catalogo <- function(client_id) {
  semilla <- .seed_forecasting_metrics()
  nuevas <- NULL
  # T72-C: a system write, logged as such; the metric_ids added go in the
  # entry's difference. An unchanged catalog is not written, nor logged.
  ev <- if (exists("evento_sistema", mode = "function"))
    evento_sistema("forecasting", "sembrar_catalogo", paste("Catálogo de pronósticos:", FCS_MOTIVO_NUEVAS))
  modificar_forecasting_metrics(client_id, evento = ev, function(m) {
    nuevas <<- NULL   # reset on every call (a retried cambio(), AWS1)
    falta <- .fcs_faltan_de_semilla(m, semilla)
    if (!nrow(falta)) return(m)
    nuevas <<- falta
    dplyr::bind_rows(m, falta)
  })
  if (is.null(nuevas)) return(character())
  de_nuevas <- .seed_forecasting_global_subscriptions(nuevas)
  modificar_forecasting_subscriptions(client_id, evento = ev, function(subs) .fcs_subs_para_nuevas(subs, de_nuevas))
  nuevas$metric_id
}

# ── T116 F3: Yahoo retired ───────────────────────────────────────────────────
# Yahoo Finance was an unofficial source without a licence; nothing shown to a
# client may come from it. Three layers:
#   1. forecasting_completar_fuentes(): the deployment's sources table gets the
#      new sources (ecb, nyfed) and yahoo becomes inactive -- .try_fetch()
#      never calls an inactive source, even for a metric that still names it.
#      The row stays: old observations name it.
#   2. forecasting_migrar_yahoo(client_id): each metric still exactly as the
#      old seed left it (yahoo + its ticker) moves to its new source. One the
#      user edited is not touched: it stays without an active source, and
#      Forecasting says so (forecasting_metricas_sin_fuente()).
#   3. R/forecasting_source_yahoo.R is gone.
FCS_YAHOO_RETIRADA <- "Retirada (T116 F3): fuente no oficial y sin licencia; ya no se consulta"
.FCS_YAHOO_SEMILLA <- c(eur_usd = "EURUSD=X", eur_mxn = "EURMXN=X", gbp_usd = "GBPUSD=X",
                        gbp_mxn = "GBPMXN=X", jpy_mxn = "JPYMXN=X", cad_mxn = "CADMXN=X")

# The deployment's sources table: adds the seed's missing sources and retires
# yahoo. Strict read (a failed one stop()s, nothing written); an unchanged
# table is neither written nor logged. Returns the source_ids it changed.
FCS_FUENTES_COMPLETADAS <- "Catálogo de fuentes: BCE y Fed de NY agregadas, Yahoo retirada"

# A non-empty sources table with the seed's missing sources and yahoo
# retired: list(f, cambiadas); `f` as it was when nothing changes (or empty).
.fcs_completar_fuentes_tabla <- function(f, semilla) {
  if (!nrow(f)) return(list(f = f, cambiadas = character()))   # an empty table is seeded whole elsewhere
  falta <- semilla[!semilla$source_id %in% f$source_id, , drop = FALSE]
  y <- which(f$source_id %in% "yahoo" & !(f$active %in% FALSE))
  if (!nrow(falta) && !length(y)) return(list(f = f, cambiadas = character()))
  if (length(y)) { f$active[y] <- FALSE; f$notes[y] <- FCS_YAHOO_RETIRADA }
  list(f = dplyr::bind_rows(f, falta), cambiadas = c(falta$source_id, if (length(y)) "yahoo"))
}

forecasting_completar_fuentes <- function() {
  semilla <- .seed_forecasting_sources()
  cambiadas <- character()
  ev <- if (exists("evento_sistema", mode = "function"))
    evento_sistema("forecasting", "sembrar_catalogo", FCS_FUENTES_COMPLETADAS)
  modificar_forecasting_sources(evento = ev, function(f) {
    r <- .fcs_completar_fuentes_tabla(f, semilla)
    cambiadas <<- r$cambiadas
    r$f
  })
  cambiadas
}

# TRUE for each metric row still exactly as the old seed left it on Yahoo:
# primary yahoo and fetch_params exactly list(ticker = <the seed's ticker>) --
# any other field or value means somebody edited it.
.fcs_es_yahoo_de_semilla <- function(m) {
  vapply(seq_len(nrow(m)), function(i) {
    id <- m$metric_id[i]
    if (!identical(m$primary_source_id[i], "yahoo") || !id %in% names(.FCS_YAHOO_SEMILLA)) return(FALSE)
    fp <- m$fetch_params[[i]]
    if (is.list(fp) && length(fp) && is.list(fp[[1]])) fp <- fp[[1]]
    is.list(fp) && identical(names(fp), "ticker") && identical(as.character(fp$ticker), .FCS_YAHOO_SEMILLA[[id]])
  }, logical(1))
}

# The client's catalog: each metric still as the old seed left it on Yahoo
# takes the new seed's source, fallbacks and fetch_params. Strict read; an
# unchanged catalog is neither written nor logged. Idempotent. Returns the
# metric_ids it moved.
# The catalog with each metric still as the old seed left it on Yahoo moved
# to the new seed's source: list(m, movidas); `m` as it was when none is.
.fcs_migrar_yahoo_tabla <- function(m, semilla) {
  if (!nrow(m)) return(list(m = m, movidas = character()))
  i <- which(.fcs_es_yahoo_de_semilla(m))
  if (!length(i)) return(list(m = m, movidas = character()))
  for (k in i) {
    s <- semilla[semilla$metric_id == m$metric_id[k], , drop = FALSE]
    m$primary_source_id[k]   <- s$primary_source_id
    m$fallback_source_ids[k] <- s$fallback_source_ids
    m$fetch_params[k]        <- s$fetch_params
    m$notes[k]               <- "T116 F3: antes Yahoo"
  }
  list(m = m, movidas = m$metric_id[i])
}

forecasting_migrar_yahoo <- function(client_id) {
  semilla <- .seed_forecasting_metrics()
  movidas <- character()
  ev <- if (exists("evento_sistema", mode = "function"))
    evento_sistema("forecasting", "sembrar_catalogo", paste("Catálogo de pronósticos:", FCS_MOTIVO_YAHOO))
  modificar_forecasting_metrics(client_id, evento = ev, function(m) {
    r <- .fcs_migrar_yahoo_tabla(m, semilla)
    movidas <<- r$movidas
    r$m
  })
  movidas
}

# ── SOFR from the New York Fed first ─────────────────────────────────────────
# FRED's SOFR carries the New York Fed's copyright ("Copyrighted: Citation
# required"); the seed now names the New York Fed first and FRED as fallback.
# The seed never changes a metric already in a catalog (T63), so each
# existing catalog is moved once by scripts/forecasting_sofr_nyfed.R. Only a
# sofr row still exactly as an older seed left it moves; one the user edited
# stays. The two older seeds:
#   - T116 F3 (26cd83d9): primary fred, fallbacks exactly nyfed. fetch_params
#     is kept: it already holds both sources' keys.
#   - the first seed: primary fred, no fallback, fetch_params exactly
#     list(serie = "SOFR"). It takes the seed's fetch_params too (the New
#     York Fed's keys were missing).
# list(m, estado); `m` as it was unless estado is "movida". estado:
# "movida", "ya_nyfed", "editada" or "sin_sofr".
FCS_SOFR_NYFED_NOTA <- "SOFR: Fed de NY primero, FRED de respaldo"
.fcs_sofr_nyfed_tabla <- function(m, semilla) {
  i <- which(m$metric_id %in% "sofr")
  if (length(i) != 1L) return(list(m = m, estado = "sin_sofr"))
  fb <- as.character(unlist(m$fallback_source_ids[[i]], use.names = FALSE))
  fp <- m$fetch_params[[i]]
  if (is.list(fp) && length(fp) && is.list(fp[[1]])) fp <- fp[[1]]
  s <- semilla[semilla$metric_id == "sofr", , drop = FALSE]
  if (identical(m$primary_source_id[i], s$primary_source_id) &&
      identical(fb, as.character(unlist(s$fallback_source_ids[[1]], use.names = FALSE))))
    return(list(m = m, estado = "ya_nyfed"))
  de_f3      <- identical(m$primary_source_id[i], "fred") && identical(fb, "nyfed")
  de_primera <- identical(m$primary_source_id[i], "fred") && !length(fb) &&
                is.list(fp) && identical(names(fp), "serie") && identical(as.character(fp$serie), "SOFR")
  if (!de_f3 && !de_primera) return(list(m = m, estado = "editada"))
  m$primary_source_id[i]   <- s$primary_source_id
  m$fallback_source_ids[i] <- s$fallback_source_ids
  if (de_primera) m$fetch_params[i] <- s$fetch_params
  list(m = m, estado = "movida")
}

# The client's active metrics whose primary source and every fallback are
# inactive or unknown (a metric the user edited on Yahoo, after its
# retirement): Forecasting says so, never silently. data.frame(metric_id,
# label, primary_source_id).
forecasting_metricas_sin_fuente <- function(metrics, sources) {
  vacio <- data.frame(metric_id = character(), label = character(), primary_source_id = character(),
                      stringsAsFactors = FALSE)
  if (!is.data.frame(metrics) || !nrow(metrics)) return(vacio)
  activas <- if (is.data.frame(sources)) sources$source_id[sources$active %in% TRUE] else character()
  sin <- vapply(seq_len(nrow(metrics)), function(i) {
    if (!isTRUE(metrics$active[i])) return(FALSE)
    fb <- metrics$fallback_source_ids[[i]]
    if (is.list(fb) && length(fb) && is.list(fb[[1]])) fb <- fb[[1]]
    !any(c(metrics$primary_source_id[i], unlist(fb)) %in% activas)
  }, logical(1))
  out <- metrics[sin, c("metric_id", "label", "primary_source_id"), drop = FALSE]
  as.data.frame(out, stringsAsFactors = FALSE)
}

# Called during app startup if stores are empty; idempotent.
# client_id (2026-09-25): metrics and subscriptions are TENANT-scoped -- each
# client has its own forecasting_metrics.rds / forecasting_subscriptions.rds.
# They used to be called with no client_id at all, which on the shared
# deployment resolved to hd-admin's own folder: every client's first run
# read, and seeded, the control plane's catalog instead of its own. sources /
# methods / indicators below stay deployment-level on purpose -- they are
# static definitions shared by every tenant, not per-client data.
#
# PERF7: once per process and client. It ran on every sign-in and read S3 ~7
# times in series (~1-1.4 s) to find, almost always, nothing to write: only
# the seed writes metrics, sources and methods, so they change only with a
# deploy (a new process) or a new client. .fcs_sembrado keeps, per client,
# the sync versions of its metrics and subscriptions after a run that ended
# with no error; while they are the same (sync_version(), merged with S3's by
# the sync_bus poller -- no S3 call here), a new session does nothing. A run
# with any error leaves no mark: the next session tries again, as before.
# The deployment's sources and methods carry their own mark (".despliegue").
# Fewer reads in the run itself, each write still re-reading right before it
# (rule 15): the sources table is seeded and completed in one strict
# read-modify-write, and the client's metrics completed and moved off Yahoo
# in another -- one system event per real write, its reasons joined (T72-C).
.fcs_sembrado <- new.env(parent = emptyenv())

# T163: the client's own versions (R/sync_bus.R's sync_version(); 0 when the
# bus is not loaded, as for a table it knows nothing of).
.fcs_versiones_catalogo <- function(client_id = NULL) {
  ver <- function(t) if (exists("sync_version", mode = "function"))
    tryCatch(sync_version(t, client_id = client_id), error = function(e) 0L) else 0L
  c(m = as.integer(ver("forecasting_metrics_db")), s = as.integer(ver("forecasting_subscriptions_db")))
}

# Forgets every mark (tests; a process never needs it).
.fcs_sembrado_olvidar <- function() {
  rm(list = ls(.fcs_sembrado, all.names = TRUE), envir = .fcs_sembrado)
  invisible(NULL)
}

# The system event of one write that may have several reasons: "<prefijo>
# <reason>; <reason>". Called lazily (as modificar_*()'s `evento` argument,
# forced only after `cambio` ran and filled `motivos`).
.fcs_evento_motivos <- function(prefijo, motivos) {
  if (!exists("evento_sistema", mode = "function") || !length(motivos)) return(NULL)
  evento_sistema("forecasting", "sembrar_catalogo", paste(prefijo, paste(motivos, collapse = "; ")))
}

forecasting_seed_if_empty <- function(client_id = NULL) {
  llave <- if (is.null(client_id) || !nzchar(client_id)) ".default" else client_id
  if (identical(.fcs_sembrado[[llave]], .fcs_versiones_catalogo(client_id))) return(invisible(NULL))
  # T72-C: each write is a system event (it used to be one hand-written
  # "seed_catalog" entry after them all); nothing written, nothing logged.
  ev <- function(que) if (exists("evento_sistema", mode = "function"))
    evento_sistema("forecasting", "sembrar_catalogo", paste("Catálogo de pronósticos:", que))
  limpio <- TRUE
  fallo <- function(texto) function(e) { message(texto); limpio <<- FALSE; character() }

  # T171 H1: the catalog is seeded only on a table S3 really has empty (or
  # does not have). load_forecasting_metrics() turns a failed read into an
  # empty table, and this used to write the seed over the client's catalog --
  # at the first sign-in after every restart, when connections are cold; the
  # net let it through (the seed has about as many rows). An empty read now
  # goes to modificar_forecasting_metrics(): a strict re-read, the seed only
  # on 0 rows, a table with rows left alone. A failed read writes nothing, is
  # logged, skips this client's seeding below and leaves .fcs_sembrado
  # unmarked, so the next session tries again.
  metrics_db <- load_forecasting_metrics(client_id = client_id)
  if (!nrow(metrics_db)) {
    semilla_m <- .seed_forecasting_metrics()
    metrics_db <- tryCatch(
      modificar_forecasting_metrics(revisar = TRUE, client_id, evento = ev("métricas iniciales"), function(m) {
        if (nrow(m)) return(m)
        message("[forecasting] seeding metrics catalog")
        semilla_m
      }),
      error = function(e) {
        message("[forecasting] T171: no se pudo leer el catálogo de métricas de ", client_id %||% "?",
                "; no se siembra: ", conditionMessage(e))
        limpio <<- FALSE
        NULL
      })
  }

  despliegue <- !identical(.fcs_sembrado[[".despliegue"]], TRUE)
  if (despliegue) {
    # The deployment's sources: seeded whole when empty, else the seed's new
    # sources added and yahoo retired (T116 F3) -- one strict read, at most
    # one write (it read with load_forecasting_sources() and then again).
    # cambio() only leaves a flag, reset on every call (AWS1 retries it on a
    # 412: it must give the same answer each time); the event is built from
    # the flag in `evento`'s promise, forced only after cambio() ran.
    semilla_f <- .seed_forecasting_sources()
    que_f <- NULL
    evento_f <- function() switch(que_f %||% "",
      iniciales   = ev("fuentes iniciales"),
      completadas = if (exists("evento_sistema", mode = "function"))
                      evento_sistema("forecasting", "sembrar_catalogo", FCS_FUENTES_COMPLETADAS),
      NULL)
    tryCatch(modificar_forecasting_sources(revisar = TRUE, evento = evento_f(), function(f) {
      que_f <<- NULL
      if (!nrow(f)) {
        message("[forecasting] seeding sources catalog")
        que_f <<- "iniciales"
        return(semilla_f)
      }
      r <- .fcs_completar_fuentes_tabla(f, semilla_f)
      if (length(r$cambiadas)) que_f <<- "completadas"
      r$f
    }), error = fallo("[forecasting] no se pudo completar el catálogo de fuentes"))

    # T171 H1: the methods as the metrics -- an empty read is checked with a
    # strict re-read before seeding; a failed one writes nothing.
    methods_db <- load_forecasting_methods()
    if (!nrow(methods_db)) {
      semilla_met <- .seed_forecasting_methods()
      tryCatch(modificar_forecasting_methods(revisar = TRUE, evento = ev("métodos iniciales"), function(m) {
        if (nrow(m)) return(m)
        message("[forecasting] seeding methods catalog")
        semilla_met
      }), error = fallo("[forecasting] T171: no se pudo leer el catálogo de métodos; no se siembra"))
    }
  }

  # T171 H1: this client's catalog could not be read -- nothing else is
  # seeded for it now (.fcs_sembrado stays unmarked: the next session retries).
  if (is.null(metrics_db)) return(invisible(NULL))

  # Seeded only on a table read as really empty (T26): a failed read stop()s
  # here -- it used to look empty and the defaults were written over the
  # client's subscriptions. The rows are generated outside cambio() (random
  # ids, the time): a retried cambio() gives the same table (AWS1).
  subs_iniciales <- .seed_forecasting_global_subscriptions(metrics_db)
  modificar_forecasting_subscriptions(revisar = TRUE, client_id, evento = ev("suscripciones iniciales"), function(subs_db) {
    if (nrow(subs_db)) return(subs_db)
    message("[forecasting] seeding global-default subscriptions")
    subs_iniciales
  })

  # T63: a metric the seed has and this client's catalog lacks (PRIME, for a
  # client seeded before it existed) is added, with its global-default
  # subscription; T116 F3: a metric still as the old seed left it on Yahoo
  # moves to its new source. Only added or moved: a metric the user edited is
  # never changed or removed. One strict re-read right before the one write;
  # a failed read writes nothing. Idempotent.
  semilla <- .seed_forecasting_metrics()
  nuevas <- semilla[0, , drop = FALSE]; motivos <- character()
  tryCatch({
    modificar_forecasting_metrics(revisar = TRUE, client_id, evento = .fcs_evento_motivos("Catálogo de pronósticos:", motivos), function(m) {
      # Reset on every call: AWS1 retries cambio() on a 412, nothing may pile up.
      nuevas <<- semilla[0, , drop = FALSE]; motivos <<- character()
      falta <- .fcs_faltan_de_semilla(m, semilla)
      if (nrow(falta)) {
        nuevas <<- falta; motivos <<- c(motivos, FCS_MOTIVO_NUEVAS)
        m <- dplyr::bind_rows(m, falta)
      }
      r <- .fcs_migrar_yahoo_tabla(m, semilla)
      if (length(r$movidas)) motivos <<- c(motivos, FCS_MOTIVO_YAHOO)
      r$m
    })
    if (nrow(nuevas)) {
      de_nuevas <- .seed_forecasting_global_subscriptions(nuevas)
      modificar_forecasting_subscriptions(revisar = TRUE, client_id, evento = ev(FCS_MOTIVO_NUEVAS),
                                          function(subs) .fcs_subs_para_nuevas(subs, de_nuevas))
    }
  }, error = fallo("[forecasting] no se pudo completar el catálogo"))

  if (limpio) {
    if (despliegue) .fcs_sembrado[[".despliegue"]] <- TRUE
    .fcs_sembrado[[llave]] <- .fcs_versiones_catalogo(client_id)
  }
  invisible(NULL)
}
