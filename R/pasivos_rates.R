# =============================================================================
# R/pasivos_rates.R
# Fetch reference rates for the pasivos wizard variable-rate widget.
#   .fetch_tiie28() — BANXICO SIE REST API, series SF43783 (TIIE 28 días)
#   .fetch_sofr()   — FRED REST API, series SOFR
#   .fetch_prime()  — FRED REST API, series DPRIME (US Prime Rate, T63)
# Both return:
#   list(today, yesterday, date_today, date_yesterday)  on success
#   list(today=NA, yesterday=NA, error="...")            on failure
# Requires: httr, jsonlite (both loaded via global.R)
# =============================================================================

.RATE_MAX_LOOKBACK_DAYS <- 14L

# ── TIIE28 ─────────────────────────────────────────────────────────────────────
# token: Sys.getenv("BANXICO_TOKEN") — register at https://www.banxico.org.mx/SieAPIRest
.fetch_tiie28 <- function(token = Sys.getenv("BANXICO_TOKEN")) {
  if (!nzchar(token))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_llave", llave = "BANXICO_TOKEN")))

  fecha_fin    <- format(hoy_en(), "%Y-%m-%d")   # T131 D: the client's day (CM27)
  fecha_inicio <- format(hoy_en() - .RATE_MAX_LOOKBACK_DAYS, "%Y-%m-%d")
  url <- sprintf(
    "https://www.banxico.org.mx/SieAPIRest/service/v1/series/SF43783/datos/%s/%s",
    fecha_inicio, fecha_fin
  )

  resp <- tryCatch(
    httr::GET(url,
              httr::add_headers("Bmx-Token" = token),
              httr::timeout(20)),
    error = function(e) e
  )
  if (inherits(resp, "error"))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = conditionMessage(resp)))
  if (httr::status_code(resp) != 200L)
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.http", fuente = "BANXICO", codigo = httr::status_code(resp))))

  parsed <- tryCatch(
    jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                       simplifyDataFrame = TRUE),
    error = function(e) e
  )
  if (inherits(parsed, "error"))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = conditionMessage(parsed)))

  datos <- tryCatch(parsed$bmx$series$datos[[1]], error = function(e) NULL)
  if (is.null(datos) || !is.data.frame(datos) || !nrow(datos))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_datos", fuente = "BANXICO")))

  dates  <- as.Date(datos$fecha, format = "%d/%m/%Y")
  values <- suppressWarnings(as.numeric(gsub(",", ".", datos$dato)))
  valid  <- !is.na(dates) & !is.na(values)
  dates  <- dates[valid]; values <- values[valid]
  ord    <- order(dates, decreasing = TRUE)
  dates  <- dates[ord];  values <- values[ord]

  if (!length(values))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_validas", serie = "TIIE28")))

  list(
    today          = values[1],
    yesterday      = if (length(values) >= 2L) values[2L] else NA_real_,
    date_today     = dates[1],
    date_yesterday = if (length(dates) >= 2L) dates[2L] else as.Date(NA)
  )
}

# ── FRED (SOFR, PRIME) ─────────────────────────────────────────────────────────
# api_key: Sys.getenv("FRED_API_KEY") — register at https://fred.stlouisfed.org/docs/api/api_key.html
.fetch_sofr  <- function(api_key = Sys.getenv("FRED_API_KEY")) .fetch_fred_tasa("SOFR", api_key)
# T63: the US Prime Rate, FRED series DPRIME (daily), the same way as SOFR.
.fetch_prime <- function(api_key = Sys.getenv("FRED_API_KEY")) .fetch_fred_tasa("DPRIME", api_key)

# The last two observations of a FRED rate series: list(today, yesterday,
# date_today, date_yesterday), or list(today = NA, yesterday = NA, error).
.fetch_fred_tasa <- function(serie, api_key = Sys.getenv("FRED_API_KEY")) {
  if (!nzchar(api_key))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_llave", llave = "FRED_API_KEY")))

  url <- sprintf(paste0(
    "https://api.stlouisfed.org/fred/series/observations",
    "?series_id=%s&api_key=%s&sort_order=desc&limit=5&file_type=json"
  ), serie, api_key)

  resp <- tryCatch(
    httr::GET(url, httr::timeout(10)),
    error = function(e) e
  )
  if (inherits(resp, "error"))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = conditionMessage(resp)))
  if (httr::status_code(resp) != 200L)
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.http", fuente = "FRED", codigo = httr::status_code(resp))))

  parsed <- tryCatch(
    jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"),
                       simplifyDataFrame = TRUE),
    error = function(e) e
  )
  if (inherits(parsed, "error"))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = conditionMessage(parsed)))

  obs <- tryCatch(parsed$observations, error = function(e) NULL)
  if (is.null(obs) || !is.data.frame(obs) || !nrow(obs))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_datos", fuente = "FRED")))

  dates  <- as.Date(obs$date)
  values <- suppressWarnings(as.numeric(obs$value))
  valid  <- !is.na(dates) & !is.na(values)
  dates  <- dates[valid]; values <- values[valid]
  ord    <- order(dates, decreasing = TRUE)
  dates  <- dates[ord];  values <- values[ord]

  if (!length(values))
    return(list(today = NA_real_, yesterday = NA_real_,
                error = tr("tablas.pasivos.pasos.ref.err.sin_validas", serie = serie)))

  list(
    today          = values[1],
    yesterday      = if (length(values) >= 2L) values[2L] else NA_real_,
    date_today     = dates[1],
    date_yesterday = if (length(dates) >= 2L) dates[2L] else as.Date(NA)
  )
}

# T144 (prod OOM, 2026-12-02): the variable rates a session sets on sign-in,
# from the market cache the background child fills (mercado_cache()$tasas,
# R/mercado_datos.R: fecha, metric_id, valor -- the same series and scale as
# .fetch_tiie28()/.fetch_sofr(): Banxico SF43783 and FRED SOFR, percent a
# year). Signing in used to ask Banxico and FRED itself, in the app's only R
# process (up to 20 s each): a slow source froze every user of the process,
# they reloaded, and the reloads grew the memory until the container died.
# Pure: per metric, the newest observation the way .fetch_*() gives it,
# list(today = its value, date_today = its day), and list(today = NA,
# date_today = NA) when the cache has none. T192: with its day, so it is
# saved under it (tasa_fecha_estimacion()), not under the day it was read.
tasas_variables_desde_cache <- function(tasas, metricas = c("sofr", "tiie28", "prime")) {
  out <- stats::setNames(lapply(metricas, function(m) list(today = NA_real_, date_today = as.Date(NA))), metricas)
  if (!is.data.frame(tasas) || !nrow(tasas) || !all(c("fecha", "metric_id", "valor") %in% names(tasas))) return(out)
  for (m in metricas) {
    x <- tasas[tasas$metric_id %in% m & !is.na(tasas$fecha) & is.finite(suppressWarnings(as.numeric(tasas$valor))), , drop = FALSE]
    if (nrow(x)) {
      i <- which.max(as.Date(x$fecha))
      out[[m]] <- list(today = as.numeric(x$valor[i]), date_today = as.Date(x$fecha[i]))
    }
  }
  out
}

# T192 (PENDIENTES 315): the day a variable rate is saved under in the
# estimates -- the day of the observation (date_today, from the cache or from
# the source), not the day it was read. Saved under the client's today, an
# old observation passed for today's: a sign-in with yesterday's cache
# overwrote the row a Refrescar had just saved with today's figure (and the
# projections took the old one), and a past payment took the index of the
# day before its date. No day, an invalid one or one after the client's
# today (it should not happen): the client's today, as before.
tasa_fecha_estimacion <- function(fecha_dato, hoy) {
  hoy <- as.Date(hoy)
  f <- tryCatch(suppressWarnings(as.Date(fecha_dato)), error = function(e) as.Date(NA))
  if (length(f) != 1L || is.na(f) || f > hoy) hoy else f
}
