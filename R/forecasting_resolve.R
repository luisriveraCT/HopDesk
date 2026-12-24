# =============================================================================
# R/forecasting_resolve.R
# Public API of the Forecasting estimates. The ONLY way other modules read or
# write estimate values (Pasivos' engine and wizard, Flujo's export, app.R's
# SOFR/TIIE28 refresh).
#
# One definition (pron-duplicadas, 2026-11-10). These five functions used to
# be defined twice, here and in forecasting_service.R, with different
# behavior; shinyapps.io loads R/ alphabetically, so prod ran
# forecasting_service.R's while source("app.R") (T15, dev) ran this file's.
# This file now holds forecasting_service.R's bodies, unchanged, so prod
# behaves as before and every way of starting the app runs the same code.
# The subscription-aware resolver that was here (.resolve_method & co.) had
# no caller prod reached; it is in git history (see the commit message).
# Guarded by tests/test_pronosticos_una_version.R.
#
# Behavior contract:
#   forecasting_get_estimate() always returns numeric scalar or NA. Never throws.
#   Frozen values override everything.
#   Never blocks on I/O for more than one S3 read of the client's estimates,
#   plus, for a metric with a market series, at most one read of the series
#   per memo window (PRIME paso 1).
#   Order: frozen client row -> market series -> the client's rows.
# =============================================================================

# PRIME paso 1 (2026-12-24): the metrics whose value comes from the shared
# market series (R/mercado_series.R, hd-admin/mercado/series/<id>.rds) and
# not from the client's own rows. Luis: "the past comes from the published
# figure". metric -> catalog id. SOFR and TIIE28 keep reading the client's
# rows until decided otherwise.
FORECASTING_METRICAS_SERIE <- c(prime = "prime")
FORECASTING_SERIE_REINTENTO_SEG <- 60   # a failed read is not retried before this
.FORECASTING_SERIE <- new.env(parent = emptyenv())

# The series of `metric` (data.frame fecha, valor sorted by fecha), or NULL
# when the metric has none, or it cannot be read, or it is empty -- then the
# caller uses the client's rows, as before. Never throws. ~1,140 asks per
# computation (PERF21a): a fresh copy in mercado_serie()'s memo is taken
# straight from it; a failed read waits FORECASTING_SERIE_REINTENTO_SEG
# before the next try. One log line when it falls back and one when it is
# back, never one per ask.
.forecasting_serie <- function(metric) {
  id <- FORECASTING_METRICAS_SERIE[metric]
  if (!length(id) || is.na(id) || !exists("mercado_serie", mode = "function")) return(NULL)
  id <- unname(id)
  ahora <- as.numeric(Sys.time())
  memo <- if (exists(".MERCADO_SERIES", inherits = TRUE)) get(".MERCADO_SERIES", inherits = TRUE)[[id]]
  if (!is.null(memo)) {
    d <- ahora - as.numeric(memo$cuando)
    if (!is.na(d) && d >= 0 && d < get0("MERCADO_SERIES_MEMO_SEG", ifnotfound = 0)) {
      s <- memo$tabla
      return(if (nrow(s)) { .forecasting_serie_estado(metric, "ok"); s } else { .forecasting_serie_estado(metric, "vacia"); NULL })
    }
  }
  falla <- .FORECASTING_SERIE[[paste0("falla_", id)]]
  if (!is.null(falla) && ahora - falla >= 0 && ahora - falla < FORECASTING_SERIE_REINTENTO_SEG) return(NULL)
  s <- tryCatch(mercado_serie(id), error = function(e) NULL)
  if (is.null(s) || !is.data.frame(s)) {
    assign(paste0("falla_", id), ahora, envir = .FORECASTING_SERIE)
    .forecasting_serie_estado(metric, "lectura_fallida")
    return(NULL)
  }
  if (!nrow(s)) { .forecasting_serie_estado(metric, "vacia"); return(NULL) }
  .forecasting_serie_estado(metric, "ok")
  s
}
# One log line per change of state of a metric's series, per process.
.forecasting_serie_estado <- function(metric, estado) {
  k <- paste0("estado_", metric)
  if (identical(.FORECASTING_SERIE[[k]], estado)) return(invisible(FALSE))
  antes <- .FORECASTING_SERIE[[k]]
  assign(k, estado, envir = .FORECASTING_SERIE)
  if (!identical(estado, "ok"))
    message("[forecasting] ", metric, ": serie de mercado ", estado, "; uso las filas del cliente")
  else if (!is.null(antes))
    message("[forecasting] ", metric, ": serie de mercado de vuelta")
  invisible(TRUE)
}
# The series' value for `fecha`: the latest figure on or before it; before
# the first figure, the first one (the same placeholder rule as the rows).
.forecasting_valor_serie <- function(s, fecha) {
  i <- findInterval(as.numeric(as.Date(fecha)), as.numeric(s$fecha))
  if (is.na(i) || i < 1L) i <- 1L
  s$valor[i]
}

# Get an estimate for a metric on a specific date.
# @param metric  character: "fx_usd_mxn" | "sofr" | "tiie28" | future
# @param fecha   Date: the date this estimate applies to
# @param method  character or NULL: method override; ignored in Stage 0 stub
# @return numeric scalar; NA_real_ if no estimate available
forecasting_get_estimate <- function(metric, fecha, method = NULL, client_id = NULL) {
  est <- tryCatch(load_pasivos_estimates(client_id = client_id), error = function(e) NULL)
  matches <- if (is.null(est) || !nrow(est)) NULL else est[est$metric == metric, , drop = FALSE]

  # Frozen wins over everything
  if (!is.null(matches) && nrow(matches)) {
    frozen <- matches[!is.na(matches$is_frozen) & matches$is_frozen, , drop = FALSE]
    if (nrow(frozen)) return(frozen$value[1])
  }

  # PRIME paso 1: then the published series, when the metric has one. A
  # date before its first figure keeps the client's rows when there are any
  # (a series that is only days old never rewrites the past).
  s <- .forecasting_serie(metric)
  if (!is.null(s) && (isTRUE(as.Date(fecha) >= s$fecha[1]) || is.null(matches) || !nrow(matches)))
    return(.forecasting_valor_serie(s, fecha))

  # Then the client's own rows (the only source before; now the fallback)
  if (is.null(matches) || !nrow(matches)) return(NA_real_)
  fecha <- as.Date(fecha)

  # Exact date match
  exact <- matches[!is.na(matches$fecha) & matches$fecha == fecha, , drop = FALSE]
  if (nrow(exact)) return(exact$value[1])

  # Most recent value on or before fecha
  past <- matches[!is.na(matches$fecha) & matches$fecha <= fecha, , drop = FALSE]
  if (nrow(past)) return(past$value[order(past$fecha, decreasing = TRUE)[1]])

  # No data on or before fecha; return earliest known value as placeholder
  ord <- order(matches$fecha)
  matches$value[ord[1]]
}

# Set or update an estimate. Upserts by (metric, fecha).
# @param metric        character
# @param fecha         Date
# @param value         numeric
# @param source_method character; default "manual"
# @param is_frozen     logical; default FALSE
# @param user          character; default "system"
# @return invisible(TRUE)
forecasting_set_estimate <- function(metric, fecha, value,
                                      source_method = "manual",
                                      is_frozen     = FALSE,
                                      user          = "system",
                                      client_id     = NULL) {
  fecha   <- as.Date(fecha)
  new_row <- tibble::tibble(
    metric        = as.character(metric),
    fecha         = fecha,
    value         = as.numeric(value),
    source_method = as.character(source_method),
    is_frozen     = isTRUE(is_frozen),
    updated_by    = as.character(user),
    updated_at    = Sys.time()
  )
  before_est <- NULL

  # On S3's estimates as they are now (T26): a failed read stop()s and
  # nothing is saved -- it used to save just this row over every other one.
  modificar_pasivos_estimates(client_id, function(current) {
    existing_idx <- which(current$metric == metric & !is.na(current$fecha) &
                            current$fecha == fecha)
    # Snapshot before overwrite -- previously only `after` was logged, so
    # overwriting an existing estimate had no recorded "changed from" value.
    before_est <<- if (length(existing_idx)) as.list(current[existing_idx[1], ]) else NULL
    if (length(existing_idx)) {
      current[existing_idx[1], ] <- new_row
      current
    } else {
      dplyr::bind_rows(current, new_row)
    }
  })

  pasivos_log_audit(
    action_type = "estimate.changed",
    user        = user,
    target_kind = "estimate",
    target_id   = paste0(metric, "@", as.character(fecha)),
    before      = before_est,
    after       = list(metric = metric, fecha = as.character(fecha),
                       value = value, source_method = source_method,
                       is_frozen = is_frozen),
    client_id   = client_id
  )

  invisible(TRUE)
}

# Pin a metric to a single hypothetical value (all dates share this frozen value).
# @param metric  character
# @param value   numeric
# @param user    character
forecasting_freeze_metric <- function(metric, value, user = "system", client_id = NULL) {
  frozen_row <- tibble::tibble(
    metric        = as.character(metric),
    fecha         = hoy_en(),   # T131 A8: the client's day (CM27), not the server's
    value         = as.numeric(value),
    source_method = "manual",
    is_frozen     = TRUE,
    updated_by    = as.character(user),
    updated_at    = Sys.time()
  )
  # On S3's estimates as they are now (T26): unfreeze this metric's rows,
  # then add the synthetic frozen row.
  modificar_pasivos_estimates(client_id, function(current) {
    current$is_frozen[current$metric == metric] <- FALSE
    dplyr::bind_rows(current, frozen_row)
  })

  pasivos_log_audit(
    action_type = "estimate.frozen",
    user        = user,
    target_kind = "estimate",
    target_id   = metric,
    after       = list(metric = metric, frozen_value = value),
    client_id   = client_id
  )

  invisible(TRUE)
}

# Remove the freeze on a metric so live/interpolated values are used again.
# @param metric  character
# @param user    character
forecasting_unfreeze_metric <- function(metric, user = "system", client_id = NULL) {
  # On S3's estimates as they are now (T26): a failed read saves nothing --
  # it used to save an empty table.
  modificar_pasivos_estimates(client_id, function(current) {
    current$is_frozen[current$metric == metric] <- FALSE
    current
  })

  pasivos_log_audit(
    action_type = "estimate.unfrozen",
    user        = user,
    target_kind = "estimate",
    target_id   = metric,
    client_id   = client_id
  )

  invisible(TRUE)
}

# List all known metrics in the estimates store.
# @return character vector (may be empty)
forecasting_list_metrics <- function(client_id = NULL) {
  est <- tryCatch(load_pasivos_estimates(client_id = client_id), error = function(e) NULL)
  if (is.null(est) || !nrow(est)) return(character(0))
  unique(est$metric)
}
