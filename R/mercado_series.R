# =============================================================================
# R/mercado_series.R -- the shared store of the public market series
# (Forecasting, phase 1): one file per series of the catalog
# (R/catalogo_mercado.R), hd-admin/mercado/series/<id>.rds, with
#   fecha        the date of the figure as its publisher dates it (never the
#                day it was downloaded)
#   valor        the value as the source publishes it (never converted)
#   fuente       the source it came from (banxico, fred, ecb, nyfed)
#   obtenido_en  when it was downloaded, UTC
#
# A public figure, one for every client. Each file only grows: a date already
# saved is never overwritten nor removed (mercado_serie_agregar()).
#
# Reading is strict: mercado_serie() returns the table or stop()s -- a failed
# read is NEVER an empty table (an absent file is: the series has no figure
# yet). The caller decides how to fail closed: a screen says «Sin dato», and
# nothing is ever written from a failed read. Kept MERCADO_SERIES_MEMO_SEG in
# memory per process; a write by this process drops its series' copy.
#
# Phase 1 has no reader yet: the screens keep reading the caches of
# R/mercado_datos.R and R/fx_banxico.R. The history is loaded once by
# scripts/mercado_carga_inicial.R.
# =============================================================================

MERCADO_SERIES_PREFIJO  <- "mercado/series/"
MERCADO_SERIES_MEMO_SEG <- 600
.MERCADO_SERIES <- new.env(parent = emptyenv())

.schema_mercado_serie <- function() data.frame(fecha = as.Date(character()), valor = numeric(), fuente = character(),
                                               obtenido_en = character(), stringsAsFactors = FALSE)

# The S3 key (under hd-admin) of a series; stop()s for one the catalog lacks.
mercado_serie_llave <- function(id) {
  mercado_filas(id)
  paste0(MERCADO_SERIES_PREFIJO, id, ".rds")
}

# Typed, without unusable rows, one row per date (the first one), by date.
.mercado_serie_limpiar <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (col in setdiff(names(.schema_mercado_serie()), names(df))) df[[col]] <- rep(NA, nrow(df))
  df <- df[, names(.schema_mercado_serie()), drop = FALSE]
  df$fecha <- as.Date(df$fecha); df$valor <- suppressWarnings(as.numeric(df$valor))
  df$fuente <- as.character(df$fuente); df$obtenido_en <- as.character(df$obtenido_en)
  df <- df[!is.na(df$fecha) & is.finite(df$valor), , drop = FALSE]
  df <- df[!duplicated(df$fecha), , drop = FALSE]
  rownames(df) <- NULL
  df[order(df$fecha), , drop = FALSE]
}

# The series (data.frame fecha, valor, fuente, obtenido_en), between desde and
# hasta when given. stop()s when it cannot be read or the catalog lacks it.
mercado_serie <- function(id, desde = NULL, hasta = NULL, ahora = Sys.time()) {
  llave <- mercado_serie_llave(id)
  m <- .MERCADO_SERIES[[id]]
  d <- if (is.null(m)) NA_real_ else as.numeric(difftime(ahora, m$cuando, units = "secs"))
  if (!is.na(d) && d >= 0 && d < MERCADO_SERIES_MEMO_SEG) {
    t <- m$tabla
  } else {
    t <- tryCatch(.mercado_serie_limpiar(leer_hd_admin(llave, .schema_mercado_serie)),
                  error = function(e) stop(sprintf("mercado: no se pudo leer la serie %s", id), call. = FALSE))
    .MERCADO_SERIES[[id]] <- list(cuando = ahora, tabla = t)
  }
  if (!is.null(desde)) t <- t[t$fecha >= as.Date(desde), , drop = FALSE]
  if (!is.null(hasta)) t <- t[t$fecha <= as.Date(hasta), , drop = FALSE]
  t
}

# Adds to a series only the dates it lacks (If-Match through
# modificar_hd_admin; a date already there is never touched; an unchanged
# file is neither written nor logged). Returns how many rows it added.
# stop()s when the read or the write fails: nothing is half-saved.
mercado_serie_agregar <- function(id, filas, evento_texto = NULL) {
  llave <- mercado_serie_llave(id)
  nuevas <- .mercado_serie_limpiar(filas)
  if (!nrow(nuevas)) return(invisible(0L))
  agregadas <- 0L
  ev <- if (exists("evento_sistema", mode = "function"))
    evento_sistema("mercado", "datos_mercado", evento_texto %||% tr("tablas.mercado.serie.evento", id = id))
  modificar_hd_admin(llave, .schema_mercado_serie, evento = ev, revisar = TRUE, function(df) {
    limpia <- .mercado_serie_limpiar(df)
    faltan <- nuevas[!nuevas$fecha %in% limpia$fecha, , drop = FALSE]
    agregadas <<- nrow(faltan)
    if (!nrow(faltan)) return(df)        # S3's own table, untouched: nothing is written
    out <- rbind(limpia, faltan)
    out[order(out$fecha), , drop = FALSE]
  })
  .MERCADO_SERIES[[id]] <- NULL          # this process reads what it just wrote
  invisible(agregadas)
}

# The business day before `fecha` in a calendar (MX, US or EU).
.mercado_dia_habil_anterior <- function(fecha, calendario) {
  d <- as.Date(fecha) - 1L
  for (i in seq_len(15L)) {
    fest <- tryCatch(get_holidays(calendario, years = as.integer(format(d, "%Y"))), error = function(e) as.Date(character()))
    if (as.integer(format(d, "%u")) <= 5L && !d %in% fest) return(d)
    d <- d - 1L
  }
  d
}

# The value of a series (data.frame fecha, valor) for `fecha`, by rule:
#   spot          the latest figure on or before fecha
#   dia_anterior  the latest figure on or before the business day before
#                 fecha, in the series' calendar
# list(valor, fecha, fuente, cruzado), or NULL when there is none or it is
# older than max_dias business days of its calendar.
.mercado_valor_de <- function(s, fecha, regla, calendario, max_dias, fuente, cruzado = FALSE) {
  regla <- match.arg(regla, c("spot", "dia_anterior"))
  objetivo <- as.Date(fecha)
  if (identical(regla, "dia_anterior")) objetivo <- .mercado_dia_habil_anterior(objetivo, calendario)
  if (is.null(s) || !nrow(s)) return(NULL)
  s <- s[as.Date(s$fecha) <= objetivo & is.finite(s$valor), , drop = FALSE]
  if (!nrow(s)) return(NULL)
  i <- which.max(as.Date(s$fecha))
  f <- as.Date(s$fecha[i])
  if (.mercado_dias_habiles(f, objetivo, calendario) > max_dias) return(NULL)
  list(valor = s$valor[i], fecha = f, fuente = if ("fuente" %in% names(s)) s$fuente[i] else fuente, cruzado = cruzado)
}

# One series' value for a date. stop()s when the series cannot be read.
mercado_valor <- function(id, fecha, regla = "spot", ahora = Sys.time()) {
  f <- mercado_filas(id)[1, ]
  .mercado_valor_de(mercado_serie(id, ahora = ahora), fecha, regla, f$calendario, f$max_dias, f$fuente)
}

# B per one A for a date, the way Panorama's «Tipos» crosses them
# (.mercado_serie_par(): the FIX for USD/MXN, Banxico's currencies against
# the peso when the base is the peso, else the ECB's per-euro figures,
# crossed on the same date). Reads only the series the pair needs.
# list(valor, fecha, fuente, cruzado) or NULL; stop()s on a failed read.
mercado_valor_par <- function(a, b, fecha, regla = "spot", base = b, ahora = Sys.time()) {
  serie_de <- function(ids) {
    if (!length(ids)) return(NULL)
    do.call(rbind, lapply(ids, function(id) {
      s <- mercado_serie(id, ahora = ahora)
      if (!nrow(s)) return(NULL)
      data.frame(fecha = s$fecha, moneda = mercado_filas(id)$moneda[1], valor = s$valor, stringsAsFactors = FALSE)
    }))
  }
  C <- MERCADO_CATALOGO
  ids_de <- function(grupo, monedas) unique(C$id[C$grupo == grupo & C$moneda %in% monedas])
  cache <- list(fix = if (identical(a, FX_FIX_MONEDA) && identical(b, FX_BANXICO_EN))
                  mercado_serie("usd_mxn", ahora = ahora)[, c("fecha", "valor")] else NULL,
                divisas = if (identical(b, FX_BANXICO_EN) && identical(base, FX_BANXICO_EN)) serie_de(ids_de("divisas", a)) else NULL,
                bce = serie_de(ids_de("bce", c(a, b))))
  p <- .mercado_serie_par(a, b, cache, base = base)
  .mercado_valor_de(p$serie, fecha, regla, .mercado_calendario_fuente(p$fuente), MERCADO_MAX_DIAS, p$fuente, p$cruzado)
}
