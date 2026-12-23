# =============================================================================
# scripts/mercado_retraso.R -- READ ONLY. How old, in business days of its
# own calendar, the latest figure of each market series usually is, to set
# the catalog's max_dias (R/catalogo_mercado.R) on evidence. Changes nothing.
#
# For every business day d of the window (the last `dias` calendar days,
# 730 by default) and every series of the catalog:
#   hueco        business days from the latest dated figure on or before d to
#                d, as if every figure were published the day it is dated
#                (the gaps of the series itself: weekends of a weekly series,
#                a monthly index)
#   publicacion  business days from a figure's date to the day it became
#                available:
#                  fred     the first release date of each figure (ALFRED,
#                           output_type = 4), for every series with a FRED row
#                  obtenido the store's own obtenido_en: for each download,
#                           its latest figure against the latest one dated
#                           by that day (a few samples only); daily series
#                           without a FRED row
#                  s/e      a weekly or monthly series without a FRED row:
#                           dev has no evidence of its publication lag (a
#                           download's age mixes it with the series' gap)
#   edad         business days from the latest figure AVAILABLE at the start
#                of d to d (hueco + publicacion + the day it comes out: a
#                figure published at noon is not there in the morning): what
#                mercado_valor() would see on d, at its worst hour. What
#                max_dias has to cover. The ALFRED dates are exact; for
#                «obtenido» the publication lag is the largest sample.
# ALFRED allows a limited number of vintage dates per request: the real-time
# period starts 120 days before the window.
# Prints per series p50, p90 and max of each, max_dias today and the
# proposal: the largest edad of the window (a normal day never says «Sin
# dato»).
#
# Reads the store in the DEV bucket only (stops otherwise, before any read)
# and FRED (public). Never prints a URL, a header or a key.
#
# Use (from the repo root):
#   Rscript --vanilla scripts/mercado_retraso.R            # 730 days
#   Rscript --vanilla scripts/mercado_retraso.R 365        # another window
# =============================================================================
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
args <- commandArgs(TRUE)
dias <- if (length(args)) as.integer(args[1]) else 730L
if (is.na(dias) || dias < 30L) stop("la ventana es un numero de dias >= 30", call. = FALSE)
if (file.exists(".Renviron")) readRenviron(".Renviron")               # FRED_API_KEY
if (file.exists(".Renviron.local")) readRenviron(".Renviron.local")   # the dev bucket and its keys
Sys.unsetenv("HOPDESK_PRODUCTION")
DEV <- "antiguedad-rds-dev"
if (!identical(Sys.getenv("S3_BUCKET"), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(aws.s3); library(httr); library(jsonlite) })
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/persistence.R", "R/zona.R", "R/policy_engine.R",
            "R/mercado.R", "R/mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
if (!identical(.s3_bucket(), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)
# Read only: the store's writers refuse here.
mercado_serie_agregar <- function(...) stop("mercado_retraso.R es de solo lectura", call. = FALSE)
modificar_hd_admin    <- function(...) stop("mercado_retraso.R es de solo lectura", call. = FALSE)

C <- MERCADO_CATALOGO
hoy <- as.Date(format(Sys.time(), tz = "America/Mexico_City", "%Y-%m-%d"))
ini <- hoy - dias

# Business-day index of a calendar: habiles(f, d) = business days in (f, d].
indice <- new.env()
.indice <- function(cal) {
  if (is.null(indice[[cal]])) {
    d <- seq(as.Date("2014-06-01"), hoy + 31L, by = "day")
    fest <- get_holidays(cal, years = unique(as.integer(format(d, "%Y"))))
    indice[[cal]] <- list(desde = d[1], cum = cumsum(as.integer(format(d, "%u")) <= 5L & !d %in% fest))
  }
  indice[[cal]]
}
habiles <- function(f, d, cal) {
  x <- .indice(cal); f <- pmax(as.Date(f), x$desde); d <- pmax(as.Date(d), x$desde)
  pmax(0L, x$cum[as.integer(d - x$desde) + 1L] - x$cum[as.integer(f - x$desde) + 1L])
}
dias_habiles_ventana <- function(cal) {
  d <- seq(ini, hoy, by = "day")
  d[as.integer(format(d, "%u")) <= 5L & !d %in% get_holidays(cal, years = unique(as.integer(format(d, "%Y"))))]
}

# The first release date of each figure of a FRED series (ALFRED).
.alfred_inicial <- function(serie, desde) {
  key <- Sys.getenv("FRED_API_KEY", "")
  if (!nzchar(key)) return(NULL)
  r <- tryCatch(httr::GET("https://api.stlouisfed.org/fred/series/observations", httr::timeout(60),
                          query = list(series_id = serie, api_key = key, file_type = "json", output_type = 4,
                                       realtime_start = format(desde - 120L), realtime_end = "9999-12-31",
                                       observation_start = format(desde - 120L))),
                error = function(e) NULL)
  if (is.null(r) || httr::status_code(r) != 200L) return(NULL)
  o <- tryCatch(jsonlite::fromJSON(rawToChar(r$content))$observations, error = function(e) NULL)
  if (is.null(o) || !NROW(o)) return(NULL)
  x <- data.frame(fecha = as.Date(o$date), publicado = as.Date(o$realtime_start),
                  valor = suppressWarnings(as.numeric(o$value)))
  x[!is.na(x$valor) & !is.na(x$fecha), c("fecha", "publicado"), drop = FALSE]
}

q <- function(x, p) if (!length(x)) NA_integer_ else as.integer(ceiling(stats::quantile(x, p, names = FALSE, type = 1)))
cat(sprintf("bucket=%s ventana=%s a %s (%d dias)\n", .s3_bucket(), format(ini), format(hoy), dias))
cat(sprintf("%-11s %-3s %5s | %-14s | %-8s %4s %-14s | %-18s | %4s %5s\n", "serie", "cal", "n",
            "hueco p50/p90/max", "publ.", "n", "p50/p90/max", "edad p50/p90/p99/max", "hoy", "prop."))
for (id in unique(C$id)) {
  f1 <- mercado_filas(id)[1, ]; cal <- f1$calendario
  s <- mercado_serie(id)                                   # strict: a failed read stops
  s <- s[is.finite(s$valor), , drop = FALSE]; s <- s[order(s$fecha), , drop = FALSE]
  dd <- dias_habiles_ventana(cal)
  if (!nrow(s)) { cat(sprintf("%-11s %-3s %5d | sin datos\n", id, cal, 0L)); next }
  # hueco: the latest dated figure on or before each business day
  k <- findInterval(as.numeric(dd), as.numeric(s$fecha))
  hueco <- ifelse(k > 0L, habiles(s$fecha[pmax(k, 1L)], dd, cal), NA_integer_)
  # publicacion
  fr <- mercado_filas(id); fred <- fr$codigo[fr$fuente == "fred"]
  pub <- NULL; metodo <- "obtenido"
  if (length(fred)) {
    a <- .alfred_inicial(fred[1], ini)
    Sys.sleep(1)
    if (!is.null(a)) { pub <- a; metodo <- "fred" } else metodo <- "obt(*)"
  }
  if (identical(metodo, "fred")) {
    lag <- habiles(pub$fecha, pub$publicado, cal)
    lag_v <- lag[pub$fecha >= ini]
    # edad: the latest figure already published on each business day
    pub <- pub[order(pub$fecha), , drop = FALSE]
    edad <- vapply(seq_along(dd), function(i) {
      ok <- pub$fecha < dd[i] & pub$publicado < dd[i]               # out the day before, at the latest
      if (!any(ok)) NA_integer_ else habiles(max(pub$fecha[ok]), dd[i], cal)
    }, integer(1))
  } else if (!identical(f1$frecuencia, "diaria")) {
    # A download's latest figure against its day mixes the series' own gap
    # with the publication lag, and dev has no publication dates: no evidence.
    metodo <- "s/e"; lag_v <- integer(); edad <- integer()
  } else {
    # Each download's latest figure against the latest one dated by then
    # (the series' own gap taken out): figures already dated but not yet out.
    g <- split(s$fecha, s$obtenido_en)
    lag_v <- vapply(names(g), function(t) {
      dt <- as.Date(format(as.POSIXct(t, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), tz = "America/Mexico_City", "%Y-%m-%d"))
      if (is.na(dt)) return(NA_integer_)
      fechado <- max(s$fecha[s$fecha <= dt])
      habiles(max(g[[t]]), fechado, cal)
    }, integer(1))
    lag_v <- lag_v[!is.na(lag_v)]
    L <- if (length(lag_v)) max(lag_v) else 0L
    pos <- habiles(rep(s$fecha[1], nrow(s)), s$fecha, cal)       # each figure's business-day position
    edad <- vapply(seq_along(dd), function(i) {
      lim <- habiles(s$fecha[1], dd[i], cal) - L - 1L            # available the business day after it came out
      j <- which(pos <= lim & s$fecha < dd[i])
      if (!length(j)) NA_integer_ else habiles(s$fecha[max(j)], dd[i], cal)
    }, integer(1))
  }
  hueco <- hueco[!is.na(hueco)]; edad <- edad[!is.na(edad)]
  prop <- if (length(edad)) max(edad) else NA_integer_
  cat(sprintf("%-11s %-3s %5d | %4s %4s %4s | %-8s %4d %4s %4s %4s | %4s %4s %4s %4s | %4d %5s\n",
              id, cal, nrow(s), q(hueco, .5), q(hueco, .9), max(hueco), metodo, length(lag_v),
              q(lag_v, .5), q(lag_v, .9), if (length(lag_v)) max(lag_v) else NA,
              q(edad, .5), q(edad, .9), q(edad, .99), prop, f1$max_dias, prop))
}
cat("obt(*): FRED no respondio; se uso obtenido_en.\n")
cat("s/e: serie no diaria sin fechas de publicacion en dev (sin evidencia): solo el hueco.\n")
cat("Solo lectura: no escribi nada.\n")
