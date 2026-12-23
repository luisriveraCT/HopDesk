# =============================================================================
# scripts/mercado_carga_inicial.R -- Forecasting phase 1: fills the shared
# store of market series (R/mercado_series.R, hd-admin/mercado/series/<id>.rds)
# ONCE, in the DEV bucket only:
#   1  copies what the four caches already hold (fx/banxico_fix.rds,
#      fx/banxico_divisas.rds, mercado/bce.rds, mercado/tasas.rds) into one
#      file per series;
#   2  loads each series' history from its catalog `desde`
#      (R/catalogo_mercado.R) to today, from the publisher: Banxico, the ECB
#      and the New York Fed. FRED is NOT asked for history (its terms on
#      storing it are still to be confirmed): PRIME only gets the cache's
#      rows.
# Nothing is overwritten: a date already in a series stays as it is.
#
# Dry by default: reads (dev and the public sources) and prints what it would
# add. Writes only with the argument `escribir`, and only when the bucket is
# antiguedad-rds-dev (stops otherwise, before any read). Prints counts only:
# never a URL, a header, a token or a source's error text. One request per
# series, 2 s apart; at Banxico's first refusal (HTTP 400 = the token's
# limit: 200 requests in 5 minutes for history) it stops before writing.
#
# Use (from the repo root):
#   Rscript --vanilla scripts/mercado_carga_inicial.R            # dry
#   Rscript --vanilla scripts/mercado_carga_inicial.R escribir   # writes in dev
# =============================================================================
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
escribir <- identical(commandArgs(TRUE)[1], "escribir")
if (file.exists(".Renviron")) readRenviron(".Renviron")               # BANXICO_TOKEN
if (file.exists(".Renviron.local")) readRenviron(".Renviron.local")   # the dev bucket and its keys
Sys.unsetenv("HOPDESK_PRODUCTION")
DEV <- "antiguedad-rds-dev"
if (!identical(Sys.getenv("S3_BUCKET"), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(aws.s3); library(httr); library(jsonlite) })
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/persistence.R", "R/zona.R", "R/policy_engine.R", "R/fx_banxico.R",
            "R/mercado.R", "R/forecasting_source_banxico.R", "R/forecasting_source_ecb.R",
            "R/forecasting_source_nyfed.R", "R/mercado_datos.R", "R/mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
if (!identical(.s3_bucket(), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)

C <- MERCADO_CATALOGO
hoy <- as.Date(format(Sys.time(), tz = "America/Mexico_City", "%Y-%m-%d"))
obtenido <- format(Sys.time(), tz = "UTC", "%Y-%m-%dT%H:%M:%SZ")
fila <- function(fecha, valor, fuente, obt = obtenido)
  data.frame(fecha = as.Date(fecha), valor = suppressWarnings(as.numeric(valor)), fuente = fuente, obtenido_en = obt,
             stringsAsFactors = FALSE)
cat(sprintf("bucket=%s series=%d modo=%s\n", .s3_bucket(), length(unique(C$id)), if (escribir) "escribir" else "en seco"))

# ── 1. What the caches hold (strict reads: a failed one stops everything) ────
leer <- function(llave, schema) {
  r <- tryCatch(leer_hd_admin(llave, schema), error = function(e) NULL)
  if (is.null(r)) stop(sprintf("no se pudo leer la cache %s", llave), call. = FALSE)
  r
}
de_cache <- list()
sumar <- function(id, df) if (!is.null(df) && nrow(df)) de_cache[[id]] <<- rbind(de_cache[[id]], df)
fx <- leer(FX_FIX_LLAVE, .schema_fx_fix)
sumar("usd_mxn", fila(fx$fecha, fx$valor, "banxico", fx$obtenido_en))
dv <- leer(FX_DIVISAS_LLAVE, .schema_fx_divisas)
for (m in unique(dv$moneda)) {
  id <- C$id[C$grupo == "divisas" & C$moneda %in% m][1]
  if (!is.na(id)) { x <- dv[dv$moneda == m, ]; sumar(id, fila(x$fecha, x$valor, "banxico", x$obtenido_en)) }
}
bc <- leer(MERCADO_BCE_LLAVE, .schema_mercado_bce)
for (m in unique(bc$moneda)) {
  id <- C$id[C$grupo == "bce" & C$moneda %in% m][1]
  if (!is.na(id)) { x <- bc[bc$moneda == m, ]; sumar(id, fila(x$fecha, x$valor, "ecb", x$obtenido_en)) }
}
ts <- leer(MERCADO_TASAS_LLAVE, .schema_mercado_tasas)
for (id in intersect(unique(ts$metric_id), C$id)) {
  x <- ts[ts$metric_id == id, ]; sumar(id, fila(x$fecha, x$valor, x$fuente, x$obtenido_en))
}

# ── 2. The history, from the publisher (never FRED) ─────────────────────────
# The ECB answers a whole decade too slowly for the adapter's 20 s: one
# request per calendar year, 1 s apart. A year that fails fails the series.
.ecb_por_anio <- function(p, desde, hasta) {
  anios <- seq(as.integer(format(desde, "%Y")), as.integer(format(hasta, "%Y")))
  partes <- list()
  for (a in anios) {
    ini <- max(desde, as.Date(sprintf("%d-01-01", a))); fin <- min(hasta, as.Date(sprintf("%d-12-31", a)))
    r <- .fcs_ecb_serie(p$flujo, p$llave, ini, fin)
    Sys.sleep(1)
    if (identical(r$status, "no_data")) next
    if (!identical(r$status, "ok")) return(list(status = r$status, rows = NULL, error_msg = r$error_msg))
    partes[[length(partes) + 1L]] <- data.frame(fecha = r$datos$fecha, value = r$datos$valor)
  }
  if (!length(partes)) return(list(status = "no_data", rows = NULL, error_msg = NULL))
  list(status = "ok", rows = do.call(rbind, partes), error_msg = NULL)
}
historia <- list(); fallas <- character(); sin_historia <- character()
for (id in unique(C$id)) {
  f <- C[C$id == id & C$fuente != "fred", , drop = FALSE]
  f <- f[order(f$prioridad), , drop = FALSE]
  if (!nrow(f)) { sin_historia <- c(sin_historia, id); next }
  fuente <- f$fuente[1]; p <- .mercado_params_de(fuente, f$codigo[1]); desde <- f$desde[1]
  r <- switch(fuente,
    banxico = tryCatch(fcs_fetch_banxico(list(metric_id = id, fetch_params = list(p)), desde, hoy), error = function(e) NULL),
    nyfed   = tryCatch(fcs_fetch_nyfed(list(metric_id = id, fetch_params = list(p)), desde, hoy), error = function(e) NULL),
    ecb     = tryCatch(.ecb_por_anio(p, desde, hoy), error = function(e) NULL))
  Sys.sleep(2)
  if (is.null(r) || !identical(r$status, "ok") || is.null(r$rows) || !nrow(r$rows)) {
    fallas <- c(fallas, paste0(id, ":", if (is.null(r)) "sin_respuesta" else r$status))
    if (identical(fuente, "banxico") && !is.null(r) && identical(r$error_msg, "HTTP 400")) {
      stop("Banxico rechazo una consulta (limite del token): me detengo sin escribir nada", call. = FALSE)
    }
    next
  }
  historia[[id]] <- fila(r$rows$fecha, r$rows$value, fuente)
}

# ── 3. What each series gets ─────────────────────────────────────────────────
cat(sprintf("%-12s %8s %9s %9s %9s %s\n", "serie", "cache", "historia", "nuevas", "total", "desde-hasta"))
totales <- c(nuevas = 0L, escritas = 0L)
for (id in unique(C$id)) {
  todo <- rbind(de_cache[[id]], historia[[id]])           # the cache's rows first: on a repeated date they win
  ya <- mercado_serie(id)                                  # strict: a failed read stops before writing
  limpio <- if (is.null(todo)) ya[0, ] else .mercado_serie_limpiar(todo)
  nuevas <- limpio[!limpio$fecha %in% ya$fecha, , drop = FALSE]
  agregadas <- if (escribir && nrow(nuevas)) mercado_serie_agregar(id, nuevas, tr("tablas.mercado.serie.carga_inicial", id = id)) else 0L
  total <- if (escribir) nrow(mercado_serie(id, ahora = Sys.time() + 3600)) else nrow(ya) + nrow(nuevas)
  rango <- if (nrow(limpio)) paste(format(min(limpio$fecha)), format(max(limpio$fecha)), sep = " a ") else "-"
  cat(sprintf("%-12s %8d %9d %9d %9d %s\n", id, NROW(de_cache[[id]]), NROW(historia[[id]]), nrow(nuevas), total, rango))
  totales["nuevas"] <- totales["nuevas"] + nrow(nuevas); totales["escritas"] <- totales["escritas"] + agregadas
}
if (length(sin_historia)) cat("sin historia (solo FRED):", paste(sin_historia, collapse = ", "), "\n")
if (length(fallas)) cat("fuentes que fallaron:", paste(fallas, collapse = ", "), "\n")
cat(sprintf("filas nuevas=%d escritas=%d\n", totales[["nuevas"]], totales[["escritas"]]))
if (!escribir) cat("En seco: no escribi nada. Agrega 'escribir' para guardar en dev.\n")
