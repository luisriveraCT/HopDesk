# =============================================================================
# scripts/mercado_carga_inicial.R -- Forecasting phase 1: fills the shared
# store of market series (R/mercado_series.R, hd-admin/mercado/series/<id>.rds)
# ONCE, in the DEV bucket only:
#   1  copies what the four caches already hold (fx/banxico_fix.rds,
#      fx/banxico_divisas.rds, mercado/bce.rds, mercado/tasas.rds) into one
#      file per series;
#   2  loads each series' history from its catalog `desde`
#      (R/catalogo_mercado.R) to today, from its catalog sources in priority
#      order (mercado_historia(), R/mercado_series.R): Banxico, the ECB, the
#      New York Fed, FRED (DPRIME is public domain, citation requested:
#      PRIME comes from it) and the World Bank (metals, monthly, CC BY 4.0).
# Nothing is overwritten: a date already in a series stays as it is.
#
# Dry by default: reads (dev and the public sources) and prints what it would
# add. Writes only with the argument `escribir`, and only when the bucket is
# antiguedad-rds-dev (stops otherwise, before any read). Prints counts only:
# never a URL, a header, a token or a source's error text. One request per
# series, 2 s apart; at Banxico's first refusal (HTTP 400 = the token's
# limit: 200 requests in 5 minutes for history) it stops before writing.
#
# Use (from the repo root; after `escribir`, optional catalog ids limit the
# run to those series):
#   Rscript --vanilla scripts/mercado_carga_inicial.R                       # dry, every series
#   Rscript --vanilla scripts/mercado_carga_inicial.R escribir              # writes in dev
#   Rscript --vanilla scripts/mercado_carga_inicial.R seco prime sofr       # dry, two series
#
# PRODUCTION (PRIME paso 1 §3.3: the series the engine will read must exist
# in prod too). Only on purpose, with every one of these, or it stops before
# any read: MERCADO_PROD=1, HOPDESK_PRODUCTION=1, MERCADO_RENVIRON = the path
# of the production .Renviron (read here, never printed), no .Renviron.local
# in the working directory, a bucket that is not dev, and the series named
# one by one (never "every series" in prod). Dry unless `escribir`, as in dev.
#   MERCADO_PROD=1 HOPDESK_PRODUCTION=1 MERCADO_RENVIRON=<ruta> \
#     Rscript --vanilla scripts/mercado_carga_inicial.R seco prime
# =============================================================================
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
args <- commandArgs(TRUE)
escribir <- identical(args[1], "escribir")
solo <- args[-1]
if (length(args) && !args[1] %in% c("escribir", "seco"))
  stop("el primer argumento es 'escribir' o 'seco'; las series van despues", call. = FALSE)
DEV <- "antiguedad-rds-dev"
PROD <- identical(Sys.getenv("MERCADO_PROD"), "1")
if (PROD) {
  if (!identical(Sys.getenv("HOPDESK_PRODUCTION"), "1")) stop("MERCADO_PROD=1 pide HOPDESK_PRODUCTION=1", call. = FALSE)
  if (!length(args) || !length(solo)) stop("en prod hay que nombrar las series: seco prime", call. = FALSE)
  if (file.exists(".Renviron.local")) stop("en prod el directorio no lleva .Renviron.local", call. = FALSE)
  renv <- Sys.getenv("MERCADO_RENVIRON")
  if (!nzchar(renv) || !file.exists(renv)) stop("en prod MERCADO_RENVIRON es la ruta del .Renviron de prod", call. = FALSE)
  readRenviron(renv)
  if (!nzchar(Sys.getenv("S3_BUCKET")) || identical(Sys.getenv("S3_BUCKET"), DEV))
    stop("MERCADO_PROD=1 con el bucket de dev o sin bucket", call. = FALSE)
} else {
  if (file.exists(".Renviron")) readRenviron(".Renviron")               # BANXICO_TOKEN
  if (file.exists(".Renviron.local")) readRenviron(".Renviron.local")   # the dev bucket and its keys
  Sys.unsetenv("HOPDESK_PRODUCTION")
  if (!identical(Sys.getenv("S3_BUCKET"), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)
}
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(aws.s3); library(httr); library(jsonlite) })
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/persistence.R", "R/zona.R", "R/policy_engine.R", "R/fx_banxico.R",
            "R/mercado.R", "R/forecasting_source_banxico.R", "R/forecasting_source_ecb.R",
            "R/forecasting_source_nyfed.R", "R/forecasting_source_fred.R", "R/forecasting_source_bm.R",
            "R/mercado_datos.R", "R/mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
if (!PROD && !identical(.s3_bucket(), DEV)) stop("este script solo corre contra el bucket de dev", call. = FALSE)
if (PROD && (identical(.s3_bucket(), DEV) || !identical(.s3_bucket(), Sys.getenv("S3_BUCKET"))))
  stop("MERCADO_PROD=1: la app no resolvio el bucket de prod", call. = FALSE)

# The series the staff added by their code («Series de mercado»), too.
tryCatch(mercado_extra_refrescar(), error = function(e) stop("no se pudo leer el catalogo de series agregadas", call. = FALSE))
C <- mercado_catalogo()
if (length(solo)) {
  if (!all(solo %in% C$id)) stop("serie fuera del catalogo: ", paste(setdiff(solo, C$id), collapse = ", "), call. = FALSE)
  C <- C[C$id %in% solo, , drop = FALSE]
}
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

# ── 2. The history, from each series' sources in priority order ─────────────
historia <- list(); fallas <- character(); sin_historia <- character()
for (id in unique(C$id)) {
  r <- mercado_historia(id, hasta = hoy)
  Sys.sleep(2)
  if (identical(r$status, "limite"))
    stop("Banxico rechazo una consulta (limite del token): me detengo sin escribir nada", call. = FALSE)
  if (length(r$fallas)) fallas <- c(fallas, paste0(id, "(", r$fallas, ")"))
  if (!identical(r$status, "ok")) { sin_historia <- c(sin_historia, id); next }
  historia[[id]] <- fila(r$filas$fecha, r$filas$valor, r$filas$fuente)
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
if (length(sin_historia)) cat("sin historia:", paste(sin_historia, collapse = ", "), "\n")
if (length(fallas)) cat("fuentes que fallaron:", paste(fallas, collapse = ", "), "\n")
cat(sprintf("filas nuevas=%d escritas=%d\n", totales[["nuevas"]], totales[["escritas"]]))
if (!escribir) cat(if (PROD) "En seco: no escribi nada. 'escribir' guarda en PROD.\n"
                  else "En seco: no escribi nada. Agrega 'escribir' para guardar en dev.\n")
