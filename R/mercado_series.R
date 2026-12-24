# =============================================================================
# R/mercado_series.R -- the shared store of the public market series
# (Forecasting, phase 1): one file per series of the catalog
# (R/catalogo_mercado.R), hd-admin/mercado/series/<id>.rds, with
#   fecha        the date of the figure as its publisher dates it (never the
#                day it was downloaded)
#   valor        the value as the source publishes it (never converted)
#   fuente       the source it came from (banxico, fred, ecb, nyfed, bm)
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
# Readers: Pasivos' engine reads PRIME from here (forecasting_get_estimate(),
# FORECASTING_METRICAS_SERIE; PRIME paso 1). The screens keep reading the
# caches of R/mercado_datos.R and R/fx_banxico.R. The history is loaded once by
# scripts/mercado_carga_inicial.R, with mercado_historia().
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

# ── The history of a series, from its sources ───────────────────────────────
# mercado_historia(id, desde, hasta): the figures of one series from its
# catalog sources in priority order -- the first one that answers with rows
# wins (FRED included: its series are public domain, citation requested).
# Never writes. list(status, filas, fallas):
#   status  "ok" | "no_data" (every source answered, none had rows) |
#           "falla" (some source failed and none had rows) |
#           "limite" (Banxico refused: HTTP 400, the token's limit -- the
#           caller stops asking)
#   filas   data.frame(fecha, valor, fuente) or NULL
#   fallas  "<fuente>:<status>" of the sources tried before (or instead of)
#           the one that answered
# The ECB answers a decade too slowly for its adapter's 20 s: one request per
# calendar year, `pausa` seconds apart.
.mercado_ecb_por_anio <- function(p, desde, hasta, pausa = 1) {
  anios <- seq(as.integer(format(desde, "%Y")), as.integer(format(hasta, "%Y")))
  partes <- list()
  for (a in anios) {
    ini <- max(desde, as.Date(sprintf("%d-01-01", a))); fin <- min(hasta, as.Date(sprintf("%d-12-31", a)))
    r <- .fcs_ecb_serie(p$flujo, p$llave, ini, fin)
    if (pausa > 0) Sys.sleep(pausa)
    if (identical(r$status, "no_data")) next
    if (!identical(r$status, "ok")) return(list(status = r$status, rows = NULL, error_msg = r$error_msg))
    partes[[length(partes) + 1L]] <- data.frame(fecha = r$datos$fecha, value = r$datos$valor)
  }
  if (!length(partes)) return(list(status = "no_data", rows = NULL, error_msg = NULL))
  list(status = "ok", rows = do.call(rbind, partes), error_msg = NULL)
}

.mercado_historia_de <- function(id, fuente, codigo, desde, hasta, pausa) {
  p <- .mercado_params_de(fuente, codigo)
  m <- list(metric_id = id, fetch_params = list(p))
  tryCatch(switch(fuente,
                  banxico = fcs_fetch_banxico(m, desde, hasta),
                  fred    = fcs_fetch_fred(m, desde, hasta),
                  nyfed   = fcs_fetch_nyfed(m, desde, hasta),
                  ecb     = .mercado_ecb_por_anio(p, desde, hasta, pausa),
                  bm      = fcs_fetch_bm(m, desde, hasta)),
           error = function(e) list(status = "error", rows = NULL, error_msg = conditionMessage(e)))
}

mercado_historia <- function(id, desde = NULL, hasta = hoy_en(), pausa = 1) {
  f <- mercado_filas(id)
  desde <- as.Date(desde %||% f$desde[1]); hasta <- as.Date(hasta)
  fallas <- character(); todas_sin_datos <- TRUE
  for (j in seq_len(nrow(f))) {
    r <- .mercado_historia_de(id, f$fuente[j], f$codigo[j], desde, hasta, pausa)
    st <- r$status %||% "error"
    if (identical(st, "ok") && !is.null(r$rows) && nrow(r$rows)) {
      x <- data.frame(fecha = as.Date(r$rows$fecha), valor = suppressWarnings(as.numeric(r$rows$value)),
                      fuente = f$fuente[j], stringsAsFactors = FALSE)
      x <- x[!is.na(x$fecha) & is.finite(x$valor) & x$fecha >= desde & x$fecha <= hasta, , drop = FALSE]
      if (nrow(x)) return(list(status = "ok", filas = x[order(x$fecha), , drop = FALSE], fallas = fallas))
      st <- "no_data"
    }
    fallas <- c(fallas, paste0(f$fuente[j], ":", st))
    if (identical(f$fuente[j], "banxico") && identical(r$error_msg, "HTTP 400"))
      return(list(status = "limite", filas = NULL, fallas = fallas))
    if (!identical(st, "no_data")) todas_sin_datos <- FALSE
  }
  list(status = if (todas_sin_datos) "no_data" else "falla", filas = NULL, fallas = fallas)
}

# ── Series added by the staff by their code (piece 3) ───────────────────────
# «Series de mercado» (R/settings/settings_mercado_series.R, staff only:
# can_manage_market_series). The staff picks a source and writes a code; a
# child process asks the source (mercado_extra_revisar()) and returns its
# title, frequency, unit, latest date and, on FRED, its licence: only
# «public domain» is accepted. «Agregar» saves the row in
# hd-admin/mercado/catalogo_extra.rds (If-Match, strict read) and loads its
# history in another child. mercado_catalogo() (R/catalogo_mercado.R) then
# includes it. A series is never deleted: it is deactivated.
MERCADO_EXTRA_LLAVE       <- "mercado/catalogo_extra.rds"
MERCADO_EXTRA_FUENTES     <- c("fred", "banxico", "ecb")
MERCADO_EXTRA_DESDE       <- as.Date("2015-01-01")
MERCADO_EXTRA_TOPE_SEG    <- 120   # a child still running after this is killed
# Business days a figure may be old: a daily series up to 9, the largest age
# measured on the catalog's daily series (EIA via FRED; H.10 is published
# weekly, up to 7); weekly 10; monthly 45, as the INPC.
.MERCADO_EXTRA_TOPE       <- c(diaria = 9L, semanal = 10L, mensual = 45L)
.MERCADO_EXTRA_CALENDARIO <- c(fred = "US", banxico = "MX", ecb = "EU")
# The form of a code at each source (after mercado_extra_normalizar()).
.MERCADO_EXTRA_FORMA <- c(fred    = "^[A-Z0-9_]{1,40}$",
                          banxico = "^S[A-Z][0-9]{1,8}$",
                          ecb     = "^[A-Z0-9_]{1,20}/[A-Z0-9._]{1,80}$")

.schema_mercado_extra <- function() data.frame(
  id = character(), fuente = character(), prioridad = integer(), codigo = character(), grupo = character(),
  moneda = character(), unidad = character(), frecuencia = character(), calendario = character(),
  max_dias = integer(), desde = as.Date(character()), titulo = character(), licencia = character(),
  activa = logical(), agregada_por = character(), agregada_en = character(), stringsAsFactors = FALSE)

.mercado_extra_limpiar <- function(df) {
  s <- .schema_mercado_extra()
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (col in setdiff(names(s), names(df))) df[[col]] <- rep(s[[col]][NA_integer_], nrow(df))
  df <- df[, names(s), drop = FALSE]
  for (col in c("id", "fuente", "codigo", "grupo", "moneda", "unidad", "frecuencia", "calendario", "titulo",
                "licencia", "agregada_por", "agregada_en")) df[[col]] <- as.character(df[[col]])
  df$prioridad <- as.integer(df$prioridad); df$max_dias <- as.integer(df$max_dias)
  df$desde <- as.Date(df$desde); df$activa <- df$activa %in% TRUE
  rownames(df) <- NULL
  df[!is.na(df$id) & nzchar(df$id), , drop = FALSE]
}

# Every added series (active or not). Strict: stop()s when it cannot be read
# -- never «no series».
mercado_extra_leer <- function()
  tryCatch(.mercado_extra_limpiar(leer_hd_admin(MERCADO_EXTRA_LLAVE, .schema_mercado_extra)),
           error = function(e) stop("mercado: no se pudo leer el catalogo de series agregadas", call. = FALSE))

# Reads them and puts the active ones in mercado_catalogo(). Returns all of
# them (invisible). stop()s like mercado_extra_leer(), leaving the catalog as
# it was.
mercado_extra_refrescar <- function() {
  t <- mercado_extra_leer()
  .MERCADO_CATALOGO_EXTRA$filas <- t[t$activa, , drop = FALSE]
  invisible(t)
}

# The code as each source writes it (upper case, no spaces around).
mercado_extra_normalizar <- function(codigo) {
  x <- trimws(as.character(codigo %||% "")[1])
  if (is.na(x)) "" else toupper(x)
}
mercado_extra_codigo_valido <- function(fuente, codigo)
  isTRUE(fuente %in% MERCADO_EXTRA_FUENTES) && isTRUE(grepl(.MERCADO_EXTRA_FORMA[[fuente]], codigo))

# The id of an added series: "<source>_<code>", lower case, "_" for the rest.
mercado_extra_id <- function(fuente, codigo) {
  x <- gsub("[^a-z0-9]+", "_", tolower(codigo))
  paste0(fuente, "_", gsub("^_+|_+$", "", x))
}

# One GET: list(status = the HTTP code or NA when there was no answer, texto).
# Its own function so the tests replace it. Never prints the URL or headers.
.mercado_extra_pedir <- function(url, query = list(), cabeceras = character(), tope = 20) {
  r <- tryCatch(httr::GET(url, query = query, httr::add_headers(.headers = cabeceras), httr::timeout(tope)),
                error = function(e) NULL)
  if (is.null(r)) return(list(status = NA_integer_, texto = NULL))
  list(status = httr::status_code(r), texto = tryCatch(httr::content(r, as = "text", encoding = "UTF-8"),
                                                       error = function(e) NULL))
}

# "diaria" | "semanal" | "mensual" from a source's frequency, NA for any other.
.mercado_extra_frecuencia <- function(x) {
  x <- toupper(trimws(as.character(x %||% NA_character_)[1]))
  if (is.na(x)) return(NA_character_)
  if (x %in% c("D", "DIARIA", "B")) "diaria"
  else if (x %in% c("W", "SEMANAL") || startsWith(x, "W")) "semanal"
  else if (x %in% c("M", "MENSUAL")) "mensual" else NA_character_
}

.mercado_extra_resultado <- function(estado, titulo = NA_character_, frecuencia = NA_character_,
                                     unidad = NA_character_, ultimo = as.Date(NA), licencia = NA_character_)
  list(estado = estado, titulo = titulo, frecuencia = frecuencia, unidad = unidad, ultimo = as.Date(ultimo),
       licencia = licencia)

.mercado_extra_revisar_fred <- function(codigo) {
  k <- Sys.getenv("FRED_API_KEY", "")
  if (!nzchar(k)) return(.mercado_extra_resultado("sin_config"))
  q <- list(series_id = codigo, api_key = k, file_type = "json")
  s <- .mercado_extra_pedir("https://api.stlouisfed.org/fred/series", q)
  if (is.na(s$status)) return(.mercado_extra_resultado("falla"))
  if (s$status %in% c(400L, 404L)) return(.mercado_extra_resultado("no_existe"))
  x <- if (identical(s$status, 200L)) tryCatch(jsonlite::fromJSON(s$texto)$seriess, error = function(e) NULL) else NULL
  if (is.null(x) || !NROW(x)) return(.mercado_extra_resultado(if (identical(s$status, 200L)) "no_existe" else "falla"))
  t <- .mercado_extra_pedir("https://api.stlouisfed.org/fred/series/tags", q)
  etiquetas <- if (identical(t$status, 200L)) tryCatch(jsonlite::fromJSON(t$texto)$tags$name, error = function(e) NULL) else NULL
  if (is.null(etiquetas)) return(.mercado_extra_resultado("falla"))
  lic <- grep("^(public domain|copyrighted)", etiquetas, value = TRUE)[1]
  .mercado_extra_resultado(if (!is.na(lic) && startsWith(lic, "public domain")) "ok" else "licencia",
                           titulo = as.character(x$title[1]), frecuencia = .mercado_extra_frecuencia(x$frequency_short[1]),
                           unidad = as.character(x$units[1]), ultimo = as.Date(x$observation_end[1]),
                           licencia = if (is.na(lic)) NA_character_ else lic)
}

.mercado_extra_revisar_banxico <- function(codigo) {
  k <- Sys.getenv("BANXICO_TOKEN", "")
  if (!nzchar(k)) return(.mercado_extra_resultado("sin_config"))
  base <- if (exists(".fcs_url_local", mode = "function"))
    .fcs_url_local("HD_BANXICO_URL", "https://www.banxico.org.mx") else "https://www.banxico.org.mx"
  s <- .mercado_extra_pedir(sprintf("%s/SieAPIRest/service/v1/series/%s", base, codigo), cabeceras = c("Bmx-Token" = k))
  if (is.na(s$status)) return(.mercado_extra_resultado("falla"))
  if (s$status %in% c(400L, 404L)) return(.mercado_extra_resultado("no_existe"))
  if (!identical(s$status, 200L)) return(.mercado_extra_resultado("falla"))
  x <- tryCatch(jsonlite::fromJSON(s$texto)$bmx$series, error = function(e) NULL)
  if (is.null(x) || !NROW(x) || is.null(x$titulo) || is.na(x$titulo[1])) return(.mercado_extra_resultado("no_existe"))
  .mercado_extra_resultado("ok", titulo = trimws(gsub("\\s+", " ", x$titulo[1])),
                           frecuencia = .mercado_extra_frecuencia(x$periodicidad[1]),
                           unidad = as.character(x$unidad[1] %||% NA_character_),
                           ultimo = as.Date(as.character(x$fechaFin[1] %||% NA_character_), format = "%d/%m/%Y"))
}

.mercado_extra_revisar_ecb <- function(codigo) {
  p <- strsplit(codigo, "/", fixed = TRUE)[[1]]
  base <- if (exists(".fcs_url_local", mode = "function"))
    .fcs_url_local("HD_ECB_URL", "https://data-api.ecb.europa.eu") else "https://data-api.ecb.europa.eu"
  s <- .mercado_extra_pedir(sprintf("%s/service/data/%s/%s", base, p[1], p[2]),
                            list(lastNObservations = 1, format = "csvdata"), tope = 30)
  if (is.na(s$status)) return(.mercado_extra_resultado("falla"))
  if (s$status %in% c(400L, 404L)) return(.mercado_extra_resultado("no_existe"))
  if (!identical(s$status, 200L)) return(.mercado_extra_resultado("falla"))
  d <- tryCatch(utils::read.csv(text = s$texto, stringsAsFactors = FALSE, colClasses = "character"), error = function(e) NULL)
  if (is.null(d) || !nrow(d) || !"TIME_PERIOD" %in% names(d)) return(.mercado_extra_resultado("no_existe"))
  col <- function(n) if (n %in% names(d)) as.character(d[[n]][1]) else NA_character_
  .mercado_extra_resultado("ok", titulo = col("TITLE"), frecuencia = .mercado_extra_frecuencia(col("FREQ")),
                           unidad = col("UNIT"), ultimo = as.Date(substr(max(d$TIME_PERIOD), 1, 10), optional = TRUE))
}

# What a source says of a code: list(estado, titulo, frecuencia, unidad,
# ultimo, licencia). estado:
#   ok          it exists, its frequency is daily, weekly or monthly, and
#               (FRED) it is public domain
#   codigo      the code has not its source's form (nothing was asked)
#   no_existe   the source does not have it
#   licencia    FRED: not public domain (its tag in `licencia`)
#   frecuencia  another frequency (quarterly, yearly...)
#   sin_config  the source's key is not configured
#   falla       no answer, or one that could not be read
# Never writes; never stops.
mercado_extra_revisar <- function(fuente, codigo) {
  codigo <- mercado_extra_normalizar(codigo)
  if (!mercado_extra_codigo_valido(fuente, codigo)) return(.mercado_extra_resultado("codigo"))
  r <- tryCatch(switch(fuente,
                       fred    = .mercado_extra_revisar_fred(codigo),
                       banxico = .mercado_extra_revisar_banxico(codigo),
                       ecb     = .mercado_extra_revisar_ecb(codigo)),
                error = function(e) .mercado_extra_resultado("falla"))
  if (identical(r$estado, "ok") && is.na(r$frecuencia)) r$estado <- "frecuencia"
  r
}

# The catalog row of a reviewed series (estado "ok").
mercado_extra_fila <- function(fuente, codigo, revision, por, ahora = Sys.time()) {
  codigo <- mercado_extra_normalizar(codigo)
  unidad <- as.character(revision$unidad %||% NA_character_)[1]
  data.frame(id = mercado_extra_id(fuente, codigo), fuente = fuente, prioridad = 1L, codigo = codigo,
             grupo = "agregada", moneda = NA_character_, unidad = if (is.na(unidad) || !nzchar(unidad)) "-" else unidad,
             frecuencia = revision$frecuencia, calendario = .MERCADO_EXTRA_CALENDARIO[[fuente]],
             max_dias = .MERCADO_EXTRA_TOPE[[revision$frecuencia]], desde = MERCADO_EXTRA_DESDE,
             titulo = as.character(revision$titulo %||% NA_character_)[1],
             licencia = as.character(revision$licencia %||% NA_character_)[1], activa = TRUE,
             agregada_por = as.character(por %||% NA_character_)[1],
             agregada_en = format(ahora, tz = "UTC", "%Y-%m-%dT%H:%M:%SZ"), stringsAsFactors = FALSE)
}

# Saves a reviewed series. Refuses (mercado_error) one the code's catalog
# already has (same id, or same source and code) or one already active; a
# deactivated one comes back. Strict read and If-Match (modificar_hd_admin).
modificar_mercado_extra_agregar <- function(fila, evento = NULL) {
  if (fila$id %in% MERCADO_CATALOGO$id ||
      any(MERCADO_CATALOGO$fuente == fila$fuente & MERCADO_CATALOGO$codigo == fila$codigo))
    stop(mercado_error("tablas.ajustes.mercado_series.error_repetida"))
  modificar_hd_admin(MERCADO_EXTRA_LLAVE, .schema_mercado_extra, evento = evento, function(df) {
    t <- .mercado_extra_limpiar(df)
    i <- which(t$id == fila$id)
    if (length(i) && any(t$activa[i])) stop(mercado_error("tablas.ajustes.mercado_series.error_repetida"))
    if (length(i)) { t$activa[i[1]] <- TRUE; return(t) }
    rbind(t, fila[, names(t), drop = FALSE])
  })
  mercado_extra_refrescar()
  invisible(fila$id)
}

# Deactivates an added series (never deleted: its file of figures stays).
modificar_mercado_extra_desactivar <- function(id, evento = NULL) {
  modificar_hd_admin(MERCADO_EXTRA_LLAVE, .schema_mercado_extra, evento = evento, function(df) {
    t <- .mercado_extra_limpiar(df)
    i <- which(t$id == id & t$activa)
    if (!length(i)) stop(mercado_error("tablas.ajustes.mercado_series.error_no_encontrada"))
    t$activa[i] <- FALSE
    t
  })
  mercado_extra_refrescar()
  invisible(id)
}

# ── The children (R/mercado_datos.R's lessons: absolute paths, never S3,
# the token inherited and never an argument, the result AND stderr checked) ──
.mercado_extra_archivos_hijo <- function(app_dir = get0("HD_APP_DIR", envir = globalenv(),
                                                        ifnotfound = normalizePath(getwd(), winslash = "/")))
  file.path(app_dir, c("R/catalogo_mercado.R", "R/forecasting_source_banxico.R", "R/forecasting_source_fred.R",
                       "R/forecasting_source_ecb.R", "R/forecasting_source_nyfed.R", "R/forecasting_source_bm.R",
                       "R/mercado_series.R"))

# Child: what the source says of a code.
.mercado_extra_hijo_revisar <- function(archivos, fuente, codigo) {
  assign("%||%", function(a, b) if (is.null(a)) b else a, envir = globalenv())
  for (f in archivos) sys.source(f, envir = globalenv())
  suppressWarnings(suppressMessages(mercado_extra_revisar(fuente, codigo)))
}

# Child: the history of one added series, `fila` its catalog row; the main
# process writes it (mercado_serie_agregar()).
.mercado_extra_hijo_cargar <- function(archivos, fila, hoy) {
  assign("%||%", function(a, b) if (is.null(a)) b else a, envir = globalenv())
  for (f in archivos) sys.source(f, envir = globalenv())
  .MERCADO_CATALOGO_EXTRA$filas <- fila
  suppressWarnings(suppressMessages(mercado_historia(fila$id, desde = fila$desde, hasta = as.Date(hoy), pausa = 1)))
}

# Starts a child; NULL when it could not start.
mercado_extra_lanzar <- function(funcion, args)
  tryCatch(callr::r_bg(funcion, args = args, supervise = TRUE,
                       env = c(callr::rcmd_safe_env(), R_ENVIRON_USER = .mercado_renviron_vacio())),
           error = function(e) NULL)
