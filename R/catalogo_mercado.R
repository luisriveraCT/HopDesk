# =============================================================================
# R/catalogo_mercado.R -- the ONE list of the public market series HopDesk
# reads (Forecasting, phase 1). Every source code of a series (a Banxico SIE
# series, a FRED series, an ECB dataflow and key, a New York Fed rate) is
# written here and nowhere else: FX_FIX_SERIE and FX_DIVISAS_SERIES
# (R/fx_banxico.R), the forecasting seed's fetch_params
# (R/forecasting_metric_registry.R) and the ECB keys of the market refresh
# (R/mercado_datos.R) are derived from it. tests/test_catalogo_mercado.R
# keeps the derived values identical to the literals they replaced and fails
# when a series code is written anywhere else in R/.
#
# One row per (series, source):
#   id          the series (a forecasting metric_id, or the ECB's per-euro
#               figure of a currency: bce_<currency>)
#   fuente      banxico | fred | ecb | nyfed | bm (the adapter's source_id;
#               bm = the World Bank, R/forecasting_source_bm.R)
#   prioridad   1 = the series' primary source, 2 = its fallback
#   codigo      banxico, fred: the series; ecb: "<dataflow>/<key>";
#               nyfed: "<type>/<rate>"; bm: the column of its monthly
#               file ("Gold", "Iron ore, cfr spot")
#   grupo       fix (the FIX) | divisas (Banxico's other currencies, pesos per
#               unit) | bce (units per euro) | tasa | inflacion | energia
#               (oil, gas and fuels) | indice (an index that is not a price
#               level, as the broad dollar index) | metales
#   moneda      the currency of an exchange rate (NA for the rest)
#   unidad      what the value is, as the source publishes it (never
#               converted: crosses are computed when read)
#   frecuencia  diaria | semanal | mensual
#   calendario  whose business days date it: MX, US or EU
#   max_dias    business days a value may be old and still be used
#   desde       first date of the one-off history load
#
# Depends on nothing (base R only): sourced by R/global.R before R/mercado.R,
# by the market refresh's child process (.mercado_archivos_hijo()) and by
# scripts/avisos_job.R, before R/fx_banxico.R. Its name sorts before
# forecasting_*.R and fx_*.R on purpose: a loader of all of R/ in alphabetical
# order (tests/helpers/cargar_r.R, shiny's) loads it first too.
# =============================================================================

MERCADO_CATALOGO <- data.frame(stringsAsFactors = FALSE,
  #            id              fuente     prio  codigo                     grupo        moneda  unidad            frecuencia  cal   max  desde
  rbind(
    c("usd_mxn",     "banxico", "1", "SF43718",                  "fix",       "USD", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("usd_mxn_div", "banxico", "1", "SF46405",                  "divisas",   "USD", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("eur_mxn",     "banxico", "1", "SF46410",                  "divisas",   "EUR", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("gbp_mxn",     "banxico", "1", "SF46407",                  "divisas",   "GBP", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("jpy_mxn",     "banxico", "1", "SF46406",                  "divisas",   "JPY", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("cny_mxn",     "banxico", "1", "SF290383",                 "divisas",   "CNY", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("cad_mxn",     "banxico", "1", "SF60632",                  "divisas",   "CAD", "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    c("tiie28",      "banxico", "1", "SF43783",                  "tasa",      NA,    "pct_anual",      "diaria",   "MX", "3",  "2015-01-01"),
    c("tiie91",      "banxico", "1", "SF43878",                  "tasa",      NA,    "pct_anual",      "diaria",   "MX", "3",  "2015-01-01"),
    c("tiie182",     "banxico", "1", "SF111916",                 "tasa",      NA,    "pct_anual",      "diaria",   "MX", "3",  "2015-01-01"),
    c("cetes28",     "banxico", "1", "SF43936",                  "tasa",      NA,    "pct_anual",      "semanal",  "MX", "7",  "2015-01-01"),
    c("inpc",        "banxico", "1", "SP1",                      "inflacion", NA,    "indice",         "mensual",  "MX", "45", "2015-01-01"),
    c("udis",        "banxico", "1", "SP68257",                  "inflacion", NA,    "mxn_por_unidad", "diaria",   "MX", "3",  "2015-01-01"),
    # SOFR and EFFR: the New York Fed first (their publisher); on FRED they are
    # «Copyrighted: Citation required», so FRED only as a fallback.
    c("sofr",        "nyfed",   "1", "secured/sofr",             "tasa",      NA,    "pct_anual",      "diaria",   "US", "3",  "2018-04-02"),
    c("sofr",        "fred",    "2", "SOFR",                     "tasa",      NA,    "pct_anual",      "diaria",   "US", "3",  "2018-04-02"),
    c("fed_funds",   "nyfed",   "1", "unsecured/effr",           "tasa",      NA,    "pct_anual",      "diaria",   "US", "3",  "2016-03-01"),
    c("fed_funds",   "fred",    "2", "EFFR",                     "tasa",      NA,    "pct_anual",      "diaria",   "US", "3",  "2016-03-01"),
    c("prime",       "fred",    "1", "DPRIME",                   "tasa",      NA,    "pct_anual",      "diaria",   "US", "27", "2015-01-01"),
    c("estr",        "ecb",     "1", "EST/B.EU000A2X2A25.WT",    "tasa",      NA,    "pct_anual",      "diaria",   "EU", "3",  "2019-10-01"),
    c("bce_usd",     "ecb",     "1", "EXR/D.USD.EUR.SP00.A",     "bce",       "USD", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_mxn",     "ecb",     "1", "EXR/D.MXN.EUR.SP00.A",     "bce",       "MXN", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_gbp",     "ecb",     "1", "EXR/D.GBP.EUR.SP00.A",     "bce",       "GBP", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_jpy",     "ecb",     "1", "EXR/D.JPY.EUR.SP00.A",     "bce",       "JPY", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_cny",     "ecb",     "1", "EXR/D.CNY.EUR.SP00.A",     "bce",       "CNY", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_cad",     "ecb",     "1", "EXR/D.CAD.EUR.SP00.A",     "bce",       "CAD", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    # The preloaded list (YAHOO_paso0, approved 2026-12-24): no Yahoo -- its
    # terms forbid commercial use, redistribution and automated collection.
    # More currencies per euro: their pairs (USD/CHF, CHF/MXN...) are crossed
    # when read, as every pair of the ECB.
    c("bce_chf",     "ecb",     "1", "EXR/D.CHF.EUR.SP00.A",     "bce",       "CHF", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_brl",     "ecb",     "1", "EXR/D.BRL.EUR.SP00.A",     "bce",       "BRL", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_krw",     "ecb",     "1", "EXR/D.KRW.EUR.SP00.A",     "bce",       "KRW", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    c("bce_inr",     "ecb",     "1", "EXR/D.INR.EUR.SP00.A",     "bce",       "INR", "por_euro",       "diaria",   "EU", "3",  "2015-01-01"),
    # Energy, from the U.S. Energy Information Administration through FRED:
    # every one tagged «public domain: citation requested» (fred/series/tags,
    # 2026-12-24).
    c("wti",         "fred",    "1", "DCOILWTICO",               "energia",   NA,    "usd_por_barril", "diaria",   "US", "9",  "2015-01-01"),
    c("brent",       "fred",    "1", "DCOILBRENTEU",             "energia",   NA,    "usd_por_barril", "diaria",   "US", "9",  "2015-01-01"),
    c("henry_hub",   "fred",    "1", "DHHNGSP",                  "energia",   NA,    "usd_por_mmbtu",  "diaria",   "US", "9",  "2015-01-01"),
    c("turbosina",   "fred",    "1", "DJFUELUSGULF",             "energia",   NA,    "usd_por_galon",  "diaria",   "US", "9",  "2015-01-01"),
    c("gasolina",    "fred",    "1", "GASREGW",                  "energia",   NA,    "usd_por_galon",  "semanal",  "US", "6",  "2015-01-01"),
    # U.S. Treasury yields and the broad dollar index (Federal Reserve Board,
    # H.15 and H.10, through FRED): public domain, citation requested.
    c("tesoro_2a",   "fred",    "1", "DGS2",                     "tasa",      NA,    "pct_anual",      "diaria",   "US", "4",  "2015-01-01"),
    c("tesoro_10a",  "fred",    "1", "DGS10",                    "tasa",      NA,    "pct_anual",      "diaria",   "US", "4",  "2015-01-01"),
    c("dolar_indice","fred",    "1", "DTWEXBGS",                 "indice",    NA,    "indice",         "diaria",   "US", "7",  "2015-01-01"),
    # Metals, monthly, from the World Bank's commodity prices (the "Pink
    # Sheet", CC BY 4.0: commercial use with attribution). Daily metals are
    # licensed (LBMA, the futures exchanges): not here. Each month is dated
    # its first day and published early in the next one: 45 business days,
    # as the INPC.
    c("oro",         "bm",      "1", "Gold",                     "metales",   NA,    "usd_por_onza",   "mensual",  "US", "45", "2015-01-01"),
    c("plata",       "bm",      "1", "Silver",                   "metales",   NA,    "usd_por_onza",   "mensual",  "US", "45", "2015-01-01"),
    c("platino",     "bm",      "1", "Platinum",                 "metales",   NA,    "usd_por_onza",   "mensual",  "US", "45", "2015-01-01"),
    c("cobre",       "bm",      "1", "Copper",                   "metales",   NA,    "usd_por_tonelada", "mensual", "US", "45", "2015-01-01"),
    c("aluminio",    "bm",      "1", "Aluminum",                 "metales",   NA,    "usd_por_tonelada", "mensual", "US", "45", "2015-01-01"),
    c("mineral_hierro", "bm",   "1", "Iron ore, cfr spot",       "metales",   NA,    "usd_por_tms",    "mensual",  "US", "45", "2015-01-01")
  ) |> `colnames<-`(c("id", "fuente", "prioridad", "codigo", "grupo", "moneda", "unidad", "frecuencia",
                      "calendario", "max_dias", "desde")))
MERCADO_CATALOGO$prioridad <- as.integer(MERCADO_CATALOGO$prioridad)
MERCADO_CATALOGO$max_dias  <- as.integer(MERCADO_CATALOGO$max_dias)
MERCADO_CATALOGO$desde     <- as.Date(MERCADO_CATALOGO$desde)

# The order of a fetch_params list's keys, whatever the order of its sources.
.MERCADO_PARAMS_ORDEN <- c("serie", "tipo", "tasa", "flujo", "llave", "divide")

# The series the staff added by their code («Series de mercado»,
# R/settings/settings_mercado_series.R; hd-admin/mercado/catalogo_extra.rds):
# their active rows, put here by mercado_extra_refrescar() (R/mercado_series.R).
# EMPTY when the app loads, so everything derived from the catalog at load
# time (FX_FIX_SERIE, FX_DIVISAS_SERIES, the forecasting seed) sees only the
# code's rows.
.MERCADO_CATALOGO_EXTRA <- new.env(parent = emptyenv())

# The catalog as it is now: the code's rows and, after them, the active
# series the staff added. Same columns as MERCADO_CATALOGO.
mercado_catalogo <- function() {
  x <- .MERCADO_CATALOGO_EXTRA$filas
  if (is.null(x) || !nrow(x)) return(MERCADO_CATALOGO)
  rbind(MERCADO_CATALOGO, x[, names(MERCADO_CATALOGO), drop = FALSE])
}

# The catalog's rows of a series (every source, primary first); stop()s when
# the catalog does not have it -- a series code is never guessed.
mercado_filas <- function(id, fuente = NULL) {
  C <- mercado_catalogo()
  f <- C[C$id %in% id & (is.null(fuente) | C$fuente %in% fuente), , drop = FALSE]
  if (!nrow(f)) stop(sprintf("mercado: la serie %s%s no esta en el catalogo", id,
                             if (is.null(fuente)) "" else paste0(" (", fuente, ")")), call. = FALSE)
  f[order(f$prioridad), , drop = FALSE]
}

# The code of a series at a source (its primary one by default).
mercado_codigo <- function(id, fuente = NULL) mercado_filas(id, fuente)$codigo[1]

# The adapter's keys for one catalog row: list(serie) for banxico, fred and bm,
# list(tipo, tasa) for nyfed, list(flujo, llave) for the ECB.
.mercado_params_de <- function(fuente, codigo) {
  partes <- strsplit(codigo, "/", fixed = TRUE)[[1]]
  switch(fuente,
         banxico = , fred = , bm = list(serie = codigo),
         nyfed = list(tipo = partes[1], tasa = partes[2]),
         ecb   = list(flujo = partes[1], llave = partes[2]),
         stop(sprintf("mercado: fuente desconocida %s", fuente), call. = FALSE))
}

# A forecasting metric's fetch_params from its catalog reference: the keys of
# EVERY source of each unnamed id (primary and fallbacks; each adapter reads
# its own), and for an id named `divide` the ECB key it is divided by (a
# cross, as GBP/USD). Keys in .MERCADO_PARAMS_ORDEN.
mercado_fetch_params <- function(ref) {
  nombres <- if (is.null(names(ref))) rep("", length(ref)) else names(ref)
  p <- list()
  for (i in seq_along(ref)) {
    if (identical(nombres[i], "divide")) {
      p$divide <- .mercado_params_de("ecb", mercado_codigo(ref[[i]], "ecb"))$llave
      next
    }
    f <- mercado_filas(ref[[i]])
    for (j in seq_len(nrow(f))) {
      q <- .mercado_params_de(f$fuente[j], f$codigo[j])
      for (k in names(q)) if (is.null(p[[k]])) p[[k]] <- q[[k]]
    }
  }
  p[intersect(.MERCADO_PARAMS_ORDEN, names(p))]
}

# Banxico's other currencies, named by currency (FX_DIVISAS_SERIES), in the
# catalog's order.
mercado_divisas_banxico <- function() {
  f <- MERCADO_CATALOGO[MERCADO_CATALOGO$grupo == "divisas", , drop = FALSE]
  stats::setNames(f$codigo, f$moneda)
}

# The ECB's per-euro series of a currency: list(flujo, llave); stop()s when
# the catalog does not have that currency.
mercado_bce_llave <- function(moneda) {
  f <- MERCADO_CATALOGO[MERCADO_CATALOGO$grupo == "bce" & MERCADO_CATALOGO$moneda %in% moneda, , drop = FALSE]
  if (!nrow(f)) stop(sprintf("mercado: el BCE no tiene %s en el catalogo", moneda), call. = FALSE)
  .mercado_params_de("ecb", f$codigo[1])
}
