# =============================================================================
# tests/test_catalogo_mercado.R
# Forecasting phase 1: R/catalogo_mercado.R is the one list of the public
# market series.
#   1  what is derived from it is IDENTICAL to the literals it replaced
#      (master d3f7f5b8): FX_FIX_SERIE, FX_DIVISAS_SERIES, every fetch_params
#      of the forecasting seed, and the ECB key of every currency the market
#      refresh asks for
#   2  guardian: no series code is written anywhere else in R/ (string
#      constants, comments do not count), but the known copies of phase 5
#   3  every row is complete: a known source, unit, calendar, max_dias > 0,
#      a start date; the seed's metrics and the countries' rates are in it
#   4  a series it lacks stop()s, never a guessed code
#
# Run from project root:  Rscript tests/test_catalogo_mercado.R
# =============================================================================
cat("=== test_mercado_catalogo ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
suppressPackageStartupMessages({ library(tibble) })
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/monedas.R", "R/zona.R", "R/policy_engine.R", "R/mercado.R",
            "R/fx_banxico.R", "R/forecasting_metric_registry.R", "R/forecasting_source_ecb.R", "R/mercado_datos.R"))
  suppressMessages(sys.source(f, envir = globalenv()))

cat("== 1. Lo derivado es identico a los literales de d3f7f5b8 ==\n")
ok("1.1 FX_FIX_SERIE", identical(FX_FIX_SERIE, "SF43718"))
ok("1.2 FX_DIVISAS_SERIES (valores, nombres y orden)",
   identical(FX_DIVISAS_SERIES, c(USD = "SF46405", EUR = "SF46410", GBP = "SF46407",
                                  JPY = "SF46406", CNY = "SF290383", CAD = "SF60632")))
ANTES <- list(
  usd_mxn   = list(serie = "SF43718"),
  tiie28    = list(serie = "SF43783"),
  tiie91    = list(serie = "SF43878"),
  tiie182   = list(serie = "SF111916"),
  inpc      = list(serie = "SP1"),
  udis      = list(serie = "SP68257"),
  sofr      = list(serie = "SOFR", tipo = "secured", tasa = "sofr"),
  prime     = list(serie = "DPRIME"),
  eur_usd   = list(flujo = "EXR", llave = "D.USD.EUR.SP00.A"),
  eur_mxn   = list(serie = "SF46410"),
  gbp_usd   = list(flujo = "EXR", llave = "D.USD.EUR.SP00.A", divide = "D.GBP.EUR.SP00.A"),
  gbp_mxn   = list(serie = "SF46407"),
  jpy_mxn   = list(serie = "SF46406"),
  cad_mxn   = list(serie = "SF60632"),
  fed_funds = list(serie = "EFFR", tipo = "unsecured", tasa = "effr"),
  estr      = list(flujo = "EST", llave = "B.EU000A2X2A25.WT"),
  cetes28   = list(serie = "SF43936"))
sem <- .seed_forecasting_metrics()
ok("1.3 la semilla: las mismas 17 metricas en el mismo orden", identical(sem$metric_id, names(ANTES)))
dif <- names(ANTES)[!vapply(seq_along(ANTES), function(i) identical(sem$fetch_params[[i]], ANTES[[i]]), logical(1))]
ok("1.4 la semilla: cada fetch_params identico (llaves, orden y valores)", !length(dif),
   paste("distintas:", paste(dif, collapse = ", ")))
monedas <- .mercado_bce_monedas()
llave_antes <- function(m) list(flujo = "EXR", llave = sprintf("D.%s.%s.SP00.A", m, "EUR"))
ok("1.5 el BCE: la llave de cada moneda del refresco, identica",
   length(monedas) >= 5L && all(vapply(monedas, function(m) identical(mercado_bce_llave(m), llave_antes(m)), logical(1))),
   paste(monedas, collapse = ","))
# sofr changes on purpose (2026-12-23, licence): the New York Fed first, FRED as
# the fallback, like fed_funds. Everything else of the seed as it was.
ok("1.6 el resto de la semilla no cambia (etiqueta, fuente y metodo de gbp_usd); sofr: la Fed de NY y de respaldo FRED",
   identical(sem$primary_source_id[sem$metric_id == "sofr"], "nyfed") &&
   identical(unlist(sem$fallback_source_ids[sem$metric_id == "sofr"]), "fred") &&
   identical(mercado_filas("sofr")$fuente, c("nyfed", "fred")) &&
   identical(sem$default_method_id[sem$metric_id == "gbp_usd"], "yesterday_spot") &&
   identical(sem$label[sem$metric_id == "estr"], "€STR"))

cat("== 2. Guardiana: ningun codigo de serie fuera del catalogo ==\n")
# The shapes of the codes: Banxico SIE (SF/SP + digits), the ECB (a key ending
# in SP00.A, or the EST key), FRED's DPRIME. SOFR and EFFR are also labels
# on screen, so their FRED codes are checked through the catalog only.
ES_CODIGO <- "(^|[^A-Za-z0-9])S[FP][0-9]{1,6}([^0-9]|$)|SP00\\.A|EU000A2X2A25|^DPRIME$"
# Known copies, each removed in phase 5 (Pasivos reads the shared store):
# pasivos_rates.R's own Banxico/FRED client (R1 of FORECAST_datos_paso0) and
# the wizard's request for PRIME/SOFR.
CONOCIDAS <- c("R/pasivos_rates.R", "R/pasivos_wizard_module.R")
cadenas <- function(f) {
  pd <- tryCatch(utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8")), error = function(e) NULL)
  if (is.null(pd)) return(character())
  s <- pd$text[pd$token == "STR_CONST"]
  gsub("^[\"']|[\"']$", "", s)
}
hallazgos <- character()
for (f in setdiff(list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE), "R/catalogo_mercado.R")) {
  s <- cadenas(f)
  h <- unique(s[grepl(ES_CODIGO, s)])
  if (length(h) && !f %in% CONOCIDAS) hallazgos <- c(hallazgos, paste0(f, ": ", paste(h, collapse = ", ")))
}
ok("2.1 ningun archivo de R/ escribe un codigo de serie (salvo las copias conocidas)", !length(hallazgos),
   paste(hallazgos, collapse = " | "))
ok("2.2 las copias conocidas siguen ahi (si una se va, sale de la lista)",
   all(vapply(CONOCIDAS, function(f) any(grepl(ES_CODIGO, cadenas(f))), logical(1))))
ok("2.3 la guardiana ve un codigo plantado en un archivo (contraprueba)", {
  tf <- tempfile(fileext = ".R"); writeLines('x <- c(a = "SF46410", b = sprintf("D.%s.EUR.SP00.A", "USD"))', tf)
  s <- cadenas(tf); unlink(tf); sum(grepl(ES_CODIGO, s)) == 2L
})
ok("2.4 y no ve uno en un comentario", {
  tf <- tempfile(fileext = ".R"); writeLines('# serie "SF43718"\nx <- 1', tf)
  s <- cadenas(tf); unlink(tf); !any(grepl(ES_CODIGO, s))
})

cat("== 3. Cada renglon completo ==\n")
C <- MERCADO_CATALOGO
ok("3.1 columnas", identical(names(C), c("id", "fuente", "prioridad", "codigo", "grupo", "moneda", "unidad",
                                         "frecuencia", "calendario", "max_dias", "desde")))
ok("3.2 fuente conocida, calendario MX/US/EU, max_dias > 0, desde con fecha",
   all(C$fuente %in% c("banxico", "fred", "ecb", "nyfed", "bm")) && all(C$calendario %in% c("MX", "US", "EU")) &&
   all(!is.na(C$max_dias) & C$max_dias > 0L) && all(!is.na(C$desde)) && all(nzchar(C$unidad)) &&
   all(C$frecuencia %in% c("diaria", "semanal", "mensual")))
ok("3.3 una sola fila por (serie, fuente) y una sola primaria por serie",
   !anyDuplicated(paste(C$id, C$fuente)) && all(tapply(C$prioridad == 1L, C$id, sum) == 1L))
ok("3.4 el codigo tiene la forma de su fuente",
   all(grepl("^S[FP][0-9]+$", C$codigo[C$fuente == "banxico"])) &&
   all(grepl("^[A-Z]+/[A-Z0-9.]+$", C$codigo[C$fuente == "ecb"])) &&
   all(grepl("^[a-z]+/[a-z]+$", C$codigo[C$fuente == "nyfed"])) &&
   all(grepl("^[A-Z][A-Z0-9]*$", C$codigo[C$fuente == "fred"])) &&
   all(grepl("^[A-Z][A-Za-z ,.]+$", C$codigo[C$fuente == "bm"])))
ok("3.5 los tipos de cambio llevan moneda; las tasas no",
   all(!is.na(C$moneda[C$grupo %in% c("fix", "divisas", "bce")])) && all(is.na(C$moneda[C$grupo %in% c("tasa", "inflacion")])))
ok("3.6 cada tasa de cada pais (MERCADO_PAISES) esta en el catalogo",
   all(unique(unlist(lapply(MERCADO_PAISES, `[[`, "tasas"))) %in% C$id))
tope_cuadro <- function(id) if (id %in% names(MERCADO_MAX_DIAS_TASA)) MERCADO_MAX_DIAS_TASA[[id]] else MERCADO_MAX_DIAS
# What Panorama shows: its exchange rates and the rates of every market. The
# rest of the catalog (the preloaded list) is not on that card: its own caps.
en_panorama <- C$grupo %in% c("fix", "divisas", "bce") | C$id %in% unique(unlist(lapply(MERCADO_PAISES, `[[`, "tasas")))
ok("3.7 el tope del catalogo es el del cuadro Tasas: cetes28 7 y prime 27 (MERCADO_MAX_DIAS_TASA); las demas diarias de Panorama MERCADO_MAX_DIAS",
   C$max_dias[C$id == "cetes28"] == 7L && all(C$max_dias[C$id == "prime"] == 27L) &&
   all(vapply(which(en_panorama & (C$frecuencia == "diaria" | C$id %in% names(MERCADO_MAX_DIAS_TASA))),
              function(i) C$max_dias[i] == tope_cuadro(C$id[i]), logical(1))))
ok("3.7b la lista precargada lleva el tope medido (scripts/mercado_retraso.R, 2024-12 a 2026-12): energia diaria 9, gasolina 6, Tesoro 4, indice del dolar 7",
   all(C$max_dias[C$id %in% c("wti", "brent", "henry_hub", "turbosina")] == 9L) && C$max_dias[C$id == "gasolina"] == 6L &&
   all(C$max_dias[C$id %in% c("tesoro_2a", "tesoro_10a")] == 4L) && C$max_dias[C$id == "dolar_indice"] == 7L &&
   !any(en_panorama[C$id %in% c("wti", "brent", "henry_hub", "turbosina", "gasolina", "tesoro_2a", "tesoro_10a", "dolar_indice")]))

ok("3.8 el catalogo se carga antes que quien lo usa al cargarse, tambien en orden alfabetico (cargar_r)", {
  o <- sort(c("catalogo_mercado.R", list.files("R", pattern = "^(fx_|forecasting_|mercado)")), method = "radix")
  identical(o[1], "catalogo_mercado.R")
})

ok("3.9 la lista precargada (YAHOO_paso0): cuatro monedas mas del BCE, energia, Tesoro e indice del dolar, todas de FRED o del BCE", {
  bce <- C[C$grupo == "bce", ]
  esperadas <- c(wti = "energia", brent = "energia", henry_hub = "energia", turbosina = "energia", gasolina = "energia",
                 tesoro_2a = "tasa", tesoro_10a = "tasa", dolar_indice = "indice")
  f <- C[match(names(esperadas), C$id), ]
  all(c("CHF", "BRL", "KRW", "INR") %in% bce$moneda) && identical(unname(f$grupo), unname(esperadas)) &&
    all(f$fuente == "fred") && all(f$calendario == "US") && all(is.na(f$moneda)) &&
    identical(f$frecuencia[f$id == "gasolina"], "semanal")
})
ok("3.11 los metales: seis series mensuales del Banco Mundial (bm), tope 45, y su clave es la columna del archivo", {
  f <- C[C$fuente == "bm", ]
  setequal(f$id, c("oro", "plata", "platino", "cobre", "aluminio", "mineral_hierro")) && all(f$grupo == "metales") &&
    all(f$frecuencia == "mensual") && all(f$max_dias == 45L) &&
    identical(.mercado_params_de("bm", "Iron ore, cfr spot"), list(serie = "Iron ore, cfr spot")) &&
    identical(mercado_fetch_params("oro"), list(serie = "Gold"))
})
ok("3.10 ninguna fila nombra a Yahoo", !any(grepl("yahoo", unlist(C), ignore.case = TRUE)))

cat("== 4. Lo que no esta, se detiene ==\n")
ok("4.1 una serie que no existe", inherits(tryCatch(mercado_codigo("no_existe"), error = function(e) e), "error"))
ok("4.2 una fuente que la serie no tiene", inherits(tryCatch(mercado_codigo("tiie28", "fred"), error = function(e) e), "error"))
ok("4.3 una moneda que el BCE no tiene en el catalogo", inherits(tryCatch(mercado_bce_llave("ZAR"), error = function(e) e), "error"))
ok("4.4 el refresco del BCE: esa moneda cuenta como falla, no detiene lo demas", {
  orig <- .mercado_bce_monedas; o2 <- .fcs_ecb_serie
  assign(".mercado_bce_monedas", function() c("USD", "ZAR"), envir = globalenv())
  assign(".fcs_ecb_serie", function(flujo, llave, a, b) list(status = "ok", datos = data.frame(fecha = as.Date("2026-12-01"), valor = 1.1)),
         envir = globalenv())
  r <- .mercado_bajar_bce(as.Date("2026-12-02"), "x")
  assign(".mercado_bce_monedas", orig, envir = globalenv()); assign(".fcs_ecb_serie", o2, envir = globalenv())
  identical(r$fallas, "bce:ZAR") && identical(unique(r$filas$moneda), "USD")
})

cat(sprintf("\n=== %d PASS, %d FAIL ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
