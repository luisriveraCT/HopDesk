# =============================================================================
# tests/test_t63_prime.R
# T63: "Variable PRIME" (US Prime Rate, FRED series DPRIME), the same way as
# SOFR: the wizard offers it, the validator accepts it, the rate is fetched
# from FRED with series_id=DPRIME, and the engine asks Forecasting for metric
# "prime" -- falling back to tasa_actual + spread when Forecasting has none.
# FRED is never called: httr::GET is mocked inside this process only.
# Run from the repo root:  Rscript tests/test_t63_prime.R
# =============================================================================
library(testthat)
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble); library(lubridate); library(uuid) })
`%||%` <- function(a, b) if (!is.null(a) && !all(is.na(a))) a else b
source("R/persistence.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R",
            "R/pasivos_capabilities.R", "R/pasivos_audit.R", "R/forecasting_resolve.R",
            "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_observers.R",
            "R/pasivos_wizard_validate.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/monedas.R", "R/zona.R", "R/hd_columnas.R", "R/hd_table.R", "R/pasivos_wizard_module.R",
            "R/pasivos_wizard_steps.R", "R/pasivos_rates.R"))
  suppressMessages(source(f))
source("tests/helpers/hd_numero.R")   # T66: hd_numero_input()

credito <- list(categoria = "financiero", flavor = "credito_simple", nombre = "Crédito", empresa = "NTS",
                parte = "Banco", moneda_pago = "USD", principal_original = 120000, saldo_capital = NA_real_,
                tasa_tipo = "variable_prime", tasa_actual = 7.5, tasa_spread = 200, fecha_inicio = Sys.Date(),
                plazo_meses = 12L, frecuencia_pago = "mensual", dia_pago = 15L, periodo_gracia = 0L,
                metodo_amortizacion = "francesa")

# T76d: what used to be one test_that, split in four with their own names and
# the same expectations, so the CI's public annotation (test names only) says
# which one fails on Linux. httr::GET is mocked for the calling test; the URL
# it was asked for lands in the returned environment's $url.
# T76g: shaped like a real httr response -- its url, and headers that are
# case-insensitive (httr::insensitive(), as httr builds them). A plain list
# with `content-type` left httr::content() without the type ("Content-Type"
# is looked up with that case), and httr 1.4.9 (the CI's runner) then failed
# on the mocked response; 1.4.7 (the laptop) passed. Real responses always
# carry both, so the app's own calls never met this.
.respuesta_simulada <- function(url, json)
  structure(list(url = url, status_code = 200L, content = charToRaw(json),
                 headers = httr::insensitive(list(`content-type` = "application/json"))),
            class = "response")
con_fred_simulado <- function(env = parent.frame()) {
  pedida <- new.env()
  json <- '{"observations":[{"date":"2026-11-18","value":"7.50"},{"date":"2026-11-17","value":"7.50"},{"date":"2026-11-14","value":"."}]}'
  local_mocked_bindings(GET = function(url, ...) { pedida$url <- url
    .respuesta_simulada(url, json) }, .package = "httr", .env = env)
  pedida
}

test_that("FRED: .fetch_prime() pide la serie DPRIME", {
  pedida <- con_fred_simulado()
  r <- .fetch_prime(api_key = "k")
  expect_true(grepl("series_id=DPRIME", pedida$url, fixed = TRUE))
})

# T76e: on the CI (Linux) this check failed while "sin error" passed: there
# are valid observations, but not these. One test_that per property, so the
# public annotation (test names only, never values) says which one breaks.
# The first ones look at the steps .fetch_fred_tasa() takes with the mocked
# response, before the function itself.
JSON_FRED <- '{"observations":[{"date":"2026-11-18","value":"7.50"},{"date":"2026-11-17","value":"7.50"},{"date":"2026-11-14","value":"."}]}'
respuesta_fred <- function()
  .respuesta_simulada("https://api.stlouisfed.org/fred/series/observations?series_id=DPRIME", JSON_FRED)

# T76f: on the CI (Linux) this step ERRORS. Its message goes into the test's
# NAME (the public annotation carries names only): class and the first ~200
# characters. Approved by the Coordinador for THIS synthetic call only (no one's
# data). " :: ", not " — ": the annotation cuts what follows an em dash.
diag_content <- tryCatch(list(ok = TRUE, valor = httr::content(respuesta_fred(), as = "text", encoding = "UTF-8")),
                         error = function(e) list(ok = FALSE, clase = class(e)[1],
                                                  msg = substr(gsub("[\r\n%]+", " ", conditionMessage(e)), 1, 200)))
if (isTRUE(diag_content$ok)) {
  test_that("FRED paso: httr::content() devuelve el JSON simulado tal cual", {
    expect_identical(diag_content$valor, JSON_FRED)
  })
} else {
  test_that(paste0("FRED paso: httr::content() falla :: ", diag_content$clase, " :: ", diag_content$msg), {
    fail("httr::content() raised an error on the mocked response")
  })
}
test_that("FRED paso: rawToChar del contenido simulado da el JSON", {
  expect_identical(rawToChar(respuesta_fred()$content), JSON_FRED)
})
test_that("FRED paso: iconv a UTF-8 deja el JSON igual", {
  expect_identical(iconv(rawToChar(respuesta_fred()$content), from = "UTF-8", to = "UTF-8"), JSON_FRED)
})
test_that("FRED paso: jsonlite lee 3 observaciones como data frame", {
  obs <- jsonlite::fromJSON(JSON_FRED, simplifyDataFrame = TRUE)$observations
  expect_true(is.data.frame(obs)); expect_identical(nrow(obs), 3L)
})
test_that("FRED paso: las fechas del JSON se leen como Date sin NA", {
  obs <- jsonlite::fromJSON(JSON_FRED, simplifyDataFrame = TRUE)$observations
  expect_false(anyNA(as.Date(obs$date)))
})
test_that("FRED paso: los valores '7.50' se leen como número 7.5", {
  obs <- jsonlite::fromJSON(JSON_FRED, simplifyDataFrame = TRUE)$observations
  expect_identical(suppressWarnings(as.numeric(obs$value))[1:2], c(7.5, 7.5))
})
test_that("FRED: today no es NA", {
  con_fred_simulado(); expect_false(is.na(.fetch_prime(api_key = "k")$today))
})
test_that("FRED: today es numérico", {
  con_fred_simulado(); expect_true(is.numeric(.fetch_prime(api_key = "k")$today))
})
test_that("FRED: today vale 7.5", {
  con_fred_simulado(); expect_identical(.fetch_prime(api_key = "k")$today, 7.5)
})
test_that("FRED: date_today es Date y no es NA", {
  con_fred_simulado(); d <- .fetch_prime(api_key = "k")$date_today
  expect_s3_class(d, "Date"); expect_false(is.na(d))
})
test_that("FRED: date_today es la observación más reciente (2026-11-18)", {
  con_fred_simulado(); expect_identical(.fetch_prime(api_key = "k")$date_today, as.Date("2026-11-18"))
})
test_that("FRED: date_yesterday es la anterior (2026-11-17)", {
  con_fred_simulado(); expect_identical(.fetch_prime(api_key = "k")$date_yesterday, as.Date("2026-11-17"))
})

test_that("FRED: sin error con una respuesta válida, y SOFR pide su propia serie", {
  pedida <- con_fred_simulado()
  r <- .fetch_prime(api_key = "k")
  expect_null(r$error)
  r2 <- .fetch_sofr(api_key = "k")                     # SOFR still asks for its own series
  expect_true(grepl("series_id=SOFR&", pedida$url, fixed = TRUE))
})

test_that("FRED: sin API key avisa que no está configurado", {
  expect_identical(.fetch_prime(api_key = "")$error, tr("tablas.pasivos.pasos.ref.err.sin_llave", llave = "FRED_API_KEY", idioma = "es"))
})

test_that("el asistente ofrece 'Variable PRIME' y el validador la acepta", {
  ui <- paste(as.character(pasivos_step_ui_terminos(list(categoria = "financiero", tasa_tipo = "variable_prime"), list())),
              collapse = "")
  expect_true(grepl('value="variable_prime"', ui, fixed = TRUE)); expect_true(grepl("Variable PRIME", ui, fixed = TRUE))
  v <- pasivos_wizard_validate_terminos(c(credito, list(principal_original = 120000)))
  expect_null(v$errors$tasa_tipo)
})

test_that("el motor pide la métrica 'prime' a Forecasting, y sin ella usa tasa_actual + margen", {
  pedidas <- character()
  assign("forecasting_get_estimate", function(metric, fecha, ...) { pedidas <<- c(pedidas, metric); 8 }, envir = globalenv())
  s_fc <- pasivos_generate_schedule(credito)
  expect_true(all(pedidas == "prime") && length(pedidas) > 0)
  assign("forecasting_get_estimate", function(metric, fecha, ...) NA_real_, envir = globalenv())
  s_na <- suppressWarnings(pasivos_generate_schedule(credito))
  # Without the index: tasa_actual + 200 bps = 9.5 % nominal annual, Act/360
  # with the period's real days (tasas variables, 2026-11-21: it used to be
  # taken as an effective rate, the same as a fixed one).
  dias1 <- as.numeric(s_na$fecha[1] - as.Date(credito$fecha_inicio))
  expect_equal(s_na$interes[1], 120000 * 0.095 * dias1 / 360, tolerance = 1e-6)
  dias2 <- as.numeric(s_na$fecha[2] - s_na$fecha[1])
  expect_equal(s_na$interes[2], s_na$saldo_post[1] * 0.095 * dias2 / 360, tolerance = 1e-6)
  expect_true(s_fc$interes[1] > s_na$interes[1])            # 8 % + 200 bps > 7.5 % + 200 bps
})
