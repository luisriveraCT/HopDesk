# =============================================================================
# tests/test_prime_pasado.R -- PRIME paso 1 (tablas/tareas/PRIME_pasado_paso1.md)
# Luis: "the past of PRIME comes from the published figure, except the closed
# records that used the rate". Pasivos reads PRIME from the shared series
# hd-admin/mercado/series/prime.rds; the client's rows stay only as fallback.
#   1  the reader: a past period takes the series' figure of its date, not
#      the capture; today's is the latest figure
#   2  a frozen client row still wins
#   3  a series that cannot be read: the client's rows (never 0 nor NA when
#      there are rows), one log line, no retry before FORECASTING_SERIE_REINTENTO_SEG
#   4  an absent (empty) series: the client's rows, as before
#   5  a date before the series' first figure keeps the client's rows; with no
#      rows, the first figure
#   6  SOFR and TIIE28 ignore the series
#   7  the engine: the period rate of a PRIME liability = series + spread
#   8  the daily refresh adds the missing days to an EXISTING series only;
#      a series is never born from a refresh; a failure is FALSE
#   9  mutants: without the series step (1 fails); without "only an existing
#      series" (8.2 fails)
# In-memory S3 (tests/helpers/s3_memoria.R through the Pasivos harness).
# =============================================================================
cat("=== test_prime_pasado ===\n\n")
source("tests/helpers/pasivos_arnes.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R", "R/catalogo_mercado.R", "R/mercado_series.R"))
  suppressMessages(source(f))
.extract_fn("R/mercado_datos.R", ".mercado_series_al_dia")
iniciales_vigentes <- function(df, tabla, client_id) df
pass <- 0L; fail <- 0L
ok <- function(label, cond) {
  r <- tryCatch(isTRUE(cond), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { pass <<- pass + 1L; cat("  PASS ", label, "\n") } else { fail <<- fail + 1L; cat("  FAIL ", label, "\n") }
}
q <- function(expr) suppressWarnings(suppressMessages(expr))
D <- function(...) as.Date(c(...))

fila <- function(metric, fecha, value, frozen = FALSE) tibble::tibble(metric = metric, fecha = as.Date(fecha), value = value,
  source_method = "wizard_save", is_frozen = frozen, updated_by = "t", updated_at = Sys.time())
EST <- fila("prime", "2025-06-15", 7.50)
load_pasivos_estimates <- function(client_id = NULL) EST
SERIE <- data.frame(fecha = D("2025-01-02", "2025-09-18", "2025-12-11", "2026-09-17", "2026-12-10"),
                    valor = c(7.50, 7.25, 6.75, 7.00, 7.25), fuente = "fred", obtenido_en = "2026-12-23T18:00:00Z")
llave <- function() .s3_key(mercado_serie_llave("prime"), client_id = .HD_ADMIN_CID)
sembrar_serie <- function(s) {
  rm(list = ls(.MERCADO_SERIES), envir = .MERCADO_SERIES); rm(list = ls(.FORECASTING_SERIE), envir = .FORECASTING_SERIE)
  if (is.null(s)) suppressWarnings(rm(list = llave(), envir = .mem)) else assign(llave(), s, envir = .mem)
}
est <- function(fecha, metric = "prime") forecasting_get_estimate(metric, as.Date(fecha), client_id = "acme")

cat("== 1. La lectura sale de la serie ==\n")
s3_memoria_reset(); sembrar_serie(SERIE)
ok("1.1 un periodo pasado toma el dato de su fecha (2026-03-01 -> 6.75), no la captura 7.50", identical(q(est("2026-03-01")), 6.75))
ok("1.2 el dia exacto de un cambio (2026-09-17 -> 7.00)", identical(q(est("2026-09-17")), 7.00))
ok("1.3 hoy: el dato mas reciente (7.25)", identical(q(est("2026-12-24")), 7.25))
ok("1.4 a futuro: el dato mas reciente", identical(q(est("2028-01-01")), 7.25))

cat("== 2. La congelada manda ==\n")
EST <- dplyr::bind_rows(fila("prime", "2025-06-15", 7.50), fila("prime", "2026-01-01", 8.00, frozen = TRUE))
ok("2.1 con una fila congelada del cliente, sale la congelada", identical(q(est("2026-03-01")), 8.00))
EST <- fila("prime", "2025-06-15", 7.50)

cat("== 3. Una serie que no se puede leer ==\n")
sembrar_serie(SERIE)
leidas <- 0L
mercado_serie_real <- mercado_serie
mercado_serie <- function(...) { leidas <<- leidas + 1L; stop("mercado: no se pudo leer la serie prime") }
msgs <- character()
v <- withCallingHandlers(vapply(1:50, function(i) est("2026-03-01"), numeric(1)),
                         message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
ok("3.1 cae a las filas del cliente: 7.50, nunca 0 ni NA", all(v == 7.50))
ok("3.2 una sola linea en el log en 50 consultas", sum(grepl("prime: serie de mercado lectura_fallida", msgs, fixed = TRUE)) == 1L)
ok("3.3 no reintenta en cada consulta (1 lectura en 50)", identical(leidas, 1L))
assign("falla_prime", as.numeric(Sys.time()) - FORECASTING_SERIE_REINTENTO_SEG - 1, envir = .FORECASTING_SERIE)
mercado_serie <- mercado_serie_real
msgs <- character()
v2 <- withCallingHandlers(est("2026-03-01"), message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
ok("3.4 pasado el tiempo de reintento vuelve a leer y usa la serie (6.75)", identical(v2, 6.75))
ok("3.5 y lo dice una vez: de vuelta", sum(grepl("de vuelta", msgs, fixed = TRUE)) == 1L)

cat("== 4. Sin serie (prod hoy) ==\n")
sembrar_serie(NULL)
ok("4.1 sin archivo: las filas del cliente, como antes (7.50)", identical(q(est("2026-03-01")), 7.50))
EST <- fila("sofr", "2025-06-15", 4.3)
ok("4.2 sin archivo y sin filas prime: NA, como antes", is.na(q(est("2026-03-01"))))
EST <- fila("prime", "2025-06-15", 7.50)

cat("== 5. Antes del primer dato de la serie ==\n")
sembrar_serie(SERIE[SERIE$fecha >= D("2026-12-10"), ])       # a series born days ago
ok("5.1 una fecha anterior al primer dato conserva las filas del cliente (7.50)", identical(q(est("2026-03-01")), 7.50))
ok("5.2 desde el primer dato, la serie (7.25)", identical(q(est("2026-12-20")), 7.25))
EST <- fila("sofr", "2025-06-15", 4.3)
ok("5.3 sin filas del cliente, el primer dato de la serie", identical(q(est("2026-03-01")), 7.25))
EST <- fila("prime", "2025-06-15", 7.50)

cat("== 6. SOFR y TIIE28 no cambian ==\n")
sembrar_serie(SERIE)
EST <- dplyr::bind_rows(fila("prime", "2025-06-15", 7.50), fila("sofr", "2025-06-15", 4.30), fila("tiie28", "2025-06-15", 9.10))
ok("6.1 sofr sale de las filas del cliente", identical(q(est("2026-03-01", "sofr")), 4.30))
ok("6.2 tiie28 sale de las filas del cliente", identical(q(est("2026-03-01", "tiie28")), 9.10))
EST <- fila("prime", "2025-06-15", 7.50)

cat("== 7. El motor ==\n")
sembrar_serie(SERIE)
d <- list(categoria = "financiero", flavor = "credito_simple", nombre = "P", empresa = "NG", parte = "Banco US",
          moneda_pago = "USD", principal_original = 1e6, tasa_tipo = "variable_prime", tasa_actual = 7.5, tasa_spread = 200,
          plazo_meses = 36L, frecuencia_pago = "mensual", dia_pago = 15L, fecha_inicio = D("2025-06-15"),
          metodo_amortizacion = "francesa", periodo_gracia = 0L)
L <- q(pasivos_wizard_draft_to_liability(d, mode = "create", user = "x")); L$id <- "L1"
s <- q(pasivos_generate_schedule(L, today = D("2026-12-24"), client_id = "acme"))
anual <- function(f) { p <- s[as.Date(s$fecha) == as.Date(f), ]; 100 * (p$tasa_periodo / 100) * 360 / p$dias }
ok("7.1 el pago de 2026-03-15 usa PRIME 6.75 + 2 = 8.75 (antes, la captura: 9.50)", isTRUE(all.equal(anual("2026-03-15"), 8.75, tolerance = 1e-6)))
ok("7.2 el de 2025-08-15 usa 7.50 + 2 = 9.50", isTRUE(all.equal(anual("2025-08-15"), 9.50, tolerance = 1e-6)))
ok("7.3 la tasa vigente hoy es 7.25 + 2", isTRUE(all.equal(q(pasivos_tasa_variable_vigente(L, D("2026-12-24"), client_id = "acme"))$nominal, 9.25)))

cat("== 8. La descarga diaria agrega a la serie que ya existe ==\n")
tasas <- data.frame(fecha = D("2026-12-10", "2026-12-11", "2026-12-14", "2026-12-14"), metric_id = c("prime", "prime", "prime", "sofr"),
                    valor = c(7.25, 7.25, 7.25, 3.9), fuente = "fred", obtenido_en = "2026-12-24T12:00:00Z")
sembrar_serie(SERIE)
r8 <- q(.mercado_series_al_dia(tasas))
t8 <- get(llave(), envir = .mem)
ok("8.1 agrega solo los dias que faltan (12-11 y 12-14), ninguno de sofr", identical(r8, c(serie_prime = TRUE)) && nrow(t8) == 7L &&
     all(D("2026-12-11", "2026-12-14") %in% as.Date(t8$fecha)) && t8$valor[as.Date(t8$fecha) == D("2026-12-10")] == 7.25)
sembrar_serie(NULL)
r8b <- q(.mercado_series_al_dia(tasas))
ok("8.2 sin serie no la crea (la historia la carga mercado_carga_inicial.R)", identical(r8b, c(serie_prime = TRUE)) &&
     !exists(llave(), envir = .mem, inherits = FALSE))
mercado_serie <- function(...) stop("no se pudo leer")
r8c <- q(.mercado_series_al_dia(tasas))
mercado_serie <- mercado_serie_real
ok("8.3 una lectura fallida: FALSE y no escribe", identical(r8c, c(serie_prime = FALSE)) && !exists(llave(), envir = .mem, inherits = FALSE))
ok("8.4 sin filas de tasas: nada", identical(q(.mercado_series_al_dia(tasas[0, ])), logical()))

cat("== 9. Mutantes ==\n")
mutar <- function(fn, de, a) {
  txt <- paste(deparse(get(fn), width.cutoff = 500L), collapse = "\n")
  nuevo <- sub(de, a, txt, fixed = TRUE)
  if (identical(nuevo, txt)) return(NULL)
  eval(parse(text = nuevo))
}
real <- forecasting_get_estimate
m1 <- mutar("forecasting_get_estimate", "s <- .forecasting_serie(metric)", "s <- NULL")
sembrar_serie(SERIE)
if (!is.null(m1)) forecasting_get_estimate <- m1
ok("9.1 mutante sin la serie: 1.1 fallaria (sale la captura)", !is.null(m1) && !identical(q(est("2026-03-01")), 6.75))
forecasting_get_estimate <- real
real8 <- .mercado_series_al_dia
m2 <- mutar(".mercado_series_al_dia", "if (nrow(mercado_serie(id))) ", "")
sembrar_serie(NULL)
if (!is.null(m2)) .mercado_series_al_dia <- m2
invisible(q(.mercado_series_al_dia(tasas)))
ok("9.2 mutante sin 'solo una serie que existe': 8.2 fallaria (la crea)", !is.null(m2) && exists(llave(), envir = .mem, inherits = FALSE))
.mercado_series_al_dia <- real8
sembrar_serie(SERIE)
ok("9.3 de vuelta el codigo real", identical(q(est("2026-03-01")), 6.75))

cat(sprintf("\ntest_prime_pasado: %d PASS / %d FAIL\n", pass, fail))
if (fail > 0) quit(status = 1)
