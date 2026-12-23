# =============================================================================
# tests/test_mercado_series.R
# Forecasting phase 1: the shared store of the market series
# (R/mercado_series.R), hd-admin/mercado/series/<id>.rds. In-memory S3.
#   1  adding: only the dates it lacks; a saved date is never overwritten;
#      nothing new, nothing written; another session writing in between
#      loses nothing (If-Match)
#   2  reading is strict: a failed read stop()s (never an empty table) and
#      adding after it writes nothing; an absent file is an empty table; a
#      series the catalog lacks stop()s
#   3  the 10-minute memo; a write by this process is read at once
#   4  mercado_valor(): spot and dia_anterior (weekend, a holiday of the
#      series' own calendar), too old (max_dias) is NULL, nothing before
#   5  mercado_valor_par(): USD/MXN is the FIX, EUR/MXN with base MXN is
#      Banxico's, EUR/USD and GBP/USD come from the ECB (crossed)
#   6  nothing visible: no screen reads the store in phase 1
#
# Run from project root:  Rscript tests/test_mercado_series.R
# =============================================================================
cat("=== test_mercado_series ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
suppressPackageStartupMessages({ library(shiny) })
source("tests/helpers/s3_memoria.R")
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/monedas.R", "R/zona.R", "R/policy_engine.R", "R/mercado.R",
            "R/fx_banxico.R", "R/forecasting_metric_registry.R", "R/mercado_datos.R", "R/mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
mercado_inhabiles_poner(NULL)
q <- function(expr) suppressWarnings(suppressMessages(expr))
D <- function(...) as.Date(c(...))
filas <- function(fechas, valores, fuente = "banxico") data.frame(fecha = D(fechas), valor = valores, fuente = fuente,
                                                                  obtenido_en = "2026-12-23T18:00:00Z")
FULL <- function(id) .s3_key(mercado_serie_llave(id), client_id = .HD_ADMIN_CID)
lee <- function(id) get0(FULL(id), envir = .mem, inherits = FALSE)
olvidar <- function() rm(list = ls(.MERCADO_SERIES), envir = .MERCADO_SERIES)
T0 <- as.POSIXct("2026-12-23 18:00", tz = "UTC")

cat("== 1. Agregar ==\n")
s3_memoria_reset(); olvidar()
n1 <- q(mercado_serie_agregar("tiie28", filas(c("2026-12-01", "2026-12-02"), c(7.10, 7.12))))
ok("1.1 vacio: crea el archivo con las 2 fechas", identical(n1, 2L) && nrow(lee("tiie28")) == 2L &&
     identical(FULL("tiie28"), "hd-admin/mercado/series/tiie28.rds"))
n2 <- q(mercado_serie_agregar("tiie28", filas(c("2026-12-02", "2026-12-03"), c(9.99, 7.15))))
t <- lee("tiie28")
ok("1.2 solo agrega la fecha que falta", identical(n2, 1L) && nrow(t) == 3L)
ok("1.3 una fecha guardada no se pisa (12-02 sigue en 7.12)", t$valor[t$fecha == D("2026-12-02")] == 7.12)
e0 <- .mem_escrituras
n3 <- q(mercado_serie_agregar("tiie28", filas("2026-12-01", 7.10)))
ok("1.4 nada nuevo: no escribe", identical(n3, 0L) && .mem_escrituras == e0)
ok("1.5 filas inservibles (sin fecha, sin valor) no entran", {
  n <- q(mercado_serie_agregar("tiie28", data.frame(fecha = c(NA, "2026-12-04"), valor = c(7.2, NA), fuente = "banxico",
                                                    obtenido_en = "x")))
  identical(n, 0L) && nrow(lee("tiie28")) == 3L
})
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, FULL("tiie28")) && !otro_hecho) {
  otro_hecho <<- TRUE
  s3_memoria_escribir_otro(object, rbind(lee("tiie28"), filas("2026-12-05", 7.30)))
}
r <- tryCatch(q(mercado_serie_agregar("tiie28", filas("2026-12-04", 7.20))), error = function(e) e)
.mem_antes_de_escribir <- NULL
t <- lee("tiie28")
ok("1.6 otra sesion escribe en medio: quedan las dos fechas nuevas (If-Match)", otro_hecho && !inherits(r, "error") &&
     all(D("2026-12-04", "2026-12-05") %in% t$fecha) && nrow(t) == 5L)
ok("1.7 una serie que el catalogo no tiene se detiene y no escribe", {
  e0 <- .mem_escrituras
  inherits(tryCatch(mercado_serie_agregar("no_existe", filas("2026-12-01", 1)), error = function(e) e), "error") &&
    .mem_escrituras == e0
})

cat("== 2. Lectura estricta ==\n")
olvidar()
.mem_falla <- c(.mem_falla, FULL("tiie28"))
r <- tryCatch(mercado_serie("tiie28"), error = function(e) e)
ok("2.1 lectura fallida: se detiene, nunca una tabla vacia", inherits(r, "error") && grepl("tiie28", conditionMessage(r)))
e0 <- .mem_escrituras
r2 <- tryCatch(q(mercado_serie_agregar("tiie28", filas("2026-12-08", 7.4))), error = function(e) e)
ok("2.2 agregar tras una lectura fallida: se detiene y no escribe", inherits(r2, "error") && .mem_escrituras == e0)
.mem_falla <- setdiff(.mem_falla, FULL("tiie28"))
ok("2.3 la falla no se queda en memoria: al volver S3, se lee", nrow(mercado_serie("tiie28")) == 5L)
ok("2.4 archivo que no existe: tabla vacia con sus columnas", {
  s <- mercado_serie("tiie91"); is.data.frame(s) && !nrow(s) && identical(names(s), c("fecha", "valor", "fuente", "obtenido_en"))
})
ok("2.5 una serie que el catalogo no tiene se detiene", inherits(tryCatch(mercado_serie("no_existe"), error = function(e) e), "error"))
ok("2.6 desde y hasta", nrow(mercado_serie("tiie28", desde = "2026-12-02", hasta = "2026-12-04")) == 3L)

cat("== 3. Memoria por proceso ==\n")
olvidar()
s0 <- mercado_serie("tiie28", ahora = T0)
s3_memoria_escribir_otro(FULL("tiie28"), rbind(lee("tiie28"), filas("2026-12-09", 7.5)))
ok("3.1 dentro de 10 minutos no relee", nrow(mercado_serie("tiie28", ahora = T0 + 300)) == nrow(s0))
ok("3.2 pasados 10 minutos relee", nrow(mercado_serie("tiie28", ahora = T0 + 700)) == nrow(s0) + 1L)
q(mercado_serie_agregar("tiie28", filas("2026-12-10", 7.6)))
ok("3.3 lo que este proceso escribe se lee de inmediato", D("2026-12-10") %in% mercado_serie("tiie28", ahora = T0 + 710)$fecha)

cat("== 4. mercado_valor() ==\n")
s3_memoria_reset(); olvidar()
# Fri 2026-12-11 and Mon 2026-12-14; 2026-12-12 Virgin of Guadalupe is a Saturday anyway.
q(mercado_serie_agregar("tiie28", filas(c("2026-12-09", "2026-12-10", "2026-12-11", "2026-12-14"), c(7.1, 7.2, 7.3, 7.4))))
v <- mercado_valor("tiie28", "2026-12-13", "spot", ahora = T0)
ok("4.1 spot en domingo: el viernes", identical(v$valor, 7.3) && identical(v$fecha, D("2026-12-11")) && identical(v$fuente, "banxico"))
v <- mercado_valor("tiie28", "2026-12-14", "dia_anterior", ahora = T0)
ok("4.2 dia_anterior en lunes: el viernes", identical(v$valor, 7.3))
v <- mercado_valor("tiie28", "2026-12-14", "spot", ahora = T0)
ok("4.3 spot en lunes: el lunes", identical(v$valor, 7.4))
ok("4.4 demasiado viejo (mas de 3 dias habiles): NULL", is.null(mercado_valor("tiie28", "2026-12-22", "spot", ahora = T0)))
ok("4.5 antes del primer dato: NULL", is.null(mercado_valor("tiie28", "2026-12-01", "spot", ahora = T0)))
q(mercado_serie_agregar("tiie28", filas(c("2026-12-23", "2026-12-24"), c(7.5, 7.6))))
olvidar()
v <- mercado_valor("tiie28", "2026-12-28", "dia_anterior", ahora = T0)
ok("4.6 dia_anterior salta el 25 de diciembre (feriado MX): el 24", identical(v$valor, 7.6) && identical(v$fecha, D("2026-12-24")))
ok("4.7 regla desconocida: se detiene", inherits(tryCatch(mercado_valor("tiie28", "2026-12-14", "promedio"), error = function(e) e), "error"))
q(mercado_serie_agregar("cetes28", filas("2026-12-03", 6.9)))
ok("4.8 cetes28 (semanal, 7 dias): 6 dias habiles despues sigue valiendo",
   identical(mercado_valor("cetes28", "2026-12-11", "spot", ahora = T0)$valor, 6.9))

cat("== 5. mercado_valor_par() ==\n")
s3_memoria_reset(); olvidar()
q(mercado_serie_agregar("usd_mxn", filas(c("2026-12-10", "2026-12-11"), c(18.10, 18.20))))
q(mercado_serie_agregar("eur_mxn", filas(c("2026-12-10", "2026-12-11"), c(21.10, 21.20))))
q(mercado_serie_agregar("bce_usd", filas(c("2026-12-10", "2026-12-11"), c(1.10, 1.12), "ecb")))
q(mercado_serie_agregar("bce_gbp", filas(c("2026-12-10", "2026-12-11"), c(0.80, 0.84), "ecb")))
p <- mercado_valor_par("USD", "MXN", "2026-12-11", ahora = T0)
ok("5.1 USD/MXN: el FIX", identical(p$valor, 18.20) && identical(p$fuente, "banxico_fix") && !p$cruzado)
p <- mercado_valor_par("EUR", "MXN", "2026-12-11", base = "MXN", ahora = T0)
ok("5.2 EUR/MXN con base MXN: Banxico", identical(p$valor, 21.20) && identical(p$fuente, "banxico"))
p <- mercado_valor_par("EUR", "USD", "2026-12-11", ahora = T0)
ok("5.3 EUR/USD: el BCE (dolares por euro), sin cruzar", identical(p$valor, 1.12) && identical(p$fuente, "ecb") && !p$cruzado)
p <- mercado_valor_par("GBP", "USD", "2026-12-11", ahora = T0)
ok("5.4 GBP/USD: cruzado en el BCE el mismo dia", isTRUE(abs(p$valor - 1.12 / 0.84) < 1e-12) && isTRUE(p$cruzado))
.mem_falla <- c(.mem_falla, FULL("bce_gbp")); olvidar()
ok("5.5 una serie del par ilegible: se detiene", inherits(tryCatch(mercado_valor_par("GBP", "USD", "2026-12-11", ahora = T0),
                                                                  error = function(e) e), "error"))
.mem_falla <- setdiff(.mem_falla, FULL("bce_gbp"))

cat("== 6. Nada visible cambia en la fase 1 ==\n")
lectores <- c("mercado_serie(", "mercado_valor(", "mercado_valor_par(", "mercado_serie_agregar(")
usan <- character()
for (f in setdiff(list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE), "R/mercado_series.R")) {
  tx <- readLines(f, warn = FALSE, encoding = "UTF-8"); tx <- sub("#.*$", "", tx)
  if (any(vapply(lectores, function(l) any(grepl(l, tx, fixed = TRUE)), logical(1)))) usan <- c(usan, f)
}
ok("6.1 ningun archivo de R/ lee ni escribe el almacen todavia", !length(usan), paste(usan, collapse = ", "))
ok("6.2 app.R tampoco", !any(vapply(lectores, function(l) any(grepl(l, sub("#.*$", "", readLines("app.R", warn = FALSE)), fixed = TRUE)),
                                    logical(1))))

s3_memoria_restaurar()
cat(sprintf("\n=== %d PASS, %d FAIL ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
