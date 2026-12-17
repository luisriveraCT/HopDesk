# =============================================================================
# tests/test_t192_tasa_fecha.R
# T192 (PENDIENTES 315): a variable rate (SOFR, TIIE28) is saved in the
# estimates under the day of its observation, never after the client's day.
# app.R's .refresh_variable_rates() saved it under the client's day, whatever
# day the figure was from:
#   case 3: a Refrescar saves today's TIIE28 under today; a sign-in a minute
#           later, with yesterday's figure still in the market cache, saved
#           yesterday's figure under today too, over it -- and every
#           projection (provisions, Deuda, the cash flow) took the old one;
#   case 2: SOFR is published the next business day, so each day's row held
#           the day before's figure, and a past payment took the index of
#           the day before its date.
#   case 1 (what must not change): a future payment takes the newest figure.
# The function is app.R's own (found in its parse tree and run with the
# session pieces faked); forecasting_set_estimate()/forecasting_get_estimate()
# run for real on the in-memory S3 of tests/helpers/s3_memoria.R.
# Counter-test: on 072ef5fd cases 2 and 3 fail (and section 1 has no
# tasa_fecha_estimacion()).
# Run from project root:  Rscript --vanilla tests/test_t192_tasa_fecha.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
cat("=== test_t192_tasa_fecha ===\n\n")
source("tests/helpers/s3_memoria.R")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/pasivos_persistence.R", "R/forecasting_resolve.R", "R/pasivos_rates.R"))
  suppressMessages(source(f))
pasivos_log_audit <- function(...) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  r <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else           { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
callado <- function(expr) invisible(utils::capture.output(suppressMessages(expr)))
d <- as.Date

# ── 1. The pure rule ─────────────────────────────────────────────────────────
cat("== 1. tasa_fecha_estimacion() ==\n")
HOY <- d("2026-12-15")
ok(identical(tasa_fecha_estimacion(d("2026-12-12"), HOY), d("2026-12-12")), "1.1 an older observation: its own day")
ok(identical(tasa_fecha_estimacion(HOY, HOY), HOY), "1.2 today's observation: today")
ok(identical(tasa_fecha_estimacion(d("2026-12-16"), HOY), HOY), "1.3 one after the client's day: the client's day")
ok(identical(tasa_fecha_estimacion(NULL, HOY), HOY) && identical(tasa_fecha_estimacion(d(NA), HOY), HOY) &&
     identical(tasa_fecha_estimacion(NA, HOY), HOY),
   "1.4 no day (NULL, NA): the client's day, as before")
ok(identical(tasa_fecha_estimacion("n/d", HOY), HOY) && identical(tasa_fecha_estimacion(d(c("2026-12-11", "2026-12-12")), HOY), HOY),
   "1.5 text that is no date, or two days: the client's day, no error")

# ── The job, app.R's own ─────────────────────────────────────────────────────
asignacion <- function(archivo, nombre) {
  hallado <- NULL
  visitar <- function(e) {
    if (!is.null(hallado) || !is.call(e)) return()
    if (identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(nombre))) { hallado <<- e[[3]]; return() }
    for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
  }
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  hallado
}
def <- asignacion("app.R", ".refresh_variable_rates")
ok(is.call(def) && identical(def[[1]], as.name("function")), "app.R defines .refresh_variable_rates() (found in the server)")

CID   <- "acme"
CACHE <- NULL                                   # mercado_cache()$tasas: fecha, metric_id, valor
RED   <- list()                                 # what .fetch_sofr() / .fetch_tiie28() answer
sesion <- new.env(parent = globalenv())
sesion$effective_client_id <- function() CID
sesion$mercado_cache       <- function() list(tasas = CACHE)
sesion$.fetch_sofr         <- function(...) RED$sofr   %||% list(today = NA_real_, error = "sin red")
sesion$.fetch_tiie28       <- function(...) RED$tiie28 %||% list(today = NA_real_, error = "sin red")
sesion$hoy_cliente         <- function(shared) HOY
sesion$shared              <- list()
refrescar <- eval(def, sesion)
cache <- function(...) {
  x <- list(...)
  data.frame(fecha = d(vapply(x, `[[`, "", 1L)), metric_id = vapply(x, `[[`, "", 2L),
             valor = vapply(x, function(r) as.numeric(r[[3]]), 0), stringsAsFactors = FALSE)
}
filas <- function() {
  k <- paste0(CID, "/", S3_KEYS$pasivos_estimates)
  if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL
}
valor_en <- function(metrica, dia) { s <- filas(); s$value[s$metric == metrica & s$fecha == d(dia)] }
indice <- function(metrica, dia) forecasting_get_estimate(metrica, d(dia), client_id = CID)

# ── 2. Case 3: a sign-in with yesterday's cache after a Refrescar ────────────
cat("\n== 2. case 3: the sign-in's old figure does not overwrite the Refrescar's ==\n")
s3_memoria_reset()
HOY <- d("2026-12-15")                          # Monday
RED <- list(tiie28 = list(today = 7.30, yesterday = 7.25, date_today = d("2026-12-15"), date_yesterday = d("2026-12-12")),
            sofr   = list(today = 4.10, yesterday = 4.12, date_today = d("2026-12-12"), date_yesterday = d("2026-12-11")))
callado(refrescar(desde_cache = FALSE))         # 13:00, Banxico already published today's
ok(identical(valor_en("tiie28", "2026-12-15"), 7.30) && identical(valor_en("sofr", "2026-12-12"), 4.10),
   "2.1 Refrescar: each figure under its observation's day (TIIE28 the 15th, SOFR the 12th)")
CACHE <- cache(list("2026-12-11", "tiie28", 7.24), list("2026-12-12", "tiie28", 7.25),
               list("2026-12-11", "sofr", 4.12), list("2026-12-12", "sofr", 4.10))
callado(refrescar(desde_cache = TRUE))          # 13:05, the cache still has the 12th
ok(identical(valor_en("tiie28", "2026-12-15"), 7.30),
   "2.2 the sign-in leaves today's row as the Refrescar saved it (7.30, not the cache's 7.25)")
ok(identical(valor_en("tiie28", "2026-12-12"), 7.25) && !length(valor_en("tiie28", "2026-12-11")),
   "2.3 the cache's figure goes under ITS day, the 12th -- the newest row's, not the oldest's")
ok(identical(indice("tiie28", "2027-01-15"), 7.30) && identical(indice("tiie28", "2026-12-15"), 7.30),
   "2.4 a future payment and today's take today's TIIE28 (7.30), not yesterday's")
ok(identical(indice("sofr", "2027-01-15"), 4.10), "2.5 SOFR: the same figure from both, saved once, under the 12th")

# ── 3. Case 2: each past payment takes the index of its own date ────────────
cat("\n== 3. case 2: a past payment takes the index of its date ==\n")
s3_memoria_reset()
RED <- list()
sofr <- c("2026-12-08" = 4.00, "2026-12-09" = 4.05, "2026-12-10" = 4.20, "2026-12-11" = 4.25)
for (i in seq_along(sofr)) {                    # one sign-in a day; SOFR comes out the next business day
  HOY <- d(names(sofr)[i]) + 1L
  CACHE <- cache(list(names(sofr)[i], "sofr", sofr[[i]]))
  callado(refrescar(desde_cache = TRUE))
}
ok(identical(indice("sofr", "2026-12-10"), 4.20) && identical(indice("sofr", "2026-12-09"), 4.05),
   "3.1 a payment on the 10th takes the 10th's SOFR (4.20), one on the 9th the 9th's (4.05)")
ok(identical(indice("sofr", "2026-12-13"), 4.25), "3.2 a payment on a Sunday takes Friday's (the 11th's, 4.25)")
ok(identical(indice("sofr", "2027-02-01"), 4.25), "3.3 case 1: a future payment takes the newest figure, as before")
ok(identical(sort(as.character(filas()$fecha)), names(sofr)),
   "3.4 one row per observation, under its day (the 8th to the 11th); none under the day of the sign-in")

# ── 4. Nothing to save ───────────────────────────────────────────────────────
cat("\n== 4. without a figure nothing is written ==\n")
s3_memoria_reset()
CACHE <- NULL; RED <- list(); HOY <- d("2026-12-15")
callado(refrescar(desde_cache = TRUE)); callado(refrescar(desde_cache = FALSE))
ok(is.null(filas()), "4.1 empty cache and no network: no estimate written")

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
