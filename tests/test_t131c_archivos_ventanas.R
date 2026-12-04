# =============================================================================
# tests/test_t131c_archivos_ventanas.R
# T131 (frente c): downloaded files' names and the rates' windows came from
# Sys.Date(), the server's day. On a UTC server from 18:00 to 23:59 in Mexico
# that is tomorrow: a file downloaded at 20:00 on the 10th was named the 11th.
#   C  file names (Bancos, Flujo, Proveedores, Reporte): hoy_usuario() in a
#      session; the BanBajío format's own archivo(alias, hoy = hoy_en())
#   D  rates' windows (forecasting, Banxico) and fcs_method_manual_curve's
#      "today is spot": the client's day, hoy_en()
# hd_table.R's own Excel name stays (Tablas' piece; Coordinador, T131).
# The server is simulated: Sys.time() reads 05:30 UTC on the 11th (23:30 on
# the 10th in Mexico City) and Sys.Date() the server's UTC day, the 11th.
# Run from project root:  Rscript tests/test_t131c_archivos_ventanas.R
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
cat("=== test_t131c_archivos_ventanas ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/zona.R")

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  r <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else           { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
llamadas <- function(archivo, fn) {
  out <- list()
  visitar <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name(fn))) out[[length(out) + 1L]] <<- e
      for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
    }
  }
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  out
}
evaluar <- function(expr, ...) eval(expr, list(...), globalenv())

NOCHE <- as.POSIXct("2026-11-11 05:30:00", tz = "UTC")   # 23:30 on the 10th in Mexico City
DIA   <- as.Date("2026-11-10")
assign("Sys.time", function() NOCHE, envir = globalenv())
assign("Sys.Date", function() as.Date(format(NOCHE, "%Y-%m-%d", tz = "UTC")), envir = globalenv())
ok(identical(Sys.Date(), as.Date("2026-11-11")) && identical(hoy_en(), DIA) && identical(hoy_usuario(), DIA),
   "0: the simulated server is on the 11th (UTC); the user and the client on the 10th")

# C: every file name built with paste0(<prefix>, format(<day>, <fmt>), <ext>).
NOMBRES <- list(
  list(f = "R/bancos_module.R",          pref = "libro_banco_",        ext = ".xlsx", dia = "2026-11-10"),
  list(f = "R/bancos_module.R",          pref = "movimientos_",        ext = ".xlsx", dia = "20261110"),
  list(f = "R/cashflow_export_module.R", pref = "cashflow_",           ext = ".docx", dia = "10112026"),
  list(f = "R/cashflow_export_module.R", pref = "cashflow_",           ext = ".pdf",  dia = "10112026"),
  list(f = "R/proveedores_module.R",     pref = "proveedores_",        ext = ".xlsx", dia = "20261110"),
  list(f = "R/reporte_module.R",         pref = "reporte_financiero_", ext = ".html", dia = "20261110"),
  list(f = "R/reporte_module.R",         pref = "reporte_financiero_", ext = ".pdf",  dia = "20261110"))
for (n in NOMBRES) {
  cs <- Filter(function(e) length(e) == 4L && identical(e[[2]], n$pref) && identical(e[[4]], n$ext),
               llamadas(n$f, "paste0"))
  ok(length(cs) == 1L && identical(evaluar(cs[[1]]), paste0(n$pref, n$dia, n$ext)),
     sprintf("C %s: %s<day>%s is named the 10th", basename(n$f), n$pref, n$ext))
}
source("R/bancos_formatos.R")
ok(identical(BANCOS_FORMATOS_EXPORT$banbajio$archivo("cta"), "movimientos_cta_20261110.xlsx"),
   "C bancos_formatos.R: BanBajío's export is named the 10th")
arch <- local({
  out <- list()
  visitar <- function(e) if (is.call(e)) {
    if (identical(deparse(e[[1]]), "BANCOS_FORMATOS_EXPORT$banbajio$archivo")) out[[length(out) + 1L]] <<- e
    for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
  }
  for (e in parse("R/bancos_module.R", keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  out
})
ok(length(arch) == 1L && length(arch[[1]]) == 3L && identical(evaluar(arch[[1]][[3]]), DIA),
   "C bancos_module.R: and the module passes the user's day")

# D: the rates' windows and the spot decision.
src <- function(f) { e <- new.env(); suppressMessages(sys.source(f, envir = e, keep.source = FALSE)); e }
fs <- src("R/forecasting_sources.R")
for (fn in c("fcs_fetch_metric", "fcs_fetch_and_store")) {
  fo <- formals(fs[[fn]])
  ok(identical(evaluar(fo$date_to), DIA) && identical(evaluar(fo$date_from), DIA - 30L),
     sprintf("D %s(): the default window ends on the 10th", fn))
}
fm <- Filter(function(e) !is.null(e$date_to) || !is.null(e$date_from), llamadas("R/forecasting_module.R", "fcs_fetch_and_store"))
ok(length(fm) == 2L && all(vapply(fm, function(e) {
     h <- if (!is.null(e$date_to)) evaluar(e$date_to) else evaluar(e$date_from, days = 0L) + 30L
     identical(h, DIA)
   }, logical(1))),
   "D forecasting_module.R: «Actualizar» asks up to the 10th")
corte <- Filter(function(e) identical(e[[2]], as.name("cutoff")), llamadas("R/forecasting_module.R", "<-"))
ok(length(corte) == 1L && identical(evaluar(corte[[1]][[3]], days = 0L), DIA), "D forecasting_module.R: the chart's cutoff is the 10th")
rt <- Filter(function(e) identical(e[[2]], as.name("fecha_fin")), llamadas("R/pasivos_rates.R", "<-"))
ok(length(rt) == 1L && identical(evaluar(rt[[1]][[3]]), "2026-11-10"), "D pasivos_rates.R: Banxico is asked up to the 10th")
cond <- Filter(function(e) identical(e[[2]], as.name("target_date")), llamadas("R/forecasting_methods.R", "<="))
ok(length(cond) == 1L && isFALSE(evaluar(cond[[1]], target_date = as.Date("2026-11-11"))),
   "D forecasting_methods.R: the 11th is not «today» (spot) at 23:30 MX on the 10th")

suppressWarnings(rm("Sys.time", "Sys.Date", envir = globalenv()))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
