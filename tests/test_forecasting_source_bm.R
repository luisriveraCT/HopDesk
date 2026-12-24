# =============================================================================
# tests/test_forecasting_source_bm.R
# The World Bank's monthly commodity prices (R/forecasting_source_bm.R).
# No network: the download (.fcs_bm_bajar) is replaced by a small file built
# here with the monthly file's layout.
#   1  the link: only the monthly file on thedocs.worldbank.org
#   2  reading the sheet: months, names, units; ".." skipped; another
#      layout is refused
#   3  fcs_fetch_bm(): the series between the dates; errors as statuses;
#      one download serves the whole run; a failure is never kept
#   4  mercado_historia() reaches it through the catalog (source bm)
#
# Run from project root:  Rscript tests/test_forecasting_source_bm.R
# =============================================================================
cat("=== test_forecasting_source_bm ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
source("tests/helpers/s3_memoria.R")
for (f in c("R/catalogo_mercado.R", "R/forecasting_source_banxico.R", "R/forecasting_source_fred.R",
            "R/forecasting_source_ecb.R", "R/forecasting_source_nyfed.R", "R/forecasting_source_bm.R",
            "R/mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
if (!exists("hoy_en", mode = "function")) hoy_en <- function(...) as.Date("2026-12-24")

# A file with the monthly file's layout: titles, names two rows above the
# first month, units one row above, months "<year>M<month>".
hoja <- rbind(
  c("World Bank Commodity Price Data (The Pink Sheet)", NA, NA, NA),
  c("monthly prices in nominal US dollars", NA, NA, NA),
  c(NA, NA, NA, NA),
  c(NA, NA, NA, NA),
  c(NA, "Gold", "Copper", "Iron ore, cfr spot"),
  c(NA, "($/troy oz)", "($/mt)", "($/dmtu)"),
  c("2026M09", "3500.5", "9800", "101.2"),
  c("2026M10", "3550.25", "..", "99.8"),
  c("2026M11", "3600", "10100", "98.4"))
ARCHIVO <- tempfile(fileext = ".xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Description"); openxlsx::addWorksheet(wb, FCS_BM_HOJA)
openxlsx::writeData(wb, FCS_BM_HOJA, as.data.frame(hoja, stringsAsFactors = FALSE), colNames = FALSE)
openxlsx::saveWorkbook(wb, ARCHIVO, overwrite = TRUE)

bajadas <- 0L; falla <- NULL
.fcs_bm_bajar <- function() {
  bajadas <<- bajadas + 1L
  if (!is.null(falla)) return(list(status = falla, ruta = NULL, error_msg = "simulada"))
  copia <- tempfile(fileext = ".xlsx"); file.copy(ARCHIVO, copia)   # the adapter deletes its copy
  list(status = "ok", ruta = copia, error_msg = NULL)
}
olvidar <- function() rm(list = ls(.fcs_bm_memoria), envir = .fcs_bm_memoria)
metrica <- function(serie) list(metric_id = "x", fetch_params = list(list(serie = serie)))
D <- as.Date

cat("== 1. El enlace ==\n")
html <- paste('<a href="https://www.worldbank.org/x.pdf">PDF</a>',
              '<a href="https://thedocs.worldbank.org/en/doc/abc123-0050012026/related/CMO-Historical-Data-Monthly.xlsx">XLS</a>')
ok("1.1 toma el archivo mensual de thedocs.worldbank.org",
   identical(.fcs_bm_enlace(html), "https://thedocs.worldbank.org/en/doc/abc123-0050012026/related/CMO-Historical-Data-Monthly.xlsx"))
ok("1.2 el mismo nombre en otro sitio no se toma",
   is.null(.fcs_bm_enlace('<a href="https://otro.example.com/related/CMO-Historical-Data-Monthly.xlsx">x</a>')))
ok("1.3 sin http seguro no se toma",
   is.null(.fcs_bm_enlace('<a href="http://thedocs.worldbank.org/en/doc/a/CMO-Historical-Data-Monthly.xlsx">x</a>')))
ok("1.4 sin enlace: NULL", is.null(.fcs_bm_enlace("<html>nada</html>")))

cat("\n== 2. La hoja ==\n")
t <- .fcs_bm_leer(ARCHIVO)
ok("2.1 meses, nombres y valores; el mes es su primer dia",
   identical(sort(unique(t$nombre)), sort(c("Gold", "Copper", "Iron ore, cfr spot"))) &&
   identical(t$valor[t$nombre == "Gold"], c(3500.5, 3550.25, 3600)) &&
   identical(t$fecha[t$nombre == "Gold"], D(c("2026-09-01", "2026-10-01", "2026-11-01"))))
ok("2.2 '..' (sin dato) se salta", identical(t$fecha[t$nombre == "Copper"], D(c("2026-09-01", "2026-11-01"))))
otro <- tempfile(fileext = ".xlsx"); wb2 <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb2, FCS_BM_HOJA)
h2 <- hoja; h2[6, ] <- c(NA, "oz", "mt", "dmtu")
openxlsx::writeData(wb2, FCS_BM_HOJA, as.data.frame(h2, stringsAsFactors = FALSE), colNames = FALSE)
openxlsx::saveWorkbook(wb2, otro, overwrite = TRUE)
ok("2.3 otro formato (unidades sin parentesis): NULL", is.null(.fcs_bm_leer(otro)))
ok("2.4 un archivo sin la hoja: NULL", { w <- openxlsx::createWorkbook(); openxlsx::addWorksheet(w, "Otra")
  p <- tempfile(fileext = ".xlsx"); openxlsx::saveWorkbook(w, p); is.null(.fcs_bm_leer(p)) })

cat("\n== 3. fcs_fetch_bm() ==\n")
olvidar(); bajadas <- 0L
r <- fcs_fetch_bm(metrica("Gold"), "2026-10-01", "2026-12-31")
ok("3.1 la serie entre las fechas, con su fuente", identical(r$status, "ok") &&
   identical(r$rows$value, c(3550.25, 3600)) && all(r$rows$source_id == "bm") && identical(r$rows$fecha, D(c("2026-10-01", "2026-11-01"))))
r2 <- fcs_fetch_bm(metrica("Iron ore, cfr spot"), "2015-01-01", "2026-12-31")
ok("3.2 una sola descarga sirve a toda la corrida", identical(r2$status, "ok") && bajadas == 1L && nrow(r2$rows) == 3L)
ok("3.3 una serie que el archivo no trae: parse_error", identical(fcs_fetch_bm(metrica("Unobtainium"), "2015-01-01", "2026-12-31")$status, "parse_error"))
ok("3.4 sin serie en fetch_params: parse_error",
   identical(fcs_fetch_bm(list(metric_id = "x", fetch_params = list(list())), "2015-01-01", "2026-12-31")$status, "parse_error"))
ok("3.5 fuera de las fechas: no_data", identical(fcs_fetch_bm(metrica("Gold"), "2027-01-01", "2027-12-31")$status, "no_data"))
olvidar(); bajadas <- 0L; falla <- "timeout"
ok("3.6 la descarga falla: su estado, sin filas", { r <- fcs_fetch_bm(metrica("Gold"), "2015-01-01", "2026-12-31")
  identical(r$status, "timeout") && is.null(r$rows) })
falla <- NULL
ok("3.7 la falla no se guarda: la siguiente vez se baja de nuevo",
   identical(fcs_fetch_bm(metrica("Gold"), "2015-01-01", "2026-12-31")$status, "ok") && bajadas == 2L)
.fcs_bm_memoria$en <- Sys.time() - FCS_BM_VIGENCIA - 1
invisible(fcs_fetch_bm(metrica("Gold"), "2015-01-01", "2026-12-31"))
ok("3.8 pasada la vigencia, se baja de nuevo", bajadas == 3L)

cat("\n== 4. Por el catalogo ==\n")
olvidar()
h <- mercado_historia("oro", desde = D("2026-01-01"), hasta = D("2026-12-24"), pausa = 0)
ok("4.1 mercado_historia('oro'): del Banco Mundial", identical(h$status, "ok") && all(h$filas$fuente == "bm") &&
   identical(h$filas$valor, c(3500.5, 3550.25, 3600)))
falla <- "http_error"; olvidar()
h <- mercado_historia("cobre", desde = D("2026-01-01"), hasta = D("2026-12-24"), pausa = 0)
ok("4.2 si el Banco Mundial falla: falla, con la fuente nombrada", identical(h$status, "falla") && identical(h$fallas, "bm:http_error"))
falla <- NULL

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
