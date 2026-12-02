# =============================================================================
# tests/test_t134_redondeo.R
# T134: ONE rounding rule for the whole app -- halves away from zero, at any
# number of decimals, as Excel shows it (monto_redondear(), R/monedas.R).
# Before, monto_moneda() used R's round() (halves to even) while the tables'
# whole format, the compact one and Excel went halves up: the same 2.50 read
# 3 on screen and in the Flujo's Excel, 2 in its PDF.
#   A. monto_redondear() and monto_moneda(): halves, negatives, the binary
#      .xx5 (2.675 -> 2.68, as Excel), -0 never shows a sign, big amounts
# Run from project root:  Rscript tests/test_t134_redondeo.R
# =============================================================================
cat("=== test_t134_redondeo ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (length(detalle)) cat("       ", detalle, "\n") }
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
suppressMessages(source("R/monedas.R", encoding = "UTF-8"))
M <- intToUtf8(0x2212L)   # the true minus sign

cat("== A. La regla ==\n")
ok("A.1 medios a entero, lejos de cero: 0.5 -> 1, 2.5 -> 3, -2.5 -> -3, 3.5 -> 4",
   identical(monto_redondear(c(0.5, 2.5, -2.5, 3.5, -0.5), 0), c(1, 3, -3, 4, -1)))
ok("A.2 medios a 2 decimales con la trampa del binario: 2.675 -> 2.68, 1.005 -> 1.01, -2.675 -> -2.68 (como Excel)",
   identical(monto_redondear(c(2.675, 1.005, -2.675, 0.125), 2), c(2.68, 1.01, -2.68, 0.13)))
ok("A.3 lo que no es medio no cambia de lado: 2.4 -> 2, 2.6 -> 3, 2.674 -> 2.67, 2.6749 -> 2.67",
   identical(monto_redondear(c(2.4, 2.6), 0), c(2, 3)) && identical(monto_redondear(c(2.674, 2.6749), 2), c(2.67, 2.67)))
ok("A.4 un negativo que redondea a cero queda en 0, sin signo",
   identical(monto_redondear(c(-0.4, -0.004), c(0, 2)), c(0, 0)) && !any(1 / monto_redondear(c(-0.4, -0.004), c(0, 2)) < 0))
ok("A.5 NA, 0 y no finitos pasan igual; vacío da vacío",
   identical(monto_redondear(c(NA, 0, Inf), 0), c(NA, 0, Inf)) && identical(monto_redondear(numeric(), 2), numeric()))
ok("A.6 montos grandes: 1e9 + 0.5 -> 1,000,000,001; 1e9 + 0.005 a 2 decimales -> 1e9 + 0.01",
   identical(monto_redondear(1e9 + 0.5, 0), 1000000001) && identical(monto_redondear(1e9 + 0.005, 2), 1e9 + 0.01))
ok("A.7 decimales por elemento (cada moneda los suyos)", identical(monto_redondear(c(2.5, 2.675), c(0L, 2L)), c(3, 2.68)))

cat("== B. monto_moneda() con la regla ==\n")
ok("B.1 a entero: 2.5 MXN -> '3 MXN', -2.5 -> '-3 MXN' (signo verdadero), -0.4 -> '0 MXN'",
   identical(monto_moneda(c(2.5, -2.5, -0.4), "MXN", decimales = 0), c("3 MXN", paste0(M, "3 MXN"), "0 MXN")))
ok("B.2 a centavos: 2.675 -> '2.68 MXN', 1234567.125 -> '1,234,567.13 MXN'",
   identical(monto_moneda(c(2.675, 1234567.125), "MXN"), c("2.68 MXN", "1,234,567.13 MXN")))
ok("B.3 sin monto sigue siendo '—'", identical(monto_moneda(NA, "MXN"), "—"))

cat("== C. El motor en R y el Flujo ==\n")
suppressMessages(source("R/i18n.R", encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      eval(e, envir = globalenv())
}
cargar("R/hd_columnas.R", c(".hd_dinero_entero", ".hd_dinero_compacto"))
cargar("R/cashflow_export_module.R", ".cf_fmt")
ok("C.1 formato entero del motor: 2.5 -> '3', -2.5 -> '-3', 120.5 -> '121', -0.4 -> '0'",
   identical(.hd_dinero_entero(c(2.5, -2.5, 120.5, -0.4)), c("3", paste0(M, "3"), "121", "0")))
ok("C.2 compacto: el corte sigue a lo que se redondea (999.5 -> 1K, 999,500 -> 1.0M, 4,450,000 -> 4.5M, 802,499 -> 802K)",
   identical(.hd_dinero_compacto(c(999.4, 999.5, 999500, 4450000, 802499)),
             c("999", tr("tablas.dinero.miles", n = "1"), tr("tablas.dinero.millones", n = "1.0"),
               tr("tablas.dinero.millones", n = "4.5"), tr("tablas.dinero.miles", n = "802"))))
ok("C.3 compacto: un negativo que redondea a 0 no lleva signo; -2.5 -> '-3'",
   identical(.hd_dinero_compacto(c(-0.4, -2.5)), c("0", paste0(M, "3"))))
# The case of PENDIENTES ~76: the same 2.50 in the Flujo's preview (the
# engine's whole format), its PDF/Word/HTML (.cf_fmt) and its Excel (a number
# with numFmt "#,##0", which Excel shows with halves away from zero).
xlsx_entero <- any(grepl('numFmt="#,##0"', readLines("R/cashflow_export_module.R", warn = FALSE), fixed = TRUE))
ok("C.4 el .50 del Flujo: vista previa, PDF y Excel dicen lo mismo (3; -3 en negativo)",
   identical(.hd_dinero_entero(c(2.5, -2.5)), c("3", paste0(M, "3"))) &&
     identical(.cf_fmt(c(2.5, -2.5)), c("3", paste0(M, "3"))) && xlsx_entero)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
