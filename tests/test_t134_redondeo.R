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

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
