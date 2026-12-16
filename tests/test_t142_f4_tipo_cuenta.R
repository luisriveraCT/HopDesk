# =============================================================================
# tests/test_t142_f4_tipo_cuenta.R
# T142 F4: ppl_tipo_cuenta() (R/ppl_generator.R), the one rule of an account's
# length -- field 10 of BanBajío's "Pago a Proveedores" line (guía Enlace
# Empresarial v01.2026, p. 26): "01" up to 13 digits, "03" 16, "40" 18, NA
# for anything else. And the fact the form's courtesy rests on: a BanBajío
# account with or without its leading 0 is the same line, byte for byte.
#
# Run from project root:  Rscript tests/test_t142_f4_tipo_cuenta.R
# =============================================================================
cat("=== test_t142_f4_tipo_cuenta ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
sys.source("R/ppl_generator.R", envir = globalenv())

cuentas <- c("1", "123456789", "073543010201", "73543010201", "1234567890123", "12345678901234", "123456789012345",
             "4152313412341234", "12345678901234567", "012180001111111119", "1234567890123456789", "", NA, "0121-8000 1111111119", "01218A001111111119")
ok("ppl_tipo_cuenta(): 01 up to 13 digits, 03 at 16, 40 at 18 (spaces and dashes ignored); NA for 14, 15, 17, 19, empty, not digits",
   identical(ppl_tipo_cuenta(cuentas),
             c("01", "01", "01", "01", "01", NA, NA, "03", NA, "40", NA, NA, NA, "40", NA)))

linea <- function(cuenta) {
  pay <- data.frame(alias = "PRUEBA", clabe_dest = cuenta, banco_dest = "030", medio_pago = "BCO",
                    importe = 100, concepto = "x", stringsAsFactors = FALSE)
  l <- strsplit(paste(generate_ppl(pay, cuenta_origen = "123456789012", fecha = as.Date("2026-12-04")), collapse = "\n"), "\r?\n")[[1]]
  l[startsWith(l, "02")][1]
}
ok("a BanBajío account with or without its leading 0 is the same PPL line, byte for byte (the form's courtesy is only that)",
   identical(linea("73543010201"), linea("073543010201")))
ok("generate_ppl does not use it yet (T146b): BCO still writes type 01, even for an 18-digit CLABE",
   identical(substr(linea("030180012345678904"), 65, 66), "01"))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
