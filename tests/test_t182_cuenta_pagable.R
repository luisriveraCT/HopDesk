# =============================================================================
# tests/test_t182_cuenta_pagable.R
# T182: ppl_cuenta_pagable() (R/ppl_generator.R) asks an account's length with
# the one rule, ppl_tipo_cuenta() (T142 F4): "01" up to 13 digits, "03" 16,
# "40" 18. It took any BanBajío account of 1 to 18 digits, so 14, 15 and 17
# passed -- no BanBajío account, card or CLABE has those lengths, and the
# bank bounces the line. Another bank still needs a CLABE of 18; the line in
# zeros is still the app's own "no account" line; and only digits count:
# generate_ppl() writes the account as it is, so a dash (which
# ppl_tipo_cuenta() ignores) must not make it payable.
# Also through its readers: validate_ppl() and the vendors' payment state.
#
# Run from project root:  Rscript tests/test_t182_cuenta_pagable.R
# =============================================================================
cat("=== test_t182_cuenta_pagable ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/proveedores_testserver.R")   # R/ppl_generator.R and the vendors' module

digitos <- function(n) substr(strrep("1234567890", 2L), 1L, n)
CLABE   <- "012180001183597190"

# ── 1. BanBajío: every type of the rule, nothing else ───────────────────────
bb <- vapply(c(1L, 11L, 12L, 13L, 14L, 15L, 16L, 17L, 18L, 19L),
             function(n) ppl_cuenta_pagable(digitos(n), "030", "BCO"), logical(1))
ok("1.1 BanBajío: 1, 11, 12 and 13 digits (01), 16 (03) and 18 (40) are payable",
   all(bb[c(1, 2, 3, 4, 7, 9)]))
ok("1.2 BanBajío: 14, 15, 17 and 19 digits are not (they were, 14-17, before T182)",
   !any(bb[c(5, 6, 8, 10)]))
ok("1.3 BanBajío by name or by medio alone, same rule",
   identical(ppl_cuenta_pagable(c(digitos(12), digitos(15)), "BANBAJIO", "SPI"), c(TRUE, FALSE)) &&
     identical(ppl_cuenta_pagable(c(digitos(12), digitos(15)), "", "BCO"), c(TRUE, FALSE)))

# ── 2. Another bank: only a CLABE ───────────────────────────────────────────
ok("2.1 another bank: a CLABE of 18 is payable; 11, 13, 16 (a card) and 17 are not",
   identical(ppl_cuenta_pagable(c(CLABE, digitos(11), digitos(13), digitos(16), digitos(17)), "012", "SPI"),
             c(TRUE, FALSE, FALSE, FALSE, FALSE)))

# ── 3. Zeros, digits only, empty ─────────────────────────────────────────────
ok("3.1 the line in zeros is payable, with or without a bank (the ZIP's _002)",
   identical(ppl_cuenta_pagable(strrep("0", 18L), c("", "030"), c("SPI", "BCO")), c(TRUE, TRUE)))
ok("3.2 a dash keeps an account out, BanBajío or not (the file writes it as is)",
   identical(ppl_cuenta_pagable(c("0735-43010201", "0121-80001183597190"), c("030", "012"), c("BCO", "SPI")),
             c(FALSE, FALSE)))
ok("3.3 spaces are dropped first, as before T182 (a BanBajío account of 12 with one)",
   isTRUE(ppl_cuenta_pagable("0735 43010201", "030", "BCO")))
ok("3.4 empty, NA and letters are not payable",
   identical(ppl_cuenta_pagable(c("", NA, "07354301020A"), "030", "BCO"), c(FALSE, FALSE, FALSE)))

# ── 4. Its readers ───────────────────────────────────────────────────────────
pago <- function(clabe, banco, medio, alias) data.frame(
  alias = alias, clabe_dest = clabe, banco_dest = banco, medio_pago = medio,
  importe = 100, concepto = "x", stringsAsFactors = FALSE)
v <- validate_ppl(rbind(pago(digitos(12), "030", "BCO", "BB12"), pago(digitos(15), "030", "BCO", "BB15"),
                        pago(CLABE, "012", "SPI", "BBVA")), "073543010201")
ok("4.1 validate_ppl() names the BanBajío row of 15 digits, and only it",
   !isTRUE(v$valid) && identical(v$filas_cuenta, 2L) && any(grepl("BB15", v$problems, fixed = TRUE)))
estado <- function(cuenta, banco = "030") .prov_estado_pago("ACEROS SA", cuenta, banco, "MXN")
ok("4.2 the vendors' payment state: BanBajío of 12 is «listo», of 15 and 17 «falta_clabe»",
   identical(c(estado(digitos(12)), estado(digitos(15)), estado(digitos(17))),
             c("listo", "falta_clabe", "falta_clabe")))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
