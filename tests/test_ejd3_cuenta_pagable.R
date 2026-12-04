# =============================================================================
# tests/test_ejd3_cuenta_pagable.R
# EJD3: a supplier that is not BanBajío and whose account is not a CLABE went
# in the PPL padded with zeros as a false CLABE (bank 40000 / 400xx), and
# validate_ppl(), which would have caught it, was called by nobody. The rule
# is now ppl_cuenta_pagable() (R/ppl_generator.R): BanBajío takes its own
# account (the file pads it); any other bank only a CLABE of 18 digits; a
# line all in zeros is the app's own "no account" line. The check digit is
# not asked (Coordinador, 2026-12-02): SPEI refuses a wrong one.
#
# Run from project root:  Rscript tests/test_ejd3_cuenta_pagable.R
# =============================================================================
cat("=== test_ejd3_cuenta_pagable ===\n\n")
suppressMessages({ library(dplyr); library(stringr) })
`%||%` <- function(a, b) if (is.null(a)) b else a

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

sys.source("R/ppl_generator.R", envir = globalenv())

clabe <- "012180001183597190"

# ── 1. The cases ─────────────────────────────────────────────────────────────
casos <- tibble::tribble(
  ~que,                                   ~clabe,               ~banco,      ~medio, ~esperado,
  "CLABE of 18 digits, SPI",              clabe,                "012",       "SPI",  TRUE,
  "CLABE of 18 digits, SPD",              clabe,                "012",       "SPD",  TRUE,
  "18 digits, wrong check digit (SPEI refuses it; not asked)", "012345678901234567", "012", "SPI", TRUE,
  "CLABE missing its 0 (17 digits)",      substr(clabe, 2, 18), "012",       "SPI",  FALSE,
  "11-digit account of another bank",     "12345678901",        "014",       "SPI",  FALSE,
  "10-digit account of another bank",     "0123456789",         "012",       "SPI",  FALSE,
  "16-digit card",                        "5579123412341234",   "014",       "SPI",  FALSE,
  "12 digits, bank not recognized (D)",   "073543010201",       "",          "SPI",  FALSE,
  "12 digits, bank text not a key (D)",   "073543010201",       "OTRO BANCO","SPI",  FALSE,
  "BanBajío 12, bank 030",                "073543010201",       "030",       "BCO",  TRUE,
  "BanBajío 11 (lost its 0), bank 030",   "73543010201",        "030",       "BCO",  TRUE,
  "BanBajío by name",                     "73543010201",        "BANBAJIO",  "SPI",  TRUE,
  "BanBajío in USD (SPD), bank 030",      "073543010201",       "030",       "SPD",  TRUE,
  "medio BCO, bank unknown",              "073543010201",       "",          "BCO",  TRUE,
  "the no-account line: all zeros",       "000000000000000000", "",          "SPI",  TRUE,
  "the no-account line in USD",           "000000000000000000", "",          "SPD",  TRUE,
  "letters",                              "ABC123",             "012",       "SPI",  FALSE,
  "18 characters with a letter",          "01218000118359719a", "012",       "SPI",  FALSE,
  "empty",                                "",                   "012",       "SPI",  FALSE,
  "NA",                                   NA_character_,        "012",       "SPI",  FALSE,
  "BanBajío of 19 digits",                "1234567890123456789","030",       "BCO",  FALSE
)
r <- ppl_cuenta_pagable(casos$clabe, casos$banco, casos$medio)
for (i in seq_len(nrow(casos)))
  ok(sprintf("1.%02d %s -> %s", i, casos$que[i], casos$esperado[i]), identical(r[i], casos$esperado[i]))

# ── 2. validate_ppl() uses the rule ──────────────────────────────────────────
pago <- function(clabe, banco, medio, alias = "PROV") data.frame(
  alias = alias, clabe_dest = clabe, banco_dest = banco, medio_pago = medio,
  importe = 100, concepto = "x", stringsAsFactors = FALSE)
v_ok  <- validate_ppl(rbind(pago(clabe, "012", "SPI", "A"), pago("73543010201", "030", "BCO", "B")), "073543010201")
ok("2.1 a CLABE and a BanBajío account pass", isTRUE(v_ok$valid) && !length(v_ok$filas_cuenta))
cero <- pago("000000000000000000", "", ppl_medio_pago("MXN", ""), "")
ok("2.2 the ZIP's _002 no-account line (zeros, bank \"\") passes, MXN", isTRUE(validate_ppl(cero, "073543010201")$valid))
cero$medio_pago <- ppl_medio_pago("USD", "")
ok("2.3 ... and in USD (SPD)", isTRUE(validate_ppl(cero, "073543010201")$valid))
v_mal <- validate_ppl(rbind(pago(clabe, "012", "SPI", "A"), pago("12345678901", "014", "SPI", "MALA"),
                            pago("073543010201", "", "SPD", "SINBANCO")), "073543010201")
ok("2.4 a non-CLABE account fails, its row named (also SPD, which the old test skipped)",
   !isTRUE(v_mal$valid) && identical(v_mal$filas_cuenta, c(2L, 3L)) &&
     any(grepl("MALA, SINBANCO", v_mal$problems, fixed = TRUE)))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
