# =============================================================================
# tests/test_t146_bajio_acento.R
# T146. Whether a payment is a BanBajío transfer (BCO) is ONE rule for the
# file and the screen, ppl_banco_bajio(): accents removed, then the stored
# bank starts with 030 or says BAJIO. Before:
#   - ppl_es_bajio() upper-cased "BanBajío" to "BANBAJÍO", never matched
#     "BAJIO", and generate_ppl() sent that vendor's 12-digit account as SPEI
#     to bank 40000 (prod, Networks: 1 vendor);
#   - ppl_medio_pago() knew only "030", so the 92 vendors stored as
#     "030-BAJIO" / "BAJIO" showed SPI on screen while the file sent them BCO;
#   - a vendor whose bank says BAJIO but whose account is another bank's
#     18-digit CLABE went BCO to 40030 (prod: 1). Now an 18-digit CLABE that
#     does not start with 030 is never BanBajío, and the file pays it by its
#     CLABE's bank.
# The lines are read by the positions of BanBajío's guide (Enlace
# Empresarial v01.2026, "Pago a Proveedores", p. 26): banco receptor pos. 34
# (5), medio pos. 62 (3), tipo de cuenta del receptor pos. 65 (2), cuenta
# pos. 67 (20).
#
# Run from project root:  Rscript tests/test_t146_bajio_acento.R
# =============================================================================
cat("=== test_t146_bajio_acento ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
sys.source("R/ppl_generator.R", envir = globalenv())

bancos <- c("BanBajío", "BANBAJÍO", "Banco del Bajío", "BAJIO", "030", "030-BAJIO", "BBVA", "012-BBVA BANCOMER", "", NA)
ok("ppl_banco_bajio(): BanBajío with or without accent, by name or by 030; no other bank, no blank",
   identical(ppl_banco_bajio(bancos), c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)))
ok("ppl_es_bajio() says the same per bank, and BCO as medio still counts",
   identical(ppl_es_bajio(bancos, ""), ppl_banco_bajio(bancos)) && isTRUE(ppl_es_bajio("BBVA", "BCO")))
ok("ppl_medio_pago(): MXN to «BanBajío», «030-BAJIO», «BAJIO» is BCO (screen = file); other banks SPI; USD SPD",
   identical(ppl_medio_pago("MXN", c("BanBajío", "030-BAJIO", "BAJIO", "030", "012-BBVA BANCOMER", "")),
             c("BCO", "BCO", "BCO", "BCO", "SPI", "SPI")) &&
   identical(ppl_medio_pago("USD", c("BanBajío", "BBVA")), c("SPD", "SPD")))

otra  <- "012180001111111119"   # BBVA's CLABE
propia <- "030180012345678904"  # a BanBajío CLABE
ok("an 18-digit CLABE of another bank is never BanBajío, whatever the bank or the medio say",
   identical(ppl_banco_bajio(c("BAJIO", "BAJIO", "BAJIO"), c(otra, propia, "012345678901")), c(FALSE, TRUE, TRUE)) &&
   identical(ppl_es_bajio(c("BAJIO", "BAJIO"), c("BCO", "BCO"), c(otra, propia)), c(FALSE, TRUE)) &&
   identical(ppl_medio_pago("MXN", "BAJIO", otra), "SPI") &&
   identical(ppl_medio_pago("MXN", "BAJIO", "000000012345678901"), "BCO"))   # a BB account padded to 18

linea <- function(banco, cuenta, medio, moneda = NULL) {
  pay <- data.frame(alias = "PRUEBA", clabe_dest = cuenta, banco_dest = banco, medio_pago = medio,
                    importe = 100, concepto = "x", stringsAsFactors = FALSE)
  l <- generate_ppl(pay, cuenta_origen = "123456789012", fecha = as.Date("2026-12-03"), moneda = moneda)
  l <- strsplit(paste(l, collapse = "\n"), "\r?\n")[[1]]
  l <- l[startsWith(l, "02")][1]
  s <- function(p, n) substr(l, p, p + n - 1L)
  c(banco = s(34, 5), medio = s(62, 3), tipo = s(65, 2), cuenta = s(67, 20))
}
ok("the file: a «BanBajío» vendor (accent) with its 12-digit account goes BCO to 40030 (it went SPI to 40000)",
   identical(linea("BanBajío", "012345678901", ppl_medio_pago("MXN", "BanBajío")),
             c(banco = "40030", medio = "BCO", tipo = "01", cuenta = "00000000012345678901")))
ok("the file: «030-BAJIO» goes BCO to 40030 as before (byte for byte in these fields)",
   identical(linea("030-BAJIO", "012345678901", ppl_medio_pago("MXN", "030-BAJIO")),
             c(banco = "40030", medio = "BCO", tipo = "01", cuenta = "00000000012345678901")))
ok("the file: «BAJIO» with BBVA's CLABE goes SPI to BBVA (40012), even when the Agenda says BCO",
   identical(linea("BAJIO", otra, "BCO"), c(banco = "40012", medio = "SPI", tipo = "40", cuenta = paste0("00", otra))))
ok("the file: the same in dollars goes SPD",
   identical(linea("BAJIO", otra, "BCO", moneda = "USD")[["medio"]], "SPD"))
ok("the file: another bank is untouched (BBVA's CLABE, SPI, 40012)",
   identical(linea("012-BBVA BANCOMER", otra, ppl_medio_pago("MXN", "012-BBVA BANCOMER")),
             c(banco = "40012", medio = "SPI", tipo = "40", cuenta = paste0("00", otra))))
ok("ppl_banco_destino() with the Agenda's medio: «BanBajío» with a 12-digit account is 40030 (it was 40000)",
   identical(ppl_banco_destino("012345678901", "BanBajío", ppl_medio_pago("MXN", "BanBajío")), "40030"))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
