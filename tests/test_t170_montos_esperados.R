# T170 (2026-12-12): tests/helpers/montos_esperados.R, without Chrome.
# The browser tests take their expected amounts from it (T55's format, never
# "$"), so the battery checks the helper itself: the formats follow the app's
# own functions and the dictionary, and tiene_cifra() keeps the old "$" anchor
# (a figure must start there, never be the tail of a bigger one).
# Run from the repo root: Rscript --vanilla tests/test_t170_montos_esperados.R
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
cat("=== test_t170_montos_esperados ===\n\n")
source("tests/helpers/montos_esperados.R")

ok("monto_celda(): the figure alone, as monto_moneda(codigo = FALSE): 450.00, 1,000.50, 0.00",
   identical(monto_celda(c(450, 1000.5, 0)), c("450.00", "1,000.50", "0.00")))
ok("monto_celda(): no \"$\" anywhere (T55, f7bba3ad)", !any(grepl("$", monto_celda(c(1, -2, 3e6)), fixed = TRUE)))
ok("monto_celda(): the true minus sign, as the app", identical(monto_celda(-750), "−750.00"))
ok("monto_celda(): a currency's decimals come from the catalog (JPY has none)", identical(monto_celda(1500, "JPY"), "1,500"))
ok("monto_con_codigo(): the code after the figure: 0.00 MXN", identical(monto_con_codigo(0), "0.00 MXN"))
ok("monto_compacto(): the engine's twin: 5.3M, 3K (2,500 rounds up), 5.0M, 950",
   identical(monto_compacto(c(4495962 + 802000, 2500, 5e6, 950)), c("5.3M", "3K", "5.0M", "950")))
ok("texto_es(): the dictionary's text with its mark filled in",
   identical(texto_es("tablas.edicion.mayor", max = monto_con_codigo(1000)), "Mayor que el máximo (1,000.00 MXN)"))
ok("texto_es(): a key that is not in the dictionary is an error, never an empty text",
   inherits(tryCatch(texto_es("tablas.no.existe"), error = function(e) e), "error"))
ok("tiene_cifra(): finds the figure where it starts (a total, a cell, after the approx sign)",
   tiene_cifra("Total 450.00 MXN", "450.00") && tiene_cifra("P-1 | 0.00 | MXN", "0.00") &&
     tiene_cifra("≈ 450.00 MXN", "450.00") && tiene_cifra("−450.00", "450.00"))
ok("tiene_cifra(): never the tail of a bigger figure, as the old \"$\" anchored it",
   !tiene_cifra("1,450.00", "450.00") && !tiene_cifra("10.00", "0.00") && !tiene_cifra("P-10.00", "0.00") &&
     !tiene_cifra("3,000.00", "0.00"))
ok("tiene_cifra(): not right after a \"$\" (T55 took it away; it must not come back unseen)",
   !tiene_cifra("$1,000.50", "1,000.50") && !tiene_cifra("x | $14,002.00 | 4 | y", "14,002.00 | 4") &&
     !tiene_cifra("Total $450.00 MXN", "450.00"))
ok("tiene_cifra(): a figure followed by the next cell (\" | 4\")", tiene_cifra("x | 14,002.00 | 4 | y", "14,002.00 | 4"))
ok("tiene_cifra(): nothing to read is FALSE", !tiene_cifra(NULL, "1") && !tiene_cifra(character(0), "1"))
ok("js_celdas(): reads the row's cells joined by \" | \"",
   grepl("join(' | ')", js_celdas("HDT.fila('t', 'a1')"), fixed = TRUE) && grepl("HDT.fila('t', 'a1')", js_celdas("HDT.fila('t', 'a1')"), fixed = TRUE))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
