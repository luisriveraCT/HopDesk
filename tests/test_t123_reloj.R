# =============================================================================
# tests/test_t123_reloj.R
# T123: two tests depended on the day they ran and failed on Monday
# 2026-11-30 (month end), on master too, while the app was right:
#   - test_t63_impuestos_motor: its reference engine (399813c, from git) took
#     Sys.Date() as today and dropped an opening fee once its date had passed;
#   - test_t80b_correo_vigia: avisos_visibles() checked the notice's expiry
#     against the real clock while the test fixed its own instant.
# Both now take the day from the test. This runs each one under a simulated
# clock (tests/helpers/reloj_simulado.R): a month end that is a Monday, before
# and after the email's hour (08:00 out, 17:00 the watch opens), a month end
# on a Sunday, and an ordinary day. Each must pass at every one.
# Run from project root:  Rscript tests/test_t123_reloj.R   (~30 s)
# =============================================================================
cat("=== test_t123_reloj ===\n\n")
`%||%` <- function(a, b) if (is.null(a)) b else a
source("tests/helpers/reloj_simulado.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (length(detalle)) cat("       ", detalle, sep = "\n        ") }
}
MOMENTOS <- c("lunes fin de mes, antes del correo"   = "2026-11-30 07:00",
              "lunes fin de mes, después de las 17"  = "2026-11-30 18:00",
              "fin de mes en domingo, de noche"      = "2027-02-28 23:30",
              "un día cualquiera"                    = "2027-03-17 10:00")
for (prueba in c("tests/test_t63_impuestos_motor.R", "tests/test_t80b_correo_vigia.R")) {
  for (m in names(MOMENTOS)) {
    r <- correr_con_reloj(prueba, MOMENTOS[[m]])
    ok(sprintf("%s pasa con el reloj en %s (%s)", basename(prueba), MOMENTOS[[m]], m), r$estado == 0L,
       utils::tail(grep("FAIL|Failure|Error", r$salida, value = TRUE), 5))
  }
}
# The simulation itself is real: under the fake clock the test's code sees it.
sonda <- tempfile(fileext = ".R")
writeLines('if (!identical(Sys.Date(), as.Date("2031-01-02"))) quit(status = 3L)', sonda)
ok("el reloj simulado llega al código de la prueba", correr_con_reloj(sonda, "2031-01-02 09:00")$estado == 0L &&
     correr_con_reloj(sonda, "2031-01-03 09:00")$estado == 3L)
unlink(sonda)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
