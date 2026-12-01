# =============================================================================
# tests/test_t95d_archivo_anual.R
# T95d: the Saturday archive keeps 13 months in avisos/avisos.rds and moves
# what closed before to avisos/historial/<año>.rds (R/avisos_archivo.R).
#   A  the rule: the window's start (same day 13 months before, Mexico; the
#      month's last day when the day does not exist), the end of a row (vence,
#      else retirado_en of a withdrawn one; NA = never), test mode.
#   B  the job under a simulated clock (correr_con_reloj(), T123): runs
#      tests/helpers/t95d_archivo_reloj.R at 2028-02-10 07:00 Mexico.
# Run from project root:  Rscript --vanilla tests/test_t95d_archivo_anual.R
# =============================================================================
cat("=== test_t95d_archivo_anual ===\n\n")
source("tests/helpers/avisos_job_fixture.R")
source("tests/helpers/reloj_simulado.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat(det, sep = "\n") }
}
MX <- function(x) as.POSIXct(x, tz = "America/Mexico_City")

cat("== A. la regla ==\n")
ok("A1 el inicio de la ventana: el mismo día 13 meses antes, a las 00:00 de México",
   identical(.avisos_limite(MX("2028-02-10 07:00"), zona = UMBRAL_TZ), MX("2027-01-10 00:00")))
ok("A2 un día que no existe 13 meses antes cae en el último del mes (31/03/2028 -> 28/02/2027)",
   identical(.avisos_limite(MX("2028-03-31 07:00"), zona = UMBRAL_TZ), MX("2027-02-28 00:00")))
ok("A3 a las 23:30 del 31/12 en México (ya 1/1 en UTC) cuenta el día de México",
   identical(.avisos_limite(MX("2027-12-31 23:30"), zona = UMBRAL_TZ), MX("2026-11-30 00:00")))
d <- data.frame(vence = as.POSIXct(c("2026-01-01", NA, NA, NA), tz = "UTC"), retirado = c(FALSE, TRUE, FALSE, NA),
                retirado_en = as.POSIXct(c(NA, "2026-02-01", "2026-03-01", NA), tz = "UTC"))
f <- .avisos_fin(d)
ok("A4 el fin: vence; sin vence y retirado, retirado_en; sin ninguno (aunque tenga retirado_en sin estar retirado), NA",
   identical(format(f, "%Y-%m-%d"), c("2026-01-01", "2026-02-01", NA, NA)))
fx_reset()
avisos_agregar("acme", list(tipo = "automatico", titulo = "viejo", vence = MX("2025-01-01 12:00")))
n0 <- .mem_escrituras
s <- avisos_archivar("acme", MX("2027-01-01 12:00"), simular = TRUE)
ok("A5 modo prueba (simular): cuenta 1 y no escribe", s$archivados == 1L && .mem_escrituras == n0 &&
     !any(grepl("historial", ls(.mem))))
ok("A6 sin años archivados: la lista está vacía y la lectura es una tabla vacía con el esquema",
   !length(avisos_historial_anios_lista("acme")) && nrow(avisos_historial_anios("acme")) == 0L &&
     "vence" %in% names(avisos_historial_anios("acme")))

fx_reset()
avisos_agregar("acme", list(tipo = "automatico", titulo = "frontera", vence = MX("2027-01-10 12:00")))
s7 <- avisos_archivar("acme", MX("2028-02-10 20:00"), simular = TRUE)   # 2028-02-11 02:00 UTC
ok("A7 la ventana del job se cuenta en México: a las 20:00 del 10/02/2028 (ya 11/02 en UTC) empieza el 10/01/2027, y lo vencido ese día a mediodía se queda",
   s7$archivados == 0L)

cat("== B. el job con el reloj simulado ==\n")
r <- correr_con_reloj("tests/helpers/t95d_archivo_reloj.R", "2028-02-10 07:00")
cat(grep("PASS|FAIL|reloj:", r$salida, value = TRUE), sep = "\n")
ok("B1 el caso del 2028-02-10 pasa completo en su proceso (R1-R8)", r$estado == 0L && any(grepl("8 passed, 0 failed", r$salida)),
   det = utils::tail(r$salida, 15))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
