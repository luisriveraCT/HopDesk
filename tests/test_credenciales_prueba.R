# =============================================================================
# tests/test_credenciales_prueba.R
# tests/helpers/credenciales_prueba.R (PENDIENTES 436): los usuarios de prueba
# salen del archivo de secretos solo si faltan, sin pisar lo que ya hay y sin
# tomar otras variables del archivo. Con un archivo falso en tempdir().
# Run from the project root: Rscript --vanilla tests/test_credenciales_prueba.R
# =============================================================================
cat("=== test_credenciales_prueba ===\n\n")
suppressPackageStartupMessages(library(testthat))   # so tests/_run_testthat.R (CI) runs it too
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/credenciales_prueba.R")
VARS <- c("HOPDESK_TEST_USER", "HOPDESK_TEST_PASS", "HOPDESK_TEST_CLIENTE_USER", "HOPDESK_TEST_CLIENTE_PASS")
antes <- Sys.getenv(c(VARS, "HOPDESK_PRUEBAS_RENVIRON", "OTRA_LLAVE_T436", "S3_BUCKET", "CLIENT_ID"), unset = NA)
Sys.setenv(S3_BUCKET = "bucket-de-prueba", CLIENT_ID = "cliente-de-prueba")   # dev's environment, for 1-5
limpiar <- function() Sys.unsetenv(c(VARS, "OTRA_LLAVE_T436"))
arch <- tempfile(fileext = ".Renviron")
writeLines(c("HOPDESK_TEST_USER=staff_x", "HOPDESK_TEST_PASS=\"p s\"", "HOPDESK_TEST_CLIENTE_USER='cli_x'",
             "HOPDESK_TEST_CLIENTE_PASS=c1", "OTRA_LLAVE_T436=no"), arch)
Sys.setenv(HOPDESK_PRUEBAS_RENVIRON = arch)

limpiar(); credenciales_prueba(leer_local = FALSE)
ok("1 sin nada en el entorno, las cuatro salen del archivo (sin comillas)",
   identical(unname(Sys.getenv(VARS)), c("staff_x", "p s", "cli_x", "c1")))
ok("2 solo esas cuatro: otra variable del archivo no se toma", !nzchar(Sys.getenv("OTRA_LLAVE_T436")))
limpiar(); Sys.setenv(HOPDESK_TEST_USER = "ya_estaba"); credenciales_prueba(leer_local = FALSE)
ok("3 lo que ya está no se pisa; lo que falta, sí", identical(Sys.getenv("HOPDESK_TEST_USER"), "ya_estaba") &&
   identical(Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), "cli_x"))
limpiar(); Sys.setenv(HOPDESK_PRUEBAS_RENVIRON = file.path(tempdir(), "no_existe.Renviron"))
ok("4 sin archivo no truena y no inventa nada", is.null(credenciales_prueba(leer_local = FALSE)) && !any(nzchar(Sys.getenv(VARS))))
salida <- capture.output({ limpiar(); Sys.setenv(HOPDESK_PRUEBAS_RENVIRON = arch); credenciales_prueba(leer_local = FALSE) })
ok("5 no imprime nada (nunca valores)", !length(salida))

# 6. Without dev's environment the app would not start: the users stay unset
#    (the test skips at once), with a message that names no value.
limpiar(); Sys.unsetenv(c("S3_BUCKET", "CLIENT_ID"))
vacia <- file.path(tempdir(), "t436_sin_renviron"); dir.create(vacia, showWarnings = FALSE)
aviso <- withr::with_dir(vacia, tryCatch({ credenciales_prueba(leer_local = FALSE); "" }, message = function(m) conditionMessage(m)))
ok("6 sin entorno de dev no se toman los usuarios, y se avisa", !any(nzchar(Sys.getenv(VARS))) && grepl("sin entorno de dev", aviso))
limpiar(); unlink(arch)
for (n in names(antes)) if (is.na(antes[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, stats::setNames(list(antes[[n]]), n))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) stop("Tests FAILED.")
