# =============================================================================
# tests/helpers/reloj_simulado.R
# T123: runs a test file in a fresh R process as if the clock read `ahora`
# (Mexico time), to prove a test does not depend on the day it runs.
# Sys.time() and Sys.Date() are replaced in that process's global
# environment, so every function the test sources (they live there) finds the
# fake ones before base's. Packages' own calls keep the real clock -- this is
# for the test's code and the app's R/ code it sources, which is what a
# date-dependent test trips on.
#   correr_con_reloj("tests/test_x.R", "2026-11-30 07:00")
#   -> list(estado = exit status, salida = its lines)
# =============================================================================
correr_con_reloj <- function(prueba, ahora, zona = "America/Mexico_City", timeout = 300) {
  stopifnot(file.exists(prueba))
  if (is.na(as.POSIXct(ahora, tz = zona))) stop("correr_con_reloj: invalid time ", ahora)
  envoltura <- tempfile(fileext = ".R")
  on.exit(unlink(envoltura), add = TRUE)
  writeLines(c(
    sprintf('AHORA_FALSO <- as.POSIXct("%s", tz = "%s")', ahora, zona),
    'assign("Sys.time", function() AHORA_FALSO, envir = globalenv())',
    sprintf('assign("Sys.Date", function() as.Date(format(AHORA_FALSO, "%%Y-%%m-%%d", tz = "%s")), envir = globalenv())', zona),
    sprintf('source("%s", local = globalenv(), encoding = "UTF-8")', normalizePath(prueba, winslash = "/"))),
    envoltura)
  rscript <- file.path(R.home("bin"), "Rscript")
  salida <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(envoltura)), stdout = TRUE, stderr = TRUE,
                                     timeout = timeout))
  list(estado = as.integer(attr(salida, "status") %||% 0L), salida = salida)
}
