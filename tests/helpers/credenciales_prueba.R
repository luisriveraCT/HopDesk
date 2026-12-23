# =============================================================================
# tests/helpers/credenciales_prueba.R
# Los usuarios de prueba de dev, en un solo lugar (PENDIENTES 436, 2026-12-22).
#   1. .Renviron.local de la carpeta, como siempre (llaves de dev, URL...).
#   2. Si después falta alguna de HOPDESK_TEST_USER / _PASS /
#      HOPDESK_TEST_CLIENTE_USER / _PASS, se toman SOLO esas cuatro del archivo
#      de secretos: HOPDESK_PRUEBAS_RENVIRON o, por omisión,
#      ~/.hopdesk_secretos/pruebas_dev.Renviron (fuera de repos y de OneDrive).
# Nunca imprime valores. Lo que ya está en el entorno (p. ej. lo que puso
# entorno_pruebas.R en la batería) no se pisa.
# Uso, desde la raíz del proyecto:
#   source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()
# leer_local = FALSE: sin el paso 1 (pruebas que corren desde el checkout
# principal con su .Renviron ya resuelto a dev, como t69/t69c).
# =============================================================================
credenciales_prueba <- function(leer_local = TRUE) {
  if (leer_local && file.exists(".Renviron.local")) readRenviron(".Renviron.local")
  vars <- c("HOPDESK_TEST_USER", "HOPDESK_TEST_PASS", "HOPDESK_TEST_CLIENTE_USER", "HOPDESK_TEST_CLIENTE_PASS")
  faltan <- vars[!nzchar(Sys.getenv(vars))]
  if (!length(faltan)) return(invisible())
  arch <- Sys.getenv("HOPDESK_PRUEBAS_RENVIRON",
                     file.path(Sys.getenv("USERPROFILE", path.expand("~")), ".hopdesk_secretos", "pruebas_dev.Renviron"))
  if (!file.exists(arch)) return(invisible())
  lin <- grep("^[A-Z_]+=", readLines(arch, warn = FALSE), value = TRUE)
  nom <- sub("=.*$", "", lin)
  val <- sub("^[^=]*=", "", lin)
  val <- sub('^"(.*)"$', "\\1", sub("^'(.*)'$", "\\1", trimws(val)))
  usar <- nom %in% faltan
  if (any(usar)) do.call(Sys.setenv, as.list(stats::setNames(val[usar], nom[usar])))
  invisible()
}
