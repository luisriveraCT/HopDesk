# =============================================================================
# tests/helpers/cargar_r.R
# PERF6: what shiny::loadSupport() did for the tests that used it as a loader
# -- every R/*.R (not R/settings/), in shiny's own order (sort_c: C locale),
# with shiny's sourceUTF8, from the app's folder, into `renv` -- without
# looking at R/_disable_autoload.R. With that switch in place (the app loads
# R/ only through app.R, as the tests always did), loadSupport() loads
# nothing; these tests still want "all of R/" in one place.
# Usage: source("tests/helpers/cargar_r.R"); cargar_r(".", renv = globalenv())
# =============================================================================
cargar_r <- function(raiz = ".", renv = globalenv()) {
  raiz <- normalizePath(raiz, winslash = "/")
  archivos <- list.files(file.path(raiz, "R"), pattern = "\\.[rR]$", recursive = FALSE, full.names = TRUE)
  archivos <- archivos[!grepl("^_disable_autoload\\.r$", basename(archivos), ignore.case = TRUE)]
  archivos <- normalizePath(get("sort_c", asNamespace("shiny"))(archivos), winslash = "/")
  fuente <- get("sourceUTF8", asNamespace("shiny"))
  # sourceUTF8 wraps each file in ..stacktraceon..(), looked up from `renv`:
  # shiny on the search path, as in every app start (a fresh callr R has not it).
  if (!"package:shiny" %in% search()) suppressPackageStartupMessages(library(shiny))
  viejo <- setwd(raiz); on.exit(setwd(viejo), add = TRUE)
  for (f in archivos) fuente(f, envir = renv)
  invisible(renv)
}
