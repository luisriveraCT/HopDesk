# =============================================================================
# tests/helpers/t143_base.R
# T143: S3 in memory (tests/helpers/s3_memoria.R) + the pieces the Pasivos
# suppliers' table needs: the liabilities' persistence and
# R/pasivos_proveedores.R, sourced whole. Client "acme".
#   t143_reset()               empties the store
#   t143_sembrar(df, agregar)  writes liabilities (schema-normalized)
#   t143_liabs()               reads them as the app does
#   quieto(expr)               runs it without its messages/output
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
source("tests/helpers/s3_memoria.R")
Sys.setenv(CLIENT_ID = "acme")   # s3_memoria sets it; said again on purpose (feedback: set after)
sys.source("R/zona.R", envir = globalenv())
for (f in c("R/pasivos_schemas.R", "R/pasivos_persistence.R", "R/pasivos_proveedores.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
# CM29's initials net needs the companies: not what this tests.
assign("iniciales_vigentes", function(df, tabla, client_id, mapa = NULL) df, envir = globalenv())
if (!exists(".s3_missing_cache")) .s3_missing_cache <- new.env(parent = emptyenv())
if (!exists(".s3_preload_cache")) .s3_preload_cache <- new.env(parent = emptyenv())

quieto <- function(expr) { r <- NULL; suppressMessages(invisible(utils::capture.output(r <- force(expr)))); invisible(r) }
t143_reset <- function() {
  rm(list = ls(.mem, all.names = TRUE), envir = .mem); s3_memoria_olvidar_etags()
  for (env in list(.s3_missing_cache, .s3_preload_cache)) rm(list = ls(env, all.names = TRUE), envir = env)
  if (exists(".s3_cache_clear", mode = "function")) try(.s3_cache_clear(), silent = TRUE)
  t143_olvidar()
  invisible(TRUE)
}
# Empties the process memory of registrar()'s skip (an empty store must not
# be taken as "already up to date").
t143_olvidar <- function() {
  if (exists(".pasivos_proveedores_memoria", mode = "function")) {
    e <- .pasivos_proveedores_memoria(); rm(list = ls(e, all.names = TRUE), envir = e)
  }
  invisible(TRUE)
}
t143_sembrar <- function(df, agregar = FALSE) {
  df <- .normalize(df, .schema_pasivos_liability)
  if (agregar) df <- dplyr::bind_rows(t143_liabs(), df)
  quieto(.s3_write(df, S3_KEYS$pasivos_liabilities, client_id = "acme"))
}
t143_liabs <- function() pasivos_liabilities_como_se_leen(
  quieto(.s3_leer_para_escribir(S3_KEYS$pasivos_liabilities, "acme")))
