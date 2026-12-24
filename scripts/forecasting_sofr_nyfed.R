# =============================================================================
# scripts/forecasting_sofr_nyfed.R
# Moves the sofr metric of every Forecasting catalog that already exists
# (<cliente>/forecasting_metrics.rds) to the New York Fed first, FRED as
# fallback, as the seed now names them. FRED's SOFR carries the New York
# Fed's copyright; the seed never changes a metric already in a catalog (T63),
# so the catalogs seeded before keep fred first until this runs once.
#
#   - A dry run by default: it reads and counts, and every aws.s3 write is
#     blocked. It writes only with --escribir.
#   - Only a sofr row still exactly as an older seed left it moves (either
#     seed before this one): .fcs_sofr_nyfed_tabla(),
#     R/forecasting_metric_registry.R. A row the user edited stays.
#   - Counts before and after, per state: movida / ya_nyfed / editada /
#     sin_sofr, and the catalogs that do not exist.
#   - Any read that fails stops the script before any write: no move from a
#     partial picture. Each write is modificar_forecasting_metrics(): the
#     catalog is read again inside the conditional change (AWS1), so an edit
#     made meanwhile is never overwritten.
#   - The deployment's sources table must have nyfed active; otherwise it stops.
#   - The bucket is named on the command line and checked: dev first.
#
# Usage, from the app root:
#   Rscript --vanilla scripts/forecasting_sofr_nyfed.R --bucket=antiguedad-rds-dev
#   Rscript --vanilla scripts/forecasting_sofr_nyfed.R --bucket=antiguedad-rds-dev --escribir
# Prints folder names and counts only.
# =============================================================================

args     <- commandArgs(trailingOnly = TRUE)
BUCKET   <- sub("^--bucket=", "", grep("^--bucket=", args, value = TRUE))
ESCRIBIR <- "--escribir" %in% args
BUCKETS  <- c("antiguedad-rds-dev", "antiguedad-rds-prod")
if (length(BUCKET) != 1L || !BUCKET %in% BUCKETS)
  stop("ALTO: --bucket=antiguedad-rds-dev o --bucket=antiguedad-rds-prod", call. = FALSE)

# .Renviron holds production's keys; the dev bucket uses .Renviron.local's.
readRenviron(".Renviron")
if (identical(BUCKET, "antiguedad-rds-dev")) readRenviron(".Renviron.local")
Sys.unsetenv("HOPDESK_PRODUCTION")
Sys.setenv(S3_BUCKET = BUCKET)

suppressPackageStartupMessages({ library(aws.s3); library(tibble); library(dplyr); library(jsonlite) })
`%||%` <- function(a, b) if (is.null(a)) b else a
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
for (f in c("R/persistence.R", "R/forecasting_schemas.R", "R/forecasting_persistence.R", "R/catalogo_mercado.R",
            "R/forecasting_metric_registry.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
s3_init()
if (!identical(.s3_bucket(), BUCKET)) stop("ALTO: el bucket no es el pedido", call. = FALSE)

if (!ESCRIBIR) {
  .escudo <- function(...) stop("ENSAYO: escritura bloqueada (usa --escribir)", call. = FALSE)
  for (f in c("put_object", "s3saveRDS", "s3save", "s3write_using", "delete_object", "copy_object")) {
    if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE)) {
      utils::assignInNamespace(f, .escudo, "aws.s3")
      pe <- as.environment("package:aws.s3")
      if (exists(f, envir = pe, inherits = FALSE)) { unlockBinding(f, pe); assign(f, .escudo, envir = pe); lockBinding(f, pe) }
    }
  }
  stopifnot(identical(aws.s3::s3saveRDS, .escudo), identical(aws.s3::put_object, .escudo))
}

cat(sprintf("SOFR Fed de NY primero · bucket %s · %s · %s\n\n", BUCKET,
            if (ESCRIBIR) "ESCRIBE" else "ensayo (no escribe)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

# The deployment's sources: nyfed must exist and be active (strict read).
fuentes <- .s3_leer_para_escribir(S3_KEYS$forecasting_sources, "hd-admin")
if (is.null(fuentes) || !nrow(fuentes)) stop("ALTO: no hay tabla de fuentes en hd-admin", call. = FALSE)
if (!any(fuentes$source_id %in% "nyfed" & fuentes$active %in% TRUE))
  stop("ALTO: la fuente nyfed no está activa en la tabla de fuentes", call. = FALSE)
cat("Fuente nyfed activa: sí\n")

# Every top-level folder of the bucket (a failed listing stops).
carpetas <- local({
  b <- aws.s3::get_bucket(bucket = BUCKET, delimiter = "/", max = Inf)
  p <- attr(b, "CommonPrefixes")
  sort(unique(sub("/$", "", unlist(p, use.names = FALSE))))
})
if (!length(carpetas)) stop("ALTO: el listado de carpetas salió vacío", call. = FALSE)

semilla <- .seed_forecasting_metrics()

# The client's catalog, read strictly: NULL when it does not exist; a failed
# read stops.
leer_catalogo <- function(cid) {
  raw <- .s3_leer_para_escribir(S3_KEYS$forecasting_metrics, cid)
  if (is.null(raw) || !nrow(raw)) return(NULL)
  .fcp_unpack_list_col(.fcp_unpack_list_col(.normalize(raw, .schema_forecasting_metrics),
                                            "fallback_source_ids"), "fetch_params")
}
estados <- function() {
  vapply(carpetas, function(cid) {
    m <- leer_catalogo(cid)
    if (is.null(m)) "sin_catalogo" else .fcs_sofr_nyfed_tabla(m, semilla)$estado
  }, character(1))
}
contar <- function(x) {
  niveles <- c("movida", "ya_nyfed", "editada", "sin_sofr", "sin_catalogo")
  t <- table(factor(x, levels = niveles))
  paste(sprintf("%s=%d", names(t), as.integer(t)), collapse = "  ")
}

antes <- estados()
cat(sprintf("Carpetas: %d\n", length(carpetas)))
cat("ANTES  (movida = se movería): ", contar(antes), "\n", sep = "")
a_mover <- names(antes)[antes == "movida"]
if (length(a_mover)) cat("Se mueven: ", paste(a_mover, collapse = ", "), "\n", sep = "")
editadas <- names(antes)[antes == "editada"]
if (length(editadas)) cat("Editadas (no se tocan): ", paste(editadas, collapse = ", "), "\n", sep = "")

if (!ESCRIBIR) { cat("\nEnsayo: nada escrito.\n"); quit(save = "no", status = 0) }

for (cid in a_mover) {
  modificar_forecasting_metrics(cid,
    evento = evento_sistema("forecasting", "sembrar_catalogo", paste("Catálogo de pronósticos:", FCS_SOFR_NYFED_NOTA)),
    function(m) .fcs_sofr_nyfed_tabla(m, semilla)$m)
  cat(sprintf("  escrito: %s\n", cid))
}
despues <- estados()
cat("DESPUÉS: ", contar(despues), "\n", sep = "")
if (any(despues == "movida")) stop("ALTO: quedan catálogos por mover", call. = FALSE)
