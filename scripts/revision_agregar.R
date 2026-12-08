# =============================================================================
# scripts/revision_agregar.R  (T155)
# Adds an Observación to a client's <cliente>/revisiones.rds, or marks one
# resolved. It is one more Panorama feed publication: the client's whole team
# that sees the feed reads it, so write it FOR THE CLIENT (no internal notes).
#
#   Rscript --vanilla scripts/revision_agregar.R <.Renviron> [<.Renviron.local>] \
#     --cliente networks --titulo "..." --detalle "..." --fuente "..." --para "Contabilidad" [--autor "..."]
#   Rscript --vanilla scripts/revision_agregar.R <.Renviron> ... --cliente networks --resolver <id>
#   ... --cliente networks --listar
#
# A multi-line --detalle: write "\n" for each line break (on Windows a real line
# break splits the argument).
# Without APLICAR=1 it is a dry run: it reads the table (strictly) and says
# what it would write; nothing is written. With APLICAR=1 it writes with
# modificar_tabla() (re-read before writing) and its T72 log entry.
# Production: only the Coordinador runs it, with Luis's OK. It prints the
# bucket and the client, never a secret.
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
envs <- args[!startsWith(args, "--") & !(seq_along(args) > 1 & startsWith(c("", head(args, -1)), "--"))]
opcion <- function(n) { i <- match(paste0("--", n), args); if (is.na(i) || i == length(args)) NULL else args[i + 1L] }
bandera <- function(n) paste0("--", n) %in% args
if (!length(envs) || !all(file.exists(envs))) stop("primero la ruta del .Renviron (y la del .Renviron.local)")
for (f in envs) readRenviron(f)
cliente <- tolower(trimws(opcion("cliente") %||% ""))
if (!nzchar(cliente)) stop("falta --cliente")
aplicar <- identical(Sys.getenv("APLICAR"), "1")

suppressPackageStartupMessages({
  for (p in c("dplyr", "tibble", "jsonlite", "aws.s3", "uuid", "shiny", "htmltools")) library(p, character.only = TRUE)
})
`%||%` <- function(a, b) if (is.null(a)) b else a
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
for (f in c("R/i18n.R", "R/zona.R", "R/tier_registry.R", "R/persistence.R", "R/app_audit.R", "R/panorama_module.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
cat(sprintf("Bucket: %s | cliente: %s | %s\n", .s3_bucket(), cliente, if (aplicar) "APLICAR" else "en seco (APLICAR=1 para escribir)"))

d <- load_revisiones(cliente)
if (!isTRUE(d$ok)) stop("no se pudo leer revisiones.rds: ", d$error, " -- no se escribió nada")
cat(sprintf("Revisiones de %s: %d (%d abiertas)\n", cliente, nrow(d$tabla), sum(d$tabla$estado %in% "abierta")))

if (bandera("listar")) {
  for (i in seq_len(nrow(d$tabla))) with(d$tabla[i, ], cat(sprintf("  %s  %s  [%s]  %s\n", id, format(fecha), estado, titulo)))
} else if (!is.null(opcion("resolver"))) {
  id <- opcion("resolver")
  if (!id %in% d$tabla$id) stop("no existe la revisión ", id)
  if (!aplicar) { cat("Se marcaría resuelta:", id, "\n"); quit(status = 0L) }
  revisiones_resolver(cliente, id, quien = "sistema:revision_agregar")
  cat("Resuelta:", id, "\n")
} else {
  titulo <- opcion("titulo"); fuente <- opcion("fuente")
  if (is.null(titulo) || is.null(fuente)) stop("faltan --titulo y --fuente")
  if (!aplicar) { cat("Se agregaría:", titulo, "| para:", opcion("para") %||% "", "| fuente:", fuente, "\n"); quit(status = 0L) }
  id <- revisiones_agregar(cliente, titulo = titulo, detalle = gsub("\\n", "\n", opcion("detalle") %||% "", fixed = TRUE), fuente = fuente,
                           para = opcion("para") %||% "", autor = opcion("autor") %||% "Coordinador (Claude)", fecha = hoy_en())
  cat("Agregada:", id, "\n")
}
