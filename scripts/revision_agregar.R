# =============================================================================
# scripts/revision_agregar.R  (T155)
# Adds an Observación to a client's <cliente>/revisiones.rds, or marks one
# resolved. It is one more Panorama feed publication: the client's whole team
# that sees the feed reads it, so write it FOR THE CLIENT (no internal notes).
#
#   Rscript --vanilla scripts/revision_agregar.R <.Renviron> [<.Renviron.local>] \
#     --cliente networks --titulo "..." --detalle "..." --fuente "..." --para "Contabilidad" [--autor "..."]
#   Rscript --vanilla scripts/revision_agregar.R <.Renviron> ... --cliente networks --resolver <id>
#   ... --titulo ... --evidencia <ruta> [--evidencia <ruta> ...] [--tipo-doc otro]
#   ... --cliente networks --adjuntar <id> --evidencia <ruta> [...]
#   ... --cliente networks --listar
#
# A multi-line --detalle: write "\n" for each line break (on Windows a real line
# break splits the argument).
# Without APLICAR=1 it is a dry run: it reads the table (strictly) and says
# what it would write; nothing is written. With APLICAR=1 it writes with
# modificar_tabla() (re-read before writing) and its T72 log entry.
# Evidence (T155): each --evidencia is checked by its BYTES with the app's own
# rules (adjdoc_preparar(): PDF, images, XLSX, DOCX, CSV, XML; never exe, html,
# svg, zip, xlsm). All are checked first: one refused file stops the run before
# anything is written. They go to the client's documents (entity
# "observacion", R/adjuntos_registro.R), which only this script may write: it
# sets options(hopdesk.adjuntos_escritura_script = TRUE); the app never does.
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
for (f in c("R/i18n.R", "R/zona.R", "R/tier_registry.R", "R/persistence.R", "R/app_audit.R", "R/panorama_module.R",
            "R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/adjuntos_documentos.R", "R/adjuntos_cfdi.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
options(hopdesk.adjuntos_escritura_script = TRUE)   # the only writer of an Observación's evidence

# Every --evidencia, checked before writing anything.
rutas <- args[which(args == "--evidencia") + 1L]
rutas <- rutas[!is.na(rutas)]
tipo_doc <- opcion("tipo-doc") %||% "otro"
if (!tipo_doc %in% ADJ_ENTIDADES$observacion$tipos_doc)
  stop("--tipo-doc debe ser uno de: ", paste(ADJ_ENTIDADES$observacion$tipos_doc, collapse = ", "))
preparados <- lapply(rutas, function(r) {
  p <- if (!file.exists(r)) simpleError("no existe el archivo") else
    tryCatch(adjdoc_preparar(r, basename(r), "archivo"), error = function(e) e)
  if (inherits(p, "error")) cat(sprintf("  RECHAZADO  %s  (%s)\n", r, conditionMessage(p)))
  else cat(sprintf("  acepta     %s  %s, %s KB\n", basename(r),
                   if (identical(p$clase, "tabla")) "tabla CSV" else toupper(p$ext),
                   format(round((p$tamano %||% length(p$bytes %||% raw()) %||% 0) / 1024, 1))))
  p
})
if (any(vapply(preparados, inherits, logical(1), "error"))) stop("hay evidencias rechazadas -- no se escribió nada")
# Kinds and caps (the note's live documents included), in the same check: one
# problem stops the run before the note or any file is written.
problemas <- obs_evidencias_problemas(preparados,
  if (!is.null(opcion("adjuntar"))) documentos_de(cliente, "observacion", opcion("adjuntar")) else NULL)
if (length(problemas)) {
  cat(paste0("  RECHAZADO  ", problemas, "\n"), sep = "")
  stop("evidencias fuera de las reglas -- no se escribió nada")
}
adjuntar <- function(id) {
  for (i in seq_along(preparados)) {
    ok <- tryCatch({ documento_adjuntar(cliente, "observacion", id, preparados[[i]], tipo_doc = tipo_doc,
                                        por = opcion("autor") %||% "Coordinador (Claude)"); TRUE },
                   error = function(e) { cat("  FALLÓ", rutas[i], ":", conditionMessage(e), "\n"); FALSE })
    if (!ok) stop("la evidencia ", rutas[i], " no se guardó; las anteriores sí. Reintenta solo las que faltan con: ",
                  "--cliente ", cliente, " --adjuntar ", id, " --evidencia <ruta>")
    cat("  Evidencia guardada:", basename(rutas[i]), "\n")
  }
}
cat(sprintf("Bucket: %s | cliente: %s | %s\n", .s3_bucket(), cliente, if (aplicar) "APLICAR" else "en seco (APLICAR=1 para escribir)"))

d <- load_revisiones(cliente)
if (!isTRUE(d$ok)) stop("no se pudo leer revisiones.rds: ", d$error, " -- no se escribió nada")
cat(sprintf("Revisiones de %s: %d (%d abiertas)\n", cliente, nrow(d$tabla), sum(d$tabla$estado %in% "abierta")))

if (bandera("listar")) {
  for (i in seq_len(nrow(d$tabla))) with(d$tabla[i, ], {
    n <- tryCatch(nrow(documentos_de(cliente, "observacion", id)), error = function(e) NA)
    cat(sprintf("  %s  %s  [%s]  %s  (evidencias: %s)\n", id, format(fecha), estado, titulo, n))
  })
} else if (!is.null(opcion("adjuntar"))) {
  id <- opcion("adjuntar")
  if (!id %in% d$tabla$id) stop("no existe la observación ", id)
  if (!length(preparados)) stop("falta --evidencia")
  if (!aplicar) { cat("Se adjuntarían", length(preparados), "evidencias a", id, "\n"); quit(status = 0L) }
  adjuntar(id)
} else if (!is.null(opcion("resolver"))) {
  id <- opcion("resolver")
  if (!id %in% d$tabla$id) stop("no existe la revisión ", id)
  if (!aplicar) { cat("Se marcaría resuelta:", id, "\n"); quit(status = 0L) }
  revisiones_resolver(cliente, id, quien = "sistema:revision_agregar")
  cat("Resuelta:", id, "\n")
} else {
  titulo <- opcion("titulo"); fuente <- opcion("fuente")
  if (is.null(titulo) || is.null(fuente)) stop("faltan --titulo y --fuente")
  if (!aplicar) { cat("Se agregaría:", titulo, "| para:", opcion("para") %||% "", "| fuente:", fuente,
                      "| evidencias:", length(preparados), "\n"); quit(status = 0L) }
  id <- revisiones_agregar(cliente, titulo = titulo, detalle = gsub("\\n", "\n", opcion("detalle") %||% "", fixed = TRUE), fuente = fuente,
                           para = opcion("para") %||% "", autor = opcion("autor") %||% "Coordinador (Claude)", fecha = hoy_en())
  cat("Agregada:", id, "\n")
  adjuntar(id)
}
