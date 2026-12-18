# =============================================================================
# scripts/generar_tokens_hda.R
# HDA F1: writes HopDesk Analytics' brand values (tema_tokens_json(), from
# R/tema_registro.R) to the file HDA builds its page from. Run it after any
# change to the Marca theme or its `oscuro` list, and commit the JSON in the
# HDA repo. Nothing is read from or written to S3.
#
# Run from the repo root (the destination is HDA's dashboard/; its construir.py reads it at build time):
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla scripts/generar_tokens_hda.R <HDA>/dashboard/tokens_hopdesk.json
# =============================================================================
if (!file.exists("R/tema_registro.R")) stop("Run from the repo root.")
destino <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(destino) || !nzchar(destino)) stop("Give the destination file.")
if (!dir.exists(dirname(destino))) stop("The folder does not exist: ", dirname(destino))
e <- new.env()
sys.source("R/tema_registro.R", envir = e)
con <- file(destino, open = "wb")   # LF and UTF-8, the same bytes on every machine
writeLines(enc2utf8(as.character(e$tema_tokens_json("marca"))), con, sep = "\n", useBytes = TRUE)
close(con)
cat("Escrito:", destino, "\n")
