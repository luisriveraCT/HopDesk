# =============================================================================
# scripts/diagnose_pagos_generados_readonly.R -- pagos-hist (2026-12-04)
# READ ONLY. Did the pagos_generados bug already bite? (add_pago_generado()
# wrote the current chunk with only the new row after a failed read; the
# rotation could write over pagos_generados_001.rds after a failed listing.)
# The bucket has versioning on: every earlier version is still in S3. For
# each client's pagos_generados*.rds it lists ALL versions (oldest first) and
# prints per version: version id, date, latest?, rows, distinct ids and the
# date range of the rows -- never amounts, suppliers, accounts or users.
#   MENOS FILAS  a version with fewer rows than the one before it, with how
#                many of the earlier version's ids appear in NO later version
#                of that key and in NO archive chunk: "ids perdidos" is the
#                real loss (0 = a rotation that moved them, not a loss);
#   archive numbering gaps (_001, _002, _004 -> _003 missing) and ids that
#   appear in two chunks.
# Nothing is written: in this process every aws.s3 write function stops.
#
# Usage (from the root of a checkout, with the environment of the bucket
# to check -- the bucket name is printed first):
#   Rscript --vanilla scripts/diagnose_pagos_generados_readonly.R [--renviron <path>] [--cliente <id>]
# Exit status: 0 nothing lost, 3 some "ids perdidos", 1 not conclusive (a
# version listing failed -- no s3:ListBucketVersions -- or the script failed).
# =============================================================================
args <- commandArgs(TRUE)
opt <- function(n) { i <- match(n, args); if (is.na(i) || i == length(args)) NULL else args[i + 1L] }
if (!is.null(opt("--renviron"))) readRenviron(opt("--renviron"))
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
suppressPackageStartupMessages(loadNamespace("aws.s3"))

# Read only, enforced: every write aws.s3 has stops in this process.
for (f in c("s3saveRDS", "put_object", "s3write_using", "s3save", "delete_object", "copy_object",
            "put_bucket", "put_versioning", "delete_bucket", "put_acl", "put_tagging"))
  if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE))
    utils::assignInNamespace(f, local({ nombre <- f; function(...) stop("diagnose_pagos_generados_readonly: ", nombre, " is a write -- refused") }), "aws.s3")

bucket <- Sys.getenv("S3_BUCKET")
if (!nzchar(bucket)) stop("S3_BUCKET is empty: load the bucket's environment first (--renviron)")
cat("Bucket:", bucket, "\n")

# aws.s3 prints a failed request (with its signature) before raising: off.
callado <- function(expr) { out <- NULL; utils::capture.output(out <- suppressMessages(expr), type = "output"); out }
pedir <- function(query) callado(aws.s3::s3HTTP(verb = "GET", bucket = bucket, query = query, parse_response = TRUE))

# Client folders: the top-level prefixes.
clientes <- opt("--cliente")
if (is.null(clientes)) {
  r <- pedir(list(delimiter = "/"))
  clientes <- sub("/$", "", unlist(lapply(r[names(r) == "CommonPrefixes"],
                                          function(x) if (is.list(x)) x$Prefix else as.character(x))))
}
cat("Carpetas de cliente:", length(clientes), "\n\n")

# Every version (and delete marker) under a prefix, all pages.
versiones <- function(prefijo) {
  filas <- list(); km <- NULL; vm <- NULL
  repeat {
    q <- list(versions = "", prefix = prefijo, `max-keys` = "1000")
    if (!is.null(km)) q$`key-marker` <- km
    if (!is.null(vm)) q$`version-id-marker` <- vm
    r <- pedir(q)
    for (k in which(names(r) %in% c("Version", "DeleteMarker"))) {
      v <- r[[k]]
      filas[[length(filas) + 1L]] <- data.frame(
        key = v$Key %||% NA_character_, version = v$VersionId %||% NA_character_,
        fecha = as.POSIXct(v$LastModified %||% NA_character_, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"),
        latest = identical(v$IsLatest, "true"), borrado = names(r)[k] == "DeleteMarker",
        bytes = suppressWarnings(as.numeric(v$Size %||% NA)), stringsAsFactors = FALSE)
    }
    if (!identical(r$IsTruncated, "true")) break
    km <- r$NextKeyMarker; vm <- r$NextVersionIdMarker
  }
  if (length(filas)) do.call(rbind, filas) else NULL
}
leer_version <- function(key, version) {
  raw <- if (is.na(version)) callado(aws.s3::get_object(object = key, bucket = bucket))
         else callado(aws.s3::get_object(object = key, bucket = bucket, query = list(versionId = version)))
  tf <- tempfile(fileext = ".rds"); on.exit(unlink(tf)); writeBin(raw, tf)
  tryCatch(readRDS(tf), error = function(e) unserialize(memDecompress(raw, "gzip")))
}
# Without s3:ListBucketVersions (a 403) only the current objects can be read:
# archive gaps and rows still show, earlier versions do not -- and the result
# says so (never "nothing lost" from a listing that failed).
actuales <- function(prefijo) {
  b <- callado(aws.s3::get_bucket_df(bucket = bucket, prefix = prefijo, max = Inf))
  if (!is.data.frame(b) || !nrow(b)) return(NULL)
  data.frame(key = b$Key, version = NA_character_,
             fecha = as.POSIXct(b$LastModified, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"),
             latest = TRUE, borrado = FALSE, bytes = suppressWarnings(as.numeric(b$Size)), stringsAsFactors = FALSE)
}

hay_perdida <- FALSE; incompleto <- FALSE
for (cid in clientes) {
  v <- tryCatch(versiones(paste0(cid, "/pagos_generados")), error = function(e) e)
  if (inherits(v, "error")) {
    incompleto <- TRUE
    cat(sprintf("== %s: no se pudieron listar las versiones (%s); solo los objetos actuales\n", cid, class(v)[1]))
    v <- tryCatch(actuales(paste0(cid, "/pagos_generados")),
                  error = function(e) { cat("   tampoco el listado normal (", class(e)[1], ")\n"); NULL })
  }
  if (is.null(v)) next
  v <- v[grepl(paste0("^", cid, "/pagos_generados(_[0-9]{3})?[.]rds$"), v$key), , drop = FALSE]
  if (!nrow(v)) next
  v <- v[order(v$key, v$fecha), ]
  cat(sprintf("== %s: %d llaves, %d versiones\n", cid, length(unique(v$key)), nrow(v)))
  ids_de <- list()   # "key|version" -> ids of that version
  v$filas <- NA_integer_; v$ids <- NA_integer_; v$desde <- as.Date(NA); v$hasta <- as.Date(NA)
  for (i in which(!v$borrado)) {
    x <- tryCatch(leer_version(v$key[i], v$version[i]), error = function(e) e)
    if (inherits(x, "error") || !is.data.frame(x)) { cat("   no se pudo leer", v$key[i], v$version[i], "\n"); next }
    v$filas[i] <- nrow(x)
    ids <- if ("id" %in% names(x)) as.character(x$id) else character()
    v$ids[i] <- length(unique(ids)); ids_de[[paste(v$key[i], v$version[i], sep = "|")]] <- ids
    if ("ts" %in% names(x) && nrow(x)) {
      d <- as.Date(as.POSIXct(x$ts), tz = "America/Mexico_City")
      v$desde[i] <- suppressWarnings(min(d, na.rm = TRUE)); v$hasta[i] <- suppressWarnings(max(d, na.rm = TRUE))
    }
  }
  archivos <- grepl("_[0-9]{3}[.]rds$", v$key)
  ids_archivos <- unique(unlist(ids_de[paste(v$key[archivos], v$version[archivos], sep = "|")]))
  for (k in unique(v$key)) {
    s <- v[v$key == k, , drop = FALSE]
    cat(sprintf("   %s\n", k))
    for (j in seq_len(nrow(s))) {
      marca <- ""
      if (j > 1L && !s$borrado[j] && !is.na(s$filas[j]) && !is.na(s$filas[j - 1L]) && s$filas[j] < s$filas[j - 1L]) {
        antes <- ids_de[[paste(k, s$version[j - 1L], sep = "|")]]
        despues <- unique(unlist(ids_de[paste(k, s$version[j:nrow(s)], sep = "|")]))
        perdidos <- setdiff(unique(antes), c(despues, ids_archivos))
        marca <- sprintf("  <-- MENOS FILAS (%d -> %d), ids perdidos: %d", s$filas[j - 1L], s$filas[j], length(perdidos))
        if (length(perdidos)) hay_perdida <- TRUE
      }
      cat(sprintf("     %s  %s%s%s  filas=%s ids=%s  %s..%s%s\n",
                  format(s$fecha[j], "%Y-%m-%d %H:%M:%S"), s$version[j],
                  if (s$latest[j]) " [actual]" else "", if (s$borrado[j]) " [BORRADO]" else "",
                  s$filas[j], s$ids[j], format(s$desde[j]), format(s$hasta[j]), marca))
    }
  }
  # Archive numbering and ids in two chunks (latest versions only).
  nums <- sort(as.integer(sub(".*_([0-9]{3})[.]rds$", "\\1", unique(v$key[archivos]))))
  if (length(nums)) {
    faltan <- setdiff(seq_len(max(nums)), nums)
    cat(sprintf("   archivos: %s%s\n", paste(sprintf("_%03d", nums), collapse = " "),
                if (length(faltan)) paste0("  <-- FALTAN: ", paste(sprintf("_%03d", faltan), collapse = " ")) else ""))
  }
  ult <- v[v$latest & !v$borrado, , drop = FALSE]
  todos <- unlist(ids_de[paste(ult$key, ult$version, sep = "|")])
  cat(sprintf("   ids en dos bloques (versiones actuales): %d\n\n", sum(duplicated(todos))))
}
if (hay_perdida) cat("RESULTADO: hay ids perdidos (ver MENOS FILAS); las versiones anteriores siguen en S3.\n")
if (incompleto) cat("RESULTADO: NO CONCLUYENTE -- no se pudieron listar las versiones (falta s3:ListBucketVersions;",
                    "para leerlas, s3:GetObjectVersion). Lo de arriba es solo lo actual.\n")
if (!hay_perdida && !incompleto) cat("RESULTADO: ninguna versión perdió ids.\n")
quit(status = if (hay_perdida) 3L else if (incompleto) 1L else 0L)
