# =============================================================================
# tests/helpers/s3_memoria.R
# In-memory S3 for persistence tests (CM09). Source it at the top of a test:
#   - .mem: the store (full key -> object); .mem_falla: full keys whose read
#     fails; .mem_escrituras: how many writes reached the store;
#     .mem_falla_escritura: full keys whose WRITE fails (s3saveRDS and
#     put_object; nothing is stored, nothing counted); .mem_falla_lista:
#     prefixes whose listing (get_bucket) fails; .mem_falla_veces: key ->
#     reads that fail before it answers (c(key = 1L): a transient error);
#     .mem_subidas: how many
#     put_object calls stored something;
#   - aws.s3's s3readRDS / s3saveRDS / object_exists, and the three the app
#     also uses -- put_object, get_object, get_bucket -- are swapped and
#     restored when the test's R process exits (reg.finalizer on .mem,
#     onexit = TRUE) and by s3_memoria_restaurar(), which every test should
#     call at the end. None of the seven ever reaches the network.
#     s3_memoria_reinstalar() puts the seven fakes back after code that swaps
#     aws.s3 itself (a dry-run script);
#   - R/persistence.R is sourced, with S3_KEYS from R/global.R.
#
# The seven keep aws.s3's contract, only as far as the app uses it:
#   s3saveRDS(x, object, bucket, headers)  stores the R object (If-None-Match "*" on an
#                                  existing object: a 412, nothing stored)
#   s3readRDS(object, bucket)      the R object -- also of a .rds file put
#                                  with put_object (.s3_write's fallback, the
#                                  offline queue's replay)
#   put_object(file, object, bucket, headers)  stores a file's bytes (a path
#                                  or a raw vector); TRUE
#   head_object(object, bucket)    TRUE with attr "etag" (AWS1), or FALSE as object_exists
#   get_object(object, bucket)     the stored bytes (raw); of something saved
#                                  with s3saveRDS, its .rds bytes
#   get_bucket(bucket, prefix, max) the objects under prefix, sorted by key,
#                                  at most max; each has [["Key"]], Size,
#                                  LastModified (what the app reads: Key)
#   object_exists(object, bucket)  TRUE/FALSE, saying the HTTP status the
#                                  way aws.s3 does: a missing key messages
#                                  "Client error: (404) Not Found"; a key in
#                                  .mem_prohibido answers 403 (and its read
#                                  fails), as S3 without permission does
# A missing key stops with "NoSuchKey", as S3 does.
# =============================================================================
suppressMessages({ library(dplyr); library(tibble) })
`%||%` <- function(a, b) if (is.null(a)) b else a
.mem <- new.env(); .mem_falla <- character(); .mem_escrituras <- 0L; .mem_subidas <- 0L
.mem_cabezas <- list()   # AWS1b: head_object calls per key (s3_memoria_cabezas())
s3_memoria_cabezas <- function() .mem_cabezas
.mem_falla_escritura <- character(); .mem_falla_lista <- character(); .mem_prohibido <- character()
.mem_falla_cabeza <- character()   # keys whose HEAD (object_exists) fails like the network
.mem_falla_veces <- integer()      # key -> how many more reads fail before it answers (a transient error)
.mem_orig <-lapply(stats::setNames(nm = c("s3readRDS", "s3saveRDS", "object_exists", "put_object", "get_object",
                                           "get_bucket", "head_object")),
                    function(nm) get(nm, asNamespace("aws.s3")))
s3_memoria_restaurar <- function()
  for (nm in names(.mem_orig)) utils::assignInNamespace(nm, .mem_orig[[nm]], "aws.s3")
reg.finalizer(.mem, function(e) s3_memoria_restaurar(), onexit = TRUE)

# What put_object stored: the bytes, marked, so s3readRDS can tell them from
# an R object saved with s3saveRDS (in S3 both are just bytes).
.mem_bytes <- function(b) structure(list(bytes = b), class = "s3_memoria_bytes")
.mem_rds_bytes <- function(x) {
  tf <- tempfile(fileext = ".rds"); on.exit(unlink(tf))
  saveRDS(x, tf); readBin(tf, "raw", file.info(tf)$size)
}
.mem_leer <- function(object) {
  if (!is.na(.mem_falla_veces[object]) && .mem_falla_veces[object] > 0L) {
    .mem_falla_veces[object] <<- .mem_falla_veces[object] - 1L
    stop("simulated S3 timeout (transient)")
  }
  if (object %in% .mem_falla) stop("simulated S3 timeout")
  if (object %in% .mem_prohibido) stop("simulated S3 AccessDenied (403)")
  if (!exists(object, envir = .mem, inherits = FALSE)) stop("NoSuchKey")
  get(object, envir = .mem)
}
.mem_escribir <- function(object, valor) {
  if (object %in% .mem_falla_escritura) stop("simulated S3 write failure")
  .mem_escrituras <<- .mem_escrituras + 1L; assign(object, valor, envir = .mem)
  .mem_version <<- .mem_version + 1L; assign(object, sprintf("v%d", .mem_version), envir = .mem_etag)
  invisible(TRUE)
}
# AWS1: every stored object has an ETag (a new one per write), HEAD gives it,
# and the writes honour If-Match / If-None-Match as S3 does: a 412 (httr's
# condition classes), nothing stored or counted.
#   .mem_antes_de_escribir: NULL, or function(object) run at the start of
#     every s3saveRDS / put_object -- "another process wrote in between"; it
#     writes with s3_memoria_escribir_otro(), which moves the ETag.
.mem_etag <- new.env(); .mem_version <- 0L; .mem_antes_de_escribir <- NULL
s3_memoria_escribir_otro <- function(object, valor) .mem_escribir(object, valor)
.mem_412 <- function() stop(structure(class = c("http_412", "http_400", "http_error", "error", "condition"),
                                      list(message = "Precondition Failed (HTTP 412).", call = NULL)))
.mem_condicion <- function(object, headers) {
  if (is.function(.mem_antes_de_escribir)) .mem_antes_de_escribir(object)
  existe <- exists(object, envir = .mem, inherits = FALSE)
  if (identical(headers[["If-None-Match"]], "*") && existe) .mem_412()
  im <- headers[["If-Match"]]
  # If-Match on an object that is not there: S3 answers 404, not 412 (dev sonda 2026-12-08).
  if (!is.null(im) && !existe)
    stop(structure(class = c("http_404", "http_400", "http_error", "error", "condition"),
                   list(message = "Not Found (HTTP 404).", call = NULL)))
  # An object a test put straight into .mem (no write) has the implicit ETag "v0", as head_object says.
  if (!is.null(im) && (!identical(get0(object, envir = .mem_etag, inherits = FALSE) %||% "v0", im))) .mem_412()
  invisible(TRUE)
}

# The seven fakes, kept in .mem_falsos so s3_memoria_reinstalar() can put them
# back after code that swaps aws.s3 itself (a dry-run script replaces the
# writes with stop()).
.mem_falsos <- list()
.mem_falsos$s3readRDS <- function(object, bucket, ...) {
  x <- .mem_leer(object)
  if (!inherits(x, "s3_memoria_bytes")) return(x)
  tf <- tempfile(fileext = ".rds"); on.exit(unlink(tf))
  writeBin(x$bytes, tf); readRDS(tf)
}
# headers: If-None-Match "*" is honoured as S3 does -- the object already
# there answers 412 (httr's condition classes), nothing stored or counted.
.mem_falsos$s3saveRDS <- function(x, object, bucket, ..., headers = list()) {
  .mem_condicion(object, headers)
  .mem_escribir(object, x)
}
# As aws.s3's HEAD: TRUE with the etag attribute; FALSE with the status in a
# message; a network error stops.
.mem_falsos$head_object <- function(object, bucket, ...) {
  .mem_cabezas[[object]] <<- (.mem_cabezas[[object]] %||% 0L) + 1L   # AWS1b: HEADs per key
  if (object %in% .mem_falla_cabeza) stop("simulated network error (HEAD)")
  if (object %in% .mem_prohibido) { message("Client error: (403) Forbidden"); return(FALSE) }
  if (exists(object, envir = .mem, inherits = FALSE))
    return(structure(TRUE, etag = paste0('"', get0(object, envir = .mem_etag, inherits = FALSE) %||% "v0", '"')))
  message("Client error: (404) Not Found"); FALSE
}
# As aws.s3's HEAD: FALSE for any non-success, with the status in a message.
.mem_falsos$object_exists <- function(object, bucket, ...) {
  if (object %in% .mem_falla_cabeza) stop("simulated network error (HEAD)")
  if (object %in% .mem_prohibido) { message("Client error: (403) Forbidden"); return(FALSE) }
  if (exists(object, envir = .mem, inherits = FALSE)) return(TRUE)
  message("Client error: (404) Not Found"); FALSE
}
# .mem_subidas: how many put_object calls stored something (the offline
# queue's replay and .s3_write's fallback upload this way).
# As aws.s3 0.3.22 (T42): `what` takes raw bytes; `file` is a PATH -- raw
# bytes there fail with the library's own "invalid filename argument" (the
# job's test HTML did, and this fake used to accept it).
.mem_falsos$put_object <- function(what, object, bucket, ..., file, headers = list()) {
  .mem_condicion(object, headers)
  if (!missing(file)) {
    if (!is.character(file) || length(file) != 1L) stop("invalid filename argument")
    b <- readBin(file, "raw", file.info(file)$size)
  } else {
    if (!is.raw(what)) stop("Invalid payload of `what' - must be a raw vector, character vector or a connection")
    b <- what
  }
  .mem_escribir(object, .mem_bytes(b))
  .mem_subidas <<- .mem_subidas + 1L
  invisible(TRUE)
}
.mem_falsos$get_object <- function(object, bucket, ...) {
  x <- .mem_leer(object)
  if (inherits(x, "s3_memoria_bytes")) x$bytes else .mem_rds_bytes(x)
}
.mem_falsos$get_bucket <- function(bucket, prefix = NULL, max = NULL, ...) {
  prefix <- prefix %||% ""
  if (prefix %in% .mem_falla_lista) stop("simulated S3 timeout (listing)")
  llaves <- sort(ls(.mem, all.names = TRUE), method = "radix")   # by bytes, as S3 lists (not the locale's order)
  llaves <- llaves[startsWith(llaves, prefix)]
  if (!is.null(max) && length(llaves) > max) llaves <- utils::head(llaves, max)
  objetos <- lapply(llaves, function(k) {
    x <- get(k, envir = .mem)
    tam <- length(if (inherits(x, "s3_memoria_bytes")) x$bytes else .mem_rds_bytes(x))
    structure(list(Key = k, LastModified = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"),
                   ETag = "", Size = tam, StorageClass = "STANDARD", Bucket = bucket), class = "s3_object")
  })
  structure(stats::setNames(objetos, rep("Contents", length(objetos))), class = "s3_bucket")
}
s3_memoria_reinstalar <- function()
  for (nm in names(.mem_falsos)) utils::assignInNamespace(nm, .mem_falsos[[nm]], "aws.s3")
s3_memoria_reinstalar()

Sys.setenv(S3_BUCKET = "fake-bucket", CLIENT_ID = "acme")
for (e in parse("R/global.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "S3_KEYS"))
    eval(e, globalenv())
suppressMessages(source("R/persistence.R"))

# log_action() queues its audit rows and writes them ~2 s later (later::later,
# R/app_audit.R). A row queued by one case used to land after the next case's
# reset and count as that case's write (T38b: test_pasivos_fecha_requerida
# failed now and then, more under load). The reset flushes the queue first,
# into the store the row belongs to; if that case left a simulated write
# failure on, the row goes back to the queue and is flushed again without it.
.mem_vaciar_auditoria <- function() {
  if (!exists(".audit_pending", envir = globalenv()) || !exists(".audit_flush_pending", envir = globalenv()))
    return(invisible())
  pendientes <- function() Filter(function(cid) !is.null(.audit_pending[[cid]]), ls(.audit_pending))
  for (intento in 1:2) {
    cids <- pendientes()
    if (!length(cids)) break
    if (intento == 2L) {
      .mem_falla <<- character(); .mem_falla_escritura <<- character(); .mem_prohibido <<- character()
      .mem_falla_cabeza <<- character()
    }
    for (cid in cids) suppressMessages(.audit_flush_pending(cid))
  }
  if (length(pendientes())) message("s3_memoria_reset: audit rows still queued for ", paste(pendientes(), collapse = ", "))
  invisible()
}

# AWS1: the app's ETag registry belongs to the store just emptied; a new
# store never inherits the versions read from the old one. A test that empties
# .mem by hand (rm(list = ls(.mem))) calls this too.
s3_memoria_olvidar_etags <- function() {
  for (env in Filter(Negate(is.null), list(get0(".s3_etag_escritura", mode = "environment"))))
    rm(list = ls(env, all.names = TRUE), envir = env)
  invisible(TRUE)
}
s3_memoria_reset <- function() {
  .mem_vaciar_auditoria()
  rm(list = ls(.mem, all.names = TRUE), envir = .mem); .mem_falla <<- character(); .mem_escrituras <<- 0L
  .mem_subidas <<- 0L; .mem_cabezas <<- list()
  .mem_falla_escritura <<- character(); .mem_falla_lista <<- character(); .mem_prohibido <<- character()
  .mem_falla_cabeza <<- character(); .mem_falla_veces <<- integer()
  rm(list = ls(.mem_etag, all.names = TRUE), envir = .mem_etag); .mem_antes_de_escribir <<- NULL
  s3_memoria_olvidar_etags()
  for (env in Filter(Negate(is.null), list(get0(".s3_preload_cache"), get0(".s3_missing_cache"), get0(".s3_filas"))))
    rm(list = ls(env), envir = env)
  if (exists(".app_data_cache")) {   # a list in the app (R/global.R); an env in some tests
    if (is.environment(.app_data_cache)) rm(list = ls(.app_data_cache), envir = .app_data_cache)
    else assign(".app_data_cache", list(), envir = globalenv())
  }
}
