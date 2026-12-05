# =============================================================================
# R/s3_lote.R  (PERF2)
# Read many S3 objects at once: one batch of signed GETs over curl::multi
# instead of one aws.s3::s3readRDS() after another. Measured on dev
# (tablas/reportes/PERF0_p2_s3_paralelo.md): 51 GETs of a session took 5.2 s
# in series and 1.35 s with 8 connections, at the same CPU. What costs is the
# number of round trips, not the bytes or the HTTP client.
#
# Read only. Every key ends in exactly one of three states:
#   "ok"     S3 answered 200 and the body is an RDS: `valor` holds it, as
#            aws.s3::s3readRDS() would return it, and `etag` its version.
#   "falta"  S3 answered 404 with <Code>NoSuchKey</Code>: the object really
#            does not exist. (The app's roles have s3:ListBucket, see
#            s3_objeto_existe() in R/persistence.R; without it S3 says 403,
#            which is "no_se" here: fail closed.)
#   "no_se"  anything else: 403, 5xx, a 404 without NoSuchKey (a missing
#            bucket), a network error or timeout, a body that is not an RDS,
#            no credentials, a non-AWS endpoint. A2: a read that failed is
#            NEVER an empty table and never "missing" -- the caller caches
#            nothing for it, and that key's own load_*() goes the usual way
#            (.s3_read_raw_with_retry(), with its retries).
# No retries here on purpose: "no_se" falls back to the path that has them.
#
# The URL and the signature are the ones aws.s3 builds by default (path
# style, s3.amazonaws.com for us-east-1, s3-<region>.amazonaws.com otherwise;
# SigV4 by aws.signature with the same credential lookup), so the batch
# reads exactly what s3readRDS() would.
#
# Nothing is logged but counts: never a URL (it is signed), a header or an
# error's message -- a reason is a fixed phrase or an HTTP status.
#
# Two hooks, for tests/helpers/arranque_app.R (the real app on dev):
#   options(hopdesk.s3_lote_lector = function(llave, bucket) ...): read each
#     key with it, one after another, instead of curl. The start test passes
#     its patched aws.s3::s3readRDS, so its net (dev only) and its modes
#     (ARR_MODO = vacio, forced theme/tier/policy) still hold: a direct curl
#     would go round them. An error mentioning NoSuchKey / 404 is "falta",
#     any other error "no_se".
#   options(hopdesk.s3_lote_cubeta_permitida = "<bucket>"): curl, but any
#     other bucket answers "falta" without a request (for measuring).
# And with neither: if aws.s3::s3readRDS is not aws.s3's own (a test swapped
# it for an in-memory S3), the batch reads through the swap the same way --
# a test never reaches the network through the batch.
# =============================================================================

S3_LOTE_ESTADOS <- c("ok", "falta", "no_se")
S3_LOTE_CONEXIONES_MAX <- 10L

# Read `llaves` (full keys, "<client>/<file>.rds") from `bucket`. Returns a
# list named by key, in the order given (duplicates read once), each element
# list(estado, valor, etag, status, motivo). `transporte` does the HTTP: a
# function(peticiones, conexiones, timeout) -> one response per request,
# list(status_code, headers (named, lower case), content (raw)); tests pass
# a fake one. `timeout` is per request: a slow one is "no_se" and does not
# hold up the others.
s3_lote_leer <- function(llaves, bucket = .s3_bucket(), conexiones = 8L, timeout = 20,
                         transporte = .s3_lote_transporte_curl) {
  llaves <- unique(as.character(llaves))
  if (!length(llaves)) return(list())
  res1 <- function(estado, motivo) list(estado = estado, valor = NULL, etag = NA_character_,
                                        status = NA_integer_, motivo = motivo)
  sin <- function(motivo, estado = "no_se") stats::setNames(lapply(llaves, function(k) res1(estado, motivo)), llaves)
  lector <- getOption("hopdesk.s3_lote_lector")
  permitida <- getOption("hopdesk.s3_lote_cubeta_permitida")
  if (!is.function(lector) && is.null(permitida) && .s3_lote_aws_sustituido())
    lector <- function(llave, bucket) aws.s3::s3readRDS(object = llave, bucket = bucket)
  if (is.function(lector)) return(.s3_lote_por_lector(llaves, bucket, lector))
  if (!is.null(permitida) && !identical(as.character(bucket)[1], as.character(permitida)[1]))
    return(sin("cubeta no permitida", estado = "falta"))
  conexiones <- max(1L, min(as.integer(conexiones), get0("S3_LOTE_CONEXIONES_MAX", ifnotfound = 10L)))
  dest <- tryCatch(.s3_lote_destino(bucket), error = function(e) NULL)
  if (is.null(dest)) return(sin("sin destino o credenciales"))
  # Only plain ASCII keys are signed here: an accent or a space could be
  # encoded differently from aws.s3 and come back 403 -- safe ("no_se") but a
  # wasted trip. Those go to aws.s3 directly, as today.
  simples <- llaves[.s3_lote_llave_simple(llaves)]
  out <- stats::setNames(lapply(llaves, function(k) res1("no_se", "llave no ASCII")), llaves)
  if (!length(simples)) return(out)
  peticiones <- tryCatch(lapply(simples, function(k) .s3_lote_peticion(k, bucket, dest)),
                         error = function(e) NULL)
  if (is.null(peticiones)) return(sin("no se pudo firmar"))
  names(peticiones) <- simples
  resp <- tryCatch(transporte(peticiones, conexiones = conexiones, timeout = timeout),
                   error = function(e) NULL)
  if (is.null(resp)) return(sin("el transporte fallo"))
  for (k in simples) out[[k]] <- .s3_lote_clasificar(resp[[k]])
  out
}

# TRUE when aws.s3::s3readRDS is not the package's own function (a test's
# in-memory S3, tests/helpers/arranque_app.R's dev-only net).
.s3_lote_aws_sustituido <- function()
  !identical(environment(get("s3readRDS", envir = asNamespace("aws.s3"))), asNamespace("aws.s3"))

# A key the batch signs itself: letters, digits and . _ - / only.
.s3_lote_llave_simple <- function(llaves) grepl("^[A-Za-z0-9._/-]+$", llaves) & !grepl("//", llaves, fixed = TRUE)

# Where and as whom: the endpoint aws.s3 would use and the credentials it
# would find. NULL (-> every key "no_se") for a non-AWS endpoint or no key.
.s3_lote_destino <- function(bucket) {
  if (!nzchar(bucket %||% "")) return(NULL)
  base <- Sys.getenv("AWS_S3_ENDPOINT", "s3.amazonaws.com")
  if (!identical(base, "s3.amazonaws.com")) return(NULL)   # a custom endpoint: leave it to aws.s3
  region <- Sys.getenv("AWS_DEFAULT_REGION", "us-east-1")
  cred <- aws.signature::locate_credentials(region = region)
  if (is.null(cred$key) || !nzchar(cred$key) || is.null(cred$secret) || !nzchar(cred$secret)) return(NULL)
  region <- cred$region %||% region
  if (!nzchar(region)) region <- "us-east-1"
  host <- if (region == "us-east-1") "s3.amazonaws.com" else paste0("s3-", region, ".amazonaws.com")
  list(host = host, region = region, cred = cred)
}

# The path of an object, each segment percent-encoded as S3 expects.
.s3_lote_ruta <- function(bucket, llave)
  paste0("/", bucket, "/", paste(vapply(strsplit(llave, "/", fixed = TRUE)[[1]],
                                        utils::URLencode, character(1), reserved = TRUE), collapse = "/"))

# One signed GET: list(llave, url, headers).
.s3_lote_peticion <- function(llave, bucket, dest, ahora = Sys.time()) {
  vacio <- "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"   # sha256("")
  fecha <- format(ahora, "%Y%m%dT%H%M%SZ", tz = "UTC")
  ruta <- .s3_lote_ruta(bucket, llave)
  canon <- list(host = dest$host, `x-amz-content-sha256` = vacio, `x-amz-date` = fecha)
  token <- dest$cred$session_token
  if (!is.null(token) && nzchar(token)) canon[["x-amz-security-token"]] <- token
  firma <- aws.signature::signature_v4_auth(
    datetime = fecha, region = dest$region, service = "s3", verb = "GET", action = ruta,
    query_args = list(), canonical_headers = canon, request_body = "",
    key = dest$cred$key, secret = dest$cred$secret, session_token = token)
  cab <- canon[names(canon) != "host"]
  cab[["Authorization"]] <- firma$SignatureHeader
  list(llave = llave, url = paste0("https://", dest$host, ruta), headers = cab)
}

# The real transport: every request in one curl pool.
.s3_lote_transporte_curl <- function(peticiones, conexiones = 8L, timeout = 30) {
  pool <- curl::new_pool(total_con = conexiones, host_con = conexiones, multiplex = TRUE)
  out <- stats::setNames(vector("list", length(peticiones)), names(peticiones))
  for (k in names(peticiones)) local({
    kk <- k; p <- peticiones[[kk]]
    h <- curl::new_handle(timeout = timeout, connecttimeout = min(10, timeout))
    do.call(curl::handle_setheaders, c(list(h), p$headers))
    curl::curl_fetch_multi(p$url, handle = h, pool = pool,
      done = function(r) out[[kk]] <<- list(status_code = as.integer(r$status_code),
                                            headers = curl::parse_headers_list(r$headers),
                                            content = r$content),
      fail = function(msg) out[[kk]] <<- list(status_code = -1L, headers = list(), content = raw(0)))
  })
  curl::multi_run(pool = pool, timeout = timeout + 5)
  # Whatever is still running past the total: cancelled, and left NULL ("no_se").
  for (h in curl::multi_list(pool)) try(curl::multi_cancel(h), silent = TRUE)
  out
}

# The start test's way: each key with `lector`, in series (see the header).
.s3_lote_por_lector <- function(llaves, bucket, lector) {
  stats::setNames(lapply(llaves, function(k) {
    v <- tryCatch(list(ok = TRUE, valor = lector(k, bucket)), error = function(e)
      list(ok = FALSE, falta = grepl("NoSuchKey|Not Found|\\(404\\)|HTTP 404", conditionMessage(e))))
    if (isTRUE(v$ok)) list(estado = "ok", valor = v$valor, etag = NA_character_, status = 200L, motivo = NA_character_)
    else list(estado = if (isTRUE(v$falta)) "falta" else "no_se", valor = NULL, etag = NA_character_,
              status = NA_integer_, motivo = "lector")
  }), llaves)
}

# One response -> one of the three states.
.s3_lote_clasificar <- function(r) {
  res <- function(estado, valor = NULL, etag = NA_character_, status = NA_integer_, motivo = NA_character_)
    list(estado = estado, valor = valor, etag = etag, status = status, motivo = motivo)
  if (is.null(r) || !is.list(r)) return(res("no_se", motivo = "sin respuesta"))
  st <- suppressWarnings(as.integer(r$status_code %||% NA_integer_))
  if (is.na(st) || st < 0L) return(res("no_se", status = st, motivo = "error de red"))
  if (st == 404L) {
    cuerpo <- tryCatch(rawToChar(r$content %||% raw(0)), error = function(e) "")
    if (grepl("<Code>NoSuchKey</Code>", cuerpo, fixed = TRUE)) return(res("falta", status = st))
    return(res("no_se", status = st, motivo = "404 sin NoSuchKey"))
  }
  if (st != 200L) return(res("no_se", status = st, motivo = paste("HTTP", st)))
  v <- .s3_lote_leer_rds(r$content)
  if (!isTRUE(v$ok)) return(res("no_se", status = st, motivo = "no es un RDS"))
  etag <- r$headers[["etag"]] %||% NA_character_
  res("ok", valor = v$valor, etag = gsub('"', "", as.character(etag)[1], fixed = TRUE), status = st)
}

# The body as aws.s3::s3readRDS() reads it: readRDS() of the bytes, and an
# uncompressed-gzip fallback for "unknown input format".
.s3_lote_leer_rds <- function(bytes) {
  if (!is.raw(bytes) || !length(bytes)) return(list(ok = FALSE))
  tmp <- tempfile(fileext = ".rds"); on.exit(unlink(tmp))
  writeBin(bytes, tmp)
  tryCatch(list(ok = TRUE, valor = readRDS(tmp)), error = function(e) {
    if (!grepl("unknown input format", conditionMessage(e), fixed = TRUE)) return(list(ok = FALSE))
    tryCatch(list(ok = TRUE, valor = unserialize(memDecompress(bytes, "gzip"))),
             error = function(e2) list(ok = FALSE))
  })
}

# Put a batch's answers where the reads will look, by state: "ok" -> guardar(key,
# value); "falta" -> marcar_falta(key); "no_se" -> nothing at all (A2).
# `nombre` maps a full key to the cache name (identity: the preload cache
# is keyed by the full key) and is used for VALUES only: marcar_falta always
# gets the FULL key, on purpose -- .s3_missing_cache is keyed by the full key
# for both readers (.s3_read() looks up .s3_key(key), .s3_read_with() its
# full_key). Returns the counts by state, invisibly.
s3_lote_guardar <- function(res, guardar, marcar_falta, nombre = identity) {
  n <- c(ok = 0L, falta = 0L, no_se = 0L)
  for (k in names(res)) {
    r <- res[[k]]
    if (identical(r$estado, "ok")) guardar(nombre(k), r$valor)
    else if (identical(r$estado, "falta")) marcar_falta(k)
    n[[r$estado]] <- n[[r$estado]] + 1L
  }
  invisible(n)
}

# For app.R: read `llaves` (full keys) in one batch into the preload cache,
# so the session's load_*() calls right after find them there. A key already
# cached is not read again. "ok" is stored, "falta" goes to the missing cache
# (the same 60 s as a 404 in .s3_read_with(), T88-3), "no_se" nowhere.
# Returns the keys it stored, for s3_lote_soltar(). One log line, counts only.
s3_lote_precargar <- function(llaves, etiqueta = "S3 batch", cache = .s3_preload_cache,
                              marcar_falta = .s3_missing_cache_set, ...) {
  llaves <- unique(as.character(llaves))
  llaves <- llaves[!vapply(llaves, exists, logical(1), envir = cache, inherits = FALSE)]
  if (!length(llaves)) return(character())
  t0 <- proc.time()[["elapsed"]]
  res <- s3_lote_leer(llaves, ...)
  puestas <- character()
  s3_lote_guardar(res, guardar = function(k, v) { assign(k, v, envir = cache); puestas <<- c(puestas, k) },
                  marcar_falta = marcar_falta)
  message(sprintf("[LOAD] %s: %s", etiqueta, s3_lote_resumen(res, proc.time()[["elapsed"]] - t0)))
  puestas
}

# Take keys back out of the preload cache: a table another session or process
# may change (sync-registered, SAP snapshots) is only good for the session
# that just read it -- after its load_*() calls, a later reader must go to S3
# as it does today (the 2026-08-20 incident).
s3_lote_soltar <- function(llaves, cache = .s3_preload_cache) {
  llaves <- intersect(as.character(llaves), ls(cache, all.names = TRUE))
  if (length(llaves)) rm(list = llaves, envir = cache)
  invisible(llaves)
}

# One log line for a batch: counts only (no keys, no values).
s3_lote_resumen <- function(res, segundos) {
  est <- vapply(res, function(r) r$estado, character(1))
  sprintf("%d objects: %d ok, %d missing, %d unknown in %.1fs", length(res),
          sum(est == "ok"), sum(est == "falta"), sum(est == "no_se"), segundos)
}
