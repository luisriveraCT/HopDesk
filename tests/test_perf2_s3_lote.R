# =============================================================================
# tests/test_perf2_s3_lote.R  (PERF2)
# R/s3_lote.R: many S3 GETs in one curl::multi batch, each key ending in
# exactly one of three states (tablas/reportes/PERF0_p3_cache_paso0.md §a):
#   ok     200 + an RDS body: the value, as aws.s3::s3readRDS() returns it;
#   falta  404 with NoSuchKey: it really does not exist;
#   no_se  everything else (403 -- what S3 says without s3:ListBucket --,
#          5xx, network, timeout, a body that is not an RDS, a 404 without
#          NoSuchKey, no credentials, a custom endpoint, a transport that
#          fails whole). A2: never stored, neither as a value nor as missing.
# No network: a fake transport, except section T (curl to a closed local
# port). Section R (opt-in, PERF2_RED=1, dev bucket only) compares the batch
# with aws.s3::s3readRDS() on real keys.
# Run from project root:  Rscript tests/test_perf2_s3_lote.R
# =============================================================================
cat("=== test_perf2_s3_lote ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
source("R/s3_lote.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# Credentials for signing only (never sent anywhere in A-L).
Sys.setenv(AWS_ACCESS_KEY_ID = "AKIAPRUEBA000000000", AWS_SECRET_ACCESS_KEY = "secreto/de/prueba",
           AWS_DEFAULT_REGION = "us-east-1", AWS_SESSION_TOKEN = "")
Sys.unsetenv("AWS_S3_ENDPOINT")
options(hopdesk.s3_lote_lector = NULL, hopdesk.s3_lote_cubeta_permitida = NULL)
B <- "cubeta-prueba"

rds <- function(x) { f <- tempfile(); saveRDS(x, f); on.exit(unlink(f)); readBin(f, "raw", file.size(f)) }
xml <- function(code) charToRaw(sprintf("<?xml version=\"1.0\"?><Error><Code>%s</Code><Message>m</Message></Error>", code))
resp <- function(st, body = raw(0), etag = NULL) list(status_code = st,
  headers = if (is.null(etag)) list() else list(etag = sprintf("\"%s\"", etag)), content = body)
# A fake transport answering from a table keyed by object key; records what it got.
falso <- function(tabla) {
  e <- new.env(); e$vistas <- NULL; e$conexiones <- NA
  e$f <- function(peticiones, conexiones, timeout) {
    e$vistas <- peticiones; e$conexiones <- conexiones
    stats::setNames(lapply(names(peticiones), function(k) tabla[[k]]), names(peticiones))
  }
  e
}

df1 <- data.frame(id = 1:3, monto = c(10.5, 20, 30))
tabla <- list(
  "acme/ok.rds"        = resp(200L, rds(df1), etag = "abc123"),
  "acme/falta.rds"     = resp(404L, xml("NoSuchKey")),
  "acme/prohibido.rds" = resp(403L, xml("AccessDenied")),
  "acme/sin_cubeta.rds"= resp(404L, xml("NoSuchBucket")),
  "acme/caido.rds"     = resp(500L, xml("InternalError")),
  "acme/red.rds"       = list(status_code = -1L, headers = list(), content = raw(0)),
  "acme/basura.rds"    = resp(200L, charToRaw("esto no es un RDS")),
  "acme/lento.rds"     = NULL)
T1 <- falso(tabla)
r <- s3_lote_leer(names(tabla), bucket = B, transporte = T1$f)
est <- function(k) r[[k]]$estado

# ── A: the three states ─────────────────────────────────────────────────────
ok("A1 200 + RDS: ok, with the value as saved", identical(est("acme/ok.rds"), "ok") && identical(r[["acme/ok.rds"]]$valor, df1))
ok("A2 ... and the ETag without quotes", identical(r[["acme/ok.rds"]]$etag, "abc123"))
ok("A3 404 NoSuchKey: falta", identical(est("acme/falta.rds"), "falta"))
ok("A4 403 (what S3 says without s3:ListBucket): no_se, never falta", identical(est("acme/prohibido.rds"), "no_se"))
ok("A5 404 without NoSuchKey (NoSuchBucket): no_se", identical(est("acme/sin_cubeta.rds"), "no_se"))
ok("A6 500: no_se", identical(est("acme/caido.rds"), "no_se"))
ok("A7 a network error (curl fail): no_se", identical(est("acme/red.rds"), "no_se"))
ok("A8 200 with a body that is not an RDS: no_se", identical(est("acme/basura.rds"), "no_se"))
ok("A9 no answer at all (slow, cancelled): no_se", identical(est("acme/lento.rds"), "no_se"))
ok("A10 every key answered, in the order given", identical(names(r), names(tabla)))
ok("A11 only 'ok' carries a value", all(vapply(r[names(r) != "acme/ok.rds"], function(x) is.null(x$valor), logical(1))))
ok("A12 a reason never holds a message: fixed phrases or a status",
   all(vapply(r, function(x) is.na(x$motivo) || x$motivo %in% c("error de red", "404 sin NoSuchKey", "no es un RDS",
         "sin respuesta") || grepl("^HTTP [0-9]{3}$", x$motivo), logical(1))))

# uncompressed-gzip bodies, as s3readRDS() also reads them
gz <- memCompress(serialize(df1, NULL), "gzip")
r_gz <- s3_lote_leer("acme/gz.rds", bucket = B, transporte = falso(list("acme/gz.rds" = resp(200L, gz)))$f)
ok("A13 a gzip-compressed serialize() body reads like s3readRDS() does", identical(r_gz[[1]]$valor, df1))
r_null <- s3_lote_leer("acme/nulo.rds", bucket = B, transporte = falso(list("acme/nulo.rds" = resp(200L, rds(NULL))))$f)
ok("A14 an object that IS NULL in S3: ok (a stored NULL, not a failure)", identical(r_null[[1]]$estado, "ok") && is.null(r_null[[1]]$valor))

# ── B: the whole batch fails ────────────────────────────────────────────────
rb <- s3_lote_leer(c("acme/a.rds", "acme/b.rds"), bucket = B, transporte = function(...) stop("curl roto"))
ok("B1 a transport that fails whole: every key no_se", all(vapply(rb, function(x) x$estado, "") == "no_se"))
viejo <- .s3_lote_destino
.s3_lote_destino <- function(bucket) NULL
rb2 <- s3_lote_leer(c("acme/a.rds"), bucket = B, transporte = function(...) stop("no debe llamarse"))
.s3_lote_destino <- viejo
ok("B2 no destination/credentials: no_se, nothing requested", identical(rb2[[1]]$estado, "no_se"))
Sys.setenv(AWS_S3_ENDPOINT = "minio.local:9000")
ok("B3 a custom endpoint is left to aws.s3 (no destination)", is.null(.s3_lote_destino(B)))
Sys.unsetenv("AWS_S3_ENDPOINT")
ok("B4 an empty bucket name: no destination", is.null(.s3_lote_destino("")))
ok("B5 no keys: an empty list, nothing requested", identical(s3_lote_leer(character(), bucket = B,
   transporte = function(...) stop("no")), list()))

# ── C: storing by state (A2) ────────────────────────────────────────────────
guardados <- list(); faltas <- character()
n <- s3_lote_guardar(r, guardar = function(k, v) guardados[[k]] <<- v, marcar_falta = function(k) faltas <<- c(faltas, k))
ok("C1 only 'ok' is stored as a value", identical(names(guardados), "acme/ok.rds") && identical(guardados[[1]], df1))
ok("C2 only a confirmed 404 is marked missing", identical(faltas, "acme/falta.rds"))
ok("C3 a 403 / network / 5xx / garbage / no answer is stored NOWHERE",
   !any(c("acme/prohibido.rds", "acme/red.rds", "acme/caido.rds", "acme/basura.rds", "acme/lento.rds", "acme/sin_cubeta.rds") %in%
        c(names(guardados), faltas)))
ok("C4 counts by state", identical(as.integer(n), c(1L, 1L, 6L)))
g2 <- list(); f2 <- character()
s3_lote_guardar(r, guardar = function(k, v) g2[[k]] <<- v, marcar_falta = function(k) f2 <<- c(f2, k),
                nombre = function(k) sub("^[^/]+/", "", k))
ok("C5 a name mapper, if given, applies to values", identical(names(g2), "ok.rds"))
ok("C6 ... but missing keys are ALWAYS marked by the full key (.s3_missing_cache is keyed so)",
   identical(f2, "acme/falta.rds"))

# ── D: two clients never cross ──────────────────────────────────────────────
t2 <- list("acme/tabla.rds" = resp(200L, rds(data.frame(c = "acme"))), "beta/tabla.rds" = resp(200L, rds(data.frame(c = "beta"))))
T2 <- falso(t2)
r2 <- s3_lote_leer(c("acme/tabla.rds", "beta/tabla.rds"), bucket = B, transporte = T2$f)
g <- list(); s3_lote_guardar(r2, guardar = function(k, v) g[[k]] <<- v, marcar_falta = function(k) NULL)
ok("D1 the same file of two clients: two requests, two paths",
   identical(vapply(T2$vistas, function(p) sub("^https://[^/]+", "", p$url), ""),
             c("acme/tabla.rds" = "/cubeta-prueba/acme/tabla.rds", "beta/tabla.rds" = "/cubeta-prueba/beta/tabla.rds")))
ok("D2 ... stored under each full key with its own client's data",
   identical(g[["acme/tabla.rds"]]$c, "acme") && identical(g[["beta/tabla.rds"]]$c, "beta"))
# staff jumping to a client: hd-admin's and the client's keys in one batch
t3 <- list("hd-admin/x.rds" = resp(200L, rds("admin")), "beta/x.rds" = resp(404L, xml("NoSuchKey")))
r3 <- s3_lote_leer(names(t3), bucket = B, transporte = falso(t3)$f)
ok("D3 staff jump: hd-admin's value never fills the client's missing key",
   identical(r3[["hd-admin/x.rds"]]$valor, "admin") && identical(r3[["beta/x.rds"]]$estado, "falta") && is.null(r3[["beta/x.rds"]]$valor))

# ── E: the request (URL, signature) ─────────────────────────────────────────
d <- .s3_lote_destino(B)
p <- .s3_lote_peticion("acme/con espacio.rds", B, d, ahora = as.POSIXct("2026-12-04 12:00:00", tz = "UTC"))
ok("E1 path style on s3.amazonaws.com for us-east-1, each segment encoded",
   identical(p$url, "https://s3.amazonaws.com/cubeta-prueba/acme/con%20espacio.rds"))
ok("E2 SigV4 header for this key, day, region and s3",
   grepl("^AWS4-HMAC-SHA256 Credential=AKIAPRUEBA000000000/20261204/us-east-1/s3/aws4_request", p$headers$Authorization))
ok("E3 the date and payload hash headers", identical(p$headers[["x-amz-date"]], "20261204T120000Z") &&
   identical(p$headers[["x-amz-content-sha256"]], "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
ok("E4 no session token header without a token", is.null(p$headers[["x-amz-security-token"]]))
Sys.setenv(AWS_SESSION_TOKEN = "token-temporal", AWS_DEFAULT_REGION = "us-west-2")
d2 <- .s3_lote_destino(B); p2 <- .s3_lote_peticion("acme/a.rds", B, d2)
ok("E5 another region: s3-<region>.amazonaws.com, as aws.s3", startsWith(p2$url, "https://s3-us-west-2.amazonaws.com/cubeta-prueba/"))
ok("E6 a session token goes in the signed headers", identical(p2$headers[["x-amz-security-token"]], "token-temporal"))
Sys.setenv(AWS_SESSION_TOKEN = "", AWS_DEFAULT_REGION = "us-east-1")
ok("E7 the bucket comes from the caller (.s3_bucket() by default, never written here)",
   identical(deparse(formals(s3_lote_leer)$bucket), ".s3_bucket()") && !grepl("antiguedad-rds", paste(deparse(s3_lote_leer), collapse = "")))

raras <- c("acme/con espacio.rds", "acme/año.rds", "acme//doble.rds", "acme/normal_1-2.rds")
T5 <- falso(list("acme/normal_1-2.rds" = resp(200L, rds(1))))
r5 <- s3_lote_leer(raras, bucket = B, transporte = T5$f)
ok("E8 a key with a space, an accent or // is never signed here: no_se, left to aws.s3",
   all(vapply(r5[1:3], function(x) x$estado, "") == "no_se") && identical(names(T5$vistas), "acme/normal_1-2.rds"))
ok("E9 ... while the plain one in the same batch is read", identical(r5[["acme/normal_1-2.rds"]]$estado, "ok"))
ok("E10 every S3_KEYS file name of the app is plain ASCII (all go in the batch)", local({
  for (e in parse("R/global.R", keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
      eval(e)
  all(.s3_lote_llave_simple(paste0("networks/", c(unlist(S3_KEYS), unlist(S3_KEYS_CRITICAL)))))
}))

# ── F: connections and timeout ──────────────────────────────────────────────
T4 <- falso(list("acme/a.rds" = resp(200L, rds(1))))
invisible(s3_lote_leer("acme/a.rds", bucket = B, conexiones = 64L, transporte = T4$f))
ok("F1 connections are capped (asked 64)", identical(T4$conexiones, S3_LOTE_CONEXIONES_MAX))
invisible(s3_lote_leer("acme/a.rds", bucket = B, conexiones = 0L, transporte = T4$f))
ok("F2 ... and never below 1", identical(T4$conexiones, 1L))

# ── G: the start test's hooks (tests/helpers/arranque_app.R) ────────────────
DEV <- "antiguedad-rds-dev"
lector_arranque <- function(llave, bucket) {   # what arranque_app.R's patched s3readRDS does
  if (!identical(bucket, DEV)) stop("NoSuchKey (prueba de arranque: solo se lee ", DEV, "): ", llave)
  if (identical(llave, "acme/no_hay.rds")) stop("Not Found (HTTP 404).")
  if (identical(llave, "acme/roto.rds")) stop("Forbidden (HTTP 403).")
  paste("leido", llave)
}
options(hopdesk.s3_lote_lector = lector_arranque)
rg <- s3_lote_leer(c("acme/a.rds", "acme/no_hay.rds", "acme/roto.rds"), bucket = DEV, transporte = function(...) stop("curl no"))
ok("G1 with the hook, no curl at all: each key through the lector", identical(rg[["acme/a.rds"]]$valor, "leido acme/a.rds"))
ok("G2 ... a 404 from the lector is falta, a 403 no_se",
   identical(rg[["acme/no_hay.rds"]]$estado, "falta") && identical(rg[["acme/roto.rds"]]$estado, "no_se"))
rg2 <- s3_lote_leer(c("acme/a.rds"), bucket = "antiguedad-rds-prod", transporte = function(...) stop("curl no"))
ok("G3 the net still closes: a bucket other than dev is falta, never read", identical(rg2[[1]]$estado, "falta") && is.null(rg2[[1]]$valor))
options(hopdesk.s3_lote_lector = NULL, hopdesk.s3_lote_cubeta_permitida = DEV)
llamado <- FALSE
rg3 <- s3_lote_leer(c("acme/a.rds"), bucket = "antiguedad-rds-prod", transporte = function(...) { llamado <<- TRUE; list() })
ok("G4 cubeta_permitida: another bucket is falta and no request is made", identical(rg3[[1]]$estado, "falta") && !llamado)
options(hopdesk.s3_lote_cubeta_permitida = NULL)

# ── H: nothing is logged but counts ─────────────────────────────────────────
salida <- character()
withCallingHandlers(invisible(s3_lote_leer(names(tabla), bucket = B, transporte = T1$f)),
  message = function(m) { salida <<- c(salida, conditionMessage(m)); invokeRestart("muffleMessage") },
  warning = function(w) { salida <<- c(salida, conditionMessage(w)); invokeRestart("muffleWarning") })
ok("H1 the batch itself prints, messages and warns nothing", !length(salida))
s <- s3_lote_resumen(r, 1.234)
ok("H2 the summary line has counts only (no key, no URL)",
   identical(s, "8 objects: 1 ok, 1 missing, 6 unknown in 1.2s") && !grepl("acme|https|AWS4", s))
ok("H3 the code never logs a conditionMessage or a header",
   !grepl("message\\(.*(conditionMessage|Authorization|\\$url)", paste(readLines("R/s3_lote.R"), collapse = "\n")))

# ── T: the real transport, offline (a closed local port) ────────────────────
pet <- list("acme/x.rds" = list(llave = "acme/x.rds", url = "http://127.0.0.1:1/cubeta/acme/x.rds", headers = list(`x-amz-date` = "x")))
t0 <- proc.time()[["elapsed"]]
rt <- .s3_lote_transporte_curl(pet, conexiones = 2L, timeout = 3)
ok("T1 curl to a closed port: a failure, not an error", identical(rt[["acme/x.rds"]]$status_code, -1L))
ok("T2 ... classified no_se", identical(.s3_lote_clasificar(rt[["acme/x.rds"]])$estado, "no_se"))
ok("T3 ... within the timeout", (proc.time()[["elapsed"]] - t0) < 10)

# ── M: a test with the in-memory S3 (tests/helpers/s3_memoria.R swaps aws.s3) ──
# The batch reads through the swap, never the network. s3_memoria restores aws.s3
# at the end (s3_memoria_restaurar()), before section R uses the real one.
ok("M1 aws.s3 untouched: not seen as swapped", !.s3_lote_aws_sustituido())
source("tests/helpers/s3_memoria.R")
options(hopdesk.s3_lote_lector = NULL, hopdesk.s3_lote_cubeta_permitida = NULL)
s3_memoria_reset(); assign("acme/a.rds", data.frame(m = "memoria"), envir = .mem)
red <- FALSE
rm5 <- s3_lote_leer(c("acme/a.rds", "acme/no_hay.rds"), bucket = B, transporte = function(...) { red <<- TRUE; list() })
ok("M2 with the in-memory S3: the batch reads through it, the transport (network) never called",
   .s3_lote_aws_sustituido() && !red && identical(rm5[["acme/a.rds"]]$valor$m, "memoria") &&
   identical(rm5[["acme/no_hay.rds"]]$estado, "falta"))
s3_memoria_restaurar()
ok("M3 ... and aws.s3 is restored", !.s3_lote_aws_sustituido())

# ── R (opt-in): the batch reads what aws.s3::s3readRDS() reads, on dev ──────
if (identical(Sys.getenv("PERF2_RED"), "1")) {
  # The dev credentials: the checkout whose .Renviron is dev's (a worktree has none).
  Sys.unsetenv(c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN"))
  dir_env <- Sys.getenv("PERF2_RED_DIR", ".")
  for (f in file.path(dir_env, c(".Renviron", ".Renviron.local"))) if (file.exists(f)) readRenviron(f)
  Sys.setenv(S3_BUCKET = DEV)
  llaves <- strsplit(Sys.getenv("PERF2_RED_LLAVES", "networks/empresas.rds,networks/no_existe_perf2.rds"), ",")[[1]]
  rr <- s3_lote_leer(llaves, bucket = DEV)
  for (k in llaves) {
    ref <- tryCatch(list(ok = TRUE, v = aws.s3::s3readRDS(object = k, bucket = DEV)), error = function(e) list(ok = FALSE))
    if (isTRUE(ref$ok)) ok(paste("R ok igual que s3readRDS:", k), identical(rr[[k]]$estado, "ok") && identical(rr[[k]]$valor, ref$v))
    else ok(paste("R falta donde s3readRDS falla por 404:", k), identical(rr[[k]]$estado, "falta"))
  }
}

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
