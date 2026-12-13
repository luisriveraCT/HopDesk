# =============================================================================
# tests/helpers/sin_llaves_reales.R  (T173)
# No real key reaches a test. The Chrome runners used to load the main
# checkout's .Renviron whole, so every test and fixture app inherited the real
# HOPDESK_SECRETS_KEY, the SAP passwords and every token in it; and a child R
# started from PowerShell (no HOME there, so R's ~ is Documents) read
# Documents/.Renviron, which holds production's AWS key and bucket.
#
# hd_sin_llaves_reales(): stops if any variable of this process holds a REAL
# value. It never compares or prints values: it hashes (SHA-256) each value of
# the real env files and each value of this process, and compares hashes. A
# real key copied under another name is caught too. The message names the
# variable and the file line it matches, never the value.
#   A value is REAL when it comes from a real env file (the main checkout's
#   .Renviron, Documents/.Renviron, HD_ENTORNO_REAL) and
#     - its name is not on the allow list below, or
#     - its name is one dev must provide (HD_ENTORNO_DE_DEV: bucket, AWS key,
#       app URL, Resend key) and the value is not a dev file's (the main
#       checkout's .Renviron.local, HD_ENTORNO_DEV): production's bucket and
#       AWS key are real under their own names, with or without a dev file.
#   The other allowed names (CLIENT_ID, TZ, the region, RESEND_FROM_*, the
#   test users) are never real: they are not secrets.
#   Values shorter than 8 characters ("true", "false") are not compared.
#   No real file on this machine (CI): nothing to compare, it passes.
#
# hd_hijos_sin_renviron_usuario(): points R_ENVIRON_USER at an empty file, so
# no child R of this process (callr, or Rscript without --vanilla) reads a
# user .Renviron -- Documents/.Renviron included. callr copies that file into
# the child's environ; R itself honors the variable.
#
# Used by start_bg_app() (tests/helpers/live_app_harness.R) in the test
# process and inside the app's process, and by tests/helpers/arranque_app.R.
# The runners do their part first (hopdesk_coord tablas/scripts/
# entorno_pruebas.R: the same allow list, a test HOPDESK_SECRETS_KEY).
# =============================================================================

# What a test may receive (same list as the runners' entorno_pruebas.R).
HD_ENTORNO_PERMITIDAS <- c(
  "S3_BUCKET", "AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_DEFAULT_REGION",
  "HOPDESK_TEST_USER", "HOPDESK_TEST_PASS", "HOPDESK_TEST_CLIENTE_USER", "HOPDESK_TEST_CLIENTE_PASS",
  "RESEND_API_KEY", "CLIENT_ID", "TZ", "HOPDESK_APP_URL", "RESEND_FROM_EMAIL", "RESEND_FROM_NAME")
# Allowed only with dev's value: production's value under these names is real.
HD_ENTORNO_DE_DEV <- c("S3_BUCKET", "AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "HOPDESK_APP_URL", "RESEND_API_KEY")

# Every NAME=value line of an env file, with its line number. Values stay in
# this function's result only; nothing is printed.
.hd_lee_entorno <- function(f) {
  l <- readLines(f, warn = FALSE)
  i <- grep("^[[:space:]]*[A-Za-z_][A-Za-z0-9_]*[[:space:]]*=", l)
  v <- trimws(sub("^[^=]*=", "", l[i]))
  data.frame(archivo = f, linea = i, nombre = trimws(sub("=.*$", "", l[i])),
             valor = gsub("^[\"']|[\"']$", "", v), stringsAsFactors = FALSE)
}

# The real and dev env files of this machine: the main checkout of this
# worktree (git's common dir), the user's Documents, and the paths in
# HD_ENTORNO_REAL / HD_ENTORNO_DEV (separated by ";").
.hd_archivos_entorno <- function() {
  comun <- tryCatch(suppressWarnings(system2("git", c("rev-parse", "--path-format=absolute", "--git-common-dir"),
                                             stdout = TRUE, stderr = FALSE)), error = function(e) character())
  principal <- if (length(comun) == 1L && nzchar(comun)) dirname(comun) else character()
  perfil <- Sys.getenv("USERPROFILE")
  partes <- function(v) { x <- strsplit(Sys.getenv(v), ";", fixed = TRUE)[[1]]; x[nzchar(x)] }
  existen <- function(x) unique(x[file.exists(x)])
  list(reales = existen(c(file.path(principal, ".Renviron"),
                          if (nzchar(perfil)) file.path(perfil, c("Documents", "OneDrive/Documents"), ".Renviron"),
                          partes("HD_ENTORNO_REAL"))),
       dev    = existen(c(file.path(principal, ".Renviron.local"), partes("HD_ENTORNO_DEV"))))
}

hd_sin_llaves_reales <- function(reales = NULL, dev = NULL, entorno = Sys.getenv(), donde = "") {
  if (is.null(reales) || is.null(dev)) {
    a <- .hd_archivos_entorno()
    if (is.null(reales)) reales <- a$reales
    if (is.null(dev)) dev <- a$dev
  }
  if (!length(reales)) return(invisible(list(archivos = 0L, huellas = 0L)))
  r <- do.call(rbind, lapply(reales, .hd_lee_entorno))
  d <- if (length(dev)) do.call(rbind, lapply(dev, .hd_lee_entorno)) else r[0, ]
  es_real <- !r$nombre %in% HD_ENTORNO_PERMITIDAS | r$nombre %in% HD_ENTORNO_DE_DEV
  r <- r[es_real & nchar(r$valor) >= 8L & !r$valor %in% d$valor, , drop = FALSE]
  huella <- function(x) vapply(x, function(s) as.character(openssl::sha256(enc2utf8(s))), "", USE.NAMES = FALSE)
  h_real <- huella(r$valor)
  h_env  <- huella(unname(as.character(entorno)))
  hit <- which(h_env %in% h_real)
  if (length(hit)) {
    cuales <- vapply(hit, function(k) {
      j <- match(h_env[k], h_real)
      sprintf("%s (misma huella que %s, %s:%d)", names(entorno)[k], r$nombre[j],
              file.path(basename(dirname(r$archivo[j])), basename(r$archivo[j])), r$linea[j])
    }, "")
    stop("[T173] llega una llave real a la prueba", if (nzchar(donde)) paste0(" (", donde, ")"), ": ",
         paste(cuales, collapse = "; "), call. = FALSE)
  }
  invisible(list(archivos = length(reales), huellas = length(unique(h_real))))
}

# Reads env files the way the runners' entorno_pruebas.R does: everything they
# define that is not on the allow list leaves the environment again, and so do
# the families SAP_, BANXICO_, FRED_, ALPHAVANTAGE_, SHINYAPPS_, PORKBUN_ and
# FORTICLIENT_ wherever they came from; RESEND_API_KEY stays only as
# "sandbox"; HOPDESK_SECRETS_KEY becomes a random test key. Nothing printed.
# For arranque_app.R, which takes the environment of the checkout it is
# started from (ARR_ENV_DIR, ARR_RAIZ): that checkout's .Renviron is
# production's, whole.
hd_entorno_permitido <- function(archivos) {
  existen <- archivos[file.exists(archivos)]
  for (f in existen) readRenviron(f)
  nombres <- unique(unlist(lapply(existen, function(f) .hd_lee_entorno(f)$nombre)))
  familias <- "^(SAP_|BANXICO_|FRED_|ALPHAVANTAGE_|SHINYAPPS_|PORKBUN_|FORTICLIENT_)"
  quitar <- union(setdiff(nombres, HD_ENTORNO_PERMITIDAS), grep(familias, names(Sys.getenv()), value = TRUE))
  if (length(quitar)) Sys.unsetenv(quitar)
  if (!identical(tolower(Sys.getenv("RESEND_API_KEY")), "sandbox")) Sys.unsetenv("RESEND_API_KEY")
  Sys.setenv(HOPDESK_SECRETS_KEY = openssl::base64_encode(openssl::rand_bytes(32)))   # a test key
  invisible(length(quitar))
}

hd_hijos_sin_renviron_usuario <- function() {
  f <- file.path(tempdir(), "hd_renviron_usuario_vacio")
  if (!file.exists(f)) file.create(f)
  Sys.setenv(R_ENVIRON_USER = normalizePath(f, winslash = "/"))
  invisible(Sys.getenv("R_ENVIRON_USER"))
}
