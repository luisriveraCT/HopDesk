# =============================================================================
# scripts/t166_relleno_indice.R
# T166 §11: completes hd-admin/username_index.rds with every live account the
# shared deployment logs in against and the index lacks (accounts older than
# the index: dev, tesoreria, cobranza in networks; the staff of hd-admin).
# It runs BEFORE the sign-in is routed by the index (T166b): without it, those
# accounts could no longer sign in.
#
#   - A dry run by default: it lists what it would add and writes nothing (every
#     aws.s3 write is blocked). It writes only with --escribir.
#   - Counts before and after: index rows, active rows, and live accounts that
#     are not active in the index.
#   - Adds an account only without conflict: its name is not active in the
#     index under another folder and is not repeated across folders. A name
#     with an inactive row gets that row back (as reservar_usuario() does).
#   - Conflicts are listed and never resolved here: someone decides each one.
#   - Any read that fails stops the script (rule 16): no fill from a partial
#     picture. The write is modificar_hd_admin(): the index is read again
#     inside the conditional change (CM18/AWS1) and the additions are checked
#     against THAT copy, so a name reserved meanwhile is never overwritten.
#   - The bucket is named on the command line and checked: dev first; prod
#     only with Luis's line in the session that runs it (the dry run), and his
#     separate, explicit OK for --escribir.
#
# Usage, from the app root:
#   Rscript --vanilla scripts/t166_relleno_indice.R --bucket=antiguedad-rds-dev
#   Rscript --vanilla scripts/t166_relleno_indice.R --bucket=antiguedad-rds-dev --escribir
# Prints user names and folders, never passwords or hashes.
# =============================================================================

args     <- commandArgs(trailingOnly = TRUE)
BUCKET   <- sub("^--bucket=", "", grep("^--bucket=", args, value = TRUE))
ESCRIBIR <- "--escribir" %in% args
BUCKETS  <- c("antiguedad-rds-dev", "antiguedad-rds-prod")
if (length(BUCKET) != 1L || !BUCKET %in% BUCKETS)
  stop("ALTO: --bucket=antiguedad-rds-dev o --bucket=antiguedad-rds-prod", call. = FALSE)

# .Renviron holds production's keys; the dev bucket uses .Renviron.local's
# (IAM hopdesk-dev), as R/global.R does at a local start.
readRenviron(".Renviron")
if (identical(BUCKET, "antiguedad-rds-dev")) readRenviron(".Renviron.local")
Sys.unsetenv("HOPDESK_PRODUCTION")
Sys.setenv(S3_BUCKET = BUCKET)

suppressMessages({ library(aws.s3); library(tibble) })
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/tier_registry.R")
source("R/persistence.R")
source("R/auth.R")
S3_KEYS <- list(usuarios = "usuarios.rds")
s3_init()
if (!identical(.s3_bucket(), BUCKET)) stop("ALTO: el bucket no es el pedido", call. = FALSE)

if (!ESCRIBIR) {
  .escudo <- function(...) stop("ENSAYO T166: escritura bloqueada (usa --escribir)", call. = FALSE)
  for (f in c("put_object", "s3saveRDS", "s3save", "s3write_using", "delete_object", "copy_object")) {
    if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE)) {
      utils::assignInNamespace(f, .escudo, "aws.s3")
      pe <- as.environment("package:aws.s3")
      if (exists(f, envir = pe, inherits = FALSE)) { unlockBinding(f, pe); assign(f, .escudo, envir = pe); lockBinding(f, pe) }
    }
  }
  stopifnot(identical(aws.s3::s3saveRDS, .escudo), identical(aws.s3::put_object, .escudo))
}

cat(sprintf("T166 relleno del índice · bucket %s · %s · %s\n\n", BUCKET,
            if (ESCRIBIR) "ESCRIBE" else "ensayo (no escribe)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

leer <- function(key) {
  r <- .cred_leer(key)   # T166 (A): ok = FALSE only when S3 failed
  if (!isTRUE(r$ok)) stop("ALTO: no se pudo leer ", key, "; no relleno con una lectura fallida", call. = FALSE)
  r$df
}
vivas <- function(df) {
  if (is.null(df) || !nrow(df)) return(NULL)
  if ("deleted" %in% names(df)) df <- df[is.na(df$deleted) | df$deleted != TRUE, , drop = FALSE]
  df
}
norm <- function(x) tolower(trimws(as.character(x)))

# ── The live accounts the shared deployment loads ───────────────────────────
# hd-admin: every tier; each active client: every tier but staff (a staff row
# inside a client folder never signs in -- listed apart, not filled).
cuentas <- function() {
  filas <- list()
  hd <- vivas(leer("hd-admin/usuarios.rds"))
  if (!is.null(hd) && nrow(hd))
    filas[["hd-admin"]] <- data.frame(user = norm(hd$username), carpeta = "hd-admin",
                                      account_code = as.character(hd$account_code %||% NA_character_),
                                      staff_en_cliente = FALSE, stringsAsFactors = FALSE)
  reg <- leer("hd-admin/client_registry.rds")
  activos <- if (is.null(reg) || !nrow(reg)) character() else unique(norm(reg$client_id[reg$status %in% "active"]))
  for (cid in setdiff(activos, "hd-admin")) {
    v <- vivas(leer(paste0(cid, "/usuarios.rds")))
    if (is.null(v) || !nrow(v)) next
    filas[[cid]] <- data.frame(user = norm(v$username), carpeta = cid,
                               account_code = as.character(v$account_code %||% NA_character_),
                               staff_en_cliente = v$tier %in% niveles_staff(), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, filas)
  if (is.null(out)) data.frame(user = character(), carpeta = character(), account_code = character(),
                               staff_en_cliente = logical(), stringsAsFactors = FALSE) else out
}

# What the index says about the accounts: the counts and the plan, computed
# against a given copy of the index (the first read, and again inside the write).
plan_de <- function(idx, cu) {
  carga <- cu[!cu$staff_en_cliente, , drop = FALSE]
  act   <- idx[idx$active %in% TRUE, , drop = FALSE]
  act_u <- norm(act$username); act_casa <- norm(act$home_folder)
  repetidos <- unique(carga$user[duplicated(carga$user)])
  faltan <- carga[!carga$user %in% act_u, , drop = FALSE]
  otra   <- carga[carga$user %in% act_u & !mapply(function(u, c) c %in% act_casa[act_u == u], carga$user, carga$carpeta), , drop = FALSE]
  list(
    filas = nrow(idx), activas = nrow(act), faltan = faltan,
    agregar = faltan[!faltan$user %in% repetidos, , drop = FALSE],
    conflictos = rbind(
      if (length(repetidos)) data.frame(user = carga$user[carga$user %in% repetidos],
                                        carpeta = carga$carpeta[carga$user %in% repetidos],
                                        motivo = "nombre repetido entre carpetas", stringsAsFactors = FALSE),
      if (nrow(otra)) data.frame(user = otra$user, carpeta = otra$carpeta,
                                 motivo = "activo en el índice bajo otra carpeta", stringsAsFactors = FALSE)),
    staff_en_cliente = cu[cu$staff_en_cliente, c("user", "carpeta"), drop = FALSE])
}
contar <- function(titulo, p) {
  cat(sprintf("%s: índice %d filas, %d activas · cuentas vivas fuera del índice activo: %d\n",
              titulo, p$filas, p$activas, nrow(p$faltan)))
}

cu  <- cuentas()
idx <- .read_username_index()   # strict: a failed read stop()s
antes <- plan_de(idx, cu)
contar("ANTES", antes)
cat(sprintf("\nA agregar (%d):\n", nrow(antes$agregar)))
if (nrow(antes$agregar)) print(antes$agregar[, c("user", "carpeta", "account_code")], row.names = FALSE)
cat(sprintf("\nConflictos, NO se resuelven aquí (%d):\n", NROW(antes$conflictos)))
if (NROW(antes$conflictos)) print(antes$conflictos, row.names = FALSE)
if (nrow(antes$staff_en_cliente)) {
  cat(sprintf("\nFilas de nivel staff dentro de un cliente (no entran; no se rellenan) (%d):\n", nrow(antes$staff_en_cliente)))
  print(antes$staff_en_cliente, row.names = FALSE)
}

if (!ESCRIBIR) {
  cat("\nEnsayo: nada escrito. Para escribir: --escribir.\nFIN\n")
  quit(status = 0L)
}
if (!nrow(antes$agregar)) {
  cat("\nNada que agregar.\nFIN\n")
  quit(status = 0L)
}

# ── The write: the plan again on the index read inside the change ───────────
agregadas <- character()
modificar_hd_admin("username_index.rds", .schema_username_index, function(fresco) {
  agregadas <<- character()   # a 412 runs this again on a fresh copy
  p <- plan_de(fresco, cu)
  ahora <- as.character(Sys.time())
  for (i in seq_len(nrow(p$agregar))) {
    a <- p$agregar[i, ]
    mismo <- norm(fresco$username) == a$user
    if (any(mismo)) {   # an inactive row: back, pointing at its folder (as reservar_usuario())
      j <- which(mismo)[1]
      fresco$active[j] <- TRUE; fresco$home_folder[j] <- a$carpeta; fresco$account_code[j] <- a$account_code
    } else {
      fresco <- .hd_admin_agregar(fresco, data.frame(username = a$user, home_folder = a$carpeta,
                                                     account_code = a$account_code, created_at = ahora,
                                                     active = TRUE, stringsAsFactors = FALSE))
    }
    agregadas <<- c(agregadas, a$user)
  }
  fresco
})
cat(sprintf("\nEscritas %d: %s\n", length(agregadas), paste(agregadas, collapse = ", ")))

despues <- plan_de(.read_username_index(), cuentas())
contar("DESPUÉS", despues)
if (nrow(despues$faltan)) {
  cat("Siguen fuera del índice activo (conflictos o cambios durante la corrida):\n")
  print(despues$faltan[, c("user", "carpeta")], row.names = FALSE)
}
cat("FIN\n")
