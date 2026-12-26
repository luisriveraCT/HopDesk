# =============================================================================
# tests/test_arranque_escribible.R
# Which writes of the live harness go through for real, without starting the
# app: the four definitions are taken from tests/helpers/arranque_app.R
# (ARR_BUCKET_DEV, ARR_HD_PERMITIDAS, .arr_validar_escribible, .arr_llave_real):
#   1  ARR_ESCRIBIBLE: one client's folder, never hd-admin, never a path
#   2  ARR_ESCRIBIBLE_HD: a closed list of ONE hd-admin key; any other value
#      stops the start, never is ignored
#   3  ARR_ESCRIBIBLE_HD only with the dev bucket: any other bucket stops it
#   4  the write rule: dev bucket and exactly that client's folder or that key
#   5  arranque_app.R validates before any write is wrapped
# Mutants at the end: each must make at least one case fail.
# From the repo root: Rscript --vanilla tests/test_arranque_escribible.R
# =============================================================================
cat("=== test_arranque_escribible ===\n\n")
.pass <- 0L; .fail <- 0L; .callado <- FALSE
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { if (!.callado) cat("  ERROR:", conditionMessage(e), "\n"); FALSE })
  if (r) { .pass <<- .pass + 1L; if (!.callado) cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; if (!.callado) cat(" FAIL:", label, "\n") }
}
para <- function(expr) inherits(tryCatch({ expr; NULL }, error = function(e) e), "error")
DEV <- "antiguedad-rds-dev"; PROD <- "antiguedad-rds"
K <- "multifirma_intervenciones.rds"

casos <- function() {
  # ── 1 ──
  ok("1.1 sin nada: se acepta", isTRUE(.arr_validar_escribible("", "", "")))
  ok("1.2 un cliente: se acepta", isTRUE(.arr_validar_escribible("networks", "", DEV)))
  ok("1.3 hd-admin como cliente: se detiene", para(.arr_validar_escribible("hd-admin", "", DEV)))
  ok("1.4 una ruta como cliente: se detiene", para(.arr_validar_escribible("networks/x", "", DEV)))
  # ── 2 ──
  ok("2.1 la única llave de la lista, con dev: se acepta", isTRUE(.arr_validar_escribible("networks", K, DEV)))
  ok("2.2 otra llave de hd-admin: se detiene", para(.arr_validar_escribible("", "usuarios.rds", DEV)))
  ok("2.3 la llave con su carpeta: se detiene", para(.arr_validar_escribible("", paste0("hd-admin/", K), DEV)))
  ok("2.4 dos llaves juntas: se detiene", para(.arr_validar_escribible("", paste(K, "hop_grants.rds", sep = ","), DEV)))
  ok("2.5 la lista cerrada tiene una sola llave", identical(ARR_HD_PERMITIDAS, K))
  # ── 3 ──
  ok("3.1 la llave con el bucket de prod: se detiene", para(.arr_validar_escribible("", K, PROD)))
  ok("3.2 la llave sin bucket: se detiene", para(.arr_validar_escribible("", K, "")))
  ok("3.3 la llave con otro bucket cualquiera: se detiene", para(.arr_validar_escribible("", K, "otro-bucket-dev")))
  # ── 4 ──
  ok("4.1 la llave en dev: real", .arr_llave_real(paste0("hd-admin/", K), DEV, "", K))
  ok("4.2 la llave en otro bucket: no", !.arr_llave_real(paste0("hd-admin/", K), PROD, "", K))
  ok("4.3 otra llave de hd-admin: no", !.arr_llave_real("hd-admin/hop_grants.rds", DEV, "networks", K))
  ok("4.4 la llave en la carpeta de un cliente: no", !.arr_llave_real(paste0("networks/", K), DEV, "", K))
  ok("4.5 sin ARR_ESCRIBIBLE_HD, la llave de hd-admin: no", !.arr_llave_real(paste0("hd-admin/", K), DEV, "networks", ""))
  ok("4.6 la carpeta del cliente en dev: real; la de otro cliente: no",
     .arr_llave_real("networks/ctas_cuentas.rds", DEV, "networks", K) && !.arr_llave_real("acme/ctas_cuentas.rds", DEV, "networks", K))
  ok("4.7 un valor fuera de la lista nunca abre nada (aunque nadie lo haya validado)",
     !.arr_llave_real("hd-admin/usuarios.rds", DEV, "", "usuarios.rds"))
  ok("4.8 una llave que solo empieza igual: no", !.arr_llave_real(paste0("hd-admin/", K, ".bak"), DEV, "", K))
}

ARR_TXT <- readLines("tests/helpers/arranque_app.R", warn = FALSE, encoding = "UTF-8")
NOMBRES <- c("ARR_BUCKET_DEV", "ARR_HD_PERMITIDAS", ".arr_validar_escribible", ".arr_llave_real")
extraer <- function(lineas) {
  rm(list = intersect(NOMBRES, ls(globalenv(), all.names = TRUE)), envir = globalenv())
  for (x in parse(text = lineas, keep.source = FALSE))
    if (is.call(x) && as.character(x[[1]])[1] %in% c("<-", "=") && is.name(x[[2]]) && as.character(x[[2]]) %in% NOMBRES)
      eval(x, globalenv())
  ok_ <- all(vapply(NOMBRES, exists, logical(1), envir = globalenv(), inherits = FALSE))
  if (!ok_) stop("faltan definiciones en arranque_app.R")
  invisible(TRUE)
}
extraer(ARR_TXT)
casos()

# ── 5 ──
arr <- sub("#.*$", "", readLines("tests/helpers/arranque_app.R", warn = FALSE, encoding = "UTF-8"))
i_val <- grep(".arr_validar_escribible(escribible, escribible_hd, Sys.getenv(\"S3_BUCKET\"))", arr, fixed = TRUE)
i_envolver <- grep("assignInNamespace(f, .arr_escritura(f), \"aws.s3\")", arr, fixed = TRUE)
ok("5.1 arranque_app.R valida antes de envolver las escrituras", length(i_val) == 1L && length(i_envolver) == 1L && i_val < i_envolver)
ok("5.2 ...y decide cada escritura con .arr_llave_real", any(grepl(".arr_llave_real(llave, cubeta, escribible, escribible_hd)", arr, fixed = TRUE)))
ok("5.3 ...y lee la variable ARR_ESCRIBIBLE_HD", any(grepl('Sys.getenv("ARR_ESCRIBIBLE_HD")', arr, fixed = TRUE)))

# ── Mutants ──────────────────────────────────────────────────────────────────
ORIGINAL <- paste(ARR_TXT, collapse = "\n")
MUTANTES <- list(
  "cualquier llave de hd-admin" = c("if (!escribible_hd %in% ARR_HD_PERMITIDAS)", "if (FALSE)"),
  "cualquier bucket"            = c("if (!identical(bucket, ARR_BUCKET_DEV))", "if (FALSE)"),
  "regla sin bucket"            = c("if (!identical(as.character(cubeta)[1], ARR_BUCKET_DEV) || ", "if ("),
  "regla sin lista"             = c(" && escribible_hd %in% ARR_HD_PERMITIDAS && ", " && "),
  "regla por prefijo"           = c('identical(llave, paste0("hd-admin/", escribible_hd))', 'startsWith(llave, paste0("hd-admin/", escribible_hd))'),
  "hd-admin como cliente"       = c(' || identical(escribible, "hd-admin")', "")
)
cat("\n--- mutantes ---\n")
for (nm in names(MUTANTES)) {
  par <- MUTANTES[[nm]]
  if (!grepl(par[1], ORIGINAL, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  extraer(strsplit(sub(par[1], par[2], ORIGINAL, fixed = TRUE), "\n", fixed = TRUE)[[1]])
  antes <- .fail; p0 <- .pass; .callado <- TRUE
  casos()
  .callado <- FALSE
  atrapado <- .fail > antes
  .fail <- antes; .pass <- p0
  ok(paste("mutante atrapado:", nm), atrapado)
}
extraer(ARR_TXT)

cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
