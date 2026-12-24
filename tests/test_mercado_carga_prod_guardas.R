# =============================================================================
# tests/test_mercado_carga_prod_guardas.R -- PRIME paso 1 §3.3
# scripts/mercado_carga_inicial.R writes in production only on purpose:
# MERCADO_PROD=1 + HOPDESK_PRODUCTION=1 + MERCADO_RENVIRON + series named + a
# bucket that is not dev + no .Renviron.local. Each case runs the script in a
# child Rscript, in an EMPTY temporary folder, with no AWS keys and a bucket
# that does not exist, and checks it stops with its own reason BEFORE loading
# anything (no S3 read, no network). Two mutants: without the
# HOPDESK_PRODUCTION check and without the dev-bucket check.
# =============================================================================
cat("== mercado_carga_inicial: guards of the production mode ==\n")
pass <- 0L; fail <- 0L
check <- function(cond, msg) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat("  PASS ", msg, "\n") }
  else { fail <<- fail + 1L; cat("  FAIL ", msg, "\n") }
}
script <- normalizePath("scripts/mercado_carga_inicial.R", winslash = "/", mustWork = TRUE)
rscript <- file.path(R.home("bin"), "Rscript")
VARS <- c("MERCADO_PROD", "HOPDESK_PRODUCTION", "MERCADO_RENVIRON", "S3_BUCKET", "AWS_ACCESS_KEY_ID",
          "AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN", "AWS_PROFILE")
antes <- Sys.getenv(VARS, unset = NA)
restaurar <- function() for (v in VARS) if (is.na(antes[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, setNames(list(antes[[v]]), v))
FALSO <- "hopdesk-bucket-de-prueba-inexistente"

# Runs `archivo` with `args` and the env `env` (NA = unset) in an empty folder;
# list(salida, ec). `local_renv` writes a .Renviron.local there first.
correr <- function(env, args = character(), archivo = script, local_renv = FALSE) {
  dir <- tempfile("carga_guardas_"); dir.create(dir)
  on.exit({ unlink(dir, recursive = TRUE); restaurar() }, add = TRUE)
  if (local_renv) writeLines("S3_BUCKET=antiguedad-rds-dev", file.path(dir, ".Renviron.local"))
  Sys.unsetenv(c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN"))
  Sys.setenv(AWS_PROFILE = "hopdesk-perfil-que-no-existe", S3_BUCKET = FALSO)
  for (v in names(env)) if (is.na(env[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, setNames(list(env[[v]]), v))
  old <- setwd(dir); on.exit(setwd(old), add = TRUE)
  out <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(archivo), args), stdout = TRUE, stderr = TRUE))
  list(salida = paste(out, collapse = "\n"), ec = attr(out, "status") %||% 0L)
}
`%||%` <- function(a, b) if (is.null(a)) b else a
renv_con <- function(lineas) { f <- tempfile(fileext = ".Renviron"); writeLines(lineas, f); f }
para <- function(r, motivo) r$ec != 0 && grepl(motivo, r$salida, fixed = TRUE)
no_cargo <- function(r) !grepl("bucket=", r$salida, fixed = TRUE)   # the first line after loading

prod <- c(MERCADO_PROD = "1", HOPDESK_PRODUCTION = "1")
r1 <- correr(c(MERCADO_PROD = "1", HOPDESK_PRODUCTION = NA), c("seco", "prime"))
check(para(r1, "pide HOPDESK_PRODUCTION=1") && no_cargo(r1), "1 MERCADO_PROD without HOPDESK_PRODUCTION stops")
r2 <- correr(prod, "seco")
check(para(r2, "hay que nombrar las series") && no_cargo(r2), "2 prod without naming the series stops")
r2b <- correr(prod)
check(para(r2b, "hay que nombrar las series") && no_cargo(r2b), "2b prod with no argument at all stops")
r3 <- correr(c(prod, MERCADO_RENVIRON = NA), c("seco", "prime"))
check(para(r3, "MERCADO_RENVIRON es la ruta") && no_cargo(r3), "3 prod without MERCADO_RENVIRON stops")
r4 <- correr(c(prod, MERCADO_RENVIRON = renv_con("S3_BUCKET=antiguedad-rds-dev")), c("seco", "prime"))
check(para(r4, "con el bucket de dev o sin bucket") && no_cargo(r4), "4 prod with the dev bucket in its .Renviron stops")
r5 <- correr(c(prod, MERCADO_RENVIRON = renv_con("OTRA=1"), S3_BUCKET = NA), c("seco", "prime"))
check(para(r5, "con el bucket de dev o sin bucket") && no_cargo(r5), "5 prod with no bucket at all stops")
r6 <- correr(c(prod, MERCADO_RENVIRON = renv_con("OTRA=1")), c("seco", "prime"), local_renv = TRUE)
check(para(r6, "no lleva .Renviron.local") && no_cargo(r6), "6 prod with a .Renviron.local in the folder stops")
r7 <- correr(c(MERCADO_PROD = NA, HOPDESK_PRODUCTION = "1"), c("seco", "prime"))
check(para(r7, "solo corre contra el bucket de dev") && no_cargo(r7),
      "7 HOPDESK_PRODUCTION alone does not open prod: the dev-only stop, as before")

# Mutants: a copy of the script without one guard must NOT stop for that reason.
txt <- readLines(script, warn = FALSE, encoding = "UTF-8")
mutar <- function(patron) {
  i <- grep(patron, txt, fixed = TRUE)
  if (length(i) != 1L) return(NA_character_)
  t2 <- txt; t2[i] <- "  NULL"   # the line goes, the code around it still parses
  f <- tempfile(fileext = ".R"); writeLines(t2, f, useBytes = TRUE); f
}
m1 <- mutar('stop("MERCADO_PROD=1 pide HOPDESK_PRODUCTION=1"')
rm1 <- if (is.na(m1)) NULL else correr(c(MERCADO_PROD = "1", HOPDESK_PRODUCTION = NA), c("seco", "prime"), archivo = m1)
check(!is.null(rm1) && !grepl("pide HOPDESK_PRODUCTION=1", rm1$salida, fixed = TRUE) && para(rm1, "MERCADO_RENVIRON es la ruta"),
      "M1 mutant without the HOPDESK_PRODUCTION check: case 1 would fail (it goes on to the next guard)")
m2 <- mutar('stop("MERCADO_PROD=1 con el bucket de dev o sin bucket"')
rm2 <- if (is.na(m2)) NULL else correr(c(prod, MERCADO_RENVIRON = renv_con("S3_BUCKET=antiguedad-rds-dev")), c("seco", "prime"), archivo = m2)
check(!is.null(rm2) && !grepl("con el bucket de dev o sin bucket", rm2$salida, fixed = TRUE) &&
        rm2$ec != 0 && no_cargo(rm2),
      "M2 mutant without the dev-bucket check: case 4 would fail (it goes on; in the empty folder it cannot load R/)")
check(identical(Sys.getenv(VARS, unset = NA), antes), "the environment is back as it was")

cat(sprintf("\nmercado_carga_prod_guardas: %d PASS / %d FAIL\n", pass, fail))
if (fail > 0) quit(status = 1)
