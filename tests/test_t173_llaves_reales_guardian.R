# =============================================================================
# tests/test_t173_llaves_reales_guardian.R  (T173)
# No real key reaches a test (tests/helpers/sin_llaves_reales.R):
#   A. hd_sin_llaves_reales() with invented "real" and "dev" env files (random
#      values made here; the machine's own files are never read in A):
#      1. a real HOPDESK_SECRETS_KEY stops it; the message names the variable
#         and the line, never the value;
#      2. production's AWS key under its own, allowed, name stops it, with
#         or without a dev file;
#      3. the dev AWS key and bucket, and an allowed name dev does not set,
#         pass;
#      4. a real value copied under another name stops it (hashes, not names);
#      5. short values ("true") are not compared;
#      6. no real file: it passes; HD_ENTORNO_REAL / HD_ENTORNO_DEV are read.
#   A2. hd_entorno_permitido() (arranque_app.R reading the .Renviron files of
#      the checkout it starts from): only the allow list stays, no SAP_ even
#      from the shell, RESEND only as sandbox, a test HOPDESK_SECRETS_KEY.
#   B. The wiring: arranque_app.R reads those files only through
#      hd_entorno_permitido(), checks after reading them and before setwd();
#      start_bg_app() checks this process, empties
#      R_ENVIRON_USER and has the app's process check itself; every
#      system2(Rscript) under tests/ passes --vanilla.
#   C. Children: a callr child reads a user .Renviron and it overrides what it
#      inherited (the control), and not after hd_hijos_sin_renviron_usuario().
#   E. arranque_app.R checks again after app.R (R/global.R reads the
#      .Renviron of the app's folder): an invented real key there stops it,
#      a harmless one does not.
#   D. From PowerShell (no HOME, so R's ~ is not this shell's), a test that
#      starts an app with start_bg_app() gets the dev bucket in the app:
#      1. with an invented home whose .Renviron names another bucket;
#      2. with the machine's real home (Documents/.Renviron, production's AWS
#         key and bucket on Luis's laptop). Only TRUE/FALSE comes back.
#
# Run from project root:  Rscript --vanilla tests/test_t173_llaves_reales_guardian.R
# =============================================================================
cat("=== test_t173_llaves_reales_guardian ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
RAIZ <- normalizePath(".", winslash = "/")
source("tests/helpers/sin_llaves_reales.R")
hd_hijos_sin_renviron_usuario()   # this test's own callr children read no user .Renviron (C undoes it on purpose)
al_azar <- function(n = 24L) paste(sample(c(letters, LETTERS, 0:9), n, TRUE), collapse = "")
error_de <- function(expr) tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))

# ── A. The check, on invented files ──────────────────────────────────────────
cat("-- A. hd_sin_llaves_reales() con archivos inventados --\n")
dir_a <- file.path(tempdir(), "t173_a"); dir.create(dir_a, showWarnings = FALSE)
V <- list(llave = openssl::base64_encode(openssl::rand_bytes(32)), sap = al_azar(),
          aws_prod = al_azar(20L), aws_dev = al_azar(20L))
real <- file.path(dir_a, "real.Renviron"); dev <- file.path(dir_a, "dev.Renviron.local")
writeLines(c("# invented for the test",                       # line 1
             paste0("HOPDESK_SECRETS_KEY=", V$llave),         # line 2
             paste0("SAP_NG_PASSWORD=", V$sap),               # line 3
             paste0("AWS_ACCESS_KEY_ID=", V$aws_prod),        # line 4
             "S3_BUCKET=bucket-prod-falso-t173",              # line 5
             "SAP_NG_SSL_VERIFY=true",                        # line 6
             "CLIENT_ID=cliente-falso-t173"), real)           # line 7
writeLines(c(paste0("AWS_ACCESS_KEY_ID=", V$aws_dev), "S3_BUCKET=bucket-dev-falso-t173"), dev)
revisa <- function(entorno) hd_sin_llaves_reales(reales = real, dev = dev, entorno = entorno)

m1 <- error_de(revisa(c(PATH = "x", HOPDESK_SECRETS_KEY = V$llave)))
ok("1. una HOPDESK_SECRETS_KEY real la detiene", startsWith(m1, "[T173]"))
ok("1. el mensaje nombra la variable y la línea (real.Renviron:2)",
   grepl("HOPDESK_SECRETS_KEY", m1, fixed = TRUE) && grepl("real.Renviron:2", m1, fixed = TRUE))
ok("1. el mensaje no trae el valor", nzchar(m1) && !grepl(V$llave, m1, fixed = TRUE))
ok("2. la AWS_ACCESS_KEY_ID de prod, con su nombre permitido, la detiene",
   startsWith(error_de(revisa(c(AWS_ACCESS_KEY_ID = V$aws_prod))), "[T173]"))
ok("2. el bucket de prod, con su nombre permitido, la detiene",
   startsWith(error_de(revisa(c(S3_BUCKET = "bucket-prod-falso-t173"))), "[T173]"))
ok("2. sin archivo de dev, la AWS_ACCESS_KEY_ID de prod la detiene igual; CLIENT_ID pasa",
   startsWith(error_de(hd_sin_llaves_reales(reales = real, dev = character(), entorno = c(AWS_ACCESS_KEY_ID = V$aws_prod))), "[T173]") &&
     identical(error_de(hd_sin_llaves_reales(reales = real, dev = character(), entorno = c(CLIENT_ID = "cliente-falso-t173"))), ""))
ok("3. el AWS y el bucket de dev, y CLIENT_ID (permitido, dev no lo pone), pasan",
   identical(error_de(revisa(c(AWS_ACCESS_KEY_ID = V$aws_dev, S3_BUCKET = "bucket-dev-falso-t173",
                               CLIENT_ID = "cliente-falso-t173"))), ""))
m4 <- error_de(revisa(c(OTRA_COSA = V$sap)))
ok("4. un valor real copiado con otro nombre la detiene y dice de dónde viene",
   startsWith(m4, "[T173]") && grepl("OTRA_COSA", m4, fixed = TRUE) && grepl("SAP_NG_PASSWORD", m4, fixed = TRUE))
ok("5. un valor corto (true) no se compara", identical(error_de(revisa(c(X = "true"))), ""))
r6 <- hd_sin_llaves_reales(reales = character(), dev = character(), entorno = c(HOPDESK_SECRETS_KEY = V$llave))
ok("6. sin archivos reales pasa y lo dice (0 archivos)", identical(r6$archivos, 0L))
Sys.setenv(HD_ENTORNO_REAL = real, HD_ENTORNO_DEV = dev)
a6 <- .hd_archivos_entorno()
ok("6. HD_ENTORNO_REAL y HD_ENTORNO_DEV se leen",
   normalizePath(real) %in% normalizePath(a6$reales) && normalizePath(dev) %in% normalizePath(a6$dev))
ok("6. sin argumentos usa esos archivos: la llave inventada la detiene",
   startsWith(error_de(hd_sin_llaves_reales(entorno = c(K = V$llave))), "[T173]"))
Sys.unsetenv(c("HD_ENTORNO_REAL", "HD_ENTORNO_DEV"))
ok("este proceso (Rscript --vanilla) no tiene ninguna llave real de esta máquina",
   identical(error_de(hd_sin_llaves_reales()), ""))

# hd_entorno_permitido(): what arranque_app.R does with the .Renviron files of
# the checkout it starts from. In a child, so this process stays clean.
cat("\n-- A2. hd_entorno_permitido() con los mismos archivos inventados --\n")
writeLines(c(readLines(real), "RESEND_API_KEY=re_falsa_t173_123"), real)
a2 <- callr::r(function(helper, real, dev, llave) {
  source(helper, local = TRUE)
  Sys.setenv(SAP_XX_PASSWORD = "desde-el-shell-t173")   # a family name that does not come from the files
  n <- hd_entorno_permitido(c(real, dev))
  k <- Sys.getenv("HOPDESK_SECRETS_KEY")
  list(n = n, pasa = tryCatch({ hd_sin_llaves_reales(reales = real, dev = dev); TRUE }, error = function(e) FALSE),
       bucket = Sys.getenv("S3_BUCKET"), cliente = Sys.getenv("CLIENT_ID"),
       sap = Sys.getenv(c("SAP_NG_PASSWORD", "SAP_NG_SSL_VERIFY", "SAP_XX_PASSWORD")),
       resend = Sys.getenv("RESEND_API_KEY", NA), k32 = length(openssl::base64_decode(k)) == 32L,
       k_real = identical(k, llave))
}, args = list(helper = normalizePath("tests/helpers/sin_llaves_reales.R"), real = real, dev = dev, llave = V$llave))
ok("A2. después de hd_entorno_permitido() la guardia pasa", isTRUE(a2$pasa))
ok("A2. el bucket es el de dev y CLIENT_ID (permitido) se queda",
   identical(a2$bucket, "bucket-dev-falso-t173") && identical(a2$cliente, "cliente-falso-t173"))
ok("A2. ninguna SAP_, ni la que venía del shell", all(!nzchar(a2$sap)))
ok("A2. RESEND_API_KEY que no es sandbox se quita", is.na(a2$resend))
ok("A2. HOPDESK_SECRETS_KEY es de prueba (32 bytes, no la real)", isTRUE(a2$k32) && !isTRUE(a2$k_real))

# ── B. The wiring ────────────────────────────────────────────────────────────
cat("\n-- B. Dónde se llama --\n")
arr <- sub("#.*$", "", readLines("tests/helpers/arranque_app.R", warn = FALSE))   # code only
l_env <- grep('hd_entorno_permitido(c(".Renviron", ".Renviron.local"))', arr, fixed = TRUE)
l_chk <- grep("hd_sin_llaves_reales(", arr, fixed = TRUE)
l_usr <- grep("hd_hijos_sin_renviron_usuario()", arr, fixed = TRUE)
l_set <- grep("^setwd\\(raiz\\)", arr)
ok("arranque_app.R lee los .Renviron del checkout de origen solo con la lista de permitidas",
   length(l_env) == 1L && !any(grepl("readRenviron(", arr, fixed = TRUE)))
ok("arranque_app.R revisa después de leerlos y antes de setwd(raiz)",
   length(l_chk) >= 1L && length(l_set) == 1L && any(l_chk > l_env & l_chk < l_set))
ok("arranque_app.R deja a sus hijos sin .Renviron de usuario (antes de setwd)",
   length(l_usr) >= 1L && any(l_usr < l_set))
l_app <- grep('source(file.path(raiz, "app.R"), local = ', arr, fixed = TRUE)   # HOTFIX2: in its own env, as shinyapps
ok("arranque_app.R revisa otra vez después de app.R (que corre global.R y su readRenviron)",
   length(l_app) == 1L && any(l_chk > l_app))
local({
  e <- new.env()
  owd <- setwd(RAIZ); on.exit(setwd(owd))
  sys.source("tests/helpers/live_app_harness.R", envir = e)
  cuerpo <- paste(deparse(body(e$start_bg_app)), collapse = "\n")
  p_chk <- regexpr("hd_sin_llaves_reales(", cuerpo, fixed = TRUE)
  p_usr <- regexpr("hd_hijos_sin_renviron_usuario()", cuerpo, fixed = TRUE)
  p_bg  <- regexpr("callr::r_bg(", cuerpo, fixed = TRUE)
  ok("start_bg_app() revisa este proceso y vacía R_ENVIRON_USER antes de lanzar",
     p_chk > 0 && p_usr > 0 && p_bg > 0 && p_chk < p_bg && p_usr < p_bg)
  hijo <- substring(cuerpo, p_bg)
  ok("el proceso de la app se revisa a sí mismo (fuente: el helper)",
     grepl("source(guardia", hijo, fixed = TRUE) && grepl("hd_sin_llaves_reales(", hijo, fixed = TRUE) &&
       grepl("guardia = .HD_GUARDIA_LLAVES", hijo, fixed = TRUE) && file.exists(e$.HD_GUARDIA_LLAVES))
})
# Every system2() to Rscript under tests/ passes --vanilla: without it the
# child reads a user .Renviron (Documents/.Renviron when started from PowerShell).
# The text of each system2(...) call, from the parse data (comments dropped).
llamadas_rscript <- function(f) {
  pd <- tryCatch(utils::getParseData(parse(f, keep.source = TRUE)), error = function(e) NULL)
  if (is.null(pd)) return(character())
  sim <- pd$parent[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "system2"]
  txt <- vapply(pd$parent[match(sim, pd$id)], function(id) utils::getParseText(pd, id), "")
  txt <- gsub("#[^\n]*", "", txt)
  primero <- trimws(sub("(?s)^system2\\(\\s*([^,]*),.*$", "\\1", txt, perl = TRUE))
  txt[grepl("Rscript", txt, fixed = TRUE) | grepl("^(rscript|rscript_bin|rs)$", primero)]
}
sin_vanilla <- character(); n_llamadas <- 0L
for (f in list.files("tests", pattern = "\\.R$", full.names = TRUE, recursive = TRUE)) {
  for (cl in llamadas_rscript(f)) {
    n_llamadas <- n_llamadas + 1L
    if (!grepl("--vanilla", cl, fixed = TRUE)) sin_vanilla <- c(sin_vanilla, f)
  }
}
ok(sprintf("las %d llamadas system2(Rscript) de tests/ llevan --vanilla", n_llamadas),
   n_llamadas >= 4L && !length(sin_vanilla))
if (length(sin_vanilla)) cat("   sin --vanilla:", unique(sin_vanilla), "\n")

# ── C. callr children ────────────────────────────────────────────────────────
cat("\n-- C. Hijos de callr --\n")
dir_c <- file.path(tempdir(), "t173_c"); dir.create(dir_c, showWarnings = FALSE)
writeLines("S3_BUCKET=bucket-prod-falso-t173", file.path(dir_c, ".Renviron"))
Sys.setenv(S3_BUCKET = "bucket-dev-falso-t173"); Sys.unsetenv("R_ENVIRON_USER")
local({
  owd <- setwd(dir_c); on.exit(setwd(owd))
  # callr reads the .Renviron of the working directory when R_ENVIRON_USER is unset
  ok("control: sin R_ENVIRON_USER el hijo lee el .Renviron de usuario, que pisa lo heredado",
     identical(callr::r(function() Sys.getenv("S3_BUCKET")), "bucket-prod-falso-t173"))
  hd_hijos_sin_renviron_usuario()
  ok("con hd_hijos_sin_renviron_usuario() el hijo se queda con lo heredado",
     identical(callr::r(function() Sys.getenv("S3_BUCKET")), "bucket-dev-falso-t173"))
  ok("R_ENVIRON_USER apunta a un archivo vacío",
     file.exists(Sys.getenv("R_ENVIRON_USER")) && file.size(Sys.getenv("R_ENVIRON_USER")) == 0)
})
Sys.unsetenv(c("S3_BUCKET", "R_ENVIRON_USER"))

# ── E. arranque_app.R, after global.R ────────────────────────────────────────
# A .Renviron in the app's folder is read by global.R after the first check
# (t15_desde_commit.sh used to copy production's there). Here a stand-in
# app.R reads it the same way; the folder's .Renviron holds an invented key
# that HD_ENTORNO_REAL marks as real. In a child: arranque_app.R patches
# aws.s3 in its process.
cat("\n-- E. arranque_app.R revisa también después de global.R --\n")
raiz_e <- file.path(tempdir(), "t173_e"); dir.create(raiz_e, showWarnings = FALSE)
llave_e <- openssl::base64_encode(openssl::rand_bytes(32))
real_e <- file.path(tempdir(), "t173_e_real.Renviron"); writeLines(paste0("HOPDESK_SECRETS_KEY=", llave_e), real_e)
writeLines(c('if (file.exists(".Renviron")) readRenviron(".Renviron")   # as R/global.R does',
             '.s3_bucket <- function() "antiguedad-rds-dev"',
             'shiny::shinyApp(shiny::fluidPage(), function(input, output, session) NULL)'), file.path(raiz_e, "app.R"))
arranca_e <- function(renviron) {
  writeLines(renviron, file.path(raiz_e, ".Renviron"))
  callr::r(function(raiz, arr, real) {
    setwd(raiz)
    Sys.setenv(HD_ENTORNO_REAL = real, S3_BUCKET = "antiguedad-rds-dev")
    Sys.unsetenv(c("ARR_RAIZ", "HD_ENTORNO_DEV"))
    tryCatch({ source(arr); "ARRANCO" }, error = function(e) conditionMessage(e))
  }, args = list(raiz = raiz_e, arr = normalizePath("tests/helpers/arranque_app.R", winslash = "/"), real = real_e))
}
e_ok <- arranca_e("OTRA_VARIABLE=valor-inofensivo-t173")
ok("E. control: con un .Renviron inofensivo en la carpeta, arranca", identical(e_ok, "ARRANCO"))
if (!identical(e_ok, "ARRANCO")) cat("   (", substr(e_ok, 1, 200), ")\n")
e_mal <- arranca_e(paste0("HOPDESK_SECRETS_KEY=", llave_e))
ok("E. con la llave real en el .Renviron de la carpeta, se detiene después de global.R",
   startsWith(e_mal, "[T173]") && grepl("después de global.R", e_mal, fixed = TRUE) && !grepl(llave_e, e_mal, fixed = TRUE))

# ── D. A test started from PowerShell ────────────────────────────────────────
cat("\n-- D. Desde PowerShell --\n")
ps <- Sys.which("powershell")
if (.Platform$OS.type != "windows" || !nzchar(ps)) {
  cat(" (sin PowerShell en esta máquina: D no corre)\n")
} else {
  rscript <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "/")
  # The test in PowerShell: starts an app with start_bg_app(); the app writes
  # whether ITS S3_BUCKET is the expected one (TRUE/FALSE, never the name).
  desde_powershell <- function(esperado, r_user = NULL) {
    sal <- tempfile("t173_d_", fileext = ".txt"); hijo <- tempfile("t173_d_", fileext = ".R")
    writeLines(c(sprintf('setwd("%s")', RAIZ),
                 'source("tests/helpers/live_app_harness.R")',
                 sprintf('codigo <- \'writeLines(as.character(identical(Sys.getenv("S3_BUCKET"), "%s")), "%s"); shiny::shinyApp(shiny::fluidPage(), function(input, output, session) NULL)\'',
                         esperado, normalizePath(sal, winslash = "/", mustWork = FALSE)),
                 'app <- start_bg_app(codigo, httpuv::randomPort(), timeout_s = 60, www = NULL)',
                 'stop_bg_app(app)'), hijo)
    env <- Sys.getenv()
    env <- env[setdiff(names(env), c("HOME", "R_USER", "R_ENVIRON_USER", "S3_BUCKET", "AWS_ACCESS_KEY_ID",
                                     "AWS_SECRET_ACCESS_KEY", "HD_ENTORNO_REAL", "HD_ENTORNO_DEV"))]
    env["S3_BUCKET"] <- esperado
    if (!is.null(r_user)) env["R_USER"] <- r_user
    r <- processx::run(ps, c("-NoProfile", "-NonInteractive", "-Command",
                             sprintf("& '%s' --vanilla '%s'; exit $LASTEXITCODE", rscript, normalizePath(hijo, winslash = "/"))),
                       env = env, error_on_status = FALSE, timeout = 180)
    if (r$status != 0L) cat("   (el hijo de PowerShell salió con", r$status, ")\n", sub("[\r\n]+$", "", r$stderr), "\n")
    file.exists(sal) && identical(readLines(sal, warn = FALSE), "TRUE")
  }
  casa <- file.path(tempdir(), "t173_casa"); dir.create(casa, showWarnings = FALSE)
  writeLines("S3_BUCKET=bucket-prod-falso-t173", file.path(casa, ".Renviron"))
  ok("1. desde PowerShell, con un .Renviron de usuario que nombra otro bucket, la app tiene el de dev",
     desde_powershell("bucket-dev-falso-t173", r_user = normalizePath(casa, winslash = "/")))
  doc <- file.path(Sys.getenv("USERPROFILE"), "Documents", ".Renviron")
  cat(sprintf("   (Documents/.Renviron %s en esta máquina)\n", if (file.exists(doc)) "existe" else "no existe"))
  ok("2. desde PowerShell, con la casa real de esta máquina, la app resuelve el bucket de dev",
     desde_powershell("antiguedad-rds-dev"))
}

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
