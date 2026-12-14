# =============================================================================
# tests/test_arranque_como_shinyapps.R
# PERF19 (the switch PERF6 designed, 2026-12-04): the app starts the way
# shinyapps.io starts it -- shiny::shinyAppDir(), which runs loadSupport() and
# then app.R -- and with R/_disable_autoload.R that start loads R/ ONCE, into
# globalenv, through app.R, as T15 and every source("app.R") test do.
# Without the switch shiny loaded every R/*.R into a shared env first and
# app.R loaded global.R and the rest again into globalenv: prod ran global.R's
# start-up twice per process (two "[ENV] TZ" lines, PERF19_paso0.md).
#   1. R/_disable_autoload.R is there, has no code, and .rscignore does not keep
#      it out of the bundle; loadSupport() honours it (loads nothing);
#   2. shinyAppDir(): global.R ran once (one "[ENV] TZ" line), the env between
#      app.R and globalenv (shiny's sharedEnv) holds nothing, and the server's
#      functions live in globalenv;
#   3. counter-proof: the same start with R/ loaded into sharedEnv first (the
#      start without the switch) is caught by the same checks.
# Replaces tests/test_autocarga_shiny.R (its alphabetical load of all of R/
# is the counter-proof's, through tests/helpers/cargar_r.R). The start runs in
# a fresh R (callr) with aislar_global.R's lock and no network.
# Run from the repo root: Rscript --vanilla tests/test_arranque_como_shinyapps.R
# =============================================================================
cat("=== test_arranque_como_shinyapps ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/aislar_global.R")   # own instance lock, no network: before global.R loads
raiz <- normalizePath(".", winslash = "/")

cat("== 1. R/_disable_autoload.R ==\n")
ok("R/_disable_autoload.R existe", file.exists("R/_disable_autoload.R"))
cod <- trimws(readLines("R/_disable_autoload.R", warn = FALSE))
ok("no tiene código: solo comentarios", all(!nzchar(cod) | startsWith(cod, "#")))
patrones <- if (file.exists(".rscignore")) trimws(readLines(".rscignore", warn = FALSE)) else character()
patrones <- patrones[nzchar(patrones) & !startsWith(patrones, "#")]
tapa <- function(p) any(grepl(utils::glob2rx(sub("/$", "", p)), c("R", "R/_disable_autoload.R", "_disable_autoload.R")))
ok(".rscignore no deja el interruptor fuera del bundle", !any(vapply(patrones, tapa, logical(1))))
e <- new.env()
invisible(shiny::loadSupport(raiz, renv = e, globalrenv = NULL))
ok("shiny::loadSupport() lo respeta: no carga nada de R/", length(ls(e, all.names = TRUE)) == 0L)

# como = "shinyapps": shiny::shinyAppDir(), prod's own path.
# como = "sin_interruptor": shiny's steps with R/ loaded into sharedEnv first
#        (tests/helpers/cargar_r.R ignores the switch) -- the start before.
arrancar <- function(como) callr::r(function(raiz, como, sin_red) {
  Sys.unsetenv("HOPDESK_PRODUCTION")
  options(hopdesk.sin_s3 = TRUE)   # T74: R options do not reach callr children; no S3 on purpose
  suppressPackageStartupMessages(library(shiny))   # as in prod's launcher (sourceUTF8 needs ..stacktraceon..)
  avisos <- character()
  res <- withCallingHandlers(tryCatch({
    if (como == "shinyapps") {
      app <- shiny::shinyAppDir(raiz)
    } else {
      setwd(raiz); source(file.path(raiz, "tests/helpers/cargar_r.R"), local = TRUE)
      shared <- new.env(parent = globalenv())
      cargar_r(raiz, renv = shared)
      app_env <- new.env(parent = shared)
      app <- get("sourceUTF8", asNamespace("shiny"))(file.path(raiz, "app.R"), envir = app_env)
    }
    server <- app$serverFuncSource()
    shared_env <- parent.env(environment(server))
    lector <- get(".s3_read_with", envir = environment(server))
    list(ok = TRUE,
         es_shiny = inherits(app, "shiny.appobj"),
         n_shared = if (identical(shared_env, globalenv())) 0L else length(ls(shared_env, all.names = TRUE)),
         lector_en_global = identical(environment(lector), globalenv()),
         sin_red = sin_red())
  }, error = function(e) list(ok = FALSE, error = conditionMessage(e))),
  message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") })
  res$tz <- sum(startsWith(trimws(avisos), "[ENV] TZ"))
  res
}, args = list(raiz = raiz, como = como, sin_red = aislar_global_sin_red))

cat("== 2. shiny::shinyAppDir() (el arranque de prod) ==\n")
a <- arrancar("shinyapps")
if (!isTRUE(a$ok)) message("  ERROR al arrancar: ", a$error)
ok("la app arranca por shinyAppDir y devuelve un shiny.appobj", isTRUE(a$ok) && isTRUE(a$es_shiny))
ok("sin red hacia AWS durante el arranque", isTRUE(a$sin_red))
ok("global.R corrió una sola vez (una línea [ENV] TZ)", identical(as.integer(a$tz), 1L))
ok("el entorno de shiny entre app.R y globalenv (sharedEnv) no tiene nada", identical(a$n_shared, 0L))
ok("las funciones que ve el server viven en globalenv (las mismas que cargan las pruebas)", isTRUE(a$lector_en_global))

cat("== 3. Contraprueba: R/ en sharedEnv antes de app.R (el arranque de antes) ==\n")
b <- arrancar("sin_interruptor")
if (!isTRUE(b$ok)) message("  ERROR al arrancar: ", b$error)
ok("contraprueba: también arranca (todo R/ en orden alfabético, sin error)", isTRUE(b$ok) && isTRUE(b$es_shiny))
ok("contraprueba: el detector ve global.R dos veces", identical(as.integer(b$tz), 2L))
ok("contraprueba: el detector ve objetos en sharedEnv", isTRUE(b$n_shared > 0L))
ok("contraprueba: el detector ve el server en las copias de sharedEnv", identical(b$lector_en_global, FALSE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
