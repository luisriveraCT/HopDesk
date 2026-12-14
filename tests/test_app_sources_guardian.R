# =============================================================================
# tests/test_app_sources_guardian.R
# Every R/*.R the app uses is source()d from app.R -- directly or through a
# file app.R sources (global.R, ledger_module.R...). Never left to shinyapps'
# autoload of R/: tests/helpers/arranque_app.R (T15) and every test that
# sources app.R have no autoload, so a file missing there is a function
# missing there. Found in the T109: R/pasivos_engine.R had no source; in
# arranque_app the Pasivos wizard died on `.periods_per_year`.
#   1. every R/*.R is loaded from app.R or is in EXCEPCIONES with its reason;
#   2. the list stays honest: each exception exists, is not loaded by the app,
#      and no file the app loads calls one of its functions;
#   3. R/pasivos_engine.R is loaded (the T109 case), and the guardian sees it
#      missing when its line is taken out (counter-proof in memory);
#   4. the file that defines auth_invalidar_indice() (R/auth.R) is loaded, so
#      the exists() in auth_save_usuarios never hides a missing source() in
#      prod (T166b), with the same counter-proof.
# Run from project root:  Rscript --vanilla tests/test_app_sources_guardian.R
# =============================================================================
cat("=== test_app_sources_guardian ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, cond, detalle = NULL) {
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else {
    cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L
    if (length(detalle)) cat("       ", paste(detalle, collapse = "\n        "), "\n")
  }
}

# Files the app does not load, on purpose -- and why.
EXCEPCIONES <- c(
  "_disable_autoload.R"       = "shiny's switch, no code: with it shiny does not load R/ by itself and app.R is the only loader (PERF19; tests/test_arranque_como_shinyapps.R)",
  "avisos_archivo.R"          = "only the weekly emails job (scripts/avisos_job.R); the app never calls it",
  "avisos_correos.R"          = "only the weekly emails job (scripts/avisos_job.R)",
  "avisos_datos.R"            = "only the weekly emails job (scripts/avisos_job.R)",
  "avisos_inhabiles.R"        = "only the avisos job (scripts/avisos_job.R): the bank non-working day avisos (T116 F2)",
  "avisos_logros.R"           = "only the weekly emails job (scripts/avisos_job.R)",
  "avisos_umbrales.R"         = "only the weekly emails job (scripts/avisos_job.R); Panorama's vigia keeps its own copy of the week",
  "hopdesk_ops_placeholder.R" = "a design marker (Stage 5), no code",
  "notificaciones_correo.R"   = "only the Notificaciones job (scripts/notificaciones_job.R, NOTIF_JOB_ARCHIVOS): the decision, the recipients and the email, over R/avisos_correos.R (T138 F3)",
  "tema_contraste.R"          = "only the theme tests (test_temas_guardian, test_tema_contraste)"
)

codigo <- function(f) {   # the file's lines without whole-line comments
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  l[!grepl("^\\s*#", l)]
}
# The R/ files loaded from `inicio`, following source("R/...") in each one.
cargados <- function(inicio = "app.R", leer = codigo) {
  vistos <- character(); cola <- inicio
  while (length(cola)) {
    f <- cola[1]; cola <- cola[-1]
    if (f %in% vistos || !file.exists(f)) next
    vistos <- c(vistos, f)
    l <- leer(f)
    m <- regmatches(l, regexpr('source\\(\\s*"R/[^"]+\\.R"', l))
    cola <- c(cola, setdiff(sub('"$', "", sub('^source\\(\\s*"', "", m)), vistos))
  }
  vistos
}
todos <- basename(list.files("R", "[.]R$", full.names = TRUE))
app <- cargados()
en_app <- basename(app[startsWith(app, "R/") & !grepl("^R/.+/", app)])

cat("== 1. Every R/*.R is loaded or excepted ==\n")
faltan <- setdiff(todos, c(en_app, names(EXCEPCIONES)))
ok(sprintf("all %d R/*.R files: %d loaded from app.R, %d excepted", length(todos), length(en_app), length(EXCEPCIONES)),
   !length(faltan), paste0("R/", faltan, ": add source(\"R/", faltan, "\") to app.R, or an exception with its reason"))

cat("== 2. The exceptions are honest ==\n")
ok("each exception exists and has a reason", all(names(EXCEPCIONES) %in% todos) && all(nzchar(EXCEPCIONES)),
   setdiff(names(EXCEPCIONES), todos))
ok("no exception is loaded by the app (then it is not one)", !length(intersect(names(EXCEPCIONES), en_app)),
   intersect(names(EXCEPCIONES), en_app))
cod_app <- unlist(lapply(app, function(f) sub("#.*$", "", codigo(f))))
llamadas <- unlist(lapply(names(EXCEPCIONES), function(b) {
  fns <- sub("\\s*<-.*$", "", grep("^[A-Za-z_.][A-Za-z0-9_.]*\\s*<-\\s*function", readLines(file.path("R", b), warn = FALSE, encoding = "UTF-8"), value = TRUE))
  usadas <- fns[vapply(fns, function(fn) any(grepl(paste0("(^|[^A-Za-z0-9_.])", gsub(".", "\\.", fn, fixed = TRUE), "\\("), cod_app)), logical(1))]
  if (length(usadas)) paste0("R/", b, ": ", paste(usadas, collapse = ", ")) else character()
}))
ok("no file the app loads calls a function of an exception", !length(llamadas), llamadas)
# An exception whose reason names a job (scripts/<x>_job.R) is loaded by that
# job: its "R/<file>" is written there (T138 F3 added the second job).
texto_de <- function(f) if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else ""
del_job <- names(EXCEPCIONES)[grepl("scripts/[A-Za-z0-9_]+_job\\.R", EXCEPCIONES)]
su_job <- vapply(del_job, function(b) regmatches(EXCEPCIONES[[b]], regexpr("scripts/[A-Za-z0-9_]+_job\\.R", EXCEPCIONES[[b]])), "")
cargada <- vapply(del_job, function(b) grepl(paste0("R/", b), texto_de(su_job[[b]]), fixed = TRUE), logical(1))
ok(sprintf("the job's exceptions are loaded by their job (%d, %s)", length(del_job), paste(unique(su_job), collapse = ", ")),
   length(del_job) >= 7L && all(cargada), paste0("R/", del_job[!cargada], " is not loaded by ", su_job[!cargada]))

cat("== 3. The T109 case ==\n")
ok("R/pasivos_engine.R is loaded from app.R", "pasivos_engine.R" %in% en_app)
sin_motor <- function(f) { l <- codigo(f); if (identical(f, "app.R")) l[!grepl('source("R/pasivos_engine.R")', l, fixed = TRUE)] else l }
app_sin <- cargados(leer = sin_motor)
ok("counter-proof: without its line, the guardian finds it missing",
   "pasivos_engine.R" %in% setdiff(todos, c(basename(app_sin[startsWith(app_sin, "R/")]), names(EXCEPCIONES))))

cat("== 4. The T166b case ==\n")
# auth_save_usuarios calls auth_invalidar_indice() under exists(): a cache, so
# a fixture without it may skip it. In the app that exists() must never hide a
# missing source(): the file that defines it is always loaded from app.R.
def_indice <- Filter(function(f) any(grepl("^auth_invalidar_indice\\s*<-\\s*function", readLines(f, warn = FALSE, encoding = "UTF-8"))),
                     list.files("R", "[.]R$", full.names = TRUE))
ok("auth_invalidar_indice is defined in exactly one R/*.R file", length(def_indice) == 1L, def_indice)
ok(sprintf("its file (%s) is loaded from app.R and is not an exception", paste(def_indice, collapse = ", ")),
   length(def_indice) == 1L && basename(def_indice) %in% en_app && !(basename(def_indice) %in% names(EXCEPCIONES)))
sin_auth <- function(f) { l <- codigo(f); l[!grepl(paste0('source("', def_indice[1], '")'), l, fixed = TRUE)] }
app_sin_auth <- cargados(leer = sin_auth)
ok("counter-proof: without its source() line, the guardian finds it missing",
   length(def_indice) == 1L && basename(def_indice) %in% setdiff(todos, c(basename(app_sin_auth[startsWith(app_sin_auth, "R/")]), names(EXCEPCIONES))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
