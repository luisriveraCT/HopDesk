# =============================================================================
# tests/test_simbolos_solo_app.R
# HOTFIX2 (2026-12-22): shinyapps runs app.R in its OWN environment (a child of
# shiny's sharedEnv, itself a child of globalenv). What app.R assigns at its top
# level lives there. Every R/*.R file is source()'d by app.R/global.R into
# globalenv, so its functions see globalenv and NOT app.R's environment.
# movil_pestanas_opciones() (R/movil_pestanas.R) read HD_PESTANAS_FINANCIERAS,
# defined only at app.R's top level: «object not found» killed every session
# right after sign-in in prod, while every local start (source("app.R") into
# globalenv) and the T15 saw nothing.
#
# The guard, static (no app start, no network):
#   1. the names app.R assigns at its top level and NOT into globalenv
#      (assign(..., envir = globalenv()) or <<- at its top level) and that no
#      R/*.R file defines at ITS top level: "only in app.R";
#   2. no function in R/ (its body or its default arguments,
#      codetools::findGlobals) reads one of them;
#   3. the guard is not blind: a planted function that reads one is caught,
#      and HD_PESTANAS_FINANCIERAS without the hotfix's assign() is caught.
# Run from the repo root: Rscript --vanilla tests/test_simbolos_solo_app.R
# =============================================================================
cat("=== test_simbolos_solo_app ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

es_asig <- function(e) is.call(e) && length(e) == 3L && is.name(e[[1]]) &&
  as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]])
es_global <- function(x) {   # globalenv() / .GlobalEnv
  (is.call(x) && identical(x[[1]], as.name("globalenv"))) || identical(x, as.name(".GlobalEnv"))
}
# Names app.R leaves only in its own environment.
solo_app <- function(exprs, definidos_r) {
  propios <- character(); al_global <- character()
  for (e in exprs) {
    if (!is.call(e)) next
    if (es_asig(e)) propios <- c(propios, as.character(e[[2]]))
    if (identical(e[[1]], as.name("<<-")) && is.name(e[[2]])) al_global <- c(al_global, as.character(e[[2]]))
    if (identical(e[[1]], as.name("assign")) && is.character(e[[2]]) &&
        any(vapply(as.list(e)[-1], es_global, logical(1)))) al_global <- c(al_global, e[[2]])
  }
  setdiff(unique(propios), c(al_global, definidos_r))
}
# Top-level names of an R/ file.
nombres_r <- function(exprs) unique(unlist(lapply(exprs, function(e) {
  if (es_asig(e)) return(as.character(e[[2]]))
  if (is.call(e) && identical(e[[1]], as.name("assign")) && is.character(e[[2]])) return(e[[2]])
  NULL
})))
# Every function written in an R/ file (top level or nested), with where it is.
funciones <- function(exprs, archivo) {
  out <- list()
  andar <- function(e, nombre) {
    if (!is.call(e)) return(invisible())
    if (es_asig(e) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) nombre <- as.character(e[[2]])
    if (identical(e[[1]], as.name("function"))) {
      f <- tryCatch(eval(e, envir = baseenv()), error = function(err) NULL)
      if (is.function(f)) out[[length(out) + 1L]] <<- list(donde = paste0(archivo, "::", nombre), f = f)
    }
    for (k in seq_along(e)[-1]) { a <- e[[k]]; if (!missing(a) && is.call(a)) andar(a, nombre) }
  }
  for (e in exprs) andar(e, "<top>")
  out
}
lecturas <- function(funcs, prohibidos) {
  hits <- character()
  for (x in funcs) {
    g <- tryCatch(codetools::findGlobals(x$f), error = function(e) character())
    malos <- intersect(g, prohibidos)
    if (length(malos)) hits <- c(hits, paste0(x$donde, " lee ", paste(malos, collapse = ", ")))
  }
  hits
}

archivos_r <- list.files("R", "\\.R$", recursive = TRUE, full.names = TRUE)
cod_r <- lapply(archivos_r, function(a) parse(a, keep.source = FALSE, encoding = "UTF-8"))
definidos_r <- unique(unlist(lapply(cod_r, nombres_r)))
app_exprs <- parse("app.R", keep.source = FALSE, encoding = "UTF-8")
prohibidos <- solo_app(app_exprs, definidos_r)
funcs <- unlist(Map(funciones, cod_r, archivos_r), recursive = FALSE)

ok(sprintf("1 the sweep is not empty (%d R/ files, %d functions, %d names only in app.R)",
           length(archivos_r), length(funcs), length(prohibidos)),
   length(archivos_r) > 50L && length(funcs) > 500L && length(prohibidos) > 5L)
hits <- lecturas(funcs, prohibidos)
ok(sprintf("2 no function in R/ reads a name that only app.R defines%s",
           if (length(hits)) paste0(" — ", paste(hits, collapse = "; ")) else ""),
   !length(hits))

# 3. Not blind.
plantado <- parse(text = c("f_mala <- function(x = HD_PESTANAS_FINANCIERAS) x",
                           "f_mala2 <- function() { g <- function() ui; g() }",
                           "f_bien <- function(HD_PESTANAS_FINANCIERAS) HD_PESTANAS_FINANCIERAS"), keep.source = FALSE)
sin_hotfix <- Filter(function(e) !(is.call(e) && identical(e[[1]], as.name("assign")) &&
                                    identical(e[[2]], "HD_PESTANAS_FINANCIERAS")), as.list(app_exprs))
prohib_sin <- solo_app(sin_hotfix, definidos_r)
h3 <- lecturas(funciones(plantado, "plantado.R"), union(prohib_sin, "ui"))
ok("3a a planted reader is caught (default argument, nested function), a parameter of the same name is not",
   setequal(h3, c("plantado.R::f_mala lee HD_PESTANAS_FINANCIERAS",   # the nested g is seen
                 "plantado.R::f_mala2 lee ui", "plantado.R::g lee ui")))   # from both levels
ok("3b without HOTFIX2's assign(), R/movil_pestanas.R reading HD_PESTANAS_FINANCIERAS is caught",
   any(grepl("^R/movil_pestanas.R::.* lee .*HD_PESTANAS_FINANCIERAS", lecturas(funcs, prohib_sin))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
