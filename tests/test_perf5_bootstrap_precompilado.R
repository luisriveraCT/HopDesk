# =============================================================================
# tests/test_perf5_bootstrap_precompilado.R  (PERF5)
# www/hd_bs: hd_bs_theme() compiled ahead (scripts/generar_bootstrap_css.R).
# No S3, no Chrome (G9 starts a small local app).
#   G1 the manifest's package versions are the installed ones; shiny is 1.11.1
#      (the copy of shiny-sass is "1.11.1.1")
#   G2 the theme's fingerprint is hd_bs_theme()'s
#   G3 every file has the manifest's md5, nothing extra; the font licence is there
#   G4 the decision with the real folder: precompiled, the 5 dependencies, each
#      version + ".1"; each page's list is among them
#   G5 every fallback: no manifest, other versions, another theme, a missing
#      file, an error inside (broken JSON, broken RDS) -> hd_bs_theme() and the
#      fixed [PERF5] AVISO line
#   G6 one decision per process, the same for the 3 pages
#   G7 a page rendered with it links our bootstrap, once
#   G8 app.R: the 3 pages use hd_bs_tema() and their hd_bs_dependencias()
#   G9 the generator, run again, gives the same files
# Run from the project root:  Rscript tests/test_perf5_bootstrap_precompilado.R
# =============================================================================
cat("=== test_perf5_bootstrap_precompilado ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(htmltools) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
for (f in c("R/i18n.R", "R/monedas.R", "R/tema_registro.R")) source(f, encoding = "UTF-8")
DIR <- "www/hd_bs"
man <- jsonlite::fromJSON(file.path(DIR, "manifiesto.json"), simplifyVector = FALSE)

# ── G1–G3: the folder is current ─────────────────────────────────────────────
inst <- vapply(HD_BS_PAQUETES, function(p) as.character(utils::packageVersion(p)), character(1))
ok(sprintf("G1: the manifest's versions are the installed ones (%s)", paste(HD_BS_PAQUETES, inst, collapse = ", ")),
   identical(unname(vapply(HD_BS_PAQUETES, function(p) man$versiones[[p]] %||% "?", character(1))), unname(inst)))
ok("G1: shiny is 1.11.1 (the shiny-sass copy is \"1.11.1.1\"; another shiny: regenerate)",
   identical(as.character(utils::packageVersion("shiny")), "1.11.1"))
ok(sprintf("G2: the theme's fingerprint is hd_bs_theme()'s (%s)", .hd_bs_huella()), identical(man$huella, .hd_bs_huella()))
md5 <- tools::md5sum(file.path(DIR, names(man$archivos)))
ok(sprintf("G3: the %d files have the manifest's md5", length(man$archivos)),
   length(man$archivos) > 0L && identical(unname(md5), unname(unlist(man$archivos))))
hay <- sub(paste0("^", DIR, "/"), "", list.files(DIR, recursive = TRUE, full.names = TRUE))
ok("G3: nothing else in the folder (besides the manifest, the RDS, LEEME.md and the licence)",
   setequal(hay, c(names(man$archivos), "manifiesto.json", "dependencias.rds", "LEEME.md", "OFL-Lato.txt")))
ok("G3: the Lato licence sits next to the fonts (OFL 1.1, full text)",
   any(grepl("SIL OPEN FONT LICENSE Version 1.1", readLines(file.path(DIR, "OFL-Lato.txt"), warn = FALSE), fixed = TRUE)) &&
     any(grepl("fonts/.*[.]woff2$", names(man$archivos))))

# ── G4: the decision with the real folder ────────────────────────────────────
d <- suppressMessages(.hd_bs_decidir(DIR))
nom <- vapply(d$deps, `[[`, character(1), "name"); ver <- vapply(d$deps, `[[`, character(1), "version")
ok("G4: precompiled, the 5 dependencies, each with its version + \".1\"",
   isTRUE(d$ok) && setequal(nom, HD_BS_TEMATICAS) && all(grepl("[.]1$", ver)))
ok("G4: each page's list is among the 5 (app = all)",
   all(unlist(HD_BS_PAGINAS) %in% HD_BS_TEMATICAS) && setequal(HD_BS_PAGINAS$app, HD_BS_TEMATICAS))

# ── G5: every fallback, with its fixed line ──────────────────────────────────
copia <- function(rompe) {
  raiz <- tempfile("perf5"); dir.create(file.path(raiz, "www"), recursive = TRUE)
  file.copy(DIR, file.path(raiz, "www"), recursive = TRUE)
  rompe(file.path(raiz, "www", "hd_bs")); file.path(raiz, "www", "hd_bs")
}
editar_json <- function(cambio) function(dir) {
  m <- jsonlite::fromJSON(file.path(dir, "manifiesto.json"), simplifyVector = FALSE)
  writeLines(jsonlite::toJSON(cambio(m), auto_unbox = TRUE), file.path(dir, "manifiesto.json"))
}
casos <- list(
  "no manifest"         = function(dir) unlink(file.path(dir, "manifiesto.json")),
  "another bslib"       = editar_json(function(m) { m$versiones$bslib <- "0.0.1"; m }),
  "another theme"       = editar_json(function(m) { m$huella <- "5|flatly|#000000"; m }),
  "a missing file"      = function(dir) unlink(file.path(dir, names(man$archivos)[1])),
  "broken JSON (error)" = function(dir) writeLines("{ no es json", file.path(dir, "manifiesto.json")),
  "broken RDS (error)"  = function(dir) writeLines("nada", file.path(dir, "dependencias.rds")))
for (k in names(casos)) {
  dir <- copia(casos[[k]])
  msj <- character(); r <- withCallingHandlers(.hd_bs_decidir(dir),
    message = function(m) { msj <<- c(msj, conditionMessage(m)); invokeRestart("muffleMessage") })
  ok(sprintf("G5 %s: fallback to Sass, with the fixed [PERF5] AVISO line", k),
     !isTRUE(r$ok) && nzchar(r$motivo) && any(grepl("[PERF5] AVISO: SE USA SASS", msj, fixed = TRUE)))
}

# ── G6: one decision per process, the same for the 3 pages ───────────────────
dir_mal <- copia(casos[["no manifest"]])
options(hd.perf5.decision = NULL); Sys.setenv(HD_APP_DIR = dirname(dirname(dir_mal)))
suppressMessages(hd_bs_decision())
Sys.setenv(HD_APP_DIR = getwd())   # the folder is fine now, but the process already decided
ok("G6: decided once: a fallback stays the fallback for the process, for the 3 pages",
   !isTRUE(hd_bs_decision()$ok) && identical(bslib::theme_bootswatch(hd_bs_tema()), "flatly") &&
     is.null(hd_bs_dependencias("app")) && is.null(hd_bs_dependencias("login")) && is.null(hd_bs_dependencias("invitacion")))
options(hd.perf5.decision = NULL)
suppressMessages(hd_bs_decision())
ok("G6: precompiled: bslib's own theme (no bootswatch: nothing to compile), each page its own dependencies",
   isTRUE(hd_bs_decision()$ok) && is.null(bslib::theme_bootswatch(hd_bs_tema())) &&
     setequal(vapply(hd_bs_dependencias("login"), `[[`, "", "name"), HD_BS_PAGINAS$login) &&
     setequal(vapply(hd_bs_dependencias("invitacion"), `[[`, "", "name"), HD_BS_PAGINAS$invitacion) &&
     length(hd_bs_dependencias()) == 5L)

# ── G7: a page with it links our bootstrap, once ─────────────────────────────
r <- renderTags(bslib::page_navbar(title = "x", theme = hd_bs_tema(), header = hd_bs_dependencias(), bslib::nav_panel("A", "a")))
bs <- Filter(function(x) x$name == "bootstrap", resolveDependencies(r$dependencies))
ok("G7: one bootstrap, ours (5.3.1.1, from www/hd_bs, the manifest's bytes)",
   length(bs) == 1L && identical(bs[[1]]$version, "5.3.1.1") && grepl("www/hd_bs/bootstrap-5.3.1.1$", bs[[1]]$src$file) &&
     identical(unname(tools::md5sum(file.path(bs[[1]]$src$file, bs[[1]]$stylesheet))), man$archivos[["bootstrap-5.3.1.1/bootstrap.min.css"]]))

# ── G8: app.R ────────────────────────────────────────────────────────────────
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
cuenta <- function(p) lengths(regmatches(app, gregexpr(p, app, fixed = TRUE)))
ok("G8: app.R -- 3 pages with theme = hd_bs_tema(), none with hd_bs_theme(); each page asks for its own dependencies",
   cuenta("theme = hd_bs_tema()") + cuenta("theme    = hd_bs_tema()") == 3L && !grepl("theme\\s*=\\s*hd_bs_theme\\(\\)", app) &&
     cuenta("hd_bs_dependencias(),") == 1L && cuenta('hd_bs_dependencias("login")') == 1L &&
     cuenta('hd_bs_dependencias("invitacion")') == 1L)

# ── G9: the generator gives the same files ───────────────────────────────────
otro <- tempfile("hd_bs_regen")
st <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "scripts/generar_bootstrap_css.R", shQuote(otro)),
              stdout = FALSE, stderr = FALSE)
ok("G9: run again, the generator writes the same files, byte for byte (a stale www/hd_bs fails here)",
   identical(st, 0L) && {
     m2 <- jsonlite::fromJSON(file.path(otro, "manifiesto.json"), simplifyVector = FALSE)
     identical(m2$archivos, man$archivos) && identical(m2$huella, man$huella) && identical(m2$versiones, man$versiones) })

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
