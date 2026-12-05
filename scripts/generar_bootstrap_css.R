# =============================================================================
# scripts/generar_bootstrap_css.R  (PERF5)
# hd_bs_theme() compiled ahead: the 5 dependencies a live session compiles
# with the theme (R/tema_registro.R, HD_BS_TEMATICAS), captured byte for byte
# into www/hd_bs/<name>-<version>.1/, plus dependencias.rds and
# manifiesto.json (package versions, the theme's fingerprint, md5 of every
# file). Run it again after changing hd_bs_theme() or updating bslib, sass,
# shiny, shinyWidgets or htmltools -- test_perf5_bootstrap_precompilado fails
# until you do, and the app falls back to Sass with a [PERF5] AVISO line.
#
#   Rscript --vanilla scripts/generar_bootstrap_css.R [salida]   (default www/hd_bs)
#
# Needs a free local port (a small app in a child process); no S3, no Chrome.
# www/hd_bs/LEEME.md and the font licence (OFL-Lato.txt) are not touched.
# =============================================================================
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
args <- commandArgs(TRUE)
SALIDA <- if (length(args) && nzchar(args[1])) args[1] else "www/hd_bs"
for (f in c("R/i18n.R", "R/monedas.R", "R/tema_registro.R")) source(f, encoding = "UTF-8")
raiz <- normalizePath(".", winslash = "/")
captura <- normalizePath(tempfile("hd_bs_captura"), winslash = "/", mustWork = FALSE); dir.create(captura)
puerto <- httpuv::randomPort()

# ── 1. A live session with hd_bs_theme() and one control of each kind ────────
hijo <- callr::r_bg(function(raiz, captura, puerto, tematicas) {
  setwd(raiz)
  suppressPackageStartupMessages({ library(shiny); library(bslib); library(shinyWidgets) })
  `%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
  for (f in c("R/i18n.R", "R/monedas.R", "R/tema_registro.R")) source(f, encoding = "UTF-8")
  pagina <- function() page_navbar(title = "x", theme = hd_bs_theme(),
    nav_panel("A", card(card_header("c"), tooltip(span("t"), "t"),
      selectInput("s", "s", c("a", "b")), selectizeInput("z", "z", c("a", "b"), multiple = TRUE),
      dateInput("d", "d"), airDatepickerInput("ad", "ad"), airMonthpickerInput("am", NULL),
      pickerInput("p", "p", c("a", "b")), radioGroupButtons("r", "r", c("a", "b")))))
  hecho <- FALSE
  ui <- function(req) {
    p <- pagina()
    if (!hecho) {
      hecho <<- TRUE
      x <- htmltools::renderTags(htmltools::tagList(p, shiny:::shinyDependencies()))
      deps <- Filter(function(d) d$name %in% tematicas, htmltools::resolveDependencies(x$dependencies))
      for (d in deps) {   # the whole source folder; the parent keeps only what is referenced
        dst <- file.path(captura, d$name); dir.create(dst)
        file.copy(list.files(d$src$file, full.names = TRUE, all.files = TRUE, no.. = TRUE), dst, recursive = TRUE)
      }
      saveRDS(deps, file.path(captura, "deps.rds"))
    }
    p
  }
  runApp(shinyApp(ui, function(input, output, session) {}), port = puerto, launch.browser = FALSE)
}, args = list(raiz = raiz, captura = captura, puerto = puerto, tematicas = HD_BS_TEMATICAS))
on.exit(hijo$kill(), add = TRUE)
pedir <- function() tryCatch(suppressWarnings({ con <- url(sprintf("http://127.0.0.1:%d/", puerto)); on.exit(close(con))
                                                readLines(con, warn = FALSE); TRUE }), error = function(e) FALSE)
t0 <- Sys.time()
while (!pedir()) {
  if (!hijo$is_alive()) stop("la app de captura terminó: ", paste(hijo$read_all_error_lines(), collapse = "\n"))
  if (difftime(Sys.time(), t0, units = "secs") > 120) stop("la app de captura no respondió en 120 s")
  Sys.sleep(0.5)
}
while (!file.exists(file.path(captura, "deps.rds"))) {
  if (difftime(Sys.time(), t0, units = "secs") > 180) stop("no se capturaron las dependencias")
  Sys.sleep(0.5)
}
Sys.sleep(1)
invisible(hijo$kill())
deps <- readRDS(file.path(captura, "deps.rds"))
faltan <- setdiff(HD_BS_TEMATICAS, vapply(deps, `[[`, character(1), "name"))
if (length(faltan)) stop("la página no trajo: ", paste(faltan, collapse = ", "))

# ── 2. Only the files each dependency names, and what its CSS references ─────
referidos <- function(dir, archivo) {   # url(...) and @import of a stylesheet, relative only
  css <- paste(readLines(file.path(dir, archivo), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  r <- c(regmatches(css, gregexpr("url\\(['\"]?[^)'\"]+['\"]?\\)", css))[[1]],
         regmatches(css, gregexpr("@import\\s+['\"][^'\"]+['\"]", css))[[1]])
  r <- gsub("^url\\(['\"]?|['\"]?\\)$", "", gsub("^@import\\s+['\"]|['\"]$", "", r))   # both ends
  r <- sub("[?#].*$", "", r)
  r <- r[nzchar(r) & !grepl("^(data:|https?:|//|/)", r)]
  r <- file.path(dirname(archivo), r); r <- sub("^\\./", "", r)
  r <- unique(r)
  if (any(!file.exists(file.path(dir, r))))   # never drop one silently
    stop(archivo, " references files the capture lacks: ", paste(r[!file.exists(file.path(dir, r))], collapse = ", "))
  r
}
nombres_de <- function(x) unlist(lapply(x, function(s) if (is.list(s)) s$src %||% s$href else s))
for (d in list.dirs(SALIDA, recursive = FALSE)) unlink(d, recursive = TRUE)   # only the dependency folders
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
archivos <- list(); salida_deps <- list()
for (d in deps) {
  org <- file.path(captura, d$name)
  ver <- paste0(d$version, ".1")
  carpeta <- paste0(d$name, "-", ver)
  pendientes <- c(nombres_de(d$stylesheet), nombres_de(d$script))
  hechos <- character()
  while (length(pendientes)) {
    a <- pendientes[1]; pendientes <- pendientes[-1]
    if (a %in% hechos) next
    hechos <- c(hechos, a)
    if (grepl("[.]css$", a)) pendientes <- c(pendientes, setdiff(referidos(org, a), hechos))
  }
  for (a in hechos) {
    dst <- file.path(SALIDA, carpeta, a)
    dir.create(dirname(dst), showWarnings = FALSE, recursive = TRUE)
    stopifnot(file.copy(file.path(org, a), dst, overwrite = TRUE))
    archivos[[file.path(carpeta, a)]] <- unname(tools::md5sum(dst))
  }
  d$version <- ver; d$src <- list(file = carpeta); d$package <- NULL; d$all_files <- TRUE
  salida_deps[[length(salida_deps) + 1L]] <- d
}
saveRDS(salida_deps, file.path(SALIDA, "dependencias.rds"), version = 2)
manifiesto <- list(
  generado  = "scripts/generar_bootstrap_css.R",
  huella    = .hd_bs_huella(),
  versiones = as.list(vapply(HD_BS_PAQUETES, function(p) as.character(utils::packageVersion(p)), character(1))),
  dependencias = lapply(salida_deps, function(d) list(nombre = d$name, version = d$version, carpeta = d$src$file)),
  archivos  = archivos[order(names(archivos))])
writeLines(jsonlite::toJSON(manifiesto, auto_unbox = TRUE, pretty = TRUE), file.path(SALIDA, "manifiesto.json"), useBytes = TRUE)
cat(sprintf("Escrito: %s (%d dependencias, %d archivos, %.1f MB)\n", SALIDA, length(salida_deps), length(archivos),
            sum(file.size(file.path(SALIDA, names(archivos)))) / 2^20))
