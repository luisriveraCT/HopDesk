# =============================================================================
# tests/test_perf5_ui_real_igual.R  (PERF5)
# The REAL pages of app.R (tests/helpers/arranque_app.R, dev bucket, every
# write voided), served live twice: with the precompiled theme (www/hd_bs)
# and with today's Sass (the decision forced to the fallback). For the app
# page, the login (secure_app) and the invitation page: every stylesheet the
# page links has the same bytes in both, and the same scripts. Also the CPU
# of rendering the app page the first time in each process, as a ratio.
# Needs dev's environment (ARR_ENV_DIR, default C:/Users/luisr/Antiguedad_App);
# without it, it prints SALTADA with the reason -- a skipped run proves nothing.
#   Rscript tests/test_perf5_ui_real_igual.R
# =============================================================================
cat("=== test_perf5_ui_real_igual ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
ENV_DIR <- Sys.getenv("ARR_ENV_DIR", "C:/Users/luisr/Antiguedad_App")
if (!file.exists(file.path(ENV_DIR, ".Renviron.local"))) {
  cat("SALTADA: no hay entorno de dev en ARR_ENV_DIR (", ENV_DIR, "); esta corrida no prueba nada\n", sep = "")
  quit(status = 0L)
}
raiz <- normalizePath(".", winslash = "/")
PAGINAS <- c(app = "?p=app", login = "", invitacion = "?invite=perf5-prueba")

servir <- function(variante, puerto, log) callr::r_bg(function(env_dir, raiz, variante, puerto) {
  setwd(env_dir)
  Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = raiz)
  if (variante == "sass") options(hd.perf5.decision = list(ok = FALSE, motivo = "prueba: Sass forzado"))
  invisible(source(file.path(raiz, "tests/helpers/arranque_app.R")))
  router <- get("ui", envir = globalenv())                            # app.R's router (login / invitation)
  pagina <- environment(get("ui", envir = environment(secured_ui)))$pagina   # the app page itself
  if (!inherits(pagina, "shiny.tag") && !inherits(pagina, "shiny.tag.list")) stop("no encontré la página de la app")
  primera <- TRUE
  cpu <- function() { p <- proc.time(); p[["user.self"]] + p[["sys.self"]] }
  servidor <- function(req) {   # the process's FIRST page pays the theme (a cold start)
    res <- if (grepl("p=app", req$QUERY_STRING %||% "")) pagina else router(req)
    if (primera) {
      primera <<- FALSE; t0 <- cpu()
      invisible(htmltools::renderTags(htmltools::tagList(res, shiny:::shinyDependencies())))
      message(sprintf("[PERF5-MEDIDA] %s %.3f", variante, cpu() - t0))
    }
    res
  }
  shiny::runApp(shiny::shinyApp(servidor, function(input, output, session) {}), port = puerto, launch.browser = FALSE)
}, args = list(env_dir = normalizePath(ENV_DIR, winslash = "/"), raiz = raiz, variante = variante, puerto = puerto),
   stderr = log, stdout = log)

bajar <- function(u, f) tryCatch({ suppressWarnings(utils::download.file(u, f, mode = "wb", quiet = TRUE)); TRUE },
                                 error = function(e) FALSE)
recoger <- function(variante) {
  puerto <- httpuv::randomPort(); log <- tempfile(fileext = ".log")
  h <- servir(variante, puerto, log); on.exit(h$kill(), add = TRUE)
  base <- sprintf("http://127.0.0.1:%d/", puerto); t0 <- Sys.time()
  while (!bajar(base, tempfile())) {
    if (!h$is_alive()) stop("la app (", variante, ") terminó:\n", paste(utils::tail(readLines(log, warn = FALSE), 15), collapse = "\n"))
    if (difftime(Sys.time(), t0, units = "secs") > 300) stop("la app (", variante, ") no respondió en 300 s")
    Sys.sleep(1)
  }
  out <- list()
  for (p in names(PAGINAS)) {
    f <- tempfile(fileext = ".html"); stopifnot(bajar(paste0(base, PAGINAS[[p]]), f))
    html <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    css <- unique(gsub('^href="|"$', "", regmatches(html, gregexpr('href="[^"]+[.]css[^"]*"', html))[[1]]))
    js  <- unique(gsub('^src="|"$', "", regmatches(html, gregexpr('src="[^"]+[.]js[^"]*"', html))[[1]]))
    css <- css[!grepl("^https?:", css)]
    md5 <- vapply(css, function(h) { g <- tempfile(); if (bajar(paste0(base, h), g)) unname(tools::md5sum(g)) else NA_character_ }, character(1))
    sin_ver <- function(x) sub("-[0-9][0-9.]*(-[0-9]+)?/", "/", sub("[?].*$", "", x))   # "selectize-0.15.2.1/x" -> "selectize/x"
    out[[p]] <- list(css = stats::setNames(md5, sin_ver(css)), js = sin_ver(js))
  }
  Sys.sleep(1)
  out$log <- readLines(log, warn = FALSE)
  out
}

t0 <- Sys.time()
pre  <- tryCatch(recoger("pre"),  error = function(e) { message("  ERROR: ", conditionMessage(e)); NULL })
sass <- tryCatch(recoger("sass"), error = function(e) { message("  ERROR: ", conditionMessage(e)); NULL })
cat(sprintf("      | two real apps on dev: %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
if (nzchar(Sys.getenv("PERF5_VOLCAR"))) saveRDS(list(pre = pre, sass = sass), Sys.getenv("PERF5_VOLCAR"))
ok("0: both real apps started and served the 3 pages", !is.null(pre) && !is.null(sass))
if (!is.null(pre) && !is.null(sass)) {
  ok("1: the precompiled run decided precompiled ([PERF5] line), the forced one used Sass",
     any(grepl("[PERF5] tema precompilado", pre$log, fixed = TRUE)) && !any(grepl("[PERF5] tema precompilado", sass$log, fixed = TRUE)))
  for (p in names(PAGINAS)) {
    # Only the dependencies' files: www/*.css are static (this small server does not serve them).
    a <- pre[[p]]$css; a <- a[grepl("/", names(a))]; b <- sass[[p]]$css; b <- b[grepl("/", names(b))]
    iguales <- setequal(names(a), names(b)) && !anyNA(a) && !anyNA(b) && identical(a[sort(names(a))], b[sort(names(b))])
    ok(sprintf("2 %s: its %d stylesheets have the same bytes with the precompiled theme as with Sass", p, length(a)), iguales)
    if (!iguales) {
      d <- union(setdiff(names(a), names(b)), names(a)[names(a) %in% names(b) & a != b[names(a)]])
      cat("      | differ:", paste(utils::head(d, 6), collapse = ", "), "\n")
    }
    ok(sprintf("3 %s: the same %d scripts", p, length(pre[[p]]$js)), setequal(pre[[p]]$js, sass[[p]]$js))
  }
  m <- function(x) as.numeric(sub(".*\\] [a-z]+ ", "", grep("[PERF5-MEDIDA]", x, fixed = TRUE, value = TRUE)[1]))
  cat(sprintf("      | CPU of the first page of the process (the login): Sass %.2f s, precompiled %.2f s (ratio %.1fx)\n",
              m(sass$log), m(pre$log), m(sass$log) / m(pre$log)))
  ok("4: the precompiled first render is cheaper than Sass's (same run)", isTRUE(m(pre$log) < m(sass$log)))
}
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
