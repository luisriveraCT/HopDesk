# =============================================================================
# tests/test_t170_limpieza_chrome.R
# T170: test_t154_escalera_chromote and test_vencidos_alto_chromote failed in
# barrido_chromote.sh (T169), and at the base too, with "the page has no
# Vencidos". Chrome had got ERR_CONNECTION_REFUSED: their own app was
# already dead, with nobody else on the port. Both registered their cleanup
# in a top-level on.exit() AFTER starting the app, and the sweep runs every
# test with source(), where a top-level on.exit() runs as soon as its own
# line ends: it stopped the app it had just started. `Rscript file.R` never
# runs a top-level on.exit() at all, so they had passed when run that way.
#   A. The mechanism, in two child R processes: a top-level on.exit() never
#      runs under `Rscript file.R` and runs AT ONCE under source(); a
#      tryCatch(finally =) runs at the end both ways, also after an error.
#   B. Guard: no tests/*_chromote.R has a top-level on.exit() after a
#      top-level line that starts an app or Chrome (start_bg_app, r_bg,
#      new_chromote_session, ChromoteSession). The guard catches the old
#      pattern (B.1, a sample) and is clean today (B.2).
#   C. The two tests: a free port (httpuv::randomPort()) and the cleanup
#      (stop_bg_app) in the finally of a top-level tryCatch.
# Mutant: putting back either test's old on.exit (or its fixed port) fails
# B.2 (or C).
#
# Run from project root:  Rscript tests/test_t170_limpieza_chrome.R
# =============================================================================
cat("=== test_t170_limpieza_chrome ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── A. The mechanism ────────────────────────────────────────────────────────
rs <- file.path(R.home("bin"), "Rscript")
correr <- function(codigo, como) {
  f <- tempfile(fileext = ".R"); on.exit(unlink(f))   # (inside a function: runs at its end)
  writeLines(codigo, f)
  args <- if (como == "archivo") shQuote(f)
          else c("-e", shQuote("source(commandArgs(TRUE)[1])"), shQuote(f))
  # --vanilla written in the system2() call itself: T173's guardian
  # (test_t173_llaves_reales_guardian, 8847c4ea) reads the call's text, and
  # without it the child could read the user .Renviron (prod keys).
  out <- suppressWarnings(system2(rs, c("--vanilla", args), stdout = TRUE, stderr = FALSE))
  grep("^(arranca|usa|limpia)$", out, value = TRUE)
}
con_on_exit <- c('cat("arranca\\n")', 'on.exit(cat("limpia\\n"), add = TRUE)', 'cat("usa\\n")')
con_finally <- c('cat("arranca\\n")', 'tryCatch({ cat("usa\\n") }, finally = cat("limpia\\n"))')
con_error   <- c('cat("arranca\\n")', 'tryCatch({ cat("usa\\n"); stop("falla la prueba") }, finally = cat("limpia\\n"))')
ok("A.1 top-level on.exit(), `Rscript file.R`: never runs (no cleanup at all)",
   identical(correr(con_on_exit, "archivo"), c("arranca", "usa")))
ok("A.2 top-level on.exit(), source() as the sweep runs tests: runs AT ONCE, before the app is used",
   identical(correr(con_on_exit, "source"), c("arranca", "limpia", "usa")))
ok("A.3 tryCatch(finally =): cleans up at the end, both ways",
   identical(correr(con_finally, "archivo"), c("arranca", "usa", "limpia")) &&
   identical(correr(con_finally, "source"),  c("arranca", "usa", "limpia")))
ok("A.4 tryCatch(finally =): also when the test stops with an error, both ways",
   identical(correr(con_error, "archivo"), c("arranca", "usa", "limpia")) &&
   identical(correr(con_error, "source"),  c("arranca", "usa", "limpia")))

# ── B. Guard over tests/*_chromote.R ────────────────────────────────────────
arranca <- function(e) any(all.names(e) %in% c("start_bg_app", "r_bg", "new_chromote_session", "ChromoteSession"))
# Top-level on.exit() lines that come after a top-level line starting an app or Chrome.
on_exit_tras_arrancar <- function(ex) {
  vivo <- FALSE; malas <- 0L
  for (e in as.list(ex)) {
    if (!is.call(e) || !is.name(e[[1]])) next
    h <- as.character(e[[1]])
    if (h == "on.exit" && vivo) malas <- malas + 1L
    if (h %in% c("<-", "=") && length(e) == 3L && arranca(e[[3]])) vivo <- TRUE
  }
  malas
}
ok("B.1 the guard catches the old pattern (app started, then a top-level on.exit())",
   on_exit_tras_arrancar(parse(text = c('app <- tryCatch(start_bg_app("x", 1L), error = function(e) NULL)', 'b <- NULL',
                                        'on.exit({ stop_bg_app(app) }, add = TRUE)'))) == 1L &&
   on_exit_tras_arrancar(parse(text = c('app <- NULL', 'on.exit(stop_bg_app(app), add = TRUE)',
                                        'app <- start_bg_app("x", 1L)'))) == 0L)
malas <- Filter(function(f) on_exit_tras_arrancar(parse(f, keep.source = FALSE)) > 0L, Sys.glob("tests/*_chromote.R"))
ok(sprintf("B.2 no Chrome test registers its cleanup in a top-level on.exit() after starting (%s)",
           if (length(malas)) paste(basename(malas), collapse = ", ") else "none"),
   length(Sys.glob("tests/*_chromote.R")) > 50L && length(malas) == 0L)

# ── C. The two tests ────────────────────────────────────────────────────────
limpia_en_finally <- function(f) {
  ex <- as.list(parse(f, keep.source = FALSE))
  puerto <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("PORT")), ex)
  tc <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("tryCatch")) && !is.null(e$finally), ex)
  length(puerto) == 1L && identical(deparse(puerto[[1]][[3]]), "httpuv::randomPort()") &&
    length(tc) == 1L && "stop_bg_app" %in% all.names(tc[[1]]$finally) && "new_chromote_session" %in% all.names(tc[[1]][[2]])
}
for (f in c("tests/test_t154_escalera_chromote.R", "tests/test_vencidos_alto_chromote.R"))
  ok(sprintf("C %s: free port; Chrome and the app closed in the finally of a top-level tryCatch", basename(f)),
     limpia_en_finally(f))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
