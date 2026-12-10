# =============================================================================
# tests/test_perf10_jit.R
# PERF10: R's JIT compiler is off for the app's process.
#   1. app.R's FIRST top-level expression is `invisible(compiler::enableJIT(0))`
#      (or `compiler::enableJIT(0)`): before options(), before the first
#      source(), so before any session can run server() -- the ~27 s of
#      compiling that the first session paid (PERF9b_LISTO.md).
#   2. Nothing in app.R or R/ turns it back on: no other enableJIT() call, no
#      compilePKGS(), no Sys.setenv(R_ENABLE_JIT = ...).
#   3. Running that first expression really leaves the JIT at level 0.
#   4. The checker catches its mutants (line deleted, moved below the first
#      source(), level 3, commented out, a re-enable in an R/ file).
# Static: reads the code's syntax tree (comments never count), runs no app.
# Run from project root:  Rscript tests/test_perf10_jit.R
# =============================================================================
cat("=== test_perf10_jit ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

# Name of a call's function: f(...) -> "f"; pkg::f(...) / pkg:::f(...) -> "f".
nombre_de <- function(e) {
  f <- e[[1]]
  if (is.symbol(f)) return(as.character(f))
  if (is.call(f) && is.symbol(f[[1]]) && as.character(f[[1]]) %in% c("::", ":::") && is.symbol(f[[3]])) return(as.character(f[[3]]))
  ""
}
# Every call inside an expression, depth first.
llamadas <- function(e) {
  if (!is.call(e)) return(list())
  c(list(e), unlist(lapply(as.list(e)[-1], llamadas), recursive = FALSE))
}
es_apagado <- function(e) {
  if (is.call(e) && identical(nombre_de(e), "invisible") && length(e) == 2L) e <- e[[2]]
  is.call(e) && identical(nombre_de(e), "enableJIT") && length(e) == 2L && is.numeric(e[[2]]) && identical(as.numeric(e[[2]]), 0)
}
# The checker: app.R's lines + a named list of R/ files' lines -> problems found.
revisar <- function(app_lineas, r_archivos) {
  p <- character()
  ex <- tryCatch(parse(text = app_lineas, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return("app.R does not parse")
  if (!length(ex) || !es_apagado(ex[[1]])) p <- c(p, "app.R: the first top-level expression is not invisible(compiler::enableJIT(0))")
  i_src <- which(vapply(ex, function(e) "source" %in% all.names(e), TRUE))[1]
  i_jit <- which(vapply(ex, es_apagado, TRUE))
  if (length(i_jit) != 1L) p <- c(p, sprintf("app.R: %d top-level enableJIT(0), expected 1", length(i_jit)))
  else if (!is.na(i_src) && i_jit > i_src) p <- c(p, "app.R: enableJIT(0) comes after the first source()")
  todos <- c(list(app.R = app_lineas), r_archivos)
  for (f in names(todos)) {
    ex_f <- tryCatch(parse(text = todos[[f]], keep.source = FALSE), error = function(e) NULL)
    if (is.null(ex_f)) { p <- c(p, paste(f, "does not parse")); next }
    for (k in seq_along(ex_f)) {
      if (identical(f, "app.R") && k == i_jit[1] && length(i_jit) == 1L) next   # the one allowed
      for (cl in llamadas(ex_f[[k]])) {
        n <- nombre_de(cl)
        if (identical(n, "enableJIT")) p <- c(p, paste0(f, ": another enableJIT() call: ", paste(deparse(cl), collapse = " ")))
        if (identical(n, "compilePKGS")) p <- c(p, paste0(f, ": compilePKGS() call"))
        if (identical(n, "Sys.setenv") && "R_ENABLE_JIT" %in% names(as.list(cl))) p <- c(p, paste0(f, ": Sys.setenv(R_ENABLE_JIT = ...)"))
      }
    }
  }
  p
}

app <- readLines("app.R", warn = FALSE)
rs <- list.files("R", "\\.[rR]$", full.names = TRUE)
r_archivos <- setNames(lapply(rs, readLines, warn = FALSE), rs)

# ── 1-2. the real code ─────────────────────────────────────────────────────
prob <- revisar(app, r_archivos)
if (length(prob)) cat(paste("   ", prob), sep = "\n")
ok(sprintf("1-2 app.R turns the JIT off first, and nothing in app.R or R/ (%d files) turns it back on", length(rs)), !length(prob))

# ── 3. the first expression really sets level 0 ────────────────────────────
antes <- compiler::enableJIT(-1)
nivel <- tryCatch({ eval(parse(text = app, keep.source = FALSE)[[1]], envir = new.env()); compiler::enableJIT(-1) },
                  finally = compiler::enableJIT(antes))
ok("3 evaluating app.R's first expression leaves the JIT at level 0", identical(as.integer(nivel), 0L))

# ── 4. mutants ─────────────────────────────────────────────────────────────
i_linea <- grep("^invisible\\(compiler::enableJIT\\(0\\)\\)", app)
i_source <- grep("^source\\(", app)[1]
ok("4a the line is there once, above the first source()", length(i_linea) == 1L && !is.na(i_source) && i_linea < i_source)
if (length(i_linea) == 1L && !is.na(i_source)) {
  muta <- list(
    borrada    = app[-i_linea],
    movida     = append(app[-i_linea], app[i_linea], after = i_source - 1L),   # right after the first source()
    nivel3     = sub("enableJIT\\(0\\)", "enableJIT(3)", app),
    comentada  = { x <- app; x[i_linea] <- paste("#", x[i_linea]); x },
    duplicada  = append(app, "compiler::enableJIT(3)", after = i_source)
  )
  for (k in names(muta)) ok(sprintf("4b mutant '%s' of app.R is caught", k), length(revisar(muta[[k]], r_archivos)) > 0L)
  primero <- names(r_archivos)[1]
  for (k in c("compiler::enableJIT(3)", "enableJIT(1)", "compiler::compilePKGS(TRUE)", "Sys.setenv(R_ENABLE_JIT = 3)")) {
    r2 <- r_archivos; r2[[primero]] <- c(r2[[primero]], paste0("f_mutante <- function() { ", k, " }"))
    ok(sprintf("4c mutant '%s' inside a function of an R/ file is caught", k), length(revisar(app, r2)) > 0L)
  }
}

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
