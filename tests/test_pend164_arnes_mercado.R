# =============================================================================
# tests/test_pend164_arnes_mercado.R
# PENDIENTES 164: tests/helpers/arranque_app.R (the T15 and every chromote
# test of the real app) never fetches the market data. mercado_datos_refrescar()
# sent a child to the ECB and the New York Fed on every client sign-in
# (62-98 s); its rows could never be saved (the harness voids writes) and the
# screen read dev's caches anyway.
#   1. the knob is one statement of the harness, AFTER app.R is sourced (app.R
#      defines the real function: before it, the knob would be overwritten)
#   2. by default the app's mercado_datos_refrescar() is replaced: it answers
#      "espera", never calls the real one (no child, no network) and says so
#      once in the log
#   3. ARR_MERCADO_RED = "1" leaves the real one
#   4. the app calls it only by name (app.R's sign-in and Refrescar), so the
#      replacement is what runs; a reference kept by value would skip it
# The knob is taken alone from the harness (the file starts the whole app).
# Run from project root:  Rscript --vanilla tests/test_pend164_arnes_mercado.R
# =============================================================================
cat("=== test_pend164_arnes_mercado ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

ARR <- "tests/helpers/arranque_app.R"
ex <- as.list(parse(ARR, keep.source = FALSE, encoding = "UTF-8"))
txt <- vapply(ex, function(e) paste(deparse(e, width.cutoff = 500L), collapse = " "), "")
i_perilla <- which(grepl("ARR_MERCADO_RED", txt, fixed = TRUE) & grepl("mercado_datos_refrescar", txt, fixed = TRUE))
i_app     <- which(grepl("source(file.path(raiz, \"app.R\"), local = ", txt, fixed = TRUE))   # HOTFIX2: in its own env, as shinyapps

# ── 1 · where it is ──────────────────────────────────────────────────────────
ok("1.1 the harness has the knob, once", length(i_perilla) == 1L)
ok("1.2 it comes after app.R is sourced (app.R defines the real function)",
   length(i_app) == 1L && length(i_perilla) == 1L && i_perilla > i_app)

# The knob evaluated alone: the harness's log line is collected; the "real"
# function, already in the global environment as app.R leaves it, counts calls.
lineas <- character(); llamadas_reales <- 0L
correr_perilla <- function(red = "") {
  if (nzchar(red)) Sys.setenv(ARR_MERCADO_RED = red) else Sys.unsetenv("ARR_MERCADO_RED")
  assign("mercado_datos_refrescar", function(...) { llamadas_reales <<- llamadas_reales + 1L; "lanzado" }, envir = globalenv())
  h <- new.env(parent = globalenv())
  h$.arr_linea <- function(...) lineas <<- c(lineas, sprintf(...))
  if (length(i_perilla) == 1L) eval(ex[[i_perilla]], envir = h)   # on 072ef5fd there is none: the checks fail, not crash
}

# ── 2 · by default: no fetch ─────────────────────────────────────────────────
lineas <- character(); llamadas_reales <- 0L
correr_perilla()
r <- c(mercado_datos_refrescar(), mercado_datos_refrescar(forzar = TRUE))
ok("2.1 it answers \"espera\" (the sign-in and Refrescar go on as when asked too soon)", identical(r, c("espera", "espera")))
ok("2.2 the real one is never called: no child, no network", llamadas_reales == 0L)
ok("2.3 the log says so, once", length(lineas) == 1L && grepl("[ARRANQUE] mercado: sin bajar", lineas, fixed = TRUE))

# ── 3 · ARR_MERCADO_RED = "1": the real fetch ───────────────────────────────
lineas <- character(); llamadas_reales <- 0L
correr_perilla("1")
ok("3.1 ARR_MERCADO_RED = \"1\" keeps the real one", identical(mercado_datos_refrescar(), "lanzado") && llamadas_reales == 1L &&
     !length(lineas))
Sys.unsetenv("ARR_MERCADO_RED")

# ── 4 · the app calls it by name only ────────────────────────────────────────
usos <- unlist(lapply(c("app.R", list.files("R", pattern = "[.]R$", full.names = TRUE)), function(f) {
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  l <- sub("#.*$", "", l)                                   # code, not comments
  grep("mercado_datos_refrescar", l, value = TRUE, fixed = TRUE)
}))
definicion <- grepl("^mercado_datos_refrescar <- function", usos)
ok("4.1 every use outside its definition is a call by name: mercado_datos_refrescar(",
   sum(definicion) == 1L && length(usos) > 1L && all(grepl("mercado_datos_refrescar(", usos[!definicion], fixed = TRUE)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
