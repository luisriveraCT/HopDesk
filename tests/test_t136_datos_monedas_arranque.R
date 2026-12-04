# =============================================================================
# tests/test_t136_datos_monedas_arranque.R  (T136)
# ARR_FORZAR_DATOS_MONEDAS, the knob of tests/helpers/arranque_app.R that
# lets the real app show Bancos and Pasivos with rows in several currencies
# (dev's networks has accounts but no movements and no liabilities):
#   S. Static: the knob is read only by the harness (outside it, it does
#      nothing); .arr_datos_monedas() makes 3 movements per chosen account,
#      3 liabilities (MXN, USD, EUR) with 3 provisions each, all invented, no
#      bank account number, the client's accounts only by id.
#   V. Live (needs dev's credentials; skipped without them, e.g. in CI): the
#      harness loaded with the knob, in a child process, against dev. The
#      app's own loaders give rows in the 3 tables; Pasivos' daily refresh
#      (forced) has nothing to change; and NOTHING was written -- not even a
#      voided write.
# Run from the project root:  Rscript tests/test_t136_datos_monedas_arranque.R
#   ARR_ENV_DIR: the checkout whose .Renviron/.Renviron.local resolve to dev
#   (default C:/Users/luisr/Antiguedad_App). No line of them is printed.
# =============================================================================
cat("=== test_t136_datos_monedas_arranque ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
HARNESS <- "tests/helpers/arranque_app.R"

# ── S. Static ────────────────────────────────────────────────────────────────
lectores <- character()
for (a in c("app.R", list.files("R", "\\.R$", full.names = TRUE, recursive = TRUE),
            list.files("tests", "\\.R$", full.names = TRUE, recursive = TRUE))) {
  x <- readLines(a, warn = FALSE, encoding = "UTF-8")
  if (any(grepl("ARR_FORZAR_DATOS_MONEDAS", x, fixed = TRUE))) lectores <- c(lectores, a)
}
ok("S1: only the harness reads ARR_FORZAR_DATOS_MONEDAS (nothing in app.R or R/; outside the harness it does nothing)",
   identical(sort(setdiff(lectores, "tests/test_t136_datos_monedas_arranque.R")), HARNESS))
# The data function alone, without running the harness.
for (e in parse(HARNESS, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(".arr_datos_monedas"))) eval(e)
cuentas <- data.frame(id = c("cta-a", "cta-b", "cta-c", "cta-d", "cta-e"), Empresa = c("AA", "AA", "BB", "BB", "BB"),
                      Moneda = c("MXN", "USD", "MXN", "USD", "MXN"), activa = c(TRUE, TRUE, TRUE, TRUE, FALSE),
                      stringsAsFactors = FALSE)
HOY <- as.Date("2026-12-04")
d <- tryCatch(.arr_datos_monedas(cuentas, HOY), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("S2: 3 movements for each of up to 2 active accounts per currency, on the client's account ids, in the month, not after today",
   nrow(d$bancos_movimientos) == 12L && setequal(unique(d$bancos_movimientos$cuenta_id), c("cta-a", "cta-b", "cta-c", "cta-d")) &&
     all(d$bancos_movimientos$fecha >= as.Date("2026-12-01") & d$bancos_movimientos$fecha <= HOY) &&
     !anyDuplicated(d$bancos_movimientos$id) && !any(d$bancos_movimientos$eliminado))
ok("S3: 3 active liabilities without a rule, MXN, USD and EUR, in the client's first company",
   nrow(d$pasivos_liabilities) == 3L && identical(d$pasivos_liabilities$moneda_pago, c("MXN", "USD", "EUR")) &&
     all(d$pasivos_liabilities$estado == "active") && all(is.na(d$pasivos_liabilities$recurrence_type)) &&
     all(d$pasivos_liabilities$empresa == "AA"))
ok("S4: 3 future provisional provisions per liability, in its currency",
   nrow(d$pasivos_provisions) == 9L && all(d$pasivos_provisions$fecha_efectiva > HOY) &&
     all(d$pasivos_provisions$estado == "provisional") &&
     identical(as.vector(table(d$pasivos_provisions$moneda_pago)[c("MXN", "USD", "EUR")]), c(3L, 3L, 3L)) &&
     all(d$pasivos_provisions$liability_id %in% d$pasivos_liabilities$id))
texto <- unlist(lapply(d, function(t) unlist(lapply(t, as.character))))
ok("S5: invented through and through: no run of 8+ digits (no account number, CLABE or card), every party a test one",
   !any(grepl("[0-9]{8,}", texto)) &&
     all(grepl("Prueba", c(d$bancos_movimientos$parte, d$pasivos_liabilities$parte))))
ok("S6: no accounts (or a failed read) -> no rows, never an error",
   all(vapply(.arr_datos_monedas(NULL), is.null, logical(1))) &&
     all(vapply(.arr_datos_monedas(cuentas[0, ]), is.null, logical(1))))

# ── V. Live: the harness with the knob, against dev ──────────────────────────
ENV_DIR <- Sys.getenv("ARR_ENV_DIR", "C:/Users/luisr/Antiguedad_App")
if (!file.exists(file.path(ENV_DIR, ".Renviron.local"))) {
  cat("\n SKIP V: no dev environment in ARR_ENV_DIR (", ENV_DIR, ")\n", sep = "")
} else {
  raiz <- normalizePath(".", winslash = "/")
  hijo <- tempfile(fileext = ".R")
  writeLines(c(
    sprintf('setwd("%s")', normalizePath(ENV_DIR, winslash = "/")),
    sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s", ARR_FORZAR_DATOS_MONEDAS = "networks")', raiz),
    sprintf('invisible(source("%s/%s"))', raiz, HARNESS),
    'n <- function(x) if (is.data.frame(x)) nrow(x) else -1L',
    'cat("FILAS", n(load_bancos_movimientos(client_id = "networks")), n(load_pasivos_liabilities(client_id = "networks")),',
    '    n(load_pasivos_provisions(client_id = "networks")), "\\n")',
    'r <- pasivos_refrescar_provisiones("networks", hoy = Sys.Date(), forzar = TRUE)',
    'cat("REFRESCO", isTRUE(r$hecho), if (is.null(r$cambios)) -1L else nrow(r$cambios), is.null(r$tabla), "\\n")'),
    hijo)
  rs <- file.path(R.home("bin"), "Rscript")
  err <- tempfile(); t0 <- Sys.time()
  out <- suppressWarnings(system2(rs, c("--vanilla", shQuote(hijo)), stdout = TRUE, stderr = err))
  log <- readLines(err, warn = FALSE, encoding = "UTF-8")
  cat(sprintf("      | child process: %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  filas <- as.integer(strsplit(sub("^FILAS ", "", grep("^FILAS ", out, value = TRUE)[1]), " ")[[1]])
  ref <- strsplit(sub("^REFRESCO ", "", grep("^REFRESCO ", out, value = TRUE)[1]), " ")[[1]]
  ok("V0: the harness started on dev with the knob (its log says so)",
     any(grepl("[ARRANQUE] app.R from", log, fixed = TRUE)) && any(grepl("antiguedad-rds-dev", log, fixed = TRUE)))
  ok(sprintf("V1: the app's loaders give rows in the 3 tables (movements %s, liabilities %s, provisions %s)",
             filas[1], filas[2], filas[3]),
     length(filas) == 3L && all(filas > 0L) && filas[2] == 3L && filas[3] == 9L)
  ok("V2: the knob logged each read it stood in for",
     sum(grepl("[ARRANQUE] datos de monedas T136 forzados", log, fixed = TRUE)) >= 3L)
  ok("V3: Pasivos' daily refresh (forced) has nothing to change and writes no table",
     identical(ref, c("TRUE", "0", "TRUE")))
  # The app's write layer logs every attempt ([S3_WRITE] calling ...) and the
  # harness every write it voids; neither may appear.
  anuladas <- grep("escritura omitida|\\[S3_WRITE\\] calling", log, value = TRUE)
  ok(sprintf("V4: nothing was written, not even a voided write (%d)", length(anuladas)), !length(anuladas))
  if (length(anuladas)) cat("      |", sub(".*escritura omitida", "omitida", utils::head(anuladas, 5)), sep = "\n      | ")
}
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
