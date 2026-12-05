# =============================================================================
# tests/test_t136_pdf_menos.R  (T136)
# The documents' Lato has no U+2212 MINUS SIGN: in the PDFs only, it becomes
# U+2013 EN DASH (documento_pdf_preparar(), on the HTML file right before
# pagedown::chrome_print()). Screens, previews and the HTML downloads keep
# U+2212 (monto_moneda() is untouched).
# Found printing the real Reporte PDF: /BaseFont had SegoeUISymbol and
# SegoeUI-Semibold next to Lato, for the minus signs only.
# Run from the project root:  Rscript tests/test_t136_pdf_menos.R
# =============================================================================
cat("=== test_t136_pdf_menos ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
for (f in c("R/i18n.R", "R/monedas.R", "R/tema_registro.R")) source(f, encoding = "UTF-8")
leer <- function(p) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
MENOS <- "−"; GUION <- "–"; RAYA <- "—"

# ── The helper ───────────────────────────────────────────────────────────────
f <- tempfile(fileext = ".html")
txt <- paste0("<p>Saldo ", MENOS, "1,250.00 MXN y ", MENOS, "3K", " ", RAYA, " Ñandú, año</p>")
con <- file(f, "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con)
antes <- file.size(f)
try(documento_pdf_preparar(f), silent = TRUE)
despues <- rawToChar(readBin(f, "raw", file.size(f))); Encoding(despues) <- "UTF-8"
ok("H1: every U+2212 becomes U+2013; the em dash, accents and everything else stay; same size",
   identical(despues, gsub(MENOS, GUION, enc2utf8(txt), fixed = TRUE)) && !grepl(MENOS, despues, fixed = TRUE) &&
     grepl(RAYA, despues, fixed = TRUE) && grepl("Ñandú, año", despues, fixed = TRUE) && file.size(f) == antes)
g <- tempfile(fileext = ".html"); writeBin(charToRaw("<p>-5 sin signo tipográfico</p>"), g)
t0 <- file.info(g)$mtime; Sys.sleep(1.1); try(documento_pdf_preparar(g), silent = TRUE)
ok("H2: a file without U+2212 is left alone (not rewritten)", identical(file.info(g)$mtime, t0))
ok("H3: the screens keep U+2212 (monto_moneda() is untouched)",
   grepl(MENOS, monto_moneda(-1250, "MXN"), fixed = TRUE))

# ── Every printer call is prepared ───────────────────────────────────────────
# In each file, every pagedown::chrome_print( has a documento_pdf_preparar(
# between it and the previous chrome_print( (or the file's start).
sitios <- c("R/reporte_module.R" = 1L, "R/cashflow_export_module.R" = 1L,
            "R/audit_log_viewer_module.R" = 1L, "R/pagos_audit_viewer_module.R" = 2L)
codigo <- function(p) { x <- readLines(p, warn = FALSE, encoding = "UTF-8"); paste(x[!grepl("^\\s*#", x)], collapse = "\n") }
for (a in names(sitios)) {
  src <- codigo(a)   # comments name chrome_print() too
  llamadas <- gregexpr("pagedown::chrome_print(", src, fixed = TRUE)[[1]]
  llamadas <- llamadas[llamadas > 0]
  inicios <- c(1L, utils::head(llamadas, -1L))
  preparadas <- vapply(seq_along(llamadas), function(k)
    grepl("documento_pdf_preparar(", substr(src, inicios[k], llamadas[k]), fixed = TRUE), logical(1))
  ok(sprintf("S: %s -- %d chrome_print call(s), each prepared right before", a, sitios[[a]]),
     length(llamadas) == sitios[[a]] && all(preparadas))
}
ok("S: no other file prints a PDF", {
  otros <- Filter(function(p) grepl("pagedown::chrome_print(", codigo(p), fixed = TRUE),
                  setdiff(list.files("R", "[.]R$", full.names = TRUE, recursive = TRUE), names(sitios)))
  !length(otros) })

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
