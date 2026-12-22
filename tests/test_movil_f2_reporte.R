# =============================================================================
# tests/test_movil_f2_reporte.R  (MÓVIL F2 punto 5) -- no Chrome
# The Reporte reads in ONE column on a phone in portrait (R/reporte_module.R,
# the report's own CSS): one @media screen and (max-width: 600px) block at
# the end, so print and the PDF (pagedown, print media, 8.5in) and any window
# wider than a phone keep the letter page exactly as before. Theme roles only.
# The Chrome check (390 px against 1293/1772 px and master) is
# tests/test_movil_f2_reporte_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_reporte.R
# =============================================================================
cat("=== test_movil_f2_reporte ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/reporte_fixture.R")

ng <- reporte_ng()
bals <- data.frame(cuenta_id = ng$cuentas$id, empresa = ng$cuentas$Empresa, alias = ng$cuentas$alias,
                   banco = c("BanBajío", "BanBajío", "BBVA", "BBVA"), moneda = ng$cuentas$Moneda,
                   saldo_inicial = ng$cuentas$saldo_inicial, saldo = ng$cuentas$saldo_inicial + c(1000, 2000, 3000, 4000),
                   stringsAsFactors = FALSE)
html <- .build_report_html(bals, ng$movs, lubridate::floor_date(REPORTE_HOY, "month"), REPORTE_HOY,
                           as.POSIXct("2026-11-17 09:00:00"), monedas = c("MXN", "USD"), tema = "clasico",
                           orden_colores = c("MXN", "USD"))
css <- regmatches(html, regexpr("(?s)<style>.*?</style>", html, perl = TRUE))
ok("the report has its <style>", length(css) == 1L)
sin_coment <- gsub("(?s)/\\*.*?\\*/", "", css, perl = TRUE)
pos <- regexpr("@media screen and (max-width: 600px){", sin_coment, fixed = TRUE)
ok("one phone block: @media screen and (max-width: 600px)", pos > 0 &&
     lengths(regmatches(sin_coment, gregexpr("max-width: 600px", sin_coment, fixed = TRUE))) == 1L)
# The block, by braces.
bloque <- local({
  s <- substr(sin_coment, pos, nchar(sin_coment)); prof <- 0L
  for (i in seq_len(nchar(s))) { ch <- substr(s, i, i)
    if (ch == "{") prof <- prof + 1L
    if (ch == "}") { prof <- prof - 1L; if (prof == 0L) return(substr(s, 1L, i)) } }
  "" })
ok("it is the LAST rule of the sheet (nothing after it can undo it)",
   nzchar(bloque) && grepl("^\\s*</style>$", substr(sin_coment, pos + nchar(bloque), nchar(sin_coment))))
ok("every row of boxes stacks: totals, cards (3 and 4 columns), group split, Pulse",
   all(vapply(c(".totals-row", ".group-split", ".pulse-kpi-row", ".pulse-bottom", ".mov-block-inner"),
              function(k) grepl(k, bloque, fixed = TRUE), logical(1))) &&
     grepl(".cards-3col,.cards-4col{grid-template-columns:1fr;}", bloque, fixed = TRUE))
# width:auto, not calc(100% / zoom): Chrome's CSS zoom does not rescale a
# percentage, so calc() left the page at 279 of 390 px (seen in Chrome).
ok("the page fills the phone at a readable zoom (zoomed, width auto)",
   grepl("zoom:var(--rpt-movil-zoom);width:auto;", bloque, fixed = TRUE) && !grepl("calc(100%", bloque, fixed = TRUE))
ok("print and the PDF are untouched: @page and the print rules as they were",
   grepl("@page{size:8.5in 11in;margin:0;}", css, fixed = TRUE) &&
     grepl(".page{width:8.5in;min-height:11in;", css, fixed = TRUE) && !grepl("@media print", bloque, fixed = TRUE))
ok("no colour written by hand in the block (the theme painted its roles)",
   !grepl("{{", bloque, fixed = TRUE) && !grepl("rgba?\\(|hsla?\\(", bloque))
src <- paste(readLines("R/reporte_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
src_bloque <- regmatches(src, regexpr("(?s)@media screen and \\(max-width: 600px\\)\\{.*?\n    \\}\n", src, perl = TRUE))
ok("in the source, the block uses only theme roles ({{...}}, no hex)",
   length(src_bloque) == 1L && !grepl("#[0-9a-fA-F]{3,8}\\b", src_bloque))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
