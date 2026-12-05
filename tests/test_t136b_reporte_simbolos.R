# =============================================================================
# tests/test_t136b_reporte_simbolos.R  (T136b)
# The Reporte's PDF prints with the embedded Lato only: every character of
# its HTML (entities decoded) is one Lato has -- Windows-1252 plus U+2212,
# checked printing one-character PDFs (T136b, 2026-12-05). The symbols it
# used (▲ ▼ ▶ ↗ ↘ ⚠) are not, and Chrome took them from the machine's fonts
# (Segoe UI here; boxes on shinyapps' Linux): they are inline SVG now.
# Run from the project root:  Rscript tests/test_t136b_reporte_simbolos.R
# =============================================================================
cat("=== test_t136b_reporte_simbolos ===\n\n")
source("tests/helpers/reporte_fixture.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
LATO <- c(0x09, 0x0A, 0x0D, 0x20:0x7E, 0xA0:0xFF,
          0x0152, 0x0153, 0x0160, 0x0161, 0x0178, 0x017D, 0x017E, 0x0192, 0x02C6, 0x02DC,
          0x2013, 0x2014, 0x2018, 0x2019, 0x201A, 0x201C, 0x201D, 0x201E, 0x2020, 0x2021,
          0x2022, 0x2026, 0x2030, 0x2039, 0x203A, 0x20AC, 0x2122, 0x2212)
NOMBRADAS <- c(amp = "&", lt = "<", gt = ">", quot = "\"", apos = "'", nbsp = " ", mdash = "—",
               ndash = "–", minus = "−", bull = "•", hellip = "…", middot = "·", times = "×")
decodificar <- function(x) {
  x <- gsub("base64,[A-Za-z0-9+/=]+", "", x)                                  # the embedded fonts
  x <- gsub("/\\*.*?\\*/|<!--.*?-->", "", x, perl = TRUE)                     # comments are never painted
  for (m in unique(regmatches(x, gregexpr("&#(x[0-9A-Fa-f]+|[0-9]+);", x))[[1]])) {
    n <- gsub("^&#|;$", "", m)
    x <- gsub(m, intToUtf8(if (startsWith(n, "x")) strtoi(substring(n, 2), 16L) else as.integer(n)), x, fixed = TRUE)
  }
  desconocidas <- setdiff(unique(gsub("^&|;$", "", regmatches(x, gregexpr("&[A-Za-z]+;", x))[[1]])), names(NOMBRADAS))
  if (length(desconocidas)) stop("unknown entities: ", paste(desconocidas, collapse = ", "))
  for (k in names(NOMBRADAS)) x <- gsub(paste0("&", k, ";"), NOMBRADAS[[k]], x, fixed = TRUE)
  x
}
fuera <- function(html) { u <- utf8ToInt(enc2utf8(decodificar(html))); sprintf("U+%04X", sort(unique(u[!u %in% LATO]))) }

ng <- reporte_ng()
a <- reporte_correr(ng$cuentas, ng$movs, ng$sap)
cop <- ng   # COP base with EUR: the "more currencies" note (the ⚠) shows
cop$cuentas$Moneda <- c("COP", "USD", "USD", "EUR")
cop$sap$AR$Moneda  <- c("COP", "USD", "COP", "COP", "USD", "EUR")
cop$sap$AP$Moneda  <- c("COP", "USD", "COP", "USD", "EUR")
b <- reporte_correr(cop$cuentas, cop$movs, cop$sap, base = "COP")

for (caso in list(list("NG", a$html), list("COP + EUR", b$html))) {
  f <- tryCatch(fuera(caso[[2]]), error = function(e) paste("error:", conditionMessage(e)))
  ok(sprintf("1 %s: every character of the PDF's HTML is one Lato has%s", caso[[1]],
             if (length(f)) paste0(" (outside: ", paste(f, collapse = ", "), ")") else ""), !length(f))
}
cuenta <- function(x, p) lengths(regmatches(x, gregexpr(p, x, fixed = TRUE)))
ok("2: the Pulse's KPI labels carry the up / down / right icons (one each per currency block)",
   cuenta(a$html, .rpt_icono("arriba")) >= 2L && cuenta(a$html, .rpt_icono("abajo")) >= 2L &&
     cuenta(a$html, .rpt_icono("derecha")) >= 2L)
ok("2: each note of the currencies not shown (page 1 and the Pulse) carries the warning icon",
   cuenta(b$html, "Monedas adicionales") >= 1L && cuenta(b$html, .rpt_icono("aviso")) == cuenta(b$html, "Monedas adicionales"))
ok("2: no [[ico:...]] marker is left unexpanded", !grepl("[[ico:", a$html, fixed = TRUE) && !grepl("[[ico:", b$html, fixed = TRUE))
ok("2: an icon is SVG painted with currentColor, with no colour of its own",
   all(vapply(names(.RPT_ICONOS), function(n) { s <- .rpt_icono(n)
     startsWith(s, "<svg") && grepl("currentColor", s, fixed = TRUE) && !grepl("#[0-9A-Fa-f]{3,8}\\b|rgb", s) }, logical(1))))
# The delta badge (↗ / ↘): its function, called alone.
src <- readLines("R/reporte_module.R", warn = FALSE, encoding = "UTF-8")
src <- paste(src[!grepl("^\\s*#", src)], collapse = "\n")   # the code, not its comments
ok("3: R/reporte_module.R writes none of the 6 symbols, as a character or as an entity",
   !grepl("&#9650;|&#9660;|&#9654;|&#x2197;|&#x2198;|&#9888;|▲|▼|▶|↗|↘|⚠", src))
ok("3: the delta badge uses the icons", grepl('arrow <- if (pct >= 0) "[[ico:sube]]" else "[[ico:baja]]"', src, fixed = TRUE))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
