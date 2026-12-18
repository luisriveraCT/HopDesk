# =============================================================================
# tests/test_un_scroll.R
# One scrollbar on a tab, the tab's (Luis, 2026-12-18: Panorama had a second
# one on the page, «llena de nada»). Bootstrap's .visually-hidden spans are
# position: absolute !important; inside a tab's scroller with no positioned
# box they took the page as containing block and stretched it (1899 px at
# 1293). The rule makes them fixed while not focused, and nothing positions the
# scrollers (that would move popovers placed in page coordinates).
# Measured in Chrome (hopdesk_coord/tablas/scripts/dis_scroll2_sonda.R):
# page scrollHeight 1899 -> 632 at 1293 and 1867 -> 632 at 1772; the phone
# (390) the same before and after (3695).
# Run from project root:  Rscript tests/test_un_scroll.R
# =============================================================================
cat("=== test_un_scroll ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
src <- paste(readLines("R/ui_components.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
regla <- regmatches(src, regexpr("\\.tab-pane > \\.overflow-auto \\.visually-hidden[^{]*\\{[^}]*\\}", src))
ok("1 la regla existe: .visually-hidden dentro del scroll de la pestaña", length(regla) == 1L)
ok("2 los vuelve fixed con !important (Bootstrap los pone absolute !important)",
   length(regla) == 1L && grepl("position:\\s*fixed\\s*!important", regla))
ok("3 solo cuando no tienen el foco (un salto de enlace sigue visible)",
   length(regla) == 1L && grepl(":not(:focus):not(:focus-within)", regla, fixed = TRUE))
ok("4 nadie posiciona el contenedor de la pestaña (movería los popovers)",
   !grepl("\\.tab-pane > \\.overflow-auto\\s*\\{[^}]*position:\\s*relative", src))
cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
