# =============================================================================
# tests/test_t49_notas_cinta.R
# T49: the app's floating "Notas del mes" fell on La Cinta's name in
# Panorama; it sat above it only while the active tab showed a Cinta. Since
# the side panel (R/panel_lateral.R) the button is gone, and the bubbles of a
# hidden panel keep the rule, by the Cinta's own height (--pan-cinta-alto,
# www/panorama.css). Static: the browser check is in reportes/T49_LISTO.md
# and tests/test_panel_lateral_chromote.R (L18).
#
# Run from project root:  Rscript tests/test_t49_notas_cinta.R
# =============================================================================
cat("=== test_t49_notas_cinta ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

css <- paste(readLines(Sys.getenv("T49_CSS", "www/panorama.css"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
css <- gsub("(?s)/\\*.*?\\*/", "", css, perl = TRUE)      # comments out, also multi-line
# Every "selector { body }" pair, flattened (one level of @media is enough here).
reglas <- regmatches(css, gregexpr("[^{}]+\\{[^{}]*\\}", css))[[1]]
sel  <- trimws(sub("\\{.*$", "", reglas))
body <- sub("^[^{]*\\{", "", sub("\\}$", "", reglas))
ok("the Cinta's height is one variable, 44px", grepl(":root\\s*\\{\\s*--pan-cinta-alto:\\s*44px;", css))
ok(".pan-cinta takes its height from that variable",
   any(sel == ".hd-panorama .pan-cinta" & grepl("height:\\s*var\\(--pan-cinta-alto\\)", body)))
ok("the rules for the old floating button are gone (.notes-toggle-bar, its face over the Clima card)",
   !grepl("notes-toggle-bar", css, fixed = TRUE) && !grepl("notes-bar-btn", css, fixed = TRUE))
ok("nothing in panorama.css reaches outside .hd-panorama",
   all(grepl("^(\\.hd-panorama|:root|from|to|@media)", sel)))
# Since the side panel (R/panel_lateral.R) the floating button is gone: what
# sits at the bottom now are the bubbles of a hidden panel (#hd-burbujas,
# bottom-right, above Shiny's notices: --hd-avisos-alto). The bubbles keep
# T49's rule: 16 px from the
# bottom, above the Cinta by the same variable, 90 px with reduced motion
# (always plus the notices' height).
pl <- paste(readLines("R/panel_lateral.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("the bubbles sit bottom-right, above the notices (panel_lateral.R: fixed, right 16px, bottom 16px + notices)",
   grepl("#hd-burbujas{position:fixed;right:16px;bottom:calc(16px + var(--hd-avisos-alto));", pl, fixed = TRUE))
ok("…above the Cinta of the active tab, by the same variable",
   grepl("body:has(.tab-pane.active .hd-panorama .pan-cinta) #hd-burbujas{bottom:calc(var(--pan-cinta-alto) + 28px + var(--hd-avisos-alto))}", pl, fixed = TRUE))
ok("…and with reduced motion, 90px",
   grepl("@media (prefers-reduced-motion: reduce){body:has(.tab-pane.active .hd-panorama .pan-cinta) #hd-burbujas{bottom:calc(90px + var(--hd-avisos-alto))}}", pl, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
