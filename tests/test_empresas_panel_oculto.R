# =============================================================================
# tests/test_empresas_panel_oculto.R
# Empresas takes the whole width while its edit panel is empty (tema/espacio,
# .emp-fila in R/ui_components.R): the panel's column gets display: none. A
# hidden Shiny output is suspended, so the panel would never draw and ✎ and
# the double click would open nothing (E3, Chrome, 112). The module keeps the
# output live with outputOptions(suspendWhenHidden = FALSE).
#   Rscript --vanilla tests/test_empresas_panel_oculto.R
# Counter-test: without the outputOptions line, 2 fails.
# Chrome: tests/test_empresas_hd_chromote.R (E6 opens the panel).
# =============================================================================
cat("=== test_empresas_panel_oculto ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
leer <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
css <- leer("R/ui_components.R")
mod <- leer("R/empresas_module.R")

oculta <- grepl(".emp-fila:has(> .col-sm-5 > .shiny-html-output:empty) > .col-sm-5 { display: none; }", css, fixed = TRUE)
ok("1 the panel's column hides while empty, and the row is .emp-fila with the panel's uiOutput in col 5",
   oculta && grepl('fluidRow(class = "emp-fila"', mod, fixed = TRUE) &&
     grepl('column(width = 5, uiOutput(ns("edit_panel_ui")))', mod, fixed = TRUE))
ok("2 so the panel's output is never suspended (outputOptions suspendWhenHidden = FALSE)",
   !oculta || grepl('outputOptions(output, "edit_panel_ui", suspendWhenHidden = FALSE)', mod, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
