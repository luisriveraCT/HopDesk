# =============================================================================
# tests/test_t145_hdcerca.R
# T145 guard, without a browser: no inline script of R/ or app.R calls
# e.target.closest() bare -- a page-wide handler gets targets that are not
# Elements (the document, a text node) and threw "e.target.closest is not a
# function" in a loop in prod. They ask hdCerca(e, sel); a handler that keeps
# its own guard writes "e.target.closest && e.target.closest(...)". hdCerca
# is defined before every script that uses it. The browser test is
# tests/test_t145_hdcerca_chromote.R.
#
# Run from project root:  Rscript tests/test_t145_hdcerca.R
# =============================================================================
cat("=== test_t145_hdcerca ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

archivos <- c("app.R", list.files("R", "\\.R$", full.names = TRUE, recursive = TRUE))
sueltas <- character(0)
for (f in archivos) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep("e\\.target\\.closest\\(", x)
  i <- i[!grepl("e\\.target\\.closest &&", x[i]) & !grepl("^\\s*#", x[i])]
  if (length(i)) sueltas <- c(sueltas, sprintf("%s:%d", f, i))
}
ok(sprintf("no bare e.target.closest( in R/ or app.R (%s)", paste(sueltas, collapse = ", ")), !length(sueltas))

.i18n_dir <- file.path(getwd(), "www", "i18n")
source("R/i18n.R")
for (e in parse("R/ui_components.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("app_scripts", "barra_menu_ui", "hd_cerca_ui"))
    eval(e, globalenv())
js <- paste(as.character(app_scripts()), collapse = "\n")
def <- regexpr("window.hdCerca = function", js, fixed = TRUE)
usos <- gregexpr("hdCerca(e,", js, fixed = TRUE)[[1]]
ok("app_scripts() defines hdCerca before its first use", def > 0 && all(usos > def))
ok("five handlers use it (tooltip, calendar pickers, Grupo dropdown, the ☰ panel and its outside click)",
   length(usos) == 6L)   # the pickers' handler asks twice
ok("hdCerca: an Element as is, a text node by its parent, anything else null",
   grepl("if (t && t.nodeType === 3) t = t.parentElement;", js, fixed = TRUE) &&
     grepl("(t && t.nodeType === 1 && typeof t.closest === 'function') ? t.closest(sel) : null", js, fixed = TRUE))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
