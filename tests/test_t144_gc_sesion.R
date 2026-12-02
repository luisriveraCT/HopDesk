# T144 (prod OOM, 2026-12-02): when a session ends, the app collects its
# garbage (gc()) a second later, through later::later, inside a tryCatch, so it
# never fails the session's end. Measured on dev: peak 887 -> 758 MB on the
# login + 4 reloads + 3 sessions + close-all scenario.
# Counter-test: on 4d50322d onSessionEnded has no gc().
# Run from the repo root: Rscript tests/test_t144_gc_sesion.R
cat("=== test_t144_gc_sesion ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
# Every session$onSessionEnded(function() { ... }) block of app.R, as text up to its closing "  })".
src <- gsub("", "", paste(readLines("app.R", encoding = "UTF-8"), collapse = "
"))
pos <- gregexpr("session$onSessionEnded(function() {", src, fixed = TRUE)[[1]]
texto <- if (pos[1] < 0) character() else vapply(pos, function(p) {
  resto <- substring(src, p); f <- regexpr("
  })", resto, fixed = TRUE); substring(resto, 1, f) }, character(1))
bloques <- texto
ok("1 hay un onSessionEnded en app.R", length(bloques) >= 1L)
con_gc <- grepl("gc()", texto, fixed = TRUE)
ok("2 un onSessionEnded recolecta la basura (gc())", any(con_gc))
ok("3 el gc() va con later::later (cuando la sesión ya se desarmó) y dentro de tryCatch",
   any(con_gc & grepl("later::later", texto, fixed = TRUE) & grepl("tryCatch(invisible(gc())", texto, fixed = TRUE)))
ok("4 el registro del logout y el vaciado del log siguen ahí, antes del gc()",
   any(con_gc & grepl(".log_logout_once()", texto, fixed = TRUE) & grepl(".audit_flush_ahora()", texto, fixed = TRUE) &
         regexpr(".audit_flush_ahora()", texto, fixed = TRUE) < regexpr("gc()", texto, fixed = TRUE)))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
