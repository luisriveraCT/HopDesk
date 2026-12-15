# =============================================================================
# tests/test_perf20_pasivos_perezosa_chromote.R
# PERF20 A in a real headless Chrome: with Pasivos in a tab nobody has
# opened, the Pasivos table is never built and req_clip (two S3 reads) is
# never asked. Opening the tab builds it and asks req_clip once, with the
# orphan provisions, and the orphan row shows its clip as before. Hidden
# again, a change builds nothing; seen again, it is rebuilt without asking
# req_clip, unless req_version() moved.
# What testServer cannot show (tests/test_perf20_pasivos_perezosa.R): there
# every output is rendered; here a hidden one is suspended, as in the app.
# The fixture is tests/helpers/perf20_pestanas_fixture_app.R. Last, the same
# with the eager observe PERF20 A took out (PERF20_MUTANTE = observe): the
# first check must fail.
#
# Run from project root:  Rscript tests/test_perf20_pasivos_perezosa_chromote.R
# =============================================================================
cat("=== test_perf20_pasivos_perezosa_chromote ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 39214L
base <- sprintf("http://127.0.0.1:%d", PORT)
T <- "pt-tabla-hdt"
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

arrancar <- function(mutante = "") {
  codigo <- sprintf('setwd("%s"); Sys.setenv(PERF20_MUTANTE = "%s"); source("tests/helpers/perf20_pestanas_fixture_app.R")$value',
                    repo, mutante)
  tryCatch(start_bg_app(codigo, PORT, timeout_s = 90), error = function(e) { message(conditionMessage(e)); NULL })
}
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
cuenta <- function() {
  t <- ev("(function(){ var e = document.getElementById('perf20'); return e ? e.textContent : ''; })()")
  if (!nzchar(t %||% "")) list() else jsonlite::fromJSON(t)
}
espera <- function(f, s = 10) poll_until(function() isTRUE(tryCatch(f(), error = function(e) FALSE)), timeout_s = s)
pestana <- function(v) {
  ev(sprintf("document.querySelector('a[data-value=\"%s\"]').click(); true", v))
  espera(function() isTRUE(ev(sprintf("document.querySelector('a[data-value=\"%s\"]').classList.contains('active')", v))), 5)
}
mandar <- function(input) invisible(ev(sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'}); true", input)))
hay_tabla <- function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && HDT.estado('%s').visibles.length > 0", T, T)))
# The clips the table shows: row id -> its count.
clips_vistos <- function() ev(sprintf("(function(){ var o = {};
  HDT.estado('%s').visibles.forEach(function (id) {
    var tr = HDT.fila('%s', id), b = tr && tr.querySelector('button.hdt-adjuntos');
    if (b) o[id] = b.textContent; });
  return o; })()", T, T))
# Opens the page and waits for #perf20; then long enough for whatever an
# opening would do to have been done.
abrir <- function() {
  b$Page$navigate(base, wait_ = TRUE)
  listo <- espera(function() !is.null(cuenta()$builds), 60)
  Sys.sleep(3)
  listo
}

# ── The module as it is ─────────────────────────────────────────────────────
app <- arrancar()
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293, height = 632, deviceScaleFactor = 1, mobile = FALSE))

ok("the page opens on the other tab", abrir() && isTRUE(ev("document.querySelector('a[data-value=\"otra\"]').classList.contains('active')")))
c1 <- cuenta()
ok("1. Pasivos not seen: the long table never built, req_clip never asked, no table data",
   identical(c1$builds, 0L) && identical(c1$clips, 0L) && !hay_tabla())

ok("2. Pasivos opened: the table comes", pestana("pasivos") && espera(hay_tabla, 60))
Sys.sleep(1)
c2 <- cuenta()
ok("2. ...built, and req_clip asked once with the orphan provision ids",
   c2$builds >= 1L && identical(c2$clips, 1L) && identical(as.character(unlist(c2$ids)), as.character(unlist(c2$huerfanas))))
cv <- clips_vistos()
ok("2. ...the orphan row shows its clip with req_clip's total (3), no other row has one",
   identical(names(cv), "orphan_p0") && grepl(" 3$", cv[["orphan_p0"]]))

ok("3. back to the other tab", pestana("otra"))
Sys.sleep(1)
c3a <- cuenta()
mandar("perf20_cambiar")
Sys.sleep(2.5)
c3 <- cuenta()
ok("3. hidden again, the provisions change: nothing built, req_clip not asked",
   identical(c3$builds, c3a$builds) && identical(c3$builds, c2$builds) && identical(c3$clips, 1L))

ok("4. Pasivos seen again: rebuilt with the change", pestana("pasivos") && espera(function() cuenta()$builds > c3$builds, 20))
Sys.sleep(1)
ok("4. ...req_clip not asked again (the same orphans, the same version); the clip is still there",
   identical(cuenta()$clips, 1L) && grepl(" 3$", clips_vistos()[["orphan_p0"]] %||% ""))

mandar("perf20_version")
ok("5. req_version() moves while Pasivos is seen: req_clip asked again, once",
   espera(function() identical(cuenta()$clips, 2L), 10) && { Sys.sleep(1); identical(cuenta()$clips, 2L) })

ok("6. hidden, req_version() moves: req_clip not asked while nobody sees the table",
   pestana("otra") && { Sys.sleep(1); mandar("perf20_version"); Sys.sleep(2.5); identical(cuenta()$clips, 2L) })
ok("6. ...asked once when Pasivos is seen again",
   pestana("pasivos") && espera(function() identical(cuenta()$clips, 3L), 20) && { Sys.sleep(1); identical(cuenta()$clips, 3L) })

# ── Mutant: the eager observe back ──────────────────────────────────────────
try(b$close(), silent = TRUE); b <- NULL
stop_bg_app(app); app <- NULL
Sys.sleep(1)
app <- arrancar("observe")
ok("mutant fixture app started", !is.null(app))
if (!is.null(app)) {
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293, height = 632, deviceScaleFactor = 1, mobile = FALSE))
  abrir()
  cm <- cuenta()
  ok("mutant killed: the eager observe back builds the table and asks req_clip with Pasivos not seen",
     isTRUE(cm$builds >= 1L) && isTRUE(cm$clips >= 1L))
}

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
