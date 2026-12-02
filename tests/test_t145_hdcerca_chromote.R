# =============================================================================
# tests/test_t145_hdcerca_chromote.R
# T145 (hotfix): in prod Luis's console showed, in a loop, "Uncaught
# TypeError: e.target.closest is not a function", and the ☰ stopped
# answering. Page-wide handlers of R/ui_components.R called
# e.target.closest() on whatever the event targeted; when that is not an
# Element (the document, a text node) it throws. They now ask hdCerca(e, sel).
#
# In a real headless Chrome, on tests/helpers/t145_fixture_app.R (the app's
# page-wide scripts on a small navbar page, no S3): events whose target is
# the document or a text node, for each listener (mouseenter in capture,
# click); then 0 uncaught errors, and the ☰ and the Grupo dropdown still work.
#
# Run from project root:  Rscript tests/test_t145_hdcerca_chromote.R
# T145_RAIZ=<older checkout> runs the same test against that checkout's
# R/ui_components.R (the counter-test: it must fail there).
# =============================================================================
cat("=== test_t145_hdcerca_chromote ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 38145L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(T145_RAIZ = "%s"); setwd("%s"); source("tests/helpers/t145_fixture_app.R")$value',
                                     Sys.getenv("T145_RAIZ", repo), repo), PORT, timeout_s = 90),
                error = function(e) { message(conditionMessage(e)); NULL })
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(f, timeout_s = 20) {
  fin <- Sys.time() + timeout_s
  while (Sys.time() < fin) { if (isTRUE(tryCatch(f(), error = function(e) FALSE))) return(TRUE); Sys.sleep(0.2) }
  FALSE
}
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved") "none" else "left",
                             buttons = botones, clickCount = 1L)
clic <- function(js_el) {
  p <- centro(js_el)
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p)
  Sys.sleep(0.4)
}

invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d/", PORT)))
ok("the page and its ☰ are drawn", espera(function() isTRUE(ev("!!document.getElementById('hd-menu-btn')")), 60))
# Uncaught errors in listeners reach window 'error'; keep their messages.
invisible(ev("window.__errs = []; window.addEventListener('error', function(e) { window.__errs.push(String(e.message)); }); 0"))
errores <- function() unlist(ev("window.__errs.slice()"))
limpiar <- function() invisible(ev("window.__errs.length = 0; 0"))

# Each case: an event whose target is not an Element, as the browser can
# send it (the document on mouseenter / click, a text node bubbling a click).
casos <- list(
  "mouseenter on the document (capture listener: the snapshot tooltip)" =
    "document.dispatchEvent(new MouseEvent('mouseenter'))",
  "click on the document (calendar pickers, Grupo dropdown, ☰ outside click)" =
    "document.dispatchEvent(new MouseEvent('click', {bubbles: true}))",
  "click from a text node (bubbles to the document)" =
    "document.getElementById('texto-suelto').firstChild.dispatchEvent(new MouseEvent('click', {bubbles: true}))",
  "click from a text node inside the ☰ panel (the panel's own listener)" =
    "(function(){ var a = document.querySelector('nav.navbar .navbar-collapse .nav-link'); var t = document.createTextNode(''); a.appendChild(t); t.dispatchEvent(new MouseEvent('click', {bubbles: true})); })()",
  "keydown and focusin on the document" =
    "document.dispatchEvent(new KeyboardEvent('keydown', {key: 'a', bubbles: true})); document.dispatchEvent(new FocusEvent('focusin', {bubbles: true}))"
)
for (nombre in names(casos)) {
  limpiar()
  invisible(ev(paste0(casos[[nombre]], "; 0")))
  Sys.sleep(0.2)
  e <- errores()
  ok(sprintf("%s: 0 uncaught errors%s", nombre, if (length(e)) paste0(" (", e[1], ")") else ""), !length(e))
}

# The real mouse, coming into the page from its edge many times (what a
# person does going from the console to the page): 0 errors.
limpiar()
for (k in 1:5) { raton("mouseMoved", c(0, 0)); raton("mouseMoved", c(600, 300)); raton("mouseMoved", centro("document.getElementById('tip-wrap')")) }
Sys.sleep(0.3)
ok(sprintf("real mouse moves over the page and the tooltip: 0 uncaught errors (%s)", paste(errores(), collapse = " | ")),
   !length(errores()))

# After all that, the menu still works.
limpiar()
ok("the ☰ opens", { clic("document.getElementById('hd-menu-btn')")
                    espera(function() isTRUE(ev("document.querySelector('nav.navbar').classList.contains('hd-menu-abierto')")), 5) })
ok("a click outside the bar closes it", { clic("document.getElementById('texto-suelto')")
                                         espera(function() isTRUE(ev("!document.querySelector('nav.navbar').classList.contains('hd-menu-abierto')")), 5) })
ok("the snapshot tooltip still finds its pill (mouseenter, an Element target)", {
  invisible(ev("document.getElementById('tip-wrap').querySelector('.emp-tooltip').style.top = ''; 0"))
  invisible(ev("document.getElementById('tip-wrap').dispatchEvent(new MouseEvent('mouseenter')); 0"))
  nzchar(ev("document.getElementById('tip-wrap').querySelector('.emp-tooltip').style.top"))
})
ok("the Grupo dropdown opens from its toggle", {
  clic("document.getElementById('hd-menu-btn')")
  espera(function() isTRUE(ev("document.querySelector('nav.navbar').classList.contains('hd-menu-abierto')")), 5)
  clic("document.querySelector('.navbar li.dropdown > [data-bs-toggle=\"dropdown\"]')")
  espera(function() isTRUE(ev("document.querySelector('.navbar li.dropdown').classList.contains('show')")), 5)
})
ok(sprintf("no uncaught error along the way (%s)", paste(errores(), collapse = " | ")), !length(errores()))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
