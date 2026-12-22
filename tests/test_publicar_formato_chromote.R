# =============================================================================
# tests/test_publicar_formato_chromote.R
# Panorama › Publicar › Nueva publicación, its layout (Luis, 2026-12-22: «arregla
# un poco el formato de la publicación»), at 1772, 1293 and 390 px, in every
# theme, with a long title and message:
#   - the five kinds sit in one row of 5 or in a balanced 3 + 2 (the two of the
#     second row together as wide as the three of the first); one per row on
#     the phone;
#   - no kind's pill leaves its card;
#   - on a computer the preview column is inside the window, and the Publicar
#     button is whole on screen at the top of the page and after scrolling to
#     its end (the column stays in view);
#   - on the phone, one column (the preview after the form) and nothing wider
#     than the screen.
# The real Panorama with no S3: tests/helpers/panorama_req_fixture_app.R.
#
# Run from project root:  Rscript tests/test_publicar_formato_chromote.R
# =============================================================================
cat("=== test_publicar_formato_chromote ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/live_app_harness.R")
raiz <- normalizePath(".", winslash = "/"); PORT <- 38996L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/panorama_req_fixture_app.R")$value', raiz), PORT, timeout_s = 180),
                error = function(e) { message(conditionMessage(e)); NULL })
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat(sprintf("\n%d passed, %d failed\n", .pass, .fail)); quit(status = 1L) }
b <- new_chromote_session()
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
esperar <- function(js, s = 30) { for (k in seq_len(s * 2)) { if (isTRUE(ev(js))) return(TRUE); Sys.sleep(0.5) }; FALSE }

LARGO_T <- "Cierre anual de proveedores: confirmen sus saldos antes del viernes 26, sin falta"
LARGO_M <- strrep("Necesitamos que cada responsable revise los saldos pendientes y los confirme en la Agenda. ", 5)

# Everything the checks need, measured in the page at once.
MEDIR <- "(function(){
  var r = function(e){ var q = e.getBoundingClientRect(); return {l:q.left, r:q.right, t:q.top, b:q.bottom, w:q.width}; };
  var tipos = Array.from(document.querySelectorAll('.pan-tipo')).map(function(c){
    return {c: r(c), g: r(c.querySelector('.pan-tag'))}; });
  var pub = document.querySelector('button[id$=publicar].pan-boton--grande');
  return {tipos: tipos, vista: r(document.querySelector('.pan-publicar .pan-col-b')),
          forma: r(document.querySelector('.pan-publicar .pan-col-a')), pub: r(pub),
          W: innerWidth, H: innerHeight, docW: document.documentElement.scrollWidth};
})()"
filas_de <- function(m) {
  tops <- vapply(m$tipos, function(x) round(x$c$t), numeric(1))
  as.integer(table(factor(tops, levels = sort(unique(tops)))))
}

for (tam in list(c(1772L, 900L), c(1293L, 632L), c(390L, 844L))) {
  ancho <- tam[1]; movil <- ancho == 390L
  b$Emulation$setDeviceMetricsOverride(width = ancho, height = tam[2], deviceScaleFactor = 1, mobile = movil)
  b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = FALSE)
  if (!esperar("!!document.querySelector('button[onclick*=abrir_publicar]')", 60)) { ok(sprintf("%d: Panorama loads", ancho), FALSE); next }
  ev("document.querySelector('button[onclick*=abrir_publicar]').click()")
  esperar("document.querySelectorAll('.pan-tipo').length === 5 && !!document.querySelector('.pan-vista')")
  ev(sprintf("(function(){var t=document.querySelector('input[id$=titulo]');t.value=%s;$(t).trigger('change');
              var m=document.querySelector('textarea[id$=mensaje]');m.value=%s;$(m).trigger('change');})()",
             jsonlite::toJSON(LARGO_T, auto_unbox = TRUE), jsonlite::toJSON(LARGO_M, auto_unbox = TRUE)))
  ev("document.querySelector('.pan-tipo--reconocimiento').click()"); Sys.sleep(1.5)

  for (tema in c("marca", "clasico", "navidad")) {
    ev(sprintf("document.documentElement.setAttribute('data-hd-tema','%s'); window.scrollTo(0,0)", tema)); Sys.sleep(0.5)
    m <- ev(MEDIR); et <- sprintf("%d %s", ancho, tema)
    ok(sprintf("%s: no pill leaves its card", et),
       all(vapply(m$tipos, function(x) x$g$l >= x$c$l - 0.5 && x$g$r <= x$c$r + 0.5, logical(1))))
    f <- filas_de(m)
    if (movil) {
      ok(sprintf("%s: one kind per row", et), identical(f, rep(1L, 5)))
      ok(sprintf("%s: one column, the preview after the form", et), m$vista$t >= m$forma$b - 1)
      ok(sprintf("%s: nothing wider than the screen", et), m$docW <= m$W)
    } else {
      ok(sprintf("%s: the kinds are 5 in a row or a balanced 3 + 2 (%s)", et, paste(f, collapse = "+")),
         identical(f, 5L) || (identical(f, c(3L, 2L)) && abs(m$tipos[[5]]$c$r - m$tipos[[3]]$c$r) < 2 &&
                                abs(m$tipos[[4]]$c$w - m$tipos[[5]]$c$w) < 2))
      ok(sprintf("%s: the preview column is inside the window", et), m$vista$l >= 0 && m$vista$r <= m$W && m$docW <= m$W)
      ok(sprintf("%s: Publicar whole on screen at the top", et), m$pub$t >= 0 && m$pub$b <= m$H)
      ev("window.scrollTo(0, document.documentElement.scrollHeight)"); Sys.sleep(0.4)
      m2 <- ev(MEDIR)
      ok(sprintf("%s: ... and after scrolling to the end of the form", et), m2$pub$t >= 0 && m2$pub$b <= m2$H)
    }
  }
}

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
