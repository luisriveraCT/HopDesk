# =============================================================================
# tests/test_movil_f2_reporte_chromote.R  (MÓVIL F2 punto 5) -- NEEDS THE CHROME TURN
# The Reporte's own HTML (tests/helpers/reporte_fixture.R, no app), opened in
# Chrome as the tab's iframe shows it:
#   - on a phone (390x844) it reads in ONE column: nothing wider than the
#     screen, the total boxes, the cards and the group columns one under the
#     other, the text at a readable size;
#   - on a laptop (1293 and 1772 px) every element sits exactly where
#     master's report puts it (master's R/reporte_module.R, read with git show);
#   - printed (the PDF: pagedown prints with print media) the page is the
#     letter page even on a phone-wide window.
# Captures (local): hopdesk_coord/tablas/tareas/MOVIL_capturas/f2_reporte/.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_reporte_chromote.R
# =============================================================================
cat("=== test_movil_f2_reporte_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
source("tests/helpers/reporte_fixture.R")
source("tests/helpers/live_app_harness.R")   # new_chromote_session()
BASE <- Sys.getenv("MOVIL_BASE_REF", "origin/master")
CAPT <- Sys.getenv("MOVIL_CAPTURAS", "C:/Users/luisr/hopdesk_coord/tablas/tareas/MOVIL_capturas/f2_reporte")

ng <- reporte_ng()
bals <- data.frame(cuenta_id = ng$cuentas$id, empresa = ng$cuentas$Empresa, alias = ng$cuentas$alias,
                   banco = c("BanBajío", "BanBajío", "BBVA", "BBVA"), moneda = ng$cuentas$Moneda,
                   saldo_inicial = ng$cuentas$saldo_inicial, saldo = ng$cuentas$saldo_inicial + c(1000, 2000, 3000, 4000),
                   stringsAsFactors = FALSE)
construir <- function(f) f(bals, ng$movs, lubridate::floor_date(REPORTE_HOY, "month"), REPORTE_HOY,
                           as.POSIXct("2026-11-17 09:00:00"), monedas = c("MXN", "USD"), tema = "clasico",
                           orden_colores = c("MXN", "USD"))
html_rama <- construir(.build_report_html)
# Without the CSS, and with the SVG gradients' random ids (g1234) made equal.
sin_css <- function(h) gsub("(id=\"|url\\(#)g[0-9]+", "\\1g", sub("(?s)<style>.*?</style>", "", h, perl = TRUE))
# Master's module, in its own environment (its helpers shadow this branch's).
base_src <- tempfile(fileext = ".R")
writeLines(system2("git", c("show", sprintf("%s:R/reporte_module.R", BASE)), stdout = TRUE), base_src, useBytes = TRUE)
env_base <- new.env(parent = globalenv())
sys.source(base_src, envir = env_base, keep.source = FALSE)
html_base <- construir(env_base$.build_report_html)
ok(sprintf("master's report (%s) builds, and differs from the branch's only by its CSS", BASE),
   nzchar(html_base) && identical(sin_css(html_base), sin_css(html_rama)))
dir_html <- tempfile("rpt_movil"); dir.create(dir_html)
archivo <- function(nombre, html) { f <- file.path(dir_html, nombre); writeLines(html, f, useBytes = TRUE); paste0("file:///", normalizePath(f, winslash = "/")) }
url_rama <- archivo("rama.html", html_rama); url_base <- archivo("base.html", html_base)

b <- NULL
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 30000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
pantalla <- function(w, h, movil = FALSE) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
}
abrir <- function(url) { invisible(b$Page$navigate(url, wait_ = TRUE, timeout_ = 60)); pausa(1) }
FOTO_JS <- "(function(){ return Array.from(document.querySelectorAll('.page, .page *')).slice(0, 1500).map(function (e) {
  var r = e.getBoundingClientRect(); return [e.tagName, e.className && e.className.baseVal === undefined ? e.className : '',
    Math.round(r.x), Math.round(r.y), Math.round(r.width), Math.round(r.height)].join('|'); }); })()"
MOVIL_JS <- "(function(){
  var cols = function (sel) { return Array.from(document.querySelectorAll(sel)).map(function (e) { return Math.round(e.getBoundingClientRect().x); }); };
  var pg = document.querySelector('.page'), cel = document.querySelector('.acct-bal') || document.querySelector('.tot-amount');
  var zoom = parseFloat(getComputedStyle(pg).zoom) || 1;
  return { docW: document.documentElement.scrollWidth, W: window.innerWidth,
    paginaW: Math.round(pg.getBoundingClientRect().width),
    tot: cols('.tot-box'), tarjetas: cols('.acct-card'), grupo: cols('.group-split-col'), bloques: cols('.mov-block-inner > *'),
    letraMov: parseFloat(getComputedStyle(document.querySelector('.mov-table td') || pg).fontSize) * zoom,
    zoom: zoom }; })()"

tryCatch({
  b <- new_chromote_session()
  # ── Laptop: as master ────────────────────────────────────────────────────
  for (tam in list(c(1293L, 632L), c(1772L, 866L))) {
    pantalla(tam[1], tam[2])
    abrir(url_base); fb <- unlist(ev(FOTO_JS))
    abrir(url_rama); fr <- unlist(ev(FOTO_JS))
    dif <- which(fb != fr[seq_along(fb)])
    ok(sprintf("[laptop %dx%d] the report's %d elements sit exactly where master puts them (%d differ)", tam[1], tam[2], length(fb), length(dif)),
       length(fb) > 100 && identical(fb, fr))
    if (length(dif)) cat(paste0("      |   ", head(fb[dif], 3), "\n      |   -> ", head(fr[dif], 3), "\n"))
  }
  # ── Phone, portrait ──────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  abrir(url_base); mb <- ev(MOVIL_JS)
  abrir(url_rama); m <- ev(MOVIL_JS)
  # A top-level page on a mobile screen widens its own viewport to fit what runs
  # past it (master: innerWidth 562); the tab's iframe does not, so compare with 390.
  ok(sprintf("[phone] master ran past the screen (%s of 390 px); this does not (%s, viewport %s)", mb$docW, m$docW, m$W),
     isTRUE(mb$docW > 390) && isTRUE(m$docW <= 390) && isTRUE(m$W == 390))
  ok(sprintf("[phone] the page is the screen's width (%s of 390 px)", m$paginaW), abs(m$paginaW - 390) <= 2)
  una_col <- function(x) length(unlist(x)) == 0L || length(unique(unlist(x))) == 1L
  ok(sprintf("[phone] the total boxes one under the other (x: %s)", paste(unlist(m$tot), collapse = ", ")),
     length(unlist(m$tot)) >= 2L && una_col(m$tot))
  ok(sprintf("[phone] the account cards in one column (%s cards)", length(unlist(m$tarjetas))),
     length(unlist(m$tarjetas)) >= 2L && una_col(m$tarjetas))
  ok("[phone] the group columns and each account's card and movements stack",
     una_col(m$grupo) && una_col(m$bloques))
  ok(sprintf("[phone] the movements read at %.1f px (master: %.1f px)", m$letraMov, mb$letraMov),
     isTRUE(m$letraMov >= 12) && isTRUE(m$letraMov > mb$letraMov))
  dir.create(CAPT, recursive = TRUE, showWarnings = FALSE)
  invisible(b$screenshot(file.path(CAPT, "1_reporte_movil.png"), cliprect = c(0, 0, 390, 844)))
  invisible(b$screenshot(file.path(CAPT, "2_reporte_movil_completo.png"), selector = "body"))
  # ── Printed (the PDF) on a phone-wide window: still the letter page ──────
  invisible(b$Emulation$setEmulatedMedia(media = "print"))
  pausa(0.5)
  pw <- ev("Math.round(document.querySelector('.page').getBoundingClientRect().width)")
  ok(sprintf("[print] the page is the letter page even on a phone (%s px = 8.5in)", pw), abs(pw - 816) <= 2)
  invisible(b$Emulation$setEmulatedMedia(media = ""))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = try(if (!is.null(b)) b$close(), silent = TRUE))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
