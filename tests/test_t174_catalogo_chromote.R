# =============================================================================
# tests/test_t174_catalogo_chromote.R
# T174, in a real headless Chrome at Luis's window (1293x632), the Proveedores
# catalog inside Ajustes (tests/helpers/ajustes_fixture_app.R), where Luis
# sees it. Since T142 F1's Estado (65898e8f) it scrolled 10 px sideways
# (1031 of 1021 px, measured in T170). Activo hasta is now optional and
# hidden at first; Vigencia stays in sight with its red Expirado (a36fcb45,
# T09b). The limit, both ways:
#   1. As it opens: no sideways scroll, the row buttons whole; Vigencia
#      shown, Activo hasta not.
#   2. Activo hasta turned on in Columnas: the catalog scrolls sideways
#      again -- it is that column the window has no room for.
#   3. Turned off again: no sideways scroll.
# Chrome only with a turn (rule 28): write "chrome libre" in
# hopdesk_coord/tablas/bitacora.md when done.
# Run from project root:  Rscript tests/test_t174_catalogo_chromote.R
# =============================================================================
cat("=== test_t174_catalogo_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
# A free port and the cleanup in tryCatch(finally =), never a top-level
# on.exit() (T170: tests/test_t170_limpieza_chrome.R).
PORT <- httpuv::randomPort()
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/ajustes_fixture_app.R")$value', repo), PORT, timeout_s = 90),
                error = function(e) { message(conditionMessage(e)); NULL })
b <- NULL
ok("Ajustes fixture started", !is.null(app))
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

tryCatch({
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  ev <- function(js) {
    r <- b$Runtime$evaluate(js, returnByValue = TRUE)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
    r$result$value
  }
  espera <- function(cond, timeout_s = 20)
    poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
  C <- "prov_mod-catalogo-hdt"
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  espera(function() isTRUE(ev("!!window.Shiny && !!Shiny.setInputValue")), timeout_s = 90); Sys.sleep(1)
  invisible(ev("document.getElementById('abrir').click(); 0"))
  ok("the catalog opens in Ajustes with its rows",
     espera(function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && HDT.estado('%s').visibles.length > 0", C, C))), timeout_s = 30))
  Sys.sleep(1)
  # Sideways scroll, the row buttons whole, the column titles; read when two reads agree.
  medida <- function() ev(sprintf("(function(){ var R = document.getElementById('%s'), s = R.querySelector('.hdt-scroll'), sr = s.getBoundingClientRect();
    var botones = [].every.call(R.querySelectorAll('td.hdt-acc button'), function (b) { return b.getBoundingClientRect().right <= sr.right; });
    var tit = [].filter.call(R.querySelectorAll('thead th'), function (th) { return th.dataset.col != null; }).map(function (th) { return th.firstChild.textContent; });
    return { ancho: s.scrollWidth, cabe: s.clientWidth, botones: botones, titulos: tit }; })()", C))
  estable <- function() { m0 <- NULL
    for (k in 1:30) { Sys.sleep(0.3); m <- tryCatch(medida(), error = function(e) NULL)
      if (!is.null(m) && identical(m, m0)) return(m); m0 <- m }
    m0 }
  contar <- function(m, que) cat(sprintf("  %s: table %d px in %d px; titles: %s\n", que, m$ancho, m$cabe, paste(unlist(m$titulos), collapse = " | ")))
  # The engine closes its menus on a mousedown outside them (hdtable.js), not on a click.
  CERRAR_MENU <- "document.body.dispatchEvent(new MouseEvent('mousedown', { bubbles: true })); 0"
  columna <- function() {   # Activo hasta's box in Columnas, clicked; the menu closed again
    invisible(ev(CERRAR_MENU))
    invisible(ev(sprintf("document.querySelector('#%s .hdt-columnas').click(); 0", C)))
    espera(function() isTRUE(ev("!!document.querySelector('.hdt-menu input[data-campo=\"activo_hasta\"]')")), timeout_s = 5)
    invisible(ev("document.querySelector('.hdt-menu input[data-campo=\"activo_hasta\"]').click(); 0")); Sys.sleep(0.5)
    invisible(ev(CERRAR_MENU)); Sys.sleep(0.8)
  }

  m <- estable(); contar(m, "as it opens")
  ok("1. 1293x632: no sideways scroll", m$ancho <= m$cabe + 1)
  ok("1. 1293x632: the row buttons whole", isTRUE(m$botones))
  ok("1. Vigencia (with Expirado) shown, Activo hasta not", "Vigencia" %in% unlist(m$titulos) && !"Activo hasta" %in% unlist(m$titulos))
  columna()
  m <- estable(); contar(m, "with Activo hasta on")
  ok("2. Activo hasta turned on in Columnas: it shows", "Activo hasta" %in% unlist(m$titulos))
  ok("2. ...and the catalog scrolls sideways again: that column is what doesn't fit at 1293x632", m$ancho > m$cabe + 1)
  columna()
  m <- estable(); contar(m, "Activo hasta off again")
  ok("3. turned off again: no sideways scroll", !"Activo hasta" %in% unlist(m$titulos) && m$ancho <= m$cabe + 1)
}, finally = { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) })

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
