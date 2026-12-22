# =============================================================================
# tests/test_movil_f2_calendario_chromote.R  (MÓVIL F2 punto 4) -- NEEDS THE CHROME TURN
# The real calendar_html() (R/global.R) with app_styles() (R/ui_components.R),
# the themes and www/cal_movil.*, in a page of its own (no app). Shiny is a
# stub that records what each click sends.
#   - Phone (390x844): the month fits the screen, each day a square with its
#     number and a dot when it has invoices; today is chosen and listed under
#     the month; touching another day lists its invoices and total and sends
#     nothing; «Ver el día» sends cal_click for that date (the day's window).
#   - Laptop (1293x632): with cal_movil.* the tiles sit exactly where they do
#     without them, and a click sends cal_click at once, as before.
# Captures (local): hopdesk_coord/tablas/tareas/MOVIL_capturas/f2_calendario/.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_calendario_chromote.R
# =============================================================================
cat("=== test_movil_f2_calendario_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(lubridate); library(stringr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("tests/helpers/live_app_harness.R")   # new_chromote_session()
CAPT <- Sys.getenv("MOVIL_CAPTURAS", "C:/Users/luisr/hopdesk_coord/tablas/tareas/MOVIL_capturas/f2_calendario")
for (f in c("R/i18n.R", "R/monedas.R", "R/zona.R")) suppressMessages(source(f))
es_funcion <- function(e) is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
for (e in parse("R/global.R", keep.source = FALSE, encoding = "UTF-8")) if (es_funcion(e)) eval(e, globalenv())
for (e in parse("R/ui_components.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) try(eval(e, globalenv()), silent = TRUE)

# November 2026, "today" the 10th (the user's day, R/zona.R): invoices on the
# 10th, the 20th (two, one tagged urgent) and nothing on the 3rd.
HOY <- as.POSIXct("2026-11-10 18:00:00", tz = "UTC")
hoy_real <- hoy_usuario; hoy_usuario <- function(session = NULL, ahora = HOY) hoy_real(session, ahora)
dd <- data.frame(Fecha = as.Date(c("2026-11-10", "2026-11-20", "2026-11-20")), Moneda = "MXN",
                 Parte = c("ACEROS DEL NORTE", "TORNILLOS SA", "PINTURAS MX"), Importe = c(22000, 500, 1250.5),
                 stringsAsFactors = FALSE)
cal <- suppressMessages(as.character(calendar_html(dd, as.Date("2026-11-01"), "MXN", title_prefix = "Pagos", ledger = "AP",
                                                   input_id = "cal-cal_click", tags_day = list("2026-11-20" = "urgent"))))
dir_p <- tempfile("cal_movil"); dir.create(dir_p)
for (f in c("hd_temas.css", "hd_clasico_legado.css", "hd_movil.css", "cal_movil.css", "cal_movil.js")) file.copy(file.path("www", f), dir_p)
es <- jsonlite::fromJSON("www/i18n/es.json")
pagina <- function(con_movil) paste0(
  '<!DOCTYPE html><html lang="es"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
  '<link rel="stylesheet" href="hd_temas.css"><link rel="stylesheet" href="hd_clasico_legado.css">',
  as.character(app_styles()), '<link rel="stylesheet" href="hd_movil.css">',   # as app.R: every phone lays out with hd_movil.css
  if (con_movil) '<link rel="stylesheet" href="cal_movil.css">' else '',
  '<script>window.__enviado = []; window.Shiny = { setInputValue: function (id, v) { window.__enviado.push({ id: id, date: (v && v.date) || (typeof v === \'string\' ? v : null) }); } };',
  'var __d = ', jsonlite::toJSON(es[grepl("^comun\\.calendario\\.", names(es))], auto_unbox = TRUE),
  '; window.hdT = function (k) { return __d[k] || k; };</script>',
  if (con_movil) '<script src="cal_movil.js"></script>' else '',
  '</head><body><div class="cal-outer" style="padding:12px 16px 80px;">', cal, '</div></body></html>')
writeLines(pagina(TRUE), file.path(dir_p, "rama.html"), useBytes = TRUE)
writeLines(pagina(FALSE), file.path(dir_p, "base.html"), useBytes = TRUE)
url <- function(n) paste0("file:///", normalizePath(file.path(dir_p, n), winslash = "/"))

b <- NULL
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 30000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
pantalla <- function(w, h, movil = FALSE)
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
abrir <- function(u) { invisible(b$Page$navigate(u, wait_ = TRUE, timeout_ = 60)); pausa(0.8) }
tile <- function(d) sprintf("Array.from(document.querySelectorAll('.cal-tile')).filter(function (t) { return (t.getAttribute('onclick') || '').indexOf(\"date: '%s'\") >= 0; })[0]", d)
FOTO_JS <- "Array.from(document.querySelectorAll('.cal-outer *')).map(function (e) { var r = e.getBoundingClientRect();
  return [e.tagName, Math.round(r.x), Math.round(r.y), Math.round(r.width), Math.round(r.height)].join('|'); })"
panel <- function() ev("(function(){ var p = document.querySelector('.cal-movil-dia'); if (!p || p.hidden) return null;
  return { titulo: (p.querySelector('.cal-movil-dia-titulo') || {}).textContent, filas: p.querySelectorAll('.cal-row').length,
           total: !!p.querySelector('.cal-total'), boton: !!p.querySelector('.cal-movil-dia-ver'),
           vacio: (p.querySelector('.cal-movil-dia-vacio') || {}).textContent || null }; })()")

tryCatch({
  b <- new_chromote_session()
  dir.create(CAPT, recursive = TRUE, showWarnings = FALSE)
  # ── Laptop: nothing moves, the click opens the day at once ───────────────
  pantalla(1293L, 632L)
  abrir(url("base.html")); fb <- unlist(ev(FOTO_JS))
  abrir(url("rama.html")); fr <- unlist(ev(FOTO_JS))
  ok(sprintf("[laptop] the calendar's %d elements sit exactly where they do without cal_movil.*", length(fb)),
     length(fb) > 100L && identical(fb, fr))
  ev(paste0(tile("2026-11-20"), ".click(); true"))
  env <- ev("window.__enviado")
  ok("[laptop] a click sends cal_click for the day at once, and no list is drawn",
     length(env) == 1L && identical(env[[1]]$date, "2026-11-20") && identical(env[[1]]$id, "cal-cal_click") &&
       isTRUE(ev("!document.querySelector('.cal-movil-dia') || document.querySelector('.cal-movil-dia').hidden || getComputedStyle(document.querySelector('.cal-movil-dia')).display === 'none'")))
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  abrir(url("rama.html"))
  m <- ev("(function(){ var t = Array.from(document.querySelectorAll('.cal-tile:not(.cal-tile--empty)'));
    var r = t.map(function (x) { return x.getBoundingClientRect(); });
    return { docW: document.documentElement.scrollWidth, n: t.length,
             cuadrados: r.every(function (q) { return Math.abs(q.width - q.height) <= 2; }),
             alto: Math.round(Math.max.apply(null, r.map(function (q) { return q.height; }))),
             filasVisibles: Array.from(document.querySelectorAll('.cal-grid .cal-rows')).filter(function (x) { return x.offsetParent !== null; }).length,
             grid: Math.round(document.querySelector('.cal-grid').getBoundingClientRect().bottom) }; })()")
  ok(sprintf("[phone] the month fits the screen (%s of 390 px), %s days as squares (%s px high)", m$docW, m$n, m$alto),
     isTRUE(m$docW <= 390) && isTRUE(m$cuadrados) && isTRUE(m$alto <= 60) && m$n == 30L)
  ok(sprintf("[phone] the tiles show no invoice rows (%s visible)", m$filasVisibles), identical(as.integer(m$filasVisibles), 0L))
  punto <- function(d) ev(sprintf("(function(){ var s = getComputedStyle(%s, '::after'); return s.content !== 'none' && s.content !== '' ? s.backgroundColor : null; })()", tile(d)))
  ok(sprintf("[phone] a dot on the days with invoices (10: %s, 20: %s), none on the 3rd (%s)",
             punto("2026-11-10") %||% "-", punto("2026-11-20") %||% "-", punto("2026-11-03") %||% "-"),
     !is.null(punto("2026-11-10")) && !is.null(punto("2026-11-20")) && is.null(punto("2026-11-03")))
  ok("[phone] the urgent day's dot takes another colour (peligro)", !identical(punto("2026-11-10"), punto("2026-11-20")))
  p0 <- panel()
  ok(sprintf("[phone] today is chosen and listed under the month: «%s», %s row", p0$titulo %||% "-", p0$filas %||% 0),
     !is.null(p0) && identical(as.integer(p0$filas), 1L) && isTRUE(p0$total) && grepl("10", p0$titulo) &&
       isTRUE(ev(paste0(tile("2026-11-10"), ".classList.contains('cal-movil-sel')"))))
  ev("window.__enviado = []; true")
  ev(paste0(tile("2026-11-20"), ".click(); true"))
  p1 <- panel()
  ok(sprintf("[phone] touching the 20th lists its %s invoices and total, and sends nothing (%d sent)", p1$filas %||% 0, length(ev("window.__enviado"))),
     identical(as.integer(p1$filas), 2L) && isTRUE(p1$total) && isTRUE(p1$boton) && length(ev("window.__enviado")) == 0L)
  arriba <- ev("Math.round(document.querySelector('.cal-movil-dia').getBoundingClientRect().top)")
  ok(sprintf("[phone] the list sits under the month (top %s, month ends %s)", arriba, m$grid), isTRUE(arriba >= m$grid - 1))
  invisible(b$screenshot(file.path(CAPT, "1_calendario_movil.png"), selector = ".cal-outer"))
  ev("document.querySelector('.cal-movil-dia-ver').click(); true")
  env <- ev("window.__enviado")
  ok("[phone] «Ver el día» sends cal_click for the 20th (the day's window, as on a laptop)",
     length(env) == 1L && identical(env[[1]]$date, "2026-11-20") && identical(env[[1]]$id, "cal-cal_click"))
  ev(paste0(tile("2026-11-03"), ".click(); true"))
  p2 <- panel()
  ok(sprintf("[phone] a day without invoices says so: «%s»", p2$vacio %||% "-"),
     identical(p2$vacio, es[["comun.calendario.movil_sin"]]) && !isTRUE(p2$boton))
  # Redrawn (a new month or currency): the chosen date stays chosen.
  ev(paste0(tile("2026-11-20"), ".click(); true"))
  ev("(function(){ var o = document.querySelector('.cal-outer'); o.innerHTML = o.innerHTML.replace(/<div class=\"cal-movil-dia\"[\\s\\S]*$/, '').replace(/ cal-movil-sel/g, '').replace(/ data-cal-movil=\"1\"/g, ''); return true; })()")
  pausa(0.5)
  ok("[phone] drawn again, the 20th is still the chosen day", identical(as.integer(panel()$filas), 2L))
  # Sliding the month: left = December, right = October (month_sel, as the picker).
  desliza <- function(x0, x1) {
    y <- ev("Math.round(document.querySelector('.cal-grid').getBoundingClientRect().top + 60)")
    invisible(b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = x0, y = y))))
    invisible(b$Input$dispatchTouchEvent(type = "touchMove", touchPoints = list(list(x = (x0 + x1) / 2, y = y))))
    invisible(b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()))
    pausa(0.3)
  }
  ev("window.__enviado = []; true")
  desliza(300, 80); desliza(80, 300)
  env <- ev("window.__enviado.filter(function (e) { return e.id === 'month_sel'; })")
  ev("window.__enviado = []; true")
  invisible(b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = list(list(x = 200, y = 300))))
  invisible(b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list()))
  pausa(0.3)
  ok(sprintf("[phone] sliding left asks for December, right for October (%s)", paste(vapply(env, function(e) e$date %||% "?", ""), collapse = ", ")),
     length(env) == 2L && identical(env[[1]]$date, "2026-12-01") && identical(env[[2]]$date, "2026-10-01"))
  pantalla(1000L, 700L)
  pausa(0.5)
  ok("[phone -> 1000 px] wider than a phone the list goes and the tiles are as before",
     isTRUE(ev("getComputedStyle(document.querySelector('.cal-movil-dia')).display === 'none'")) &&
       isTRUE(ev("document.querySelectorAll('.cal-movil-sel').length === 0")) &&
       isTRUE(ev("Array.from(document.querySelectorAll('.cal-grid .cal-rows')).some(function (x) { return x.offsetParent !== null; })")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = try(if (!is.null(b)) b$close(), silent = TRUE))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
