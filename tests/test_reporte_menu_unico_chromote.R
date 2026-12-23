# =============================================================================
# tests/test_reporte_menu_unico_chromote.R  (D2, espacio y finura 4.4) -- NEEDS THE CHROME TURN
# One ☰ in the whole app, in the REAL app (tests/helpers/arranque_app.R: dev,
# every write a no-op), signed in as the test client:
#   laptop (1293x632, Luis's screen):
#     - on the Reporte the band shows, with the same ☰ as every tab, and no
#       round floating button is left;
#     - the actions' strip sits right under the band, the report under the
#       strip, down to the bottom edge (nothing runs under it);
#     - ☰ opens the menu over the report, and a tab chosen there leaves it;
#     - the strip works: zoom - / + (the label and the report's own zoom),
#       Configuración opens its panel under the band, Volver goes to Bancos;
#   phone (390x844):
#     - the band is the phone's, ☰ and ⋯; the strip fits the screen, 44 px
#       buttons; ⋯ opens its sheet over the report;
#   - the report's page is untouched (tests/test_reporte_menu_unico.R), so its
#     print and its PDF are as before.
# Credentials as tests/test_movil_pestanas_chromote.R (never printed; without
# them SKIP, exit status 2). Captures (local): MOVIL_capturas/reporte_menu/.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_reporte_menu_unico_chromote.R
# =============================================================================
cat("=== test_reporte_menu_unico_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
usuario <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(usuario))) {
  cat("SKIP: faltan las credenciales de prueba del cliente. Esta prueba NO paso: no se corrio.\n"); quit(status = 2L)
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
CAPT <- Sys.getenv("MOVIL_CAPTURAS", "C:/Users/luisr/hopdesk_coord/tablas/tareas/MOVIL_capturas/reporte_menu")
PUERTO <- 39023L
app <- NULL; b <- NULL

ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 60000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
pantalla <- function(w, h, movil = FALSE) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = movil, maxTouchPoints = if (movil) 5L else 1L))
}
CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
  var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
  var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
entrar <- function() {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PUERTO), wait_ = TRUE, timeout_ = 180))
  if (!poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 120)) return(FALSE)
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(usuario[["user"]], auto_unbox = TRUE), jsonlite::toJSON(usuario[["pass"]], auto_unbox = TRUE)))
  pausa(0.5)
  ev("document.getElementById('auth-go_auth').click(); true")
  r <- poll_until(function() isTRUE(tryCatch(ev(CARGA_JS), error = function(e) FALSE)), timeout_s = 300, interval_s = 1)
  pausa(4)
  r
}
ir <- function(v) {
  ev(sprintf("(function(){ var a = document.querySelector(\".navbar a[data-value='%s']\"); if (!a) return false;
    bootstrap.Tab.getOrCreateInstance(a).show(); return true; })()", v))
  pausa(2.5)
}
# Where everything is, on the Reporte.
LUGAR_JS <- "(function(){
  var vis = function (e) { if (!e) return false; var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && getComputedStyle(e).visibility !== 'hidden' && getComputedStyle(e).display !== 'none'; };
  var caja = function (e) { var r = e.getBoundingClientRect(); return { top: Math.round(r.top), bottom: Math.round(r.bottom), left: Math.round(r.left), right: Math.round(r.right), w: Math.round(r.width), h: Math.round(r.height) }; };
  var nav = document.querySelector('nav.navbar'), barra = document.getElementById('rpt-rpt_barra'), wrap = document.getElementById('rpt-rpt_main_wrap');
  var visor = wrap && wrap.querySelector('.rpt-visor'), ifr = wrap && wrap.querySelector('iframe');
  var botones = barra ? Array.from(barra.querySelectorAll('button')).filter(vis).map(caja) : [];
  var flot = Array.from(document.querySelectorAll('button, div')).filter(function (e) {
    var st = getComputedStyle(e); return st.position === 'fixed' && /rpt|fab/.test(e.id || '') && vis(e) && e.id !== 'rpt-rpt_main_wrap' && e.id !== 'rpt-rpt_settings_panel'; }).map(function (e) { return e.id; });
  return { nav: vis(nav), navCaja: nav ? caja(nav) : null, menuBtn: vis(document.getElementById('hd-menu-btn')),
           mas: vis(document.getElementById('hd-band-mas')), fab: !!document.getElementById('rpt-fab_root'), flotantes: flot,
           barra: vis(barra), barraCaja: barra ? caja(barra) : null, botones: botones,
           visor: visor ? caja(visor) : null, iframe: !!ifr, H: window.innerHeight, W: window.innerWidth,
           docW: document.documentElement.scrollWidth, zoom: (document.getElementById('rpt-zoom_label') || {}).textContent,
           wrapVisible: vis(wrap) }; })()"
zoom_doc <- function() ev("(function(){ var f = document.querySelector('#rpt-rpt_main_wrap iframe'); try { return f ? String(f.contentDocument.body.style.zoom) : null; } catch (e) { return 'x'; } })()")

tryCatch({
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                       repo, repo), PUERTO, timeout_s = 400, www = file.path(repo, "www")),
                  error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok("the real app starts (this branch)", !is.null(app))) stop("no app")
  b <- new_chromote_session()
  dir.create(CAPT, recursive = TRUE, showWarnings = FALSE)
  # ── Laptop ───────────────────────────────────────────────────────────────
  pantalla(1293L, 632L)
  if (!ok("[laptop] the client signs in and the load finishes", entrar())) stop("no sign-in")
  ir("RPT")
  poll_until(function() isTRUE(tryCatch(ev("!!document.querySelector('#rpt-rpt_main_wrap iframe')"), error = function(e) FALSE)), timeout_s = 90, interval_s = 1)
  pausa(1.5)
  L <- ev(LUGAR_JS)
  ok(sprintf("[laptop] on the Reporte the band shows, with ☰ (band %s px high)", L$navCaja$h %||% "-"),
     isTRUE(L$nav) && isTRUE(L$menuBtn) && isTRUE(L$wrapVisible))
  ok(sprintf("[laptop] no floating button left (fab: %s; fixed rpt/fab elements: %s)", L$fab, paste(unlist(L$flotantes), collapse = ",") %||% "none"),
     !isTRUE(L$fab) && length(L$flotantes) == 0L)
  ok(sprintf("[laptop] the strip sits right under the band (band ends %s, strip %s-%s), %d buttons",
             L$navCaja$bottom, L$barraCaja$top, L$barraCaja$bottom, length(L$botones)),
     isTRUE(L$barra) && abs(L$barraCaja$top - L$navCaja$bottom) <= 1 && length(L$botones) == 5L)
  ok(sprintf("[laptop] the report under the strip, down to the bottom edge (viewer %s-%s of %s), its iframe there",
             L$visor$top, L$visor$bottom, L$H),
     abs(L$visor$top - L$barraCaja$bottom) <= 1 && abs(L$visor$bottom - L$H) <= 1 && isTRUE(L$iframe))
  invisible(b$screenshot(file.path(CAPT, "1_laptop_reporte.png")))
  # ☰ over the report.
  ev("document.getElementById('hd-menu-btn').click(); true"); pausa(0.8)
  sobre <- ev("(function(){ var c = document.querySelector('nav.navbar .navbar-collapse'), r = c.getBoundingClientRect();
    var e = document.elementFromPoint(r.left + r.width / 2, r.top + Math.min(r.height / 2, 120));
    return { abierto: !!document.querySelector('nav.navbar.hd-menu-abierto'), encima: !!e && c.contains(e), alto: Math.round(r.height) }; })()")
  ok(sprintf("[laptop] ☰ opens the menu over the report (%s px tall, on top: %s)", sobre$alto, sobre$encima),
     isTRUE(sobre$abierto) && isTRUE(sobre$encima) && sobre$alto > 50)
  invisible(b$screenshot(file.path(CAPT, "2_laptop_menu_abierto.png")))
  ev("document.getElementById('hd-menu-btn').click(); true"); pausa(0.5)
  # Imprimir (the browser's own, print media): only the report, no band, no strip.
  invisible(b$Emulation$setEmulatedMedia(media = "print")); pausa(0.4)
  pr <- ev("(function(){ var d = function (s) { var e = document.querySelector(s); return e ? getComputedStyle(e).display : 'ausente'; };
    var w = document.getElementById('rpt-rpt_main_wrap').getBoundingClientRect();
    return { nav: d('nav.navbar'), barra: d('#rpt-rpt_barra'), top: Math.round(w.top) }; })()")
  pdf_pag <- b$Page$printToPDF(printBackground = TRUE)$data
  writeBin(jsonlite::base64_dec(pdf_pag), file.path(CAPT, "5_laptop_imprimir.pdf"))
  invisible(b$Emulation$setEmulatedMedia(media = "")); pausa(0.4)
  ok(sprintf("[laptop] Imprimir: the band (%s) and the strip (%s) stay off the page, the report from the top (%s)", pr$nav, pr$barra, pr$top),
     identical(pr$nav, "none") && identical(pr$barra, "none") && identical(as.integer(pr$top), 0L))
  vuelve <- ev(LUGAR_JS)
  ok("[laptop] back on screen, the band and the strip are there again", isTRUE(vuelve$nav) && isTRUE(vuelve$barra))
  # The PDF: the report's page printed on the server (its own document).
  pdf <- ev("(function(){ var a = document.getElementById('rpt-dl_pdf'); if (!a || !a.href) return null;
    return fetch(a.href).then(function (r) { return r.arrayBuffer(); }).then(function (buf) {
      var u = new Uint8Array(buf), s = ''; for (var i = 0; i < Math.min(u.length, 5); i++) s += String.fromCharCode(u[i]);
      var txt = new TextDecoder('latin1').decode(u);
      return { inicio: s, bytes: u.length, banda: txt.indexOf('hd-menu') >= 0 || txt.indexOf('navbar') >= 0 }; }); })()")
  ok(sprintf("[laptop] the PDF download is a PDF (%s, %s bytes) with no trace of the band", pdf$inicio %||% "-", pdf$bytes %||% 0),
     identical(pdf$inicio, "%PDF-") && pdf$bytes > 5000 && !isTRUE(pdf$banda))
  # The strip's actions.
  z0 <- zoom_doc()
  ev("document.getElementById('rpt-act_acercar').click(); true"); pausa(0.4)
  z1 <- list(lbl = ev("document.getElementById('rpt-zoom_label').textContent"), doc = zoom_doc())
  ev("document.getElementById('rpt-act_alejar').click(); true"); pausa(0.4)
  z2 <- list(lbl = ev("document.getElementById('rpt-zoom_label').textContent"), doc = zoom_doc())
  ok(sprintf("[laptop] zoom: + gives %s (report %s), - back to %s (report %s)", z1$lbl, z1$doc %||% "-", z2$lbl, z2$doc %||% "-"),
     identical(z1$lbl, "115%") && identical(z1$doc, "1.15") && identical(z2$lbl, "100%") && identical(z2$doc, "1"))
  ev("document.getElementById('rpt-act_config').click(); true"); pausa(0.6)
  cfg <- ev("(function(){ var p = document.getElementById('rpt-rpt_settings_panel'), r = p.getBoundingClientRect();
    return { top: Math.round(r.top), right: Math.round(r.right), W: window.innerWidth }; })()")
  ok(sprintf("[laptop] Configuración opens its panel under the band (top %s, right %s of %s)", cfg$top, cfg$right, cfg$W),
     abs(cfg$top - L$navCaja$bottom) <= 1 && abs(cfg$right - cfg$W) <= 1)
  ev("document.getElementById('rpt-rpt_settings_close').click(); true"); pausa(0.6)
  ev("document.getElementById('rpt-act_volver').click(); true"); pausa(2)
  v <- ev("(function(){ var a = document.querySelector('.nav-link.active, .dropdown-item.active'); var w = document.getElementById('rpt-rpt_main_wrap');
    return { tab: a ? a.getAttribute('data-value') : null, wrap: getComputedStyle(w).display, nav: getComputedStyle(document.querySelector('nav.navbar')).display }; })()")
  ok(sprintf("[laptop] Volver goes to Bancos (tab %s; the report %s; the band %s)", v$tab %||% "-", v$wrap, v$nav),
     identical(v$tab, "BNC") && identical(v$wrap, "none") && !identical(v$nav, "none"))
  # A tab chosen from ☰ on the Reporte leaves it.
  ir("RPT")
  ev("document.getElementById('hd-menu-btn').click(); true"); pausa(0.6)
  ev("(function(){ var a = document.querySelector(\".navbar .navbar-collapse a[data-value='CAL']\"); if (a) a.click(); return !!a; })()"); pausa(2.5)
  s <- ev("(function(){ var a = document.querySelector('.nav-link.active'); return { tab: a ? a.getAttribute('data-value') : null,
    wrap: getComputedStyle(document.getElementById('rpt-rpt_main_wrap')).display }; })()")
  ok(sprintf("[laptop] from the Reporte, ☰ → Calendario leaves it (tab %s, report %s)", s$tab %||% "-", s$wrap),
     identical(s$tab, "CAL") && identical(s$wrap, "none"))
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  invisible(b$Page$reload(wait_ = TRUE, timeout_ = 180))
  if (!ok("[phone] the client signs in on a phone and the load finishes", entrar())) stop("no phone sign-in")
  ir("RPT")
  poll_until(function() isTRUE(tryCatch(ev("!!document.querySelector('#rpt-rpt_main_wrap iframe')"), error = function(e) FALSE)), timeout_s = 90, interval_s = 1)
  pausa(1.5)
  P <- ev(LUGAR_JS)
  ok("[phone] the band is the phone's: ☰ and ⋯, no floating button",
     isTRUE(P$nav) && isTRUE(P$menuBtn) && isTRUE(P$mas) && !isTRUE(P$fab) && length(P$flotantes) == 0L)
  ok(sprintf("[phone] the strip fits the screen (page %s of %s px), right under the band, its buttons 44 px (%s)",
             P$docW, P$W, paste(vapply(P$botones, function(x) sprintf("%sx%s", x$w, x$h), ""), collapse = " ")),
     P$docW <= P$W && abs(P$barraCaja$top - P$navCaja$bottom) <= 1 && P$barraCaja$right <= P$W &&
       length(P$botones) == 5L && all(vapply(P$botones, function(x) x$w >= 44 && x$h >= 44, logical(1))))
  ok(sprintf("[phone] the report under the strip, to the bottom edge (viewer %s-%s of %s)", P$visor$top, P$visor$bottom, P$H),
     abs(P$visor$top - P$barraCaja$bottom) <= 1 && abs(P$visor$bottom - P$H) <= 1 && isTRUE(P$iframe))
  invisible(b$screenshot(file.path(CAPT, "3_movil_reporte.png")))
  ev("document.getElementById('hd-band-mas').click(); true"); pausa(0.8)
  h <- ev("(function(){ var h = document.getElementById('hd-hoja'), r = h.getBoundingClientRect(); var e = document.elementFromPoint(r.width / 2, r.height / 2);
    return { abierta: !h.hidden && r.height >= window.innerHeight - 1, encima: !!e && h.contains(e) }; })()")
  ok("[phone] ⋯ opens its sheet over the report", isTRUE(h$abierta) && isTRUE(h$encima))
  invisible(b$screenshot(file.path(CAPT, "4_movil_hoja.png")))
  ev("document.querySelector('.hd-hoja-cerrar').click(); true"); pausa(0.5)
  ok("[phone] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
