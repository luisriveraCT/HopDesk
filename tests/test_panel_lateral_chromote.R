# =============================================================================
# tests/test_panel_lateral_chromote.R
# The side panel shared by the Asesor and Notas (R/panel_lateral.R,
# www/panel_lateral.js; Luis, 2026-12-25 PM), in the real app against dev,
# at Luis's laptop window (1293x632) and at a phone's (390x844):
#   laptop  nothing until the ☰ entry is clicked (no floating button, no
#           bubble); Notas opens on the left and the Asesor on the right, both
#           at 340 px, both open at once; dragging the inner edge widens it,
#           never past half the window; Ocultar leaves two bubbles at the
#           bottom-right (icon reopens, «x» closes), left of an open right
#           panel and always above Shiny's notices; Cerrar leaves nothing;
#           the Calendar header's «Notas del mes» opens and closes Notas
#   phone   Notas and the Asesor are entries of the ⋯ sheet, which closes when
#           one is touched; a panel takes the whole width and only one is
#           open: opening the other hides the first; while one is open the
#           bubbles wait
# The app gets a fake key (sk-ant-PRUEBA-NO-REAL) so the Asesor's entry shows;
# no question is sent. Credentials: HOPDESK_TEST_CLIENTE_USER/_PASS (never
# printed). Chrome takes its turn.
#
# Run from project root:  Rscript tests/test_panel_lateral_chromote.R
# =============================================================================
cat("=== test_panel_lateral_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, cond) {
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else              { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
renv <- Sys.getenv("TPL_RENVIRON", ".Renviron.local"); if (file.exists(renv)) readRenviron(renv)
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()
USR <- Sys.getenv("TPL_USER_VAR", "HOPDESK_TEST_CLIENTE_USER")
PWD <- sub("_USER$", "_PASS", USR)
if (!nzchar(Sys.getenv(USR))) { cat("SKIP: no test credentials in .Renviron.local\n"); quit(status = 0L) }
source("tests/helpers/live_app_harness.R")
FOTOS <- Sys.getenv("TPL_FOTOS", "")
PORT <- httpuv::randomPort()
repo <- normalizePath(".", winslash = "/")
f <- file.path(repo, ".tpl_app.R")
writeLines(sprintf(paste0('Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-PRUEBA-NO-REAL", ARR_MODO = "normal", ARR_RAIZ = "%s"); ',
                          'setwd("%s"); source("tests/helpers/arranque_app.R")$value'), repo, repo), f)
proc <- callr::r_bg(function(app_file, port) shiny::runApp(app_file, port = port, host = "127.0.0.1", launch.browser = FALSE),
                    args = list(app_file = f, port = PORT), stdout = tempfile(), stderr = tempfile(),
                    env = c(callr::rcmd_safe_env(), Sys.getenv()))
b <- NULL
# Rscript never runs a top-level on.exit(): the cleanup is called by hand.
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); try(proc$kill(), silent = TRUE); unlink(f) }
ev <- function(js) { r <- b$Runtime$evaluate(js, returnByValue = TRUE); r$result$value }
js_str <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)
espera <- function(js, s = 30) isTRUE(tryCatch({ poll_until(function() isTRUE(tryCatch(ev(js), error = function(e) FALSE)),
  timeout_s = s, interval_s = 0.4); TRUE }, error = function(e) FALSE))
centro <- function(sel) jsonlite::fromJSON(ev(sprintf("(function(){ var e = document.querySelector(%s); if (!e) return 'null';
  var r = e.getBoundingClientRect(); if (r.width < 1 || r.height < 1) return 'null';
  return JSON.stringify([r.left + r.width / 2, r.top + r.height / 2]); })()", js_str(sel))))
raton <- function(tipo, x, y) b$Input$dispatchMouseEvent(type = tipo, x = x, y = y, button = "left", clickCount = 1)
clic <- function(sel) {   # a real mouse click at the element's centre
  p <- centro(sel); if (is.null(p)) return(FALSE)
  raton("mousePressed", p[1], p[2]); raton("mouseReleased", p[1], p[2]); TRUE
}
# A ☰ entry: open the ☰ first with its own button (#hd-menu-btn), as a person would.
menu <- function(sel) {
  if (!isTRUE(ev("!!document.querySelector('nav.navbar.hd-menu-abierto')"))) {
    clic("#hd-menu-btn"); espera(sprintf("(function(){ var e = document.querySelector(%s);
      return !!e && e.getBoundingClientRect().width > 0; })()", js_str(sel)), s = 5)
  }
  clic(sel)
}
estado <- function(id) ev(sprintf("(function(){ var p = document.getElementById(%s); return p ? p.getAttribute('data-estado') : null; })()", js_str(id)))
caja <- function(sel) jsonlite::fromJSON(ev(sprintf("(function(){ var e = document.querySelector(%s); if (!e) return 'null';
  var r = e.getBoundingClientRect(), cs = getComputedStyle(e);
  return JSON.stringify({l: r.left, r: r.right, t: r.top, b: r.bottom, w: r.width, h: r.height, vis: cs.display !== 'none' && r.width > 0}); })()", js_str(sel))))
foto <- function(nombre) if (nzchar(FOTOS)) { dir.create(FOTOS, showWarnings = FALSE, recursive = TRUE)
  writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data), file.path(FOTOS, paste0(nombre, ".png"))) }
mostrar <- function(v) ev(sprintf("(function(){ var a = document.querySelector(\"nav.navbar a[data-value='%s']\"); if (!a) return false;
  if (window.jQuery) jQuery(a).tab('show'); a.click(); return true; })()", v))
n_burbujas <- function() ev("document.querySelectorAll('#hd-burbujas .hd-burbuja-par').length")
NOTAS <- "#abrir_notas_menu"; ASESOR <- "#ase-boton a.nav-link"
# On a phone those entries live in the ⋯ sheet (www/hd_barra_movil.js).
HOJA_ABIERTA <- "document.documentElement.classList.contains('hd-hoja-abierta')"
hoja <- function(sel) {
  if (!isTRUE(ev(HOJA_ABIERTA))) { clic("#hd-band-mas"); espera(HOJA_ABIERTA, s = 10) }
  espera(sprintf("(function(){ var e = document.querySelector(%s); return !!e && e.getBoundingClientRect().height > 0 && !!e.closest('.hd-hoja'); })()", js_str(sel)), s = 10)
  clic(sel)
}
CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
  var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
  var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
entrar <- function(ancho, alto, movil) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = ancho, height = alto, deviceScaleFactor = 1, mobile = movil))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     js_str(Sys.getenv(USR)), js_str(Sys.getenv(PWD))))
  Sys.sleep(0.5); ev("document.getElementById('auth-go_auth').click(); true")
  poll_until(function() isTRUE(tryCatch(ev("(function(){ var u = document.getElementById('navbar_user_badge');
    return !!u && u.textContent.trim().length > 0; })()"), error = function(e) FALSE)), timeout_s = 300, interval_s = 2)
  # the loading cover stays on top (and takes every click) until the data are read
  espera(CARGA_JS, s = 300); Sys.sleep(1)
  espera("!!document.querySelector('#ase-boton a.nav-link')", s = 60)
}

tryCatch({
  poll_until(function() !inherits(tryCatch(curl::curl_fetch_memory(sprintf("http://127.0.0.1:%d/", PORT),
    handle = curl::new_handle(TIMEOUT = 2)), error = function(e) e), "error"), timeout_s = 300, interval_s = 1)
  b <- new_chromote_session()

  # ── Laptop, 1293x632 ─────────────────────────────────────────────────────
  cat("== Laptop 1293x632 ==\n")
  hay_asesor <- entrar(1293L, 632L, FALSE)
  ok("L1 al entrar: los dos paneles cerrados, ninguna burbuja, ningún botón flotante",
     identical(estado("notas"), "cerrado") && identical(estado("ase-caja"), "cerrado") &&
       identical(n_burbujas(), 0L) && isTRUE(ev("!document.getElementById('notes_bar') && !document.getElementById('toggle_notes')")))
  ok("L2 el ☰ tiene la entrada del Asesor (llave falsa, sin preguntas)", isTRUE(hay_asesor))
  menu(NOTAS)
  ok("L3a el ☰ se cerró al abrir Notas", espera("!document.querySelector('nav.navbar.hd-menu-abierto')", s = 5))
  ok("L3 la entrada «Notas del mes» abre Notas a la izquierda, a 340 px, con las notas del servidor",
     espera("document.getElementById('notas').getAttribute('data-estado') === 'abierto'") &&
       espera("!!document.querySelector('#notas .notes-panel-header')") &&
       isTRUE(abs(caja("#notas")$l) < 1) && isTRUE(abs(caja("#notas")$w - 340) <= 1))
  menu(ASESOR)
  ok("L4 la del Asesor lo abre a la derecha, a 340 px, y Notas sigue abierto",
     espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'abierto'") &&
       isTRUE(abs(caja("#ase-caja")$r - 1293) < 1) && isTRUE(abs(caja("#ase-caja")$w - 340) <= 1) &&
       identical(estado("notas"), "abierto"))
  ok("L5 el foco queda en la pregunta (llega cuando Shiny dibuja el panel)",
     espera("!!document.activeElement && /pregunta$/.test(document.activeElement.id || '')", s = 15))
  foto("panel_laptop_dos_abiertos")
  # dragging the Asesor's inner edge to the left
  bd <- caja("#ase-caja .hd-panel-borde")
  if (!is.null(bd)) {
    x0 <- bd$l + bd$w / 2; y0 <- bd$t + 200
    raton("mousePressed", x0, y0); b$Input$dispatchMouseEvent(type = "mouseMoved", x = x0 - 100, y = y0, button = "left")
    raton("mouseReleased", x0 - 100, y0)
    ok("L6 arrastrar el borde interior lo ensancha (340 → 440)", isTRUE(abs(caja("#ase-caja")$w - 440) <= 2))
    x1 <- caja("#ase-caja .hd-panel-borde")$l + 2
    raton("mousePressed", x1, y0); b$Input$dispatchMouseEvent(type = "mouseMoved", x = 10, y = y0, button = "left")
    raton("mouseReleased", 10, y0)
    ok("L7 nunca pasa de la mitad de la ventana (646)", isTRUE(abs(caja("#ase-caja")$w - 646) <= 2))
    ev("localStorage.removeItem('hdPanelAncho:ase-caja'); document.getElementById('ase-caja').style.width = '340px'; true")
  } else ok("L6 el panel derecho tiene su borde para arrastrar", FALSE)
  clic("#ase-caja .hd-panel-ocultar")
  ok("L8 Ocultar el Asesor deja dos burbujas (icono y «x»)",
     espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'oculto'") &&
       identical(ev("document.querySelectorAll('#hd-burbuja-ase-caja button').length"), 2L))
  bu <- caja("#hd-burbuja-ase-caja")
  # Panorama's Cinta lifts them above it (L18); otherwise 16 px from the bottom
  cinta <- isTRUE(ev("!!document.querySelector('.tab-pane.active .hd-panorama .pan-cinta')"))
  abajo <- ev("parseFloat(getComputedStyle(document.getElementById('hd-burbujas')).bottom)")
  ok("L9 abajo a la derecha, a 16 px de las orillas (o encima de la Cinta), sin tocar el panel de Notas",
     isTRUE(abs(bu$r - (1293 - 16)) <= 2) && isTRUE(abs(bu$b - (632 - abajo)) <= 2) && (cinta || isTRUE(abs(abajo - 16) <= 1)) &&
       isTRUE(bu$l > caja("#notas")$r))
  foto("panel_laptop_burbujas")
  # Shiny's notices stack bottom-right: the bubbles stand above them.
  ev("Shiny.notifications.show({ id: 'tpl_aviso', html: 'Aviso de prueba', duration: null }); true")
  ok("L10 con un aviso de Shiny abierto, las burbujas suben por encima de él",
     espera("(function(){ var n = document.querySelector('#shiny-notification-panel'), p = document.getElementById('hd-burbuja-ase-caja');
       if (!n || !p) return false; return p.getBoundingClientRect().bottom <= n.getBoundingClientRect().top + 1; })()", s = 10))
  foto("panel_laptop_burbujas_aviso")
  ev("Shiny.notifications.remove('tpl_aviso'); true")
  ok("L11 sin el aviso vuelven abajo", espera("Math.abs(document.getElementById('hd-burbuja-ase-caja').getBoundingClientRect().bottom - (window.innerHeight - 16)) <= 2", s = 10))
  clic("#hd-burbuja-ase-caja .hd-burbuja:not(.hd-burbuja-x)")
  ok("L12 la burbuja del icono lo reabre y se van sus burbujas",
     espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'abierto'") && identical(n_burbujas(), 0L))
  clic("#notas .hd-panel-ocultar")
  nb <- caja("#hd-burbuja-notas")
  ok("L13 Notas oculto con el Asesor abierto: su burbuja va a la izquierda del Asesor",
     espera("!!document.getElementById('hd-burbuja-notas')") && !is.null(nb) && isTRUE(nb$r <= caja("#ase-caja")$l - 15))
  clic("#hd-burbuja-notas .hd-burbuja-x")
  ok("L14 la «x» cierra Notas y no deja nada",
     espera("document.getElementById('notas').getAttribute('data-estado') === 'cerrado'") && identical(n_burbujas(), 0L))
  clic("#ase-caja .hd-panel-cerrar")
  ok("L15 Cerrar desde la cabecera: cerrado y sin burbujas",
     espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'cerrado'") && identical(n_burbujas(), 0L))
  mostrar("CAL")
  HEADER <- ".tab-pane.active .cal-title-bar .cal-notes-btn"
  if (espera(sprintf("!!document.querySelector('%s')", HEADER), s = 20)) {
    clic(HEADER)
    ok("L16 Calendario: «Notas del mes» de la cabecera abre Notas…", espera("document.getElementById('notas').getAttribute('data-estado') === 'abierto'"))
    clic(HEADER)
    ok("L17 …y otro clic lo cierra", espera("document.getElementById('notas').getAttribute('data-estado') === 'cerrado'") && identical(n_burbujas(), 0L))
  } else cat(" (this user has no Calendar: L16/L17 not checked)\n")
  mostrar("PAN"); Sys.sleep(3)
  if (isTRUE(ev("!!document.querySelector('.tab-pane.active .hd-panorama .pan-cinta')"))) {
    menu(ASESOR); espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'abierto'"); clic("#ase-caja .hd-panel-ocultar")
    ok("L18 Panorama con su Cinta: las burbujas quedan encima de la Cinta",
       espera("(function(){ var c = document.querySelector('.tab-pane.active .pan-cinta'), p = document.getElementById('hd-burbuja-ase-caja');
         return !!c && !!p && p.getBoundingClientRect().bottom <= c.getBoundingClientRect().top + 1; })()", s = 10))
    clic("#hd-burbuja-ase-caja .hd-burbuja-x")
  } else cat(" (Panorama shows no Cinta on dev now: L18 not checked)\n")

  # ── Phone, 390x844 ───────────────────────────────────────────────────────
  cat("\n== Teléfono 390x844 ==\n")
  entrar(390L, 844L, TRUE)
  hoja(NOTAS)
  ok("T1 Notas abre a todo el ancho",
     espera("document.getElementById('notas').getAttribute('data-estado') === 'abierto'") && isTRUE(abs(caja("#notas")$w - 390) <= 1))
  ok("T2 la hoja ⋯ se cerró al abrirlo y la entrada volvió a su lugar",
     espera(paste0("!", HOJA_ABIERTA), s = 5) && isTRUE(ev("!document.getElementById('abrir_notas_menu').closest('.hd-hoja')")))
  hoja(ASESOR)
  ok("T3 abrir el Asesor oculta Notas: uno a la vez, a todo el ancho",
     espera("document.getElementById('ase-caja').getAttribute('data-estado') === 'abierto'") &&
       identical(estado("notas"), "oculto") && isTRUE(abs(caja("#ase-caja")$w - 390) <= 1))
  ok("T4 mientras hay uno abierto las burbujas esperan (no tapan su pie)",
     identical(n_burbujas(), 1L) && isTRUE(ev("getComputedStyle(document.getElementById('hd-burbujas')).display === 'none'")))
  foto("panel_telefono_asesor")
  clic("#ase-caja .hd-panel-ocultar")
  d <- caja("#hd-burbujas")
  ok("T5 Ocultar: aparecen las dos parejas, dentro de la pantalla",
     espera("document.querySelectorAll('#hd-burbujas .hd-burbuja-par').length === 2") &&
       isTRUE(caja("#hd-burbujas")$vis) && isTRUE(caja("#hd-burbujas")$r <= 390) && isTRUE(caja("#hd-burbujas")$b <= 844))
  foto("panel_telefono_burbujas")
  clic("#hd-burbuja-notas .hd-burbuja:not(.hd-burbuja-x)")
  ok("T6 la burbuja de Notas lo reabre a todo el ancho",
     espera("document.getElementById('notas').getAttribute('data-estado') === 'abierto'") && isTRUE(abs(caja("#notas")$w - 390) <= 1))
}, error = function(e) ok(paste("no error running the checks:", conditionMessage(e)), FALSE))
limpiar()

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
