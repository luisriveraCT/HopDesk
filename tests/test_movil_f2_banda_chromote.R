# =============================================================================
# tests/test_movil_f2_banda_chromote.R  (VERSIÓN MÓVIL F2, punto 2) -- NEEDS THE CHROME TURN
# The REAL app (tests/helpers/arranque_app.R: dev, every write a no-op). On a
# phone the blue band keeps ☰ (the menu, as menu_js_pintar() paints it) and ⋯,
# which opens a sheet with the control bar, Notas del mes, the account and
# Salir (www/hd_barra_movil.js). The Integrador's conditions:
#   - the nodes MOVE (each id once), a comment marks their place, and they go
#     back on ✕, a modal, another tab, the window wider than 768 px;
#   - inside the sheet and after it, the company pills, the IC filter and an
#     action button still send their input (no unbind/bind);
#   - ☰ shows only the tabs; under the band, one line with the filters on.
# And on a laptop (1293x632, 1772x866) the band, the control bar and the notes
# button are identical to the base's (MOVIL_BASE_RAIZ, default
# C:/Temp/base_movilf2 = master 4c04646f).
# Signs in as the dev test client and as staff (HOPDESK_TEST_CLIENTE_USER/PASS,
# HOPDESK_TEST_USER/PASS, from .Renviron.local or the environment; never
# printed). Without them: SKIP, exit status 2.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_banda_chromote.R
# =============================================================================
cat("=== test_movil_f2_banda_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
usuarios <- list(
  cliente = c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS")),
  staff   = c(user = Sys.getenv("HOPDESK_TEST_USER"),         pass = Sys.getenv("HOPDESK_TEST_PASS")))
if (!all(vapply(usuarios, function(u) all(nzchar(u)), logical(1)))) {
  cat("SKIP: faltan las credenciales de prueba (cliente y staff). Esta prueba NO paso: no se corrio.\n"); quit(status = 2L)
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
BASE_RAIZ <- Sys.getenv("MOVIL_BASE_RAIZ", "C:/Temp/base_movilf2")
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
arrancar <- function(raiz, puerto) {
  if (!is.null(app)) { try(b$close(), silent = TRUE); b <<- NULL; stop_bg_app(app); app <<- NULL }
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                        raiz, raiz), puerto, timeout_s = 400, www = file.path(raiz, "www")),
                   error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  TRUE
}
CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
  var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
  var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
entrar <- function(puerto, quien) {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE, timeout_ = 180))
  if (!poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 120)) return(FALSE)
  u <- usuarios[[quien]]
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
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

# What a laptop shows of the band, the control bar and the notes button:
# every VISIBLE element's box and the styles that size it.
FOTO_JS <- "(function(){
  var out = [];
  // #notes_bar left with the side panel (R/panel_lateral.R): the floating
  // «Notas del mes» is gone by design, so only the band and the bar compare.
  ['nav.navbar', '.control-bar'].forEach(function (s) {
    var r = document.querySelector(s); if (!r) { out.push(s + '|ausente'); return; }
    [r].concat(Array.from(r.querySelectorAll('*'))).forEach(function (e) {
      var b = e.getBoundingClientRect(); if (!b.width || !b.height) return;
      if (e.closest('#hd-menu-globo')) return;   // ☰'s count: it shows when the data arrives, not a layout
      var st = getComputedStyle(e);
      if (st.visibility === 'hidden') return;   // ☰'s closed panel: laid out, never seen (its account card fills in when its data comes)
      out.push([s, e.tagName, e.id.replace(/-[0-9]+$/, '-N'), Math.round(b.x), Math.round(b.y), Math.round(b.width), Math.round(b.height),
                st.fontSize, st.padding, st.display, st.visibility].join('|'));
    });
  });
  var nuevos = Array.from(document.querySelectorAll('.hd-band-mas, .hd-resumen-filtros, .hd-hoja'))
    .filter(function (e) { var b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0; }).length;
  return { filas: out, nuevosVisibles: nuevos }; })()"

# The phone. Counts the messages to the server whose text carries `que`.
ESPIA_JS <- "(function(){ if (window.__f2espia) return true; window.__f2espia = { msgs: [] };
  var s0 = Shiny.shinyapp.$sendMsg; Shiny.shinyapp.$sendMsg = function (m) { try { window.__f2espia.msgs.push(String(m)); } catch (e) {} return s0.apply(this, arguments); };
  return true; })()"
enviados <- function(que) as.integer(ev(sprintf("window.__f2espia.msgs.filter(function(m){ return m.indexOf(%s) >= 0; }).length",
                                              jsonlite::toJSON(que, auto_unbox = TRUE))))
BANDA_JS <- "(function(){
  var vis = function (e) { if (!e) return false; var b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0 && getComputedStyle(e).visibility !== 'hidden'; };
  var nav = document.querySelector('nav.navbar'), tog = document.getElementById('hd-menu-btn'), mas = document.getElementById('hd-band-mas');
  var r = function (e) { var b = e.getBoundingClientRect(); return [Math.round(b.width), Math.round(b.height)]; };
  var res = document.getElementById('hd-resumen-filtros');
  return { tog: vis(tog), mas: vis(mas), togT: tog ? r(tog) : null, masT: mas ? r(mas) : null,
           navAlto: Math.round(nav.getBoundingClientRect().height),
           barraVisible: vis(document.querySelector('.control-bar')),
           resumen: vis(res) ? res.textContent : null, docW: document.documentElement.scrollWidth, W: window.innerWidth }; })()"
HOJA_JS <- "(function(){
  var h = document.getElementById('hd-hoja'), cb = document.querySelector('.control-bar');
  var ids = ['ic_mode', 'emp-strip', 'btn_search', 'navbar_user_badge', 'btn_logout'];
  var vis = function (e) { if (!e) return false; var b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  var marcas = 0, w = document.createTreeWalker(document.body, NodeFilter.SHOW_COMMENT);
  while (w.nextNode()) if (w.currentNode.nodeValue === 'hd-hoja') marcas++;
  return { abierta: !!h && !h.hidden && vis(h), barraEnHoja: !!cb && h.contains(cb), barras: document.querySelectorAll('.control-bar').length,
           unicos: ids.every(function (i) { return document.querySelectorAll('#' + i).length === 1; }),
           enHoja: ids.filter(function (i) { var e = document.getElementById(i); return e && h.contains(e); }),
           visiblesEnHoja: ids.filter(function (i) { return vis(document.getElementById(i)); }),
           marcas: marcas, titulo: h ? h.querySelector('.hd-hoja-titulo').textContent : '',
           tapa: (function () { var b = h.getBoundingClientRect(); return b.top <= 0 && b.height >= window.innerHeight - 1; })() }; })()"
abrir_hoja <- function() { ev("document.getElementById('hd-band-mas').click(); true"); pausa(0.8); ev(HOJA_JS) }
cerrar_hoja <- function() { ev("document.querySelector('.hd-hoja-cerrar').click(); true"); pausa(0.8); ev(HOJA_JS) }
de_vuelta <- function(h) !isTRUE(h$abierta) && !isTRUE(h$barraEnHoja) && identical(as.integer(h$marcas), 0L) && length(h$enHoja) == 0L &&
  isTRUE(h$unicos) && identical(as.integer(h$barras), 1L)

tryCatch({
  ok("the base checkout exists, at 4c04646f", identical(substr(system2("git", c("-C", BASE_RAIZ, "rev-parse", "HEAD"), stdout = TRUE), 1, 8), "4c04646f"))
  # ── A. Laptop: the band, the bar and the notes button as the base's ──────
  fotos <- list()
  for (lado in c("base", "rama")) {
    puerto <- if (lado == "base") 39181L else 39182L
    if (!ok(sprintf("the real app starts (%s)", lado), arrancar(if (lado == "base") BASE_RAIZ else repo, puerto))) next
    pantalla(1293L, 632L)
    if (!ok(sprintf("[%s] the client signs in and the load finishes", lado), entrar(puerto, "cliente"))) next
    ir("CAL"); pausa(5)
    for (tam in list(c(1293L, 632L), c(1772L, 866L))) {
      pantalla(tam[1], tam[2]); pausa(1.5)
      fotos[[sprintf("%s_%dx%d", lado, tam[1], tam[2])]] <- ev(FOTO_JS)
    }
  }
  for (tam in c("1293x632", "1772x866")) {
    a <- fotos[[paste0("base_", tam)]]; r <- fotos[[paste0("rama_", tam)]]
    fa <- unlist(a$filas); fr <- unlist(r$filas)
    dif <- if (length(fa) && length(fr)) which(fa != fr[seq_along(fa)]) else integer()
    ok(sprintf("[laptop %s] band, control bar and notes button: the same %d visible elements as the base (%d differ)", tam, length(fa), length(dif)),
       length(fa) > 20 && identical(fa, fr))
    if (length(dif)) cat(paste0("      |   ", head(fa[dif], 3), "\n      |   → ", head(fr[dif], 3), "\n"))
    ok(sprintf("[laptop %s] no ⋯ of the band, no summary, no sheet shows", tam), identical(as.integer(r$nuevosVisibles), 0L))
  }

  # ── B. Phone, as the client: signed in on the phone itself ───────────────
  pantalla(390L, 844L, movil = TRUE); pausa(1)
  ok("[phone] the client signs in on a phone and the load finishes", entrar(39182L, "cliente"))
  ev(ESPIA_JS)
  ir("PAN")
  ba <- ev(BANDA_JS)
  ok(sprintf("[phone] the band has ☰ and ⋯, 44 px wide and 38 tall (%s · %s) in its 43 px (%s px)", paste(ba$togT, collapse = "x"), paste(ba$masT, collapse = "x"), ba$navAlto),
     isTRUE(ba$tog) && isTRUE(ba$mas) && all(unlist(ba$masT) >= c(44, 38)) && all(unlist(ba$togT) >= c(40, 36)) && isTRUE(ba$navAlto <= 50))
  ok("[phone] Panorama: no control bar and no summary line (Panorama has no filters)", !isTRUE(ba$barraVisible) && is.null(ba$resumen))
  ir("CAL")
  ba <- ev(BANDA_JS)
  emp <- ev("Array.from(document.querySelectorAll('.emp-toggle-btn.active')).map(function (b) { return b.textContent.trim(); })")
  ok(sprintf("[phone] Calendario: the bar is hidden, one line says the filters, companies too: «%s»", ba$resumen %||% "-"),
     !isTRUE(ba$barraVisible) && !is.null(ba$resumen) && grepl("IC", ba$resumen) && length(emp) > 0L &&
       all(vapply(unlist(emp), function(e) grepl(e, ba$resumen, fixed = TRUE), logical(1))))
  ok(sprintf("[phone] nothing wider than the screen (%s of %s px)", ba$docW, ba$W), isTRUE(ba$docW <= ba$W))
  # ☰: only tabs
  m <- ev("(function(){ var c = document.querySelector('nav.navbar .navbar-collapse'); document.getElementById('hd-menu-btn').click();
    return new Promise(function (ok) { setTimeout(function () {
      var vis = Array.from(c.querySelectorAll('.nav-item > *, .nav-item .btn, .nav-item [id]')).filter(function (e) { var b = e.getBoundingClientRect();
        return b.width > 0 && b.height > 2 && getComputedStyle(e).visibility !== 'hidden'; });
      var raros = vis.filter(function (e) { return !e.matches('a[data-value], .dropdown-toggle, .dropdown-menu, .dropdown-item') && !e.closest('a[data-value], .dropdown-menu'); })
        .map(function (e) { return e.id || e.className; });
      document.getElementById('hd-menu-btn').click();
      ok({ pestanas: vis.filter(function (e) { return e.matches('a[data-value]'); }).length, raros: raros }); }, 600); }); })()")
  pausa(0.8)
  ok(sprintf("[phone] ☰ opens the tabs only (%s tabs; anything else: %s)", m$pestanas, paste(unlist(m$raros), collapse = ", ") %||% "-"),
     isTRUE(m$pestanas >= 2) && length(unlist(m$raros)) == 0L)
  # ⋯: the sheet
  h <- abrir_hoja()
  ok(sprintf("[phone] ⋯ opens a full-screen sheet «%s» with the control bar, Notas, the account and Salir (%s)", h$titulo, paste(unlist(h$enHoja), collapse = ", ")),
     isTRUE(h$abierta) && isTRUE(h$tapa) && isTRUE(h$barraEnHoja) && length(h$enHoja) == 5L && !grepl("^comun[.]", h$titulo))
  ok(sprintf("[phone] moved, not cloned: one control bar, each id once, %s place marks", h$marcas),
     identical(as.integer(h$barras), 1L) && isTRUE(h$unicos) && as.integer(h$marcas) >= 4L)
  ok(sprintf("[phone] inside the sheet everything shows (%s)", paste(unlist(h$visiblesEnHoja), collapse = ", ")), length(h$visiblesEnHoja) == 5L)
  cuenta <- ev("(function(){ var e = document.getElementById('navbar_user_badge'); return e ? e.textContent.trim() : ''; })()")
  ok("[phone] the account card in the sheet is drawn (it has text)", nzchar(cuenta))
  pills <- as.integer(ev("Array.from(document.querySelectorAll('#hd-hoja .emp-toggle-btn')).filter(function (b) { var r = b.getBoundingClientRect(); return r.width >= 40 && r.height >= 40; }).length"))
  ok(sprintf("[phone] the company pills are in the sheet, 40 px or more (%s)", pills), pills > 0L)
  # inputs from inside the sheet
  n_ic <- enviados("ic_mode")
  ev("(function(){ var i = document.querySelector('#ic_mode input[value=\"include\"]'); (i.labels && i.labels[0] || i).click(); return true; })()"); pausa(1.5)
  ok("[phone] inside the sheet, «Con IC» reaches the server", enviados("ic_mode") > n_ic &&
       identical(ev("Shiny.shinyapp.$inputValues['ic_mode'] || (Shiny.shinyapp.$inputValues['ic_mode:shinyWidgets.radioGroupButtons'])"), "include"))
  n_emp <- enviados("emp_btn_clicked")
  ev("(function(){ var p = document.querySelector('.emp-toggle-btn'); p.click(); return true; })()"); pausa(1.5)
  ok("[phone] inside the sheet, a company pill reaches the server", enviados("emp_btn_clicked") > n_emp)
  ev("(function(){ var p = document.querySelector('.emp-toggle-btn'); p.click(); return true; })()"); pausa(1.5)   # back as it was
  ok(sprintf("[phone] the summary follows the filters: «%s»", ev("document.getElementById('hd-resumen-filtros').textContent")),
     grepl("Con IC", ev("document.getElementById('hd-resumen-filtros').textContent")))
  # ✕: home again
  h <- cerrar_hoja()
  ok("[phone] ✕: the nodes are back in their place, no mark left, each id once", de_vuelta(h))
  n_ic <- enviados("ic_mode")
  ev("(function(){ var i = document.querySelector('#ic_mode input[value=\"exclude\"]'); (i.labels && i.labels[0] || i).click(); return true; })()"); pausa(1.5)
  ok("[phone] after the sheet, «Sin IC» still reaches the server", enviados("ic_mode") > n_ic)
  # An action button opens its modal: the sheet gets out of the way first.
  h <- abrir_hoja()
  n_bs <- enviados("btn_search")
  ev("document.getElementById('btn_search').click(); true"); pausa(3)
  hm <- ev(HOJA_JS)
  ok("[phone] inside the sheet, an action button reaches the server (Buscar)", enviados("btn_search") > n_bs)
  modal <- isTRUE(ev("!!document.querySelector('.modal.show')"))
  ok(sprintf("[phone] %s", if (modal) "its modal opens and the sheet closes, nodes home" else "no modal opened: the sheet stays open"),
     if (modal) de_vuelta(hm) else isTRUE(hm$abierta))
  ev("$('.modal').modal('hide'); true"); pausa(1)
  if (isTRUE(ev(HOJA_JS)$abierta)) cerrar_hoja()
  # Another tab, and the window getting wide, close it too.
  abrir_hoja(); ir("PAN")
  ok("[phone] another tab: the sheet closes, nodes home", de_vuelta(ev(HOJA_JS)))
  ir("CAL"); abrir_hoja(); pantalla(1000L, 800L); pausa(1.5)
  ok("[phone] the window gets wider than 768 px: the sheet closes, nodes home", de_vuelta(ev(HOJA_JS)))
  pantalla(390L, 844L, movil = TRUE); pausa(1.5)
  ok("[phone] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))

  # ── C. Phone, as staff: the account (with «ver como») moves too ──────────
  pantalla(390L, 844L, movil = TRUE)
  if (ok("[staff] signs in and the load finishes", entrar(39182L, "staff"))) {
    ev(ESPIA_JS)
    ba <- ev(BANDA_JS)
    ok("[staff] the band has ☰ and ⋯", isTRUE(ba$tog) && isTRUE(ba$mas))
    h <- abrir_hoja()
    vc <- ev("(function(){ var s = document.getElementById('ver_como_sel'); var h = document.getElementById('hd-hoja');
      return { hay: !!s, enHoja: !!s && h.contains(s), n: document.querySelectorAll('#ver_como_sel').length,
               opciones: s ? Array.from(s.options).map(function (o) { return o.value; }) : [], valor: s ? s.value : null }; })()")
    ok("[staff] the account and Salir are in the sheet, each id once", isTRUE(h$abierta) &&
         all(c("navbar_user_badge", "btn_logout") %in% unlist(h$enHoja)) && isTRUE(h$unicos))
    # «ver como» shows only inside a client (a staff jump needs a hop grant):
    # at home it isn't there, and that is said, not counted.
    if (!isTRUE(vc$hay)) cat("      | «ver como» no está en casa (solo dentro de un cliente): no se prueba aquí\n")
    otra <- setdiff(unlist(vc$opciones), c(vc$valor, ""))[1]
    if (isTRUE(vc$hay)) ok(sprintf("[staff] «ver como» is in the sheet, once (%s options)", length(vc$opciones)), isTRUE(vc$enHoja) && identical(as.integer(vc$n), 1L))
    if (isTRUE(vc$hay) && !is.na(otra %||% NA)) {
      n_vc <- enviados("ver_como")
      ev(sprintf("(function(){ var s = document.getElementById('ver_como_sel'); s.value = %s; s.dispatchEvent(new Event('change')); return true; })()",
                 jsonlite::toJSON(otra, auto_unbox = TRUE))); pausa(3)
      ok("[staff] «ver como» from inside the sheet reaches the server", enviados("ver_como") > n_vc)
      if (isTRUE(ev(HOJA_JS)$abierta)) cerrar_hoja()
      menu <- ev("Array.from(document.querySelectorAll('.navbar a[data-value]')).filter(function (a) { return getComputedStyle(a).display !== 'none'; }).map(function (a) { return a.getAttribute('data-value'); }).join(',')")
      cat(sprintf("      | menu entries seen as «%s»: %s\n", otra, menu))
      h <- abrir_hoja()
      ev(sprintf("(function(){ var s = document.getElementById('ver_como_sel'); if (!s) return false; s.value = %s; s.dispatchEvent(new Event('change')); return true; })()",
                 jsonlite::toJSON(vc$valor, auto_unbox = TRUE))); pausa(3)
      if (isTRUE(ev(HOJA_JS)$abierta)) cerrar_hoja()
      ok("[staff] back from «ver como»: nodes home, each id once", de_vuelta(ev(HOJA_JS)))
    }
    if (isTRUE(ev(HOJA_JS)$abierta)) cerrar_hoja()
    ok("[staff] ✕: nodes home, each id once", de_vuelta(ev(HOJA_JS)))
    ok("[staff] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
  }
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
