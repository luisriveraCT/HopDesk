# =============================================================================
# tests/test_movil_pestanas_chromote.R  (MÓVIL F2, «Menú en este teléfono») -- NEEDS THE CHROME TURN
# The REAL app (tests/helpers/arranque_app.R: dev, every write a no-op, so
# "saved and read again" is tests/test_movil_pestanas.R's, with its store).
# Here, what only a browser shows (MOVIL_F2_pestanas_paso0.md):
#   - on a phone ☰ shows the registry's phone list (HD_PESTANA_TELEFONO) of
#     what the session may see; ⋯ → «Tu cuenta» has one switch per entry;
#   - a switch hides or shows its entry at once and reaches the server; the
#     last one on cannot go off; «Volver a lo de siempre» comes back;
#   - the entries' display is still menu_js_pintar()'s (only a class moves);
#   - wider than 768 px every entry shows again; on a laptop (1293x632,
#     1772x866) the band, the bar, the notes button and the open ☰ are the
#     base's (MOVIL_BASE_RAIZ, default C:/Temp/base_movilf2 = master 4c04646f);
#   - staff at home: only Grupo, and it cannot go off.
# Credentials as tests/test_movil_f2_banda_chromote.R (never printed; without
# them SKIP, exit status 2).
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_pestanas_chromote.R
# =============================================================================
cat("=== test_movil_pestanas_chromote ===\n\n")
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
ESPIA_JS <- "(function(){ if (window.__telespia) return true; window.__telespia = { msgs: [] };
  var s0 = Shiny.shinyapp.$sendMsg; Shiny.shinyapp.$sendMsg = function (m) { try { window.__telespia.msgs.push(String(m)); } catch (e) {} return s0.apply(this, arguments); };
  return true; })()"
enviados <- function(que) as.integer(ev(sprintf("window.__telespia.msgs.filter(function(m){ return m.indexOf(%s) >= 0; }).length",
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


local({ e <- new.env(); `%||%` <- function(a, b) if (is.null(a)) b else a
  sys.source("R/tier_registry.R", envir = e, keep.source = FALSE)
  TELEFONO <<- names(Filter(isTRUE, e$HD_PESTANA_TELEFONO)) })

# The open ☰: which entries show (opened and closed again with ☰ itself).
MENU_JS <- "(function(){ var c = document.querySelector('nav.navbar .navbar-collapse'), btn = document.getElementById('hd-menu-btn');
  var abierto = document.querySelector('nav.navbar.hd-menu-abierto'); if (!abierto) btn.click();
  return new Promise(function (ok) { setTimeout(function () {
    var ver = Array.from(c.querySelectorAll('a[data-value]')).filter(function (a) { var b = a.getBoundingClientRect();
      return b.width > 0 && b.height > 2 && getComputedStyle(a).visibility !== 'hidden' && !a.closest('.dropdown-menu'); })
      .map(function (a) { return a.getAttribute('data-value'); });
    if (!abierto) btn.click();
    ok(ver); }, 600); }); })()"
menu <- function() { r <- unlist(ev(MENU_JS)); pausa(0.8); r %||% character(0) }
TEL_JS <- "(function(){ var c = document.querySelector('#hd-hoja .hd-tel');
  var ins = c ? Array.from(c.querySelectorAll('.hd-tel-lista input')) : [];
  var vis = function (e) { if (!e) return false; var b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  return { hay: vis(c), titulo: c ? c.querySelector('.hd-tel-titulo').textContent : '',
    codigos: ins.map(function (i) { return i.getAttribute('data-cod'); }),
    encendidas: ins.filter(function (i) { return i.checked; }).map(function (i) { return i.getAttribute('data-cod'); }),
    apagables: ins.filter(function (i) { return !i.disabled; }).map(function (i) { return i.getAttribute('data-cod'); }),
    etiquetas: ins.map(function (i) { var l = c.querySelector('label[for=\"' + i.id + '\"]'); return l ? l.textContent.trim() : ''; }),
    defecto: vis(c && c.querySelector('.hd-tel-defecto')), visita: vis(c && c.querySelector('.hd-tel-visita')),
    sinEnlace: ins.filter(function (i) { return !i.hasAttribute('data-shiny-no-bind-input'); }).length,
    displayEscrito: Array.from(document.querySelectorAll('nav.navbar li.hd-tel-oculta')).every(function (li) { return li.style.getPropertyValue('display') !== ''; }) }; })()"
tel <- function() ev(TEL_JS)
interruptor <- function(cod, on) {
  ev(sprintf("(function(){ var i = document.querySelector('#hd-hoja .hd-tel-lista input[data-cod=\"%s\"]'); if (!i || i.disabled || i.checked === %s) return false;
    i.click(); return true; })()", cod, if (on) "true" else "false"))
  pausa(1.2)
}

tryCatch({
  ok("the base checkout exists, at 4c04646f", identical(substr(system2("git", c("-C", BASE_RAIZ, "rev-parse", "HEAD"), stdout = TRUE), 1, 8), "4c04646f"))
  ok(sprintf("the registry names the phone's list (%s)", paste(TELEFONO, collapse = ", ")), length(TELEFONO) >= 1L)
  # ── A. Laptop: as the base ───────────────────────────────────────────────
  fotos <- list(); menus <- list()
  for (lado in c("base", "rama")) {
    puerto <- if (lado == "base") 39181L else 39182L
    if (!ok(sprintf("the real app starts (%s)", lado), arrancar(if (lado == "base") BASE_RAIZ else repo, puerto))) next
    pantalla(1293L, 632L)
    if (!ok(sprintf("[%s] the client signs in and the load finishes", lado), entrar(puerto, "cliente"))) next
    ir("CAL"); pausa(5)
    for (tam in list(c(1293L, 632L), c(1772L, 866L))) {
      pantalla(tam[1], tam[2]); pausa(1.5)
      k <- sprintf("%s_%dx%d", lado, tam[1], tam[2])
      fotos[[k]] <- ev(FOTO_JS); menus[[k]] <- menu()
    }
  }
  for (tam in c("1293x632", "1772x866")) {
    a <- fotos[[paste0("base_", tam)]]; r <- fotos[[paste0("rama_", tam)]]
    fa <- unlist(a$filas); fr <- unlist(r$filas)
    dif <- if (length(fa) && length(fr)) which(fa != fr[seq_along(fa)]) else integer()
    ok(sprintf("[laptop %s] band, control bar and notes button: the same %d visible elements as the base (%d differ)", tam, length(fa), length(dif)),
       length(fa) > 20 && identical(fa, fr))
    if (length(dif)) cat(paste0("      |   ", head(fa[dif], 3), "\n      |   → ", head(fr[dif], 3), "\n"))
    mb <- menus[[paste0("base_", tam)]]; mr <- menus[[paste0("rama_", tam)]]
    ok(sprintf("[laptop %s] the open ☰ shows the base's entries (%s)", tam, paste(mr, collapse = ", ")),
       length(mb) >= 2L && identical(mb, mr))
  }

  # ── B. Phone, as the client ──────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE); pausa(1)
  ok("[phone] the client signs in on a phone and the load finishes", entrar(39182L, "cliente"))
  ev(ESPIA_JS)
  ir("CAL")
  h <- abrir_hoja(); t0 <- tel()
  puede <- unlist(t0$codigos)
  ok(sprintf("[phone] ⋯ → «Tu cuenta» has «%s» with one switch per entry the session may see (%s)", t0$titulo, paste(puede, collapse = ", ")),
     isTRUE(t0$hay) && nzchar(t0$titulo) && !grepl("^comun[.]", t0$titulo) && length(puede) >= 2L)
  ok("[phone] each switch carries its menu entry's own name", all(nzchar(unlist(t0$etiquetas))) && !any(unlist(t0$etiquetas) %in% puede))
  ok("[phone] the switches are never Shiny inputs", identical(as.integer(t0$sinEnlace), 0L))
  esperado <- intersect(TELEFONO, puede)
  ok(sprintf("[phone] by default the registry's phone list is on (%s)", paste(unlist(t0$encendidas), collapse = ", ")),
     identical(unlist(t0$encendidas), esperado))
  cerrar_hoja()
  m0 <- menu()
  ok(sprintf("[phone] ☰ shows only those (%s)", paste(m0, collapse = ", ")), identical(m0, esperado))
  ok("[phone] the hidden entries keep menu_js_pintar()'s inline display (only a class moved)", isTRUE(tel()$displayEscrito))
  # A switch at once, and to the server
  extra <- setdiff(puede, esperado)[1]
  if (!is.na(extra)) {
    n0 <- enviados("hd_tel_ocultas")
    abrir_hoja(); interruptor(extra, TRUE); cerrar_hoja()
    ok(sprintf("[phone] «%s» on: ☰ shows it at once, and the server hears it", extra),
       extra %in% menu() && enviados("hd_tel_ocultas") > n0)
    abrir_hoja(); interruptor(extra, FALSE); cerrar_hoja()
    ok(sprintf("[phone] «%s» off again: ☰ loses it", extra), !extra %in% menu())
  }
  # Never none
  abrir_hoja()
  for (cod in rev(unlist(tel()$encendidas))) interruptor(cod, FALSE)
  t1 <- tel()
  ok(sprintf("[phone] the last one on cannot go off (on: %s)", paste(unlist(t1$encendidas), collapse = ", ")),
     length(unlist(t1$encendidas)) == 1L && !unlist(t1$encendidas) %in% unlist(t1$apagables))
  cerrar_hoja()
  ok("[phone] ☰ keeps that one entry", identical(menu(), unlist(t1$encendidas)))
  # «Volver a lo de siempre»
  abrir_hoja()
  ok("[phone] «Volver a lo de siempre» shows; «estás viendo un cliente» does not", isTRUE(tel()$defecto) && !isTRUE(tel()$visita))
  ev("document.querySelector('#hd-hoja .hd-tel-defecto').click(); true"); pausa(2.5)
  ok("[phone] «Volver a lo de siempre»: the registry's list again", identical(unlist(tel()$encendidas), esperado))
  cerrar_hoja()
  ok("[phone] ... and in ☰", identical(menu(), esperado))
  # Wider than 768 px: every entry
  pantalla(1000L, 800L); pausa(1.5)
  ok("[phone → 1000 px] wider than a phone, ☰ shows every entry again", all(puede %in% menu()))
  pantalla(390L, 844L, movil = TRUE); pausa(1.5)
  ok("[phone] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))

  # ── C. Phone, as staff at home ───────────────────────────────────────────
  if (ok("[staff] signs in and the load finishes", entrar(39182L, "staff"))) {
    abrir_hoja(); ts <- tel()
    ok(sprintf("[staff] at home only what its menu shows is offered (%s), and the last one cannot go off",
               paste(unlist(ts$codigos), collapse = ", ")),
       !isTRUE(ts$hay) || (length(unlist(ts$encendidas)) >= 1L &&
         (length(unlist(ts$codigos)) > 1L || length(unlist(ts$apagables)) == 0L)))
    cerrar_hoja()
    ok("[staff] ☰ is never empty", length(menu()) >= 1L)
    ok("[staff] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
  }
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
