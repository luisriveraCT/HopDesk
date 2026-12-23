# =============================================================================
# tests/test_overlay_salida.R
# T88-1 / T88-1b: the loading overlay covers from the click on "Entrar" until
# the app is really done, and never stays stuck.
#   1. window.hldSalida.decidir() (www/overlay_init.js §0) is pure: state + a
#      fake clock in, 'esperar' | 'quitar' | 'tope' out.
#   2. The sign-in mark and the first-frame cover (§0b, §0c), each scenario
#      in a fresh node context with a fake document, sessionStorage (also one
#      that throws, and none) and setTimeout.
#   3. The wiring, on the text.
# Run in node when node is installed. Chrome: the real moment and "no frame
# shows the app half-built" are measured with the real app (T88-1b report).
# Run from project root: Rscript --vanilla tests/test_overlay_salida.R
# =============================================================================
cat("=== test_overlay_salida ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
ruta_js <- normalizePath("www/overlay_init.js", winslash = "/")
js_txt <- paste(readLines(ruta_js, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
node <- Sys.which("node")
correr_node <- function(lineas) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "var vm = require('vm'), fs = require('fs');",
    sprintf("var CODIGO = fs.readFileSync(%s, 'utf8');", jsonlite::toJSON(ruta_js, auto_unbox = TRUE)),
    # A fresh page: a fake document (still loading, so the DOM-ready part
    # never runs here), a sessionStorage (a Map, one that throws, or none),
    # a clock and a setTimeout that only records.
    "function pagina(o) {",
    "  var clases = {}, head = [], tiempos = [], ss;",
    "  if (o.ss === 'falla') ss = { getItem: function () { throw new Error('bloqueado'); },",
    "    setItem: function () { throw new Error('bloqueado'); }, removeItem: function () { throw new Error('bloqueado'); } };",
    "  else if (o.ss === 'ninguno') ss = undefined;",
    "  else { var m = new Map(Object.entries(o.ss || {})); ss = { getItem: function (k) { return m.has(k) ? m.get(k) : null; },",
    "    setItem: function (k, v) { m.set(k, String(v)); }, removeItem: function (k) { m.delete(k); }, _m: m }; }",
    "  var doc = { readyState: 'loading', addEventListener: function () {},",
    "    currentScript: { getAttribute: function (a) { return a === 'data-pagina' ? (o.app ? 'app' : null) : null; } },",
    "    documentElement: { classList: { add: function (c) { clases[c] = 1; }, remove: function (c) { delete clases[c]; } } },",
    "    head: { appendChild: function (e) { head.push(e); } },",
    "    createElement: function () { return {}; }, getElementById: function () { return null; } };",
    "  var win = { sessionStorage: ss };",
    "  var sb = { window: win, document: doc, JSON: JSON, Math: Math, Number: Number, console: { error: function () {} },",
    "    Date: { now: function () { return o.ahora; } },",
    "    setTimeout: function (f, ms) { tiempos.push(ms); }, clearInterval: function () {} };",
    "  vm.runInNewContext(CODIGO, sb);",
    "  for (var i = 1; i < (o.veces || 1); i++) vm.runInNewContext(CODIGO, sb);",
    "  return { win: win, clases: clases, head: head, tiempos: tiempos, ss: ss };",
    "}",
    "function marca(t, pct) { return { 'hld-entrando': JSON.stringify({ t: t, pct: pct }) }; }",
    lineas), js)
  jsonlite::fromJSON(paste(system2(node, js, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
}

if (!nzchar(node)) {
  cat("SKIP (1, 2): node no está instalado\n")
} else {
  # ── 1. The decision, with a fake clock ─────────────────────────────────────
  casos <- list(
    sin_100        = list(s = list(temaAt = 1000, busy = FALSE, idleAt = 1000, pestanaLista = TRUE, menuListo = TRUE), t = 99999),
    sin_tema       = list(s = list(pct100At = 10000, busy = FALSE, idleAt = 10000, pestanaLista = TRUE, menuListo = TRUE), t = 20000),
    sin_tema_tope  = list(s = list(pct100At = 10000, busy = FALSE, idleAt = 10000, pestanaLista = TRUE, menuListo = TRUE), t = 40000),
    ocupada        = list(s = list(pct100At = 10000, temaAt = 8000, busy = TRUE, idleAt = 9000, pestanaLista = TRUE, menuListo = TRUE), t = 20000),
    pestana_vacia  = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 10000, pestanaLista = FALSE, menuListo = TRUE), t = 20000),
    silencio_corto = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 12000, pestanaLista = TRUE, menuListo = TRUE), t = 13499),
    silencio_ok    = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 12000, pestanaLista = TRUE, menuListo = TRUE), t = 13500),
    idle_antes     = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 5000, pestanaLista = TRUE, menuListo = TRUE), t = 11000),
    idle_antes_ok  = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 5000, pestanaLista = TRUE, menuListo = TRUE), t = 11500),
    ocupada_tope   = list(s = list(pct100At = 10000, temaAt = 8000, busy = TRUE, idleAt = 9000, pestanaLista = FALSE, menuListo = TRUE), t = 40000),
    sin_100_carga  = list(s = list(cargaAt = 1000, conectadoAt = 2000, busy = TRUE), t = 120999),
    sin_100_tope   = list(s = list(cargaAt = 1000, conectadoAt = 2000, busy = TRUE), t = 121000),
    # VEL-CONEXION: Shiny never connected (Luis, prod 2026-12-17: the Wi-Fi down)
    nunca_antes    = list(s = list(cargaAt = 1000, busy = FALSE), t = 120999),
    nunca_tope     = list(s = list(cargaAt = 1000, busy = FALSE), t = 121000),
    nunca_mucho    = list(s = list(cargaAt = 1000, sinConexionAt = 121000, busy = FALSE), t = 900000),
    con_100_sin_cx = list(s = list(cargaAt = 1000, pct100At = 15000, temaAt = 8000, busy = FALSE, idleAt = 15000, pestanaLista = TRUE, menuListo = TRUE), t = 16500),
    tarde_antes    = list(s = list(cargaAt = 1000, sinConexionAt = 121000, conectadoAt = 190000, busy = TRUE), t = 309999),
    tarde_tope     = list(s = list(cargaAt = 1000, sinConexionAt = 121000, conectadoAt = 190000, busy = TRUE), t = 310000),
    tarde_quitar   = list(s = list(cargaAt = 1000, sinConexionAt = 121000, conectadoAt = 190000, pct100At = 200000, temaAt = 195000, busy = FALSE, idleAt = 200000, pestanaLista = TRUE, menuListo = TRUE), t = 201500),
    nada           = list(s = NULL, t = 5000),
    sin_menu       = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 10000, pestanaLista = TRUE, menuListo = FALSE), t = 20000),
    sin_menu_tope  = list(s = list(pct100At = 10000, temaAt = 8000, busy = FALSE, idleAt = 10000, pestanaLista = TRUE, menuListo = FALSE), t = 40000))
  r <- correr_node(c(
    sprintf("var casos = %s;", jsonlite::toJSON(casos, auto_unbox = TRUE, null = "null")),
    "var w = pagina({ app: false, ahora: 0 }).win, r = {};",
    "Object.keys(casos).forEach(function (k) { r[k] = w.hldSalida.decidir(casos[k].s, casos[k].t); });",
    # Production's 16:39 sign-in (T88 paso 0), time from Phase 1: 100 % at
    # 15 s, the theme at 8 s, busy until 28 s, the open tab drawn at 28 s.
    "var s = { cargaAt: 1, pct100At: 15000, temaAt: 8000, busy: true, idleAt: 0, pestanaLista: false, menuListo: true }, sale = null;",
    "for (var t = 15000; t <= 60000 && !sale; t += 250) {",
    "  if (t >= 28000 && s.busy) { s.busy = false; s.idleAt = 28000; s.pestanaLista = true; }",
    "  var v = w.hldSalida.decidir(s, t); if (v !== 'esperar') sale = { t: t, v: v };",
    "}",
    "r.prod = sale;",
    # ISO's first session (T98): everything ready and idle at 20.5 s (the
    # overlay used to go at ~22 s), the client's menu entries only at 32 s.
    "s = { cargaAt: 1, pct100At: 20000, temaAt: 8000, busy: false, idleAt: 20500, pestanaLista: true, menuListo: false }; sale = null;",
    "for (var t = 20000; t <= 60000 && !sale; t += 250) {",
    "  if (t >= 32000) s.menuListo = true;",
    "  var v = w.hldSalida.decidir(s, t); if (v !== 'esperar') sale = { t: t, v: v };",
    "}",
    "r.iso = sale;",
    # the menu check, on a fake navbar: nav > collapse > ul > li > a
    "function el(cls, disp, padre) { return { classList: { contains: function (c) { return cls.split(' ').indexOf(c) >= 0; } }, d: disp, parentElement: padre }; }",
    "var est = function (e) { return { display: e.d }; };",
    "function menu(ocultaLi, ocultaA, colapsado, enDropdown) {",
    "  var nav = el('navbar', 'flex', null), col = el('navbar-collapse collapse', colapsado ? 'none' : 'block', nav);",
    "  var ul = el('navbar-nav', 'flex', col); if (enDropdown) ul = el('dropdown-menu', 'none', el('nav-item dropdown', 'list-item', ul));",
    "  var li = el('nav-item', ocultaLi ? 'none' : 'list-item', ul); return [el('nav-link', ocultaA ? 'none' : 'block', li)]; }",
    "r.menu = {",
    "  visible: w.hldSalida.menuListo(menu(false, false, false), est),",
    "  colapsado: w.hldSalida.menuListo(menu(false, false, true), est),",
    "  en_dropdown_cerrado: w.hldSalida.menuListo(menu(false, false, true, true), est),",
    "  oculto_a: w.hldSalida.menuListo(menu(false, true, true), est),",
    "  oculto_li: w.hldSalida.menuListo(menu(true, false, true), est),",
    "  dos: w.hldSalida.menuListo(menu(true, false, true).concat(menu(false, false, true)), est),",
    "  vacio: w.hldSalida.menuListo([], est), nulo: w.hldSalida.menuListo(null, est) };",
    "r.silencio = w.hldSalida.SILENCIO; r.tope = w.hldSalida.TOPE; r.tope_carga = w.hldSalida.TOPE_CARGA;",
    "console.log(JSON.stringify(r));"))
  ok("1a  before the 100 %, it waits (whatever else is ready)", identical(r$sin_100, "esperar"))
  ok("1b  without the theme, it waits", identical(r$sin_tema, "esperar"))
  ok("1c  ... until the cap: 30 s after the 100 %, it goes anyway", identical(r$sin_tema_tope, "tope"))
  ok("1d  while Shiny is busy, it waits", identical(r$ocupada, "esperar"))
  ok("1e  with the open tab empty or recalculating, it waits", identical(r$pestana_vacia, "esperar"))
  ok("1f  idle for 1499 ms: still waits", identical(r$silencio_corto, "esperar"))
  ok("1g  idle for 1500 ms, theme in, tab drawn: it goes", identical(r$silencio_ok, "quitar"))
  ok("1h  idle since before the 100 %: the silence counts from the 100 %", identical(r$idle_antes, "esperar") &&
       identical(r$idle_antes_ok, "quitar"))
  ok("1i  busy and empty at the cap: it goes anyway", identical(r$ocupada_tope, "tope"))
  ok("1j  no 100 % ever (a session that breaks): it goes 120 s after the page loaded, not before",
     identical(r$sin_100_carga, "esperar") && identical(r$sin_100_tope, "tope"))
  ok("1r  VEL-CONEXION: Shiny never connected: it waits up to 120 s, then 'sin_conexion' (never 'tope': the cover stays), also long after",
     identical(r$nunca_antes, "esperar") && identical(r$nunca_tope, "sin_conexion") && identical(r$nunca_mucho, "sin_conexion"))
  ok("1s  ... the 100 % counts as connected (it came through the socket) even without the connected mark",
     identical(r$con_100_sin_cx, "quitar"))
  ok("1t  ... a connection that comes late, after the notice, gets its own 120 s from that moment, and goes normally when ready",
     identical(r$tarde_antes, "esperar") && identical(r$tarde_tope, "tope") && identical(r$tarde_quitar, "quitar"))
  ok("1k  no state at all: it waits", identical(r$nada, "esperar"))
  ok("1n  everything ready but the menu has no entry showing: it waits; at the cap it goes anyway (T88-1c)",
     identical(r$sin_menu, "esperar") && identical(r$sin_menu_tope, "tope"))
  ok(sprintf("1o  ISO's first session (T98): it goes at %.2f s, once the client's tabs are in the menu (32 s), not at ~22 s",
             (if (is.null(r$iso$t)) NA else r$iso$t) / 1000), identical(r$iso$v, "quitar") && r$iso$t == 32000)
  ok("1p  the menu check: an entry showing counts, also inside the closed ☰ panel or a closed dropdown",
     isTRUE(r$menu$visible) && isTRUE(r$menu$colapsado) && isTRUE(r$menu$en_dropdown_cerrado))
  ok("1q  ... an entry hidden (on the link or its li) does not; one showing among hidden ones does; none or null: not ready",
     identical(r$menu$oculto_a, FALSE) && identical(r$menu$oculto_li, FALSE) && isTRUE(r$menu$dos) &&
       identical(r$menu$vacio, FALSE) && identical(r$menu$nulo, FALSE))
  ok("1l  silence 1500 ms, cap 30000 ms after the 100 %, 120000 ms after the load",
     identical(r$silencio, 1500L) && identical(r$tope, 30000L) && identical(r$tope_carga, 120000L))
  ok(sprintf("1m  production's 16:39 sign-in: it goes at %.2f s from Phase 1, never before the tab is drawn (28 s)",
             r$prod$t / 1000), identical(r$prod$v, "quitar") && r$prod$t == 29500)

  # ── 1b. PERF25: the silence counts from the last message WITH content ──────
  # The lab's warm opening (reportes/PERF25_espera_final_paso0.md, corrida 4,
  # apertura 2), in ms from the click: the 100 % at 9500, the last content at
  # 10030, a burst of empty busy/idle pairs 9750-10050, a server timer's lone
  # empty pair 10910-11170. Old rule: it went 1.5 s after 11170.
  r <- correr_node(c(
    "var w = pagina({ app: false, ahora: 0 }).win, H = w.hldSalida, r = {};",
    "var base = { pct100At: 10000, temaAt: 8000, busy: false, pestanaLista: true, menuListo: true };",
    "function con(extra) { var o = {}; for (var k in base) o[k] = base[k]; for (var k2 in extra) o[k2] = extra[k2]; return o; }",
    # an empty pair after the content does not restart the silence
    "r.rafaga = H.decidir(con({ contenidoAt: 10000, idleAt: 12000 }), 11600);",
    # content restarts it
    "r.cont_corto = H.decidir(con({ contenidoAt: 12000, idleAt: 12000 }), 13499);",
    "r.cont_ok = H.decidir(con({ contenidoAt: 12000, idleAt: 12000 }), 13500);",
    # busy open: never, however long since the content
    "r.busy = H.decidir(con({ contenidoAt: 5000, idleAt: 5000, busy: true }), 20000);",
    "r.busy_tope = H.decidir(con({ contenidoAt: 5000, idleAt: 5000, busy: true }), 40000);",
    # the content before the 100 %: from the 100 %
    "r.antes_100 = H.decidir(con({ contenidoAt: 5000, idleAt: 5000 }), 11499);",
    "r.antes_100_ok = H.decidir(con({ contenidoAt: 5000, idleAt: 5000 }), 11500);",
    # the other guards hold with contenidoAt
    "r.sin_tema = H.decidir(con({ contenidoAt: 10000, idleAt: 10000, temaAt: 0 }), 20000);",
    "r.sin_pestana = H.decidir(con({ contenidoAt: 10000, idleAt: 10000, pestanaLista: false }), 20000);",
    "r.sin_menu = H.decidir(con({ contenidoAt: 10000, idleAt: 10000, menuListo: false }), 20000);",
    # the lab's opening, step by step (250 ms, as the watcher)
    "function correr(usar) { var s = con({ pct100At: 9500, contenidoAt: usar ? 0 : undefined, idleAt: 0, busy: false }), ev = [];",
    "  for (var t = 9750; t <= 10050; t += 10) ev.push([t, (t % 20 === 0) ? 'busy' : 'idle']);",
    "  ev.push([10030, 'cont']); ev.push([10910, 'busy']); ev.push([11170, 'idle']);",
    "  ev.sort(function (a, b) { return a[0] - b[0]; }); var i = 0;",
    "  for (var t2 = 9500; t2 <= 20000; t2 += 10) {",
    "    while (i < ev.length && ev[i][0] <= t2) { var e = ev[i++];",
    "      if (e[1] === 'busy') s.busy = true; else if (e[1] === 'idle') { s.busy = false; s.idleAt = e[0]; } else if (usar) s.contenidoAt = e[0]; }",
    "    if (t2 % 250 === 0 && H.decidir(s, t2) !== 'esperar') return t2; }",
    "  return null; }",
    "r.lab_nuevo = correr(true); r.lab_viejo = correr(false);",
    # what is content
    "var m = { busy_b: { busy: 'busy' }, busy_i: { busy: 'idle' }, vacio: { values: {}, errors: {}, inputMessages: [] },",
    "  valores: { values: { a: 1 }, errors: {}, inputMessages: [] }, custom: { custom: { hdTema: {} } },",
    "  input: { values: {}, errors: {}, inputMessages: [{ id: 'x', message: {} }] }, errores: { errors: { o: 'e' } },",
    "  recalc: { recalculating: { name: 'o', status: 'recalculating' } }, progreso: { progress: { type: 'binding' } },",
    "  config: { config: { workerId: '' } }, nulo: null, texto: 'x' };",
    "r.es = {}; Object.keys(m).forEach(function (k) { r.es[k] = H.esContenido(m[k]); });",
    "console.log(JSON.stringify(r));"))
  ok("1u  PERF25: empty busy/idle pairs after the last content do not restart the silence", identical(r$rafaga, "quitar"))
  ok("1v  PERF25: a message with content restarts it (1499 ms waits, 1500 ms goes)",
     identical(r$cont_corto, "esperar") && identical(r$cont_ok, "quitar"))
  ok("1w  PERF25: with a flush open (busy) it never goes, however long since the content; only the cap",
     identical(r$busy, "esperar") && identical(r$busy_tope, "tope"))
  ok("1x  PERF25: content before the 100 %: the silence counts from the 100 %",
     identical(r$antes_100, "esperar") && identical(r$antes_100_ok, "quitar"))
  ok("1y  PERF25: the theme, the drawn tab and the menu still hold it",
     identical(r$sin_tema, "esperar") && identical(r$sin_pestana, "esperar") && identical(r$sin_menu, "esperar"))
  ok(sprintf("1z  PERF25: the lab's opening goes at %s ms (content 10030 + 1500, after the timer's pair closes), not at %s (old rule)",
             format(r$lab_nuevo), format(r$lab_viejo)),
     identical(as.integer(r$lab_nuevo), 11750L) && identical(as.integer(r$lab_viejo), 12750L))
  ok("1z2 PERF25: content = anything but the busy bracket and the empty values message",
     identical(unlist(r$es[c("busy_b", "busy_i", "vacio", "nulo", "texto")]), c(busy_b = FALSE, busy_i = FALSE, vacio = FALSE, nulo = FALSE, texto = FALSE)) &&
       all(unlist(r$es[c("valores", "custom", "input", "errores", "recalc", "progreso", "config")])))

  # ── 2. The mark and the first-frame cover ──────────────────────────────────
  r <- correr_node(c(
    "var A = 1000000, r = {};",
    # the app page a sign-in brought (mark 6 s old)
    "var p = pagina({ app: true, ahora: A, ss: marca(A - 6000, 14) });",
    "r.cubre = !!p.clases['hld-entrando']; r.css = p.head.length === 1 && /visibility:hidden/.test(p.head[0].textContent) &&",
    "  /#hopdesk-loading/.test(p.head[0].textContent) && !/#[0-9a-fA-F]{3,6}\\b/.test(p.head[0].textContent);",
    "r.tope_armado = p.tiempos.indexOf(120000) >= 0; r.marca_sigue = p.ss._m.has('hld-entrando');",
    "p.win._hldSoltar('x'); r.soltar_quita = !p.clases['hld-entrando'] && !p.ss._m.has('hld-entrando');",
    "var dos = true; try { p.win._hldSoltar('x'); } catch (e) { dos = false; } r.soltar_dos = dos;",
    # a cold start: the app page 57 s after the click still counts; 3 min does not
    "r.frio = !!pagina({ app: true, ahora: A, ss: marca(A - 57000, 9) }).clases['hld-entrando'];",
    # PERF14: a bad mark is still dropped, but the app page is covered anyway
    "var v = pagina({ app: true, ahora: A, ss: marca(A - 181000, 9) }); r.vieja = !!v.clases['hld-entrando'] && !v.ss._m.has('hld-entrando');",
    "var f = pagina({ app: true, ahora: A, ss: marca(A + 5000, 9) }); r.futura = !!f.clases['hld-entrando'] && !f.ss._m.has('hld-entrando');",
    "var b = pagina({ app: true, ahora: A, ss: { 'hld-entrando': '{roto' } }); r.rota = !!b.clases['hld-entrando'] && !b.ss._m.has('hld-entrando');",
    # the sign-in page (and the login again after signing out): drops any mark, never covers
    "var l = pagina({ app: false, ahora: A, ss: marca(A - 2000, 9) }); r.login = !l.clases['hld-entrando'] && !l.ss._m.has('hld-entrando') && l.tiempos.indexOf(120000) < 0;",
    # PERF14: without a mark (an F5, a mark the sign-in page dropped) the app page is covered too, cap armed
    "var n = pagina({ app: true, ahora: A, ss: {} }); r.sin_marca = !!n.clases['hld-entrando'] && n.tiempos.indexOf(120000) >= 0;",
    # sessionStorage that throws, or none at all: nothing breaks; covered, and _hldSoltar() uncovers
    "var ok1 = true, ok2 = true, e1, e2, c1, c2; try { e1 = pagina({ app: true, ahora: A, ss: 'falla' }); c1 = !!e1.clases['hld-entrando']; e1.win.hldMarca.poner(9, A); e1.win._hldSoltar('x'); } catch (e) { ok1 = false; }",
    "try { e2 = pagina({ app: true, ahora: A, ss: 'ninguno' }); c2 = !!e2.clases['hld-entrando']; e2.win.hldMarca.poner(9, A); e2.win._hldSoltar('x'); } catch (e) { ok2 = false; }",
    "r.ss_falla = ok1 && c1 && !e1.clases['hld-entrando']; r.ss_ninguno = ok2 && c2 && !e2.clases['hld-entrando'];",
    # loaded twice on one page: the second load does nothing (handlers once)
    "var d = pagina({ app: true, ahora: A, ss: marca(A - 1000, 9), veces: 2 }); r.una_vez = d.head.length === 1 && d.tiempos.filter(function (x) { return x === 120000; }).length === 1;",
    "console.log(JSON.stringify(r));"))
  ok("2a  the app page a sign-in brought: covered from the first frame (html.hld-entrando)", isTRUE(r$cubre))
  ok("2b  the cover hides everything but the overlay, painted with acceso-* tokens only (no hex)", isTRUE(r$css))
  ok("2c  the app page arms the 120 s safety cap, whatever else happens", isTRUE(r$tope_armado))
  ok("2d  the mark stays while covering, and _hldSoltar() uncovers and drops it", isTRUE(r$marca_sigue) && isTRUE(r$soltar_quita))
  ok("2e  _hldSoltar() twice is harmless", isTRUE(r$soltar_dos))
  ok("2f  a cold start (57 s from click to app page) still covers", isTRUE(r$frio))
  ok("2g  a mark older than 3 min, from the future, or unreadable: dropped; the page is covered anyway (PERF14)",
     isTRUE(r$vieja) && isTRUE(r$futura) && isTRUE(r$rota))
  ok("2h  the sign-in page (also the login after signing out) drops the mark and never covers", isTRUE(r$login))
  ok("2i  the app page without a mark: covered from the first frame too (PERF14), cap armed", isTRUE(r$sin_marca))
  ok("2j  sessionStorage that throws: nothing breaks; covered, and _hldSoltar() uncovers", isTRUE(r$ss_falla))
  ok("2k  no sessionStorage at all: nothing breaks; covered, and _hldSoltar() uncovers", isTRUE(r$ss_ninguno))
  ok("2l  loaded twice on one page: the second load does nothing (no second cover, no second cap)", isTRUE(r$una_vez))
}

# ── 4. VEL-CONEXION: the app page with Shiny never connected ──────────────────
# Luis, prod 2026-12-17 23:52 UTC: the app page started, the Wi-Fi dropped,
# and the socket reached the server ~189 s later; at 120 s the cover went and
# left an empty app. Here the whole file runs (DOM ready, section 5d) on a
# fake page: jQuery's .on, Shiny's handlers, isConnected() always true (Shiny
# 1.11: only !!$socket, true for a socket that never opens -- Chrome showed it)
# with the socket's readyState saying the truth, timers that
# the test runs by hand, fetch, navigator.onLine, location.reload and the
# window's 'online' event. The dictionary is empty, so hdT() shows the key.
correr_node_app <- function(lineas) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "var vm = require('vm'), fs = require('fs');",
    sprintf("var CODIGO = fs.readFileSync(%s, 'utf8');", jsonlite::toJSON(ruta_js, auto_unbox = TRUE)),
    "function app(o) {",
    "  o = o || {};",
    "  var P = { t: 1000, conectado: !!o.conectado, recargas: 0, fetches: 0, timers: [], ints: [], jq: {}, win_ev: {}, els: {} };",
    "  var m = new Map(Object.entries(o.ss || {}));",
    "  var ss = { getItem: function (k) { return m.has(k) ? m.get(k) : null; }, setItem: function (k, v) { m.set(k, String(v)); },",
    "             removeItem: function (k) { m.delete(k); } };",
    "  function el(id) { var c = {}; return { id: id, style: {}, children: [], textContent: '', innerHTML: '',",
    "    classList: { add: function (x) { c[x] = 1; }, remove: function (x) { delete c[x]; }, contains: function (x) { return !!c[x]; } },",
    "    appendChild: function () {} }; }",
    "  ['hld-msg', 'hld-msgsub', 'hld-bar', 'hld-pct'].forEach(function (k) { P.els[k] = el(k); });",
    "  var doc = { readyState: 'complete', visibilityState: 'visible', addEventListener: function () {}, dispatchEvent: function () {},",
    "    currentScript: { getAttribute: function (a) { return a === 'data-pagina' ? 'app' : null; } },",
    "    documentElement: el('html'), head: { appendChild: function () {} },",
    "    body: { appendChild: function (e) { if (e.id) P.els[e.id] = e; } },",
    "    createElement: function () { return el(''); },",
    "    getElementById: function (k) { return P.els[k] || null; },",
    "    querySelector: function () { return null; }, querySelectorAll: function () { return []; } };",
    # Shiny 1.11: isConnected() is only !!$socket (true for a socket that never opens); connected = the socket OPEN
    "  var Shiny = { addCustomMessageHandler: function () {}, shinyapp: { isConnected: function () { return true; },",
    "    get $socket() { return { readyState: P.conectado ? 1 : 0 }; } } };",
    "  var win = { sessionStorage: ss, HD_I18N: {}, Shiny: Shiny,",
    "    jQuery: function () { return { on: function (ev, f) { (P.jq[ev] = P.jq[ev] || []).push(f); } }; },",
    "    location: { href: 'https://x/', reload: function () { P.recargas++; } },",
    "    navigator: { onLine: o.onLine !== false },",
    "    fetch: function () { P.fetches++; return { then: function (bien, mal) { if (o.servidor) bien({ ok: true }); else mal(new Error('red')); } }; },",
    "    addEventListener: function (ev, f) { (P.win_ev[ev] = P.win_ev[ev] || []).push(f); } };",
    "  var sb = { window: win, document: doc, Shiny: Shiny, JSON: JSON, Math: Math, Number: Number, String: String,",
    "    console: { error: function () {} }, Event: function (n) { this.type = n; },",
    "    Date: { now: function () { return P.t; } },",
    "    getComputedStyle: function () { return { display: 'block' }; }, requestAnimationFrame: function (f) { f(); },",
    # a short timeout (the message fade, a look soon) runs at once; a long one (the 120 s cap) waits for the test
    "    setTimeout: function (f, ms) { if (ms <= 2000) f(); else P.timers.push({ f: f, ms: ms }); },",
    "    setInterval: function (f, ms) { P.ints.push({ f: f, ms: ms, vivo: true }); return P.ints.length; },",
    "    clearInterval: function (id) { if (id && P.ints[id - 1]) P.ints[id - 1].vivo = false; } };",
    "  vm.runInNewContext(CODIGO, sb);",
    "  P.win = win; P.ss = m; P.H = win._hld;",
    "  P.tope = function () { P.t = 1000 + 120000; P.timers.filter(function (x) { return x.ms === 120000; }).forEach(function (x) { x.f(); }); };",
    "  P.cada = function (ms) { P.ints.filter(function (x) { return x.vivo && x.ms === ms; }).forEach(function (x) { x.f(); }); };",
    "  P.vivo = function (ms) { return P.ints.some(function (x) { return x.vivo && x.ms === ms; }); };",
    "  P.jqDisparar = function (ev) { (P.jq[ev] || []).forEach(function (f) { f({}); }); };",
    "  P.online = function () { (P.win_ev.online || []).forEach(function (f) { f({}); }); };",
    "  P.cubierta = function () { var ov = P.els['hopdesk-loading']; return !!ov && !ov.classList.contains('hld-fadeout'); };",
    "  P.titulo = function () { return P.els['hld-msg'].textContent; };",
    "  P.detalle = function () { return P.els['hld-msgsub'].textContent; };",
    "  return P;",
    "}",
    lineas), js)
  jsonlite::fromJSON(paste(system2(node, js, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
}

if (nzchar(node)) {
  r <- correr_node_app(c(
    "var r = {}, p;",
    # a: never connected, the 120 s cap: the cover stays and says so, nothing decided
    "p = app(); p.tope();",
    "r.a = { cubre: p.cubierta(), titulo: p.titulo(), detalle: p.detalle(), motivo: p.H.salida.motivo || null,",
    "        sin: !!p.H.salida.sinConexionAt, reintento: p.vivo(15000), mensajes: p.vivo(11000), recargas: p.recargas };",
    # a2: the watcher (every 250 ms) reaches the same verdict on its own
    "p = app(); p.t = 121000; p.cada(250);",
    "r.a2 = { cubre: p.cubierta(), sin: !!p.H.salida.sinConexionAt, motivo: p.H.salida.motivo || null };",
    # b: the server answers the look: one reload, counted
    "p = app({ servidor: true }); p.tope(); p.cada(15000);",
    "r.b = { recargas: p.recargas, cuenta: p.ss.get('hld-reintentos'), fetches: p.fetches };",
    # c: already 3 reloads in a row: no 4th; it says what to do and stops asking
    "p = app({ servidor: true, ss: { 'hld-reintentos': '3' } }); p.tope(); p.cada(15000);",
    "r.c = { recargas: p.recargas, detalle: p.detalle(), reintento: p.vivo(15000), cubre: p.cubierta() };",
    # d: no network: no request, no reload
    "p = app({ servidor: true, onLine: false }); p.tope(); p.cada(15000);",
    "r.d = { fetches: p.fetches, recargas: p.recargas };",
    # e: the server does not answer: no reload, it keeps asking
    "p = app({ servidor: false }); p.tope(); p.cada(15000);",
    "r.e = { fetches: p.fetches, recargas: p.recargas, reintento: p.vivo(15000) };",
    # f: the network comes back (online) before Shiny connects, even before the cap: reload
    "p = app(); p.t = 85000; p.online();",
    "r.f = { recargas: p.recargas, cuenta: p.ss.get('hld-reintentos') };",
    # g: connected: 'online' does nothing, the count is dropped
    "p = app({ ss: { 'hld-reintentos': '2' } }); p.jqDisparar('shiny:connected'); p.online();",
    "r.g = { recargas: p.recargas, cuenta: p.ss.has('hld-reintentos'), cx: p.H.salida.conectadoAt };",
    # h: a late connection after the notice: messages again, retries off, its own 120 s
    "p = app(); p.tope(); p.t = 190000; p.jqDisparar('shiny:connected');",
    "r.h = { reintento: p.vivo(15000), mensajes: p.vivo(11000), cubre: p.cubierta(), cx: p.H.salida.conectadoAt };",
    "p.t = 309999; p.cada(250); r.h.antes = p.cubierta();",
    "p.t = 310000; p.cada(250); r.h.tope = !p.cubierta() && p.H.salida.motivo === 'tope';",
    # i: connected normally: the cap lets the page go as before
    "p = app({ conectado: true }); p.tope();",
    "r.i = { cubre: p.cubierta(), soltada: p.H.salida.soltada || null, sin: !!p.H.salida.sinConexionAt };",
    "console.log(JSON.stringify(r));"))
  ok("4a  never connected, at the 120 s cap: the cover stays and says «sin conexión», nothing decided, it keeps asking",
     isTRUE(r$a$cubre) && identical(r$a$titulo, "cuentas.carga.sin_conexion.titulo") &&
       identical(r$a$detalle, "cuentas.carga.sin_conexion.detalle") && is.null(r$a$motivo) && isTRUE(r$a$sin) &&
       isTRUE(r$a$reintento) && identical(r$a$mensajes, FALSE) && identical(r$a$recargas, 0L))
  ok("4a2 ... the 250 ms watcher reaches the same verdict on its own", isTRUE(r$a2$cubre) && isTRUE(r$a2$sin) && is.null(r$a2$motivo))
  ok("4b  the server answers the look (every 15 s): the page reloads once, counted", identical(r$b$recargas, 1L) &&
       identical(r$b$cuenta, "1") && identical(r$b$fetches, 1L))
  ok("4c  after 3 reloads in a row: no 4th; it says to check the network and reload, and stops asking (no loop)",
     identical(r$c$recargas, 0L) && identical(r$c$detalle, "cuentas.carga.sin_conexion.agotado") &&
       identical(r$c$reintento, FALSE) && isTRUE(r$c$cubre))
  ok("4d  no network (navigator.onLine false): no request, no reload", identical(r$d$fetches, 0L) && identical(r$d$recargas, 0L))
  ok("4e  the server does not answer: no reload, it keeps asking", identical(r$e$fetches, 1L) && identical(r$e$recargas, 0L) &&
       isTRUE(r$e$reintento))
  ok("4f  the network comes back ('online') before Shiny connects, even before the cap: the page reloads",
     identical(r$f$recargas, 1L) && identical(r$f$cuenta, "1"))
  ok("4g  once connected: 'online' reloads nothing and the count is dropped",
     identical(r$g$recargas, 0L) && identical(r$g$cuenta, FALSE) && !is.null(r$g$cx))
  ok("4h  a late connection after the notice: the loading messages again, retries off, cover up; it goes at its own 120 s",
     identical(r$h$reintento, FALSE) && isTRUE(r$h$mensajes) && isTRUE(r$h$cubre) && isTRUE(r$h$antes) && isTRUE(r$h$tope))
  ok("4i  connected normally: the cap lets the page go as before (soltada = tope), no notice",
     identical(r$i$cubre, FALSE) && identical(r$i$soltada, "tope") && identical(r$i$sin, FALSE))
}

# ── 3. The wiring (text) ───────────────────────────────────────────────────────
ok("3a  no fixed 30 s timer is left: 30000 appears only as the cap",
   lengths(regmatches(js_txt, gregexpr("\\b30000\\b", js_txt))) == 1L && grepl("TOPE: 30000", js_txt, fixed = TRUE))
ok("3b  the 100 % starts the watcher (and stamps the time once)",
   grepl("if \\(!H\\.salida\\.pct100At\\) H\\.salida\\.pct100At = Date\\.now\\(\\);\\s*_vigilarSalida\\(\\);", js_txt))
ok("3c  the theme is heard on shiny:message, never with a second hdTema handler (it would replace the theme's own)",
   grepl("on('shiny:message'", js_txt, fixed = TRUE) && grepl("c.hdTema", js_txt, fixed = TRUE) &&
     !grepl("addCustomMessageHandler\\(\\s*['\"]hdTema", js_txt))
ok("3d2 the watcher reads the menu: every a[data-value] of the navbar, by its computed style (T88-1c)",
   grepl("H.salida.menuListo = window.hldSalida.menuListo(", js_txt, fixed = TRUE) &&
     grepl("document.querySelectorAll('.navbar a[data-value]')", js_txt, fixed = TRUE))
ok("3d  busy and idle come from Shiny's own events",
   grepl("on('shiny:busy'", js_txt, fixed = TRUE) && grepl("on('shiny:idle'", js_txt, fixed = TRUE))
ok("3e  the open tab: the outermost active pane, nothing recalculating, something drawn",
   grepl("closest('.tab-pane')", js_txt, fixed = TRUE) && grepl(".shiny-output-recalculating", js_txt, fixed = TRUE) &&
     grepl("querySelectorAll('.shiny-bound-output')", js_txt, fixed = TRUE))
# Chrome (T88-1b): Panorama's hidden "Publicar" outputs keep .recalculating
# forever; counted, the overlay could only ever leave by its cap.
# ... and not by offsetParent: Panorama's outputs are display:contents and have
# none while showing (the overlay then never saw a drawn output).
ok("3e2 a hidden output (display:none up to the tab) does not count, either way; display:contents does",
   grepl("for (var r = 0; r < rec.length; r++) if (!_oculto(rec[r], pane)) return false;", js_txt, fixed = TRUE) &&
     grepl("if (!_oculto(outs[j], pane) && (outs[j].children.length", js_txt, fixed = TRUE) &&
     grepl("if (getComputedStyle(h).display === 'none') return true;", js_txt, fixed = TRUE) &&
     !grepl("_visible(", js_txt, fixed = TRUE))
ok("3f  every sessionStorage touch is inside a try (6 of them: the mark's 3 and VEL-CONEXION's reload count, 3)",
   lengths(regmatches(js_txt, gregexpr("try \\{ (v = JSON\\.parse\\(|return Number\\()?window\\.sessionStorage\\.", js_txt))) == 6L &&
     lengths(regmatches(js_txt, gregexpr("sessionStorage\\.", js_txt))) == 6L)
ok("3g  whatever throws in the DOM-ready part or in the watcher uncovers the page",
   grepl("_iniciar\\(\\);\\s*\\} catch \\(e\\) \\{[^}]*_hldSoltar\\('error'\\)", js_txt) &&
     grepl("_quitar\\(v\\);\\s*\\} catch \\(e\\) \\{[^}]*_hldSoltar\\('error'\\)", js_txt))
ok("3h  the click sets the mark; a failed sign-in drops it",
   grepl("H.ov.style.display = 'flex';\\s*window\\.hldMarca\\.poner\\(8, Date\\.now\\(\\)\\);", js_txt) &&
     grepl("_hideForRetry() {", js_txt, fixed = TRUE) && grepl("window.hldMarca.borrar();   /* a failed sign-in", js_txt, fixed = TRUE))
ok("3i  once gone, showOverlay and loadingProgress never bring the overlay back on that page",
   lengths(regmatches(js_txt, gregexpr("if \\(H\\.salida\\.motivo\\) return;", js_txt))) == 2L)
ok("3j  the app page watches from the start (the 120 s cap even without the 100 %)",
   grepl("if (_esApp) _vigilarSalida();", js_txt, fixed = TRUE))
# Shiny 1.11 throws "handler must be a function that takes one argument" at
# registration: on the app page that uncovered it at once (Chrome, T88-1b),
# and on the sign-in page it had left loadingProgress and calFadeNow unset.
manejadores <- regmatches(js_txt, gregexpr("addCustomMessageHandler\\(\\s*'[^']+'\\s*,\\s*function\\s*\\([^)]*\\)", js_txt))[[1]]
ok(sprintf("3k  every Shiny message handler takes exactly one argument (%d handlers)", length(manejadores)),
   length(manejadores) == 3L && all(grepl("function\\s*\\(\\s*[A-Za-z_$][A-Za-z0-9_$]*\\s*\\)$", manejadores)))
# VEL-CONEXION: a browser that keeps overlay_init.js v=12 / hd_diagnostico.js
# v=5 in its cache never sees the notice nor sends conexion=. Every load in
# app.R asks for at least v=13 / v=6.
app_txt <- readLines("app.R", warn = FALSE)
v_de <- function(js) as.integer(sub(sprintf('.*%s\\?v=([0-9]+)".*', gsub(".", "\\.", js, fixed = TRUE)), "\\1",
                                    grep(sprintf('src = "%s?v=', js), app_txt, value = TRUE, fixed = TRUE)))
ok("3l  app.R asks for overlay_init.js v>=13 and hd_diagnostico.js v>=6 everywhere (VEL-CONEXION, past the cache)",
   length(v_de("overlay_init.js")) == 2L && all(v_de("overlay_init.js") >= 13L) &&
     length(v_de("hd_diagnostico.js")) == 2L && all(v_de("hd_diagnostico.js") >= 6L))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
