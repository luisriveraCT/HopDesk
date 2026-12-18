// tests/helpers/vel_tiempo_node.js  (VEL-TIEMPO)
// The browser side of www/hd_diagnostico.js (section T) in node's vm, with a
// fake DOM, a fake clock and a fake sessionStorage. Prints one JSON object
// for tests/test_vel_tiempo.R.  Usage: node vel_tiempo_node.js <hd_diagnostico.js>
const fs = require('fs'), vm = require('vm');
const src = fs.readFileSync(process.argv[2], 'utf8');
const r = {};

function almacen() {
  const m = {};
  return { m, getItem: (k) => (k in m ? m[k] : null), setItem: (k, v) => { m[k] = String(v); }, removeItem: (k) => { delete m[k]; } };
}
function clases(l) { const s = new Set(l); return { contains: (c) => s.has(c), add: (c) => s.add(c), remove: (c) => s.delete(c) }; }

// Loads the file as the given page; returns its window.
const relojes = { n: 0, vivos: {}, limpiados: [] };   // every setInterval of every load, and every clearInterval
function cargar(pagina, extra) {
  const listeners = {};
  const document = {
    currentScript: pagina ? { getAttribute: () => pagina } : null,
    addEventListener: (t, f) => { listeners[t] = f; },
    elementsFromPoint: () => [], querySelector: () => null, querySelectorAll: () => [],
    documentElement: { classList: clases([]) }
  };
  const window = Object.assign({ addEventListener: () => {}, sessionStorage: almacen() }, extra || {});
  const sb = { window, document, setTimeout: () => 0,
               setInterval: (f, ms) => { const id = ++relojes.n; relojes.vivos[id] = ms; return id; },
               clearInterval: (id) => { relojes.limpiados.push(id); delete relojes.vivos[id]; },
               MutationObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
               Date, String, Array, Math, JSON, isFinite, console };
  vm.runInNewContext(src, sb);
  return { window, document, listeners };
}

// ── E: the sign-in page ─────────────────────────────────────────────────────
{
  const w = cargar('entrada');
  r.e0_sin_diag = w.window.hdDiag === undefined && w.window.hdTiempo === undefined;   // only the marks, nothing else
  r.e0_un_listener = Object.keys(w.listeners).join(',');
}
{
  // hdTiempoEntrada with injected doc/clock/storage, through the app page's export.
  const app = cargar('app').window;
  const st = almacen();
  let ahora = 1000000, frames = [];
  const boton = { getBoundingClientRect: () => ({ width: 80, height: 30 }) };
  const listeners = {};
  const doc = { querySelector: () => boton, documentElement: {}, addEventListener: (t, f) => { listeners[t] = f; } };
  const m = app.hdTiempo.entrada({ reloj: { origen: 997000, ahora: () => ahora }, doc, almacen: st, raf: (f) => frames.push(f) });
  ahora = 998200; frames.forEach((f) => f());           // b: the frame that shows the button
  ahora = 1004200;
  listeners.click({ target: { closest: () => boton } });  // c
  const v = JSON.parse(st.m['hd-tiempo']);
  r.e1 = v; r.e1_claves = Object.keys(v).sort().join(',');
  listeners.click({ target: { closest: () => null } });   // a click elsewhere changes nothing
  r.e2_igual = st.m['hd-tiempo'] === JSON.stringify(v);
  ahora = 1009000; listeners.click({ target: { closest: () => boton } });   // a retry after a failed sign-in
  r.e3_c = JSON.parse(st.m['hd-tiempo']).c;

  // ── L: reading the marks on the app page ──────────────────────────────────
  const L = app.hdTiempo.leer;
  r.l1 = L(st, 1009000 + 30000); r.l1_borrada = !('hd-tiempo' in st.m);
  st.setItem('hd-tiempo', JSON.stringify({ a: 1, b: 2, c: 3 }));
  r.l2_vieja = L(st, 3 + 600001); r.l2_borrada = !('hd-tiempo' in st.m);
  st.setItem('hd-tiempo', '{malo');
  r.l3_mala = L(st, 10);
  st.setItem('hd-tiempo', JSON.stringify({ a: 5, b: 9, c: 4 }));
  r.l4_desorden = L(st, 10);
  st.setItem('hd-tiempo', JSON.stringify({ a: 1, b: 'x', c: 3 }));
  r.l5_b_mala = L(st, 10);
}

// ── A: the app page ─────────────────────────────────────────────────────────
function pagina(conMarcas, conReloj, conectado) {
  const s = { menu: false, overlay: true, fade: false, datos: false, recalc: false, busy: false, entrando: false };
  const html = { classList: { contains: (c) => (c === 'shiny-busy' && s.busy) || (c === 'hld-entrando' && s.entrando) } };
  const root = { parentElement: null, closest: () => null };
  const navbar = { classList: clases(['navbar']), parentElement: root };
  const link = { classList: clases([]), parentElement: navbar };
  const pane = { parentElement: root, querySelector: () => (s.datos ? clima : null) };
  const clima = { parentElement: pane };
  const rec = { parentElement: pane };
  const ov = { classList: { contains: (c) => c === 'hld-fadeout' && s.fade } };
  const doc = {
    visibilityState: 'visible',
    documentElement: html,
    getElementById: (id) => (id === 'hopdesk-loading' && s.overlay ? ov : null),
    querySelectorAll: (sel) => sel.indexOf('.navbar a') === 0 ? (s.menu ? [link] : []) :
                               sel.indexOf('.tab-pane.active') === 0 ? [pane] :
                               sel.indexOf('.recalculating') === 0 ? (s.recalc ? [rec] : []) : []
  };
  const st = almacen();
  const A = 2000000;
  if (conMarcas) st.setItem('hd-tiempo', JSON.stringify({ a: A - 22000, b: A - 20000, c: A - 14000 }));
  const enviados = [], socket = { fns: [], quitado: false, readyState: 1,
    addEventListener: (t, f) => socket.fns.push(f), removeEventListener: () => { socket.quitado = true; } };
  const app = cargar('app', { Shiny: { shinyapp: { $socket: socket } } }).window;
  let ahora = A + 100;
  const t = app.hdTiempo.app((ev) => enviados.push(ev), conectado || (() => true),
    { reloj: { origen: A, ahora: () => ahora }, doc, almacen: st, sin_reloj: !conReloj,
      estilo: () => ({ display: 'block', visibility: 'visible' }) });
  const ir = (ms) => { ahora = A + ms; t.paso(); };
  const msg = (n) => socket.fns.forEach((f) => f({ data: 'x'.repeat(n) }));
  return { s, t, ir, msg, enviados, socket, st, doc };
}
{
  const p = pagina(true);
  p.ir(500);
  r.a1_avance = p.enviados.length === 1 && p.enviados[0].fase === 'avance' && p.enviados[0].app === null;
  r.a1_marcas_borradas = !('hd-tiempo' in p.st.m);
  p.msg(400 * 1024);
  p.s.menu = true; p.ir(20000);                            // overlay still covering: no d
  r.a2_sin_d = p.t.d === null;
  p.s.overlay = true; p.s.fade = true; p.ir(26000);        // overlay gone: d
  r.a2_d = p.t.d === 2026000 && p.enviados.length === 2 && p.enviados[1].fase === 'avance';
  p.s.recalc = true; p.ir(30000);
  p.msg(600 * 1024);
  p.s.datos = true; p.ir(83000);                           // e, with ~1000 kb received
  p.s.recalc = false; p.ir(90000);                         // quiet from 90 s ...
  p.msg(1024 * 1024);                                      // (after the quiet started: not in kb_quieta)
  p.ir(91000);
  r.a3_sin_f = p.t.f === null && p.enviados.length === 2;  // ... 1 s is not enough
  p.ir(91600);
  const f = p.enviados[p.enviados.length - 1];
  r.a4 = f;
  r.a4_claves = Object.keys(f).sort().join(',');
  r.a5_socket_soltado = p.socket.quitado;
  p.ir(95000);
  r.a6_una_vez = p.enviados.length === 3;
  r.a4_conexion = f.conexion;                              // VEL-CONEXION: connected at the first look, 0.5 s
}
// VEL-CONEXION: Shiny connects 189.3 s after the app page started (Luis,
// prod 2026-12-17 23:52 UTC: the Wi-Fi had dropped). Nothing goes before;
// the first progress, at the connection, says conexion=189.3.
{
  let cx = false;
  const p = pagina(true, false, () => cx);
  p.ir(60000); p.ir(150000);
  r.x1_nada = p.t.cx === null && p.enviados.length === 0;
  cx = true; p.ir(189300);
  r.x1_conexion = p.enviados.length ? p.enviados[0].conexion : 'sin evento';
  p.ir(200000);
  r.x1_fija = p.t.evento('avance').conexion;
}
// VEL-CONEXION, Chrome: Shiny 1.11's isConnected() is only !!$socket, so it
// says true for a socket stuck in CONNECTING. No mark until it is OPEN.
{
  const p = pagina(true, false, () => true);
  p.socket.readyState = 0;
  p.ir(500); p.ir(150000);
  r.x4_sin_marca = p.t.cx === null;
  p.socket.readyState = 1; p.ir(189300);
  r.x4_conexion = p.t.evento('avance').conexion;
}
{
  // Busy again before 1.5 s of quiet: the quiet starts over.
  const p = pagina(true);
  p.ir(500); p.s.menu = true; p.s.overlay = false; p.s.busy = true; p.ir(10000);   // d, but busy
  p.s.datos = true; p.ir(11000);
  p.s.busy = false; p.ir(12000); p.ir(13000);                // quiet from 12 s, 1 s so far
  p.s.busy = true; p.ir(13200);                              // busy again: starts over
  p.s.busy = false; p.ir(13400); p.ir(14000);
  r.b1_antes = p.t.f;                                        // 0.6 s of the new quiet: not yet
  p.ir(14950);
  r.b1_f = p.t.f;                                            // 13.4 s: the start of the quiet that lasted
}
{
  // No sign-in marks: from the app page's start; 5 minutes without data -> final with nulls.
  const p = pagina(false);
  p.ir(500); p.s.menu = true; p.s.overlay = false; p.ir(40000);
  p.ir(299000);
  r.c1_sigue = p.enviados.length === 2;
  p.ir(300000);
  r.c2 = p.enviados[p.enviados.length - 1];
}
{
  // The 250 ms poll STOPS: once the line goes, and at 5 min with "nunca".
  const p = pagina(true, true);
  const id = p.t.reloj;
  r.r0_vivo = typeof id === 'number' && relojes.vivos[id] === 250;
  p.ir(500); p.s.menu = true; p.s.overlay = false; p.s.datos = true; p.ir(5000); p.ir(7000);
  r.r1_parado = p.t.final && p.t.reloj === null && relojes.limpiados.indexOf(id) >= 0 && !(id in relojes.vivos);
  const q = pagina(false, true);
  const id2 = q.t.reloj;
  q.ir(500); q.ir(299000);
  r.r2_vivo_antes = id2 in relojes.vivos;
  q.ir(300000);
  r.r2_parado = q.t.final && relojes.limpiados.indexOf(id2) >= 0 && !(id2 in relojes.vivos);
}
{
  // Hidden for a moment, then visible again: still oculta.
  const p = pagina(true);
  p.ir(500); p.doc.visibilityState = 'hidden'; p.ir(1000); p.doc.visibilityState = 'visible';
  p.s.menu = true; p.s.overlay = false; p.s.datos = true; p.ir(5000); p.ir(7000);
  r.o1_oculta = p.enviados[p.enviados.length - 1].oculta === true;
}
{
  // PERF14: before the DOM is ready there is no overlay yet, but html.hld-entrando
  // (overlay_init.js §0c) already hides the page: d must wait for the class to go
  const p = pagina(true);
  p.s.overlay = false; p.s.entrando = true; p.s.menu = true; p.ir(5000);
  r.e1_tapada_sin_d = p.t.d === null;
  p.s.entrando = false; p.ir(6000);
  r.e1_d = p.t.d === 2006000;
}
console.log(JSON.stringify(r));
