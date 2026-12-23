// tests/helpers/perf18_node.js -- PERF18, run by tests/test_perf18_pestana_oculta.R
// The browser side with the tab hidden, in node's vm with fake pages:
//   T  www/hd_diagnostico.js, section T, WITHOUT its 250 ms poll (sin_reloj):
//      only the events (socket message, tab shown/hidden, the overlay gone)
//      and the timers set from them may mark and send.
//   O  www/overlay_init.js on the app page: the way out decided from Shiny's
//      events, the cover going at once when the tab is hidden, two frames
//      when it shows.
// Clock, timers and frames are fake: the scenarios run them by hand.
// Usage: node perf18_node.js <hd_diagnostico.js> <overlay_init.js>  -> JSON
const fs = require('fs'), vm = require('vm');
const srcT = fs.readFileSync(process.argv[2], 'utf8'), srcO = fs.readFileSync(process.argv[3], 'utf8');
const r = {};

// ── T ────────────────────────────────────────────────────────────────────────
// The app page's hd_diagnostico.js, loaded once for its export (window.hdTiempo).
const W = {};
{
  const document = { currentScript: { getAttribute: () => 'app' }, addEventListener: () => {}, querySelector: () => null,
                     querySelectorAll: () => [], documentElement: { classList: { contains: () => false } } };
  Object.assign(W, { addEventListener: () => {}, sessionStorage: { getItem: () => null, setItem: () => {}, removeItem: () => {} } });
  vm.runInNewContext(srcT, { window: W, document, setTimeout: () => 0, setInterval: () => 0, clearInterval: () => {},
                             MutationObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
                             Date, String, Array, Math, JSON, isFinite, console });
}
function almacen() {
  const m = {};
  return { m, getItem: (k) => (k in m ? m[k] : null), setItem: (k, v) => { m[k] = String(v); }, removeItem: (k) => { delete m[k]; } };
}
// One app page: s = what the page shows; the clock, the timers set from events
// (programar/cancelar) and the frames (raf) move only by hand.
function pagina(o) {
  o = o || {};
  const A = 2000000;
  const s = { menu: false, cubierta: true, datos: false, recalc: false, busy: false };
  const html = { classList: { contains: (c) => (c === 'shiny-busy' && s.busy) || (c === 'hld-entrando' && s.cubierta) } };
  const root = { parentElement: null, closest: () => null };
  const navbar = { classList: { contains: (c) => c === 'navbar' }, parentElement: root };
  const link = { classList: { contains: () => false }, parentElement: navbar };
  const clima = { parentElement: null };
  const pane = { parentElement: root, querySelector: () => (s.datos ? clima : null) };
  clima.parentElement = pane;
  const rec = { parentElement: pane };
  const oyentes = {}, quitados = [];
  const doc = {
    visibilityState: o.oculta ? 'hidden' : 'visible',
    documentElement: html,
    getElementById: () => null,   // the overlay element is not needed: html.hld-entrando is the cover
    querySelectorAll: (sel) => sel.indexOf('.navbar a') === 0 ? (s.menu ? [link] : []) :
                               sel.indexOf('.tab-pane.active') === 0 ? [pane] :
                               sel.indexOf('.recalculating') === 0 ? (s.recalc ? [rec] : []) : [],
    addEventListener: (t, f) => { oyentes[t] = f; },
    removeEventListener: (t, f) => { if (oyentes[t] === f) { quitados.push(t); delete oyentes[t]; } }
  };
  const st = almacen();
  st.setItem('hd-tiempo', JSON.stringify({ a: A - 6000, b: A - 5000, c: A - 2300 }));   // c = the click
  const socket = { fns: [], quitado: false,
    addEventListener: (t, f) => socket.fns.push(f), removeEventListener: () => { socket.quitado = true; } };
  W.Shiny = { shinyapp: { $socket: socket } };
  W._hld = { salida: {} };
  const reloj = { t: A + 100 };
  const timers = [], cancelados = [], cuadros = [];
  const enviados = []; let finS = 0;
  const t = W.hdTiempo.app((ev) => enviados.push(ev), () => true, {
    reloj: { origen: A, ahora: () => reloj.t }, doc, almacen: st, sin_reloj: true,
    estilo: () => ({ display: 'block', visibility: s.cubierta ? 'hidden' : 'visible' }),
    raf: (f) => cuadros.push(f),
    programar: (f, ms) => { timers.push({ f, en: reloj.t + ms, ms, id: timers.length + 1 }); return timers.length; },
    cancelar: (id) => { cancelados.push(id); const x = timers[id - 1]; if (x) x.cancelado = true; },
    alFinal: () => { finS++; }
  });
  const p = {
    s, t, doc, oyentes, quitados, socket, enviados, timers, cancelados, A, C: A - 2300,
    finS: () => finS,
    // moves the clock to A + ms, running the timers that came due, in order
    ir: (ms) => {
      for (;;) {
        const x = timers.filter((y) => !y.hecho && !y.cancelado && y.en <= A + ms).sort((a, b) => a.en - b.en)[0];
        if (!x) break;
        reloj.t = x.en; x.hecho = true; x.f();
      }
      reloj.t = A + ms;
    },
    msg: () => socket.fns.forEach((f) => f({ data: 'x'.repeat(100) })),
    ocultar: () => { doc.visibilityState = 'hidden'; if (oyentes.visibilitychange) oyentes.visibilitychange(); },
    mostrar: () => { doc.visibilityState = 'visible'; if (oyentes.visibilitychange) oyentes.visibilitychange(); },
    // the overlay goes (overlay_init.js's _hldSoltar fires 'hld:soltada')
    soltar: (como) => { s.cubierta = false; W._hld.salida = { motivo: 'quitar', soltada: como }; if (oyentes['hld:soltada']) oyentes['hld:soltada'](); },
    cuadro: () => { const l = cuadros.splice(0); l.forEach((f) => f()); },
    finales: () => enviados.filter((e) => e.fase === 'final'),
    ultimo: () => enviados[enviados.length - 1]
  };
  return p;
}
const seg = (ms) => Math.round(ms / 100) / 10;

// Every scenario starts with the poll's first tick (p.t.paso(): the socket
// hooked, the first progress) -- after that, no poll at all.
// T1 -- the prod case (s=7): hidden right after the page starts; the data come
// at 16 s under the cover; the cover goes (hidden: at once) at 30 s; the person
// comes back at 200 s. No 250 ms poll at all.
{
  const p = pagina();
  p.ir(500); p.t.paso(); p.msg();                                       // connected: the first progress
  p.ir(1000); p.ocultar();
  p.ir(16000); p.s.menu = true; p.s.datos = true; p.msg();  // the data, still under the cover
  p.ir(17700);
  r.t1_tapada_sin_marcas = p.t.d === null && p.t.e === null;
  p.ir(30000); p.soltar('directa');                         // the cover goes: d and e at once
  r.t1_d_e = p.t.d === p.A + 30000 && p.t.e === p.A + 30000;
  p.ir(31600);                                              // the late look set from that event: f, the data ready
  r.t1_listo = p.t.f === p.A + 30000 && p.t.listo === p.A + 31600;
  const av = p.ultimo();
  r.t1_avance = av.fase === 'avance' && av.datos === seg(30000 + 2300) && av.quieta === seg(30000 + 2300) &&
                av.oculta === true && av.oculta_s === seg(30600) && av.vuelta === null && av.soltada === 'directa';
  r.t1_s_termina = p.finS() === 1;                          // section S ends with the data ready
  r.t1_sin_final_oculta = p.finales().length === 0;
  p.ir(120000); p.msg(); p.ir(125000);
  r.t1_sigue_esperando = p.finales().length === 0 && !p.t.final;
  p.ir(200000); p.mostrar();                                // back: the first frame shows the data
  r.t1_espera_cuadro = p.finales().length === 0;
  p.ir(200300); p.cuadro();
  const f = p.finales();
  r.t1_final = f.length === 1 && f[0].vuelta === 0.3 && f[0].datos === seg(32300) && f[0].oculta_s === seg(30600) &&
               f[0].oculta === true && f[0].soltada === 'directa';
  r.t1_s_una_vez = p.finS() === 1;
  r.t1_soltado = p.socket.quitado && p.quitados.indexOf('visibilitychange') >= 0 && p.quitados.indexOf('hld:soltada') >= 0;
  p.ir(400000); p.msg(); p.ir(410000);
  r.t1_nada_despues = p.finales().length === 1;
}
// T2 -- hidden and never back: the final at the 5 min limit, without vuelta.
{
  const p = pagina();
  p.ir(500); p.t.paso(); p.msg(); p.ir(1000); p.ocultar();
  p.ir(20000); p.s.menu = true; p.s.datos = true; p.soltar('directa'); p.ir(21600);
  r.t2_avance = p.ultimo().fase === 'avance' && p.finales().length === 0;
  p.ir(299500); p.msg(); p.ir(301200);
  const f = p.finales();
  r.t2_limite = f.length === 1 && f[0].vuelta === null && f[0].oculta === true && f[0].datos === seg(22300);
}
// T3 -- hidden from the start, back at 10 s BEFORE the data: vuelta = from the
// return to the data on screen; the final goes at once (nothing to wait for).
{
  const p = pagina({ oculta: true });
  r.t3_oculta_desde_el_inicio = p.t.oculta === true && p.t.ocultaDesde === p.A + 100;
  p.ir(500); p.t.paso(); p.msg();
  p.ir(10000); p.mostrar();
  p.ir(40000); p.s.menu = true; p.s.datos = true; p.soltar('cuadros');
  p.ir(41600);
  const f = p.finales();
  r.t3_final = f.length === 1 && f[0].vuelta === 30 && f[0].oculta_s === 9.9 && f[0].soltada === 'cuadros';
}
// T4 -- never hidden: no vuelta, oculta_s 0, the final as soon as the data are ready.
{
  const p = pagina();
  p.ir(500); p.t.paso(); p.msg();
  p.ir(20000); p.s.menu = true; p.s.datos = true; p.soltar('cuadros'); p.ir(21600);
  const f = p.finales();
  r.t4_visible = f.length === 1 && f[0].vuelta === null && f[0].oculta === false && f[0].oculta_s === 0 && p.finS() === 1;
}
// T5 -- a second message inside the silence moves the late look (the first
// one is cancelled), and a busy page never gets its f from it.
{
  const p = pagina();
  p.ir(500); p.t.paso(); p.msg();
  const luego1 = p.t.luego;
  p.ir(800); p.msg();
  r.t5_rearmado = p.cancelados.indexOf(luego1) >= 0 && p.t.luego !== luego1;
  p.ir(5000); p.s.menu = true; p.s.datos = true; p.s.busy = true; p.soltar('cuadros');
  p.ir(7000);
  r.t5_ocupada_sin_f = p.t.f === null;
}
// T6 -- hidden only AFTER the data were on screen, back later: vuelta is the
// first frame after the return (the data were there all along).
{
  const p = pagina();
  p.ir(500); p.t.paso(); p.msg();
  p.ir(20000); p.s.menu = true; p.s.datos = true; p.soltar('cuadros');   // e at 20 s, visible
  p.ir(20500); p.ocultar();                                               // hidden inside the 1.5 s
  p.ir(22200);                                                            // the look the hiding set: f, ready
  r.t6_espera = p.finales().length === 0 && p.t.listo !== null;
  p.ir(90000); p.mostrar(); p.ir(90100); p.cuadro();
  const f = p.finales();
  r.t6_final = f.length === 1 && f[0].vuelta === 0.1 && f[0].oculta === true && f[0].datos === seg(22300);
}

// ── O ────────────────────────────────────────────────────────────────────────
function clases() {
  const s = new Set();
  return { add: (c) => s.add(c), remove: (c) => s.delete(c), contains: (c) => s.has(c), _s: s };
}
function elemento(tag) {
  return { tagName: tag, id: '', style: {}, classList: clases(), children: [], textContent: '',
           set innerHTML(v) { this._html = v; }, get innerHTML() { return this._html || ''; } };
}
function app(o) {
  o = o || {};
  const reloj = { t: 1000000 };
  const timeouts = [], intervalos = {}, manejadores = {}, jq = {}, oyentes = {}, eventos = [], cuadros = [];
  let nInt = 0;
  const porId = {}, html = elemento('html'), body = elemento('body');
  body.appendChild = (e) => { if (e.id) porId[e.id] = e; };
  // an open tab with something drawn, and a menu entry showing
  const out = { children: [1], textContent: 'x', parentElement: null };
  const pane = { parentElement: { closest: () => null },
                 querySelectorAll: (sel) => /shiny-bound-output/.test(sel) ? [out] : [] };
  out.parentElement = pane;
  const navbar = { classList: { contains: (c) => c === 'navbar' }, parentElement: null };
  const link = { classList: { contains: () => false }, parentElement: navbar };
  const doc = {
    readyState: 'complete', visibilityState: o.oculta ? 'hidden' : 'visible',
    documentElement: html, body,
    head: { appendChild: (e) => { if (e.id) porId[e.id] = e; } },
    currentScript: { getAttribute: (a) => (a === 'data-pagina' ? 'app' : null) },
    createElement: (t) => elemento(t),
    getElementById: (id) => porId[id] || null,
    querySelector: () => null,
    querySelectorAll: (sel) => sel.indexOf('.tab-pane.active') === 0 ? [pane] : sel.indexOf('.navbar a') === 0 ? [link] : [],
    addEventListener: (t, f) => { (oyentes[t] = oyentes[t] || []).push(f); },
    dispatchEvent: (e) => { eventos.push(e.type); }
  };
  const win = { sessionStorage: almacen(), jQuery: () => ({ on: (ev, f) => { jq[ev] = f; } }) };
  const sb = {
    window: win, document: doc, JSON, Math, Number, String, console: { error: () => {} },
    Date: { now: () => reloj.t },
    Event: function (type) { this.type = type; },
    setTimeout: (f, ms) => { timeouts.push({ f, en: reloj.t + ms, ms }); return timeouts.length; },
    setInterval: (f, ms) => { nInt++; intervalos[nInt] = f; return nInt; },
    clearInterval: (id) => { delete intervalos[id]; },
    requestAnimationFrame: (f) => { cuadros.push(f); },
    getComputedStyle: () => ({ display: 'block' }),
    MutationObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
    Shiny: { addCustomMessageHandler: (n, f) => { manejadores[n] = f; },
             shinyapp: { isConnected: () => true, $socket: { readyState: 1 } } }   // VEL-CONEXION: a connected session (socket OPEN: the cap lets go)
  };
  vm.runInNewContext(srcO, sb);
  const p = {
    doc, html, reloj, timeouts, eventos, cuadros, manejadores, jq,
    H: () => win._hld,
    cubierta: () => html.classList.contains('hld-entrando'),
    fuera: () => { const v = porId['hopdesk-loading']; return !!v && v.classList.contains('hld-fadeout'); },
    // the server: theme, 100 %, Shiny idle -- everything the way out waits for
    listo: () => {
      jq['shiny:message']({ message: { custom: { hdTema: {} } } });
      manejadores.loadingProgress({ pct: 100 });
      jq['shiny:idle']();
    },
    // the clock to +ms, running ONLY the timeouts that came due (never the 250 ms watcher)
    avanzar: (ms) => {
      reloj.t += ms;
      timeouts.filter((x) => !x.hecho && x.en <= reloj.t).forEach((x) => { x.hecho = true; x.f(); });
    },
    vigilar: () => Object.keys(intervalos).forEach((k) => intervalos[k] && intervalos[k]()),
    cuadro: () => { const l = cuadros.splice(0); l.forEach((f) => f()); },
    visibilidad: (v) => { doc.visibilityState = v; (oyentes.visibilitychange || []).forEach((f) => f()); }
  };
  return p;
}
// O1 -- hidden: the way out decided from Shiny's events (the watcher never
// ticks), and the cover goes at once, without frames.
{
  const p = app({ oculta: true });
  r.o1_cubierta = p.cubierta();
  p.listo();
  r.o1_armado = p.timeouts.some((x) => x.ms === 1550) && p.timeouts.some((x) => x.ms === 50);
  p.avanzar(1600);
  const S = p.H().salida;
  r.o1_directa = !p.cubierta() && p.fuera() && S.motivo === 'quitar' && S.soltada === 'directa' && p.cuadros.length === 0;
  r.o1_evento = p.eventos.indexOf('hld:soltada') >= 0;
}
// O2 -- showing: the same decision, then two frames ('cuadros').
{
  const p = app();
  p.listo(); p.avanzar(1600);
  const S = p.H().salida;
  r.o2_espera_cuadros = S.motivo === 'quitar' && !S.soltada && p.cubierta() && p.cuadros.length === 1;
  p.cuadro(); p.cuadro();
  r.o2_cuadros = !p.cubierta() && p.fuera() && p.H().salida.soltada === 'cuadros';
}
// O3 -- decided while showing, hidden before the frames: the cover goes now.
{
  const p = app();
  p.listo(); p.avanzar(1600);
  p.visibilidad('hidden');
  r.o3_al_ocultar = !p.cubierta() && p.H().salida.soltada === 'directa';
  p.cuadro(); p.cuadro();
  r.o3_cuadros_despues = p.H().salida.soltada === 'directa';
}
// O4 -- shown again: one look at once, without the watcher.
{
  const p = app({ oculta: true });
  p.listo();
  p.reloj.t += 1600;                     // the silence is there, no timer has run yet
  r.o4_antes = !p.H().salida.motivo;
  p.visibilidad('visible');
  r.o4_mirada = p.H().salida.motivo === 'quitar' && p.cuadros.length === 1;
}
// O5 -- the 120 s cap, without the 100 %: soltada=tope.
{
  const p = app({ oculta: true });
  p.avanzar(120000);
  const S = p.H().salida;
  r.o5_tope = !p.cubierta() && S.motivo === 'tope_carga' && S.soltada === 'tope';
}
// O6 -- PERF25: a busy/idle pair with nothing in it does NOT start the silence
// over (the server's own timers); the first idle's look lets go at 1.5 s.
{
  const p = app({ oculta: true });
  p.listo(); p.avanzar(1000);                       // 1 s of silence
  p.jq['shiny:busy'](); p.jq['shiny:idle']();       // an empty pair: no content
  p.avanzar(600);                                   // the first idle's look: 1.6 s since the content
  r.o6_vacio_sale = !p.cubierta() && p.H().salida.soltada === 'directa';
}
// O6b -- content inside the silence starts it over: the look waits for 1.5 s more.
{
  const p = app({ oculta: true });
  p.listo(); p.avanzar(1000);                       // 1 s of silence: not enough
  p.jq['shiny:busy']();
  p.jq['shiny:message']({ message: { values: { tabla: '<div></div>' } } });   // content: the silence starts over
  p.jq['shiny:idle']();
  p.avanzar(600);                                   // the first idle's look: only 0.6 s of the new silence
  r.o6_espera = p.cubierta() && !p.H().salida.motivo;
  p.avanzar(1000);                                  // the second idle's look
  r.o6_sale = !p.cubierta() && p.H().salida.soltada === 'directa';
}
console.log(JSON.stringify(r));
