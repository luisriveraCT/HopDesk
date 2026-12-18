// tests/helpers/perf14_overlay_node.js -- PERF14, run by tests/test_perf14_puerta.R
// www/overlay_init.js in node with a small fake page that DOES reach the
// DOM-ready part (the overlay, the button, Shiny's handlers). The sign-in page
// and the app page of one tab share one sessionStorage, as in the browser.
// Clock, setTimeout, setInterval and requestAnimationFrame are fake: the
// scenarios move the clock and run the timers by hand.
// Usage: node perf14_overlay_node.js <path to overlay_init.js>  -> JSON
var vm = require('vm'), fs = require('fs');
var CODIGO = fs.readFileSync(process.argv[2], 'utf8');

function almacen() {
  var m = new Map();
  return { getItem: function (k) { return m.has(k) ? m.get(k) : null; },
           setItem: function (k, v) { m.set(k, String(v)); },
           removeItem: function (k) { m.delete(k); }, _m: m };
}
function clases() {
  var s = new Set();
  return { add: function (c) { s.add(c); }, remove: function (c) { s.delete(c); },
           contains: function (c) { return s.has(c); }, _s: s };
}
function elemento(tag) {
  return { tagName: tag, id: '', style: {}, classList: clases(), children: [], textContent: '',
           set innerHTML(v) { this._html = v; }, get innerHTML() { return this._html || ''; } };
}

// One page of the tab. o.app: the app page (data-pagina="app"); o.ahora: the clock at load.
function pagina(o) {
  var reloj = { t: o.ahora };
  var timeouts = [], intervalos = {}, nInt = 0, manejadores = {}, clics = [];
  var porId = {}, html = elemento('html');
  var boton = o.app ? null : { _hldWired: false, addEventListener: function (ev, f) { if (ev === 'click') clics.push(f); } };
  var body = elemento('body');
  body.appendChild = function (e) { if (e.id) porId[e.id] = e; };
  var doc = {
    readyState: 'complete',   // DOM ready: _iniciar() runs at once
    documentElement: html, body: body,
    head: { appendChild: function (e) { if (e.id) porId[e.id] = e; } },
    currentScript: { getAttribute: function (a) { return a === 'data-pagina' ? (o.app ? 'app' : null) : null; } },
    createElement: function (t) { return elemento(t); },
    getElementById: function (id) { return porId[id] || null; },
    querySelector: function (sel) { return /btn-primary/.test(sel) ? boton : null; },
    querySelectorAll: function () { return []; },
    addEventListener: function () {}
  };
  var win = { sessionStorage: o.ss, jQuery: function () { return { on: function () {} }; } };
  var sb = {
    window: win, document: doc, JSON: JSON, Math: Math, Number: Number, String: String,
    console: { error: function () {} },
    Date: { now: function () { return reloj.t; } },
    setTimeout: function (f, ms) { timeouts.push({ f: f, en: reloj.t + ms, ms: ms }); return timeouts.length; },
    setInterval: function (f, ms) { nInt++; intervalos[nInt] = f; return nInt; },
    clearInterval: function (id) { delete intervalos[id]; },
    requestAnimationFrame: function (f) { f(); },
    getComputedStyle: function () { return { display: 'block' }; },
    MutationObserver: function (f) { this.observe = function () {}; this.disconnect = function () {}; },
    Shiny: { addCustomMessageHandler: function (n, f) { manejadores[n] = f; },
             shinyapp: { isConnected: function () { return true; }, $socket: { readyState: 1 } } }   // VEL-CONEXION: a connected session (socket OPEN: the cap lets go)
  };
  vm.runInNewContext(CODIGO, sb);
  return {
    win: win, html: html, reloj: reloj, manejadores: manejadores, clics: clics, boton: boton,
    H: function () { return win._hld; },
    ov: function () { return porId['hopdesk-loading']; },
    cubierta: function () { return html.classList.contains('hld-entrando'); },
    visible: function () { var v = porId['hopdesk-loading']; return !!v && v.style.display === 'flex' && !v.classList.contains('hld-fadeout'); },
    // moves the clock; runs the timeouts that came due and one tick of each interval
    avanzar: function (ms) {
      reloj.t += ms;
      var listos = timeouts.filter(function (x) { return !x.hecho && x.en <= reloj.t; });
      listos.forEach(function (x) { x.hecho = true; x.f(); });
      Object.keys(intervalos).forEach(function (k) { if (intervalos[k]) intervalos[k](); });
    },
    topes: function () { return timeouts.map(function (x) { return x.ms; }); }
  };
}
function marca(ss) { var v = ss.getItem('hld-entrando'); return v ? JSON.parse(v) : null; }

var r = {}, T = 1000000;

// 1. The sign-in click, then the reload 0.9 s later (s=8 in prod: recarga=0.9 s)
var ss = almacen();
var e = pagina({ app: false, ahora: T, ss: ss });
r.e_sin_cubrir = !e.cubierta() && !e.visible();
e.reloj.t = T + 5000; e.clics[0]();
var m1 = marca(ss);
r.e_clic = e.visible() && e.H().active === true && !!m1 && m1.t === T + 5000 && m1.pct === 8;
var a = pagina({ app: true, ahora: T + 5900, ss: ss });
r.a_cubre = a.cubierta() && a.visible() && a.H().active === true && a.H().cur === 8;
r.a_marca_sigue = !!marca(ss);
r.a_vigila = a.topes().indexOf(120000) >= 0;

// 2. The flicker of 2026-12-10 (s=8): the OLD gate sent showOverlay to the
// sign-in page; the overlay hit its 120 s cap while the user was still typing
// (escribir=212 s). Before PERF14 H.active stayed true and the click did
// nothing: no overlay, no mark, the app page uncovered.
var ss2 = almacen();
var v = pagina({ app: false, ahora: T, ss: ss2 });
v.manejadores.showOverlay({});
r.v_tapa_vieja = v.visible();
v.avanzar(119000); r.v_antes_tope = v.visible();
v.avanzar(2000);
r.v_tope = !v.visible() && v.H().salida.motivo === 'tope' && v.H().active === false;
v.avanzar(90000);                     // still typing; 212 s after the load
v.clics[0]();
var m2 = marca(ss2);
r.v_clic_tras_tope = v.H().active === true && v.visible() && !!m2 && m2.t === v.reloj.t;
var a2 = pagina({ app: true, ahora: v.reloj.t + 900, ss: ss2 });
r.v_app_cubierta = a2.cubierta() && a2.visible();

// 3. An F5 on the app page (no mark): covered from the first frame, the
// overlay from 8 %, the watcher and the 120 s cap armed
var n = pagina({ app: true, ahora: T, ss: almacen() });
r.f5_cubre = n.cubierta() && n.visible() && n.H().cur === 8 && n.topes().indexOf(120000) >= 0;
n.avanzar(121000);
r.f5_tope = !n.cubierta() && !n.visible() && n.H().salida.motivo === 'tope_carga' && n.H().active === false && !marca(n.win.sessionStorage || almacen());

// 4. The bar goes on from the mark, capped at 44 %
var s3 = almacen(); s3.setItem('hld-entrando', JSON.stringify({ t: T - 2000, pct: 30 }));
r.barra_30 = pagina({ app: true, ahora: T, ss: s3 }).H().cur === 30;
var s4 = almacen(); s4.setItem('hld-entrando', JSON.stringify({ t: T - 2000, pct: 80 }));
r.barra_44 = pagina({ app: true, ahora: T, ss: s4 }).H().cur === 44;

// 5. Without sessionStorage at all the app page still covers (the server's
// showOverlay is no longer the only cover)
r.sin_ss = pagina({ app: true, ahora: T, ss: undefined }).cubierta();

console.log(JSON.stringify(r));
