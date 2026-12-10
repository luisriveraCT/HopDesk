// tests/helpers/perf9_salidas_node.js  (PERF9)
// The browser side of www/hd_diagnostico.js (section S) in node's vm, with a
// fake jQuery, a fake clock and Shiny messages written by hand. Prints one
// JSON object for tests/test_perf9_salidas.R.
// Usage: node perf9_salidas_node.js <hd_diagnostico.js>
const fs = require('fs'), vm = require('vm');
const src = fs.readFileSync(process.argv[2], 'utf8');
const r = {};

function clases(l) { const s = new Set(l); return { contains: (c) => s.has(c), add: (c) => s.add(c), remove: (c) => s.delete(c) }; }

// A fake jQuery: $(doc).on('evento.ns', f) / .off('.ns'); trigger(evento, e) calls what is hooked.
function jquery() {
  const h = { fns: [], offs: [] };
  const $ = () => ({
    on: (ev, f) => { h.fns.push({ ev, f }); },
    off: (ns) => { h.offs.push(ns); h.fns = h.fns.filter((x) => !x.ev.endsWith(ns)); }
  });
  h.$ = $;
  h.trigger = (tipo, e) => h.fns.filter((x) => x.ev.split('.')[0] === tipo).forEach((x) => x.f(e));
  h.cuantos = (ns) => h.fns.filter((x) => x.ev.endsWith(ns)).length;
  return h;
}

function cargar(extra) {
  const listeners = {};
  const document = {
    currentScript: { getAttribute: () => 'app' },
    addEventListener: (t, f) => { listeners[t] = f; },
    elementsFromPoint: () => [], querySelector: () => null, querySelectorAll: () => [],
    documentElement: { classList: clases([]) }
  };
  const window = Object.assign({ addEventListener: () => {}, sessionStorage: { getItem: () => null, setItem: () => {}, removeItem: () => {} } }, extra || {});
  const sb = { window, document, setTimeout: () => 0, setInterval: () => 1, clearInterval: () => {},
               MutationObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
               Date, String, Array, Math, JSON, Object, isFinite, console };
  vm.runInNewContext(src, sb);
  return { window, document, listeners };
}

// ── P: the page wires section S ────────────────────────────────────────────
{
  const jq = jquery();
  const w = cargar({ jQuery: jq.$ }).window;
  r.p1_expuesto = typeof w.hdSalidas === 'object' && typeof w.hdSalidas.app === 'function' && !!w.hdDiag.salidas;
  r.p1_enganchado = jq.cuantos('.hdsalidas') === 2;
  const sin = jquery();
  const c = cargar({});
  r.p2_sin_jq = c.window.hdDiag.salidas.jq === null;
  c.window.jQuery = sin.$;
  if (typeof c.listeners.DOMContentLoaded === 'function') c.listeners.DOMContentLoaded();
  r.p2_dcl_engancha = sin.cuantos('.hdsalidas') === 2;
}

{
  const w = cargar({ jQuery: jquery().$, hdSinSalidas: true }).window;   // Chrome's A/B switch
  r.p3_apagada = w.hdDiag.salidas === null && typeof w.hdDiag.tiempo === 'object';
}
// ── S: one opening, by hand ────────────────────────────────────────────────
const app = cargar({}).window;
function nueva(conPO) {
  const jq = jquery(), enviados = [];
  let ahora = 1000, pn = 0;
  const po = { obs: null, desconectado: false };
  function PO(cb) { po.cb = cb; this.observe = (o) => { po.obs = o; }; this.disconnect = () => { po.desconectado = true; }; }
  PO.supportedEntryTypes = ['longtask'];
  const s = app.hdSalidas.app((ev) => enviados.push(ev), {
    reloj: { ahora: () => ahora }, jq: jq.$, doc: {}, perf: { now: () => (pn += 0.5) }, PO: conPO ? PO : undefined });
  const en = (ms, m) => { ahora = ms; jq.trigger('shiny:message', { message: m }); };
  const input = (ms, n) => { ahora = ms; jq.trigger('shiny:inputchanged', { name: n }); };
  return { s, jq, enviados, en, input, po };
}
{
  const p = nueva(true);
  p.po.cb({ getEntries: () => [{ duration: 120 }, { duration: 380 }] });
  p.input(1500, 'month_sel'); p.input(1500, '.clientdata_output_x_width'); p.input(1600, 'pagarHoy-bal_cur_NRS:shiny.number');
  p.input(1700, 'month_sel'); p.input(1700, 'hd_diag');
  p.en(2000, { busy: 'busy' });
  p.en(2100, { recalculating: { name: 'empresa_ui', status: 'recalculating' } });
  p.en(2400, { recalculating: { name: 'empresa_ui', status: 'recalculated' } });
  p.en(2500, { recalculating: { name: 'ledger_ar-cal', status: 'recalculating' } });
  p.en(5500, { recalculating: { name: 'ledger_ar-cal', status: 'recalculated' } });   // 3 s render: no gap (ours ran)
  p.en(5600, { errors: { tabla: { message: '', type: ['shiny.silent.error'] } },     // a req() while loading: not a value
               values: { empresa_ui: { html: 'x'.repeat(2048), deps: [] }, 'ledger_ar-cal': 'y'.repeat(10240),
                         'pagarHoy-calc_NRS': { html: 'ACME SA 1234567.89' } } });
  p.en(9100, { custom: { 'hdt-datos': { id: 'pagarHoy-tbl_ap_NRS-hdt', filas: [['ACME', 1234567.89]] } } });   // 3.5 s with nothing of ours running
  p.en(9150, { progress: { type: 'binding', message: { id: 'tabla' } } });             // the data came: tabla invalidated...
  p.en(9200, { recalculating: { name: 'tabla', status: 'recalculating' } });           // ...but it had only an error: still round 1
  p.en(9300, { recalculating: { name: 'tabla', status: 'recalculated' } });
  p.en(9350, { values: { tabla: 'z' } });
  p.en(10000, { progress: { type: 'binding', message: { id: 'empresa_ui' } } });       // the second round starts here
  p.en(10050, { progress: { type: 'binding', message: { id: 'ledger_ar-cal' } } });
  p.en(10100, { recalculating: { name: 'empresa_ui', status: 'recalculating' } });
  p.en(10300, { recalculating: { name: 'empresa_ui', status: 'recalculated' } });
  p.en(10400, { recalculating: { name: 'ledger_ar-cal', status: 'recalculating' } });
  p.en(12400, { recalculating: { name: 'ledger_ar-cal', status: 'recalculated' } });
  p.en(12500, { values: { empresa_ui: { html: 'x'.repeat(4096) }, 'ledger_ar-cal': 'y'.repeat(20480) },
                custom: { 'hdt-datos': { id: 'otra' } } });
  const ev = p.s.terminar(0, 'clic');
  r.s_ev = ev;
  r.s_claves = Object.keys(ev).sort().join(',');
  r.s_una = p.enviados.length === 1 && p.enviados[0] === ev;
  r.s_json = JSON.stringify(ev);
  r.s_off = p.jq.offs.join(',') === '.hdsalidas' && p.jq.cuantos('.hdsalidas') === 0;
  r.s_po = p.po.desconectado === true && p.po.obs && p.po.obs.type === 'longtask' && p.po.obs.buffered === true;
  p.en(13000, { values: { otra_mas: 'w' } });                                          // after the end: ignored
  r.s_otra = p.s.terminar(0, 'clic');
  r.s_tras_fin = p.enviados.length === 1 && Object.keys(p.s.sal).length === 0;
}
{
  // Caps: 300 outputs, 15 inputs, 10 custom types; no PerformanceObserver -> nav null.
  const p = nueva(false);
  const vals = {}, cus = {};
  for (let i = 0; i < 305; i++) vals['salida_' + String.fromCharCode(97 + (i % 26)) + i] = 'v';
  for (let i = 0; i < 12; i++) cus['tipo_' + String.fromCharCode(97 + i)] = {};
  p.en(2000, { values: vals, custom: cus });
  for (let i = 0; i < 20; i++) p.input(2100, 'entrada_' + String.fromCharCode(97 + i));
  const ev = p.s.terminar(1000, 'pagina');
  r.t_n = ev.n; r.t_top = ev.top.length; r.t_ent = ev.entradas.length; r.t_cus = ev.custom.length;
  r.t_nav = ev.nav; r.t_desde = ev.desde; r.t_t = ev.top[0].t;
}
// ── I: the ids ─────────────────────────────────────────────────────────────
{
  const I = app.hdSalidas.id;
  r.i = ['pagarHoy-calc_NRS', 'pagarHoy-tbl_ap_NRS-hdt', 'pagarHoy-bal_cur_NRS', 'ledger_ar-cal', 'x-1234567-a1b2c3d4e5',
         'deadbeefcafe', 'con espacio', 'acentó', 'a"b', 'x'.repeat(80), '', null, 42].map((x) => I(x));
}
// ── F: section T calls S at its end, with its base ─────────────────────────
{
  const html = { classList: { contains: () => false } };
  const root = { parentElement: null, closest: () => null };
  const navbar = { classList: clases(['navbar']), parentElement: root };
  const link = { classList: clases([]), parentElement: navbar };
  const clima = {};
  const pane = { parentElement: root, querySelector: () => clima };
  clima.parentElement = pane;
  const doc = { visibilityState: 'visible', documentElement: html, getElementById: () => null,
                querySelectorAll: (sel) => sel.indexOf('.navbar a') === 0 ? [link] : sel.indexOf('.tab-pane.active') === 0 ? [pane] : [] };
  const llamadas = [];
  let ahora = 500100;
  const t = app.hdTiempo.app(() => {}, () => false, {
    reloj: { origen: 500000, ahora: () => ahora }, doc, almacen: { getItem: () => null, setItem: () => {}, removeItem: () => {} },
    sin_reloj: true, estilo: () => ({ display: 'block', visibility: 'visible' }),
    alFinal: (base, desde) => llamadas.push({ base, desde }) });
  ahora = 501000; t.paso(); ahora = 503000; t.paso(); ahora = 504000; t.paso(); ahora = 509000; t.paso();
  r.f = llamadas;
}
console.log(JSON.stringify(r));
