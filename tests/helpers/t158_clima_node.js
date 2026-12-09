// tests/helpers/t158_clima_node.js -- the Clima's "why" bubble (T158) in node,
// on a fake page with a fake clock. Loads www/panorama.js (its startup needs
// only stubs), then drives window.hdClimaPorque on a page of our own.
// Prints one JSON object of results; tests/test_t158_clima_porque.R reads it.
'use strict';
var fs = require('fs'), vm = require('vm');
var src = fs.readFileSync(process.argv[2] || 'www/panorama.js', 'utf8');

function Lista() { this.s = {}; }
Lista.prototype.add = function (c) { this.s[c] = true; };
Lista.prototype.remove = function (c) { delete this.s[c]; };
Lista.prototype.contains = function (c) { return !!this.s[c]; };

function El(clases, padre, attrs) {
  this.classList = new Lista();
  (clases || '').split(' ').filter(Boolean).forEach(function (c) { this.classList.add(c); }, this);
  this.parentElement = padre || null;
  this.attrs = attrs || {};
  this.id = this.attrs.id || '';
  this.hidden = false; this.style = {}; this.fv = false;
  this.rect = { top: 100, bottom: 160, height: 60 };
  this.offsetTop = 60; this.offsetHeight = 120;
}
El.prototype.getAttribute = function (n) { return n in this.attrs ? this.attrs[n] : null; };
// Only the selectors panorama.js uses here: ".hd-panorama .<clase>".
El.prototype.closest = function (sel) {
  var partes = sel.trim().split(/\s+/), ultima = partes[partes.length - 1].replace(/^\./, '');
  var raiz = partes.length > 1 ? partes[0].replace(/^\./, '') : null;
  for (var x = this; x; x = x.parentElement) if (x.classList.contains(ultima)) {
    if (!raiz) return x;
    for (var y = x.parentElement; y; y = y.parentElement) if (y.classList.contains(raiz)) return x;
    return null;
  }
  return null;
};
El.prototype.matches = function (sel) { if (sel === ':focus-visible') return this.fv; return false; };
El.prototype.getBoundingClientRect = function () { return this.rect; };

function Pagina() {
  var oyentes = {}, porId = {};
  this.doc = {
    activeElement: null,
    addEventListener: function (t, f) { (oyentes[t] = oyentes[t] || []).push(f); },
    getElementById: function (id) { return porId[id] || null; },
    querySelectorAll: function () { return []; }
  };
  var reloj = 0, timers = [], nid = 0, woyentes = {};
  this.win = {
    innerHeight: 632,
    setTimeout: function (f, ms) { timers.push({ id: ++nid, en: reloj + ms, f: f }); return nid; },
    clearTimeout: function (id) { timers = timers.filter(function (t) { return t.id !== id; }); },
    addEventListener: function (t, f) { (woyentes[t] = woyentes[t] || []).push(f); }
  };
  this.avanzar = function (ms) {
    var fin = reloj + ms;
    for (;;) {
      var listos = timers.filter(function (t) { return t.en <= fin; }).sort(function (a, b) { return a.en - b.en; });
      if (!listos.length) break;
      var t = listos[0]; timers = timers.filter(function (x) { return x !== t; }); reloj = t.en; t.f();
    }
    reloj = fin;
  };
  this.ev = function (t, props) { (oyentes[t] || []).forEach(function (f) { f(props); }); };
  this.scroll = function () { (woyentes.scroll || []).forEach(function (f) { f({}); }); };
  this.raiz = new El('hd-panorama');
  this.tarjeta = new El('pan-tarjeta pan-clima', this.raiz);
  this.boton = new El('pan-clima-fila pan-clima-porque', this.tarjeta, { 'aria-describedby': 'p-clima_porque' });
  this.nombre = new El('pan-clima-nombre', this.boton);
  this.globo = new El('pan-clima-globo', this.tarjeta, { id: 'p-clima_porque' });
  this.globo.hidden = true;
  this.globo.rect = { top: 170, bottom: 290, height: 120 };
  this.afuera = new El('pan-tarjeta', this.raiz);
  porId['p-clima_porque'] = this.globo;
}

// Load panorama.js with stubs for its startup.
var ventana = {
  matchMedia: function () { return { matches: false }; },
  getComputedStyle: function () { return {}; },
  addEventListener: function () {}, setTimeout: setTimeout, clearTimeout: clearTimeout, innerHeight: 632
};
var docBase = new Pagina().doc;
var ctx = {
  window: ventana, document: docBase, setInterval: function () {}, setTimeout: setTimeout,
  $: function () { return { on: function () {} }; }, CSS: { escape: function (x) { return x; } }, console: console
};
vm.createContext(ctx);
vm.runInContext(src, ctx);
var crear = ventana.hdClimaPorque;
var r = { cargado: typeof crear === 'function' };

function nueva() { var P = new Pagina(); P.api = crear(P.doc, P.win); return P; }
function abierto(P) { return !P.globo.hidden; }

// N1: a real mouse over the row opens at 150 ms, not before
var P = nueva();
P.ev('pointerover', { pointerType: 'mouse', target: P.nombre });
P.avanzar(149); r.n1_antes = abierto(P);
P.avanzar(1); r.n1_despues = abierto(P); r.n1_api = P.api.abierto();
// N7: leaving into the bubble keeps it; leaving to the page closes at 200 ms
P.ev('pointerout', { pointerType: 'mouse', target: P.nombre, relatedTarget: P.globo });
P.avanzar(500); r.n7_globo = abierto(P);
P.ev('pointerout', { pointerType: 'mouse', target: P.globo, relatedTarget: P.afuera });
P.avanzar(199); r.n7_antes = abierto(P);
P.avanzar(1); r.n7_despues = abierto(P);

// N2: a tap's emulated hover never opens
P = nueva();
P.ev('pointerover', { pointerType: 'touch', target: P.nombre });
P.avanzar(1000); r.n2 = abierto(P);

// N3: a tap opens, the next tap closes; N4: a tap outside closes
P = nueva();
P.ev('pointerdown', { pointerType: 'touch', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre }); r.n3_abre = abierto(P);
P.ev('pointerdown', { pointerType: 'touch', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre }); r.n3_cierra = abierto(P);
P.ev('pointerdown', { pointerType: 'touch', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre });
P.ev('pointerdown', { pointerType: 'touch', target: P.afuera }); r.n4 = abierto(P);
// N10: a scroll after a tap closes
P.ev('pointerdown', { pointerType: 'touch', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre });
P.scroll(); r.n10_toque = abierto(P);
// ...a tap inside the bubble does not close it
P.ev('pointerdown', { pointerType: 'touch', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre });
P.ev('pointerdown', { pointerType: 'touch', target: P.globo }); r.n4_dentro = abierto(P);

// A mouse click only opens (never closes what the hover opened); a scroll with the mouse keeps it
P = nueva();
P.ev('pointerdown', { pointerType: 'mouse', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre });
P.ev('pointerdown', { pointerType: 'mouse', target: P.nombre });
P.ev('click', { detail: 1, target: P.nombre }); r.raton_clic = abierto(P);
P.scroll(); r.n10_raton = abierto(P);

// N5: keyboard focus opens; Esc closes and the focus stays on the row
P = nueva();
P.boton.fv = true; P.doc.activeElement = P.boton;
P.ev('focusin', { target: P.boton }); r.n5_foco = abierto(P);
P.ev('keydown', { key: 'Escape', target: P.boton });
r.n5_esc = abierto(P); r.n5_foco_sigue = P.doc.activeElement === P.boton;
// N9: Enter/Space (click with detail 0) toggles it back
P.ev('click', { detail: 0, target: P.boton }); r.n9_abre = abierto(P);
P.ev('click', { detail: 0, target: P.boton }); r.n9_cierra = abierto(P);
// the keyboard's focus keeps it when the mouse leaves
P.ev('click', { detail: 0, target: P.boton });
P.ev('pointerout', { pointerType: 'mouse', target: P.boton, relatedTarget: P.afuera });
P.avanzar(1000); r.foco_retiene = abierto(P);
// focus leaving the row closes it
P.ev('focusout', { target: P.boton, relatedTarget: P.afuera }); r.focusout = abierto(P);

// N6: a focus that is not the keyboard's (a mouse click) does not open by itself
P = nueva();
P.boton.fv = false;
P.ev('focusin', { target: P.boton }); r.n6 = abierto(P);

// N8: below by default; above when it does not fit below and does above
P = nueva();
P.ev('focusin', { target: (P.boton.fv = true, P.boton) });
r.n8_abajo = !P.globo.classList.contains('pan-clima-globo--arriba') && !P.globo.style.top;
P = nueva();
P.boton.fv = true;
P.globo.rect = { top: 560, bottom: 680, height: 120 };   // past 632
P.boton.rect = { top: 480, bottom: 550, height: 70 };
P.boton.offsetTop = 300; P.globo.offsetHeight = 120;
P.ev('focusin', { target: P.boton });
r.n8_arriba = P.globo.classList.contains('pan-clima-globo--arriba') && P.globo.style.top === '170px';
// ...and not above when it does not fit there either
P = nueva();
P.boton.fv = true;
P.globo.rect = { top: 560, bottom: 680, height: 120 };
P.boton.rect = { top: 60, bottom: 130, height: 70 };
P.ev('focusin', { target: P.boton });
r.n8_sin_sitio = !P.globo.classList.contains('pan-clima-globo--arriba');

// N11: a re-rendered Clima is born closed (olvidar)
P = nueva();
P.ev('focusin', { target: (P.boton.fv = true, P.boton) });
P.api.olvidar(); r.n11 = P.api.abierto();

// Outside .hd-panorama nothing happens
P = nueva();
var suelto = new El('pan-clima-porque', null, { 'aria-describedby': 'p-clima_porque' });
P.ev('pointerdown', { pointerType: 'touch', target: suelto });
P.ev('click', { detail: 1, target: suelto }); r.fuera = abierto(P);

console.log(JSON.stringify(r));
