/* tests/helpers/motivo_login_dom.js -- the "why was I signed out" notice of
 * www/login_guardia.js on a minimal fake DOM with a fake clock and a fake
 * sessionStorage. Prints one JSON object for tests/test_aviso_sesion_cerrada.R.
 *   node tests/helpers/motivo_login_dom.js <path/to/login_guardia.js> <motivo|-> <ahora|tarde>
 * motivo "-": no hd_login_motivo in the tab. "tarde": the form appears 300 ms
 * after the script runs (shinymanager's UI is rendered by the server).
 */
'use strict';
var ruta = require('path').resolve(process.argv[2] || 'www/login_guardia.js');
var motivo = process.argv[3] || '-';
var tarde = process.argv[4] === 'tarde';

var ahora = 1000000, cola = [], sig = 1;
Date.now = function () { return ahora; };
function avanzar(ms) {
  var fin = ahora + ms;
  for (;;) {
    cola.sort(function (a, b) { return a.t - b.t; });
    if (!cola.length || cola[0].t > fin) break;
    var x = cola.shift();
    ahora = x.t;
    x.f();
  }
  ahora = fin;
}

function nodo(tipo, props) {
  var n = { nodeType: tipo, childNodes: [], parentNode: null, className: '', id: '', textContent: '', attrs: {} };
  for (var k in props) n[k] = props[k];
  n.appendChild = function (c) { c.parentNode = n; n.childNodes.push(c); return c; };
  n.insertBefore = function (c, ref) {
    var i = n.childNodes.indexOf(ref); c.parentNode = n;
    if (i < 0) n.childNodes.push(c); else n.childNodes.splice(i, 0, c);
    return c;
  };
  n.removeChild = function (c) { var i = n.childNodes.indexOf(c); if (i >= 0) n.childNodes.splice(i, 1); c.parentNode = null; return c; };
  n.setAttribute = function (k, v) { n.attrs[k] = v; };
  return n;
}
var cuerpo = nodo(1, {});
function todos(n, out) { out.push(n); n.childNodes.forEach(function (c) { todos(c, out); }); return out; }
var doc = {
  createElement: function () { return nodo(1, {}); },
  getElementById: function (id) { return todos(cuerpo, []).filter(function (n) { return n.id === id; })[0] || null; },
  querySelector: function (sel) {
    var m = /^\[id\$="([^"]+)"\]$/.exec(sel);
    if (!m) return null;
    return todos(cuerpo, []).filter(function (n) { return n.id && n.id.slice(-m[1].length) === m[1]; })[0] || null;
  },
  activeElement: null
};
var guardado = {};
if (motivo !== '-') guardado.hd_login_motivo = motivo;
var almacen = {
  getItem: function (k) { return Object.prototype.hasOwnProperty.call(guardado, k) ? guardado[k] : null; },
  setItem: function (k, v) { guardado[k] = String(v); },
  removeItem: function (k) { delete guardado[k]; }
};
var win = {
  HD_I18N: { 'cuentas.entrar.sesion_cerrada_contrasena': 'Tu contraseña cambió, así que cerramos esta sesión.' },
  sessionStorage: almacen,
  addEventListener: function () {},
  setTimeout: function (f, ms) { var id = sig++; cola.push({ id: id, t: ahora + (ms || 0), f: f }); return id; },
  clearTimeout: function (id) { cola = cola.filter(function (x) { return x.id !== id; }); },
  Shiny: { addCustomMessageHandler: function () {} }
};

/* shinymanager's form: panel > form-group (user_id) + form-group (user_pwd). */
function formulario() {
  var panel = nodo(1, { id: 'auth-panel' });
  var g1 = panel.appendChild(nodo(1, { className: 'form-group' }));
  g1.appendChild(nodo(1, { id: 'auth-user_id' }));
  var g2 = panel.appendChild(nodo(1, { className: 'form-group' }));
  g2.appendChild(nodo(1, { id: 'auth-user_pwd' }));
  return panel;
}
if (!tarde) cuerpo.appendChild(formulario());
require(ruta).crear(win, doc);
if (tarde) { avanzar(300); cuerpo.appendChild(formulario()); }
avanzar(1000);

var avisos = todos(cuerpo, []).filter(function (n) { return /hd-login-motivo/.test(n.className); });
var panel = doc.getElementById('auth-panel');
console.log(JSON.stringify({
  avisos: avisos.length,
  texto: avisos.length ? avisos[0].textContent : null,
  rol: avisos.length ? (avisos[0].attrs.role || null) : null,
  primero: !!(panel && avisos.length && panel.childNodes[0] === avisos[0]),
  queda: Object.prototype.hasOwnProperty.call(guardado, 'hd_login_motivo')
}));
