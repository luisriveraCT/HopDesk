/* tests/helpers/t162_aviso_dom.js -- the sign-in notice of www/login_guardia.js
 * (T162) on a minimal fake DOM with a fake clock. Prints one JSON object for
 * tests/test_t162_login_intentos.R.
 *   node tests/helpers/t162_aviso_dom.js [path/to/login_guardia.js]
 */
'use strict';
var ruta = require('path').resolve(process.argv[2] || 'www/login_guardia.js');

/* The clock: Date.now and the timers move only when the test says so. */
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
  var n = { nodeType: tipo, childNodes: [], parentNode: null, className: '', id: '', textContent: '' };
  for (var k in props) n[k] = props[k];
  n.appendChild = function (c) { c.parentNode = n; n.childNodes.push(c); return c; };
  n.removeChild = function (c) { var i = n.childNodes.indexOf(c); if (i >= 0) n.childNodes.splice(i, 1); c.parentNode = null; return c; };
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
var manejadores = {};
var win = {
  HD_I18N: {
    'cuentas.entrar.espera': 'Demasiados intentos. Vuelve a intentar en {tiempo}.',
    'cuentas.entrar.bloqueada': 'Esta cuenta ha sido bloqueada. Contacta a tu administrador.',
    'cuentas.entrar.sin_verificar': 'No pudimos verificar tu cuenta. Intenta de nuevo en un minuto.',
    'cuentas.entrar.repetido': 'Tu usuario necesita una revisión antes de entrar. Ya avisamos a soporte de HopDesk.'
  },
  addEventListener: function () {},
  setTimeout: function (f, ms) { var id = sig++; cola.push({ id: id, t: ahora + (ms || 0), f: f }); return id; },
  clearTimeout: function (id) { cola = cola.filter(function (x) { return x.id !== id; }); },
  Shiny: { addCustomMessageHandler: function (tipo, f) { manejadores[tipo] = f; } }
};
require(ruta).crear(win, doc);

/* shinymanager's red alert: an icon and its fixed text. */
function alertaShiny() {
  var a = nodo(1, { id: 'auth-msg_auth', className: 'alert alert-danger' });
  a.appendChild(nodo(1, { className: 'fa' }));
  a.appendChild(nodo(3, { textContent: 'Usuario o contraseña incorrectos' }));
  return a;
}
function texto(a) {
  return a.childNodes.filter(function (n) { return n.nodeType === 3 || n.className === 'hd-login-aviso'; })
    .map(function (n) { return n.textContent; }).join('').trim();
}
var res = {};
var avisar = manejadores.hd_login_aviso || function () {};

/* espera: the message first, the alert 120 ms later (insertUI in the same flush). */
avisar({ tipo: 'espera', segundos: 30 });
avanzar(120);
var a = cuerpo.appendChild(alertaShiny());
avanzar(60);
res.antes = texto(a);
res.icono = a.childNodes[0].className === 'fa';
avanzar(1000);
res.despues = texto(a);
avanzar(30000);
res.se_fue = a.parentNode === null;

var b = cuerpo.appendChild(alertaShiny());
avisar({ tipo: 'bloqueada', segundos: 0 });
res.bloqueada = texto(b);
cuerpo.removeChild(b);

/* T166 (B): one user name in two folders. */
var r = cuerpo.appendChild(alertaShiny());
avisar({ tipo: 'repetido', segundos: 0 });
res.repetido = texto(r);
cuerpo.removeChild(r);

var c = cuerpo.appendChild(alertaShiny());
avisar({ tipo: 'otro', segundos: 9 });
avanzar(200);
res.desconocido = texto(c);

process.stdout.write(JSON.stringify(res));
