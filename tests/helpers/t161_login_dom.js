/* tests/helpers/t161_login_dom.js -- a small fake DOM for www/login_guardia.js
 * (tests/test_t161_login_enter.R). Usage: node t161_login_dom.js <guardia.js|-> <es.json>
 * ("-" = no guard: the counter-proof that the model reproduces the bug).
 *
 * The model keeps what matters to the guard:
 *   - an event goes to window's capture listeners first, then to the target's
 *     own listeners; stopImmediatePropagation() ends it there;
 *   - shinymanager's bindEnter is a keypress listener on the input that does
 *     jQuery's .click(): the button's listeners run DIRECTLY (jQuery runs its
 *     handlers before the native click), never through window;
 *   - the button's listeners are Shiny's (counts a sending) and the loading
 *     overlay's (overlay_init.js section 6, counts a loading screen);
 *   - a native btn.click() goes through window like any click.
 * Prints one JSON object: case -> what happened.
 */
'use strict';
var ruta = process.argv[2], dic = JSON.parse(require('fs').readFileSync(process.argv[3], 'utf8'));
var crear = ruta === '-' ? null : require(require('path').resolve(ruta)).crear;

function mundo(op) {
  op = op || {};
  var winL = {}, els = {}, st = { envios: 0, cargas: 0, foco: null, orden: [] };
  var win = { HD_I18N: dic, addEventListener: function (t, f) { (winL[t] = winL[t] || []).push(f); },
    Event: function (tipo) { this.type = tipo; } };
  var doc = {
    getElementById: function (id) { return els[id] || null; },
    createElement: function (tag) { return el(null, tag); }
  };
  Object.defineProperty(doc, 'activeElement', { get: function () { return els[st.foco] || null; } });
  var manejadores = {};   // Shiny.addCustomMessageHandler, replacing like Shiny does
  win.Shiny = { addCustomMessageHandler: function (tipo, f) {
    if (typeof f !== 'function' || f.length !== 1) throw 'handler must be a function that takes one argument.';
    manejadores[tipo] = f; } };
  manejadores.focus_input = function (data) { var x = els[data.inputId]; if (x) x.focus(); };   // bindEnter.js, loaded first
  var form = {
    insertBefore: function (m) { m.parentNode = form; if (m.id) els[m.id] = m; },
    removeChild: function (m) { if (m.id) delete els[m.id]; m.parentNode = null; }
  };
  function el(id, tag) {
    var e = {
      id: id, tag: tag, value: '', attrs: {}, listeners: {}, parentNode: form, nextSibling: null,
      textContent: '', style: {},
      setAttribute: function (k, v) { this.attrs[k] = String(v); if (k === 'id') { this.id = v; } },
      removeAttribute: function (k) { delete this.attrs[k]; },
      focus: function () { st.foco = this.id; },
      closest: function (s) { return s === 'button' && this.tag === 'button' ? this : null; },
      on: function (t, f) { (this.listeners[t] = this.listeners[t] || []).push(f); },
      click: function () { despachar(this, 'click', {}); },
      dispatchEvent: function (ev) { despachar(this, ev.type, {}); return true; }
    };
    if (id) els[id] = e;
    return e;
  }
  function despachar(target, type, extra) {
    var e = { type: type, target: target, stopped: false, prevented: false,
      preventDefault: function () { this.prevented = true; },
      stopImmediatePropagation: function () { this.stopped = true; } };
    for (var k in extra) e[k] = extra[k];
    var i, l = winL[type] || [];
    for (i = 0; i < l.length; i++) { l[i](e); if (e.stopped) return e; }
    l = target.listeners[type] || [];
    for (i = 0; i < l.length; i++) { l[i](e); if (e.stopped) return e; }
    return e;
  }
  function jqClick(btn) {   // jQuery's .click(): the element's handlers, directly
    var l = btn.listeners.click || [], e = { type: 'click', target: btn, stopImmediatePropagation: function () {}, preventDefault: function () {} };
    for (var i = 0; i < l.length; i++) l[i](e);
  }
  function bindEnter(ns) {   // shinymanager 1.0.410 assets/bindEnter.js, as it is
    [['user_pwd', 'go_auth'], ['user_id', 'go_auth'], ['pwd_one', 'update_pwd'], ['pwd_two', 'update_pwd']].forEach(function (p) {
      var c = els[ns + p[0]];
      if (c) c.on('keypress', function (e) { if (e.which === 13) jqClick(els[ns + p[1]]); });
    });
  }
  var ns = op.ns || 'auth-', ns2 = 'password-';
  var u = el(ns + 'user_id', 'input'), p = el(ns + 'user_pwd', 'input'), b = el(ns + 'go_auth', 'button');
  var p1 = el(ns2 + 'pwd_one', 'input'), p2 = el(ns2 + 'pwd_two', 'input'), b2 = el(ns2 + 'update_pwd', 'button');
  [b, b2].forEach(function (x) {
    x.on('click', function () { st.envios++; st.orden.push('envio'); });   // Shiny's actionButton
    x.on('click', function () { st.cargas++; });            // overlay_init.js section 6
  });
  [u, p, p1, p2].forEach(function (c) {   // Shiny's text binding: change sends the value at once
    c.on('change', function () { st.orden.push('change:' + c.id); });
  });
  if (op.bindAntes) bindEnter(ns), bindEnter(ns2);
  if (crear) crear(win, doc);
  if (!op.bindAntes) bindEnter(ns), bindEnter(ns2);
  function enter(t) {
    var k = { key: 'Enter', keyCode: 13, which: 13 };
    despachar(t, 'keydown', k); despachar(t, 'keypress', k); despachar(t, 'keyup', k);
  }
  return { st: st, u: u, p: p, b: b, p1: p1, p2: p2, b2: b2, els: els, enter: enter, despachar: despachar, manejadores: manejadores };
}

function foto(m, extra) {
  var r = { envios: m.st.envios, cargas: m.st.cargas, foco: m.st.foco };
  for (var k in extra) r[k] = extra[k];
  return r;
}
var R = {};
var m;
/* 1: the autofill case -- user written, password already there, Enter in USER */
m = mundo(); m.u.value = 'luis'; m.p.value = 'secreta'; m.enter(m.u); R.enter_usuario = foto(m);
/* 1b: the same with bindEnter bound BEFORE the guard (load order does not matter) */
m = mundo({ bindAntes: true }); m.u.value = 'luis'; m.p.value = 'secreta'; m.enter(m.u); R.enter_usuario_bind_antes = foto(m);
/* 2: Enter in PASSWORD with the user empty */
m = mundo(); m.u.value = ''; m.p.value = 'secreta'; m.enter(m.p);
R.enter_pwd_usuario_vacio = foto(m, { invalido: m.u.attrs['aria-invalid'] || null,
  aviso: (m.els['auth-user_id-hd-falta'] || {}).textContent || null });
/* 2b: a user of blanks is empty too */
m = mundo(); m.u.value = '   '; m.p.value = 'secreta'; m.enter(m.p); R.enter_pwd_usuario_blancos = foto(m);
/* 2c: Enter in PASSWORD with the password empty */
m = mundo(); m.u.value = 'luis'; m.p.value = ''; m.enter(m.p);
R.enter_pwd_vacia = foto(m, { aviso: (m.els['auth-user_pwd-hd-falta'] || {}).textContent || null });
/* 3: both filled, Enter in PASSWORD: one sending, one loading screen */
m = mundo(); m.u.value = 'luis'; m.p.value = 'secreta'; m.enter(m.p); R.enter_pwd_lleno = foto(m);
/* 4: click on the button with the password empty */
m = mundo(); m.u.value = 'luis'; m.p.value = ''; m.b.click(); R.clic_vacio = foto(m);
/* 5: click with both filled */
m = mundo(); m.u.value = 'luis'; m.p.value = 'secreta'; m.b.click(); R.clic_lleno = foto(m);
/* 6: the mark goes away as the field is written */
m = mundo(); m.u.value = ''; m.p.value = 'x'; m.b.click(); m.u.value = 'l'; m.despachar(m.u, 'input', {});
R.escribir_quita_aviso = foto(m, { invalido: m.u.attrs['aria-invalid'] || null, aviso: m.els['auth-user_id-hd-falta'] ? 1 : 0 });
/* 7: password change -- Enter in the first field moves on; the second sends with both */
m = mundo(); m.p1.value = 'nueva1'; m.p2.value = 'nueva1'; m.enter(m.p1); R.pwd_one_enter = foto(m);
m = mundo(); m.p1.value = 'nueva1'; m.p2.value = 'nueva1'; m.enter(m.p2); R.pwd_two_enter = foto(m);
m = mundo(); m.p1.value = 'nueva1'; m.p2.value = ''; m.b2.click(); R.update_pwd_vacio = foto(m);
/* 8: another key in the user field is left alone */
m = mundo(); m.u.value = 'lu'; var e8 = m.despachar(m.u, 'keydown', { key: 'i', keyCode: 73, which: 73 });
R.otra_tecla = foto(m, { detenida: e8.stopped, prevenida: e8.prevented });
/* 9: before the Enter's sending, both fields' values go (change), then the click */
m = mundo(); m.u.value = 'luis'; m.p.value = 'secreta'; m.enter(m.p); R.orden_enter = m.st.orden;
/* 10: shinymanager's late focus_input: ignored once a field has the focus; obeyed before */
m = mundo(); m.u.value = 'luis'; m.p.value = 'secreta'; m.enter(m.u); m.manejadores.focus_input({ inputId: 'auth-user_id' });
R.focus_tardio = foto(m);
m = mundo(); m.manejadores.focus_input({ inputId: 'auth-user_id' }); R.focus_al_inicio = foto(m);
process.stdout.write(JSON.stringify(R));
