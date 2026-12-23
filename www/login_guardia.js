/* www/login_guardia.js (T161) -- the sign-in never sends itself.
 *
 * shinymanager's assets/bindEnter.js clicks the "Entrar" button (go_auth) on
 * an Enter in the PASSWORD and also in the USER field. Picking the saved user
 * from Chrome's autofill list with Enter is a keypress in the user field, and
 * Chrome had already filled the password: the form went with nobody pressing
 * "Entrar" -- or, with half a password, as a wrong attempt. The same pattern
 * is on its password-change form (pwd_one, pwd_two, update_pwd).
 *
 * The rule here:
 *   - Enter in the FIRST field (user / new password) never sends: the focus
 *     goes to the second field.
 *   - Enter in the SECOND field, and a click on the button, send only when
 *     both fields have text. If one is missing, it is marked with a short text
 *     (cuentas.entrar.falta_*) and gets the focus.
 *
 * Why window, capture phase: on the way down, window comes before document
 * and before the inputs. bindEnter's and Shiny's handlers sit on the elements
 * (jQuery), overlay_init.js section 6 on the button, hd_diagnostico.js's
 * "c" mark on document in capture. A listener here runs first whoever was
 * bound before or after it, so nothing depends on load order. Stopping the
 * button's click alone would not do: bindEnter calls jQuery's .click(), which
 * runs Shiny's handler BEFORE the native click -- the Enter is cut at the key.
 * A blocked click never reaches the loading overlay nor the "c" mark: a click
 * that sends nothing is not a sign-in.
 *
 * T162: it also puts the server's notice for a refused sign-in (the wait
 * after failed attempts, an emergency lock, an unverifiable account) into
 * shinymanager's red alert -- see avisar() below.
 *
 * Loaded in secure_app's tags_top (app.R). Runs in node too (module.exports)
 * for tests/test_t161_login_enter.R and tests/test_t162_login_intentos.R.
 */
(function (raiz) {
  'use strict';

  /* The two forms, by the end of their ids (shinymanager namespaces them:
     auth-user_id, password-pwd_one). [first field, second field, button]. */
  var FORMAS = [
    ['user_id', 'user_pwd', 'go_auth'],
    ['pwd_one', 'pwd_two', 'update_pwd']
  ];
  /* What a missing field says. The user is trimmed; a password never is. */
  var FALTA = {
    user_id: 'cuentas.entrar.falta_usuario',
    user_pwd: 'cuentas.entrar.falta_contrasena',
    pwd_one: 'cuentas.entrar.falta_contrasena',
    pwd_two: 'cuentas.entrar.falta_contrasena'
  };

  function crear(win, doc) {
    function hdT(k) {
      var d = win.HD_I18N || {};
      return d[k] != null ? d[k] : k;
    }

    /* {ns, forma, pos} for an element of one of the forms, or null. */
    function ubicar(el) {
      var id = el && typeof el.id === 'string' ? el.id : '';
      for (var f = 0; f < FORMAS.length; f++) {
        for (var p = 0; p < 3; p++) {
          var fin = FORMAS[f][p];
          if (id.length >= fin.length && id.slice(id.length - fin.length) === fin) {
            var ns = id.slice(0, id.length - fin.length);
            if (ns === '' || ns.charAt(ns.length - 1) === '-') return { ns: ns, forma: FORMAS[f], pos: p };
          }
        }
      }
      return null;
    }

    function pieza(u, p) { return doc.getElementById(u.ns + u.forma[p]); }

    function lleno(el, recortar) {
      if (!el) return false;
      var v = el.value == null ? '' : String(el.value);
      if (recortar) v = v.replace(/^\s+|\s+$/g, '');
      return v !== '';
    }

    function quitarFalta(el) {
      if (!el) return;
      if (el.removeAttribute) el.removeAttribute('aria-invalid');
      var m = doc.getElementById(el.id + '-hd-falta');
      if (m && m.parentNode) m.parentNode.removeChild(m);
    }

    function marcarFalta(el, nombre) {
      if (el.setAttribute) el.setAttribute('aria-invalid', 'true');
      var id = el.id + '-hd-falta', m = doc.getElementById(id);
      if (!m && doc.createElement && el.parentNode) {
        m = doc.createElement('div');
        m.id = id;
        m.className = 'hd-login-falta';
        m.setAttribute('role', 'alert');
        /* hd_temas.css is generated: the sign-in page's own token, inline. */
        if (m.style) m.style.cssText = 'color:var(--hd-acceso-error);font-size:0.78rem;margin:4px 0 0;';
        el.parentNode.insertBefore(m, el.nextSibling || null);
      }
      if (m) m.textContent = hdT(FALTA[nombre]);
      if (el.focus) el.focus();
    }

    /* The first missing field of the form (and marks it), or null. */
    function faltante(u) {
      var a = pieza(u, 0), b = pieza(u, 1);
      if (!lleno(a, u.forma[0] === 'user_id')) { if (a) marcarFalta(a, u.forma[0]); return a || true; }
      if (!lleno(b, false)) { if (b) marcarFalta(b, u.forma[1]); return b || true; }
      return null;
    }

    function cambiar(el) {
      if (!el || !el.dispatchEvent || typeof win.Event !== 'function') return;
      el.dispatchEvent(new win.Event('change', { bubbles: true }));
    }

    function esEnter(e) {
      return e.key === 'Enter' || e.keyCode === 13 || e.which === 13;
    }

    function tecla(e) {
      if (!esEnter(e)) return;
      var u = ubicar(e.target);
      if (!u || u.pos === 2) return;   // the button: its own click comes to clic()
      /* Always swallowed: bindEnter's handler (keypress) never sees it. */
      if (e.preventDefault) e.preventDefault();
      if (e.stopImmediatePropagation) e.stopImmediatePropagation();
      if (e.type !== 'keydown' || e.isComposing) return;   // act once, never mid-IME
      if (u.pos === 0) {
        var b = pieza(u, 1);
        if (b && b.focus) b.focus();   // the first field never sends
        return;
      }
      if (faltante(u)) return;
      var btn = pieza(u, 2);
      /* Shiny sends a text input's value on "input" after a debounce, and at
         once on "change". A mouse click blurs the field (change fires); this
         Enter was swallowed, so nothing did: the server would check the value
         it had 250 ms ago (seen in Chrome: the old wrong password). Both
         fields go first, then the click. */
      cambiar(pieza(u, 0)); cambiar(pieza(u, 1));
      if (btn && btn.click) btn.click();   // native: clic() lets it through
    }

    function clic(e) {
      var t = e.target;
      if (t && t.closest) t = t.closest('button') || t;   // the button's icon
      var u = ubicar(t);
      if (!u || u.pos !== 2) return;
      if (!faltante(u)) return;
      if (e.preventDefault) e.preventDefault();
      if (e.stopImmediatePropagation) e.stopImmediatePropagation();
    }

    function escrito(e) {
      var u = ubicar(e.target);
      if (u && u.pos < 2) quitarFalta(e.target);
    }

    /* shinymanager's server sends focus_input (focus to the user field) from
       an observe() that runs only once the sign-in session's server function
       is done -- seconds after the page shows on a busy process. Seen in
       Chrome: the user typed, pressed Enter, the focus went to the password,
       and the late message took it back to the user field, where the
       password would have been typed. Its handler (bindEnter.js, loaded in
       <head>, before this file) is replaced: when a field of either form
       already has the focus, the message is ignored. Shiny replaces a
       handler of the same type, and wants exactly one argument. */
    function enfocar(data) {
      var el = data && data.inputId ? doc.getElementById(data.inputId) : null;
      if (!el) return;
      var u = ubicar(doc.activeElement);
      if (u && u.pos < 2) return;
      if (el.focus) el.focus();
    }
    if (win.Shiny && typeof win.Shiny.addCustomMessageHandler === 'function') {
      try { win.Shiny.addCustomMessageHandler('focus_input', enfocar); } catch (e) {}
    }

    /* T162: the server's notice for a refused sign-in. shinymanager shows
       only its own fixed texts in its red alert (never the message the app
       returns), so the server sends hd_login_aviso {tipo, segundos} and the
       text goes into that alert here: "espera" with a countdown to the
       second (at 0 the alert goes), "bloqueada", "sin_verificar",
       "repetido" (T166: one user name in two folders). The
       message comes BEFORE shinymanager inserts the alert (same flush, in
       order), so it waits for it, up to 5 s. Without this file the generic
       text stays: the refusal itself never depends on it. */
    var AVISO = { espera: 'cuentas.entrar.espera', bloqueada: 'cuentas.entrar.bloqueada',
                  sin_verificar: 'cuentas.entrar.sin_verificar', repetido: 'cuentas.entrar.repetido' };
    var aviso = { pendiente: null, reloj: null, buscar: null };
    var temporizador = win.setTimeout ? win : { setTimeout: setTimeout, clearTimeout: clearTimeout };
    function alerta() {
      if (doc.querySelector) return doc.querySelector('[id$="msg_auth"]');
      return doc.getElementById ? doc.getElementById('auth-msg_auth') : null;
    }
    function tiempo(s) {
      var m = Math.floor(s / 60), r = s % 60;
      return m + ':' + (r < 10 ? '0' : '') + r;
    }
    function textoAviso(p) {
      var t = hdT(AVISO[p.tipo]);
      if (p.tipo !== 'espera') return t;
      var s = Math.max(0, Math.ceil((p.hasta - Date.now()) / 1000));
      return String(t).replace('{tiempo}', tiempo(s));
    }
    function ponerTexto(el, texto) {
      var span = null, quitar = [];
      for (var i = 0; i < el.childNodes.length; i++) {
        var n = el.childNodes[i];
        if (n.nodeType === 3) quitar.push(n);
        else if (n.className === 'hd-login-aviso') span = n;
      }
      for (var j = 0; j < quitar.length; j++) el.removeChild(quitar[j]);
      if (!span) {
        span = doc.createElement('span');
        span.className = 'hd-login-aviso';
        el.appendChild(span);
      }
      span.textContent = texto;
    }
    function aplicar(el, p) {
      ponerTexto(el, ' ' + textoAviso(p));
      if (p.tipo !== 'espera') return;
      var paso = function () {
        if (Date.now() >= p.hasta) {
          if (el.parentNode) el.parentNode.removeChild(el);
          aviso.reloj = null;
          return;
        }
        ponerTexto(el, ' ' + textoAviso(p));
        aviso.reloj = temporizador.setTimeout(paso, 1000);
      };
      aviso.reloj = temporizador.setTimeout(paso, 1000);
    }
    function avisar(data) {
      if (!data || !AVISO[data.tipo]) return;
      if (aviso.reloj) { temporizador.clearTimeout(aviso.reloj); aviso.reloj = null; }
      if (aviso.buscar) { temporizador.clearTimeout(aviso.buscar); aviso.buscar = null; }
      var p = { tipo: data.tipo, hasta: Date.now() + 1000 * (Number(data.segundos) || 0) };
      var hasta = Date.now() + 5000;
      var probar = function () {
        aviso.buscar = null;
        var el = alerta();
        if (el) { aplicar(el, p); return; }
        if (Date.now() < hasta) aviso.buscar = temporizador.setTimeout(probar, 50);
      };
      probar();
    }
    if (win.Shiny && typeof win.Shiny.addCustomMessageHandler === 'function') {
      try { win.Shiny.addCustomMessageHandler('hd_login_aviso', avisar); } catch (e) {}
    }

    /* Why the last session of this tab was closed. The server cannot say it
       on this page: shinymanager's logout clears the URL and reloads
       (clearQueryString, session$reload), so app.R's T133 check leaves the
       reason in this tab's sessionStorage (hd_login_motivo) right before
       the logout. Read once and removed here; a notice above the sign-in
       form, until the person signs in. An unknown value is only removed. */
    var MOTIVO = { contrasena: 'cuentas.entrar.sesion_cerrada_contrasena' };
    function motivoGuardado() {
      var m = null;
      try {
        var s = win.sessionStorage;
        if (s) { m = s.getItem('hd_login_motivo'); s.removeItem('hd_login_motivo'); }
      } catch (e) { m = null; }
      return m && MOTIVO[m] ? m : null;
    }
    function mostrarMotivo(m) {
      var hasta = Date.now() + 5000;
      var probar = function () {
        var campo = doc.querySelector ? doc.querySelector('[id$="user_id"]') : null;
        var grupo = campo && campo.parentNode;
        if (grupo && grupo.parentNode) {
          var div = doc.createElement('div');
          div.className = 'alert alert-warning hd-login-motivo';
          if (div.setAttribute) div.setAttribute('role', 'status');
          div.textContent = hdT(MOTIVO[m]);
          grupo.parentNode.insertBefore(div, grupo);
          return;
        }
        if (Date.now() < hasta) temporizador.setTimeout(probar, 50);
      };
      probar();
    }
    var motivo = motivoGuardado();
    if (motivo) mostrarMotivo(motivo);

    win.addEventListener('keydown', tecla, true);
    win.addEventListener('keypress', tecla, true);
    win.addEventListener('click', clic, true);
    win.addEventListener('input', escrito, true);
    return { ubicar: ubicar, faltante: faltante, enfocar: enfocar, avisar: avisar, tiempo: tiempo };
  }

  if (typeof module === 'object' && module.exports) module.exports = { crear: crear };
  else if (raiz && raiz.document && !raiz.hdLoginGuardia) raiz.hdLoginGuardia = crear(raiz, raiz.document);
})(typeof window !== 'undefined' ? window : this);
