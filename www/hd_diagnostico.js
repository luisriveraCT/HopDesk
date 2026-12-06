/* www/hd_diagnostico.js (VEL-CLIC)
 * What the browser says about itself, sent to the server log (R/diagnostico_cliente.R)
 * as input$hd_diag: clicks on the navbar, the Cobros/Pagos switch and a calendar day,
 * and the page's JavaScript errors. Loaded only by the app page (app.R, next to
 * hd_botones.js), so the sign-in and invitation pages never send anything.
 *  - No user data: a click says only its zone and a tab's data-value (never a date, an
 *    amount or a name); every run of 4+ digits becomes "#"; nothing in localStorage.
 *  - Capped per page load: 100 clicks and 20 errors, then one {tipo:'tope'} and silence.
 *    The same error (message + place) goes once.
 *  - Before Shiny is connected, up to 20 events wait and go on 'shiny:connected'
 *    (hooked on DOMContentLoaded if jQuery is not there yet; a 1 s check for 60 s
 *    as a backup).
 *  - Sent one per 40 ms: Shiny folds several values of one input set in the same tick.
 *  - Everything inside try/catch: this file can never break the page.
 */
(function () {
  try {
    var TOPE_CLIC = 100, TOPE_ERROR = 20, TOPE_COLA = 20, PASO_MS = 40;
    var st = { n: 0, clics: 0, errores: 0, topeClic: false, topeError: false, vistos: {}, salida: [], bomba: false };

    function limpiar(x, max) {
      var s = String(x === null || x === undefined ? '' : x).slice(0, 2000);
      s = s.replace(/[0-9]{4,}/g, '#').replace(/[\r\n\t]+/g, ' ').replace(/"/g, "'");
      return s.length > max ? s.slice(0, max) : s;
    }
    function conectado() {
      try {
        var S = window.Shiny;
        return !!(S && typeof S.setInputValue === 'function' && S.shinyapp &&
                  typeof S.shinyapp.isConnected === 'function' && S.shinyapp.isConnected());
      } catch (e) { return false; }
    }
    function bombear() {
      st.bomba = false;
      try {
        if (!conectado() || !st.salida.length) return;
        window.Shiny.setInputValue('hd_diag', st.salida.shift(), { priority: 'event' });
        if (st.salida.length) { st.bomba = true; setTimeout(bombear, PASO_MS); }
      } catch (e) {}
    }
    /* Start the pump if there is a queue, Shiny is connected and no pump runs
       (two pumps would send two values in the same tick). */
    function arrancar() {
      try {
        if (st.bomba || !st.salida.length || !conectado()) return;
        st.bomba = true; setTimeout(bombear, 0);
      } catch (e) {}
    }
    function enviar(ev) {
      try {
        if (!conectado() && st.salida.length >= TOPE_COLA) return;   /* before Shiny: at most 20 wait */
        st.salida.push(ev);
        arrancar();
      } catch (e) {}
    }

    /* 'tag#id.firstclass' of an element, cut to 60 */
    function describir(el) {
      try {
        var s = (el.tagName || '?').toLowerCase();
        if (el.id) s += '#' + el.id;
        var c = (typeof el.className === 'string' ? el.className : '').trim().split(/\s+/)[0];
        if (c) s += '.' + c;
        return limpiar(s, 60);
      } catch (e) { return '?'; }
    }

    /* The zone a click belongs to, or null. */
    function zonaDe(t) {
      if (!t || typeof t.closest !== 'function') return null;
      var z = t.closest('.navbar-toggler');
      if (z) return { el: z, que: 'nav:menu' };
      z = t.closest('nav.navbar .nav-link, nav.navbar .dropdown-item');
      if (z) {
        var dv = z.getAttribute('data-value');
        return dv ? { el: z, que: 'nav:' + limpiar(dv, 40) } : null;   /* no data-value (user menu...): not counted */
      }
      z = t.closest('.cal-ledger-toggle .cal-toggle-btn');
      if (z) {
        var oc = z.getAttribute('onclick') || '', m = oc.match(/'(AR|AP)'/), l = m ? m[1] : null;
        if (!l && z.parentNode) l = (Array.prototype.indexOf.call(z.parentNode.children, z) === 1) ? 'AP' : 'AR';
        return { el: z, que: 'cal_toggle:' + (l || '?') };
      }
      z = t.closest('.cal-tile[onclick]');
      if (z) {
        var th = z.closest('.cal-theme-ar, .cal-theme-ap');
        return { el: z, que: 'cal_dia:' + (th ? (th.classList.contains('cal-theme-ap') ? 'AP' : 'AR') : '?') };
      }
      return null;
    }

    function alClic(e) {
      try {
        if (st.topeClic) return;
        var z = zonaDe(e.target), tapado = null;
        if (!z && typeof document.elementsFromPoint === 'function') {
          /* Something on top (case 3): the click's target IS the layer, so look under it. */
          var pila = document.elementsFromPoint(e.clientX, e.clientY) || [];
          for (var i = 0; i < pila.length && i < 25; i++) {
            if (pila[i] === e.target) continue;
            var z2 = zonaDe(pila[i]);
            if (z2) { z = z2; tapado = describir(e.target); break; }
          }
        }
        if (!z) return;
        if (st.clics >= TOPE_CLIC) {
          st.topeClic = true;
          enviar({ tipo: 'tope', cual: 'clic', t: Date.now(), n: ++st.n });
          return;
        }
        st.clics++;
        var ev = { tipo: 'clic', que: z.que, t: Date.now(), n: ++st.n };
        if (tapado) ev.tapado = tapado;
        enviar(ev);
      } catch (x) {}
    }

    function archivo(f) {
      var s = String(f || '').split('#')[0].split('?')[0];
      return s.slice(s.lastIndexOf('/') + 1) || '?';
    }
    function alError(msg, donde) {
      try {
        if (st.topeError) return;
        var m = limpiar(msg || 'error', 200), d = limpiar(donde, 80), k = m + '|' + d;
        if (st.vistos[k]) { st.vistos[k]++; return; }   /* the same error goes once */
        if (st.errores >= TOPE_ERROR) {
          st.topeError = true;
          enviar({ tipo: 'tope', cual: 'error', t: Date.now(), n: ++st.n });
          return;
        }
        st.vistos[k] = 1; st.errores++;
        enviar({ tipo: 'error', msg: m, donde: d, t: Date.now(), n: ++st.n });
      } catch (x) {}
    }

    document.addEventListener('click', alClic, true);   /* capture: even if something stops it */
    window.addEventListener('error', function (e) {
      try {
        alError(e.message || (e.error && e.error.message) || 'error',
                archivo(e.filename) + ':' + (e.lineno || 0) + ':' + (e.colno || 0));
      } catch (x) {}
    });
    window.addEventListener('unhandledrejection', function (e) {
      try {
        var r = e && e.reason;
        alError((r && r.message) || String(r), '(promesa)');
      } catch (x) {}
    });
    /* What waited for Shiny goes when it connects. This file runs in <head>:
       if jQuery is not there yet, hook again on DOMContentLoaded. */
    function engancharConexion() {
      try {
        if (!window.jQuery) return false;
        window.jQuery(document).on('shiny:connected', function () { arrancar(); });
        return true;
      } catch (x) { return false; }
    }
    try {
      if (!engancharConexion()) document.addEventListener('DOMContentLoaded', function () { engancharConexion(); arrancar(); });
    } catch (x) {}
    /* Backup, in case the hook never fires: once a second for at most 60 s,
       send what waits if Shiny is connected. Stops by itself. */
    try {
      var vueltas = 0, vivo = true, reloj = setInterval(function () {
        try {
          if (!vivo) return;
          vueltas++;
          arrancar();
          if (vueltas >= 60) { vivo = false; clearInterval(reloj); }
        } catch (x) {}
      }, 1000);
    } catch (x) {}

    /* For tests only (no data in it). */
    window.hdDiag = { limpiar: limpiar, estado: st, alClic: alClic, alError: alError, bombear: bombear };
  } catch (e) {}
})();
