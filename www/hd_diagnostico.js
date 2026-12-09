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
 * VEL-TIEMPO: also how long each real opening takes, measured by the browser
 * itself (section T at the end; R/diagnostico_cliente.R writes one [TIEMPO]
 * line). The sign-in page loads this file too, with data-pagina="entrada":
 * there it ONLY takes its three time marks and keeps them in sessionStorage
 * (numbers only) for the app page the reload brings.
 */
(function () {
  /* Section T's constants: up here, because the functions below run before the end of the file. */
  var SEL_ENTRAR = '#shinymanager-content .btn-primary, .panel-auth .btn-primary';
  var CLAVE_TIEMPO = 'hd-tiempo', VIGENCIA_TIEMPO = 600000;
  try {
    var PAGINA = (document.currentScript && document.currentScript.getAttribute('data-pagina')) || 'app';
    if (PAGINA === 'entrada') { hdTiempoEntrada(); return; }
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

    var tiempo = hdTiempoApp(enviar, conectado);

    /* For tests only (no data in it). */
    window.hdDiag = { limpiar: limpiar, estado: st, alClic: alClic, alError: alError, bombear: bombear, tiempo: tiempo };
  } catch (e) {}

  /* ── T. VEL-TIEMPO ────────────────────────────────────────────────────────
     Marks in ms of the epoch, all from the browser's own clock
     (performance.timeOrigin + performance.now()), so marks taken on the two
     pages can be subtracted. Only SECONDS go to the server, never a mark.
       a  the sign-in page's navigation start      (sign-in page)
       b  the first frame with the "Entrar" button  (sign-in page)
       c  the click on "Entrar"                     (sign-in page)
       a2 the app page's navigation start
       d  the navbar has an entry showing and the loading overlay is gone
       e  first DATA in the open top tab: .pan-clima (Panorama) or a calendar day
       f  start of the first 1.5 s with no overlay, nothing recalculating, Shiny idle
       g  characters received on Shiny's socket, up to e and up to f (lengths only)
     a, b, c cross the reload in sessionStorage ('hd-tiempo'): read once and
     removed at once by the app page, dropped when older than 10 min. */
  function hdTiempoReloj() {
    var P = window.performance;
    var origen = (P && P.timeOrigin) || (P && P.timing && P.timing.navigationStart) || Date.now();
    return {
      origen: origen,
      ahora: function () { return (P && typeof P.now === 'function') ? origen + P.now() : Date.now(); }
    };
  }

  /* Sign-in page. opts (tests): reloj, doc, almacen, raf. */
  function hdTiempoEntrada(opts) {
    try {
      opts = opts || {};
      var reloj = opts.reloj || hdTiempoReloj(), doc = opts.doc || document;
      var raf = opts.raf || window.requestAnimationFrame || function (f) { setTimeout(f, 0); };
      var m = { a: reloj.origen, b: null, pendiente: false };
      var guardar = function (c) {
        try {
          var s = opts.almacen || window.sessionStorage;
          s.setItem(CLAVE_TIEMPO, JSON.stringify({ a: m.a, b: m.b, c: c }));
        } catch (e) {}
      };
      var visto = function () {
        try {
          if (m.b !== null || m.pendiente) return true;
          var x = doc.querySelector(SEL_ENTRAR);
          if (!x) return false;
          var r = x.getBoundingClientRect();
          if (!(r.width > 0 && r.height > 0)) return false;
          m.pendiente = true;   /* seen: the mark is the frame that shows it */
          raf(function () { m.pendiente = false; m.b = reloj.ahora(); });
          return true;
        } catch (e) { return false; }
      };
      if (!visto() && typeof MutationObserver === 'function') {
        var obs = new MutationObserver(function () { if (visto()) obs.disconnect(); });
        obs.observe(doc.documentElement, { childList: true, subtree: true });
      }
      doc.addEventListener('click', function (e) {
        try {
          var t = e.target;
          if (t && typeof t.closest === 'function' && t.closest(SEL_ENTRAR)) guardar(reloj.ahora());   /* a failed sign-in: the next click writes over it */
        } catch (x) {}
      }, true);
      return m;
    } catch (e) { return null; }
  }

  /* The sign-in marks, read once and removed at once; null when missing,
     malformed, out of order or older than 10 min. */
  function hdTiempoLeer(almacen, ahora) {
    var v = null;
    try {
      var s = almacen || window.sessionStorage;
      v = JSON.parse(s.getItem(CLAVE_TIEMPO) || 'null');
      s.removeItem(CLAVE_TIEMPO);
    } catch (e) { return null; }
    if (!v || typeof v.a !== 'number' || typeof v.c !== 'number' || !isFinite(v.a) || !isFinite(v.c)) return null;
    if (!(ahora - v.c >= 0 && ahora - v.c < VIGENCIA_TIEMPO) || v.c < v.a) return null;
    var b = (typeof v.b === 'number' && isFinite(v.b) && v.b >= v.a && v.b <= v.c) ? v.b : null;
    return { a: v.a, b: b, c: v.c };
  }

  /* App page. opts (tests): reloj, doc, almacen, estilo(el), sin_reloj. */
  function hdTiempoApp(enviar, conectado, opts) {
    try {
      opts = opts || {};
      var reloj = opts.reloj || hdTiempoReloj(), doc = opts.doc || document;
      var estilo = opts.estilo || function (el) { return window.getComputedStyle(el); };
      var LIMITE = 300000, SILENCIO = 1500;
      var t = { a2: reloj.origen, entrada: hdTiempoLeer(opts.almacen, reloj.ahora()), d: null, e: null, f: null,
                quietoDesde: null, chars: 0, charsQuieto: 0, kbE: null, kbF: null, avisado: false, final: false,
                sock: null, reloj: null, oculta: false };
      var oculto = function (el) {
        for (var h = el; h && h !== doc.documentElement; h = h.parentElement) {
          var s = estilo(h);
          if (s.display === 'none' || s.visibility === 'hidden') return true;
        }
        return false;
      };
      var cubre = function () {
        var ov = doc.getElementById('hopdesk-loading');
        return !!ov && !ov.classList.contains('hld-fadeout') && estilo(ov).display !== 'none';
      };
      var menu = function () {   /* the overlay's own menuListo rule (overlay_init.js) */
        var l = doc.querySelectorAll('.navbar a[data-value]');
        for (var i = 0; i < l.length; i++) {
          var o = false;
          for (var h = l[i]; h && !(h.classList && h.classList.contains('navbar')); h = h.parentElement) {
            if (h.classList && (h.classList.contains('navbar-collapse') || h.classList.contains('dropdown-menu'))) continue;
            if (estilo(h).display === 'none') { o = true; break; }
          }
          if (!o) return true;
        }
        return false;
      };
      var datos = function () {
        var p = doc.querySelectorAll('.tab-pane.active');
        for (var i = 0; i < p.length; i++) {
          if (p[i].parentElement && p[i].parentElement.closest('.tab-pane')) continue;
          var x = p[i].querySelector('.pan-clima, .cal-tile:not(.cal-tile--empty)');
          if (x && !oculto(x)) return true;
        }
        return false;
      };
      var ocupada = function () {
        if (doc.documentElement.classList.contains('shiny-busy')) return true;
        var r = doc.querySelectorAll('.recalculating, .shiny-output-recalculating');
        for (var i = 0; i < r.length; i++) if (!oculto(r[i])) return true;
        return false;
      };
      var seg = function (x, desde) { return (x === null || desde === null) ? null : Math.round((x - desde) / 100) / 10; };
      var kb = function (n) { return Math.round(n / 1024); };
      var evento = function (fase) {
        var E = t.entrada, base = E ? E.c : t.a2, inicio = E ? E.a : t.a2;
        var fin = (t.e !== null && t.f !== null) ? Math.max(t.e, t.f) : null;
        var motivo = null;
        try { motivo = window._hld && window._hld.salida && window._hld.salida.motivo; } catch (x) {}
        return { tipo: 'tiempo', fase: fase, desde: E ? 'clic' : 'pagina',
                 entrada: E && E.b !== null ? seg(E.b, E.a) : null,
                 escribir: E && E.b !== null ? seg(E.c, E.b) : null,
                 recarga: E ? seg(t.a2, E.c) : null,
                 app: seg(t.d, base), datos: seg(t.e, base), quieta: seg(t.f, base),
                 kb_datos: t.kbE, kb_quieta: t.kbF, total: seg(fin, inicio),
                 motivo: typeof motivo === 'string' ? motivo : null,
                 oculta: t.oculta };   /* the tab was in the background at some point: Chrome slows the timers, the numbers inflate */
      };
      /* Characters received on Shiny's socket (WebSocket, or SockJS on
         shinyapps): lengths only, never the content, never parsed again. */
      var contar = function (m) {
        try { var x = m && m.data; t.chars += (typeof x === 'string') ? x.length : ((x && x.byteLength) || 0); } catch (e) {}
      };
      var engancharSocket = function () {
        try {
          if (t.sock || t.final) return;
          var s = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$socket;
          if (!s) return;
          t.sock = s;
          if (typeof s.addEventListener === 'function') s.addEventListener('message', contar);
          else { var prev = s.onmessage; s.onmessage = function (m) { contar(m); return prev && prev.apply(this, arguments); }; }
        } catch (e) {}
      };
      var soltarSocket = function () {
        try { if (t.sock && typeof t.sock.removeEventListener === 'function') t.sock.removeEventListener('message', contar); } catch (e) {}
      };
      var paso = function () {
        try {
          if (t.final) return;
          var ya = reloj.ahora();
          if (doc.visibilityState === 'hidden') t.oculta = true;
          if (conectado()) engancharSocket();
          if (!t.avisado && conectado()) { t.avisado = true; enviar(evento('avance')); }   /* a reload before d still leaves its line */
          if (t.d === null && menu() && !cubre()) { t.d = ya; enviar(evento('avance')); }
          if (t.e === null && datos()) { t.e = ya; t.kbE = kb(t.chars); }
          if (t.d !== null && t.f === null) {
            if (!cubre() && !ocupada()) {
              if (t.quietoDesde === null) { t.quietoDesde = ya; t.charsQuieto = t.chars; }
              if (ya - t.quietoDesde >= SILENCIO) { t.f = t.quietoDesde; t.kbF = kb(t.charsQuieto); }
            } else t.quietoDesde = null;
          }
          if ((t.e !== null && t.f !== null) || ya - t.a2 >= LIMITE) {
            t.final = true; enviar(evento('final'));
            soltarSocket();
            if (t.reloj) { clearInterval(t.reloj); t.reloj = null; }
          }
        } catch (e) {}
      };
      if (!opts.sin_reloj) t.reloj = setInterval(paso, 250);
      t.paso = paso; t.evento = evento;
      return t;
    } catch (e) { return null; }
  }
  window.hdTiempo = { entrada: hdTiempoEntrada, leer: hdTiempoLeer, app: hdTiempoApp };
})();
