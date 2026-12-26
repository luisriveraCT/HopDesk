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
  /* Section S (PERF9): id prefixes the code completes with data; the same list as
     DIAG_FAMILIAS in R/diagnostico_cliente.R (tests/test_perf9_salidas.R G). */
  var DIAG_FAMILIAS = [
    'apr_', 'bal_', 'bal_cur_', 'calc_', 'cancel_note_', 'cfg_', 'chk_emp_',
    'conf_cuenta_ap_', 'conf_cuenta_ar_', 'conf_fecha_ap_', 'conf_fecha_ar_',
    'confirm_ap_', 'confirm_ar_', 'cur_sel_', 'delete_note_', 'dg_dur_',
    'dl_ppl_', 'dl_preview_', 'do_confirm_ap_', 'do_confirm_ar_', 'edit_note_',
    'editor_permisos_grupo_', 'fx_date_', 'fx_mode_', 'fx_rate_', 'hdpanel_', 'hdr_ap_',
    'hdr_ar_', 'hop_dur_', 'ic_', 'ic_ap_', 'ic_ar_', 'invite_err_', 'legend_',
    'open_icmap_', 'perm_', 'ph_badge_', 'ppl_clasif_', 'ppl_cuenta_',
    'pwiz_cargo_desc_', 'pwiz_cargo_fecha_', 'pwiz_cargo_moneda_',
    'pwiz_cargo_monto_', 'pwiz_cargo_rm_', 'pwiz_imp_base_', 'pwiz_imp_nombre_',
    'pwiz_imp_rm_', 'pwiz_imp_tipo_', 'pwiz_imp_valor_', 'pwiz_rm_custom_date_',
    'remove_ap_', 'remove_ar_', 'save_note_', 'secret_', 'tbl_',
    'c_', 'export_fx_', 'pwiz_'];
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
      if (!engancharConexion()) document.addEventListener('DOMContentLoaded', function () {
        engancharConexion(); arrancar();
        try { if (salidas) salidas.enganchar(); } catch (x) {}   /* PERF9: section S hooks with jQuery too */
      });
    } catch (x) {}
    /* Backup, in case the hook never fires: once a second for at most 60 s,
       send what waits if Shiny is connected. Stops by itself. */
    try {
      var vueltas = 0, vivo = true, reloj = setInterval(function () {
        try {
          if (!vivo) return;
          vueltas++;
          arrancar();
          if (salidas) salidas.enganchar();
          if (vueltas >= 60) { vivo = false; clearInterval(reloj); }
        } catch (x) {}
      }, 1000);
    } catch (x) {}

    /* PERF9: section S listens while section T measures, and sends its one event
       right after T's final one (same base, same end). */
    var salidas = (window.hdSinSalidas === true) ? null : hdSalidasApp(enviar);   /* hdSinSalidas: only Chrome's A/B of S's cost sets it */
    var tiempo = hdTiempoApp(enviar, conectado, {
      alFinal: function (base, desde) { if (salidas) salidas.terminar(base, desde); }
    });

    /* For tests only (no data in it). */
    window.hdDiag = { limpiar: limpiar, estado: st, alClic: alClic, alError: alError, bombear: bombear, tiempo: tiempo,
                      salidas: salidas };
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
     removed at once by the app page, dropped when older than 10 min.
     PERF18 -- the tab hidden. Chrome slows a hidden tab's timers to once a
     second, and to once a minute after a while (10 s when the page had
     loaded): the 250 ms poll alone marked d/e/f and sent the line minutes
     late (prod 2026-12-11, s=7: datos=165.6 s with the data in at ~32 s).
     So the poll also runs from events: a message on the socket, the tab
     shown or hidden, the overlay gone (overlay_init.js's 'hld:soltada').
     A timer set from an event is not slowed that far. Three more fields:
       oculta_s  seconds the tab was hidden while the page opened (up to e/f)
       vuelta    seconds from the person's return to the tab to data on
                 screen (the first frame after the return when the data were
                 already there); null when the tab was never hidden
       soltada   how the overlay went (overlay_init.js: cuadros | directa |
                 tope | error)
     VEL-CONEXION -- conexion: seconds from the app page's start to Shiny
     connected (the socket up). Luis, prod 2026-12-17: ~189 s with the
     Wi-Fi down, and nothing said whether it was the network or the server.
     Data ready while hidden: one progress with everything (so a tab closed
     unseen still leaves its line), section S ends there, and the final
     waits for the return -- or for the 5 min limit, without vuelta. */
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

  /* App page. opts (tests): reloj, doc, almacen, estilo(el), sin_reloj,
     raf(f), programar(f, ms) -> id, cancelar(id). */
  function hdTiempoApp(enviar, conectado, opts) {
    try {
      opts = opts || {};
      var reloj = opts.reloj || hdTiempoReloj(), doc = opts.doc || document;
      var estilo = opts.estilo || function (el) { return window.getComputedStyle(el); };
      var raf = opts.raf || function (f) {
        if (typeof window.requestAnimationFrame === 'function') window.requestAnimationFrame(f); else setTimeout(f, 0);
      };
      var programar = opts.programar || function (f, ms) { return setTimeout(f, ms); };
      var cancelar = opts.cancelar || function (id) { try { clearTimeout(id); } catch (x) {} };
      var LIMITE = 300000, SILENCIO = 1500;
      var t = { a2: reloj.origen, entrada: hdTiempoLeer(opts.almacen, reloj.ahora()), d: null, e: null, f: null,
                quietoDesde: null, chars: 0, charsQuieto: 0, kbE: null, kbF: null, avisado: false, final: false,
                sock: null, reloj: null, oculta: false,
                /* PERF18 */ listo: null, ocultaMs: 0, ocultaDesde: null, ocultaS: null, volvio: null, vuelta: null,
                pronto: null, luego: null, sFin: false,
                /* VEL-CONEXION */ cx: null };
      if (doc.visibilityState === 'hidden') { t.oculta = true; t.ocultaDesde = reloj.ahora(); }
      var oculto = function (el) {
        for (var h = el; h && h !== doc.documentElement; h = h.parentElement) {
          var s = estilo(h);
          if (s.display === 'none' || s.visibility === 'hidden') return true;
        }
        return false;
      };
      var cubre = function () {
        /* PERF14: before the DOM is ready the overlay does not exist yet, but
           the first-frame cover (overlay_init.js §0c) already hides the page */
        if (doc.documentElement && doc.documentElement.classList &&
            doc.documentElement.classList.contains('hld-entrando')) return true;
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
        var motivo = null, soltada = null;
        try { motivo = window._hld && window._hld.salida && window._hld.salida.motivo; } catch (x) {}
        try { soltada = window._hld && window._hld.salida && window._hld.salida.soltada; } catch (x) {}
        return { tipo: 'tiempo', fase: fase, desde: E ? 'clic' : 'pagina',
                 entrada: E && E.b !== null ? seg(E.b, E.a) : null,
                 escribir: E && E.b !== null ? seg(E.c, E.b) : null,
                 recarga: E ? seg(t.a2, E.c) : null,
                 app: seg(t.d, base), datos: seg(t.e, base), quieta: seg(t.f, base),
                 kb_datos: t.kbE, kb_quieta: t.kbF, total: seg(fin, inicio),
                 motivo: typeof motivo === 'string' ? motivo : null,
                 oculta: t.oculta,   /* the tab was in the background at some point */
                 oculta_s: seg(t.ocultaS !== null ? t.ocultaS : ocultaHasta(reloj.ahora()), 0),   /* PERF18 */
                 vuelta: t.vuelta === null ? null : seg(t.vuelta, 0),
                 soltada: typeof soltada === 'string' ? soltada : null,
                 conexion: seg(t.cx, t.a2) };   /* VEL-CONEXION: from the app page's start, whatever desde says */
      };
      var ocultaHasta = function (x) { return t.ocultaMs + (t.ocultaDesde !== null ? Math.max(0, x - t.ocultaDesde) : 0); };
      /* Characters received on Shiny's socket (WebSocket, or SockJS on
         shinyapps): lengths only, never the content, never parsed again. */
      var contar = function (m) {
        try { var x = m && m.data; t.chars += (typeof x === 'string') ? x.length : ((x && x.byteLength) || 0); } catch (e) {}
      };
      /* PERF18: a look soon, and another once a silence could have lasted --
         set from an event, so a hidden tab runs them within ~1 s (a timer set
         from the poll would wait for the poll's slowed-down minute). */
      var despertar = function () {
        try {
          if (t.final) return;
          if (t.pronto === null) t.pronto = programar(function () { t.pronto = null; paso(); }, 50);
          if (t.luego !== null) cancelar(t.luego);
          t.luego = programar(function () { t.luego = null; paso(); }, SILENCIO + 100);
        } catch (e) {}
      };
      var alMensaje = function (m) { contar(m); despertar(); };
      /* VEL-CONEXION: the first moment Shiny is connected (its shiny:connected
         when jQuery is already there, else the next look of the poll) */
      var marcarConexion = function () { if (t.cx === null) t.cx = reloj.ahora(); };
      /* conectado() is Shiny's isConnected(): in 1.11 only !!$socket, true for a
         socket that never opens. The mark needs it OPEN (Chrome, VEL-CONEXION). */
      var abierto = function () {
        try { var k = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$socket; return !!k && k.readyState === 1; }
        catch (e) { return false; }
      };
      try { if (window.jQuery) window.jQuery(doc).on('shiny:connected', function () { marcarConexion(); }); } catch (e) {}
      var engancharSocket = function () {
        try {
          if (t.sock || t.final) return;
          var s = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$socket;
          if (!s) return;
          t.sock = s;
          if (typeof s.addEventListener === 'function') s.addEventListener('message', alMensaje);
          else { var prev = s.onmessage; s.onmessage = function (m) { alMensaje(m); return prev && prev.apply(this, arguments); }; }
        } catch (e) {}
      };
      var soltarSocket = function () {
        try { if (t.sock && typeof t.sock.removeEventListener === 'function') t.sock.removeEventListener('message', alMensaje); } catch (e) {}
      };
      var terminarS = function () {   /* PERF9: section S ends with the data ready (or at the final) */
        if (t.sFin) return;
        t.sFin = true;
        if (typeof opts.alFinal === 'function') {
          try { var E2 = t.entrada; opts.alFinal(E2 ? E2.c : t.a2, E2 ? 'clic' : 'pagina'); } catch (x) {}
        }
      };
      var paso = function () {
        try {
          if (t.final) return;
          var ya = reloj.ahora();
          if (doc.visibilityState === 'hidden') { t.oculta = true; if (t.ocultaDesde === null && t.listo === null) t.ocultaDesde = ya; }
          else if (t.ocultaDesde !== null && t.listo === null) {   /* shown again and no event said so (a browser without it) */
            t.ocultaMs += Math.max(0, ya - t.ocultaDesde); t.ocultaDesde = null; t.volvio = ya;
            if (t.e !== null && t.vuelta === null) t.vuelta = 0;   /* the data were already there */
          }
          if (conectado()) { if (abierto()) marcarConexion(); engancharSocket(); }
          if (!t.avisado && conectado()) { t.avisado = true; enviar(evento('avance')); }   /* a reload before d still leaves its line */
          if (t.d === null && menu() && !cubre()) { t.d = ya; enviar(evento('avance')); }
          if (t.e === null && datos()) {
            t.e = ya; t.kbE = kb(t.chars);
            /* PERF18: the data showed up with the tab showing, after a return */
            if (t.volvio !== null && t.vuelta === null && doc.visibilityState !== 'hidden') t.vuelta = ya - t.volvio;
          }
          if (t.d !== null && t.f === null) {
            if (!cubre() && !ocupada()) {
              if (t.quietoDesde === null) { t.quietoDesde = ya; t.charsQuieto = t.chars; }
              if (ya - t.quietoDesde >= SILENCIO) { t.f = t.quietoDesde; t.kbF = kb(t.charsQuieto); }
            } else t.quietoDesde = null;
          }
          var listoAhora = false;
          if (t.e !== null && t.f !== null && t.listo === null) {
            t.listo = ya; listoAhora = true;
            t.ocultaS = ocultaHasta(ya);   /* hidden while opening: up to here */
          }
          /* PERF18: ready but the person never saw it (hidden, not back yet):
             the final waits for the return; meanwhile one progress with
             everything, and section S ends now (its window stays the opening) */
          var esperaVuelta = t.listo !== null && t.oculta && t.vuelta === null;
          if ((t.listo !== null && !esperaVuelta) || ya - t.a2 >= LIMITE) {
            t.final = true; enviar(evento('final'));
            soltarSocket();
            if (t.reloj) { clearInterval(t.reloj); t.reloj = null; }
            terminarS();
            if (t.pronto !== null) { cancelar(t.pronto); t.pronto = null; }
            if (t.luego !== null) { cancelar(t.luego); t.luego = null; }
            soltarDoc();
          } else if (listoAhora) {
            enviar(evento('avance'));
            terminarS();
          }
        } catch (e) {}
      };
      /* PERF18: the tab hidden or shown again */
      var alVisibilidad = function () {
        try {
          if (t.final) return;
          var ya = reloj.ahora();
          if (doc.visibilityState === 'hidden') {
            t.oculta = true;
            if (t.ocultaDesde === null && t.listo === null) t.ocultaDesde = ya;
          } else {
            if (t.ocultaDesde !== null) { t.ocultaMs += Math.max(0, ya - t.ocultaDesde); t.ocultaDesde = null; }
            t.volvio = ya;
            if (t.e !== null && t.vuelta === null) {   /* the data already there: the first frame shows them */
              var desde = ya;
              raf(function () {
                try { if (t.final || t.vuelta !== null) return; t.vuelta = reloj.ahora() - desde; paso(); } catch (x) {}
              });
            }
          }
          paso();
          despertar();
        } catch (e) {}
      };
      var alSoltada = function () { paso(); despertar(); };
      var soltarDoc = function () {
        try {
          if (typeof doc.removeEventListener !== 'function') return;
          doc.removeEventListener('visibilitychange', alVisibilidad);
          doc.removeEventListener('hld:soltada', alSoltada);
        } catch (e) {}
      };
      try {
        if (typeof doc.addEventListener === 'function') {
          doc.addEventListener('visibilitychange', alVisibilidad);
          doc.addEventListener('hld:soltada', alSoltada);
        }
      } catch (e) {}
      if (!opts.sin_reloj) t.reloj = setInterval(paso, 250);
      t.paso = paso; t.evento = evento; t.alVisibilidad = alVisibilidad; t.alSoltada = alSoltada; t.alMensaje = alMensaje;
      return t;
    } catch (e) { return null; }
  }
  window.hdTiempo = { entrada: hdTiempoEntrada, leer: hdTiempoLeer, app: hdTiempoApp };

  /* ── S. PERF9 ─────────────────────────────────────────────────────────────
     Which outputs take the time in this page's opening, from Shiny's own
     messages (jQuery 'shiny:message'), while section T measures:
       progress {type:'binding', id}        an output was invalidated
       recalculating {name, status}         the server starts / ends ITS render
                                            (sent at that moment, not at the flush)
       values / errors                      the outputs' values arrive
       custom                               custom messages: their TYPE only
     and 'shiny:inputchanged' for the NAMES of the inputs sent (never a value).
     Per output: renders, server seconds (recalculating -> recalculated), when
     the last value came, its length (a string's, or an html's; never
     serialized). Second round: an output invalidated again after a VALUE came
     (a req() that failed while the data was loading is not a value). Gaps:
     1 s or more with no message while none of our renders runs. nav: the
     browser's own long tasks (PerformanceObserver 'longtask'), if it has them.
     costo: what this listener itself cost. At T's end: one {tipo:'salidas'},
     the listeners off ('.hdsalidas'), the observer disconnected, all dropped.
     Ids masked as in R (DIAG_FAMILIAS, digits, hex); capped: 300 outputs,
     15 inputs, 10 custom types, the 12 that end last.
     opts (tests): reloj, jq (a jQuery), doc, perf, PO. */
  var DIAG_FAMILIAS_LARGO = null;
  function hdSalidasId(x) {
    try {
      if (typeof x !== 'string' || !x) return null;
      if (!DIAG_FAMILIAS_LARGO) DIAG_FAMILIAS_LARGO = DIAG_FAMILIAS.slice().sort(function (a, b) { return b.length - a.length; });
      var p = x.slice(0, 200).split('-');
      for (var i = 0; i < p.length; i++) {
        for (var j = 0; j < DIAG_FAMILIAS_LARGO.length; j++) {
          var f = DIAG_FAMILIAS_LARGO[j];
          if (p[i].length > f.length && p[i].indexOf(f) === 0) { p[i] = f + '*'; break; }
        }
      }
      var s = p.join('-').replace(/[0-9]{4,}/g, '#')
                         .replace(/[0-9A-Fa-f]{8,}/g, function (r) { return /[0-9]/.test(r) ? '#' : r; });
      s = s.slice(0, 60);
      return /^[A-Za-z0-9_.:*#-]+$/.test(s) ? s : null;
    } catch (e) { return null; }
  }

  function hdSalidasApp(enviar, opts) {
    try {
      opts = opts || {};
      var reloj = opts.reloj || hdTiempoReloj();
      var P = window.performance;
      var perf = opts.perf || ((P && typeof P.now === 'function') ? P : { now: function () { return Date.now(); } });
      var TOPE_SAL = 300, TOPE_ENT = 15, TOPE_CUS = 10, TOP = 12, ORDEN2 = 5, HUECO = 1000;
      var s = { sal: {}, nsal: 0, ent: [], entVistas: {}, cus: {}, ncus: 0, orden2: [], ronda2: null,
                ultimo: null, corriendo: 0, huecos: { n: 0, s: 0, max: 0 }, nav: null,
                costo: { n: 0, ms: 0, max: 0 }, fin: false, jq: null, po: null };
      var reg = function (id) {
        var r = s.sal[id];
        if (r) return r;
        if (s.nsal >= TOPE_SAL) return null;
        s.nsal++;
        r = s.sal[id] = { corridas: 0, ini: null, srv: 0, llega: null, valor: false, kb: null, r2: false };
        return r;
      };
      var segunda = function (id, r, ya) {
        if (r.r2) return;
        r.r2 = true;
        if (!s.ronda2) s.ronda2 = { id: id, t: ya };
        if (s.orden2.length < ORDEN2) s.orden2.push(id);
      };
      var largo = function (v) {
        if (typeof v === 'string') return v.length;
        if (v && typeof v === 'object' && typeof v.html === 'string') return v.html.length;
        return null;
      };
      var propio = Object.prototype.hasOwnProperty;
      var procesar = function (m, ya) {
        if (!m || typeof m !== 'object') return;
        if (s.ultimo !== null && s.corriendo === 0 && ya - s.ultimo >= HUECO) {
          var g = ya - s.ultimo;
          s.huecos.n++; s.huecos.s += g; if (g > s.huecos.max) s.huecos.max = g;
        }
        s.ultimo = ya;
        var k, r;
        var pr = m.progress;
        if (pr && pr.type === 'binding' && pr.message && typeof pr.message.id === 'string') {
          r = reg(pr.message.id);
          if (r && r.valor) segunda(pr.message.id, r, ya);
        }
        var rc = m.recalculating;
        if (rc && typeof rc.name === 'string') {
          r = reg(rc.name);
          if (r && rc.status === 'recalculating') {
            if (r.valor) segunda(rc.name, r, ya);
            r.corridas++;
            if (r.ini === null) { r.ini = ya; s.corriendo++; }
          } else if (r && rc.status === 'recalculated' && r.ini !== null) {
            r.srv += ya - r.ini; r.ini = null; s.corriendo = Math.max(0, s.corriendo - 1);
          }
        }
        if (m.values && typeof m.values === 'object') {
          for (k in m.values) if (propio.call(m.values, k)) {
            r = reg(k);
            if (r) { r.llega = ya; r.valor = true; r.kb = largo(m.values[k]); }
          }
        }
        if (m.errors && typeof m.errors === 'object') {
          for (k in m.errors) if (propio.call(m.errors, k)) { r = reg(k); if (r) r.llega = ya; }
        }
        if (m.custom && typeof m.custom === 'object') {
          for (k in m.custom) if (propio.call(m.custom, k)) {
            var c = s.cus[k];
            if (!c) {
              if (s.ncus >= TOPE_CUS) continue;
              s.ncus++; c = s.cus[k] = { n: 0, t: null };
            }
            c.n++; c.t = ya;
          }
        }
      };
      var alMensaje = function (e) {
        if (s.fin) return;
        var c0 = perf.now();
        try { procesar(e && e.message, reloj.ahora()); } catch (x) {}
        var d = perf.now() - c0;
        s.costo.n++; s.costo.ms += d; if (d > s.costo.max) s.costo.max = d;
      };
      var alInput = function (e) {
        if (s.fin || s.ent.length >= TOPE_ENT) return;
        try {
          var n = e && e.name;
          if (typeof n !== 'string') return;
          n = n.split(':')[0];
          if (!n || n.indexOf('.clientdata') === 0 || n === 'hd_diag' || propio.call(s.entVistas, n)) return;
          s.entVistas[n] = true;
          s.ent.push({ id: n, t: reloj.ahora() });
        } catch (x) {}
      };
      var enganchar = function () {
        try {
          if (s.jq || s.fin) return true;
          var $ = opts.jq || window.jQuery;
          if (!$) return false;
          var d = $(opts.doc || document);
          d.on('shiny:message.hdsalidas', alMensaje);
          d.on('shiny:inputchanged.hdsalidas', alInput);
          s.jq = d;
          return true;
        } catch (x) { return false; }
      };
      enganchar();   /* without jQuery yet: the page's own DOMContentLoaded hook and its 1 s backup call s.enganchar */
      try {
        var PO = opts.PO || window.PerformanceObserver;
        if (typeof PO === 'function' && PO.supportedEntryTypes && PO.supportedEntryTypes.indexOf('longtask') >= 0) {
          s.nav = { n: 0, s: 0, max: 0 };
          s.po = new PO(function (l) {
            try {
              var es = l.getEntries();
              for (var i = 0; i < es.length; i++) {
                var d = es[i].duration;
                s.nav.n++; s.nav.s += d; if (d > s.nav.max) s.nav.max = d;
              }
            } catch (x) {}
          });
          s.po.observe({ type: 'longtask', buffered: true });
        }
      } catch (x) { s.nav = null; s.po = null; }

      /* The one event, at T's end: seconds from T's base, ids masked. */
      s.terminar = function (base, desde) {
        if (s.fin) return null;
        s.fin = true;
        try { if (s.jq) s.jq.off('.hdsalidas'); } catch (x) {}
        try { if (s.po) s.po.disconnect(); } catch (x) {}
        s.jq = null; s.po = null;
        var ev = null;
        try {
          var seg = function (x) { return (x === null || x === undefined) ? null : Math.round((x - base) / 100) / 10; };
          var dur = function (ms) { return Math.round(ms / 100) / 10; };
          var lista = [], dobles = 0, srv = 0, k, r, id, i;
          for (k in s.sal) if (propio.call(s.sal, k)) {
            r = s.sal[k];
            if (r.r2) dobles++;
            srv += r.srv;
            id = hdSalidasId(k);
            if (id && r.llega !== null) lista.push({ id: id, t: r.llega, srv: r.srv, r: r.corridas, kb: r.kb });
          }
          lista.sort(function (a, b) { return b.t - a.t; });
          var top = [];
          for (i = 0; i < lista.length && i < TOP; i++) {
            var x = lista[i];
            top.push({ id: x.id, t: seg(x.t), srv: dur(x.srv), r: x.r,
                       kb: x.kb === null ? null : Math.round(x.kb / 102.4) / 10 });
          }
          var orden2 = [], entradas = [], custom = [];
          for (i = 0; i < s.orden2.length; i++) { id = hdSalidasId(s.orden2[i]); if (id) orden2.push(id); }
          for (i = 0; i < s.ent.length; i++) { id = hdSalidasId(s.ent[i].id); if (id) entradas.push({ id: id, t: seg(s.ent[i].t) }); }
          for (k in s.cus) if (propio.call(s.cus, k)) {
            id = hdSalidasId(k); if (id) custom.push({ tipo: id, n: s.cus[k].n, t: seg(s.cus[k].t) });
          }
          var r2 = s.ronda2 ? hdSalidasId(s.ronda2.id) : null;
          ev = { tipo: 'salidas', desde: desde, n: s.nsal, dobles: dobles,
                 ronda2: r2 ? { id: r2, t: seg(s.ronda2.t) } : null,
                 orden2: orden2, entradas: entradas, srv: dur(srv),
                 huecos: { n: s.huecos.n, s: dur(s.huecos.s), max: dur(s.huecos.max) },
                 nav: s.nav ? { n: s.nav.n, s: dur(s.nav.s), max: dur(s.nav.max) } : null,
                 costo: { n: s.costo.n, ms: Math.round(s.costo.ms), max: Math.round(s.costo.max * 10) / 10 },
                 custom: custom, top: top };
        } catch (x) { ev = null; }
        s.sal = {}; s.cus = {}; s.ent = []; s.entVistas = {}; s.orden2 = [];
        if (ev) enviar(ev);
        return ev;
      };
      s.procesar = procesar; s.alMensaje = alMensaje; s.alInput = alInput; s.enganchar = enganchar;
      return s;
    } catch (e) { return null; }
  }
  window.hdSalidas = { app: hdSalidasApp, id: hdSalidasId };
})();
