/* overlay_init.js
 * Loading overlay, from the click on "Entrar" until the app is really done.
 * Sourced via tags$script(src=) so R never needs to parse the JS content.
 *
 * Two pages load it (app.R):
 *   - the sign-in page (secure_app's tags_top): the overlay shows on the
 *     click and covers until the browser leaves for the app page --
 *     shinymanager RELOADS the page after a good sign-in;
 *   - the app page (data-pagina="app", in <head>): it keeps covering from
 *     the very first frame when the page comes from a sign-in (the mark,
 *     section 0b), and goes once the app is done (section 0).
 * T88-1b: before, the app page never had this file, so a client saw the app
 * half-built for ~30 s (the tab bar at ~15 s, data until ~50 s).
 */
(function() {
  if (window._hldCargado) return;   /* once per page: handlers never register twice */
  window._hldCargado = true;

  /* 0 -- When the overlay may go (T88). Never half-loaded:
       - the 100 % came (Phase 2 finished);
       - the client's theme came (the server's hdTema message);
       - the open tab has content and nothing in it is recalculating;
       - Shiny is not busy, and SILENCIO ms have passed since the last
         message WITH CONTENT (PERF25: esContenido() below). Empty flushes --
         a busy/idle pair, an empty values message -- do not restart it: a
         burst of them at the end of the opening and a server timer's lone
         pair (requisitions' version, the heartbeat, the bus) kept the app,
         already built, covered 2.7 s [2.0-3.3] instead of 1.5 (24 warm
         openings in the lab, reportes/PERF25_espera_final_paso0.md). Busy
         still holds it: it never goes while a flush is open;
       - the ☰ menu has at least one entry showing (T88-1c): until the
         server's tier rules arrive, a client's menu can have none, and a
         click there finds nothing (seen by ISO, T98: ~10 s on a first
         session).
     TOPE ms after the 100 % it goes anyway; TOPE_CARGA ms after the page
     loaded too (a session that breaks never sends the 100 %). Pure (state
     and a clock in, a verdict out) for tests/test_overlay_salida.R.
     VEL-CONEXION (Luis, prod 2026-12-17 23:52 UTC): at TOPE_CARGA with Shiny
     never connected, the cover does NOT go -- going showed an empty app
     with no server behind it (the laptop's Wi-Fi had dropped; the socket
     reached the server ~189 s after the page started). It says 'sin_conexion'
     and section 5d shows so and retries. Connected = conectadoAt (Shiny's
     shiny:connected, any message, or its socket OPEN -- not isConnected(),
     which in Shiny 1.11 is only !!$socket, true for a socket that never
     opens: Chrome, a WebSocket stuck in CONNECTING) or the 100 % (it came
     through the socket). A connection that comes late, after the notice,
     gets its own TOPE_CARGA from that moment. */
  window.hldSalida = {
    SILENCIO: 1500,
    TOPE: 30000,
    TOPE_CARGA: 120000,
    REINTENTO: 15000,       /* VEL-CONEXION: a look at the server every 15 s while not connected */
    REINTENTOS_MAX: 3,      /* ... and at most 3 reloads in a row from it (no reload loop) */
    /* s: {cargaAt, conectadoAt, sinConexionAt, pct100At, temaAt, busy, idleAt,
       contenidoAt, pestanaLista, menuListo}; times in ms. Without contenidoAt
       (a state from before PERF25) the silence counts from idleAt.
       'esperar' | 'quitar' | 'tope' | 'sin_conexion' */
    decidir: function(s, ahora) {
      if (!s) return 'esperar';
      var conectado = !!(s.conectadoAt || s.pct100At);
      if (s.cargaAt && !conectado && ahora - s.cargaAt >= this.TOPE_CARGA) return 'sin_conexion';
      var base = (s.sinConexionAt && s.conectadoAt) ? s.conectadoAt : s.cargaAt;
      if (base && ahora - base >= this.TOPE_CARGA) return 'tope';
      if (!s.pct100At) return 'esperar';
      if (ahora - s.pct100At >= this.TOPE) return 'tope';
      if (!s.temaAt || s.busy || !s.pestanaLista || !s.menuListo) return 'esperar';
      var calma = (typeof s.contenidoAt === 'number') ? s.contenidoAt : (s.idleAt || 0);   /* PERF25 */
      if (ahora - Math.max(calma, s.pct100At) < this.SILENCIO) return 'esperar';
      return 'quitar';
    },
    /* PERF25: whether a message from the server carries something. Not
       content: Shiny's busy bracket ({busy: 'busy'|'idle'}) and an empty
       values message ({values: {}, errors: {}, inputMessages: []}) -- the
       same rule as tests/test_t148_enlace_revocado_chromote.R's
       es_periodico(). Everything else is content (values, custom, errors,
       inputMessages, progress, recalculating, config, ...). */
    esContenido: function(m) {
      if (!m || typeof m !== 'object') return false;
      var vacio = function(x) { return x == null || (typeof x === 'object' && Object.keys(x).length === 0); };
      var hay = false;
      for (var k in m) {
        if (!Object.prototype.hasOwnProperty.call(m, k)) continue;
        if (k === 'busy') continue;
        if ((k === 'values' || k === 'errors' || k === 'inputMessages') && vacio(m[k])) continue;
        hay = true;
      }
      return hay;
    },
    /* T88-1c: whether the menu has an entry showing. links: the navbar's
       a[data-value]; estilo(el) -> its computed style. An entry is hidden
       when it or a container up to the .navbar has display:none -- the tier
       rules hide that way (the first paint's CSS, the observer's inline
       !important). The ☰ collapse panel and a closed dropdown are display:none
       too, but by design (closed, not forbidden): they do not count. */
    menuListo: function(links, estilo) {
      for (var i = 0; i < (links ? links.length : 0); i++) {
        var oculto = false;
        for (var h = links[i]; h && !(h.classList && h.classList.contains('navbar')); h = h.parentElement) {
          if (h.classList && (h.classList.contains('navbar-collapse') || h.classList.contains('dropdown-menu'))) continue;
          if (estilo(h).display === 'none') { oculto = true; break; }
        }
        if (!oculto) return true;
      }
      return false;
    }
  };

  /* 0b -- The sign-in mark: set on the click, read by the app page that the
     reload brings. sessionStorage can be missing or blocked (private mode,
     site data off): every touch is in try/catch, and without it everything
     still works -- the server's showOverlay covers instead, a bit later. */
  window.hldMarca = {
    CLAVE: 'hld-entrando',
    VIGENCIA: 180000,   /* a cold start took 57 s from the click to the app page */
    poner: function(pct, ahora) {
      try { window.sessionStorage.setItem(this.CLAVE, JSON.stringify({ t: ahora, pct: pct })); } catch (e) {}
    },
    leer: function(ahora) {
      var v = null;
      try { v = JSON.parse(window.sessionStorage.getItem(this.CLAVE) || 'null'); } catch (e) { v = null; }
      if (!v || typeof v.t !== 'number' || !(ahora - v.t >= 0 && ahora - v.t < this.VIGENCIA)) {
        this.borrar();
        return null;
      }
      return v;
    },
    borrar: function() {
      try { window.sessionStorage.removeItem(this.CLAVE); } catch (e) {}
    }
  };

  /* 0c -- Right now, while the page is still being parsed. On the app page,
     ALWAYS (PERF14): hide everything but the overlay from the first frame
     (the overlay itself is built when the DOM is ready). Every load of the
     app page starts a session that reads the data, so it is never shown
     half-built -- before, only a fresh mark covered, and a load without one
     (the mark dropped by the sign-in page's cap, an F5) showed Panorama empty
     until the server's showOverlay came ~3 s later, then the overlay again
     (Luis, prod 2026-12-10, s=8). The mark now only says where the bar was.
     On any other page: drop a mark left over (a failed sign-in, a sign-out,
     the login again). */
  var _yo = document.currentScript;
  var _esApp = !!(_yo && _yo.getAttribute('data-pagina') === 'app');
  var _cargaAt = Date.now();
  var _marca = _esApp ? window.hldMarca.leer(_cargaAt) : null;
  if (!_esApp) window.hldMarca.borrar();

  /* Never stuck: lets the page go whatever happens to the rest of this file.
     Safe to call more than once.
     PERF18 -- como: how the cover went, kept once in H.salida.soltada for
     hd_diagnostico.js ([TIEMPO] soltada=): 'cuadros' (after two frames, the
     tab showing), 'directa' (the tab hidden: no frame would come), 'tope'
     (the 120 s cap) or 'error'. Without it: from the motivo. */
  window._hldSoltar = function(motivo, como) {
    try { document.documentElement.classList.remove('hld-entrando'); } catch (e) {}
    window.hldMarca.borrar();
    var H = window._hld;
    if (H) {
      H.active = false;   /* PERF14: a click after this (the sign-in page's cap) covers and marks again */
      if (H.salidaT) { clearInterval(H.salidaT); H.salidaT = null; }
      if (H.msgT)    { clearInterval(H.msgT);    H.msgT    = null; }
      if (H.creepT)  { clearInterval(H.creepT);  H.creepT  = null; }
      if (H.salida && !H.salida.motivo) { H.salida.motivo = motivo; H.salida.quitadaAt = Date.now(); }
      if (H.salida && !H.salida.soltada) {
        H.salida.soltada = como || (motivo === 'tope_carga' ? 'tope' : motivo === 'error' ? 'error' : 'directa');
        H.salida.soltadaAt = Date.now();
      }
      H.done = true;
    }
    var ov = document.getElementById('hopdesk-loading');
    if (ov && !ov.classList.contains('hld-fadeout')) {
      ov.classList.add('hld-fadeout');
      setTimeout(function() { ov.style.display = 'none'; }, 950);
    }
    /* PERF18: hd_diagnostico.js marks the moment from this event, not from
       its own clock (Chrome slows a hidden tab's clocks down to 1 per minute) */
    try { document.dispatchEvent(new Event('hld:soltada')); } catch (e) {}
  };

  if (_esApp) {
    document.documentElement.classList.add('hld-entrando');
    var _tapa = document.createElement('style');
    _tapa.id = 'hld-entrando-css';
    _tapa.textContent =
      'html.hld-entrando{background:var(--hd-acceso-carga-fondo);}' +
      'html.hld-entrando body{background:var(--hd-acceso-carga-fondo)!important;}' +
      'html.hld-entrando body>*:not(#hopdesk-loading){visibility:hidden!important;}';
    (document.head || document.documentElement).appendChild(_tapa);
  }
  /* The safety cap, whatever happens to the rest of this file. VEL-CONEXION:
     with Shiny never connected and section 5d up, it shows the notice
     instead (5d's own watcher keeps retrying); without 5d (the DOM-ready
     part broke) it lets the page go as before. */
  window._hldConectado = function() {
    try {
      var S = window.Shiny || (typeof Shiny !== 'undefined' ? Shiny : null);
      var k = S && S.shinyapp && S.shinyapp.$socket;   /* isConnected() is only !!$socket in Shiny 1.11: a socket that never opened counts */
      if (k && k.readyState === 1) return true;          /* OPEN, for WebSocket and SockJS alike */
    } catch (e) {}
    var H = window._hld;
    return !!(H && H.salida && (H.salida.conectadoAt || H.salida.pct100At));
  };
  if (_esApp) {
    setTimeout(function() {
      if (!window._hldConectado() && typeof window._hldSinConexion === 'function') {
        try { window._hldSinConexion(); return; } catch (e) {}
      }
      window._hldSoltar('tope_carga');
    }, window.hldSalida.TOPE_CARGA);
  }

  function _cuandoListo(f) {
    if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', f);
    else f();
  }

  _cuandoListo(function() {
    try {
      _iniciar();
    } catch (e) {
      /* Whatever broke, the page must not stay covered. */
      window._hldError = String((e && e.stack) || e); if (window.console) console.error('[overlay] ', e);
      window._hldSoltar('error');
    }
  });

  function _iniciar() {
    var $ = window.jQuery;

    /* 1 -- Shared state */
    if (!window._hld) {
      window._hld = {
        ov: null, msgT: null, creepT: null, salidaT: null,
        done: false, active: false, arReadyAt: 0,
        msgs: [], mi: 0, cur: 8, target: 8,
        failObs: null
      };
    }
    var H = window._hld;
    if (!H.salida) H.salida = { cargaAt: _cargaAt, pct100At: 0, temaAt: 0, busy: false, idleAt: 0, contenidoAt: 0, pestanaLista: false };

    /* 1a -- What section 0 needs: the theme message and Shiny's busy/idle.
       A listener on shiny:message, not a second hdTema handler (that would
       replace R/tema_registro.R's). */
    $(document).on('shiny:connected', function() { _alConectar(); });
    $(document).on('shiny:message', function(e) {
      if (!H.salida.conectadoAt) _alConectar();   /* a message came: the socket is up */
      if (window.hldSalida.esContenido(e.message)) H.salida.contenidoAt = Date.now();   /* PERF25 */
      var c = e.message && e.message.custom;
      if (c && c.hdTema) { H.salida.temaAt = Date.now(); _revisarLuego(50); }   /* PERF18: the theme may be the last thing missing */
    });
    $(document).on('shiny:busy', function() { H.salida.busy = true; });
    $(document).on('shiny:idle', function() {
      H.salida.busy = false; H.salida.idleAt = Date.now();
      _revisarLuego(window.hldSalida.SILENCIO + 50);   /* PERF18: the silence may be enough by then */
    });

    /* 1b -- Texts: the dictionary (cuentas.carga.*). The sign-in page carries
       only these keys (i18n_head_parcial() in app.R), without www/i18n.js:
       a plain lookup when hdT() is not there. A missing key shows the key. */
    var hdT = window.hdT || function(k) {
      var d = window.HD_I18N || {};
      return d[k] != null ? d[k] : k;
    };

    /* 2 -- Inject CSS once (idempotent) */
    if (!document.getElementById('hld-css')) {
      var _hldCss = document.createElement('style');
      _hldCss.id  = 'hld-css';
      _hldCss.textContent = [
        '#hopdesk-loading{position:fixed;inset:0;background:var(--hd-acceso-carga-fondo);z-index:99999;',
        'display:flex;flex-direction:column;align-items:center;justify-content:center;',
        'transition:opacity .9s ease;}',
        '#hopdesk-loading.hld-fadeout{opacity:0;pointer-events:none;}',
        '.hld-logo-area{display:flex;flex-direction:column;align-items:center;margin-bottom:52px;}',
        '.hld-icon-svg{width:58px;height:58px;margin-bottom:20px;',
        'animation:hld-pulse 2.4s ease-in-out infinite;}',
        '@keyframes hld-pulse{0%,100%{opacity:.72;transform:scale(1);}',
        '50%{opacity:1;transform:scale(1.06);}}',
        '.hld-brand-name{font-size:2rem;font-weight:800;letter-spacing:.3em;',
        'color:var(--hd-acceso-carga-oro);text-transform:uppercase;}',
        '.hld-brand-tagline{font-size:.68rem;letter-spacing:.35em;color:var(--hd-acceso-carga-lema);',
        'text-transform:uppercase;margin-top:5px;}',
        '.hld-msgs{text-align:center;margin-bottom:34px;min-height:54px;}',
        '#hld-msg{font-size:1rem;font-weight:500;color:var(--hd-acceso-carga-texto);transition:opacity .35s ease;}',
        '#hld-msgsub{font-size:.82rem;font-style:italic;color:var(--hd-acceso-carga-texto-2);',
        'margin-top:5px;transition:opacity .35s ease;}',
        '.hld-bar-wrap{width:340px;max-width:82vw;}',
        '.hld-bar-track{height:3px;background:var(--hd-acceso-carga-riel);border-radius:2px;overflow:hidden;}',
        '#hld-bar{height:100%;width:8%;background:linear-gradient(90deg,var(--hd-acceso-carga-oro),var(--hd-acceso-carga-oro-claro));',
        'border-radius:2px;transition:width .9s cubic-bezier(.4,0,.2,1);}',
        '#hld-pct{font-size:.7rem;color:var(--hd-acceso-carga-pct);text-align:right;margin-top:7px;letter-spacing:.04em;}',
        '#ar-calendar.shiny-output-recalculating,',
        '#ap-calendar.shiny-output-recalculating{opacity:1!important;}'
      ].join('');
      document.head.appendChild(_hldCss);
    }

    /* 3 -- Create overlay once */
    var _existing = document.getElementById('hopdesk-loading');
    if (!_existing) {
      H.ov = document.createElement('div');
      H.ov.id = 'hopdesk-loading';
      H.ov.style.display = 'none';
      H.ov.innerHTML =
        '<div class="hld-logo-area">' +
          '<svg class="hld-icon-svg" viewBox="0 0 60 60" fill="none">' +
            '<line x1="30" y1="2"  x2="30" y2="14" style="stroke:var(--hd-acceso-carga-oro)" stroke-width="1.2"/>' +
            '<line x1="30" y1="46" x2="30" y2="58" style="stroke:var(--hd-acceso-carga-oro)" stroke-width="1.2"/>' +
            '<line x1="2"  y1="30" x2="14" y2="30" style="stroke:var(--hd-acceso-carga-oro)" stroke-width="1.2"/>' +
            '<line x1="46" y1="30" x2="58" y2="30" style="stroke:var(--hd-acceso-carga-oro)" stroke-width="1.2"/>' +
            '<path d="M30 16 L44 30 L30 44 L16 30 Z" style="stroke:var(--hd-acceso-carga-oro)" stroke-width="1.2" fill="none"/>' +
            '<circle cx="30" cy="30" r="2.5" style="fill:var(--hd-acceso-carga-oro)"/>' +
          '</svg>' +
          '<div class="hld-brand-name">HOPDESK</div>' +
          '<div class="hld-brand-tagline">' + hdT('cuentas.carga.lema') + '</div>' +
        '</div>' +
        '<div class="hld-msgs">' +
          '<div id="hld-msg"></div>' +
          '<div id="hld-msgsub"></div>' +
        '</div>' +
        '<div class="hld-bar-wrap">' +
          '<div class="hld-bar-track"><div id="hld-bar"></div></div>' +
          '<div id="hld-pct">8%</div>' +
        '</div>';
      document.body.appendChild(H.ov);
    } else {
      H.ov = _existing;
    }

    /* 4 -- Message pool: cuentas.carga.mensaje.NN.{titulo,detalle}, from 01
       while the dictionary has them. */
    var _ALL = [];
    for (var _i = 1; _i < 100; _i++) {
      var _k = 'cuentas.carga.mensaje.' + (_i < 10 ? '0' : '') + _i;
      if ((window.HD_I18N || {})[_k + '.titulo'] == null) break;
      _ALL.push({ h: hdT(_k + '.titulo'), s: hdT(_k + '.detalle') });
    }
    if (!_ALL.length) _ALL = [{ h: '', s: '' }];
    function _shuffle(a) {
      var b = a.slice();
      for (var i = b.length - 1; i > 0; i--) {
        var j = Math.floor(Math.random() * (i + 1));
        var t = b[i]; b[i] = b[j]; b[j] = t;
      }
      return b;
    }
    if (!H.msgs.length) { H.msgs = _shuffle(_ALL); }

    /* 5 -- DOM helpers */
    function _bar()   { return document.getElementById('hld-bar');    }
    function _pct()   { return document.getElementById('hld-pct');    }
    function _msgEl() { return document.getElementById('hld-msg');    }
    function _subEl() { return document.getElementById('hld-msgsub'); }

    function _setPct(p) {
      H.target = p; H.cur = p;
      if (_bar()) _bar().style.width = p + '%';
      if (_pct()) _pct().textContent = Math.round(p) + '%';
    }
    function _setMsg(obj) {
      var h = _msgEl(), s = _subEl();
      if (!h || !s) return;
      h.style.opacity = '0'; s.style.opacity = '0';
      setTimeout(function() {
        h.textContent = obj.h; s.textContent = obj.s;
        h.style.opacity = '1'; s.style.opacity = '1';
      }, 340);
    }
    function _startAnim() {
      _setMsg(H.msgs[0]);
      H.creepT = setInterval(function() {
        if (H.done || H.cur >= Math.min(H.target + 6, 93)) return;
        H.cur += 0.4;
        if (_bar()) _bar().style.width = H.cur + '%';
        if (_pct()) _pct().textContent = Math.round(H.cur) + '%';
        if (!_esApp) window.hldMarca.poner(H.cur, Date.now());   /* the app page goes on from here */
      }, 900);
      H.msgT = setInterval(function() {
        if (H.done) return;
        H.mi = (H.mi + 1) % H.msgs.length;
        _setMsg(H.msgs[H.mi]);
      }, 11000);
      /* Sign-in page only: hide after 6 min if the app page never comes. */
      if (!_esApp) setTimeout(function() {
        if (!H.done) { H.done = true; H.ov.style.display = 'none'; window.hldMarca.borrar(); }
      }, 360000);
    }
    function _hideForRetry() {
      H.ov.style.display = 'none';
      H.active = false; H.done = false;
      window.hldMarca.borrar();   /* a failed sign-in: no app page is coming */
      if (H.msgT)   { clearInterval(H.msgT);   H.msgT   = null; }
      if (H.creepT) { clearInterval(H.creepT); H.creepT = null; }
      H.msgs = _shuffle(_ALL); H.mi = 0; H.cur = 8; H.target = 8;
      if (_bar()) _bar().style.width = '8%';
      if (_pct()) _pct().textContent = '8%';
    }

    /* 5b -- The open tab: the outermost active pane. Ready when nothing in it
       is recalculating and at least one of its outputs has something drawn --
       leaving out what is hidden (it or a container up to the tab has
       display:none): an output inside a hidden panel is suspended by Shiny
       and keeps .recalculating forever (Panorama's "Publicar" outputs, seen
       in Chrome, T88-1b). Not offsetParent: Panorama's outputs are
       display:contents and have none while showing. The cover uses
       visibility:hidden, never display:none, so it hides nothing here. */
    function _oculto(e, hasta) {
      for (var h = e; h && h !== hasta; h = h.parentElement)
        if (getComputedStyle(h).display === 'none') return true;
      return false;
    }
    function _pestanaLista() {
      var panes = document.querySelectorAll('.tab-pane.active');
      var pane = null;
      for (var i = 0; i < panes.length; i++) {
        if (!panes[i].parentElement || !panes[i].parentElement.closest('.tab-pane')) { pane = panes[i]; break; }
      }
      if (!pane) return false;
      var rec = pane.querySelectorAll('.recalculating, .shiny-output-recalculating');
      for (var r = 0; r < rec.length; r++) if (!_oculto(rec[r], pane)) return false;
      var outs = pane.querySelectorAll('.shiny-bound-output');
      for (var j = 0; j < outs.length; j++) {
        if (!_oculto(outs[j], pane) && (outs[j].children.length || (outs[j].textContent || '').trim())) return true;
      }
      return false;
    }
    /* PERF18: a hidden tab draws no frame, so the two requestAnimationFrame
       waited until the person came back -- or until the 120 s cap (prod,
       2026-12-11, s=7: the data were in at ~32 s, the cover went at ~122 s).
       Hidden, the cover goes at once (nobody sees the fade); showing, after
       two frames as before. */
    function _quitar(motivo) {
      if (H.salidaT) { clearInterval(H.salidaT); H.salidaT = null; }
      if (H.ov.classList.contains('hld-fadeout')) return;
      H.salida.motivo = motivo;
      H.salida.quitadaAt = Date.now();
      if (document.visibilityState === 'hidden') { window._hldSoltar(motivo, 'directa'); return; }
      H.salida.esperaCuadros = true;
      requestAnimationFrame(function() {
        requestAnimationFrame(function() {
          window._hldSoltar(motivo, 'cuadros');
        });
      });
    }
    /* One look at the way out. The watcher runs it every 250 ms; PERF18:
       Shiny's events run it too, because Chrome slows a hidden tab's
       watcher to once a second, then once a minute -- a timer set from an
       event is not slowed that far. */
    function _revisarSalida() {
      if (!H.salidaT || H.salida.motivo) return;   /* not watching, or already decided */
      try {
        if (!H.salida.conectadoAt && window._hldConectado()) _alConectar();
        H.salida.pestanaLista = _pestanaLista();
        H.salida.menuListo = window.hldSalida.menuListo(
          document.querySelectorAll('.navbar a[data-value]'), function(e) { return getComputedStyle(e); });
        var v = window.hldSalida.decidir(H.salida, Date.now());
        if (v === 'sin_conexion') window._hldSinConexion();   /* VEL-CONEXION: stays, says so, keeps watching */
        else if (v !== 'esperar') _quitar(v);
      } catch (e) {
        window._hldError = String((e && e.stack) || e); if (window.console) console.error('[overlay] ', e);
        window._hldSoltar('error');
      }
    }
    function _revisarLuego(ms) { setTimeout(_revisarSalida, ms); }
    function _vigilarSalida() {
      if (H.salidaT) return;
      H.salidaT = setInterval(_revisarSalida, 250);
    }
    /* PERF18: the app page's tab hidden with the two frames pending: they
       never come while hidden -- the cover goes now. Shown again: one look at
       once, without waiting for the slowed-down watcher. */
    if (_esApp) document.addEventListener('visibilitychange', function() {
      try {
        if (document.visibilityState === 'hidden') {
          if (H.salida.esperaCuadros && !H.salida.soltada) window._hldSoltar(H.salida.motivo, 'directa');
        } else _revisarSalida();
      } catch (e) {}
    });

    /* 5d -- VEL-CONEXION: Shiny never connected. At TOPE_CARGA (the watcher's
       'sin_conexion', or the safety cap of section 0c) the cover stays and
       says so, the loading messages stop, and every REINTENTO ms it asks the
       server for this page (HEAD, no cache): when it answers, the page
       reloads, at most REINTENTOS_MAX times in a row (counted across the
       reloads in sessionStorage; dropped once Shiny connects). The browser's
       'online' event (the network back) reloads too, at any moment before
       Shiny connects. A connection that comes by itself, late, goes on as
       usual: the loading messages again, and its own TOPE_CARGA. */
    var REINT_CLAVE = 'hld-reintentos';
    function _reintentosLeer() {
      try { return Number(window.sessionStorage.getItem(REINT_CLAVE)) || 0; } catch (e) { return 0; }
    }
    function _reintentosPoner(n) {
      try { window.sessionStorage.setItem(REINT_CLAVE, String(n)); } catch (e) {}
    }
    function _reintentosBorrar() {
      try { window.sessionStorage.removeItem(REINT_CLAVE); } catch (e) {}
    }
    function _recargar() {
      if (H.salida.conectadoAt || H.salida.motivo) return;
      var n = _reintentosLeer();
      if (n >= window.hldSalida.REINTENTOS_MAX) {   /* no reload loop: say what to do and stop asking */
        if (H.reintentoT) { clearInterval(H.reintentoT); H.reintentoT = null; }
        _setMsg({ h: hdT('cuentas.carga.sin_conexion.titulo'), s: hdT('cuentas.carga.sin_conexion.agotado') });
        return;
      }
      _reintentosPoner(n + 1);
      try { window.location.reload(); } catch (e) {}
    }
    function _sondear() {
      if (H.salida.conectadoAt || H.salida.motivo) {
        if (H.reintentoT) { clearInterval(H.reintentoT); H.reintentoT = null; }
        return;
      }
      if (window.navigator && window.navigator.onLine === false) return;   /* no network: wait for 'online' */
      if (typeof window.fetch !== 'function') { _recargar(); return; }
      try {
        window.fetch(window.location.href, { method: 'HEAD', cache: 'no-store' })
          .then(function(r) { if (r && r.ok) _recargar(); }, function() {});
      } catch (e) {}
    }
    function _alConectar() {
      if (!H.salida.conectadoAt) H.salida.conectadoAt = Date.now();
      _reintentosBorrar();
      if (H.reintentoT) { clearInterval(H.reintentoT); H.reintentoT = null; }
      /* connected after the notice: back to the loading messages */
      if (H.salida.sinConexionAt && !H.salida.motivo && !H.msgT && !H.creepT) _startAnim();
    }
    window._hldSinConexion = function() {
      if (H.salida.sinConexionAt || H.salida.motivo || H.salida.conectadoAt) return;
      H.salida.sinConexionAt = Date.now();
      if (H.msgT)   { clearInterval(H.msgT);   H.msgT   = null; }
      if (H.creepT) { clearInterval(H.creepT); H.creepT = null; }
      _setMsg({ h: hdT('cuentas.carga.sin_conexion.titulo'), s: hdT('cuentas.carga.sin_conexion.detalle') });
      _vigilarSalida();   /* the watcher sees a late connection */
      if (!H.reintentoT) H.reintentoT = setInterval(_sondear, window.hldSalida.REINTENTO);
    };
    if (_esApp && typeof window.addEventListener === 'function') {
      try {
        window.addEventListener('online', function() {
          if (!H.salida.conectadoAt) _recargar();
        });
      } catch (e) {}
    }

    /* 5c -- The app page: the cover is already up (section 0c); show the
       overlay from where the sign-in page left the bar (8 % without a mark:
       an F5, or a mark the sign-in page dropped), and watch for the way out
       from now. */
    if (_esApp) {
      H.active = true;
      H.ov.classList.remove('hld-fadeout');
      H.ov.style.display = 'flex';
      _setPct(Math.max(8, Math.min(Number(_marca && _marca.pct) || 8, 44)));
      if (!H.msgT && !H.creepT) _startAnim();
    }
    if (_esApp) _vigilarSalida();

    /* 6 -- Intercept login button (sign-in page only; the app page has none) */
    function _wireBtn() {
      var btn = document.querySelector(
        '#shinymanager-content .btn-primary, .panel-auth .btn-primary'
      );
      if (btn && !btn._hldWired) {
        btn._hldWired = true;
        btn.addEventListener('click', function() {
          if (H.active) return;
          H.active = true;
          H.done = false;                           /* PERF14: after _hldSoltar() (a cap on this page) */
          H.ov.classList.remove('hld-fadeout');     /* the overlay shows again, as showOverlay does */
          H.ov.style.display = 'flex';
          window.hldMarca.poner(8, Date.now());
          _startAnim();
          H.failObs = new MutationObserver(function() {
            var alert = document.querySelector('.alert-danger');
            if (alert && alert.offsetParent !== null) {
              H.failObs.disconnect(); H.failObs = null;
              _hideForRetry();
              btn._hldWired = false;
              setTimeout(_wireBtn, 150);
            }
          });
          H.failObs.observe(document.body, { childList: true, subtree: true });
        });
      }
    }
    if (!_esApp) {
      var _btnObs = new MutationObserver(_wireBtn);
      _btnObs.observe(document.body, { childList: true, subtree: true });
      _wireBtn();
    }

    /* Shiny (1.11) refuses a handler that does not take exactly one argument
       ("handler must be a function that takes one argument"): every handler
       below takes one, used or not. */

    /* 7 -- showOverlay: the server says the app's session is starting. With
       the mark the overlay is already up; without it (no sessionStorage, an
       F5 on the app) it comes up here. */
    Shiny.addCustomMessageHandler('showOverlay', function(m) {
      if (H.failObs) { H.failObs.disconnect(); H.failObs = null; }
      if (H.salida.motivo) return;   /* already gone for this page: never back */
      H.done = false;
      H.ov.classList.remove('hld-fadeout');
      H.active = true;
      H.ov.style.display = 'flex';
      if (!H.msgT && !H.creepT) _startAnim();
      _vigilarSalida();
    });

    /* 8 -- loadingProgress: Phase 1 / Phase 2 progress bar */
    Shiny.addCustomMessageHandler('loadingProgress', function(d) {
      if (H.salida.motivo) return;
      _setPct(d.pct);
      if (d.pct >= 100) {
        H.done = true;
        if (!H.salida.pct100At) H.salida.pct100At = Date.now();
        _vigilarSalida();
        _revisarLuego(window.hldSalida.SILENCIO + 50);   /* PERF18: from this message, not only the watcher */
        if (H.msgT)   clearInterval(H.msgT);
        if (H.creepT) clearInterval(H.creepT);
        if (_bar()) _bar().style.width = '100%';
        if (_pct()) _pct().textContent = '100%';
        var h = _msgEl(), s = _subEl();
        if (h) h.style.opacity = '0';
        if (s) s.style.opacity = '0';
        setTimeout(function() {
          if (h) { h.textContent = hdT('cuentas.carga.listo.titulo');  h.style.opacity = '1'; }
          if (s) { s.textContent = hdT('cuentas.carga.listo.detalle'); s.style.opacity = '1'; }
        }, 380);
      }
    });

    /* 9 -- calFadeNow: nothing sends it today (app.R, ~2920-2958). Kept so a
       future server signal can still take the overlay down at once. */
    document.addEventListener('hop-cal-ready', function(e) {
      if (e.detail && e.detail.ledger === 'AR') H.arReadyAt = Date.now();
    });
    Shiny.addCustomMessageHandler('calFadeNow', function(m) { _quitar('calFadeNow'); });
  }
})();
