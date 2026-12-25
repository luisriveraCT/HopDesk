/* www/panel_lateral.js -- the side panel shared by the Asesor and Notas
 * (R/panel_lateral.R). Each panel: <div class="hd-panel" data-estado=...>.
 *
 *   abrir(id)    open it (a narrow screen hides any other open one);
 *   ocultar(id)  hide it and leave its two bubbles (icon: open again; «x»:
 *                close) in #hd-burbujas, bottom-right: left of an open
 *                right panel, above Shiny's notices (--hd-avisos-alto);
 *   cerrar(id)   close it, nothing left;
 *   alternar(id) open -> close, otherwise open (the Calendar's «Notas del mes»);
 *   ancho        drag the inner edge: min/initial/max from #hd-burbujas's
 *                data-* (280 / 340 / 0.5 of the window), remembered per
 *                panel in localStorage («hdPanelAncho:<id>»).
 * Every change of state goes to the server as input hdpanel_<id> ("-" as
 * "_"), and the server can open one with the «hd-panel» message.
 * A panel with data-cerrable="0" is never closed: cerrar() hides it, its
 * bubbles have no «x» and go first in the dock, and iniciar() hides it (so
 * its bubble shows) as soon as the page has it.
 * No text of its own: the bubbles' labels are data-* the server drew.
 */
(function () {
  if (window.hdPanel) return;

  var ANGOSTO = '(max-width: 767.98px)';
  function panel(id) { return document.getElementById(id); }
  function dock() { return document.getElementById('hd-burbujas'); }
  function angosto() { return !!(window.matchMedia && window.matchMedia(ANGOSTO).matches); }
  function num(v, d) { var n = parseFloat(v); return isNaN(n) ? d : n; }

  var P = window.hdPanel = {
    estado: function (id) { var p = panel(id); return p ? p.getAttribute('data-estado') : null; },

    /* the width within its limits, for a window of `ventana` px (pure) */
    limitar: function (ancho, ventana, minimo, maximo) {
      var tope = Math.max(minimo, Math.floor(ventana * maximo));
      return Math.round(Math.min(tope, Math.max(minimo, ancho)));
    },

    poner: function (id, estado) {
      var p = panel(id);
      if (!p) return false;
      p.setAttribute('data-estado', estado);
      /* A closed panel is display:none and Shiny does not draw an output it
         believes hidden: tell it, as Bootstrap's tabs do. */
      if (window.jQuery) window.jQuery(p).trigger(estado === 'abierto' ? 'shown' : 'hidden');
      P.burbujas(id, estado === 'oculto');
      if (p.classList.contains('hd-panel-der')) P.anchoDer();
      if (window.Shiny && Shiny.setInputValue)
        Shiny.setInputValue('hdpanel_' + id.replace(/-/g, '_'), estado, { priority: 'event' });
      return false;
    },

    abrir: function (id) {
      var p = panel(id);
      if (!p) return false;
      if (angosto()) {
        var otros = document.querySelectorAll('.hd-panel[data-estado="abierto"]');
        for (var i = 0; i < otros.length; i++) if (otros[i].id !== id) P.poner(otros[i].id, 'oculto');
      }
      P.aplicarAncho(id);
      P.poner(id, 'abierto');
      /* the field may come a moment later, when Shiny draws the panel */
      if (!angosto()) {
        var intentos = 0, enfocar = function () {
          var foco = p.querySelector('textarea, input[type="text"]');
          if (foco) { try { foco.focus(); } catch (e) {} return; }
          if (++intentos < 40 && p.getAttribute('data-estado') === 'abierto') setTimeout(enfocar, 150);
        };
        setTimeout(enfocar, 0);
      }
      return false;
    },
    cerrable: function (id) { var p = panel(id); return !p || p.getAttribute('data-cerrable') !== '0'; },
    ocultar: function (id) { return P.poner(id, 'oculto'); },
    cerrar: function (id) { return P.poner(id, P.cerrable(id) ? 'cerrado' : 'oculto'); },
    alternar: function (id) { return P.estado(id) === 'abierto' ? P.cerrar(id) : P.abrir(id); },

    /* panels that can't be closed: hidden, with their bubble, from the start */
    iniciar: function () {
      var ps = document.querySelectorAll('.hd-panel[data-cerrable="0"]');
      for (var i = 0; i < ps.length; i++) {
        var p = ps[i];
        if (p.getAttribute('data-cerrable') !== '0' || !p.id) continue;
        if (p.getAttribute('data-estado') !== 'abierto' && !document.getElementById('hd-burbuja-' + p.id)) P.poner(p.id, 'oculto');
      }
    },

    /* the two bubbles of a hidden panel (none otherwise) */
    burbujas: function (id, mostrar) {
      var d = dock();
      if (!d) return;
      var par = document.getElementById('hd-burbuja-' + id);
      if (!mostrar) { if (par && par.parentNode) par.parentNode.removeChild(par); return; }
      if (par) return;
      var p = panel(id);
      var titulo = p.getAttribute('data-titulo') || '';
      par = document.createElement('div');
      par.id = 'hd-burbuja-' + id;
      par.className = 'hd-burbuja-par';
      var abrir = document.createElement('button');
      abrir.type = 'button';
      abrir.className = 'btn btn-primary hd-burbuja';
      abrir.innerHTML = p.getAttribute('data-icono') || '';
      abrir.title = (d.getAttribute('data-abrir') || '') + ' ' + titulo;
      abrir.setAttribute('aria-label', abrir.title);
      abrir.onclick = function () { return P.abrir(id); };
      var x = document.createElement('button');
      x.type = 'button';
      x.className = 'btn btn-secondary hd-burbuja hd-burbuja-x';
      x.innerHTML = '&times;';
      x.title = (d.getAttribute('data-cerrar') || '') + ' ' + titulo;
      x.setAttribute('aria-label', x.title);
      x.onclick = function () { return P.cerrar(id); };
      par.appendChild(abrir);
      if (P.cerrable(id)) { par.appendChild(x); d.appendChild(par); }
      else if (d.firstChild && d.insertBefore) d.insertBefore(par, d.firstChild);
      else d.appendChild(par);
    },

    limites: function () {
      var d = dock();
      return {
        minimo: num(d && d.getAttribute('data-minimo'), 280),
        inicial: num(d && d.getAttribute('data-inicial'), 340),
        maximo: num(d && d.getAttribute('data-maximo'), 0.5)
      };
    },
    aplicarAncho: function (id) {
      var p = panel(id);
      if (!p || angosto()) return;
      var L = P.limites(), guardado = null;
      try { guardado = window.localStorage.getItem('hdPanelAncho:' + id); } catch (e) {}
      var a = P.limitar(num(guardado, L.inicial), window.innerWidth, L.minimo, L.maximo);
      p.style.width = a + 'px';
      if (p.classList.contains('hd-panel-der')) P.anchoDer();
    },
    /* where the bubbles go while a right panel is open (CSS var) */
    anchoDer: function () {
      var p = document.querySelector('.hd-panel-der[data-estado="abierto"]');
      var a = p ? p.getBoundingClientRect().width : 0;
      document.documentElement.style.setProperty('--hd-panel-der-ancho', Math.round(a) + 'px');
    },
    /* the bubbles stand above Shiny's notices (bottom-right): their height */
    avisos: function () {
      var n = document.getElementById('shiny-notification-panel');
      var h = n && n.children.length ? n.getBoundingClientRect().height : 0;
      document.documentElement.style.setProperty('--hd-avisos-alto', Math.round(h) + 'px');
    }
  };

  /* Shiny creates its notice panel on the first notice, as a child of body */
  function vigilarAvisos() {
    var visto = null, ro = window.ResizeObserver ? new ResizeObserver(P.avisos) : null;
    function enganchar() {
      var n = document.getElementById('shiny-notification-panel');
      if (!n || n === visto) return;
      visto = n;
      if (ro) ro.observe(n);
      else new MutationObserver(P.avisos).observe(n, { childList: true, subtree: true });
      P.avisos();
    }
    if (window.MutationObserver) new MutationObserver(enganchar).observe(document.body, { childList: true });
    enganchar();
  }
  if (document.body) vigilarAvisos(); else document.addEventListener('DOMContentLoaded', vigilarAvisos);

  /* the server opens a panel: session$sendCustomMessage("hd-panel", ...) */
  function alListo() {
    if (window.Shiny && Shiny.addCustomMessageHandler)
      Shiny.addCustomMessageHandler('hd-panel', function (m) {
        var pasos = { abrir: 1, ocultar: 1, cerrar: 1, alternar: 1 };
        if (m && m.id && pasos[m.paso] === 1) P[m.paso](m.id);
      });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) alListo();
  else document.addEventListener('DOMContentLoaded', alListo);

  /* a panel that can't be closed shows its bubble as soon as the page has it
     (now, at DOMContentLoaded, and when Shiny draws one later) */
  P.iniciar();
  document.addEventListener('DOMContentLoaded', P.iniciar);
  var jqDoc = window.jQuery ? window.jQuery(document) : null;
  if (jqDoc && jqDoc.on) jqDoc.on('shiny:connected shiny:value', function () { setTimeout(P.iniciar, 0); });

  /* dragging the inner edge */
  document.addEventListener('mousedown', function (e) {
    var b = e.target;
    if (!b || !b.classList || !b.classList.contains('hd-panel-borde')) return;
    var p = b.parentNode, id = p.id, izq = p.classList.contains('hd-panel-izq'), der = !izq;
    var x0 = e.clientX, a0 = p.getBoundingClientRect().width, L = P.limites();
    e.preventDefault();
    p.classList.add('arrastrando');
    function mover(ev) {
      var d = izq ? ev.clientX - x0 : x0 - ev.clientX;
      p.style.width = P.limitar(a0 + d, window.innerWidth, L.minimo, L.maximo) + 'px';
      if (der) P.anchoDer();
    }
    function soltar() {
      document.removeEventListener('mousemove', mover);
      document.removeEventListener('mouseup', soltar);
      p.classList.remove('arrastrando');
      try { window.localStorage.setItem('hdPanelAncho:' + id, String(Math.round(p.getBoundingClientRect().width))); } catch (er) {}
    }
    document.addEventListener('mousemove', mover);
    document.addEventListener('mouseup', soltar);
  });

  /* a window made smaller keeps every open panel within half of it */
  window.addEventListener('resize', function () {
    var abiertos = document.querySelectorAll('.hd-panel[data-estado="abierto"]');
    for (var i = 0; i < abiertos.length; i++) P.aplicarAncho(abiertos[i].id);
  });
})();
