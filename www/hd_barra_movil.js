/* VERSIÓN MÓVIL, F2 (hopdesk_coord/tablas/tareas/MOVIL_F2_paso0_v2.md): on a
   phone (<= 768 px) the blue band keeps two buttons. ☰ is Bootstrap's own
   toggler (the menu that menu_js_pintar() paints: this file never reads or
   writes its entries; since T51 the ☰ is #hd-menu-btn, R/ui_components.R).
   ⋯ opens a full-screen sheet with everything else: the
   control bar (companies, IC, currency, month, actions), Notas del mes, the
   account and Salir. Under the band, one read-only line says which filters
   are on; touching it opens ⋯.
   The sheet MOVES the real nodes, it never clones them: every id exists once,
   no Shiny unbind/bind. A comment marks each node's exact place and the node
   goes back there when the sheet closes: ✕, Escape, a modal opening, another
   tab, the window getting wider than 768 px, pagehide. The sheet lives in the
   empty <nav id="hd-movil"> app.R puts at the end of the page, outside any
   uiOutput. On a laptop nothing here shows: the ⋯ and the summary are hidden
   by www/hd_movil.css outside its media query, and the sheet never opens. */
(function () {
  'use strict';
  if (window.__hdBarraMovil) return;           // once per page, also after a reconnect
  window.__hdBarraMovil = true;

  var MQ = window.matchMedia ? window.matchMedia('(max-width: 768px)') : null;
  function movil() { return !!(MQ && MQ.matches); }
  function t(k) { return window.hdT ? window.hdT(k) : k; }

  // What moves into the sheet, in this order, and in which section.
  var CUENTA = ['nav.navbar a.hd-solo-movil', '#navbar_user_badge', '#btn_logout'];

  var hoja = null, boton = null, resumen = null, abierta = false, mudados = [], pend = false;

  function el(tag, cls, txt) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (txt != null) e.textContent = txt;
    return e;
  }

  function construir() {
    var host = document.getElementById('hd-movil');
    // The band's row (T51: brand · ☰ · active tab, in .navbar-header).
    var cont = document.querySelector('nav.navbar .navbar-header') || document.querySelector('nav.navbar .container-fluid');
    var cb = document.querySelector('.control-bar');
    if (!host || !cont) return false;

    // ⋯ at the band's right end (its look: www/hd_movil.css, like ☰).
    boton = el('button', 'hd-band-mas', '⋯');
    boton.type = 'button';
    boton.id = 'hd-band-mas';
    boton.setAttribute('aria-label', t('comun.movil.opciones'));
    boton.setAttribute('title', t('comun.movil.opciones'));
    boton.setAttribute('aria-haspopup', 'dialog');
    boton.setAttribute('aria-expanded', 'false');
    boton.addEventListener('click', function () { abierta ? cerrar() : abrir(); });
    cont.appendChild(boton);

    // The sheet.
    hoja = el('div', 'hd-hoja');
    hoja.id = 'hd-hoja';
    hoja.hidden = true;
    hoja.setAttribute('role', 'dialog');
    hoja.setAttribute('aria-modal', 'true');
    hoja.setAttribute('aria-labelledby', 'hd-hoja-titulo');
    var cab = el('div', 'hd-hoja-cabeza');
    var tit = el('h2', 'hd-hoja-titulo', t('comun.movil.opciones'));
    tit.id = 'hd-hoja-titulo';
    var x = el('button', 'btn hd-hoja-cerrar', '✕');
    x.type = 'button';
    x.setAttribute('aria-label', t('comun.cerrar'));
    x.addEventListener('click', cerrar);
    cab.appendChild(tit); cab.appendChild(x);
    hoja.appendChild(cab);
    ['filtros', 'cuenta'].forEach(function (nombre) {   // their words: rotular()
      var sec = el('section', 'hd-hoja-sec');
      sec.setAttribute('data-sec', nombre);
      sec.appendChild(el('h3', 'hd-hoja-sub'));
      sec.appendChild(el('div', 'hd-hoja-cuerpo'));
      if (nombre === 'filtros') { var v = el('p', 'hd-hoja-vacio'); v.hidden = true; sec.appendChild(v); }
      hoja.appendChild(sec);
    });
    host.appendChild(hoja);
    hoja.addEventListener('keydown', function (e) { if (e.key === 'Escape') cerrar(); });
    // "Notas del mes" opens its own panel: the sheet gets out of the way.
    hoja.addEventListener('click', function (e) { if (e.target.closest && e.target.closest('a.hd-solo-movil')) cerrar(); });

    // The summary line, where the control bar is.
    if (cb && cb.parentNode) {
      resumen = el('button', 'hd-resumen-filtros');
      resumen.type = 'button';
      resumen.id = 'hd-resumen-filtros';
      resumen.setAttribute('aria-label', t('comun.movil.resumen'));
      resumen.addEventListener('click', abrir);
      cb.parentNode.insertBefore(resumen, cb);
      // The bar's own changes (pills, IC, currency, month; a tab hiding it).
      new MutationObserver(programarResumen).observe(cb, {
        attributes: true, attributeFilter: ['style', 'class'], subtree: true, childList: true, characterData: true });
      cb.addEventListener('change', programarResumen);
      pintarResumen();
    }
    rotular();
    return true;
  }

  // The words, again whenever they may have arrived late (the dictionary
  // comes with the page's <head> or with the first table).
  function rotular() {
    if (!hoja) return;
    boton.setAttribute('aria-label', t('comun.movil.opciones'));
    boton.setAttribute('title', t('comun.movil.opciones'));
    hoja.querySelector('.hd-hoja-titulo').textContent = t('comun.movil.opciones');
    hoja.querySelector('.hd-hoja-cerrar').setAttribute('aria-label', t('comun.cerrar'));
    hoja.querySelector('[data-sec="filtros"] .hd-hoja-sub').textContent = t('comun.movil.filtros');
    hoja.querySelector('[data-sec="cuenta"] .hd-hoja-sub').textContent = t('comun.movil.cuenta');
    hoja.querySelector('.hd-hoja-vacio').textContent = t('comun.movil.sin_filtros');
    if (resumen) resumen.setAttribute('aria-label', t('comun.movil.resumen'));
  }

  // ── Moving, never cloning ───────────────────────────────────────────────
  function mudar(nodo, destino) {
    if (!nodo || !nodo.parentNode) return;
    var marca = document.createComment('hd-hoja');
    nodo.parentNode.insertBefore(marca, nodo);
    mudados.push({ nodo: nodo, marca: marca });
    destino.appendChild(nodo);
  }
  function devolver() {
    for (var i = mudados.length - 1; i >= 0; i--) {
      var m = mudados[i];
      if (m.marca.parentNode) { m.marca.parentNode.insertBefore(m.nodo, m.marca); m.marca.parentNode.removeChild(m.marca); }
      else document.getElementById('hd-movil').appendChild(m.nodo);   // its place is gone: kept, out of sight
    }
    mudados = [];
  }

  // Shiny re-checks which outputs show on these events (its own listeners).
  function avisarShiny(ev) { if (window.jQuery) window.jQuery(hoja).trigger(ev); }

  function abrir() {
    if (abierta || !movil() || !hoja) return;
    // ☰'s panel, if open, closes (its own button: R/ui_components.R owns it).
    var nav = document.querySelector('nav.navbar.hd-menu-abierto'), mb = document.getElementById('hd-menu-btn');
    if (nav && mb) mb.click();
    var filtros = hoja.querySelector('[data-sec="filtros"] .hd-hoja-cuerpo');
    var cuenta = hoja.querySelector('[data-sec="cuenta"] .hd-hoja-cuerpo');
    var cb = document.querySelector('.control-bar');
    if (cb) { mudar(cb, filtros); cb.classList.add('hd-en-hoja', 'hd-cb-abierta'); }
    hoja.querySelector('.hd-hoja-vacio').hidden = !!cb && cb.style.display !== 'none';
    CUENTA.forEach(function (sel) { mudar(document.querySelector(sel), cuenta); });
    rotular();
    hoja.hidden = false;
    abierta = true;
    document.documentElement.classList.add('hd-hoja-abierta');
    boton.setAttribute('aria-expanded', 'true');
    avisarShiny('shown');
    hoja.querySelector('.hd-hoja-cerrar').focus();
  }

  function cerrar() {
    if (!abierta) return;
    var cb = document.querySelector('.control-bar');
    if (cb) cb.classList.remove('hd-en-hoja', 'hd-cb-abierta');
    devolver();
    hoja.hidden = true;
    abierta = false;
    document.documentElement.classList.remove('hd-hoja-abierta');
    boton.setAttribute('aria-expanded', 'false');
    avisarShiny('hidden');
    pintarResumen();
  }

  // ── The summary: "NTS · NG · Sin IC · MXN · diciembre 2026" ────────────
  function valorCampo(c) {
    if (!c) return '';
    var it = c.querySelector('.selectize-input .item');
    if (it) return it.textContent.trim();
    var s = c.querySelector('select');
    if (s && s.selectedIndex >= 0) return (s.options[s.selectedIndex].textContent || '').trim();
    var i = c.querySelector('input[type="text"], input:not([type])');
    return i ? (i.value || '').trim() : '';
  }
  function pintarResumen() {
    pend = false;
    if (!resumen) return;
    var cb = document.querySelector('.control-bar');
    var oculta = !cb || cb.style.display === 'none';
    resumen.hidden = oculta;
    if (oculta) return;
    var partes = Array.prototype.map.call(cb.querySelectorAll('.emp-toggle-btn.active'), function (b) { return b.textContent.trim(); });
    var ic = cb.querySelector('#ic_mode input:checked');
    if (ic && ic.labels && ic.labels[0]) partes.push(ic.labels[0].textContent.trim());
    [valorCampo(cb.querySelector('.cb-currency')), valorCampo(cb.querySelector('.cb-month'))].forEach(function (v) { if (v) partes.push(v); });
    var txt = partes.filter(Boolean).join(' · ');
    if (resumen.textContent !== txt) resumen.textContent = txt;
  }
  function programarResumen() {
    if (pend) return;
    pend = true;
    requestAnimationFrame(pintarResumen);
  }

  function iniciar() {
    if (!construir()) return;
    if (MQ) {
      var cambio = function () { if (!movil()) cerrar(); };
      if (MQ.addEventListener) MQ.addEventListener('change', cambio); else MQ.addListener(cambio);
    }
    window.addEventListener('pagehide', cerrar);
    if (window.jQuery) {
      window.jQuery(document).one('shiny:connected', rotular);
      // Another tab of the band, or a modal (an action button's dialog): the nodes go home first.
      window.jQuery(document).on('shown.bs.tab', function (e) { if (window.jQuery(e.target).closest('nav.navbar').length) cerrar(); });
      window.jQuery(document).on('show.bs.modal', cerrar);
    }
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', iniciar);
  else iniciar();
})();
