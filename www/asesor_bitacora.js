// «Bitácora del asesor» (R/asesor_bitacora_visor.R, part 2b-2).
// The watermark: each .abv-marca is filled with tiles that say its
// data-texto («account · client», from the server) and the browser's date
// and time, repainted every minute and whenever its size changes.
// The signature on copied text: a copy whose selection touches an
// .abv-zona gets the zone's data-firma at the end ({fecha} = the browser's
// date and time), and the server is told how many characters and from
// which question (data-n), never the text.
// Part 3c: print attempts and the capture key (see the end).
(function () {
  'use strict';
  var ANCHO = 288, ALTO = 96;   // one tile, px (asesor_bitacora.css)
  function d2(n) { return (n < 10 ? '0' : '') + n; }
  function ahora() {
    var d = new Date();
    return d.getFullYear() + '-' + d2(d.getMonth() + 1) + '-' + d2(d.getDate()) + ' ' + d2(d.getHours()) + ':' + d2(d.getMinutes());
  }

  function pintar(m) {
    var txt = (m.getAttribute('data-texto') || '') + ' · ' + ahora();
    var n = Math.max(1, Math.ceil(m.clientWidth / ANCHO)) * Math.max(1, Math.ceil(m.clientHeight / ALTO));
    if (m.__abvTxt === txt && m.childElementCount === n) return;
    while (m.childElementCount > n) m.removeChild(m.lastChild);
    while (m.childElementCount < n) m.appendChild(document.createElement('span'));
    if (m.__abvTxt !== txt || m.__abvN !== n)
      for (var i = 0; i < m.children.length; i++) m.children[i].setAttribute('data-t', txt);
    m.__abvTxt = txt; m.__abvN = n;
  }
  var tamano = window.ResizeObserver ? new ResizeObserver(function (es) {
    es.forEach(function (e) { pintar(e.target); });
  }) : null;
  function barrer() {
    var ms = document.querySelectorAll('.abv-marca');
    for (var i = 0; i < ms.length; i++) {
      var m = ms[i];
      if (!m.__abvVisto) { m.__abvVisto = true; if (tamano) tamano.observe(m); }
      m.__abvTxt = null;   // the server may have sent a new account or client
      pintar(m);
    }
  }
  setInterval(function () {
    var ms = document.querySelectorAll('.abv-marca');
    for (var i = 0; i < ms.length; i++) pintar(ms[i]);
  }, 60000);
  if (window.jQuery) jQuery(document).on('shiny:value', function () { setTimeout(barrer, 0); });
  document.addEventListener('DOMContentLoaded', barrer);

  function elemento(nodo) { return nodo && nodo.nodeType !== 1 ? nodo.parentNode : nodo; }
  document.addEventListener('copy', function (e) {
    var sel = window.getSelection ? window.getSelection() : null;
    var texto = sel ? String(sel) : '';
    if (!texto || !e.clipboardData) return;
    var zona = null, zs = document.querySelectorAll('.abv-zona');
    for (var i = 0; i < zs.length && !zona; i++) if (sel.containsNode(zs[i], true)) zona = zs[i];
    if (!zona) return;
    var firma = (zona.getAttribute('data-firma') || '').split('{fecha}').join(ahora());
    e.clipboardData.setData('text/plain', texto + '\r\n\r\n' + firma);
    e.preventDefault();
    var el = elemento(sel.anchorNode), q = el && el.closest ? el.closest('[data-n]') : null;
    var n = q && zona.contains(q) ? parseInt(q.getAttribute('data-n'), 10) : null;
    var id = zona.getAttribute('data-input');
    if (id && window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(id, { caracteres: texto.length, n: isNaN(n) ? null : n, t: Date.now() }, { priority: 'event' });
  });

  // Part 3c. A print attempt (Ctrl+P / Cmd+P, or the browser's own print)
  // and the capture key are told to the server by the zone on screen, once
  // per attempt (the key and beforeprint both fire on one Ctrl+P). The print
  // stylesheet hides the content under a temporary access.
  function zonaVisible() {
    var zs = document.querySelectorAll('.abv-zona');
    for (var i = 0; i < zs.length; i++) if (zs[i].getClientRects().length) return zs[i];
    return null;
  }
  function avisar(atributo, datos) {
    var z = zonaVisible(), id = z ? z.getAttribute(atributo) : null;
    if (!id || !window.Shiny || !Shiny.setInputValue) return;
    datos.t = Date.now();
    Shiny.setInputValue(id, datos, { priority: 'event' });
  }
  var ultimaImpresion = 0;
  function imprimir(via) {
    var t = Date.now();
    if (t - ultimaImpresion < 3000) return;
    ultimaImpresion = t;
    avisar('data-imprimir', { via: via });
  }
  document.addEventListener('keydown', function (e) {
    if ((e.ctrlKey || e.metaKey) && !e.altKey && (e.key === 'p' || e.key === 'P')) imprimir('teclado');
  }, true);
  window.addEventListener('beforeprint', function () { imprimir('navegador'); });
  document.addEventListener('keyup', function (e) {
    if (e.key === 'PrintScreen') avisar('data-captura', {});
  }, true);
})();
