// =============================================================================
// www/requisiciones_barra.js
// PENDIENTES 2026-12-21 (espacio y finura): «Sólo mías» and «Ocultar pagadas»
// live in the list's filter row, next to «Exportar a Excel». The switches are
// Shiny inputs written once by requisicionesUI (.hdreq-interruptores, hidden
// until placed); hd_table rebuilds its row on every full render, so the same
// node (same input, same binding, same state) is put back each time, before
// the counter. Without hd_table's row nothing moves and they stay hidden.
// =============================================================================
(function () {
  var vistos = [];
  function colocar(el) {
    var root = document.getElementById(el.getAttribute('data-hdreq-tabla'));
    var barra = root && root.querySelector(':scope > .hdt-barra');
    if (!barra || el.parentNode === barra) return;
    barra.insertBefore(el, barra.querySelector(':scope > .hdt-contador'));
    barra.hidden = false;
  }
  function preparar() {
    document.querySelectorAll('.hdreq-interruptores[data-hdreq-tabla]').forEach(function (el) {
      if (vistos.indexOf(el) >= 0) return;
      var root = document.getElementById(el.getAttribute('data-hdreq-tabla'));
      if (!root) return;
      vistos.push(el);
      new MutationObserver(function () { colocar(el); }).observe(root, { childList: true });
      colocar(el);
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', preparar);
  else preparar();
  if (window.jQuery) window.jQuery(document).on('shiny:connected', preparar);
})();
