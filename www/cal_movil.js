/* =============================================================================
   www/cal_movil.js  (MÓVIL F2 punto 4) -- the Calendario on a phone
   At 768 px or less, touching a day no longer opens the day's window: it marks
   the day and lists, under the month, what the day's own tile already holds
   (calendar_html() in R/global.R: its rows, «+ n más» and the total). The
   button under the list opens the day's window as before (the tile's own
   onclick, cal_click). When the calendar is drawn again (month, currency,
   Cobros/Pagos) the same date stays chosen, or today, or nothing.
   A laptop is untouched: nothing here runs above 768 px.
   ============================================================================= */
(function () {
  'use strict';
  var MQ = window.matchMedia('(max-width: 768px)');
  var elegido = null;     // 'YYYY-MM-DD' of the chosen day
  var dejarPasar = false; // the button lets one click reach the tile's onclick

  function tieneT() { return typeof window.hdT === 'function'; }   // the dictionary (hdT), literal keys below (t118)
  function fechaDe(tile) {
    var m = /date: '(\d{4}-\d{2}-\d{2})'/.exec(tile.getAttribute('onclick') || '');
    return m ? m[1] : null;
  }
  function tituloDe(fecha) {
    var p = fecha.split('-'), d = new Date(+p[0], +p[1] - 1, +p[2]);
    try {
      return d.toLocaleDateString(document.documentElement.lang || 'es',
                                  { weekday: 'long', day: 'numeric', month: 'long' });
    } catch (e) { return fecha; }
  }

  function pintar(grid, tile) {
    var outer = grid.closest('.cal-outer') || grid.parentNode;
    var panel = outer.querySelector('.cal-movil-dia');
    if (!panel) {
      panel = document.createElement('div');
      panel.className = 'cal-movil-dia';
      panel.setAttribute('aria-live', 'polite');
      var w = grid.closest('.cal-grid-wrapper') || grid;
      w.parentNode.insertBefore(panel, w.nextSibling);
    }
    Array.prototype.forEach.call(outer.querySelectorAll('.cal-tile.cal-movil-sel'), function (x) { x.classList.remove('cal-movil-sel'); });
    if (!tile) { panel.hidden = true; return; }
    tile.classList.add('cal-movil-sel');
    panel.hidden = false;
    panel.textContent = '';
    var titulo = document.createElement('div');
    titulo.className = 'cal-movil-dia-titulo';
    titulo.textContent = tituloDe(fechaDe(tile));
    panel.appendChild(titulo);
    var filas = tile.querySelector('.cal-rows'), total = tile.querySelector('.cal-total');
    if (filas) {
      panel.appendChild(filas.cloneNode(true));
      if (total) panel.appendChild(total.cloneNode(true));
      var ver = document.createElement('button');
      ver.type = 'button';
      ver.className = 'btn btn-outline-secondary btn-sm cal-movil-dia-ver';
      ver.textContent = tieneT() ? window.hdT('comun.calendario.movil_ver_dia') : '';
      ver.addEventListener('click', function () { dejarPasar = true; tile.click(); dejarPasar = false; });
      panel.appendChild(ver);
    } else {
      var vacio = document.createElement('div');
      vacio.className = 'cal-movil-dia-vacio';
      vacio.textContent = tieneT() ? window.hdT('comun.calendario.movil_sin') : '';
      panel.appendChild(vacio);
    }
  }

  // The tile for a date in a grid, or today's, or none.
  function tileDe(grid, fecha) {
    var tiles = grid.querySelectorAll('.cal-tile:not(.cal-tile--empty)');
    for (var i = 0; i < tiles.length; i++) if (fecha && fechaDe(tiles[i]) === fecha) return tiles[i];
    return grid.querySelector('.cal-tile--today');
  }
  function alDibujar() {
    if (!MQ.matches) return;
    Array.prototype.forEach.call(document.querySelectorAll('.cal-outer .cal-grid'), function (grid) {
      if (grid.dataset.calMovil === '1') return;
      grid.dataset.calMovil = '1';
      var tile = tileDe(grid, elegido);
      if (tile) elegido = fechaDe(tile);
      pintar(grid, tile);
    });
  }

  // Capture: runs before the tile's inline onclick, and keeps it from running.
  document.addEventListener('click', function (ev) {
    if (!MQ.matches || dejarPasar) return;
    var tile = ev.target.closest && ev.target.closest('.cal-outer .cal-tile');
    if (!tile || tile.classList.contains('cal-tile--empty')) return;
    ev.stopPropagation();
    ev.preventDefault();
    elegido = fechaDe(tile);
    pintar(tile.closest('.cal-grid'), tile);
  }, true);

  // Sliding the month sideways: left = next month, right = the one before.
  // It sends month_sel, the same input the month picker sends (hopMPickSel,
  // R/ui_components.R). A slide is mostly sideways and at least 50 px.
  var toque = null;
  document.addEventListener('touchstart', function (ev) {
    toque = null;
    if (!MQ.matches || ev.touches.length !== 1 || !ev.target.closest || !ev.target.closest('.cal-outer .cal-grid')) return;
    toque = { x: ev.touches[0].clientX, y: ev.touches[0].clientY, grid: ev.target.closest('.cal-grid') };
  }, { passive: true });
  document.addEventListener('touchend', function (ev) {
    if (!toque || !ev.changedTouches.length) return;
    var dx = ev.changedTouches[0].clientX - toque.x, dy = ev.changedTouches[0].clientY - toque.y, grid = toque.grid;
    toque = null;
    if (Math.abs(dx) < 50 || Math.abs(dx) < 2 * Math.abs(dy)) return;
    var una = grid.querySelector('.cal-tile:not(.cal-tile--empty)'), f = una && fechaDe(una);
    if (!f || !window.Shiny) return;
    var p = f.split('-'), d = new Date(+p[0], +p[1] - 1 + (dx < 0 ? 1 : -1), 1);
    var mes = d.getFullYear() + '-' + String(d.getMonth() + 1).padStart(2, '0') + '-01';
    Shiny.setInputValue('month_sel', mes, { priority: 'event' });
  }, { passive: true });

  new MutationObserver(alDibujar).observe(document.documentElement, { childList: true, subtree: true });
  // Turning to a phone width (or back) after the calendar was drawn.
  var alCambiar = function () {
    Array.prototype.forEach.call(document.querySelectorAll('.cal-outer .cal-grid'), function (g) { delete g.dataset.calMovil; });
    if (MQ.matches) alDibujar();
    else Array.prototype.forEach.call(document.querySelectorAll('.cal-movil-sel'), function (x) { x.classList.remove('cal-movil-sel'); });
  };
  if (MQ.addEventListener) MQ.addEventListener('change', alCambiar); else MQ.addListener(alCambiar);
  if (document.readyState !== 'loading') alDibujar(); else document.addEventListener('DOMContentLoaded', alDibujar);
})();
