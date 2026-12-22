// =============================================================================
// www/panorama.js — Panorama (front B). Only presentation: the feed chips,
// the Destacados carousel, the bell's jump and the SAP refresh shortcut.
// Nothing here decides what a user may see: the server sends only their avisos.
// =============================================================================
(function () {
  'use strict';
  var ROTAR_MS = 12000;
  var quieto = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  function mostrar(carrusel, i) {
    var slides = carrusel.querySelectorAll('.pan-destacado');
    var puntos = carrusel.querySelectorAll('.pan-punto-nav');
    if (!slides.length) return;
    i = ((i % slides.length) + slides.length) % slides.length;
    slides.forEach(function (s, k) { s.classList.toggle('activa', k === i); });
    puntos.forEach(function (p, k) {
      p.classList.toggle('activo', k === i);
      p.setAttribute('aria-current', k === i ? 'true' : 'false');
    });
    carrusel.dataset.i = i;
  }

  // One timer for the page; a re-rendered carousel is picked up on the next tick.
  setInterval(function () {
    if (quieto || document.hidden) return;
    document.querySelectorAll('.hd-panorama .pan-carrusel').forEach(function (c) {
      if (c.matches(':hover') || c.contains(document.activeElement)) return;
      if (c.querySelectorAll('.pan-destacado').length < 2) return;
      mostrar(c, (parseInt(c.dataset.i || '0', 10) || 0) + 1);
    });
  }, ROTAR_MS);

  function filtrar(chip) {
    var tarjeta = chip.closest('.pan-feed');
    if (!tarjeta) return;
    var tipo = chip.getAttribute('data-tipo');
    tarjeta.querySelectorAll('.pan-chip').forEach(function (c) {
      c.setAttribute('aria-pressed', c === chip ? 'true' : 'false');
    });
    tarjeta.querySelectorAll('.pan-item').forEach(function (it) {
      if (it.classList.contains('pan-item--mas')) return;   // T95b: behind "ver N más" until asked
      it.hidden = !(tipo === 'todo' || it.getAttribute('data-tipo') === tipo);
    });
    // T95b: a block left with nothing shown hides with its title.
    tarjeta.querySelectorAll('.pan-bloque').forEach(function (b) {
      b.hidden = !b.querySelector('.pan-item:not([hidden])');
    });
    tarjeta.dataset.filtro = tipo;
  }

  // T95b: on a phone, swiping an aviso left (past 35% of its width) takes it
  // off your view -- the same as its x, so the server decides and Deshacer
  // works the same. Only items the server marked data-descartable.
  var toque = null;
  document.addEventListener('pointerdown', function (e) {
    if (e.pointerType === 'mouse') return;
    var it = e.target.closest('.hd-panorama .pan-item[data-descartable]');
    if (!it) return;
    toque = { it: it, x: e.clientX, y: e.clientY, dx: 0 };
  });
  document.addEventListener('pointermove', function (e) {
    if (!toque) return;
    var dx = e.clientX - toque.x, dy = e.clientY - toque.y;
    if (Math.abs(dy) > Math.abs(dx)) return;   // a scroll, not a swipe
    toque.dx = Math.min(0, dx);
    toque.it.classList.add('pan-item--deslizando');
    toque.it.style.transform = 'translateX(' + toque.dx + 'px)';
  });
  function soltar() {
    if (!toque) return;
    var t = toque; toque = null;
    t.it.classList.remove('pan-item--deslizando');
    var x = t.it.querySelector('.pan-item-x');
    if (x && t.dx < -0.35 * t.it.offsetWidth) x.click();
    else t.it.style.transform = '';
  }
  document.addEventListener('pointerup', soltar);
  document.addEventListener('pointercancel', soltar);

  // Publicar: its three sections (Nueva, Publicadas, Alertas del equipo).
  function seccion(boton) {
    var grupo = boton.closest('.pan-publicar');
    if (!grupo) return;
    grupo.querySelectorAll('.pan-pestana').forEach(function (b) {
      var on = b === boton;
      b.setAttribute('aria-selected', on ? 'true' : 'false');
      var s = document.getElementById(b.getAttribute('data-seccion'));
      if (s) s.hidden = !on;
    });
    // hd_table measures itself when shown.
    $(window).trigger('resize');
  }

  // Title and message counters ("12 / 80").
  function contar(e) {
    var el = e.target;
    if (!el.closest || !el.closest('.hd-panorama')) return;
    var id = el.getAttribute('data-contador');
    if (!id) return;
    var c = document.getElementById(id);
    if (c) c.textContent = el.value.length + ' / ' + el.getAttribute('maxlength');
  }
  document.addEventListener('input', contar);
  document.addEventListener('change', contar);   // emptied by the server after publishing

  document.addEventListener('click', function (e) {
    var pestana = e.target.closest('.hd-panorama .pan-pestana');
    if (pestana) { seccion(pestana); return; }
    var chip = e.target.closest('.hd-panorama .pan-chip');
    if (chip) { filtrar(chip); return; }
    var punto = e.target.closest('.hd-panorama .pan-punto-nav');
    if (punto) mostrar(punto.closest('.pan-carrusel'), parseInt(punto.getAttribute('data-i'), 10) || 0);
  });

  // The feed re-renders every minute: keep the chip the user picked.
  $(document).on('shiny:value', function (e) {
    if (!/feed$/.test(e.name || '')) return;
    var antes = document.getElementById(e.name);
    var filtro = antes && antes.querySelector('.pan-feed') && antes.querySelector('.pan-feed').dataset.filtro;
    if (!filtro || filtro === 'todo') return;
    setTimeout(function () {
      var chip = document.querySelector('#' + CSS.escape(e.name) + ' .pan-chip[data-tipo="' + filtro + '"]');
      if (chip) filtrar(chip);
    }, 0);
  });

  // ── T158: the Clima's "why" ─────────────────────────────────────────────
  // A real mouse over the row (150 ms), keyboard focus, or a tap opens the
  // bubble; leaving row and bubble (200 ms), Esc, a tap elsewhere, a scroll
  // after a tap, or the next tap on the row closes it. A tap's emulated hover
  // never opens it (it would close on the same tap): only pointerType
  // "mouse" hovers. One bubble; a re-rendered Clima is born closed. Only
  // listeners on the document: nothing runs while the page loads.
  function hdClimaPorque(doc, win) {
    var SEL_BOTON = '.hd-panorama .pan-clima-porque', SEL_GLOBO = '.hd-panorama .pan-clima-globo';
    var abierto = null, tVer = null, tCerrar = null, tipo = 'mouse';
    function cerca(x, sel) { return x && x.closest ? x.closest(sel) : null; }
    function globoDe(b) { var id = b.getAttribute('aria-describedby'); return id ? doc.getElementById(id) : null; }
    function parar() { win.clearTimeout(tVer); win.clearTimeout(tCerrar); }
    function cerrar() {
      parar();
      if (abierto) abierto.g.hidden = true;
      abierto = null;
    }
    function abrir(b) {
      var g = globoDe(b);
      parar();
      if (!g || (abierto && abierto.g === g)) return;
      cerrar();
      g.classList.remove('pan-clima-globo--arriba');
      g.style.top = '';
      g.hidden = false;
      abierto = { b: b, g: g };
      // Below the row by default; above it when it does not fit below and does above.
      var r = g.getBoundingClientRect(), rb = b.getBoundingClientRect();
      if (r.bottom > win.innerHeight && rb.top - r.height - 10 >= 0) {
        g.classList.add('pan-clima-globo--arriba');
        g.style.top = (b.offsetTop - g.offsetHeight - 10) + 'px';
      }
    }
    function teclado(b) { try { return b.matches(':focus-visible'); } catch (err) { return false; } }
    doc.addEventListener('pointerover', function (e) {
      if (e.pointerType !== 'mouse') return;
      var b = cerca(e.target, SEL_BOTON);
      if (b) {
        win.clearTimeout(tCerrar);
        if (!abierto || abierto.b !== b) { win.clearTimeout(tVer); tVer = win.setTimeout(function () { abrir(b); }, 150); }
      } else if (abierto && cerca(e.target, SEL_GLOBO)) win.clearTimeout(tCerrar);
    });
    doc.addEventListener('pointerout', function (e) {
      if (e.pointerType !== 'mouse') return;
      if (!cerca(e.target, SEL_BOTON) && !cerca(e.target, SEL_GLOBO)) return;
      if (cerca(e.relatedTarget, SEL_BOTON) || cerca(e.relatedTarget, SEL_GLOBO)) return;
      win.clearTimeout(tVer);
      if (abierto && doc.activeElement === abierto.b && teclado(abierto.b)) return;   // the keyboard's focus keeps it
      if (abierto) tCerrar = win.setTimeout(cerrar, 200);
    });
    doc.addEventListener('pointerdown', function (e) {
      tipo = e.pointerType || 'mouse';
      if (abierto && !cerca(e.target, SEL_BOTON) && !cerca(e.target, SEL_GLOBO)) cerrar();
    }, true);
    doc.addEventListener('click', function (e) {
      var b = cerca(e.target, SEL_BOTON);
      if (!b) return;
      // A tap or the keyboard (Enter/Space: detail 0) toggles; a mouse click only opens.
      if ((e.detail === 0 || tipo !== 'mouse') && abierto && abierto.b === b) cerrar(); else abrir(b);
    });
    doc.addEventListener('focusin', function (e) {
      var b = cerca(e.target, SEL_BOTON);
      if (b && teclado(b)) abrir(b);
    });
    doc.addEventListener('focusout', function (e) {
      if (!abierto || e.target !== abierto.b) return;
      if (cerca(e.relatedTarget, SEL_GLOBO)) return;
      cerrar();
    });
    doc.addEventListener('keydown', function (e) {
      if (abierto && (e.key === 'Escape' || e.key === 'Esc')) cerrar();   // the focus stays on the row
    });
    win.addEventListener('scroll', function () { if (abierto && tipo !== 'mouse') cerrar(); }, true);
    return {
      olvidar: function () { parar(); abierto = null; },   // the Clima was re-rendered
      abierto: function () { return abierto ? abierto.g.id : null; }
    };
  }
  window.hdClimaPorque = hdClimaPorque;   // for tests/test_t158_clima_porque.R (node)
  var climaPorque = hdClimaPorque(document, window);
  $(document).on('shiny:value', function (e) {
    if (/clima$/.test(e.name || '')) climaPorque.olvidar();
  });

  window.hdPanorama = {
    irA: function (id) {
      var el = document.getElementById(id);
      if (el) el.scrollIntoView({ behavior: quieto ? 'auto' : 'smooth', block: 'start' });
    },
    // The app's own refresh button (control bar), so the refresh runs the
    // exact same path as clicking it.
    refrescarSap: function () {
      var b = document.getElementById('btn_refresh');
      if (b) b.click();
    }
  };
})();

// Panorama › Lo que ha pasado (Luis 2026-12-22): a row whose title or line the
// browser cut gets pan-item--cortado, and only then its discreet "Ver más"
// (panorama.css) shows -- the list stays as clean as before. Measured after
// each render of the feed and when the window changes size.
(function () {
  function marcar() {
    document.querySelectorAll('.hd-panorama .pan-item').forEach(function (li) {
      var cortado = false;
      li.querySelectorAll('.pan-item-titulo, .pan-meta').forEach(function (e) {
        if (e.clientWidth > 0 && e.scrollWidth > e.clientWidth + 1) cortado = true;
      });
      li.classList.toggle('pan-item--cortado', cortado);
    });
  }
  var t = null;
  function luego() { clearTimeout(t); t = setTimeout(marcar, 60); }
  if (window.jQuery) {
    jQuery(document).on('shiny:value', function (e) { if (/feed$/.test(e.name || '')) luego(); });
    jQuery(document).on('shown.bs.tab shiny:visualchange', luego);
  }
  window.addEventListener('resize', luego);
  window.hdPanMarcarCortados = marcar;
})();
