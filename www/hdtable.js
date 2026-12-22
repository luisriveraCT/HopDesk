// hd_table engine, browser side (R/hd_table.R sends the data).
//
// One "hdt-datos" message per data change carries the rows already formatted,
// column by column: filas = {ids, bloqueada, moneda, tipo, celdas: [{mostrar,
// orden, copiar[, tono]}, ...]}. This file paints, sorts, searches, selects
// and sums here, and sends back only ids: ns + "sel" and ns + "accion".
//
// Core rules (can't be turned off): rows are identified by id; every text is
// painted with textContent; sorting uses the real value; empty and loading
// messages; new data keeps scroll, sort, search and selection (minus ids that
// no longer exist) and never re-creates the container.
(function () {
  'use strict';
  // Once per page. A second copy of this script (its dependency inserted
  // again with a modal or a renderUI) would register new handlers over the
  // first and start from nothing: the tables' state, their hidden actions,
  // their last message (T09b: the lupa lost its acciones_ocultas).
  if (window.HDT_CARGADO) return;
  window.HDT_CARGADO = true;

  // Above this many visible rows (after search) only the rows in view are in
  // the DOM, with spacers above and below: Chrome's layout of a full 5,000-row
  // table alone takes ~1 s. At or below it every row is painted, so the
  // browser's Ctrl+F and natural column widths keep working.
  var HDT_UMBRAL_VENTANA = 800;
  var HDT_COLCHON = 20;   // rows painted beyond each edge of the view in window mode

  // alto = "auto" (R/hd_table.R): never fewer than 8 rows tall; up to 15
  // rows while 30 or fewer are visible; above that, up to 70% of the window
  // (or what fits in the modal around it). On a page, never more than what's
  // left from the table's top to the window's bottom, so the footer under it
  // always shows whole -- above the app's fixed "Notas del mes" button, which
  // sits 16 px from the bottom. Its room is the CSS variable
  // --hd-notas-reserva (R/ui_components.R, T56), the one source (T65);
  // HDT_MARGEN_RESPALDO only when the page does not define it.
  var HDT_ALTO_MIN = 8, HDT_ALTO_NORMAL = 15, HDT_ALTO_CRECE = 30, HDT_ALTO_VENTANA = 0.7;
  var HDT_MARGEN_RESPALDO = 56;
  function margenAbajo() {
    var v = NaN;
    try {
      v = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--hd-notas-reserva'));
    } catch (e) { /* no computed style: the fallback */ }
    return (isFinite(v) && v >= 0) ? v : HDT_MARGEN_RESPALDO;
  }

  // VERSIÓN MÓVIL F1 (hopdesk_coord/tablas/tareas/MOVIL_paso0.md): on a phone
  // (the same 768 px as www/hd_movil.css) each table has its own zoom
  // (--hdt-zoom: pinch on the table, double tap on its header, − % + in its
  // bar), its first column stays at the left, and its box is almost the
  // screen's height (not what's left under it: ~200 px). All in the browser,
  // nothing goes to the server. On a laptop nothing here runs.
  var HDT_MQ_MOVIL = window.matchMedia ? window.matchMedia('(max-width: 768px)') : null;
  function esMovil() { return !!(HDT_MQ_MOVIL && HDT_MQ_MOVIL.matches); }
  var HDT_ZOOM_MIN = 0.5, HDT_ZOOM_MAX = 2.5;
  // − and + walk these steps, so five + and five − come back to 100 %.
  var HDT_ZOOM_PASOS = [0.5, 0.67, 0.8, 1, 1.25, 1.5, 2, 2.5];
  function pasoZoom(z, dir) {
    var p = HDT_ZOOM_PASOS;
    if (dir > 0) { for (var i = 0; i < p.length; i++) if (p[i] > z + 0.005) return p[i]; return p[p.length - 1]; }
    for (var k = p.length - 1; k >= 0; k--) if (p[k] < z - 0.005) return p[k];
    return p[0];
  }
  var HDT_ALTO_MOVIL = 0.85;      // of the window, for a table's box on a phone
  var HDT_DOBLE_MS = 320, HDT_DOBLE_PX = 30;

  var TABLAS = {};        // root element id -> state
  var ULTIMO = {};        // root element id -> last data message received for it
  var observador = null;
  var recibidos = 0;      // data messages received (diagnostics / tests)

  // ── Helpers ──────────────────────────────────────────────────────────────
  function t(k, v) { return window.hdT ? window.hdT(k, v) : k; }
  function tn(k, n, v) { return window.hdTn ? window.hdTn(k, n, v) : k; }
  function nodo(tag, cls, texto) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (texto != null) e.textContent = texto;
    return e;
  }
  // An action's or a cell button's icon: "fa:<name>" or "fa:<name>:<color>"
  // is a Font Awesome icon with the theme's icon colour (hd_icono(), never an
  // emoji: Luis, 2026-12-21); anything else stays text (the typographic
  // glyphs ✎ ↩ ⇕ ＋ ↶ ✓). `resto`: text after the icon (the clip's count).
  var FA_ICONO = /^fa:([a-z0-9-]+)(?::([a-z]+))?$/;
  function nodoIcono(tag, cls, icono, resto) {
    var m = FA_ICONO.exec(icono == null ? '' : String(icono));
    if (!m) return nodo(tag, cls, resto != null ? icono + resto : icono);
    var e = nodo(tag, cls), i = document.createElement('i');
    i.className = 'fa-solid fa-' + m[1] + ' hd-ic' + (m[2] ? ' hd-ic-' + m[2] : '');
    i.setAttribute('aria-hidden', 'true');
    e.appendChild(i);
    if (resto != null) e.appendChild(document.createTextNode(resto));
    return e;
  }
  var ICONO_ADJUNTOS = 'fa:paperclip';
  // Lowercase, accent-free: what search compares.
  function plano(s) {
    return String(s == null ? '' : s).normalize('NFD').replace(/[̀-ͯ]/g, '').toLowerCase();
  }
  var FMT_N = new Intl.NumberFormat('es-MX');
  // T55: an amount as R's monto_moneda() writes it -- "21,625,809.77 MXN":
  // the number, then the code, no "$", the true minus sign, and the
  // catalog's decimals of that currency (DEC, sent with each table's data
  // by hd_columnas.R; a currency it doesn't name, 2). Without a currency,
  // the number alone.
  var MENOS = '−', DEC = {}, FMT_DEC = {};
  function fmtDec(d) {
    return FMT_DEC[d] || (FMT_DEC[d] = new Intl.NumberFormat('es-MX', { minimumFractionDigits: d, maximumFractionDigits: d }));
  }
  function decimalesDe(m) { return m && DEC[m] != null ? DEC[m] : 2; }
  function conCodigo(txt, m) { return m && txt ? txt + ' ' + m : txt; }
  // The app's one rounding rule (T134), THE SAME formula as R's
  // monto_redondear() (R/monedas.R), step by step: halves away from zero as
  // Excel shows them (2.5 -> 3, -2.5 -> -3, 2.675 -> 2.68, 1.005 -> 1.01).
  //   s = |x| * 10^d; read back at 15 significant digits (toPrecision(15),
  //   R: sprintf("%.15g")); floor(s + 0.5) / 10^d with x's sign; -0 is 0;
  //   s >= 1e15 is left as is. Math.round() and Intl round some halves the
  //   other way. tests/test_t134_redondeo.R compares R and this in node.
  function redondear(x, d) {
    var a = Math.abs(x);
    if (!isFinite(a) || a === 0) return x;
    var p = Math.pow(10, d), s = a * p;
    if (s >= 1e15) return x;
    var r = Math.floor(Number(s.toPrecision(15)) + 0.5) / p;
    return (x < 0 && r > 0) ? -r : r;
  }
  // sinCodigo: the currency's decimals, without its code (a group's sums
  // under a band that already names it).
  function dinero(x, m, sinCodigo) {
    var d = decimalesDe(m);
    x = redondear(x, d);
    if (x === 0) x = 0;                                   // no "-0.00"
    var txt = (x < 0 ? MENOS : '') + fmtDec(d).format(Math.abs(x));
    return sinCodigo ? txt : conCodigo(txt, m);
  }
  // A cell says its currency only when nothing else on screen does: no band
  // grouping by it and no column of it shown (Coordinador, T55: never a
  // figure without its currency in sight).
  function celdaLlevaCodigo(st) {
    var cm = st.campoMoneda;
    if (!cm) return true;
    if (st.secciones && st.secciones.some(function (s) { return s.campo === cm || s.campo === '.moneda'; })) return false;
    return !(st.ver || []).some(function (j) { return st.cols[j] && st.cols[j].campo === cm; });
  }
  function arr(x) { return x == null ? [] : (Array.isArray(x) ? x : [x]); }

  // ── Incoming data ────────────────────────────────────────────────────────
  function recibir(msg) {
    recibidos++;
    // T118: this table's own words (counter, confirmations, pinned label),
    // which the page's dictionary does not carry, come with its data.
    if (msg.i18n && typeof msg.i18n === 'object' && !Array.isArray(msg.i18n))
      window.HD_I18N = Object.assign(window.HD_I18N || {}, msg.i18n);
    // The hidden actions come with the data too (T38): their own message
    // (hdt-ocultas) may have come before this script and been lost.
    if (msg.ocultas != null) OCULTAS[msg.id] = arr(msg.ocultas).map(String);
    ULTIMO[msg.id] = msg;
    vigilar();
    pintarDesde(msg);
    // Good data after a failure: the failure's notice goes (the module's own stays).
    if (FALLAS[msg.id]) {
      delete FALLAS[msg.id];
      if (TABLAS[msg.id]) pintarNota(TABLAS[msg.id], NOTAS[msg.id] || '');
    }
  }

  // Paints a message into its container, if the container is in the page.
  // A container that isn't the one the table's state was built on (the
  // module's UI was rendered again: a modal closed and reopened, a renderUI)
  // starts from scratch, with an empty selection the server is told about,
  // so seleccion() never keeps ids from the previous container.
  function pintarDesde(msg) {
    var root = document.getElementById(msg.id);
    if (!root) return;
    var st = TABLAS[msg.id], nuevo = !!st && st.root !== root;
    if (nuevo && st.visible) st.visible.disconnect();
    if (!st || nuevo) st = TABLAS[msg.id] = crear(root, msg);
    cargar(st, msg);
    if (nuevo) { enviarSel(st); if (st.p.edicion_celda) enviarEdiciones(st); }
  }

  // The server sends data only when it changes, so a container that appears
  // later (rendered after the message, or re-created with the same id while
  // the data stayed the same) is painted from the last message kept for it.
  function vigilar() {
    if (observador) return;
    observador = new MutationObserver(function () {
      Object.keys(ULTIMO).forEach(function (id) {
        var el = document.getElementById(id);
        // T102: a container that waits to be seen (data-vista) is painted only
        // from what the server sends when it is seen -- never from this copy,
        // which may be older than the data.
        if (el && esperaVista(el)) return;
        if (el && (!TABLAS[id] || TABLAS[id].root !== el)) pintarDesde(ULTIMO[id]);
      });
    });
    observador.observe(document.body, { childList: true, subtree: true });
  }

  function crear(root, msg) {
    var p = {};
    arr(msg.piezas).forEach(function (x) { p[x] = true; });
    var st = {
      root: root, ns: root.getAttribute('data-ns') || '', tabla: msg.tabla, p: p,
      textos: msg.textos || {}, cols: [], n: 0, ids: [], idx: {}, bloq: [], moneda: [], tipo: [],
      celdas: [], busq: [], trs: [], vis: [], sel: new Set(), ancla: null,
      filtros: [], fsel: {}, trasBusq: [], gTodos: false, gExcepto: {}, grupos: [], lista: [],
      editando: false, valores: {}, ed: {}, colEd: -1, editor: null, op: {}, colOp: -1,
      cas: {}, colsCas: [], casCab: {},
      orden: { col: -1, dir: 1 }, q: '', abajo: null, medidas: {}
    };
    root.textContent = '';
    root.classList.toggle('hdt-fijo', !!p.encabezado_fijo);
    root.classList.toggle('hdt-selec', !!(p.sel_fila || p.casillas));
    root.classList.toggle('hdt-orden', !!p.ordenar);
    root.classList.toggle('hdt-tachado', !!p.tachado);

    st.barra = nodo('div', 'hdt-barra');
    // Month navigation (nav_periodo): "‹ oct 2026 ›"; the month opens a
    // month/year picker. The month shown survives new data and a
    // re-created container, and the server always knows it (t$periodo()).
    if (p.nav_periodo && msg.periodo) {
      st.mes = MES_DE[root.id] = MES_DE[root.id] || msg.periodo.inicial;
      var per = nodo('span', 'hdt-periodo');
      var ant = nodo('button', 'hdt-btn hdt-mes-flecha', '‹');
      var sig = nodo('button', 'hdt-btn hdt-mes-flecha', '›');
      st.btnMes = nodo('button', 'hdt-btn hdt-mes-actual');
      ant.type = sig.type = st.btnMes.type = 'button';
      ant.title = t('tablas.periodo.anterior');
      sig.title = t('tablas.periodo.siguiente');
      st.btnMes.title = t('tablas.periodo.elegir');
      ant.setAttribute('aria-label', ant.title);
      sig.setAttribute('aria-label', sig.title);
      st.btnMes.setAttribute('aria-haspopup', 'true');
      st.btnMes.setAttribute('aria-expanded', 'false');
      ant.addEventListener('click', function () { elegirMes(st, sumarMes(st.mes, -1)); });
      sig.addEventListener('click', function () { elegirMes(st, sumarMes(st.mes, 1)); });
      st.btnMes.addEventListener('click', function () {
        if (MENU && MENU.st === st && MENU.k === 'mes') cerrarMenu(false);
        else abrirMeses(st, st.btnMes);
      });
      per.appendChild(ant);
      per.appendChild(st.btnMes);
      per.appendChild(sig);
      st.barra.appendChild(per);
      st.btnMes.textContent = textoMes(st.mes);
      enviarPeriodo(st);
    }
    if (p.buscar) {
      st.buscar = nodo('input', 'hdt-buscar');
      st.buscar.type = 'search';
      st.buscar.placeholder = t('tablas.buscar');
      st.buscar.setAttribute('aria-label', t('tablas.buscar'));
      st.buscar.addEventListener('input', function () {
        st.q = plano(st.buscar.value.trim());
        aplicar(st);
      });
      st.barra.appendChild(st.buscar);
    }
    // Filters: one button per field, each with its checkbox menu, plus
    // "Limpiar filtros" while any is on. The fields are fixed per table;
    // their values come with each data message (cargarFiltros).
    if (p.filtros && arr(msg.filtros).length) {
      st.filtrosEl = nodo('span', 'hdt-filtros');
      arr(msg.filtros).forEach(function (f, k) {
        var b = nodo('button', 'hdt-btn hdt-filtro');
        b.type = 'button';
        b.dataset.k = k;
        b.setAttribute('aria-haspopup', 'true');
        b.setAttribute('aria-expanded', 'false');
        st.filtrosEl.appendChild(b);
      });
      st.filtrosEl.addEventListener('click', function (e) {
        var b = e.target.closest('button.hdt-filtro');
        if (!b) return;
        var k = Number(b.dataset.k);
        if (MENU && MENU.st === st && MENU.k === k) cerrarMenu(false);
        else abrirMenu(st, k, b, true);
      });
      st.barra.appendChild(st.filtrosEl);
      st.btnLimpiar = nodo('button', 'hdt-btn hdt-limpiar', t('tablas.filtros.limpiar'));
      st.btnLimpiar.type = 'button';
      st.btnLimpiar.hidden = true;
      st.btnLimpiar.addEventListener('click', function () { st.fsel = {}; cerrarMenu(false); aplicar(st); });
      st.barra.appendChild(st.btnLimpiar);
    }
    // Optional columns: a "Columnas" menu with a checkbox per optional one.
    st.colVer = {};
    if (p.columnas_opc) {
      try { st.colVer = JSON.parse(localStorage.getItem('hdt.columnas.' + st.tabla) || '{}') || {}; } catch (e) { st.colVer = {}; }
      try { st.completa = localStorage.getItem('hdt.columnas_completa.' + st.tabla) === '1'; } catch (e) { st.completa = false; }
      st.btnColumnas = nodo('button', 'hdt-btn hdt-columnas', t('tablas.columnas'));
      st.btnColumnas.type = 'button';
      st.btnColumnas.setAttribute('aria-haspopup', 'true');
      st.btnColumnas.setAttribute('aria-expanded', 'false');
      st.btnColumnas.hidden = !arr(msg.columnas).some(function (c) { return c.opcional; });
      st.btnColumnas.addEventListener('click', function () {
        if (MENU && MENU.st === st && MENU.k === 'columnas') cerrarMenu(false);
        else abrirColumnas(st, st.btnColumnas);
      });
      st.barra.appendChild(st.btnColumnas);
    }
    // Groups: open or close them all (▶▶ / ▼▼).
    if (p.expandir && msg.grupo) {
      // \ufe0e: the text form of ▶ (Windows shows a bare ▶ as a blue emoji).
      st.btnGrupos = nodo('button', 'hdt-btn hdt-grupos-todos', '\u25b6\ufe0e\u25b6\ufe0e');
      st.btnGrupos.type = 'button';
      st.btnGrupos.title = t('tablas.grupos.todos');
      st.btnGrupos.setAttribute('aria-label', st.btnGrupos.title);
      st.btnGrupos.addEventListener('click', function () { todosLosGrupos(st); });
      st.barra.appendChild(st.btnGrupos);
    }
    if (p.sel_todos) {
      st.btnTodos = nodo('button', 'hdt-btn hdt-todos');
      st.btnTodos.type = 'button';
      st.btnTodos.addEventListener('click', function () { selTodos(st); });
      st.barra.appendChild(st.btnTodos);
    }
    if (p.densidad) {
      st.btnDens = nodo('button', 'hdt-btn');
      st.btnDens.type = 'button';
      st.btnDens.addEventListener('click', function () {
        densidad(st, root.classList.contains('hdt-normal') ? 'compacta' : 'normal', true);
      });
      st.barra.appendChild(st.btnDens);
      var guardada = null;
      try { guardada = localStorage.getItem('hdt.densidad.' + st.tabla); } catch (e) {}
      densidad(st, guardada === 'normal' ? 'normal' : 'compacta', false);
    }
    // MÓVIL F1: − % + of the table's zoom, only on a phone (no node at all on
    // a laptop). The % says the zoom; a touch fits the table to the width or
    // goes back to 100 %.
    if (esMovil()) {
      var zc = nodo('span', 'hdt-zoom');
      st.btnZoomMenos = nodo('button', 'hdt-btn hdt-zoom-menos', '−');
      st.btnZoomPct = nodo('button', 'hdt-btn hdt-zoom-pct', '100 %');
      st.btnZoomMas = nodo('button', 'hdt-btn hdt-zoom-mas', '+');
      [st.btnZoomMenos, st.btnZoomPct, st.btnZoomMas].forEach(function (b) { b.type = 'button'; zc.appendChild(b); });
      st.btnZoomMenos.title = t('tablas.zoom.alejar');
      st.btnZoomMas.title = t('tablas.zoom.acercar');
      st.btnZoomPct.title = t('tablas.zoom.ajustar');
      st.btnZoomMenos.setAttribute('aria-label', st.btnZoomMenos.title);
      st.btnZoomMas.setAttribute('aria-label', st.btnZoomMas.title);
      st.btnZoomPct.setAttribute('aria-label', st.btnZoomPct.title);
      st.btnZoomMenos.addEventListener('click', function () { aplicarZoom(st, pasoZoom(st.zoom, -1), true); });
      st.btnZoomMas.addEventListener('click', function () { aplicarZoom(st, pasoZoom(st.zoom, 1), true); });
      st.btnZoomPct.addEventListener('click', function () { alternarAjuste(st); });
      st.barra.appendChild(zc);
      var zg = null;
      try { zg = parseFloat(localStorage.getItem('hdt.zoom.' + st.tabla)); } catch (e) {}
      st.zoom = 1;
      aplicarZoom(st, isFinite(zg) && zg > 0 ? zg : 1, false);
    }
    if (p.excel) {
      // The visible button asks the server to store the view first; the
      // hidden Shiny download link fires only when the server confirms.
      st.btnExcel = nodo('button', 'hdt-btn hdt-excel', t('tablas.exportar'));
      st.btnExcel.type = 'button';
      st.btnExcel.addEventListener('click', function () { exportar(st); });
      st.barra.appendChild(st.btnExcel);
      st.lnkExcel = nodo('a', 'shiny-download-link hdt-excel-link');
      st.lnkExcel.id = st.ns + 'excel';
      st.lnkExcel.setAttribute('download', '');
      st.lnkExcel.setAttribute('aria-hidden', 'true');
      st.lnkExcel.style.display = 'none';
      st.barra.appendChild(st.lnkExcel);
    }
    // Copiar tabla: every visible row, header first, raw and neutralized,
    // ready to paste back into Excel (class E has no row selection).
    if (p.copiar_tabla) {
      st.btnCopiarTabla = nodo('button', 'hdt-btn hdt-copiar-tabla', t('tablas.copiar_tabla'));
      st.btnCopiarTabla.type = 'button';
      st.btnCopiarTabla.addEventListener('click', function () { copiarTabla(st); });
      st.barra.appendChild(st.btnCopiarTabla);
    }
    // "La primera fila es encabezado": the server decides (it sends the
    // columns); the switch only shows its answer and asks for a change.
    if (typeof msg.encabezado === 'boolean') {
      var interruptor = nodo('label', 'hdt-interruptor');
      st.cbEncabezado = nodo('input');
      st.cbEncabezado.type = 'checkbox';
      st.cbEncabezado.setAttribute('role', 'switch');
      st.cbEncabezado.addEventListener('change', function () {
        enviarAccion(st, 'encabezado', [st.cbEncabezado.checked ? 'si' : 'no']);
      });
      interruptor.appendChild(st.cbEncabezado);
      interruptor.appendChild(nodo('span', '', t('tablas.encabezado')));
      st.barra.appendChild(interruptor);
    }
    if (p.contador) { st.contador = nodo('span', 'hdt-contador'); st.barra.appendChild(st.contador); }
    st.barra.hidden = !st.barra.childNodes.length;

    st.cuerpo = nodo('div', 'hdt-cuerpo');
    st.aviso = nodo('div', 'hdt-aviso');
    st.aviso.hidden = true;
    st.aviso.setAttribute('role', 'status');
    st.cuerpo.appendChild(st.aviso);
    st.scroll = nodo('div', 'hdt-scroll');
    // Focusable, so Ctrl+C (copiar_tsv) knows which table it is for.
    if (p.copiar_tsv) st.scroll.tabIndex = 0;
    // Auto height starts at the minimum and is measured after the first paint.
    if (root.classList.contains('hdt-auto')) st.scroll.style.height = (HDT_ALTO_MIN * 23 + 28) + 'px';
    st.tabla_el = nodo('table', 'hdt-tabla');
    st.thead = nodo('thead');
    st.tbody = nodo('tbody');
    st.tabla_el.appendChild(st.thead);
    st.tabla_el.appendChild(st.tbody);
    st.vacio = nodo('div', 'hdt-vacio');
    st.vacio.hidden = true;
    st.scroll.appendChild(st.tabla_el);
    st.scroll.appendChild(st.vacio);
    st.pie = nodo('div', 'hdt-pie');
    st.pie.hidden = true;
    st.cuerpo.appendChild(st.scroll);
    st.cuerpo.appendChild(st.pie);
    root.appendChild(st.barra);
    if (p.fichas && msg.fichas) {
      st.fichasEl = nodo('div', 'hdt-fichas');
      st.fichasEl.setAttribute('role', 'group');
      st.fichasEl.addEventListener('click', function (e) {
        var b = e.target.closest('button.hdt-ficha');
        if (!b) return;
        var v = b.dataset.todas ? null : b.dataset.valor;
        st.ficha = (v == null || v === st.ficha) ? null : v;   // touching the active chip again clears it
        aplicar(st);
      });
      root.appendChild(st.fichasEl);
    }
    // Bar actions: shown while rows are marked (or always, for an action
    // that works on what's visible). Then the confirmation bar, inside the
    // table: never a confirm() or a modal on top of a modal.
    // (crudos brings its own action, even on a table without barra_acc.)
    st.accBarraTodas = arr(msg.acciones_barra).filter(function (a) { return p.barra_acc || a.accion === 'crudos'; });
    st.accBarra = sinOcultas(st, st.accBarraTodas);
    if (st.accBarraTodas.length) {
      st.accBarraEl = nodo('div', 'hdt-acciones');
      st.accBarraEl.hidden = true;
      st.accBarraEl.addEventListener('click', function (e) {
        var b = e.target.closest('button[data-accion]');
        if (!b) return;
        var a = st.accBarra.filter(function (x) { return x.accion === b.dataset.accion; })[0];
        if (!a) return;
        var ids = a.sin_seleccion
          ? st.vis.filter(function (i) { return !st.bloq[i]; }).map(function (i) { return st.ids[i]; })
          : idsSel(st);
        if (!ids.length && !a.vacias) return;
        // An action with a field sends what it holds (campo = "fecha").
        var valor = a.campo ? valorCampo(st, a) : null;
        if (a.campo && !valor) return;
        if (a.confirmar) {
          pedirConfirmacion(st, a.accion, a.texto, ids, a.peligro, valor, a.confirmar_texto);
          st.pendiente.limpiar = !!a.limpiar_tras;
        } else {
          enviarAccion(st, a.accion, ids, valor);
          if (a.limpiar_tras) limpiarSel(st);   // done with these rows (the tags: Luis)
        }
      });
      root.appendChild(st.accBarraEl);
      // Editar: shows the edit actions (modo = "editar") while it's on.
      if (p.modo_editar && st.accBarra.some(function (a) { return a.modo === 'editar'; })) {
        st.btnEditar = nodo('button', 'hdt-btn hdt-editar', t('tablas.editar'));
        st.btnEditar.type = 'button';
        st.btnEditar.setAttribute('aria-pressed', 'false');
        st.btnEditar.addEventListener('click', function () {
          st.editando = !st.editando;
          st.btnEditar.classList.toggle('hdt-on', st.editando);
          st.btnEditar.setAttribute('aria-pressed', st.editando ? 'true' : 'false');
          pintarBarraAcc(st);
          // An edit action's field shows now: report what it holds ("" once hidden).
          st.accBarra.forEach(function (a) {
            if (a.campo && a.modo === 'editar') enviarAccion(st, 'campo', [], st.editando ? valorCampo(st, a) : '', a.accion);
          });
        });
        st.barra.insertBefore(st.btnEditar, st.contador || null);
        st.barra.hidden = false;
      }
    }
    st.confEl = nodo('div', 'hdt-confirmar');
    st.confEl.hidden = true;
    st.confEl.setAttribute('role', 'alertdialog');
    root.appendChild(st.confEl);
    // T191: where the bar was, when new data closed it (avisarCambio).
    st.confAvisoEl = nodo('div', 'hdt-confirmar-aviso');
    st.confAvisoEl.hidden = true;
    st.confAvisoEl.setAttribute('role', 'status');
    root.appendChild(st.confAvisoEl);
    // The server's notice line (`aviso`), above the table.
    st.notaEl = nodo('div', 'hdt-nota');
    st.notaEl.setAttribute('role', 'status');
    root.appendChild(st.notaEl);
    pintarNota(st, NOTAS[root.id]);
    root.appendChild(st.cuerpo);

    eventos(st);
    if (esMovil()) gestosMovil(st);
    if (st.lnkExcel && window.Shiny && Shiny.bindAll) Shiny.bindAll(st.barra);
    observarVisible(st);
    return st;
  }

  // ── Automatic height (alto = "auto") ─────────────────────────────────────
  // Measured after the paint (next frame), so it never forces a synchronous
  // layout of the rows. It grows right away; it only shrinks on new data, a
  // density change or a window resize -- never while typing a search.
  function programarAlto(st, encoger) {
    if (!st.root.classList.contains('hdt-auto')) return;
    st.altoEncoger = st.altoEncoger || !!encoger;
    if (st.altoPendiente) return;
    st.altoPendiente = true;
    requestAnimationFrame(function () {
      st.altoPendiente = false;
      var enc = st.altoEncoger;
      st.altoEncoger = false;
      ajustarAlto(st, enc, 0);
    });
  }

  function ajustarAlto(st, encoger, intento) {
    var cabeza = st.thead.offsetHeight;
    if (!cabeza) {                                 // not laid out yet (hidden, just inserted)
      if (intento < 10) requestAnimationFrame(function () { ajustarAlto(st, encoger, intento + 1); });
      return;
    }
    var filas = st.tbody.querySelectorAll('tr:not(.hdt-esp)');
    var h = st.modo === 'ventana' && st.altoFila ? st.altoFila
          : filas.length > 1 ? (filas[filas.length - 1].getBoundingClientRect().bottom - filas[0].getBoundingClientRect().top) / filas.length
          : (st.hFila || (st.root.classList.contains('hdt-normal') ? 34 : 23));
    st.hFila = h;
    var n = st.lista ? st.lista.length : st.vis.length;   // bands and lines count as rows
    var contenido = st.modo === 'ventana' ? cabeza + n * h
                  : st.tabla_el.offsetHeight + (st.vacio.hidden ? 0 : st.vacio.offsetHeight);
    var minimo = cabeza + HDT_ALTO_MIN * h;
    var tope;
    var dlg = st.root.closest('.modal-dialog');
    var llenar = st.root.classList.contains('hdt-llenar');
    if (llenar) tope = Infinity;   // alto = "ventana": all that's left
    else if (n <= HDT_ALTO_CRECE) tope = cabeza + HDT_ALTO_NORMAL * h;
    else tope = window.innerHeight * HDT_ALTO_VENTANA;
    // Inside a modal: what fits without the page itself scrolling (the
    // lupa, alto = "ventana": the whole modal, down to the window's bottom).
    if (dlg && (llenar || n > HDT_ALTO_CRECE)) {
      var resto = dlg.getBoundingClientRect().height - st.scroll.getBoundingClientRect().height;
      // The dialog's own top margin, above and below (Bootstrap's 28 px; an
      // hd_modal's 1.5vh): read, not assumed, so a fuller window gets used.
      var margen = parseFloat(getComputedStyle(dlg).marginTop) || 28;
      tope = Math.min(tope, window.innerHeight - resto - 2 * margen);
    }
    // On a page: what's left down to the window's bottom, less what the
    // table has under its rows (the footer) and the bottom margin.
    // MÓVIL F1: on a phone the box is almost the screen's height wherever the
    // table starts (the page scrolls to it): what was left under a table that
    // starts low was ~200 px.
    if (!dlg && esMovil()) tope = window.innerHeight * HDT_ALTO_MOVIL;
    else if (!dlg) {
      var sr = st.scroll.getBoundingClientRect();
      var debajo = st.root.getBoundingClientRect().bottom - sr.bottom;
      tope = Math.min(tope, window.innerHeight - Math.max(0, sr.top) - debajo - margenAbajo());
    }
    var alto = Math.max(minimo, Math.min(contenido, Math.max(tope, minimo)));
    if (!encoger && st.altoActual) alto = Math.max(alto, st.altoActual);
    alto = Math.round(alto);
    if (alto !== st.altoActual) {
      st.altoActual = alto;
      st.scroll.style.height = alto + 'px';
      if (st.modo === 'ventana') pintarVentana(st, false);   // a taller view needs more rows
    }
  }

  // A table painted while hidden -- a tab not shown yet (Vencidos when the
  // app opens on the Calendario), a modal still opening -- measured nothing:
  // no header height, every column 0 px wide. When it shows, measure again:
  // the column widths window mode freezes, the row height and the height.
  // After that, a change of width only fits the height again.
  function observarVisible(st) {
    if (!window.ResizeObserver) return;
    var ancho = st.root.offsetWidth;
    st.visible = new ResizeObserver(function () {
      if (st.restoModal) st.restoModal();
      var w = st.root.offsetWidth;
      if (w === ancho) return;            // a change of height is the table's own
      var aparece = !ancho;
      ancho = w;
      if (!w) return;                     // hidden again
      if (aparece) {
        st.altoFila = null; st.altoMedido = false; st.anchos = null;
        if (st.modo === 'ventana') { var top = st.scroll.scrollTop; salirVentana(st); st.modo = null; pintarFilas(st, top); }
      }
      programarAlto(st, true);
      pegarFijas(st);   // a narrower table may have narrower columns
    });
    st.visible.observe(st.root);
    // alto = "ventana" in a modal: what's around the table can arrive after
    // it (the day's Agenda line, a notice) and push the modal's footer out of
    // the window. When the modal's height changes by more than the table's
    // own, fit the height again (shrinking too).
    var cont = st.root.classList.contains('hdt-llenar') && st.root.closest('.modal-content');
    if (!cont) return;
    var resto = null;
    st.visible.observe(cont);
    st.restoModal = function () {
      if (!st.root.offsetWidth) return;
      var r = Math.round(cont.getBoundingClientRect().height - st.scroll.getBoundingClientRect().height);
      if (resto !== null && r !== resto) programarAlto(st, true);
      resto = r;
    };
  }

  // ── Bar actions and confirmation ─────────────────────────────────────────
  // Edit actions (modo = "editar") show only while Editar is on, and then
  // always -- disabled with nothing marked; the others while rows are marked
  // (or always, with sin_seleccion).
  function pintarBarraAcc(st) {
    if (!st.accBarraEl) return;
    var n = idsSel(st).length;
    var activas = st.accBarra.filter(function (a) {
      return a.modo === 'editar' ? !!st.editando : (a.sin_seleccion || a.vacias || n > 0);
    });
    st.accBarraEl.textContent = '';
    st.accBarraEl.classList.remove('hdt-reservada');
    // Nothing to show yet, but marking a row would bring actions: keep the
    // bar's place (invisible) so the rows don't move down on the first click
    // -- the second click of a double click landed on the header (T09).
    if (!activas.length) {
      var reservar = (st.p.sel_fila || st.p.casillas) &&
        st.accBarra.some(function (a) { return a.modo !== 'editar' && !a.sin_seleccion; });
      st.accBarraEl.hidden = !reservar;
      if (reservar) {
        st.accBarraEl.classList.add('hdt-reservada');
        st.accBarraEl.appendChild(nodo('button', 'hdt-btn', ' '));
      }
      return;
    }
    st.accBarraEl.hidden = false;
    if (n) st.accBarraEl.appendChild(nodo('span', 'hdt-acciones-n',
      tn('tablas.sumador.seleccion', n, { n: FMT_N.format(n) })));
    activas.forEach(function (a) {
      var b = nodo('button', 'hdt-btn' + (a.peligro ? ' hdt-peligro' : '') + (a.tono ? ' hdt-tono-' + a.tono : ''), a.texto);
      b.type = 'button';
      b.dataset.accion = a.accion;
      var sinFilas = !n && !a.sin_seleccion && !a.vacias;
      b.disabled = sinFilas;
      if (a.campo !== 'fecha') { st.accBarraEl.appendChild(b); return; }
      // The date box: tomorrow by default; while it's empty the button
      // stays disabled.
      var caja = nodo('span', 'hdt-accion-campo'), inp = nodo('input', 'hdt-fecha');
      inp.type = 'date';
      inp.lang = 'es-MX';   // dd/mm/aaaa, if the browser follows it (Chrome uses its own language)
      inp.value = valorCampo(st, a);
      inp.setAttribute('aria-label', t('tablas.accion.fecha'));
      inp.addEventListener('input', function () {
        st.valores[a.accion] = inp.value;
        if (inp.value) enviarAccion(st, 'campo', [], inp.value, a.accion);   // no confirmation: it only reports
        b.disabled = sinFilas || !inp.value;
      });
      b.disabled = sinFilas || !inp.value;
      caja.appendChild(inp);
      caja.appendChild(b);
      st.accBarraEl.appendChild(caja);
    });
  }

  function valorCampo(st, a) {
    if (st.valores[a.accion] != null) return st.valores[a.accion];
    if (a.campo_inicial) return a.campo_inicial;
    var d = new Date();
    d.setDate(d.getDate() + 1);
    var dd = function (x) { return (x < 10 ? '0' : '') + x; };
    return d.getFullYear() + '-' + dd(d.getMonth() + 1) + '-' + dd(d.getDate());
  }

  // accion() fires only on Confirmar. The bar closes if the selection or
  // the visible rows change meanwhile. `clave`: the action's own plural
  // question (confirmar_texto), else the generic one.
  function pedirConfirmacion(st, accion, texto, ids, peligro, valor, clave) {
    ocultarAviso(st);
    st.pendiente = { accion: accion, ids: ids, valor: valor };
    var c = st.confEl;
    c.textContent = '';
    c.appendChild(nodo('span', 'hdt-confirmar-texto',
      tn(clave || 'tablas.confirmar_accion', ids.length, { accion: texto, n: FMT_N.format(ids.length) })));
    var si = nodo('button', 'hdt-btn hdt-confirmar-si' + (peligro ? ' hdt-peligro' : ''), t('comun.confirmar'));
    var no = nodo('button', 'hdt-btn hdt-confirmar-no', t('comun.cancelar'));
    si.type = no.type = 'button';
    si.addEventListener('click', function () {
      var p = st.pendiente;
      cerrarConfirmacion(st);
      if (p) { enviarAccion(st, p.accion, p.ids, p.valor); if (p.limpiar) limpiarSel(st); }
    });
    no.addEventListener('click', function () { cerrarConfirmacion(st); });
    c.appendChild(si);
    c.appendChild(no);
    c.hidden = false;
  }

  function cerrarConfirmacion(st) {
    st.pendiente = null;
    if (st.confEl) { st.confEl.hidden = true; st.confEl.textContent = ''; }
  }

  // T191: new data closed a pending confirmation (it never confirms over
  // rows that changed). Say so where the bar was, at its height: closing
  // looks just like a Confirmar that worked, and the table would jump up
  // under a click meant for Confirmar. No buttons; it goes with the next
  // confirmation or after 10 s. Closes the user causes stay silent.
  var AVISO_MS = 10000;
  function avisarCambio(st) {
    var a = st.confAvisoEl;
    if (!a) return;
    a.style.minHeight = st.confEl.getBoundingClientRect().height + 'px';   // unrounded: not even a fraction of a jump
    a.textContent = t('tablas.confirmar_cambio');
    a.hidden = false;
    clearTimeout(st.avisoT);
    st.avisoT = setTimeout(function () { ocultarAviso(st); }, AVISO_MS);
  }
  function ocultarAviso(st) {
    clearTimeout(st.avisoT);
    if (st.confAvisoEl) { st.confAvisoEl.hidden = true; st.confAvisoEl.textContent = ''; }
  }

  // ── Chips (fichas) ───────────────────────────────────────────────────────
  // Counts (or amounts) are over what the search leaves, so they tell what
  // each chip would show; the active chip survives new data.
  function pintarFichas(st, base) {
    if (!st.fichasEl || !st.fichas) return;
    var val = st.fichas.valores, monto = st.fichas.mostrar === 'monto' && st.suma >= 0;
    var cuenta = {}, sumas = {};
    base.forEach(function (i) {
      var v = val[i];
      cuenta[v] = (cuenta[v] || 0) + 1;
      if (monto && !st.bloq[i]) {
        var m = st.moneda[i] || '';
        sumas[v] = sumas[v] || {};
        sumas[v][m] = (sumas[v][m] || 0) + montoFila(st, i);
        sumas.__todas = sumas.__todas || {};
        sumas.__todas[m] = (sumas.__todas[m] || 0) + montoFila(st, i);
      }
    });
    function cifra(v) {
      if (!monto) return FMT_N.format(v == null ? base.length : (cuenta[v] || 0));
      var s = (v == null ? sumas.__todas : sumas[v]) || {};
      var mons = Object.keys(s).sort();
      if (!mons.length) return dinero(0);
      return mons.map(function (m) { return dinero(s[m], m); }).join(' · ');   // the code after, always (T55)
    }
    function chip(texto, valor) {
      var activa = valor == null ? st.ficha == null : st.ficha === valor;
      var b = nodo('button', 'hdt-ficha' + (activa ? ' hdt-on' : ''));
      b.type = 'button';
      if (valor == null) b.dataset.todas = '1'; else b.dataset.valor = valor;
      b.setAttribute('aria-pressed', activa ? 'true' : 'false');
      b.appendChild(nodo('span', 'hdt-ficha-texto', texto));
      b.appendChild(nodo('span', 'hdt-ficha-cifra', cifra(valor)));
      return b;
    }
    var frag = document.createDocumentFragment();
    frag.appendChild(chip(t('tablas.fichas.todas'), null));
    arr(st.fichas.opciones).forEach(function (op) { frag.appendChild(chip(op.texto, op.valor)); });
    st.fichasEl.textContent = '';
    st.fichasEl.appendChild(frag);
  }

  // ── Filters (filtros) ────────────────────────────────────────────────────
  // st.fsel: field -> {value: true}. It survives new data; a chosen value
  // that's no longer in the data drops out of its filter.
  function cargarFiltros(st, filtros) {
    st.filtros = arr(filtros).map(function (f) {
      return { campo: f.campo, titulo: f.titulo, valores: arr(f.valores), opciones: arr(f.opciones) };
    });
    var fsel = {};
    st.filtros.forEach(function (f) {
      var antes = st.fsel[f.campo], quedan = {}, alguno = false;
      if (!antes) return;
      f.opciones.forEach(function (op) { if (antes[op.valor]) { quedan[op.valor] = true; alguno = true; } });
      if (alguno) fsel[f.campo] = quedan;
    });
    st.fsel = fsel;
  }

  function filtrosActivos(st) {
    return st.filtros.filter(function (f) { var s = st.fsel[f.campo]; return !!s && Object.keys(s).length > 0; });
  }

  // OR inside a filter, AND across them; `salvo` is left out (a menu counts
  // what each of its values would show with the other filters as they are).
  function pasaFiltros(st, activos, i, salvo) {
    for (var k = 0; k < activos.length; k++) {
      var f = activos[k];
      if (f !== salvo && !st.fsel[f.campo][f.valores[i]]) return false;
    }
    return true;
  }

  function pintarFiltros(st, activos) {
    if (!st.filtrosEl) return;
    Array.prototype.forEach.call(st.filtrosEl.children, function (b, k) {
      var f = st.filtros[k];
      b.hidden = !f;
      if (!f) return;
      var s = st.fsel[f.campo] || {};
      var elegidas = f.opciones.filter(function (op) { return s[op.valor]; });
      // Nothing chosen: just the title ("Moneda"), so an idle filter reads
      // differently from an active one and no "Todas/Todos" is needed.
      var valor = elegidas.length === 1 ? elegidas[0].texto
                : tn('tablas.filtros.n', elegidas.length, { n: FMT_N.format(elegidas.length) });
      b.textContent = elegidas.length ? t('tablas.filtros.boton', { filtro: f.titulo, valor: valor }) : f.titulo;
      b.title = elegidas.map(function (op) { return op.texto; }).join(', ');
      b.classList.toggle('hdt-on', elegidas.length > 0);
    });
    st.btnLimpiar.hidden = !activos.length;
    if (MENU && MENU.st === st && typeof MENU.k === 'number') contarMenu(st);
  }

  // One menu open in the page at a time. It lives inside the table's root
  // (so a modal's focus trap doesn't fight it) with position: fixed, placed
  // like the bubble so it never leaves the window.
  var MENU = null;   // { st, k, el, boton }
  function abrirMenu(st, k, boton, enfocar) {
    cerrarMenu(false);
    var f = st.filtros[k];
    if (!f) return;
    var m = nodo('div', 'hdt-menu');
    m.setAttribute('role', 'group');
    m.setAttribute('aria-label', f.titulo);
    f.opciones.forEach(function (op) {
      var l = nodo('label', 'hdt-menu-op');
      var cb = nodo('input');
      cb.type = 'checkbox';
      cb.dataset.valor = op.valor;
      l.appendChild(cb);
      l.appendChild(nodo('span', 'hdt-menu-texto', op.texto));
      l.appendChild(nodo('span', 'hdt-menu-n'));
      // filtros[[k]]$ayuda: what the option means, on hover only (no space taken).
      if (op.ayuda) l.title = op.ayuda;
      m.appendChild(l);
    });
    m.addEventListener('change', function (e) {
      var v = e.target.dataset && e.target.dataset.valor;
      if (v == null) return;
      var s = st.fsel[f.campo] || (st.fsel[f.campo] = {});
      if (e.target.checked) s[v] = true; else delete s[v];
      aplicar(st);
    });
    st.root.appendChild(m);
    MENU = { st: st, k: k, el: m, boton: boton };
    boton.setAttribute('aria-expanded', 'true');
    contarMenu(st);
    colocar(m, boton.getBoundingClientRect());
    var primera = m.querySelector('input');
    if (enfocar && primera) primera.focus({ preventScroll: true });
  }

  function cerrarMenu(devolverFoco) {
    if (!MENU) return;
    var m = MENU;
    MENU = null;
    m.boton.setAttribute('aria-expanded', 'false');
    if (m.el.parentNode) m.el.parentNode.removeChild(m.el);
    if (devolverFoco) m.boton.focus({ preventScroll: true });
  }

  // Counts over what the search, the chip and the other filters leave.
  function contarMenu(st) {
    var f = st.filtros[MENU.k];
    if (!f) return;
    var activos = filtrosActivos(st), cuenta = {};
    var fv = st.fichas && st.ficha != null ? st.fichas.valores : null;
    st.trasBusq.forEach(function (i) {
      if ((fv && fv[i] !== st.ficha) || !pasaFiltros(st, activos, i, f)) return;
      cuenta[f.valores[i]] = (cuenta[f.valores[i]] || 0) + 1;
    });
    var s = st.fsel[f.campo] || {};
    Array.prototype.forEach.call(MENU.el.querySelectorAll('input'), function (cb) {
      cb.checked = !!s[cb.dataset.valor];
      cb.parentNode.lastChild.textContent = FMT_N.format(cuenta[cb.dataset.valor] || 0);
    });
  }

  // Esc and a press anywhere outside close it. Esc is caught before a
  // Bootstrap modal around the table sees it, so only the menu closes.
  document.addEventListener('keydown', function (e) {
    if (!MENU || e.key !== 'Escape') return;
    e.preventDefault();
    e.stopPropagation();
    cerrarMenu(true);
  }, true);
  document.addEventListener('mousedown', function (e) {
    if (MENU && !MENU.el.contains(e.target) && !MENU.boton.contains(e.target)) cerrarMenu(false);
  }, true);
  // Scrolling the page (or resizing it) moves the button: the menu follows.
  var menuPendiente = false;
  function seguirMenu() {
    if (!MENU || menuPendiente) return;
    menuPendiente = true;
    requestAnimationFrame(function () {
      menuPendiente = false;
      if (!MENU) return;
      if (!document.body.contains(MENU.boton)) { cerrarMenu(false); return; }
      colocar(MENU.el, MENU.boton.getBoundingClientRect());
    });
  }
  window.addEventListener('scroll', function (e) { if (MENU && !MENU.el.contains(e.target)) seguirMenu(); }, true);
  window.addEventListener('resize', seguirMenu);

  // ── Optional columns (columnas_opc) ──────────────────────────────────────
  // Shown: every column, minus the optional ones turned off in the
  // "Columnas" menu (or that start hidden), remembered per table in this
  // browser. Without the piece every column shows. Excel and Ctrl+C take
  // only the ones shown. "Vista completa", apart at the top of the menu,
  // shows them all without touching that choice: turned off, the table is
  // back to exactly the columns the user had. It is remembered too.
  function columnasVisibles(st) {
    var opc = !!st.p.columnas_opc;
    st.ver = [];
    st.cols.forEach(function (c, j) {
      var ver = !opc || !c.opcional || st.completa ? true
              : Object.prototype.hasOwnProperty.call(st.colVer, c.campo) ? !!st.colVer[c.campo] : c.visible !== false;
      if (ver) st.ver.push(j);
    });
    // The group's ▶/▼ and count go to the first column shown if theirs is hidden.
    st.grupoColVis = st.grupoCol < 0 ? -1 : st.ver.indexOf(st.grupoCol) >= 0 ? st.grupoCol : st.ver[0];
    if (st.btnColumnas) st.btnColumnas.hidden = !st.cols.some(function (c) { return c.opcional; });
  }

  function verColumna(st, campo, ver) {
    st.colVer[campo] = ver;
    try { localStorage.setItem('hdt.columnas.' + st.tabla, JSON.stringify(st.colVer)); } catch (e) {}
    rehacerColumnas(st);
  }

  function vistaCompleta(st, on) {
    st.completa = on;
    try { localStorage.setItem('hdt.columnas_completa.' + st.tabla, on ? '1' : '0'); } catch (e) {}
    rehacerColumnas(st);
  }

  function rehacerColumnas(st) {
    columnasVisibles(st);
    cabecera(st);
    st.trs = new Array(st.n);      // rows are built again with the new columns
    st.anchos = null;
    if (st.modo === 'ventana') { salirVentana(st); st.modo = null; }
    aplicar(st);
  }

  function abrirColumnas(st, boton) {
    cerrarMenu(false);
    var m = nodo('div', 'hdt-menu');
    m.setAttribute('role', 'group');
    m.setAttribute('aria-label', t('tablas.columnas'));
    var lc = nodo('label', 'hdt-menu-op hdt-menu-completa'), completa = nodo('input');
    completa.type = 'checkbox';
    completa.checked = !!st.completa;
    lc.appendChild(completa);
    lc.appendChild(nodo('span', 'hdt-menu-texto', t('tablas.columnas_completa')));
    m.appendChild(lc);
    m.appendChild(nodo('div', 'hdt-menu-sep'));
    var cajas = [];
    st.cols.forEach(function (c, j) {
      if (!c.opcional) return;
      var l = nodo('label', 'hdt-menu-op'), cb = nodo('input');
      cb.type = 'checkbox';
      cb.dataset.campo = c.campo;
      cb.j = j;
      l.appendChild(cb);
      l.appendChild(nodo('span', 'hdt-menu-texto', c.titulo));
      m.appendChild(l);
      cajas.push(cb);
    });
    // While "Vista completa" is on, every box shows checked and can't change.
    function marcar() {
      cajas.forEach(function (cb) { cb.checked = st.ver.indexOf(cb.j) >= 0; cb.disabled = !!st.completa; });
    }
    marcar();
    m.addEventListener('change', function (e) {
      if (e.target === completa) { vistaCompleta(st, completa.checked); marcar(); }
      else if (e.target.dataset && e.target.dataset.campo != null) verColumna(st, e.target.dataset.campo, e.target.checked);
    });
    st.root.appendChild(m);
    MENU = { st: st, k: 'columnas', el: m, boton: boton };
    boton.setAttribute('aria-expanded', 'true');
    colocar(m, boton.getBoundingClientRect());
    var primera = m.querySelector('input');
    if (primera) primera.focus({ preventScroll: true });
  }

  // ── Month navigation (nav_periodo) ───────────────────────────────────────
  var MES_DE = {};   // root element id -> month shown ("AAAA-MM")
  function textoMes(m) {
    return t('tablas.periodo.mes', { mes: t('comun.mes.' + Number(m.slice(5, 7))), anio: m.slice(0, 4) });
  }
  function sumarMes(m, d) {
    var n = Number(m.slice(0, 4)) * 12 + Number(m.slice(5, 7)) - 1 + d;
    var anio = Math.floor(n / 12), mes = n - anio * 12 + 1;
    return anio + '-' + (mes < 10 ? '0' : '') + mes;
  }
  function enviarPeriodo(st) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(st.ns + 'periodo', st.mes);
  }
  // The server moves the table to a month (t$ir_mes()); a container that
  // isn't painted yet opens on it.
  function recibirMes(msg) {
    var st = TABLAS[msg.id];
    if (st && st.btnMes && st.root === document.getElementById(msg.id)) elegirMes(st, msg.mes);
    else MES_DE[msg.id] = msg.mes;
  }
  // A new month is a new list: back to the top, and the height may shrink.
  function elegirMes(st, m) {
    if (!m || m === st.mes) return;
    st.mes = MES_DE[st.root.id] = m;
    st.btnMes.textContent = textoMes(m);
    st.scroll.scrollTop = 0;
    aplicar(st, false, 0);
    programarAlto(st, true);
    enviarPeriodo(st);
  }

  // Picker: the year with arrows and its twelve months; a dot marks the
  // months that have rows.
  function abrirMeses(st, boton) {
    cerrarMenu(false);
    var m = nodo('div', 'hdt-menu hdt-meses');
    m.setAttribute('role', 'dialog');
    m.setAttribute('aria-label', t('tablas.periodo.elegir'));
    var anio = Number(st.mes.slice(0, 4)), conFilas = {};
    (st.meses || []).forEach(function (x) { if (x) conFilas[x] = true; });
    var cab = nodo('div', 'hdt-meses-cab');
    var ant = nodo('button', 'hdt-btn hdt-mes-flecha', '‹');
    var sig = nodo('button', 'hdt-btn hdt-mes-flecha', '›');
    var etiqueta = nodo('span', 'hdt-meses-anio');
    ant.type = sig.type = 'button';
    ant.setAttribute('aria-label', t('tablas.periodo.anio_anterior'));
    sig.setAttribute('aria-label', t('tablas.periodo.anio_siguiente'));
    cab.appendChild(ant);
    cab.appendChild(etiqueta);
    cab.appendChild(sig);
    var rejilla = nodo('div', 'hdt-meses-rejilla');
    function pintar() {
      etiqueta.textContent = anio;
      rejilla.textContent = '';
      for (var k = 1; k <= 12; k++) {
        var v = anio + '-' + (k < 10 ? '0' : '') + k;
        var b = nodo('button', 'hdt-mes' + (v === st.mes ? ' hdt-on' : '') + (conFilas[v] ? ' hdt-con-filas' : ''),
                     t('comun.mes.' + k));
        b.type = 'button';
        b.dataset.mes = v;
        b.setAttribute('aria-label', textoMes(v));
        rejilla.appendChild(b);
      }
    }
    ant.addEventListener('click', function () { anio--; pintar(); });
    sig.addEventListener('click', function () { anio++; pintar(); });
    rejilla.addEventListener('click', function (e) {
      var b = e.target.closest('button.hdt-mes');
      if (!b) return;
      cerrarMenu(true);
      elegirMes(st, b.dataset.mes);
    });
    pintar();
    m.appendChild(cab);
    m.appendChild(rejilla);
    st.root.appendChild(m);
    MENU = { st: st, k: 'mes', el: m, boton: boton };
    boton.setAttribute('aria-expanded', 'true');
    colocar(m, boton.getBoundingClientRect());
    var actual = rejilla.querySelector('.hdt-on') || rejilla.firstChild;
    actual.focus({ preventScroll: true });
  }

  // Places a position: fixed element under the rect r (above it if it
  // doesn't fit below), always inside the window. The bubble and the filter
  // menus share it.
  function colocar(el, r, hueco) {
    var w = el.getBoundingClientRect(), g = hueco == null ? 4 : hueco;
    var left = r.left, top = r.bottom + g;
    if (left + w.width > window.innerWidth - 8) left = Math.max(8, window.innerWidth - w.width - 8);
    if (top + w.height > window.innerHeight - 8) top = Math.max(8, r.top - w.height - g);
    el.style.left = left + 'px';
    el.style.top = top + 'px';
    // A transformed ancestor (a modal while it animates) moves what's
    // fixed inside it; correct by what actually landed.
    var real = el.getBoundingClientRect();
    if (Math.abs(real.left - left) > 0.5) el.style.left = (2 * left - real.left) + 'px';
    if (Math.abs(real.top - top) > 0.5) el.style.top = (2 * top - real.top) + 'px';
  }

  function densidad(st, modo, guardar) {
    st.root.classList.toggle('hdt-normal', modo === 'normal');
    st.btnDens.textContent = t(modo === 'normal' ? 'tablas.densidad.normal' : 'tablas.densidad.compacta');
    st.btnDens.classList.toggle('hdt-on', modo === 'normal');
    if (guardar) { try { localStorage.setItem('hdt.densidad.' + st.tabla, modo); } catch (e) {} }
    // Row height and column widths change with the density: measure again.
    st.altoFila = null; st.altoMedido = false; st.anchos = null;
    if (st.modo === 'ventana') { var top = st.scroll.scrollTop; salirVentana(st); st.modo = null; pintarFilas(st, top); }
    if (st.scroll) programarAlto(st, true);
  }

  // ── MÓVIL F1: the table's own zoom ───────────────────────────────────────
  // --hdt-zoom scales the table's text (and with it the rows and the
  // columns; hdtable.css, under 768 px). Changing it is CSS only: instant,
  // nothing goes to the server. `vivo` = in the middle of a pinch: only the
  // variable and the fixed columns; the full measuring (like a density
  // change) when the fingers lift.
  function aplicarZoom(st, z, guardar, vivo) {
    z = Math.min(HDT_ZOOM_MAX, Math.max(HDT_ZOOM_MIN, Math.round(z * 100) / 100));
    st.zoom = z;
    st.root.style.setProperty('--hdt-zoom', String(z));
    if (st.btnZoomPct) st.btnZoomPct.textContent = Math.round(z * 100) + ' %';
    if (st.btnZoomMenos) st.btnZoomMenos.disabled = z <= HDT_ZOOM_MIN;
    if (st.btnZoomMas) st.btnZoomMas.disabled = z >= HDT_ZOOM_MAX;
    if (st.nFijas) pegarFijas(st);
    if (vivo) return;
    if (guardar) { try { localStorage.setItem('hdt.zoom.' + st.tabla, String(z)); } catch (e) {} }
    st.altoFila = null; st.altoMedido = false; st.anchos = null;
    if (st.modo === 'ventana') { var top = st.scroll.scrollTop; salirVentana(st); st.modo = null; pintarFilas(st, top); }
    if (st.scroll) programarAlto(st, true);
  }
  // The zoom at which the whole table fits the box's width.
  function zoomAncho(st) {
    var w = st.tabla_el ? st.tabla_el.scrollWidth : 0, caja = st.scroll ? st.scroll.clientWidth : 0;
    return w && caja ? st.zoom * caja / w : 1;
  }
  // Fit to the width; if it already fits (or nearly), back to 100 %.
  function alternarAjuste(st) {
    var a = Math.max(HDT_ZOOM_MIN, Math.min(1, zoomAncho(st)));   // a table too wide even at the minimum: the minimum
    aplicarZoom(st, Math.abs(st.zoom - a) < 0.03 ? 1 : a, true);
  }
  // Pinch on the table: two fingers zoom it, around the point between them
  // (the box scrolls so that point stays under the fingers); one finger
  // scrolls it as always. Double tap on the header: fit / 100 %; the first
  // tap's sort is undone (the second tap never reaches the click).
  function gestosMovil(st) {
    var pinza = null, cuadro = 0;
    function dist(t) { return Math.hypot(t[0].clientX - t[1].clientX, t[0].clientY - t[1].clientY); }
    st.scroll.addEventListener('touchstart', function (e) {
      if (e.touches.length !== 2) return;
      var r = st.scroll.getBoundingClientRect();
      pinza = { d0: dist(e.touches) || 1, z0: st.zoom,
                fx: (e.touches[0].clientX + e.touches[1].clientX) / 2 - r.left,
                fy: (e.touches[0].clientY + e.touches[1].clientY) / 2 - r.top };
    }, { passive: true });
    st.scroll.addEventListener('touchmove', function (e) {
      if (!pinza || e.touches.length !== 2) return;
      var z = pinza.z0 * dist(e.touches) / pinza.d0;
      if (cuadro) return;
      cuadro = requestAnimationFrame(function () {
        cuadro = 0;
        var antes = st.zoom, sl = st.scroll.scrollLeft, stp = st.scroll.scrollTop;
        aplicarZoom(st, z, false, true);
        var k = st.zoom / antes;
        st.scroll.scrollLeft = (sl + pinza.fx) * k - pinza.fx;
        st.scroll.scrollTop = (stp + pinza.fy) * k - pinza.fy;
      });
    }, { passive: true });
    function soltar(e) {
      if (!pinza || e.touches.length >= 2) return;
      pinza = null;
      if (cuadro) { cancelAnimationFrame(cuadro); cuadro = 0; }
      aplicarZoom(st, st.zoom, true);
    }
    st.scroll.addEventListener('touchend', soltar, { passive: true });
    st.scroll.addEventListener('touchcancel', soltar, { passive: true });

    var ultimo = null;
    st.thead.addEventListener('touchstart', function (e) {
      if (e.touches.length !== 1) return;
      if (!ultimo || performance.now() - ultimo.t > HDT_DOBLE_MS) st.ordenAntesToque = { col: st.orden.col, dir: st.orden.dir };
    }, { passive: true });
    st.thead.addEventListener('touchend', function (e) {
      if (e.touches.length || e.changedTouches.length !== 1) return;
      var p = e.changedTouches[0], ahora = performance.now();
      if (ultimo && ahora - ultimo.t <= HDT_DOBLE_MS &&
          Math.abs(p.clientX - ultimo.x) < HDT_DOBLE_PX && Math.abs(p.clientY - ultimo.y) < HDT_DOBLE_PX) {
        e.preventDefault();               // no second click: no second sort
        ultimo = null;
        var o = st.ordenAntesToque;
        if (o && (o.col !== st.orden.col || o.dir !== st.orden.dir)) { st.orden = o; aplicar(st); }
        alternarAjuste(st);
        return;
      }
      ultimo = { t: ahora, x: p.clientX, y: p.clientY };
    });
  }

  function cargar(st, msg) {
    var t0 = performance.now();
    var f = msg.filas || {};
    var arriba = st.scroll.scrollTop, izq = st.scroll.scrollLeft;
    // A cell being typed in when new data comes: the rows are rebuilt, so
    // it reopens on the same row (by id) with what was typed, if the row
    // is still there.
    var editor = st.editor ? { id: st.editor.id, texto: st.editor.input.value } : null;
    st.editor = null;

    var cabeza = { columnas: msg.columnas, acciones: msg.acciones_fila || null, ocultas: OCULTAS[st.root.id] || null };
    var colsCambian = JSON.stringify(cabeza) !== JSON.stringify(st.colsMeta);
    st.colsMeta = cabeza;
    // Row actions in catalog order; .acciones narrows them per row, and
    // acciones_ocultas takes some away for this user (no permission).
    st.accFila = sinOcultas(st, st.p.acc_fila ? arr(msg.acciones_fila) : []);
    if (st.accBarraTodas) st.accBarra = sinOcultas(st, st.accBarraTodas);
    st.permitidas = f.acciones == null ? null : arr(f.acciones).map(function (s) {
      var set = {};
      String(s || '').split(',').forEach(function (a) { if (a) set[a] = true; });
      return set;
    });
    // The sort follows its column by field, not by position: new columns
    // keep it if that field is still there.
    var campoOrden = st.orden.col >= 0 && st.cols[st.orden.col] ? st.cols[st.orden.col].campo : null;
    st.cols = arr(msg.columnas);
    st.ids = arr(f.ids).map(String);
    st.n = st.ids.length;
    st.bloq = arr(f.bloqueada);
    st.moneda = arr(f.moneda);
    // T55: the decimals of each currency (a catalog fact, the same for every
    // table) and the field that holds the currency.
    if (f.decimales) Object.keys(f.decimales).forEach(function (m) { DEC[m] = Number(f.decimales[m]); });
    st.campoMoneda = f.campo_moneda || '';
    st.tipo = arr(f.tipo);
    st.prov = arr(f.provision);
    if (st.cbEncabezado && typeof msg.encabezado === 'boolean') st.cbEncabezado.checked = msg.encabezado;
    // Groups (expandir): each row's group key ("" = no group) and the column
    // that shows ▶/▼, the count and the name.
    st.grupoClave = st.p.expandir && msg.grupo ? arr(msg.grupo.claves) : null;
    st.grupoCol = st.grupoClave ? msg.grupo.columna : -1;
    st.grupoTit = st.grupoClave && msg.grupo.titulos ? arr(msg.grupo.titulos) : null;
    st.agr = arr(f.agregado);
    st.adj = arr(f.adjuntos);
    st.fijar = arr(f.fijar);
    st.hayFijas = st.fijar.some(Boolean);
    // T17b: how urgent each row is (semaforo), whether it's a child of the
    // row above (sangria) and what a cell click sends (accion_celda).
    st.sem = st.p.semaforo && f.semaforo ? arr(f.semaforo) : null;
    // filas_resumen (T17c): rows the module works out (the Flujo's net and
    // position), "" = a row of the data.
    st.res = st.p.filas_resumen && f.resumen ? arr(f.resumen) : null;
    st.niv = st.p.sangria && f.nivel ? arr(f.nivel) : null;
    st.celdaCfg = st.p.accion_celda ? msg.celda || null : null;
    st.meses = st.mes && msg.periodo ? arr(msg.periodo.meses) : null;
    st.fijarTitulo = msg.periodo ? msg.periodo.fijar_titulo : null;
    // Sections (agrupar): per level, each row's value, its rank in the
    // level's order and the label to show.
    st.secciones = st.p.agrupar && msg.secciones ? arr(msg.secciones).map(function (s) {
      var rangoDe = {}, textos = {};
      arr(s.opciones).forEach(function (op, k) { rangoDe[op.valor] = k; textos[op.valor] = op.texto; });
      var valores = arr(s.valores);
      return { campo: s.campo, valores: valores, textos: textos,
               rango: valores.map(function (v) { return rangoDe[v] == null ? 1e9 : rangoDe[v]; }) };
    }) : null;
    if (st.secciones && !st.secciones.length) st.secciones = null;
    if (msg.fichas) {
      st.fichas = { valores: arr(msg.fichas.valores), opciones: arr(msg.fichas.opciones), mostrar: msg.fichas.mostrar };
      // fichas$inicial: the chip it opens on, once; after that it's the user's (T09).
      if (!st.fichaInicial) { st.fichaInicial = true; if (msg.fichas.inicial != null) st.ficha = msg.fichas.inicial; }
    }
    if (st.filtrosEl) cargarFiltros(st, msg.filtros);
    st.celdas = arr(f.celdas).map(function (c) {
      return { mostrar: arr(c.mostrar), orden: arr(c.orden), copiar: arr(c.copiar), tono: c.tono ? arr(c.tono) : null,
               completo: c.completo ? arr(c.completo) : null, valor: c.valor ? arr(c.valor) : null,
               corto: c.corto ? arr(c.corto) : null,
               cid: c.cid ? arr(c.cid) : null, marca: c.marca ? arr(c.marca) : null,
               boton: c.boton ? arr(c.boton) : null, cn: c.n ? arr(c.n) : null, mano: c.mano ? arr(c.mano) : null,
               aprox: c.aprox ? arr(c.aprox) : null, aproxTotal: c.aprox_total ? String(c.aprox_total) : '',
               edf: c.edf ? arr(c.edf) : null,
               min: c.min ? arr(c.min) : null, max: c.max ? arr(c.max) : null };
    });
    st.idx = {};
    for (var i = 0; i < st.n; i++) st.idx[st.ids[i]] = i;
    // edicion_celda (T14): amounts typed live by id, so they survive search,
    // sort, filters and window mode. New data: a row that's gone (or locked
    // now) loses its own, as with the selection; the rest are checked
    // against their new bounds.
    st.colEd = -1;
    if (st.p.edicion_celda) st.cols.forEach(function (c, j) { if (st.colEd < 0 && c.editable) st.colEd = j; });
    // opcion_fila: the choices live by id too. A row that's gone or locked
    // loses its own; one the data now says the same is no choice any more.
    st.colOp = -1;
    if (st.p.opcion_fila) st.cols.forEach(function (c, j) { if (st.colOp < 0 && c.tipo === 'opcion') st.colOp = j; });
    var opAntes = JSON.stringify(st.op);
    Object.keys(st.op).forEach(function (id) {
      var k = st.idx[id];
      if (st.colOp < 0 || k == null || st.bloq[k] || st.celdas[st.colOp].valor[k] === st.op[id]) delete st.op[id];
    });
    if (JSON.stringify(st.op) !== opAntes) enviarOpciones(st);
    var edAntes = JSON.stringify(st.ed);
    Object.keys(st.ed).forEach(function (id) {
      var k = st.idx[id];
      if (st.colEd < 0 || k == null || st.bloq[k] || !editableFila(st, k)) delete st.ed[id];
      else st.ed[id].valido = edValido(st, k, st.ed[id].valor);
    });
    if (JSON.stringify(st.ed) !== edAntes) enviarEdiciones(st);
    // casillas_columna (T68): ticked cells live by field and id, so they
    // survive search, sort, filters and window mode. New data: a cell whose
    // row is gone or locked, or that the data now says the same, is no
    // change any more.
    st.colsCas = [];
    if (st.p.casillas_columna) st.cols.forEach(function (c, j) { if (c.tipo === 'casilla') st.colsCas.push(j); });
    var casAntes = JSON.stringify(st.cas), jDe = {};
    st.colsCas.forEach(function (j) { jDe[st.cols[j].campo] = j; });
    Object.keys(st.cas).forEach(function (campo) {
      var jc = jDe[campo];
      Object.keys(st.cas[campo]).forEach(function (id) {
        var k = st.idx[id];
        if (jc == null || k == null || st.bloq[k] || !!st.celdas[jc].valor[k] === st.cas[campo][id]) delete st.cas[campo][id];
      });
      if (!Object.keys(st.cas[campo]).length) delete st.cas[campo];
    });
    if (JSON.stringify(st.cas) !== casAntes) enviarCasillas(st);
    st.colEt = -1;
    st.cols.forEach(function (c, j) { if (st.colEt < 0 && c.tipo === 'etiqueta') st.colEt = j; });
    st.suma = -1;
    for (var j = 0; j < st.cols.length; j++) {
      if (st.cols[j].tipo === 'dinero' && st.cols[j].sumar) { st.suma = j; break; }
    }
    // sumas_columnas (T17c): every summed column adds up in its group's row;
    // with several sums there is no single total (footer, bands, chips).
    st.sumas = null;
    if (st.p.sumas_columnas) {
      st.sumas = [];
      st.cols.forEach(function (c, j) { if (c.tipo === 'dinero' && c.sumar) st.sumas.push(j); });
      st.suma = -1;
    }
    // The registry's default order (hd_registro `orden`, Luis 2026-12-21):
    // the table is born with it and keeps it on every refresh, until the
    // user sorts by hand (st.ordenElegido) -- then theirs holds, even "none".
    if (msg.orden && !st.ordenElegido) {
      var jo = st.cols.map(function (c) { return c.campo; }).indexOf(msg.orden.campo);
      if (jo >= 0) {
        st.orden = { col: jo, dir: Number(msg.orden.dir) < 0 ? -1 : 1 };
        campoOrden = msg.orden.campo;
      }
    }
    columnasVisibles(st);
    if (colsCambian) {
      cabecera(st);
      st.anchos = null;
      st.orden.col = st.cols.map(function (c) { return c.campo; }).indexOf(campoOrden);
    }

    // Selection survives a refresh, minus ids that no longer exist.
    var antes = st.sel.size;
    st.sel.forEach(function (id) { if (!(id in st.idx) || st.bloq[st.idx[id]]) st.sel.delete(id); });
    if (st.ancla != null && !(st.ancla in st.idx)) st.ancla = null;

    if (st.p.buscar) {
      st.busq = new Array(st.n);
      for (i = 0; i < st.n; i++) {
        var partes = [];
        // Shown and raw values: "1234.5" and "2026-10-29" find rows too.
        for (j = 0; j < st.celdas.length; j++) partes.push(st.celdas[j].mostrar[i], st.celdas[j].copiar[i]);
        st.busq[i] = plano(partes.join(' '));
      }
    }
    // Rows are built when first painted (trDe), not all up front.
    st.trs = new Array(st.n);

    aplicar(st, true, arriba);
    // An open filter menu is rebuilt: its values may have changed.
    if (MENU && MENU.st === st && typeof MENU.k === 'number') abrirMenu(st, MENU.k, MENU.boton, false);
    st.scroll.scrollLeft = izq;
    st.medidas.pintado = performance.now() - t0;
    if (st.sel.size !== antes) enviarSel(st);
    if (editor && editor.id in st.idx && !st.bloq[st.idx[editor.id]] && st.colEd >= 0)
      abrirEditor(st, st.idx[editor.id], editor.texto);
  }

  function cabecera(st) {
    st.thead.textContent = '';
    var tr = nodo('tr');
    // columna_fija (T17a): the fixed columns are the first ones shown (the
    // server checks it); with any, the checkbox column stays at the left too.
    st.nFijas = 0;
    st.posFija = {};
    if (st.p.columna_fija) while (st.nFijas < st.ver.length && st.cols[st.ver[st.nFijas]].fija) {
      st.posFija[st.ver[st.nFijas]] = st.nFijas;
      st.nFijas++;
    }
    // MÓVIL F1: on a phone the first column shown stays at the left when the
    // table scrolls sideways (who / what), with the same machinery.
    if (!st.nFijas && esMovil() && st.ver.length > 1) { st.posFija[st.ver[0]] = 0; st.nFijas = 1; }
    st.root.classList.toggle('hdt-con-fijas', st.nFijas > 0);
    // Only a matrix pays for matriz() on each cell; any other table, nothing.
    st.matriz = st.nFijas > 0 || (!!st.p.tono_celda && st.ver.some(function (j) { return st.cols[j].destacar; }));
    if (st.p.casillas) {
      var th0 = nodo('th', 'hdt-cb' + (st.nFijas ? ' hdt-fija-cb' : ''));
      if (st.p.sel_todos) {
        st.cbTodos = nodo('input', 'hdt-cbx-todos');
        st.cbTodos.type = 'checkbox';
        st.cbTodos.setAttribute('aria-label', t('tablas.seleccionar_todos'));
        th0.appendChild(st.cbTodos);
      }
      tr.appendChild(th0);
    }
    // Only the columns shown (columnas_opc); data-col keeps the column's
    // index among all of them.
    st.casCab = {};
    st.ths = st.ver.map(function (j) {
      var c = st.cols[j], th = nodo('th', c.alinear === 'derecha' ? 'hdt-der' : '');
      th.dataset.col = j;
      if (st.matriz) matriz(st, th, j);
      if (c.ancho) th.style.width = c.ancho + 'px';
      // casillas_columna (T68): the whole column's box before its title,
      // and how many are ticked after it.
      var casCab = st.p.casillas_columna && c.tipo === 'casilla';
      if (casCab) {
        th.classList.add('hdt-cas-th');
        var cbc = nodo('input', 'hdt-cas-todos');
        cbc.type = 'checkbox';
        cbc.dataset.col = j;
        cbc.setAttribute('aria-label', t('tablas.casillas.columna', { columna: c.titulo }));
        th.appendChild(cbc);
      }
      th.appendChild(nodo('span', '', c.titulo));
      if (casCab) { st.casCab[j] = { cb: cbc, n: nodo('span', 'hdt-cas-n') }; th.appendChild(st.casCab[j].n); }
      if (st.p.ordenar) { th.classList.add('hdt-ordenable'); th.appendChild(nodo('span', 'hdt-flecha')); }
      tr.appendChild(th);
      return th;
    });
    if (st.accFila.length) {
      var tha = nodo('th', 'hdt-acc');
      tha.setAttribute('aria-label', t('tablas.acciones'));
      // Invisible mold with every button, so the column is always as wide as
      // the widest row can be -- also when window mode freezes widths from a
      // sample that may not include the text button.
      var molde = nodo('div', 'hdt-acc-molde');
      molde.setAttribute('aria-hidden', 'true');
      if (st.p.agregado) molde.appendChild(nodo('span', 'hdt-agregado', '\u2713'));
      if (st.p.adjuntos) molde.appendChild(nodoIcono('span', 'hdt-accion hdt-adjuntos', ICONO_ADJUNTOS, ' 99'));
      st.accFila.forEach(function (a) {
        var texto = a.estilo === 'texto';
        molde.appendChild(nodoIcono('span', 'hdt-accion' + (texto ? ' hdt-accion-texto' : ''), texto ? a.titulo : a.icono));
      });
      tha.appendChild(molde);
      tr.appendChild(tha);
    }
    st.thead.appendChild(tr);
  }

  function trDe(st, i) { return st.trs[i] || (st.trs[i] = fila(st, i)); }

  // A row's marks: ✓ already in Agenda de Hoy (agregado; it doesn't lock
  // the row) and the clip with how many attachments (adjuntos), a button
  // that sends accion "adjuntos" without marking the row.
  function marcasFila(st, i) {
    // With the row action "agregar" the ✓ is that button itself (botonesFila).
    var ag = st.p.agregado && st.agr[i] && !conAgregar(st),
        n = st.p.adjuntos ? Number(st.adj[i]) || 0 : 0;
    if (!ag && !n) return null;
    var frag = document.createDocumentFragment();
    if (ag) {
      var v = nodo('span', 'hdt-agregado', '\u2713');
      v.title = t('tablas.agregado');
      v.setAttribute('aria-label', v.title);
      frag.appendChild(v);
    }
    if (n) {
      var b = nodoIcono('button', 'hdt-accion hdt-adjuntos', ICONO_ADJUNTOS, ' ' + FMT_N.format(n));
      b.type = 'button';
      b.dataset.accion = 'adjuntos';
      b.title = t('tablas.accion.adjuntos');
      b.setAttribute('aria-label', b.title);
      frag.appendChild(b);
    }
    return frag;
  }

  function conAgregar(st) { return st.accFila.some(function (a) { return a.accion === 'agregar'; }); }

  // Right-aligned row buttons, always in catalog order. .acciones only hides
  // buttons; the server checks the permission again (see R/hd_table.R).
  // The row's marks go first, in the same column.
  function botonesFila(st, i) {
    var td = nodo('td', 'hdt-acc');
    var marcas = marcasFila(st, i);
    if (marcas) td.appendChild(marcas);
    var permitidas = st.permitidas ? st.permitidas[i] : null;
    st.accFila.forEach(function (a) {
      // crear_provision is the one button with text instead of an icon.
      var texto = a.estilo === 'texto';
      // An action this row doesn't show leaves an invisible gap of its own
      // width, so every action keeps its column across rows.
      if ((permitidas && !permitidas[a.accion]) || (a.accion === 'provision' && !st.prov[i])) {
        var hueco = nodoIcono('span', 'hdt-accion hdt-accion-hueco' + (texto ? ' hdt-accion-texto' : ''), texto ? a.titulo : a.icono);
        hueco.setAttribute('aria-hidden', 'true');
        td.appendChild(hueco);
        return;
      }
      // "agregar" on a row already in the Agenda: ✓, and the same button
      // takes it out (accion "quitar_agenda").
      var quitar = a.accion === 'agregar' && st.p.agregado && st.agr[i];
      var b = nodoIcono('button', 'hdt-accion' + (texto ? ' hdt-accion-texto' : '') + (quitar ? ' hdt-quitar-agenda' : ''),
                        quitar ? '\u2713' : texto ? a.titulo : a.icono);
      b.type = 'button';
      b.dataset.accion = quitar ? 'quitar_agenda' : a.accion;
      b.title = quitar ? t('tablas.accion.quitar_agenda') : a.titulo;
      b.setAttribute('aria-label', b.title);
      td.appendChild(b);
    });
    return td;
  }

  // extra: more fields for the server (a cell's: celda, columna).
  function enviarAccion(st, accion, ids, valor, de, extra) {
    var a = { accion: accion, ids: ids, nonce: Math.random() };
    if (valor != null) a.valor = valor;
    if (de) a.de = de;
    if (extra) Object.keys(extra).forEach(function (k) { a[k] = extra[k]; });
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(st.ns + 'accion', a, { priority: 'event' });
  }

  function fila(st, i) {
    var tr = nodo('tr');
    tr._i = i;
    if (st.bloq[i]) tr.className = 'hdt-bloq';
    var prov = st.p.provision && st.prov[i];
    if (prov) tr.classList.add('hdt-prov');
    var marcada = st.sel.has(st.ids[i]);
    if (marcada) tr.classList.add('hdt-sel');
    if (st.p.casillas) {
      var td0 = nodo('td', 'hdt-cb' + (st.nFijas ? ' hdt-fija-cb' : ''));
      var cb = nodo('input', 'hdt-cbx');
      cb.type = 'checkbox';
      cb.checked = marcada;
      cb.disabled = !!st.bloq[i];
      td0.appendChild(cb);
      tr.appendChild(td0);
    }
    if (st.miembro && st.miembro[i]) tr.classList.add('hdt-miembro');
    var sem = st.sem && st.sem[i];
    if (sem) tr.classList.add('hdt-sem-' + String(sem).replace(/[^a-z_]/g, ''));
    var hija = st.niv && st.niv[i] > 0;
    if (hija) tr.classList.add('hdt-hija');
    if (st.res && st.res[i]) tr.classList.add('hdt-resumen', 'hdt-resumen-' + String(st.res[i]).replace(/[^a-z_]/g, ''));
    var et = tonoEtiqueta(st, i);
    if (et) tr.classList.add('hdt-et-' + et);
    for (var k = 0; k < st.ver.length; k++) {
      var j = st.ver[k], td = celdaVacia(st, j);
      td._c = j;
      // Provision rows: one badge, always in the first column shown.
      if (prov && k === 0) td.appendChild(nodo('span', 'hdt-ins hdt-tono-morado hdt-ins-prov', t('tablas.provision')));
      // Without a row-actions column, the marks go in the first one.
      if (k === 0 && !st.accFila.length) { var marcas = marcasFila(st, i); if (marcas) td.appendChild(marcas); }
      // sangria: a child row (a liability's fee) hangs from the row above.
      if (k === 0 && hija) { td.classList.add('hdt-sangria'); td.appendChild(nodo('span', 'hdt-sangria-flecha', '\u21b3')); }
      if (j === st.colEd) pintarEditable(st, td, i);
      else if (j === st.colOp) pintarOpcion(st, td, i);
      else if (st.p.casillas_columna && st.cols[j].tipo === 'casilla') pintarCasilla(st, td, j, i);
      else pintarCelda(st, td, j, i);
      tr.appendChild(td);
    }
    if (st.accFila.length) tr.appendChild(botonesFila(st, i));
    return tr;
  }

  // The row's tag tone (its background, with the `etiquetas` piece).
  function tonoEtiqueta(st, i) {
    if (!st.p.etiquetas || st.colEt < 0 || i == null) return null;
    var te = (st.celdas[st.colEt].tono || [])[i];
    return te && te !== 'neutro' ? String(te).replace(/[^a-z_]/g, '') : null;
  }

  // A group's strongest tag: its row with the first tag in order.
  function etiquetaFuerte(st, filas) {
    if (st.colEt < 0) return null;
    var o = st.celdas[st.colEt].orden, mejor = null;
    filas.forEach(function (i) {
      if (o[i] == null || o[i] === '') return;
      if (mejor == null || o[i] < o[mejor]) mejor = i;
    });
    return mejor;
  }

  function celdaVacia(st, j) {
    var c = st.cols[j], td = nodo('td');
    if (c.alinear === 'derecha') td.classList.add('hdt-der');
    if (c.recorte && st.p.recorte) td.classList.add('hdt-recorte');
    if (c.ancho) { td.classList.add('hdt-recorte'); td.style.maxWidth = c.ancho + 'px'; }
    if (j === st.grupoColVis) td.classList.add('hdt-col-grupo');
    if (st.matriz) matriz(st, td, j);
    return td;
  }

  // ── Matrix base (T17a) ───────────────────────────────────────────────────
  // A header or body cell of column j: fixed at the left (columna_fija; its
  // offset is a variable pegarFijas() measures) and/or shaded (destacar,
  // tono_celda). Nothing for any other table.
  function matriz(st, el, j) {
    var c = st.cols[j], k = st.nFijas ? st.posFija[j] : null;
    if (k != null) {
      el.classList.add('hdt-fija');
      if (k === st.nFijas - 1) el.classList.add('hdt-fija-ultima');
      el.style.left = 'var(--hdt-fija-' + k + ', 0px)';
    }
    if (st.p.tono_celda && c.destacar) el.classList.add('hdt-destacar');
  }
  // Each fixed column's left offset: the widths before it (the checkbox
  // column's too), measured after the paint like the bands' heights. A new
  // search or new data can change the widths, so on every paint.
  function pegarFijas(st) {
    if (!st.nFijas || !st.ths) return;
    var cb = st.thead.querySelector('th.hdt-cb'), x = cb ? cb.getBoundingClientRect().width : 0;
    for (var k = 0; k < st.nFijas; k++) {
      st.root.style.setProperty('--hdt-fija-' + k, x + 'px');
      x += st.ths[k].getBoundingClientRect().width;
    }
  }

  // Row i's value in column j. Badges only with the `insignias` piece;
  // otherwise the same text, plain.
  function pintarCelda(st, td, j, i) {
    var c = st.cols[j], v = st.celdas[j].mostrar[i];
    // MÓVIL F2: a company's initials on a phone (iniciales_movil of
    // col_empresa or col_texto); the bubble still says its name (tipAbrir: mostrar).
    if (esMovil() && st.celdas[j].corto && st.celdas[j].corto[i]) v = st.celdas[j].corto[i];
    // tono_celda (T17a): an amount's tone -- by its sign, the text; by a
    // state, the cell too. Only the closed list reaches here (the server
    // drops anything else); the class name is cleaned all the same.
    if (st.p.tono_celda && c.tipo === 'dinero' && c.tono && st.celdas[j].tono) {
      var tc = String(st.celdas[j].tono[i] || '').replace(/[^a-z_]/g, '');
      if (tc) td.classList.add('hdt-tc-' + tc, 'hdt-tc-' + (c.tono === 'signo' ? 'signo' : 'estado'));
    }
    // dinero_compacto: "$4.5M" says the full amount in the bubble; a table
    // without the bubble (copiar_celda) says it on hover all the same.
    if (c.tipo === 'dinero' && !st.p.copiar_celda && st.celdas[j].completo && st.celdas[j].completo[i])
      td.title = st.celdas[j].completo[i];
    if (st.p.insignias && c.tipo === 'empresa' && v) td.appendChild(nodo('span', 'hdt-ins hdt-emp', v));
    // Tags (etiquetas): the same pill, in the tone HD_ETIQUETAS gives.
    else if (((st.p.insignias && c.tipo === 'insignia') || (st.p.etiquetas && c.tipo === 'etiqueta')) && v) {
      var tono = String((st.celdas[j].tono || [])[i] || 'neutro').replace(/[^a-z_]/g, '');
      td.appendChild(nodo('span', 'hdt-ins hdt-tono-' + tono, v));
    } else {
      // T55: a money cell says its currency when the table shows it nowhere else.
      if (c.tipo === 'dinero' && v && celdaLlevaCodigo(st)) v = conCodigo(v, st.moneda[i] || '');
      td.appendChild(document.createTextNode(v == null ? '' : v));
    }
    // An approximate amount on any money column (fix-aprox-pantallas): "≈"
    // before it, its help on hover, as text. accion_celda paints its own.
    if (c.tipo === 'dinero' && !c.accion && st.celdas[j].aprox && st.celdas[j].aprox[i]) {
      var ax = nodo('span', 'hdt-celda-aprox', '≈');
      ax.title = String(st.celdas[j].aprox[i]);
      td.insertBefore(ax, td.firstChild);
    }
    if (st.celdaCfg && c.accion && st.celdas[j].cid) pintarCeldaAccion(st, td, j, i);
  }

  // ── A cell that is something of its own (accion_celda, T17b) ─────────────
  // Pasivos: one provision of a liability on a date. Before the amount, its
  // mark (◷ pending, ! overdue, ✓ paid); after it, how many it adds up when
  // more than one, and its button (⚡ convert, ↩ receipt). A click on a cell
  // with an id sends accion_celda$clic; a button sends its own name. Neither
  // marks the row. Ids travel as data, never as code.
  function pintarCeldaAccion(st, td, j, i) {
    var cel = st.celdas[j], cfg = st.celdaCfg;
    var ma = cel.marca && cel.marca[i], bo = cel.boton && cel.boton[i], n = Number(cel.cn && cel.cn[i]) || 0;
    // An approximate amount (Pasivos: USD converted with today's FIX): "≈"
    // before it, its help on hover. Before the mark, so the mark stays first.
    var ax = cel.aprox && cel.aprox[i];
    if (ax) {
      var a = nodo('span', 'hdt-celda-aprox', '≈');
      a.title = String(ax);
      td.insertBefore(a, td.firstChild);
    }
    if (ma && cfg.marcas[ma]) {
      var m = nodo('span', 'hdt-celda-marca hdt-celda-' + String(ma).replace(/[^a-z_]/g, ''), cfg.marcas[ma].icono);
      m.title = cfg.marcas[ma].titulo;
      td.insertBefore(m, td.firstChild);
    }
    if (n > 1) {
      var cuenta = nodo('span', 'hdt-celda-n', FMT_N.format(n));
      cuenta.title = tn('tablas.celda.varias', n, { n: FMT_N.format(n) });
      td.appendChild(cuenta);
    }
    // A button whose action is hidden (acciones_ocultas: no permission) isn't
    // painted; the server ignores it all the same.
    var oc = OCULTAS[st.root.id];
    if (bo && cfg.botones[bo] && !st.bloq[i] && !(oc && oc.indexOf(bo) >= 0)) {
      var b = nodoIcono('button', 'hdt-celda-btn', cfg.botones[bo].icono);
      b.type = 'button';
      b.dataset.accion = bo;
      b.title = cfg.botones[bo].titulo;
      b.setAttribute('aria-label', b.title);
      td.appendChild(b);
    }
    if (cfg.clic && cel.cid[i] && !st.bloq[i] && !(oc && oc.indexOf(cfg.clic) >= 0)) td.classList.add('hdt-celda-clic');
    // Changed by hand (Pasivos: an amount or a date overridden): a dot in its corner.
    if (cel.mano && cel.mano[i]) { td.classList.add('hdt-celda-mano'); td.title = cfg.mano || ''; }
  }
  function enviarCelda(st, i, j, accion) {
    var cid = st.celdas[j].cid[i];
    if (!cid || st.bloq[i]) return;
    enviarAccion(st, accion, [st.ids[i]], null, 'celda', { celda: cid, columna: st.cols[j].campo });
  }

  // ── Filter, sort, paint ──────────────────────────────────────────────────
  // `arriba`: scroll position to land on (new data keeps where you were);
  // omitted, the current one.
  function aplicar(st, desdeDatos, arriba) {
    if (desdeDatos && st.pendiente) avisarCambio(st);   // T191: before it's gone
    cerrarConfirmacion(st);   // the rows it was about may no longer be the ones shown
    // Month (pinned rows pass whatever their date), search, then filters
    // (base: what the chips count), then the chip.
    var mes = st.meses ? st.mes : null;
    var activos = filtrosActivos(st), trasBusq = [], base = [], vis = [];
    // filas_resumen: summary rows wait apart, by their first section's value;
    // armarLista() puts them at the end of that section (never searched,
    // filtered, counted, selected or summed).
    st.resPor = st.res ? {} : null;
    for (var i = 0; i < st.n; i++) {
      if (st.res && st.res[i]) {
        var sv = st.secciones ? String(st.secciones[0].valores[i]) : '';
        (st.resPor[sv] = st.resPor[sv] || []).push(i);
        continue;
      }
      if (mes && !st.fijar[i] && st.meses[i] !== mes) continue;
      if (st.q && st.busq[i].indexOf(st.q) < 0) continue;
      trasBusq.push(i);
      if (pasaFiltros(st, activos, i, null)) base.push(i);
    }
    st.trasBusq = trasBusq;
    pintarFichas(st, base);
    var fv = st.fichas && st.ficha != null ? st.fichas.valores : null;
    vis = fv ? base.filter(function (k) { return fv[k] === st.ficha; }) : base;
    if (st.orden.col >= 0) ordenarVis(st, vis);
    // Pinned rows (.fijar) go on top as one block, in the active order.
    if (st.hayFijas) {
      vis = vis.filter(function (k) { return st.fijar[k]; })
               .concat(vis.filter(function (k) { return !st.fijar[k]; }));
    }
    // Sections: below the pinned block, rows go by section, keeping the
    // active order inside each one.
    if (st.secciones) vis = porSecciones(st, vis);
    st.vis = vis;
    armarLista(st);
    pintarFiltros(st, activos);
    var filtrada = !!st.q || !!fv || activos.length > 0;
    if (st.textos.visibles) enviarVis(st, filtrada);

    // Without sel_persistente, rows the search, a chip, a filter or the
    // month hides drop out of the selection.
    if (!desdeDatos && !st.p.sel_persistente && (filtrada || mes)) {
      var visibles = new Set(vis.map(function (k) { return st.ids[k]; }));
      var cambio = false;
      st.sel.forEach(function (id) { if (!visibles.has(id)) { st.sel.delete(id); cambio = true; } });
      if (cambio) enviarSel(st);
    }

    pintarFilas(st, arriba == null ? st.scroll.scrollTop : arriba);

    st.vacio.hidden = vis.length > 0;
    if (!vis.length) {
      // The table's own message (`vacio`) only when it has no rows at all.
      var propio = !st.n && st.textos.vacio;
      st.vacio.className = 'hdt-vacio' + (propio && st.textos.vacio_tono ? ' hdt-vacio-' + st.textos.vacio_tono : '');
      st.vacio.textContent = propio ? st.textos.vacio
        : !st.n ? t('tablas.vacio')
        : filtrada ? t('tablas.vacio_filtro')
        : mes ? t('tablas.periodo.vacio', { periodo: textoMes(mes) })
        : t('tablas.vacio');
    }
    pintarSel(st);
    pintarCasCab(st);
    flechas(st);
    if (st.contador) {
      var clave = st.textos.contador || 'tablas.contador.registros', extra = {};
      // Class E: "200 filas × 8 columnas", each number with its own plural.
      if (clave === 'tablas.contador.tamano')
        extra.columnas = tn('tablas.contador.columnas', st.ver.length, { n: FMT_N.format(st.ver.length) });
      var cuenta = st.textos.sin_bloqueadas ? vis.filter(function (i) { return !st.bloq[i]; }).length : vis.length;
      extra.n = FMT_N.format(cuenta);
      st.contador.textContent = tn(clave, cuenta, extra);
    }
    programarAlto(st, desdeDatos);
    if (st.secciones) requestAnimationFrame(function () { pegarBandas(st); });
    if (st.nFijas) requestAnimationFrame(function () { pegarFijas(st); });
  }

  // ── Sections and the pinned block's line ─────────────────────────────────
  // The rows arrive already in the active order: one pass drops each into
  // its section's bucket (keeping that order), and the buckets go out in
  // section order -- no second sort of every row.
  function porSecciones(st, vis) {
    var niv = st.secciones, fijas = [], cubetas = {}, claves = [];
    for (var k = 0; k < vis.length; k++) {
      var i = vis[k];
      if (st.hayFijas && st.fijar[i]) { fijas.push(i); continue; }
      var c = '';
      for (var l = 0; l < niv.length; l++) c += niv[l].rango[i] + '.';
      if (!cubetas[c]) { cubetas[c] = []; claves.push({ c: c, i: i }); }
      cubetas[c].push(i);
    }
    claves.sort(function (a, b) {
      for (var l = 0; l < niv.length; l++) {
        var d = niv[l].rango[a.i] - niv[l].rango[b.i];
        if (d) return d;
      }
      return 0;
    });
    var out = fijas;
    claves.forEach(function (x) { out = out.concat(cubetas[x.c]); });
    return out;
  }

  // What the table paints, in order: rows (their index) and, as objects,
  // the line under the pinned block, a band where each section starts and
  // a header row per group (its rows follow only while it's open).
  // st.cab[p]: positions of the bands that govern item p, so window mode can
  // keep the current ones painted (and stuck) when they scroll out of it.
  // st.vis ends up in the same order, with the rows of closed groups too.
  function armarLista(st) {
    var lista = [], filas = [], vis = st.vis, niv = st.secciones, k = 0;
    var cab = niv ? [] : null, activas = [], l;
    st.miembro = st.grupoClave ? new Uint8Array(st.n) : null;
    st.grupos = [];
    function poner(it) { lista.push(it); if (cab) cab.push(activas.slice()); }
    if (st.hayFijas) {
      while (k < vis.length && st.fijar[vis[k]]) { filas.push(vis[k]); poner(vis[k++]); }
      if (k > 0) poner({ sep: true, n: k });
    }
    // Blocks of consecutive rows in the same section; `desde`: the first
    // level whose band starts there.
    var bloques = [], previa = null;
    vis.slice(k).forEach(function (i) {
      var desde = previa == null ? 0 : -1;
      if (niv && desde < 0) {
        for (l = 0; l < niv.length; l++) if (niv[l].valores[i] !== niv[l].valores[previa]) { desde = l; break; }
      }
      if (desde >= 0) bloques.push({ desde: desde, filas: [] });
      bloques[bloques.length - 1].filas.push(i);
      previa = i;
    });
    var bandas = [];
    // filas_resumen: a section's summary rows after its last block (only a
    // section that shows), in the data's order.
    function resumenDe(v) { (st.resPor && st.resPor[v] || []).forEach(function (i) { poner(i); }); }
    bloques.forEach(function (bl, nb) {
      if (st.resPor && niv && nb > 0 && bl.desde === 0) resumenDe(String(niv[0].valores[bloques[nb - 1].filas[0]]));
      if (niv) {
        for (l = bl.desde; l < niv.length; l++) {
          var v = niv[l].valores[bl.filas[0]];
          bandas[l] = { banda: l, valor: v, texto: niv[l].textos[v] == null ? v : niv[l].textos[v], filas: [] };
          activas.length = l;
          activas[l] = lista.length;
          poner(bandas[l]);
        }
        bl.filas.forEach(function (i) { for (l = 0; l < niv.length; l++) bandas[l].filas.push(i); });
      }
      agrupar(st, bl.filas).forEach(function (u) {
        if (typeof u === 'number') { filas.push(u); poner(u); return; }
        st.grupos.push(u);
        poner(u);
        u.filas.forEach(function (i) {
          filas.push(i);
          st.miembro[i] = 1;
          if (u.abierto) poner(i);
        });
      });
    });
    if (st.resPor && bloques.length)
      resumenDe(niv ? String(niv[0].valores[bloques[bloques.length - 1].filas[0]]) : '');
    st.vis = filas;
    st.lista = lista;
    st.cab = cab;
    // Rows already built follow their (new) group membership.
    if (st.miembro) {
      for (var i = 0; i < st.n; i++) if (st.trs[i]) st.trs[i].classList.toggle('hdt-miembro', !!st.miembro[i]);
    }
    if (st.btnGrupos) {
      var todos = st.grupos.length > 0 && st.grupos.every(function (u) { return u.abierto; });
      st.btnGrupos.textContent = todos ? '▼▼' : '\u25b6\ufe0e\u25b6\ufe0e';
      st.btnGrupos.setAttribute('aria-pressed', todos ? 'true' : 'false');
      st.btnGrupos.disabled = !st.grupos.length;
    }
  }

  // ── Groups (expandir, sel_grupo) ─────────────────────────────────────────
  // Rows with the same group key (grupo = c("Empresa", "Fecha", "Parte"))
  // make one unit; a key shared by a single row, or an empty one, is a plain
  // row. Units keep the order of their first row, except when sorting by
  // the summed amount, where a group goes by its total (as in Vencidos).
  function agrupar(st, filas) {
    if (!st.grupoClave) return filas;
    var porClave = {}, unidades = [];
    filas.forEach(function (i, pos) {
      var c = st.grupoClave[i];
      if (!c) { unidades.push({ fila: i, pos: pos }); return; }
      var u = porClave[c];
      if (!u) { u = porClave[c] = { grupo: true, clave: c, filas: [], pos: pos }; unidades.push(u); }
      u.filas.push(i);
    });
    unidades = unidades.map(function (u) {
      // A group of one is a plain row -- except with sumas_columnas, where
      // the group's row is the subtotal (the Flujo's Pagos with a single
      // counterparty still says "Pagos" and adds up).
      if (u.grupo && u.filas.length === 1 && !st.sumas) return { fila: u.filas[0], pos: u.pos };
      if (u.grupo) u.abierto = !!st.gTodos !== !!st.gExcepto[u.clave];
      return u;
    });
    if (st.orden.col >= 0 && st.orden.col === st.suma) {
      var o = st.celdas[st.suma].orden;
      unidades.forEach(function (u) {
        u.valor = u.fila != null ? Number(o[u.fila]) || 0
          : u.filas.reduce(function (s, i) { return s + (st.bloq[i] ? 0 : Number(o[i]) || 0); }, 0);
      });
      unidades.sort(function (a, b) { return (a.valor - b.valor) * st.orden.dir || a.pos - b.pos; });
    }
    return unidades.map(function (u) { return u.fila != null ? u.fila : u; });
  }

  // A group's header row: ▶/▼, how many rows (without locked ones) and the
  // name in the group's column; the total in the summed column; and any
  // other column whose value all its rows share.
  function trGrupo(st, u) {
    var tr = nodo('tr', 'hdt-grupo' + (u.abierto ? ' hdt-abierto' : ''));
    tr._g = u;
    tr.dataset.primera = st.ids[u.filas[0]];   // which group it is (tests, diagnostics)
    var libres = u.filas.filter(function (i) { return !st.bloq[i]; }), i0 = u.filas[0];
    var fuerte = st.p.etiquetas ? etiquetaFuerte(st, u.filas) : null;   // its tag and background
    if (st.p.casillas) {
      var td0 = nodo('td', 'hdt-cb' + (st.nFijas ? ' hdt-fija-cb' : '')), cb = nodo('input', 'hdt-cbx hdt-cbx-grupo');
      cb.type = 'checkbox';
      cb.disabled = !libres.length;
      td0.appendChild(cb);
      tr.appendChild(td0);
    }
    st.ver.forEach(function (j) {
      var td = celdaVacia(st, j), m = st.celdas[j].mostrar;
      // casillas_columna (T68): one box per column for the group's rows.
      if (st.p.casillas_columna && st.cols[j].tipo === 'casilla' && j !== st.grupoColVis) {
        var gb = nodo('input', 'hdt-cas-grupo');
        gb.type = 'checkbox';
        gb.dataset.col = j;
        gb.setAttribute('aria-label', t('tablas.casillas.grupo', { columna: st.cols[j].titulo }));
        estadoCas(gb, st, j, libres);
        td.classList.add('hdt-cas-celda');
        td.appendChild(gb);
        tr.appendChild(td);
        return;
      }
      var comun = u.filas.every(function (i) { return m[i] === m[i0]; });
      if (j === st.grupoColVis) {
        // Without the checkbox column, the group's own box marks it (bug of
        // 2026-12-21: a click on the name marked the whole group unseen);
        // the rest of the row only opens and closes it.
        if (st.p.sel_grupo && !st.p.casillas) {
          var cg = nodo('input', 'hdt-cbx hdt-cbx-grupo');
          cg.type = 'checkbox';
          cg.disabled = !libres.length;
          cg.title = t('tablas.grupos.marcar');
          cg.setAttribute('aria-label', cg.title);
          td.appendChild(cg);
        }
        var b = nodo('button', 'hdt-grupo-abrir', u.abierto ? '▼' : '\u25b6\ufe0e');
        b.type = 'button';
        b.title = t('tablas.grupos.abrir');
        b.setAttribute('aria-label', b.title);
        b.setAttribute('aria-expanded', u.abierto ? 'true' : 'false');
        td.appendChild(b);
        td.appendChild(nodo('span', 'hdt-grupo-n', FMT_N.format(libres.length)));
        // How many of its rows are marked, seen with the group closed too.
        var nm = nodo('span', 'hdt-grupo-marcadas');
        nm.hidden = true;
        td.appendChild(nm);
        if (st.grupoTit) { td.appendChild(nodo('span', 'hdt-grupo-titulo', st.grupoTit[i0] || '')); td._gc = j; td._gi = i0; td._gt = st.grupoTit[i0] || ''; }
        else if (comun) { pintarCelda(st, td, j, i0); td._gc = j; td._gi = i0; }
      } else if (st.sumas && st.sumas.indexOf(j) >= 0) {
        td.textContent = sumaColumna(st, j, libres);
      } else if (j === st.suma) {
        var s = {};
        libres.forEach(function (i) { var mo = st.moneda[i] || ''; s[mo] = (s[mo] || 0) + montoFila(st, i); });
        var mons = Object.keys(s).sort(), codG = celdaLlevaCodigo(st);
        td.textContent = mons.length ? mons.map(function (mo) {
          return dinero(s[mo], mo, !codG);   // a group's sum: the cell's rule (T55)
        }).join(' · ') : dinero(0);
        marcarAprox(st, td, libres);   // a group total with an approximate amount (Día Resumen)
      } else if (j === st.colEt && st.p.etiquetas) {
        if (fuerte != null) pintarCelda(st, td, j, fuerte);
      } else if (comun) { pintarCelda(st, td, j, i0); td._gc = j; td._gi = i0; }
      tr.appendChild(td);
    });
    var tonoG = tonoEtiqueta(st, fuerte);
    if (tonoG) tr.classList.add('hdt-et-' + tonoG);
    if (st.accFila.length) tr.appendChild(botonesGrupo(st, u));
    pintarSelGrupo(st, u, tr);
    return tr;
  }

  // sumas_columnas (T17c): what rows `filas` add up in column j, per currency,
  // in the column's own format (compact, empty at 0, when it asks so). An
  // amount typed in the editable column counts if valid, like the footer.
  function sumaColumna(st, j, filas) {
    var c = st.cols[j], o = st.celdas[j].orden, s = {};
    filas.forEach(function (i) {
      var e = j === st.colEd ? st.ed[st.ids[i]] : null;
      var v = e ? (e.valido ? e.valor : 0) : Number(o[i]) || 0;
      var mo = st.moneda[i] || '';
      s[mo] = (s[mo] || 0) + v;
    });
    var mons = Object.keys(s).sort();
    if (!mons.length) mons = [''], s[''] = 0;
    var fmt = function (v, mo) {
      if (c.cero === 'vacio' && Math.abs(v) < 0.005) return '';
      return c.formato === 'compacto' ? compacto(v, cod ? mo : '') : c.formato === 'entero' ? entero(v, cod ? mo : '') : dinero(v, mo, !cod);
    };
    // A group's sums sit in the column, under its cells: the cell's rule, the
    // code only when no band and no column says the currency (Coordinador,
    // T55). The band, the footer and the fichas always carry it.
    var cod = celdaLlevaCodigo(st);
    return mons.map(function (mo) { return fmt(s[mo], mo); })
               .filter(function (x) { return x; }).join(' · ');
  }
  // "4.5M" / "802K" / "950": R's .hd_dinero_compacto(), the same rule --
  // redondear() (T134), the unit by what the amount rounds to (under 1,000
  // units, under 1,000 K, else M), units from the dictionary.
  // "5,000,121" (formato entero): R's .hd_dinero_entero(), redondear(v, 0).
  // No "$", the true minus sign (never on what rounds to 0), and the code
  // after when `m` is given (T55).
  function entero(v, m) {
    var e = Math.abs(redondear(v, 0));
    return conCodigo((v < 0 && e > 0 ? MENOS : '') + FMT_N.format(e), m);
  }
  function compacto(v, m) {
    var ax = Math.abs(v), ru = redondear(ax, 0), rk = redondear(ax / 1e3, 0), r, txt;
    if (ru < 1000) { r = ru; txt = FMT_N.format(ru); }
    else if (rk < 1000) { r = rk; txt = t('tablas.dinero.miles', { n: String(rk) }); }
    else { r = redondear(ax / 1e6, 1); txt = t('tablas.dinero.millones', { n: r.toFixed(1) }); }
    return conCodigo((v < 0 && r > 0 ? MENOS : '') + txt, m);
  }

  // A group's row buttons: only the row actions with grupo = TRUE (＋),
  // acting on the group's rows; the others leave their gap, so the ＋ stays
  // in the rows' column. ＋ sends the rows not in the Agenda yet; when all
  // of them are, ✓ takes them all out -- like a row's ＋/✓.
  function filasAccionGrupo(st, u, accion) {
    var permitidas = st.permitidas;
    var libres = u.filas.filter(function (i) { return !st.bloq[i] && (!permitidas || permitidas[i][accion]); });
    if (accion !== 'agregar' || !st.p.agregado) return { accion: accion, filas: libres };
    var fuera = libres.filter(function (i) { return !st.agr[i]; });
    return fuera.length || !libres.length ? { accion: 'agregar', filas: fuera } : { accion: 'quitar_agenda', filas: libres };
  }
  function botonesGrupo(st, u) {
    var td = nodo('td', 'hdt-acc');
    st.accFila.forEach(function (a) {
      var texto = a.estilo === 'texto';
      var g = a.grupo ? filasAccionGrupo(st, u, a.accion) : null;
      if (!g || !g.filas.length) {
        var hueco = nodoIcono('span', 'hdt-accion hdt-accion-hueco' + (texto ? ' hdt-accion-texto' : ''), texto ? a.titulo : a.icono);
        hueco.setAttribute('aria-hidden', 'true');
        td.appendChild(hueco);
        return;
      }
      var quitar = g.accion === 'quitar_agenda';
      var b = nodoIcono('button', 'hdt-accion' + (quitar ? ' hdt-quitar-agenda' : ''), quitar ? '\u2713' : a.icono);
      b.type = 'button';
      b.dataset.accion = a.accion;
      b.title = quitar ? t('tablas.accion.quitar_agenda') : a.titulo;
      b.setAttribute('aria-label', b.title);
      td.appendChild(b);
    });
    return td;
  }
  function accionGrupo(st, u, accion) {
    var a = st.accFila.filter(function (x) { return x.accion === accion; })[0];
    if (!a || !a.grupo) return;
    var g = filasAccionGrupo(st, u, accion), ids = g.filas.map(function (i) { return st.ids[i]; });
    if (!ids.length) return;
    if (a.confirmar && g.accion === accion) pedirConfirmacion(st, accion, a.titulo, ids, a.peligro);
    else enviarAccion(st, g.accion, ids, null, 'grupo');
  }

  // The group's checkbox (sel_grupo) marks or unmarks every free row of the
  // group; the rest of the row, ▶/▼ included, only opens or closes it
  // (2026-12-21: a click on the name used to mark the group unseen).
  function clicGrupo(st, u, e) {
    var marca = st.p.sel_grupo && !!e.target.closest('input.hdt-cbx-grupo');
    if (!marca) {
      st.gExcepto[u.clave] = !st.gExcepto[u.clave];
      aplicar(st);
      return;
    }
    if (!(e.shiftKey && rango(st, { grupo: u }))) {
      var libres = u.filas.filter(function (i) { return !st.bloq[i]; });
      var todas = libres.length > 0 && libres.every(function (i) { return st.sel.has(st.ids[i]); });
      libres.forEach(function (i) { if (todas) st.sel.delete(st.ids[i]); else st.sel.add(st.ids[i]); });
      st.ancla = null;
      st.anclaGrupo = u.clave;
    }
    pintarSel(st);
    enviarSel(st);
  }

  function todosLosGrupos(st) {
    var abiertos = st.grupos.length > 0 && st.grupos.every(function (u) { return u.abierto; });
    st.gTodos = !abiertos;
    st.gExcepto = {};
    aplicar(st);
  }

  function nColumnas(st) {
    return st.ver.length + (st.p.casillas ? 1 : 0) + (st.accFila.length ? 1 : 0);
  }

  function trItem(st, it) {
    if (typeof it === 'number') return trDe(st, it);
    return it.tr || (it.tr = it.sep ? trSeparador(st, it) : it.grupo ? trGrupo(st, it) : trBanda(st, it));
  }

  // A total over rows `filas` that include an approximate amount (an
  // amount converted with today's FIX, fix-aprox-pantallas): "≈" before it,
  // the column's help for totals on hover, as text.
  function marcarAprox(st, el, filas) {
    var c = st.suma >= 0 ? st.celdas[st.suma] : null;
    if (!c || !c.aprox || !filas.some(function (i) { return !!c.aprox[i]; })) return;
    el.insertBefore(document.createTextNode('≈ '), el.firstChild);
    el.classList.add('hdt-total-aprox');
    el.title = c.aproxTotal || '';
  }

  // A section's band: its label and, with `subtotales`, how many rows it
  // has and what they add up to per currency (locked rows don't count).
  function trBanda(st, b) {
    var tr = nodo('tr', 'hdt-banda hdt-banda-' + (b.banda + 1)), td = nodo('td');
    if (st.secciones[b.banda].campo === '.tipo' && b.valor) tr.classList.add('hdt-' + b.valor);
    td.colSpan = nColumnas(st);
    var caja = nodo('div', 'hdt-banda-caja');
    caja.appendChild(nodo('span', 'hdt-banda-titulo', b.texto));
    if (st.p.subtotales) {
      var filas = b.filas.filter(function (i) { return !st.bloq[i]; });
      caja.appendChild(nodo('span', 'hdt-banda-n',
        tn(st.textos.banda || st.textos.contador || 'tablas.contador.registros', filas.length, { n: FMT_N.format(filas.length) })));
      if (st.suma >= 0) {
        var s = {};
        filas.forEach(function (i) { var m = st.moneda[i] || ''; s[m] = (s[m] || 0) + montoFila(st, i); });
        var mons = Object.keys(s).sort();
        var bs = nodo('span', 'hdt-banda-suma', mons.length
          ? mons.map(function (m) { return dinero(s[m], m); }).join(' · ') : dinero(0));   // the code after (T55)
        marcarAprox(st, bs, filas);
        caja.appendChild(bs);
      }
    }
    td.appendChild(caja);
    tr.appendChild(td);
    return tr;
  }

  // The line under the pinned block, with the caller's label if it sent one
  // (periodo$fijar_titulo; {n} = pinned rows shown).
  function trSeparador(st, s) {
    var tr = nodo('tr', 'hdt-sep-fijas' + (st.fijarTitulo ? ' hdt-con-titulo' : '')), td = nodo('td');
    td.colSpan = nColumnas(st);
    if (st.fijarTitulo) {
      var v = { n: FMT_N.format(s.n) }, dic = window.HD_I18N || {};
      td.appendChild(nodo('span', 'hdt-sep-titulo', dic[st.fijarTitulo + '.uno'] != null
        ? tn(st.fijarTitulo, s.n, v) : String(st.fijarTitulo).split('{n}').join(v.n)));
    }
    tr.appendChild(td);
    return tr;
  }

  // Bands stick under the header (and the second level under the first):
  // their offsets come from the real heights, measured after the paint.
  function pegarBandas(st) {
    if (!st.p.encabezado_fijo) return;
    // Exact (fractional) heights: offsetHeight rounds, and the bands would
    // overlap the header or leave a gap by a fraction of a pixel.
    st.root.style.setProperty('--hdt-cab', st.thead.getBoundingClientRect().height + 'px');
    var b1 = st.tbody.querySelector('tr.hdt-banda-1');
    if (b1) st.root.style.setProperty('--hdt-banda1', b1.getBoundingClientRect().height + 'px');
  }

  // The mode is decided on every paint from the visible count; selection,
  // sort, search and totals never know which one is on.
  // TODO(T03): a table with `multilinea` never enters window mode (its rows
  // don't have one fixed height).
  function pintarFilas(st, arriba) {
    var ventana = st.lista.length > HDT_UMBRAL_VENTANA && !st.p.multilinea;
    if (ventana) {
      if (st.modo !== 'ventana') entrarVentana(st);
      st.modo = 'ventana';
      pintarVentana(st, true, arriba);
      st.scroll.scrollTop = arriba;
      // The first paint at this density measures the real row height; if
      // it differs from the estimate, repaint once with the right spacers.
      if (medirFila(st)) { pintarVentana(st, true, arriba); st.scroll.scrollTop = arriba; }
      return;
    }
    if (st.modo === 'ventana') salirVentana(st);
    st.modo = 'completo';
    var frag = document.createDocumentFragment();
    for (var k = 0; k < st.lista.length; k++) frag.appendChild(trItem(st, st.lista[k]));
    st.tbody.textContent = '';
    st.tbody.appendChild(frag);
    // No scrollTop assignment here: the browser keeps the position when the
    // rows are replaced (clamped if the table got shorter), and assigning it
    // would force a synchronous layout of every painted row.
  }

  // Column widths are measured once, on a sample of rows painted with the
  // natural layout, and then frozen so they don't jump while scrolling.
  function entrarVentana(st) {
    if (!st.anchos) {
      var paso = Math.max(1, Math.floor(st.vis.length / 150)), frag = document.createDocumentFragment();
      for (var k = 0; k < st.vis.length; k += paso) frag.appendChild(trDe(st, st.vis[k]).cloneNode(true));
      st.tbody.textContent = '';
      st.tbody.appendChild(frag);
      st.anchos = Array.prototype.map.call(st.thead.querySelectorAll('th'),
                                           function (th) { return th.getBoundingClientRect().width; });
    }
    if (!st.colgroup) { st.colgroup = nodo('colgroup'); st.tabla_el.insertBefore(st.colgroup, st.thead); }
    st.colgroup.textContent = '';
    st.anchos.forEach(function (w) { var c = nodo('col'); c.style.width = w + 'px'; st.colgroup.appendChild(c); });
    st.tabla_el.classList.add('hdt-fijas');
    st.root.classList.add('hdt-ventana');
  }

  function salirVentana(st) {
    st.espArriba = st.espAbajo = null;
    if (st.colgroup) st.colgroup.textContent = '';
    st.tabla_el.classList.remove('hdt-fijas');
    st.root.classList.remove('hdt-ventana');
    st.vIni = st.vFin = null;
  }

  function espaciador(st, alto) {
    var tr = nodo('tr', 'hdt-esp'), td = nodo('td');
    td.colSpan = nColumnas(st);
    td.style.height = alto + 'px';
    tr.appendChild(td);
    return tr;
  }

  // Paints only the rows around `arriba` (or the current scroll position).
  // Bands and the pinned block's line count as rows of the same height.
  function pintarVentana(st, forzar, arriba) {
    var h = st.altoFila || 23, L = st.lista, n = L.length;
    var top = arriba == null ? st.scroll.scrollTop : arriba;
    // In auto height the view is the height being set, not what the
    // spacers would stretch the area to before the first measurement.
    var vista = st.root.classList.contains('hdt-auto')
      ? (st.altoActual || window.innerHeight * HDT_ALTO_VENTANA)
      : (st.scroll.clientHeight || 420);
    var ini = Math.max(0, Math.floor(top / h) - HDT_COLCHON);
    var fin = Math.min(n, Math.ceil((top + vista) / h) + HDT_COLCHON);
    // The bands of the section at the top of the window, if they are above
    // it, are painted right before it (taking their height from the top
    // spacer) so they stay stuck under the header.
    var jalar = st.cab && ini < n ? st.cab[ini].filter(function (p) { return p < ini; }) : [];
    var claveJalar = jalar.join(',');
    if (claveJalar !== st.vJalar) forzar = true;
    if (!forzar && ini === st.vIni && fin === st.vFin) return;
    var vIni = st.vIni, vFin = st.vFin;
    st.vIni = ini; st.vFin = fin; st.vJalar = claveJalar;
    // Scrolling: only the rows leaving the window go out and only the ones
    // entering come in. Rows that stay are never detached, so a click that
    // lands while the window moves (mousedown and mouseup on the same row)
    // is never lost.
    if (!forzar && st.espArriba && vIni != null && ini < vFin && fin > vIni) {
      var k, primera = trItem(st, L[Math.max(ini, vIni)]);   // first row that stays
      for (k = vIni; k < Math.min(ini, vFin); k++) st.tbody.removeChild(trItem(st, L[k]));
      for (k = Math.max(fin, vIni); k < vFin; k++) st.tbody.removeChild(trItem(st, L[k]));
      var antes = document.createDocumentFragment();
      for (k = ini; k < Math.min(vIni, fin); k++) antes.appendChild(trItem(st, L[k]));
      st.tbody.insertBefore(antes, primera);
      var despues = document.createDocumentFragment();
      for (k = Math.max(vFin, ini); k < fin; k++) despues.appendChild(trItem(st, L[k]));
      st.tbody.insertBefore(despues, st.espAbajo);
      st.espArriba.firstChild.style.height = ((ini - jalar.length) * h) + 'px';
      st.espAbajo.firstChild.style.height = ((n - fin) * h) + 'px';
      return;
    }
    var frag = document.createDocumentFragment();
    st.espArriba = espaciador(st, (ini - jalar.length) * h);
    st.espAbajo = espaciador(st, (n - fin) * h);
    frag.appendChild(st.espArriba);
    jalar.forEach(function (p) { frag.appendChild(trItem(st, L[p])); });
    for (var j = ini; j < fin; j++) frag.appendChild(trItem(st, L[j]));
    frag.appendChild(st.espAbajo);
    st.tbody.textContent = '';
    st.tbody.appendChild(frag);
  }

  // Returns true when the measured row height changed the one in use.
  function medirFila(st) {
    if (st.altoMedido) return false;
    var filas = st.tbody.querySelectorAll('tr:not(.hdt-esp)');
    if (filas.length < 2) return false;
    var a = filas[0].getBoundingClientRect(), z = filas[filas.length - 1].getBoundingClientRect();
    var h = (z.bottom - a.top) / filas.length;
    // Not laid out yet (just inserted, or inside something hidden): keep the
    // estimate and try again on the next paint.
    if (!(h >= 8 && h <= 200)) return false;
    st.altoMedido = true;
    if (Math.abs(h - (st.altoFila || 23)) < 0.01) return false;
    st.altoFila = h;
    return true;
  }

  function ordenarVis(st, vis) {
    var o = st.celdas[st.orden.col].orden, dir = st.orden.dir;
    // casillas_columna (T68): by what the boxes show now, not the data's value.
    if (st.p.casillas_columna && st.cols[st.orden.col].tipo === 'casilla') {
      var jo = st.orden.col;
      o = [];
      vis.forEach(function (i) { o[i] = casillaDe(st, jo, i) ? 1 : 0; });
    }
    vis.sort(function (a, b) {
      var x = o[a], y = o[b];
      var xn = x == null || x === '', yn = y == null || y === '';
      if (xn || yn) return xn && yn ? a - b : (xn ? 1 : -1);   // empty last, both directions
      if (x < y) return -dir;
      if (x > y) return dir;
      return a - b;                                             // stable
    });
  }

  function flechas(st) {
    if (!st.p.ordenar || !st.ths) return;
    st.ths.forEach(function (th) {
      var f = th.querySelector('.hdt-flecha');
      if (f) f.textContent = Number(th.dataset.col) === st.orden.col ? (st.orden.dir > 0 ? '▲' : '▼') : '';
    });
  }

  // ── Selection ────────────────────────────────────────────────────────────
  function seleccionables(st) {
    return st.vis.filter(function (i) { return !st.bloq[i]; });
  }

  // A group's row: all its free rows marked, or only some (half), and how
  // many, also on a row born later (trGrupo) or with the group closed.
  function pintarSelGrupo(st, u, tr) {
    var libres = u.filas.filter(function (i) { return !st.bloq[i]; });
    var n = libres.filter(function (i) { return st.sel.has(st.ids[i]); }).length;
    var todas = n > 0 && n === libres.length;
    tr.classList.toggle('hdt-sel', todas);
    tr.classList.toggle('hdt-sel-parcial', n > 0 && !todas);
    var cb = tr.querySelector('input.hdt-cbx-grupo');
    if (cb) { cb.checked = todas; cb.indeterminate = n > 0 && !todas; }
    var nm = tr.querySelector('.hdt-grupo-marcadas');
    if (nm) {
      nm.hidden = n === 0;
      nm.textContent = n ? '\u2713 ' + FMT_N.format(n) : '';
      nm.title = n ? tn('tablas.grupos.marcadas', n, { n: FMT_N.format(n) }) : '';
    }
  }

  function pintarSel(st) {
    // Only rows already built; the rest are born with their state (fila()).
    for (var k = 0; k < st.vis.length; k++) {
      var i = st.vis[k], tr = st.trs[i];
      if (!tr) continue;
      var on = st.sel.has(st.ids[i]);
      tr.classList.toggle('hdt-sel', on);
      if (st.p.casillas) tr.firstChild.firstChild.checked = on;
    }
    // Groups: all their free rows marked, or only some (half).
    st.grupos.forEach(function (u) { if (u.tr) pintarSelGrupo(st, u, u.tr); });
    var sel = seleccionables(st), todos = sel.length > 0 && sel.every(function (i) { return st.sel.has(st.ids[i]); });
    if (st.btnTodos) {
      st.btnTodos.textContent = t(todos ? 'tablas.deseleccionar' : 'tablas.seleccionar_todos');
      st.btnTodos.disabled = !sel.length;
    }
    if (st.cbTodos) {
      st.cbTodos.checked = todos;
      st.cbTodos.indeterminate = !todos && sel.some(function (i) { return st.sel.has(st.ids[i]); });
    }
    sumador(st);
    pintarBarraAcc(st);
  }

  // Ids in the order they're shown; selected rows hidden by the search last.
  function idsSel(st) {
    var out = [], vistos = new Set();
    st.vis.forEach(function (i) { if (st.sel.has(st.ids[i])) { out.push(st.ids[i]); vistos.add(st.ids[i]); } });
    st.ids.forEach(function (id) { if (st.sel.has(id) && !vistos.has(id)) out.push(id); });
    return out;
  }

  // visibles = TRUE: what a search, a filter or a chip leaves showing, so
  // the server can act on it when nothing is marked (the Agenda's Confirmar).
  // Sent only when it changes; without anything narrowing, no ids at all.
  function enviarVis(st, filtrada) {
    var ids = filtrada ? st.vis.map(function (k) { return st.ids[k]; }) : null;
    var firma = filtrada ? JSON.stringify(ids) : '';
    if (st.firmaVis === firma && st.visFiltrada === filtrada) return;
    st.firmaVis = firma; st.visFiltrada = filtrada;
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(st.ns + 'vis', { filtrada: filtrada, ids: ids || [] }, { priority: 'event' });
  }

  function enviarSel(st) {
    cerrarConfirmacion(st);   // the selection changed: a pending confirmation no longer applies
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(st.ns + 'sel', idsSel(st), { priority: 'event' });
  }

  function alternar(st, i) {
    var id = st.ids[i];
    if (st.bloq[i]) return;
    if (st.sel.has(id)) st.sel.delete(id); else st.sel.add(id);
    st.ancla = id;
    st.anclaGrupo = null;
  }

  // Shift + click: from the last row or group touched to this one, in the
  // painted order (a closed group counts as all its rows). Everything in
  // between takes the opposite of the clicked one's state -- on a marked
  // row it unmarks the range, as Vencidos and the lupa always did -- and
  // locked rows are skipped. `destino`: a row index, or {grupo: unit}.
  function rango(st, destino) {
    if (!st.p.sel_rango) return false;
    var a = posicion(st, st.ancla, st.anclaGrupo);
    var b = destino.grupo ? posicion(st, null, destino.grupo.clave) : posicion(st, st.ids[destino], null);
    if (a < 0 || b < 0) return false;
    var filasDe = function (it) { return typeof it === 'number' ? [it] : it.grupo ? it.filas : []; };
    var libres = filasDe(st.lista[b]).filter(function (i) { return !st.bloq[i]; });
    var marcar = !(libres.length > 0 && libres.every(function (i) { return st.sel.has(st.ids[i]); }));
    for (var k = Math.min(a, b); k <= Math.max(a, b); k++) {
      filasDe(st.lista[k]).forEach(function (i) {
        if (st.bloq[i]) return;
        if (marcar) st.sel.add(st.ids[i]); else st.sel.delete(st.ids[i]);
      });
    }
    if (destino.grupo) { st.ancla = null; st.anclaGrupo = destino.grupo.clave; }
    else { st.ancla = st.ids[destino]; st.anclaGrupo = null; }
    var s = window.getSelection && window.getSelection();
    if (s) s.removeAllRanges();
    return true;
  }

  // Where a row (by id) or a group (by key) is painted; a row inside a
  // closed group is where its group is.
  function posicion(st, id, clave) {
    var k;
    if (clave != null) {
      for (k = 0; k < st.lista.length; k++) if (st.lista[k].grupo && st.lista[k].clave === clave) return k;
      return -1;
    }
    if (id == null || !(id in st.idx)) return -1;
    var i = st.idx[id], p = st.lista.indexOf(i);
    if (p >= 0) return p;
    for (k = 0; k < st.lista.length; k++) if (st.lista[k].grupo && st.lista[k].filas.indexOf(i) >= 0) return k;
    return -1;
  }

  function selTodos(st) {
    var sel = seleccionables(st);
    var todos = sel.length > 0 && sel.every(function (i) { return st.sel.has(st.ids[i]); });
    sel.forEach(function (i) { if (todos) st.sel.delete(st.ids[i]); else st.sel.add(st.ids[i]); });
    pintarSel(st);
    enviarSel(st);
  }

  function limpiarSel(st) {
    st.sel.clear();
    st.ancla = null;
    pintarSel(st);
    enviarSel(st);
  }

  // ── Totals footer ────────────────────────────────────────────────────────
  // With a selection: what's marked, per currency, split into Cobros / Pagos.
  // Without: what's visible (locked rows don't count).
  function sumador(st) {
    if (!st.pie) return;
    var conSel = st.p.sumador_sel && st.sel.size > 0;
    var conVis = !conSel && st.p.sumador_vis && st.vis.length > 0;
    if (st.suma < 0 || (!conSel && !conVis)) { st.pie.hidden = true; return; }
    var filas = conSel ? st.ids.filter(function (id) { return st.sel.has(id); }).map(function (id) { return st.idx[id]; })
                       : st.vis.filter(function (i) { return !st.bloq[i]; });
    var grupos = {}, orden = [], aprox = {}, cs = st.celdas[st.suma];
    filas.forEach(function (i) {
      var tipo = st.tipo[i] === 'cobro' || st.tipo[i] === 'pago' ? st.tipo[i] : '';
      var mon = st.moneda[i] || '';
      if (!grupos[tipo]) { grupos[tipo] = {}; orden.push(tipo); }
      grupos[tipo][mon] = (grupos[tipo][mon] || 0) + montoFila(st, i);
      // A total that includes an approximate amount says so (fix-aprox-pantallas).
      if (cs && cs.aprox && cs.aprox[i]) aprox[tipo + '|' + mon] = true;
    });
    orden.sort(function (a, b) { return ['cobro', 'pago', ''].indexOf(a) - ['cobro', 'pago', ''].indexOf(b); });

    st.pie.textContent = '';
    st.pie.appendChild(nodo('span', 'hdt-pie-titulo',
      conSel ? tn('tablas.sumador.seleccion', filas.length, { n: FMT_N.format(filas.length) })
             : t('tablas.sumador.visible')));
    orden.forEach(function (tipo) {
      var g = nodo('span', 'hdt-pie-grupo');
      if (tipo) g.appendChild(nodo('span', 'hdt-pie-tipo hdt-' + tipo, t(tipo === 'cobro' ? 'tablas.cobros' : 'tablas.pagos')));
      Object.keys(grupos[tipo]).sort().forEach(function (mon) {
        var pm = nodo('span', 'hdt-pie-monto', (aprox[tipo + '|' + mon] ? '≈ ' : '') + dinero(grupos[tipo][mon], mon));   // the code after (T55)
        if (aprox[tipo + '|' + mon]) { pm.classList.add('hdt-pie-aprox'); pm.title = cs.aproxTotal || ''; }
        g.appendChild(pm);
      });
      st.pie.appendChild(g);
    });
    if (conSel) {
      var b = nodo('button', 'hdt-btn hdt-deseleccionar', t('tablas.deseleccionar'));
      b.type = 'button';
      b.addEventListener('click', function () { limpiarSel(st); });
      st.pie.appendChild(b);
    }
    st.pie.hidden = false;
  }

  // ── Typing an amount in a cell (edicion_celda, T14) ──────────────────────
  // One editable column (col_dinero(editable = ...)), the one the table
  // sums. st.ed: id -> {valor, valido}, only what was typed; the server gets
  // all of it (ns + "ediciones") and checks it again. A click on the cell
  // types in it; Enter or Tab keep it and go to the next row's cell
  // (Shift: the previous one), Esc leaves it as it was, empty + Enter goes
  // back to the data's value. Typing marks the row (P1). Out of range: the
  // cell in the danger tone, the reason in the bubble, and it doesn't add
  // up in the footer or the subtotals.

  // What row i adds to the footer, subtotals and chips: the amount typed if
  // valid (0 if not), else the data's.
  function montoFila(st, i) {
    var e = st.suma === st.colEd ? st.ed[st.ids[i]] : null;
    if (e) return e.valido ? e.valor : 0;
    return Number(st.celdas[st.suma].orden[i]) || 0;
  }
  // What copying cell (j, i) gives: the amount typed, the option chosen, or
  // the data's value.
  function copiaCelda(st, j, i) {
    if (j === st.colOp) return textoOpcion(st, opcionDe(st, i));
    var e = j === st.colEd ? st.ed[st.ids[i]] : null;
    return e ? String(e.valor) : st.celdas[j].copiar[i];
  }
  function limitesFila(st, i) {
    var c = st.celdas[st.colEd];
    var mn = c.min ? c.min[i] : null, mx = c.max ? c.max[i] : null;
    return { min: mn == null || mn === '' ? null : Number(mn), max: mx == null || mx === '' ? null : Number(mx) };
  }
  // The same rule as hd_ediciones() in R: within the row's bounds, and
  // negative only with a min below 0.
  function edValido(st, i, v) {
    var l = limitesFila(st, i);
    return (l.min == null || v >= l.min - 1e-9) && (l.max == null || v <= l.max + 1e-9) &&
           (v >= 0 || (l.min != null && l.min < 0)) && !fueraDeOpcion(st, i);
  }
  // opcion_fila with al_escribir: on a row whose choice is another option,
  // what was typed doesn't count (greyed; hd_table_server says so too).
  function fueraDeOpcion(st, i) {
    var a = st.colOp >= 0 ? st.cols[st.colOp].al_escribir : null;
    return !!a && opcionDe(st, i) !== a;
  }
  function avisoRango(st, i, v) {
    var c = st.cols[st.colEd].editable || {}, l = limitesFila(st, i);
    var arriba = l.max != null && v > l.max;
    var texto = String((arriba ? c.mayor : c.menor) || '');
    var m = st.moneda[i] || '';   // a bound says its currency (T55)
    return texto.split('{max}').join(l.max == null ? '' : dinero(l.max, m))
                .split('{min}').join(dinero(l.min == null ? 0 : l.min, m));
  }
  function pintarEditable(st, td, i) {
    var e = st.ed[st.ids[i]];
    if (!st.bloq[i] && editableFila(st, i)) td.classList.add('hdt-editable');
    if (!e) { pintarCelda(st, td, st.colEd, i); return; }
    td.classList.add('hdt-editada');
    if (fueraDeOpcion(st, i)) td.classList.add('hdt-ed-fuera');
    else if (!e.valido) td.classList.add('hdt-ed-mal');
    td.appendChild(document.createTextNode(montoCelda(st, i, e.valor)));
  }
  // An amount typed in a cell, written as the cell's own (T55): its
  // currency's decimals, and its code when the table shows it nowhere else.
  function montoCelda(st, i, x) {
    return dinero(x, st.moneda[i] || '', !celdaLlevaCodigo(st));
  }

  // ── One choice per row (opcion_fila) ─────────────────────────────────────
  // A one-line segmented control: "[ Nuevo | Mantener | Otro ]", the chosen
  // one highlighted. The data's value is where a row starts; st.op holds the
  // person's choices by id. A click chooses (it never marks the row); ← / →
  // move the choice; typing in the editable column picks al_escribir.
  // ── Yes/no cells (casillas_columna, T68) ───────────────────────────────
  // st.cas[campo][id]: the person's tick where it differs from the data.
  function casillaDe(st, j, i) {
    var m = st.cas[st.cols[j].campo], id = st.ids[i];
    return m && Object.prototype.hasOwnProperty.call(m, id) ? m[id] : !!st.celdas[j].valor[i];
  }
  function pintarCasilla(st, td, j, i) {
    var cb = nodo('input', 'hdt-cas');
    cb.type = 'checkbox';
    cb.dataset.col = j;
    cb.checked = casillaDe(st, j, i);
    cb.disabled = !!st.bloq[i];
    // Whose box it is, for a screen reader: the column and the row's first text.
    var j0 = st.ver[0], fila0 = j0 != null && j0 !== j ? st.celdas[j0].mostrar[i] : '';
    cb.setAttribute('aria-label', fila0 ? t('tablas.casillas.celda', { columna: st.cols[j].titulo, fila: fila0 }) : st.cols[j].titulo);
    td.classList.add('hdt-cas-celda');
    td.appendChild(cb);
  }
  function libresDe(st, filas) { return filas.filter(function (i) { return !st.bloq[i]; }); }
  // A box over several rows: ticked (all), half (some) or empty; how many.
  function estadoCas(cb, st, j, filas) {
    var n = 0;
    filas.forEach(function (i) { if (casillaDe(st, j, i)) n++; });
    cb.checked = filas.length > 0 && n === filas.length;
    cb.indeterminate = n > 0 && n < filas.length;
    cb.disabled = !filas.length;
    return n;
  }
  function pintarCasCab(st) {
    if (!st.p.casillas_columna) return;
    var filas = libresDe(st, st.vis || []), tot = filas.length;
    Object.keys(st.casCab).forEach(function (j) {
      var cab = st.casCab[j], n = estadoCas(cab.cb, st, Number(j), filas);
      cab.n.textContent = !tot ? '' : n === tot ? t('tablas.casillas.todos') : !n ? t('tablas.casillas.nadie')
        : t('tablas.casillas.n_de', { n: FMT_N.format(n), total: FMT_N.format(tot) });
    });
  }
  function ponerCasillas(st, j, filas, valor) {
    var campo = st.cols[j].campo, m = st.cas[campo] || (st.cas[campo] = {});
    filas.forEach(function (i) {
      if (st.bloq[i]) return;
      var id = st.ids[i];
      if (!!st.celdas[j].valor[i] === valor) delete m[id]; else m[id] = valor;
    });
    if (!Object.keys(m).length) delete st.cas[campo];
    // Repaint in place: a box changes neither the search nor the filters, and
    // re-sorting now would move the row from under the cursor (a table sorted
    // by that column takes the new order at the next sort or filter).
    st.trs = new Array(st.n);
    st.lista.forEach(function (it) { if (typeof it !== 'number') it.tr = null; });
    pintarFilas(st, st.scroll.scrollTop);
    pintarSel(st);
    pintarCasCab(st);
    enviarCasillas(st);
  }
  function enviarCasillas(st) {
    var ids = [], campos = [], valores = [];
    Object.keys(st.cas).forEach(function (campo) {
      Object.keys(st.cas[campo]).forEach(function (id) { ids.push(id); campos.push(campo); valores.push(st.cas[campo][id]); });
    });
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(st.ns + 'casillas', { ids: ids, campos: campos, valores: valores, nonce: Math.random() },
                          { priority: 'event' });
  }

  function opcionDe(st, i) {
    var id = st.ids[i];
    return id in st.op ? st.op[id] : st.celdas[st.colOp].valor[i];
  }
  function textoOpcion(st, v) {
    var o = (st.cols[st.colOp].opciones || []).filter(function (x) { return x.valor === v; })[0];
    return o ? o.texto : '';
  }
  function pintarOpcion(st, td, i) {
    var c = st.cols[st.colOp], elegida = opcionDe(st, i);
    var g = nodo('span', 'hdt-op');
    g.setAttribute('role', 'radiogroup');
    g.setAttribute('aria-label', c.titulo);
    (c.opciones || []).forEach(function (o) {
      var si = o.valor === elegida;
      var b = nodo('button', 'hdt-op-b' + (si ? ' hdt-op-si' : ''), o.texto);
      b.type = 'button';
      b.dataset.valor = o.valor;
      b.setAttribute('role', 'radio');
      b.setAttribute('aria-checked', si ? 'true' : 'false');
      b.tabIndex = si ? 0 : -1;
      b.disabled = !!st.bloq[i];
      // burbuja: what this option means for the row ("Nuevo": the amount).
      if (o.burbuja) {
        var jb = st.cols.map(function (x) { return x.campo; }).indexOf(o.burbuja);
        if (jb >= 0 && st.celdas[jb].mostrar[i]) b.title = st.celdas[jb].mostrar[i];
      }
      g.appendChild(b);
    });
    td.classList.add('hdt-op-celda');
    td.appendChild(g);
  }
  function elegirOpcion(st, i, v, foco) {
    var id = st.ids[i];
    if (st.bloq[i] || opcionDe(st, i) === v) return;
    if (st.celdas[st.colOp].valor[i] === v) delete st.op[id]; else st.op[id] = v;
    // What was typed on the row counts again (or stops counting).
    if (st.ed[id]) st.ed[id].valido = edValido(st, i, st.ed[id].valor);
    rehacerFila(st, i);
    refrescarTotales(st, i);
    enviarOpciones(st);
    if (st.ed[id]) enviarEdiciones(st);
    if (foco) {
      var b = st.trs[i] && st.trs[i].querySelector('.hdt-op-b[data-valor="' + String(v).replace(/["\\]/g, '') + '"]');
      if (b) b.focus({ preventScroll: true });
    }
  }
  function enviarOpciones(st) {
    var ids = Object.keys(st.op);
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(st.ns + 'opciones', { ids: ids, valores: ids.map(function (id) { return st.op[id]; }),
                                                nonce: Math.random() }, { priority: 'event' });
  }
  // t$poner_opcion(op, ids) (hdt-opciones): those rows (all, without ids) to op.
  function recibirOpciones(msg) {
    var st = TABLAS[msg.id];
    if (!st || st.colOp < 0 || st.root !== document.getElementById(msg.id)) return;
    var ids = msg.ids ? arr(msg.ids).map(String) : st.ids;
    ids.forEach(function (id) {
      var i = st.idx[id];
      if (i == null || st.bloq[i]) return;
      if (st.celdas[st.colOp].valor[i] === msg.opcion) delete st.op[id]; else st.op[id] = msg.opcion;
      if (st.ed[id]) st.ed[id].valido = edValido(st, i, st.ed[id].valor);
    });
    st.trs = new Array(st.n);
    aplicar(st, true);
    enviarOpciones(st);
    if (Object.keys(st.ed).length) enviarEdiciones(st);
  }
  // "1,250.50", "$1250.5", " 1250 ", "1,250.50 MXN", "−50" -> the number;
  // "" -> "" (back to the data's value); anything else -> null. What the
  // table shows (T55: code after, true minus) reads back as typed.
  function leerImporte(s) {
    s = String(s == null ? '' : s).replace(/(\d)\s*[A-Za-z]{3}\s*$/, '$1').replace(/−/g, '-')   // a code only after a number: "abc" stays wrong
      .replace(/[\s$]/g, '').replace(/,/g, '');
    if (s === '') return '';
    if (!/^-?(\d+\.?\d*|\.\d+)$/.test(s)) return null;
    return redondear(Number(s), 2);   // T134: the one rule
  }
  // editable$filas (T17c): only rows the data allows can be typed in.
  function editableFila(st, i) {
    var ef = st.colEd >= 0 ? st.celdas[st.colEd].edf : null;
    return !ef || !!ef[i];
  }
  // editable$expresion (T17c, the Flujo's Día 0): numbers, + - * /,
  // parentheses and a sign -- "5000 + 1200 * 2"; spaces, $ and thousands
  // commas are number formatting; the typographic minus is one. Never
  // Function() or eval: anything else is refused (null). "" goes back to
  // the data's value.
  function leerExpresion(txt) {
    var s = String(txt == null ? '' : txt).replace(/\u2212/g, '-').replace(/[\s$,]/g, '');
    if (s === '') return '';
    var p = 0;
    function num() {
      var m = /^(\d+(\.\d*)?|\.\d+)/.exec(s.slice(p));
      if (!m) throw new Error('num');
      p += m[0].length;
      return parseFloat(m[0]);
    }
    function factor() {
      var c = s.charAt(p);
      if (c === '+' || c === '-') { p++; var v = factor(); return c === '-' ? -v : v; }
      if (c === '(') { p++; var w = suma(); if (s.charAt(p) !== ')') throw new Error('paren'); p++; return w; }
      return num();
    }
    function producto() {
      var v = factor();
      while (s.charAt(p) === '*' || s.charAt(p) === '/') { var o = s.charAt(p++), w = factor(); v = o === '*' ? v * w : v / w; }
      return v;
    }
    function suma() {
      var v = producto();
      while (s.charAt(p) === '+' || s.charAt(p) === '-') { var o = s.charAt(p++), w = producto(); v = o === '+' ? v + w : v - w; }
      return v;
    }
    try {
      var v = suma();
      return p === s.length && isFinite(v) ? redondear(v, 2) : null;   // T134: the one rule (Math.round took -2.675 to -2.67)
    } catch (e) { return null; }
  }
  function enviarEdiciones(st) {
    var ids = Object.keys(st.ed);
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue(st.ns + 'ediciones', { ids: ids, valores: ids.map(function (id) { return st.ed[id].valor; }),
                                                 nonce: Math.random() }, { priority: 'event' });
  }
  function rehacerFila(st, i) {
    var viejo = st.trs[i];
    st.trs[i] = fila(st, i);
    if (viejo && viejo.parentNode) viejo.parentNode.replaceChild(st.trs[i], viejo);
  }
  // The group rows and section bands that hold row i add up again; then the
  // footer (pintarSel -> sumador).
  function refrescarTotales(st, i) {
    st.lista.forEach(function (it) {
      if (typeof it === 'number' || it.sep || !it.tr || it.filas.indexOf(i) < 0) return;
      var viejo = it.tr;
      it.tr = it.grupo ? trGrupo(st, it) : trBanda(st, it);
      if (viejo.parentNode) viejo.parentNode.replaceChild(it.tr, viejo);
    });
    pintarSel(st);
  }
  function tdEditable(st, i) {
    var tr = st.trs[i];
    if (!tr || !tr.parentNode) return null;
    for (var k = 0; k < tr.children.length; k++) if (tr.children[k]._c === st.colEd) return tr.children[k];
    return null;
  }
  // The next (d = 1) or previous (d = -1) painted row that can be typed in.
  function vecina(st, i, d) {
    var filas = st.lista.filter(function (it) { return typeof it === 'number' && !st.bloq[it] && editableFila(st, it); });
    var p = filas.indexOf(i);
    return p < 0 || filas[p + d] == null ? null : filas[p + d];
  }
  function avisoEn(td, texto) {
    var b = tip();
    clearTimeout(tipVer);
    clearTimeout(tipOcultar);
    b.classList.remove('hdt-tip-rango');
    b.classList.add('hdt-tip-mal');
    b.texto.textContent = texto;
    b.aviso.textContent = '';
    b.copia = texto;
    b.hidden = false;
    b.td = td;   // typing in its cell doesn't close it
    colocar(b, td.getBoundingClientRect());
  }
  // texto: what to start with (a cell reopened after new data); else the
  // amount typed before, or the data's value.
  function abrirEditor(st, i, texto) {
    if (st.editor) guardarEditor(st, 0, true);
    if (st.colEd < 0 || st.bloq[i] || !editableFila(st, i)) return;
    var td = tdEditable(st, i);
    if (!td) {
      // Window mode: the row isn't painted yet; bring it into view.
      var p = st.lista.indexOf(i);
      if (p < 0) return;
      st.scroll.scrollTop = Math.max(0, p * (st.altoFila || 23) - st.scroll.clientHeight / 2);
      if (st.modo === 'ventana') pintarVentana(st, true);
      td = tdEditable(st, i);
      if (!td) return;
    }
    var id = st.ids[i], e = st.ed[id], o = st.celdas[st.colEd].orden[i];
    var input = nodo('input', 'hdt-ed-input');
    input.type = 'text';
    input.inputMode = 'decimal';
    input.autocomplete = 'off';
    input.setAttribute('aria-label', t('tablas.edicion.editable'));
    input.value = texto != null ? texto : e ? String(e.valor) : (o == null || o === '' ? '' : String(o));
    td.classList.remove('hdt-ed-mal', 'hdt-editada');
    td.classList.add('hdt-editando');
    td.textContent = '';
    td.appendChild(input);
    var ed = st.editor = { i: i, id: id, td: td, input: input };
    input.addEventListener('keydown', function (ev) {
      if (st.editor !== ed) return;
      // Never the page's: Esc would close the modal around the table.
      ev.stopPropagation();
      if (ev.key === 'Enter' || ev.key === 'Tab') { ev.preventDefault(); guardarEditor(st, ev.shiftKey ? -1 : 1); }
      else if (ev.key === 'Escape') { ev.preventDefault(); cancelarEditor(st); }
    });
    input.addEventListener('input', function () {
      td.classList.remove('hdt-ed-mal');
      if (TIP && TIP.classList.contains('hdt-tip-mal')) TIP.hidden = true;
    });
    // Leaving the cell keeps what was typed (an amount that isn't one: as it was).
    input.addEventListener('blur', function () { if (st.editor === ed) guardarEditor(st, 0, true); });
    if (TIP) TIP.hidden = true;
    input.focus({ preventScroll: true });
    input.select();
  }
  // mover: 1 / -1 opens the next / previous row's cell after; suave: leaving
  // the cell (blur) -- text that isn't an amount is dropped, not insisted on.
  function guardarEditor(st, mover, suave) {
    var ed = st.editor;
    if (!ed) return;
    var expr = (st.cols[st.colEd].editable || {}).expresion;
    var v = expr ? leerExpresion(ed.input.value) : leerImporte(ed.input.value);
    if (v === null) {
      if (suave) { cancelarEditor(st, true); return; }
      ed.td.classList.add('hdt-ed-mal');
      avisoEn(ed.td, t(expr ? 'tablas.edicion.no_expresion' : 'tablas.edicion.no_numero'));
      ed.input.focus({ preventScroll: true });
      ed.input.select();
      return;
    }
    var i = ed.i, id = ed.id, o = st.celdas[st.colEd].orden[i];
    var antes = JSON.stringify(st.ed[id] || null);
    // The data's own value (or empty) is no edit: the row goes back to it.
    var esDato = v === '' || (o != null && o !== '' && Math.abs(v - Number(o)) < 0.005);
    // opcion_fila: typing an amount chooses al_escribir ("Otro") first.
    var al = st.colOp >= 0 ? st.cols[st.colOp].al_escribir : null, opCambia = false;
    if (al && !esDato && opcionDe(st, i) !== al) {
      if (st.celdas[st.colOp].valor[i] === al) delete st.op[id]; else st.op[id] = al;
      opCambia = true;
    }
    if (esDato) delete st.ed[id];
    else st.ed[id] = { valor: v, valido: edValido(st, i, v) };
    if (opCambia) enviarOpciones(st);
    st.editor = null;
    if (TIP && TIP.classList.contains('hdt-tip-mal')) TIP.hidden = true;
    // P1: typing an amount marks its row (taking it back to the data's
    // value doesn't unmark it).
    var marca = st.ed[id] && !st.sel.has(id) && (st.p.casillas || st.p.sel_fila) && !(st.res && st.res[i]);
    if (marca) { st.sel.add(id); st.ancla = id; st.anclaGrupo = null; }
    rehacerFila(st, i);
    refrescarTotales(st, i);
    if (JSON.stringify(st.ed[id] || null) !== antes) enviarEdiciones(st);
    if (marca) enviarSel(st);
    var k = mover ? vecina(st, i, mover) : null;
    if (k != null) abrirEditor(st, k);
    else if (!suave) devolverFoco(st);
  }
  // suave: the focus already went elsewhere (blur); else it goes back to
  // the table, so Esc and the keys keep working (a modal's Esc closes it).
  function cancelarEditor(st, suave) {
    var ed = st.editor;
    if (!ed) return;
    st.editor = null;
    if (TIP && TIP.classList.contains('hdt-tip-mal')) TIP.hidden = true;
    rehacerFila(st, ed.i);
    if (!suave) devolverFoco(st);
  }
  // The input is gone with its row: the focus goes to the table's scroll
  // (focusable with copiar_tsv) or to what holds the table (a modal).
  function devolverFoco(st) {
    var destino = st.scroll.tabIndex >= 0 ? st.scroll : st.root.closest('[tabindex]');
    if (destino) destino.focus({ preventScroll: true });
  }
  // t$limpiar_ediciones() (hdt-ediciones): every cell back to the data's value.
  function recibirEdiciones(msg) {
    var st = TABLAS[msg.id];
    if (!st || !msg.limpiar || st.root !== document.getElementById(msg.id)) return;
    st.editor = null;
    st.ed = {};
    st.trs = new Array(st.n);
    aplicar(st, true);
    enviarEdiciones(st);
  }

  // t$limpiar_casillas() (hdt-casillas, T68): every box back to the data's value.
  function recibirCasillas(msg) {
    var st = TABLAS[msg.id];
    if (!st || !msg.limpiar || st.root !== document.getElementById(msg.id)) return;
    st.cas = {};
    st.trs = new Array(st.n);
    aplicar(st, true);
    enviarCasillas(st);
  }

  // ── Events ───────────────────────────────────────────────────────────────
  function eventos(st) {
    var pendiente = false;
    st.scroll.addEventListener('scroll', function () {
      if (st.modo !== 'ventana' || pendiente) return;
      pendiente = true;
      requestAnimationFrame(function () { pendiente = false; if (st.modo === 'ventana') pintarVentana(st, false); });
    }, { passive: true });

    st.tbody.addEventListener('mousedown', function (e) {
      st.abajo = { x: e.clientX, y: e.clientY };
      // opcion_fila chooses on press: the press closes a cell being typed in,
      // its column narrows and the button moves before the release -- the
      // click then lands on another cell and the choice was lost.
      var bo = e.button === 0 && e.target.closest('button.hdt-op-b'), tro = bo && bo.closest('tr');
      if (bo && !bo.disabled && tro && tro._i != null) elegirOpcion(st, tro._i, bo.dataset.valor, true);
      // Shift + click must not shade the text between the two rows.
      if (e.shiftKey && st.p.sel_rango && e.target.closest('tr')) e.preventDefault();
      // The second press of a double click would shade a word.
      if (st.p.detalle && e.detail > 1 && !e.target.closest('input, button')) e.preventDefault();
    });

    // opcion_fila: ← / → move the row's choice, like any radio group.
    st.tbody.addEventListener('keydown', function (e) {
      var b = e.target.closest && e.target.closest('button.hdt-op-b');
      if (!b || (e.key !== 'ArrowLeft' && e.key !== 'ArrowRight')) return;
      var tr = b.closest('tr'), bs = Array.prototype.slice.call(b.parentNode.querySelectorAll('button.hdt-op-b'));
      var k = bs.indexOf(b) + (e.key === 'ArrowRight' ? 1 : -1);
      e.preventDefault();
      e.stopPropagation();
      if (tr && tr._i != null && bs[k]) elegirOpcion(st, tr._i, bs[k].dataset.valor, true);
    });

    st.tbody.addEventListener('click', function (e) {
      var tr = e.target.closest('tr');
      // casillas_columna (T68): a cell's box or a group's; never the row.
      var cas = st.p.casillas_columna && e.target.closest('input.hdt-cas, input.hdt-cas-grupo');
      if (cas && tr) {
        var jc = Number(cas.dataset.col);
        if (tr._g) {
          var lg = libresDe(st, tr._g.filas);
          ponerCasillas(st, jc, lg, !lg.every(function (i) { return casillaDe(st, jc, i); }));
        } else if (tr._i != null) ponerCasillas(st, jc, [tr._i], cas.checked);
        return;
      }
      if (tr && tr._g) {
        // A group's ＋ acts on its rows and never touches the selection.
        var bg = e.target.closest('button.hdt-accion');
        if (bg) accionGrupo(st, tr._g, bg.dataset.accion);
        else clicGrupo(st, tr._g, e);
        return;
      }
      if (!tr || tr._i == null) return;
      var i = tr._i;
      // A row button sends its action and never touches the selection.
      var btn = e.target.closest('button.hdt-accion');
      if (btn) {
        var a = st.accFila.filter(function (x) { return x.accion === btn.dataset.accion; })[0];
        if (a && a.confirmar) pedirConfirmacion(st, a.accion, a.titulo, [st.ids[i]], a.peligro);
        else enviarAccion(st, btn.dataset.accion, [st.ids[i]]);
        return;
      }
      // accion_celda: a cell's button or the cell itself; never the row.
      var bc = e.target.closest('button.hdt-celda-btn'), tdc = e.target.closest('td');
      if (bc && tdc && tdc._c != null) { enviarCelda(st, i, tdc._c, bc.dataset.accion); return; }
      if (tdc && tdc.classList.contains('hdt-celda-clic')) { enviarCelda(st, i, tdc._c, st.celdaCfg.clic); return; }
      // opcion_fila: it never marks the row nor opens the detail. The mouse
      // already chose on mousedown; a click from the keyboard (Enter, Space:
      // detail 0) chooses here.
      if (e.target.closest('.hdt-op')) {
        var bo = e.target.closest('button.hdt-op-b');
        if (bo && !bo.disabled && e.detail === 0) elegirOpcion(st, i, bo.dataset.valor, true);
        return;
      }
      // edicion_celda: a click on the editable cell types in it; it doesn't
      // mark the row (typing does) nor open the detail.
      if (e.target.closest('td.hdt-editable')) {
        if (!e.target.closest('input.hdt-ed-input')) abrirEditor(st, i);
        return;
      }
      // filas_resumen: a summary row is never marked nor opens the detail.
      if (st.res && st.res[i]) return;
      // Second click of a double click: the dblclick handler undoes the first.
      if (st.p.detalle && e.detail > 1) return;
      if (st.p.detalle) st.antesClic = { sel: new Set(st.sel), ancla: st.ancla };
      var cb = e.target.closest('input.hdt-cbx');
      if (st.p.casillas) {
        if (!cb) return;                         // with checkboxes, the row click is free for other uses
      } else {
        if (!st.p.sel_fila) return;
        // A drag (to select text) never touches the row selection.
        var lejos = st.abajo && (Math.abs(e.clientX - st.abajo.x) > 4 || Math.abs(e.clientY - st.abajo.y) > 4);
        var texto = window.getSelection && String(window.getSelection()).length > 0;
        if (lejos || (texto && !e.shiftKey)) return;
      }
      if (st.bloq[i]) { if (cb) cb.checked = false; return; }
      if (!(e.shiftKey && rango(st, i))) alternar(st, i);
      pintarSel(st);
      enviarSel(st);
      if (st.p.copiar_tsv && document.activeElement !== st.scroll) st.scroll.focus({ preventScroll: true });
    });

    // Double click opens the detail -- locked rows too -- and leaves the
    // selection as it was before the first of its two clicks.
    if (st.p.detalle) {
      st.tbody.addEventListener('dblclick', function (e) {
        var tr = e.target.closest('tr');
        if (!tr || tr._i == null || e.target.closest('input, button, td.hdt-editable, td.hdt-celda-clic') || (st.res && st.res[tr._i])) return;
        if (st.antesClic) {
          st.sel = st.antesClic.sel;
          st.ancla = st.antesClic.ancla;
          st.antesClic = null;
          pintarSel(st);
          enviarSel(st);
        }
        var s = window.getSelection && window.getSelection();
        if (s) s.removeAllRanges();
        enviarAccion(st, 'detalle', [st.ids[tr._i]]);
      });
    }

    if (st.p.casillas) {
      st.thead.addEventListener('change', function (e) {
        if (e.target.classList.contains('hdt-cbx-todos')) selTodos(st);
      });
    }
    // casillas_columna (T68): the header's box ticks (or clears) the whole
    // column -- only the rows the search, filters and chips leave.
    if (st.p.casillas_columna) {
      st.thead.addEventListener('change', function (e) {
        if (!e.target.classList.contains('hdt-cas-todos')) return;
        var jc = Number(e.target.dataset.col), filas = libresDe(st, st.vis || []);
        ponerCasillas(st, jc, filas, !(filas.length && filas.every(function (i) { return casillaDe(st, jc, i); })));
      });
    }

    if (st.p.ordenar) {
      st.thead.addEventListener('click', function (e) {
        var th = e.target.closest('th.hdt-ordenable');
        if (!th || e.target.closest('input')) return;   // a header box (casillas_columna) never sorts
        var t0 = performance.now();
        var j = Number(th.dataset.col);
        // Ascending, descending, then back to the order the data came in
        // (the server's), with no arrow.
        // On the registry's default column, the first click flips it.
        st.orden = st.orden.col !== j ? { col: j, dir: 1 }
                 : !st.ordenElegido ? { col: j, dir: -st.orden.dir }
                 : st.orden.dir > 0 ? { col: j, dir: -1 } : { col: -1, dir: 1 };
        st.ordenElegido = true;   // the registry's default order no longer applies
        aplicar(st);
        st.medidas.orden = performance.now() - t0;
      });
    }

    if (st.p.copiar_celda) burbuja(st);
  }

  // Shift held: the whole table stops shading text (CSS .hdt-mayus).
  function mayus(on) {
    Object.keys(TABLAS).forEach(function (id) { TABLAS[id].root.classList.toggle('hdt-mayus', on); });
  }
  window.addEventListener('keydown', function (e) { if (e.key === 'Shift') mayus(true); });
  window.addEventListener('keyup',   function (e) { if (e.key === 'Shift') mayus(false); });
  window.addEventListener('blur',    function () { mayus(false); });
  window.addEventListener('resize',  function () {
    Object.keys(TABLAS).forEach(function (id) { programarAlto(TABLAS[id], true); });
  });

  // ── Full-value bubble (copiar_celda) ─────────────────────────────────────
  // One bubble for the page. 350 ms over a cell shows the full value and a
  // copy button; it hides 200 ms after leaving and on any scroll; the mouse
  // can enter it to select text. Copies the raw value.
  var TIP = null, tipVer = null, tipOcultar = null;
  function tip() {
    if (TIP) return TIP;
    TIP = nodo('div', 'hdt-tip');
    TIP.hidden = true;
    TIP.setAttribute('role', 'tooltip');
    TIP.texto = nodo('span', 'hdt-tip-texto');
    TIP.aviso = nodo('span', 'hdt-tip-aviso');
    TIP.boton = nodo('button', 'hdt-tip-copiar');
    TIP.boton.type = 'button';
    TIP.boton.title = t('tablas.copiar_valor');
    TIP.boton.setAttribute('aria-label', t('tablas.copiar_valor'));
    TIP.boton.innerHTML = '<svg viewBox="0 0 16 16" aria-hidden="true"><rect x="5" y="5" width="8.5" height="8.5" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.4"/><path d="M3 10.5V3.5A1 1 0 0 1 4 2.5h6.5" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"/></svg>';
    TIP.icono = TIP.boton.innerHTML;
    TIP.appendChild(TIP.texto);
    TIP.appendChild(TIP.aviso);
    TIP.appendChild(TIP.boton);
    document.body.appendChild(TIP);
    // The mouse on the bubble keeps it: no close, and no bubble of a cell
    // crossed on the way taking its place (Luis 2026-12-21: "perseguir el
    // botón").
    TIP.addEventListener('mouseover', function () { clearTimeout(tipOcultar); clearTimeout(tipVer); });
    TIP.addEventListener('mouseout', function (e) { if (!TIP.contains(e.relatedTarget)) tipLuego(); });
    TIP.boton.addEventListener('click', copiar);
    window.addEventListener('scroll', function () { TIP.hidden = true; }, true);
    // Esc, or a press outside the bubble and its cell, closes it.
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && !TIP.hidden) { clearTimeout(tipVer); clearTimeout(tipOcultar); TIP.hidden = true; }
    });
    document.addEventListener('mousedown', function (e) {
      if (TIP.hidden || TIP.contains(e.target) || (TIP.td && TIP.td.contains(e.target))) return;
      clearTimeout(tipVer); clearTimeout(tipOcultar); TIP.hidden = true;
    }, true);
    // The bubble sits under its cell, over the next row. A plain click on it
    // -- not a drag (4 px, like the table), not on the copy button, leaving
    // no text selected -- closes it and goes to what's underneath: the
    // whole press-release-click reaches the table there, Shift included.
    // Dragging inside it still selects its text.
    var abajo = null;
    TIP.addEventListener('mousedown', function (e) {
      abajo = e.button === 0 && !e.target.closest('.hdt-tip-copiar') ? { x: e.clientX, y: e.clientY } : null;
      // Shift + press would extend the page's text selection into the
      // bubble (and the click would look like a selection): as on the rows,
      // Shift never shades text.
      if (abajo && e.shiftKey) e.preventDefault();
    });
    TIP.addEventListener('mouseup', function (e) {
      var a = abajo;
      abajo = null;
      if (!a || e.button !== 0 || e.target.closest('.hdt-tip-copiar')) return;
      if (Math.abs(e.clientX - a.x) > 4 || Math.abs(e.clientY - a.y) > 4) return;
      if (window.getSelection && String(window.getSelection()).length) return;
      clearTimeout(tipOcultar);
      TIP.hidden = true;
      var debajo = document.elementFromPoint(e.clientX, e.clientY);
      if (!debajo) return;
      ['mousedown', 'mouseup', 'click'].forEach(function (tipo) {
        debajo.dispatchEvent(new MouseEvent(tipo, {
          bubbles: true, cancelable: true, view: window, detail: 1, button: 0,
          buttons: tipo === 'mousedown' ? 1 : 0, clientX: e.clientX, clientY: e.clientY,
          shiftKey: e.shiftKey, ctrlKey: e.ctrlKey, metaKey: e.metaKey, altKey: e.altKey
        }));
      });
    });
    return TIP;
  }
  function tipLuego() {
    clearTimeout(tipVer);
    clearTimeout(tipOcultar);
    tipOcultar = setTimeout(function () { if (TIP) TIP.hidden = true; }, 300);   // time to cross to the bubble
  }
  function tipAbrir(st, td) {
    // A group's row: the value all its rows share (td._gc / td._gi).
    var i = td.parentNode._i != null ? td.parentNode._i : td._gi, j = td._c != null ? td._c : td._gc;
    if (td.querySelector('input.hdt-ed-input')) return;   // being typed in
    if (j === st.colOp) return;                         // its buttons have their own title
    // A shortened value (a company's initials) shows whole in the bubble.
    var texto = td._gt || (st.celdas[j].completo && st.celdas[j].completo[i]) || st.celdas[j].mostrar[i];
    // An amount typed by hand: that amount, and why it's out of range.
    var e = j === st.colEd ? st.ed[st.ids[i]] : null;
    if (e) texto = montoCelda(st, i, e.valor);
    if (texto == null || texto === '') return;
    var b = tip();
    b.classList.remove('hdt-tip-mal');
    b.classList.toggle('hdt-tip-rango', !!(e && !e.valido));
    b.texto.textContent = texto;
    b.aviso.textContent = e && !e.valido ? avisoRango(st, i, e.valor) : '';
    var copia = td._gt || copiaCelda(st, j, i);
    b.copia = copia == null ? String(texto) : String(copia);
    b.boton.classList.remove('hdt-hecho');
    b.boton.innerHTML = b.icono;
    b.hidden = false;
    b.td = td;
    colocar(b, td.getBoundingClientRect(), 0);   // touching its cell: no gap to cross
  }
  function burbuja(st) {
    // mousemove, not mouseover: after a scroll the browser sends mouseover
    // for whatever cell slid under a still cursor, and the bubble would pop
    // up (and cover the next click) without the mouse having moved.
    var ultimoTd = null;
    st.tbody.addEventListener('mousemove', function (e) {
      var td = e.target.closest('td');
      if (!td || (td._c == null && td._gc == null) || td === ultimoTd) return;
      ultimoTd = td;
      clearTimeout(tipOcultar);
      clearTimeout(tipVer);
      tipVer = setTimeout(function () { tipAbrir(st, td); }, 350);
    });
    st.tbody.addEventListener('mouseleave', function () { ultimoTd = null; });
    // A scroll cancels a bubble about to open, too.
    st.scroll.addEventListener('scroll', function () { clearTimeout(tipVer); ultimoTd = null; }, { passive: true });
    st.tbody.addEventListener('mouseout', function (e) {
      var td = e.target.closest('td');
      if (!td) return;
      if (e.relatedTarget && (td.contains(e.relatedTarget) || (TIP && TIP.contains(e.relatedTarget)))) return;
      tipLuego();
    });
  }
  // Clipboard API, then a hidden textarea + execCommand; `mal` runs if both
  // fail.
  function alPortapapeles(valor, bien, mal) {
    function aMano() {
      var ta = nodo('textarea');
      ta.value = valor;
      ta.setAttribute('readonly', '');
      ta.style.position = 'fixed'; ta.style.opacity = '0'; ta.style.top = '0';
      document.body.appendChild(ta);
      ta.select();
      var ok = false;
      try { ok = document.execCommand('copy'); } catch (e) {}
      document.body.removeChild(ta);
      if (ok) bien(); else mal();
    }
    try {
      if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(valor).then(bien, aMano);
      else aMano();
    } catch (e) { aMano(); }
  }

  // If copying fails, select the shown text so the user can copy it by hand.
  function copiar() {
    var b = TIP;
    alPortapapeles(b.copia, function () {
      b.boton.classList.add('hdt-hecho');
      b.boton.textContent = '✓';
      b.aviso.textContent = t('comun.copiado');
      setTimeout(function () { b.boton.classList.remove('hdt-hecho'); b.boton.innerHTML = b.icono; }, 900);
    }, function () {
      var r = document.createRange();
      r.selectNodeContents(b.texto);
      var s = window.getSelection();
      s.removeAllRanges();
      s.addRange(r);
      b.aviso.textContent = t('comun.copiar');
    });
  }

  // ── Export (excel) ───────────────────────────────────────────────────────
  function exportar(st) {
    st.excelNonce = String(Math.random());
    var ids = st.vis.map(function (i) { return st.ids[i]; });
    // Only the columns shown go to the file (columnas_opc).
    var columnas = st.ver.map(function (j) { return st.cols[j].campo; });
    Shiny.setInputValue(st.ns + 'vista', { ids: ids, columnas: columnas, nonce: st.excelNonce }, { priority: 'event' });
  }
  function excelListo(msg) {
    var st = TABLAS[msg.id];
    if (!st || !st.lnkExcel || msg.nonce !== st.excelNonce) return;
    st.excelNonce = null;
    st.lnkExcel.click();
  }

  // ── Copy marked rows as TSV (copiar_tsv) ─────────────────────────────────
  // Ctrl+C with rows marked, focus in the table and no text shaded: header
  // plus marked rows in visible order, raw values, tab-separated, so they
  // paste straight into Excel. With text shaded, the browser copies it.
  function neutralizar(s) {
    s = String(s == null ? '' : s).replace(/[\t\r\n]+/g, ' ');
    return /^[=+\-@]/.test(s) ? "'" + s : s;
  }
  function filasTsv(st, ids) {
    ids = ids || idsSel(st);
    var lineas = [st.ver.map(function (j) { return neutralizar(st.cols[j].titulo); }).join('\t')];
    ids.forEach(function (id) {
      var i = st.idx[id];
      lineas.push(st.ver.map(function (j) { return neutralizar(copiaCelda(st, j, i)); }).join('\t'));
    });
    return { texto: lineas.join('\r\n'), n: ids.length };
  }
  function avisar(st, texto) {
    st.aviso.textContent = texto;
    st.aviso.hidden = false;
    clearTimeout(st.avisoT);
    st.avisoT = setTimeout(function () { st.aviso.hidden = true; }, 1600);
  }
  document.addEventListener('copy', function (e) {
    var activo = document.activeElement;
    var st = null;
    Object.keys(TABLAS).forEach(function (id) {
      var x = TABLAS[id];
      if (activo && x.root.contains(activo) && document.body.contains(x.root)) st = x;
    });
    if (!st || !st.p.copiar_tsv || !st.sel.size) return;
    if (activo && activo.classList.contains('hdt-ed-input')) return;           // typing an amount: its own text
    if (window.getSelection && String(window.getSelection()).length) return;   // shaded text: normal copy
    var r = filasTsv(st);
    if (!r.n || !e.clipboardData) return;
    e.clipboardData.setData('text/plain', r.texto);
    e.preventDefault();
    avisar(st, tn('tablas.copiadas_n', r.n, { n: FMT_N.format(r.n) }));
  });

  // ── Copy the whole table (copiar_tabla) ──────────────────────────────────
  function copiarTabla(st) {
    var r = filasTsv(st, st.vis.map(function (i) { return st.ids[i]; }));
    alPortapapeles(r.texto,
      function () { avisar(st, tn('tablas.copiadas_n', r.n, { n: FMT_N.format(r.n) })); },
      function () { avisar(st, t('tablas.copiar_fallo')); });
  }

  // ── Notice line (aviso) ──────────────────────────────────────────────────
  // acciones_ocultas (hdt-ocultas): actions this user doesn't get -- row,
  // group or bar -- by name. The table is loaded again from its last message
  // (the buttons column may come or go). The server checks the permission
  // again and ignores a hidden action (R/hd_table.R).
  var OCULTAS = {};   // root element id -> hidden action names
  function sinOcultas(st, acciones) {
    var o = OCULTAS[st.root.id];
    return o && o.length ? acciones.filter(function (a) { return o.indexOf(a.accion) < 0; }) : acciones;
  }
  function recibirOcultas(msg) {
    OCULTAS[msg.id] = arr(msg.acciones).map(String);
    var st = TABLAS[msg.id];
    if (st && st.root === document.getElementById(msg.id) && ULTIMO[msg.id]) {
      cargar(st, ULTIMO[msg.id]);
      pintarBarraAcc(st);
    }
  }

  var NOTAS = {};   // root element id -> last notice text, for a re-created container
  function pintarNota(st, texto) {
    st.notaEl.textContent = texto || '';
    st.notaEl.hidden = !texto;
  }
  // The server couldn't load the table's data (hdt-falla): the notice goes
  // where "Cargando…" was, or above rows already shown. Data that arrives
  // later takes it away (recibir). The rest of the page goes on.
  var FALLAS = {};
  function recibirFalla(msg) {
    // A failed notice (aviso) is a notice: it stays until the next one.
    if (msg.que === 'aviso') { recibirNota(msg); return; }
    FALLAS[msg.id] = msg.texto;
    var root = document.getElementById(msg.id), st = TABLAS[msg.id];
    if (!root) return;
    if (st && st.root === root) { pintarNota(st, msg.texto); return; }
    var c = root.querySelector('.hdt-cargando');
    if (c) { c.textContent = msg.texto; c.classList.add('hdt-falla'); }
  }
  function recibirNota(msg) {
    NOTAS[msg.id] = msg.texto;
    var st = TABLAS[msg.id];
    if (st && st.root === document.getElementById(msg.id)) pintarNota(st, msg.texto);
  }

  // ── Test / diagnostics hook ──────────────────────────────────────────────
  window.HDT = {
    recibidos: function () { return recibidos; },
    // A row's element by id, if it's built.
    fila: function (id, filaId) {
      var st = TABLAS[id], i = st ? st.idx[filaId] : null;
      return i == null ? null : st.trs[i] || null;
    },
    estado: function (id) {
      var st = TABLAS[id];
      if (!st) return null;
      return {
        visibles: st.vis.map(function (i) { return st.ids[i]; }),
        // What's painted, in order: "id", "banda:<level>:<value>" or "sep".
        lista: (st.lista || []).map(function (it) {
          return typeof it === 'number' ? st.ids[it] : it.sep ? 'sep'
            : it.grupo ? 'grupo:' + (it.abierto ? 'abierto' : 'cerrado') + ':' + it.filas.map(function (i) { return st.ids[i]; }).join(',')
            : 'banda:' + (it.banda + 1) + ':' + it.valor;
        }),
        seleccion: idsSel(st), orden: st.orden, busqueda: st.q, ocultas: OCULTAS[id] || [],
        periodo: st.mes || null,
        fijas: st.vis.filter(function (i) { return st.fijar[i]; }).map(function (i) { return st.ids[i]; }),
        filtros: Object.keys(st.fsel).reduce(function (o, c) { o[c] = Object.keys(st.fsel[c]); return o; }, {}),
        scrollTop: st.scroll.scrollTop, medidas: st.medidas,
        modo: st.modo, pintadas: st.tbody.querySelectorAll('tr:not(.hdt-esp)').length,
        altoFila: st.altoFila, ventana: [st.vIni, st.vFin],
        bloqueadas: st.ids.filter(function (id, i) { return !!st.bloq[i]; }),
        ediciones: JSON.parse(JSON.stringify(st.ed)), editando: st.editor ? st.editor.id : null,
        opciones: JSON.parse(JSON.stringify(st.op))
      };
    }
  };

  // T102: declared before registrar() runs (it may run at once).
  var VISTA_N = 0;
  function esperaVista(el) { return el.getAttribute('data-vista') === '1'; }
  var vistaObs = window.ResizeObserver ? new ResizeObserver(function (entradas) {
    entradas.forEach(function (e) { reportarVista(e.target); });
  }) : null;

  (function registrar() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('hdt-datos', recibir);
      Shiny.addCustomMessageHandler('hdt-excel', excelListo);
      Shiny.addCustomMessageHandler('hdt-nota', recibirNota);
      Shiny.addCustomMessageHandler('hdt-falla', recibirFalla);
      Shiny.addCustomMessageHandler('hdt-ocultas', recibirOcultas);
      Shiny.addCustomMessageHandler('hdt-mes', recibirMes);
      Shiny.addCustomMessageHandler('hdt-ediciones', recibirEdiciones);
      Shiny.addCustomMessageHandler('hdt-opciones', recibirOpciones);
      Shiny.addCustomMessageHandler('hdt-casillas', recibirCasillas);
      // T102: every (re)connection is a new session that knows nothing of
      // which containers can be seen -- and this script may arrive after it.
      if (window.jQuery) jQuery(document).on('shiny:connected', function () { setTimeout(reportarTodas, 0); });
      if (conectada()) reportarTodas();
      pedirPerdidos();
    }
    else setTimeout(registrar, 20);
  })();

  // A table's server sends its data when the session starts, and again only
  // when the data changes. If this script arrives later than that -- with the
  // first table drawn inside a renderUI of a tab not shown yet -- those first
  // messages came before there was a handler and were lost, and any table
  // drawn after them stayed "Cargando…" (T09; again in T28, Administración).
  // So, for as long as the page lives: every table container that shows up
  // without a message kept for it (ULTIMO) asks for its data again
  // (hdt_pedir; the server sends it as on a data change) -- ONCE per
  // container element, so a table whose datos() gives nothing (no
  // permission, req) never asks in a loop. A short wait first: a message
  // usually arrives just before its container, and then nothing is asked.
  // On a normal page load (session not connected yet) nothing is asked: the
  // first messages come after this script. (T29)
  var HDT_PEDIR_ESPERA = 250;   // ms
  function conectada() {
    var app = window.Shiny && Shiny.shinyapp;
    return !!(app && app.isConnected && app.isConnected() && Shiny.setInputValue);
  }
  // T102: with options(hdt.esperar_vista) a container carries data-vista="1"
  // and says when it can be seen -- offsetWidth > 0, the criterion
  // observarVisible() already uses: a hidden tab, a closed modal, <details>,
  // accordion or conditionalPanel all measure 0 -- as ns + "hdt_vista" =
  // {v: 1|0, n}, n being this container (a re-created one has another n, and
  // gets its data again). The server sends a table's data only while v = 1.
  // Reported again on every (re)connection: a new session knows nothing.
  function reportarVista(el, forzar) {
    if (!el.id || !conectada() || !document.body.contains(el)) return;
    var v = (!vistaObs || el.offsetWidth > 0) ? 1 : 0;   // without ResizeObserver: counted as seen
    if (!forzar && el.hdtVistaV === v) return;
    el.hdtVistaV = v;
    if (!el.hdtVistaN) el.hdtVistaN = ++VISTA_N;
    Shiny.setInputValue(el.getAttribute('data-ns') + 'hdt_vista', { v: v, n: el.hdtVistaN }, { priority: 'event' });
  }
  function vigilarVista(el) {
    if (el.hdtVistaObs) return;
    el.hdtVistaObs = true;
    if (vistaObs) vistaObs.observe(el);
    reportarVista(el, true);
  }
  function reportarTodas() {
    Array.prototype.forEach.call(document.querySelectorAll('.hdt[data-ns][data-vista="1"]'), function (el) {
      if (el.hdtVistaObs) reportarVista(el, true); else vigilarVista(el);
    });
  }
  function pedirSiFalta(el) {
    if (esperaVista(el)) { vigilarVista(el); return; }
    if (!el.id || ULTIMO[el.id] || el.hdtPedido || !conectada()) return;
    el.hdtPedido = true;
    Shiny.setInputValue(el.getAttribute('data-ns') + 'hdt_pedir', Date.now(), { priority: 'event' });
  }
  function revisarLuego(els) {
    if (!els.length) return;
    setTimeout(function () {
      els.forEach(function (el) { if (document.body.contains(el)) pedirSiFalta(el); });
    }, HDT_PEDIR_ESPERA);
  }
  function pedirPerdidos() {
    // From <head> on a normal page load there's no <body> yet.
    if (!document.body) { document.addEventListener('DOMContentLoaded', pedirPerdidos); return; }
    revisarLuego(Array.prototype.slice.call(document.querySelectorAll('.hdt[data-ns]')));
    if (!window.MutationObserver) return;
    // Cheap: only nodes just added, and only element nodes that are or hold
    // a table container.
    new MutationObserver(function (cambios) {
      var nuevos = [];
      for (var i = 0; i < cambios.length; i++) {
        var agregados = cambios[i].addedNodes;
        for (var j = 0; j < agregados.length; j++) {
          var n = agregados[j];
          if (n.nodeType !== 1) continue;
          if (n.matches && n.matches('.hdt[data-ns]')) nuevos.push(n);
          else if (n.querySelectorAll) Array.prototype.push.apply(nuevos, n.querySelectorAll('.hdt[data-ns]'));
        }
      }
      revisarLuego(nuevos);
    }).observe(document.body, { childList: true, subtree: true });
  }
})();
