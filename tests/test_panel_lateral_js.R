# =============================================================================
# tests/test_panel_lateral_js.R -- www/panel_lateral.js, the side panel shared
# by the Asesor and Notas (Luis, 2026-12-25 PM), in node with a fake page:
#   1  abrir / ocultar / cerrar: data-estado, and each change told to the
#      server (input hdpanel_<id>, "-" as "_")
#   2  the bubbles: none until hidden; hidden = two (icon opens, «x»
#      closes); open again or close = none
#   3  the width: 340 at first, never under 280 nor over half the window;
#      the dragged width is remembered per panel; a smaller window keeps it
#      within half
#   4  a narrow screen: opening one hides the other open one; a laptop keeps
#      both open
#   5  the server's «hd-panel» message opens a panel; alternar opens a
#      closed or hidden one and closes an open one
#   6  a right panel open moves the bubbles past its edge (CSS variable)
#   7  the bubbles stand above Shiny's notices: their height (CSS variable),
#      followed from the moment Shiny creates its notice panel
#   8  Shiny is told when a panel shows or hides (jQuery «shown»/«hidden», or
#      it never draws the Asesor's outputs); the question gets the focus even
#      when Shiny draws it a moment after opening
#   9  a panel that can't be closed (cerrar = FALSE, the staff advisor): no
#      Cerrar in its header; hidden with its bubble from the start, first in
#      the dock, no «x»; cerrar, alternar and the server's «cerrar» hide it
# Run from project root:  Rscript tests/test_panel_lateral_js.R
# =============================================================================
cat("=== test_panel_lateral_js ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

ruta_js <- normalizePath("www/panel_lateral.js", winslash = "/")
node <- Sys.which("node")
correr_node <- function(lineas) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "var vm = require('vm'), fs = require('fs');",
    sprintf("var CODIGO = fs.readFileSync(%s, 'utf8');", jsonlite::toJSON(ruta_js, auto_unbox = TRUE)),
    "function pagina(ancho, angosto, conStaff) {",
    "  var P = { porId: {}, enviados: [], oyentes: {}, handlers: {}, guardado: {}, raiz: {} };",
    "  function el(id, clases, attrs) {",
    "    var e = { id: id, cls: new Set((clases || '').split(' ').filter(Boolean)), attrs: attrs || {}, hijos: [], style: {}, parentNode: null, ancho: 340 };",
    "    e.classList = { add: function (c) { e.cls.add(c); }, remove: function (c) { e.cls.delete(c); }, contains: function (c) { return e.cls.has(c); } };",
    "    e.getAttribute = function (a) { return a in e.attrs ? e.attrs[a] : null; };",
    "    e.setAttribute = function (a, v) { e.attrs[a] = String(v); };",
    "    e.appendChild = function (h) { h.parentNode = e; e.hijos.push(h); if (h.id) P.porId[h.id] = h; };",
    "    e.removeChild = function (h) { e.hijos = e.hijos.filter(function (x) { return x !== h; }); h.parentNode = null; delete P.porId[h.id]; };",
    "    e.querySelector = function () { return null; };",
    "    e.getBoundingClientRect = function () { return { width: e.style.width ? parseFloat(e.style.width) : e.ancho, height: e.alto || 0 }; };",
    "    e.insertBefore = function (h, ref) { h.parentNode = e; var i = e.hijos.indexOf(ref); e.hijos.splice(i < 0 ? 0 : i, 0, h); if (h.id) P.porId[h.id] = h; };",
    "    Object.defineProperty(e, 'firstChild', { get: function () { return e.hijos[0] || null; } });",
    "    e.children = e.hijos;",
    "    if (id) P.porId[id] = e;",
    "    return e;",
    "  }",
    "  var dock = el('hd-burbujas', '', { 'data-abrir': 'Abrir', 'data-cerrar': 'Cerrar', 'data-minimo': '280', 'data-maximo': '0.5', 'data-inicial': '340' });",
    "  var ase = el('ase-caja', 'hd-panel hd-panel-der', { 'data-estado': 'cerrado', 'data-icono': '<i>A</i>', 'data-titulo': 'Asesor' });",
    "  var notas = el('notas', 'hd-panel hd-panel-izq', { 'data-estado': 'cerrado', 'data-icono': '<i>N</i>', 'data-titulo': 'Notas' });",
    "  var borde = el(null, 'hd-panel-borde'); borde.parentNode = ase;",
    "  var staff = conStaff ? el('staff-caja', 'hd-panel hd-panel-der', { 'data-estado': 'oculto', 'data-cerrable': '0', 'data-icono': '<i>S</i>', 'data-titulo': 'Staff' }) : null;",
    "  function todos() { return staff ? [ase, notas, staff] : [ase, notas]; }",
    "  P.mo = []; P.ro = []; P.jq = [];",
    "  var ctx = {",
    "    MutationObserver: function (f) { var o = { f: f, observe: function (n) { o.n = n; } }; P.mo.push(o); return o; },",
    "    ResizeObserver: function (f) { var o = { f: f, observe: function (n) { o.n = n; } }; P.ro.push(o); return o; },",
    "    setTimeout: function (f) { f(); },",
    "    jQuery: function (n) { return { trigger: function (ev) { P.jq.push(n.id + ':' + ev); } }; },",
    "    innerWidth: ancho,",
    "    matchMedia: function () { return { matches: !!angosto }; },",
    "    localStorage: { getItem: function (k) { return k in P.guardado ? P.guardado[k] : null; }, setItem: function (k, v) { P.guardado[k] = v; } },",
    "    addEventListener: function (t, f) { P.oyentes['w:' + t] = f; },",
    "    document: {",
    "      documentElement: { style: { setProperty: function (k, v) { P.raiz[k] = v; } } },",
    "      getElementById: function (id) { return P.porId[id] || null; },",
    "      createElement: function () { return el(null); },",
    "      querySelectorAll: function (sel) { var m = sel.match(/data-estado=\"(\\w+)\"/); return todos().filter(function (p) { return !m || p.attrs['data-estado'] === m[1]; }); },",
    "      querySelector: function (sel) { var m = sel.match(/data-estado=\"(\\w+)\"/); var lado = sel.indexOf('izq') >= 0 ? 'hd-panel-izq' : sel.indexOf('der') >= 0 ? 'hd-panel-der' : null;",
    "        return todos().filter(function (p) { return (!lado || p.cls.has(lado)) && (!m || p.attrs['data-estado'] === m[1]); })[0] || null; },",
    "      body: {},",
    "      addEventListener: function (t, f) { P.oyentes['d:' + t] = f; }, removeEventListener: function (t) { delete P.oyentes['d:' + t]; }",
    "    },",
    "    Shiny: { setInputValue: function (id, v) { P.enviados.push(id + '=' + v); },",
    "             addCustomMessageHandler: function (n, f) { P.handlers[n] = f; } }",
    "  };",
    "  ctx.window = ctx;",
    "  vm.createContext(ctx); vm.runInContext(CODIGO, ctx);",
    "  P.H = ctx.hdPanel; P.staff = staff; P.ase = ase; P.notas = notas; P.dock = dock; P.borde = borde; P.ctx = ctx; P.el = el;",
    "  P.estado = function (p) { return p.attrs['data-estado']; };",
    "  P.par = function (id) { return P.porId['hd-burbuja-' + id] || null; };",
    "  return P;",
    "}",
    "var r = {};",
    lineas,
    "process.stdout.write(JSON.stringify(r));"), js)
  jsonlite::fromJSON(paste(system2(node, js, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
}

# The ☰ entries close the ☰ panel with its own button (it is not Bootstrap's collapse).
source("R/panel_lateral.R")
js_menu <- panel_lateral_abrir_js("notas", menu = TRUE)
ok("0.1 desde el ☰: primero cierra el panel del ☰ con su propio boton, luego abre",
   grepl("nav.navbar.hd-menu-abierto", js_menu, fixed = TRUE) && grepl("getElementById('hd-menu-btn')", js_menu, fixed = TRUE) &&
     grepl("b.click()", js_menu, fixed = TRUE) && endsWith(js_menu, "return hdPanel.abrir('notas');") &&
     !grepl("navbar-collapse.show", js_menu, fixed = TRUE))
ok("0.2 fuera del ☰ solo abre", identical(panel_lateral_abrir_js("notas"), "return hdPanel.abrir('notas');"))

if (!nzchar(node)) {
  cat("SKIP: node no está instalado\n")
} else {
  r <- correr_node(c(
    # 1 y 2
    "var P = pagina(1293, false);",
    "r.ini = P.estado(P.ase); r.ini_burbujas = P.dock.hijos.length;",
    "r.ret = P.H.abrir('ase-caja') === false; r.abierto = P.estado(P.ase); r.b_abierto = P.dock.hijos.length;",
    "P.H.ocultar('ase-caja'); r.oculto = P.estado(P.ase); var par = P.par('ase-caja');",
    "r.b_oculto = P.dock.hijos.length; r.b_botones = par ? par.hijos.length : 0;",
    "r.b_icono = par ? par.hijos[0].innerHTML : ''; r.b_x = par ? par.hijos[1].className : '';",
    "P.H.ocultar('ase-caja'); r.b_dos_veces = P.dock.hijos.length;",
    "par.hijos[0].onclick(); r.reabre = P.estado(P.ase); r.b_reabre = P.dock.hijos.length;",
    "P.H.ocultar('ase-caja'); P.par('ase-caja').hijos[1].onclick(); r.x_cierra = P.estado(P.ase); r.b_x_cierra = P.dock.hijos.length;",
    "P.H.abrir('ase-caja'); P.H.cerrar('ase-caja'); r.cerrar = P.estado(P.ase); r.b_cerrar = P.dock.hijos.length;",
    "r.enviados = P.enviados.slice(0, 3);",
    "P.H.abrir('notas'); P.H.ocultar('notas'); P.H.abrir('ase-caja'); P.H.ocultar('ase-caja'); r.dos_pares = P.dock.hijos.length;",
    # 3 ancho
    "P = pagina(1293, false); P.H.abrir('ase-caja'); r.a_ini = P.ase.style.width;",
    "r.lim = [P.H.limitar(100, 1293, 280, 0.5), P.H.limitar(2000, 1293, 280, 0.5), P.H.limitar(400, 1293, 280, 0.5), P.H.limitar(400, 500, 280, 0.5)];",
    "P.oyentes['d:mousedown']({ target: P.borde, clientX: 900, preventDefault: function () {} });",
    "P.oyentes['d:mousemove']({ clientX: 800 }); r.arrastre = P.ase.style.width; r.arrastrando = P.ase.cls.has('arrastrando');",
    "P.oyentes['d:mousemove']({ clientX: 100 }); r.arrastre_tope = P.ase.style.width;",
    "P.oyentes['d:mouseup']({}); r.guardado = P.guardado['hdPanelAncho:ase-caja']; r.suelto = !P.ase.cls.has('arrastrando');",
    "P.H.cerrar('ase-caja'); P.ase.style.width = ''; P.H.abrir('ase-caja'); r.recordado = P.ase.style.width;",
    "P.ctx.innerWidth = 700; P.oyentes['w:resize'](); r.achica = P.ase.style.width;",
    # 4 angosto
    "P = pagina(390, true); P.H.abrir('notas'); P.H.abrir('ase-caja'); r.m_notas = P.estado(P.notas); r.m_ase = P.estado(P.ase);",
    "r.m_burbujas = P.dock.hijos.length; r.m_sin_ancho = !P.ase.style.width;",
    "P = pagina(1293, false); P.H.abrir('notas'); P.H.abrir('ase-caja'); r.l_dos = P.estado(P.notas) + ',' + P.estado(P.ase);",
    # 5 mensaje del servidor
    "P = pagina(1293, false); P.handlers['hd-panel']({ id: 'notas', paso: 'abrir' }); r.srv = P.estado(P.notas);",
    "P.handlers['hd-panel']({ id: 'notas', paso: 'borrar_todo' }); r.srv_raro = P.estado(P.notas);",
    "P.handlers['hd-panel']({ id: 'notas', paso: 'limitar' }); P.handlers['hd-panel']({ id: 'notas', paso: 'poner' }); r.srv_interno = P.estado(P.notas);",
    "P.H.alternar('notas'); r.alt1 = P.estado(P.notas); P.H.alternar('notas'); r.alt2 = P.estado(P.notas);",
    "P.H.ocultar('notas'); P.H.alternar('notas'); r.alt3 = P.estado(P.notas) + ',' + P.dock.hijos.length;",
    # 6 burbujas tras el panel derecho
    "P = pagina(1293, false); P.H.abrir('notas'); r.der_con_izq = P.raiz['--hd-panel-der-ancho'] === undefined;",
    "P.H.abrir('ase-caja'); r.der_abierto = P.raiz['--hd-panel-der-ancho']; P.H.ocultar('ase-caja'); r.der_oculto = P.raiz['--hd-panel-der-ancho'];",
    # 7 sobre los avisos de Shiny
    "P = pagina(1293, false); r.av_sin_panel = P.raiz['--hd-avisos-alto'] === undefined; r.av_mira_body = P.mo.length === 1 && P.mo[0].n === P.ctx.document.body;",
    "var np = P.el('shiny-notification-panel'); np.alto = 120; P.mo[0].f(); r.av_vacio = P.raiz['--hd-avisos-alto'];",
    "r.av_ro = P.ro.length === 1 && P.ro[0].n === np;",
    "np.appendChild(P.el('n1')); P.ro[0].f(); r.av_uno = P.raiz['--hd-avisos-alto'];",
    "np.removeChild(np.hijos[0]); np.children = np.hijos; P.ro[0].f(); r.av_fin = P.raiz['--hd-avisos-alto'];",
    "P.mo[0].f(); r.av_una_vez = P.ro.length === 1;",
    # 8. shown / hidden and the focus
    "P = pagina(1293, false); P.H.abrir('ase-caja'); P.H.ocultar('ase-caja'); P.H.abrir('ase-caja'); P.H.cerrar('ase-caja');",
    "r.jq = P.jq.join(',');",
    "P = pagina(1293, false); var n = 0, foc = 0; P.ase.querySelector = function () { return ++n < 3 ? null : { focus: function () { foc++; } }; };",
    "P.H.abrir('ase-caja'); r.foco_tarde = foc === 1 && n === 3;",
    "P = pagina(390, true); foc = 0; P.ase.querySelector = function () { return { focus: function () { foc++; } }; };",
    "P.H.abrir('ase-caja'); r.foco_tel = foc === 0;",
    "P = pagina(1293, false); n = 0; P.ase.querySelector = function () { n++; return null; }; P.H.abrir('ase-caja'); r.foco_tope = n === 40;",
    # 9. a panel that can't be closed
    "P = pagina(1293, false, true); var ps = P.par('staff-caja');",
    "r.s_ini = P.estado(P.staff); r.s_par = !!ps; r.s_botones = ps ? ps.hijos.length : -1; r.s_envio = P.enviados.indexOf('hdpanel_staff_caja=oculto') >= 0;",
    "P.H.abrir('ase-caja'); P.H.ocultar('ase-caja'); r.s_primero = P.dock.hijos[0] === P.par('staff-caja') && P.dock.hijos.length === 2;",
    "P.H.abrir('staff-caja'); P.H.ocultar('staff-caja'); r.s_primero2 = P.dock.hijos[0] === P.par('staff-caja') && P.dock.hijos.length === 2;",
    "P.H.abrir('staff-caja'); r.s_abre = P.estado(P.staff) + ',' + !!P.par('staff-caja');",
    "P.H.cerrar('staff-caja'); r.s_cerrar = P.estado(P.staff) + ',' + !!P.par('staff-caja');",
    "P.H.abrir('staff-caja'); P.H.alternar('staff-caja'); r.s_alternar = P.estado(P.staff);",
    "P.handlers['hd-panel']({ id: 'staff-caja', paso: 'cerrar' }); r.s_srv = P.estado(P.staff);",
    "var antes = P.enviados.length; P.H.iniciar(); r.s_una = P.dock.hijos.filter(function (h) { return h.id === 'hd-burbuja-staff-caja'; }).length;",
    "r.s_sin_reenvio = P.enviados.length === antes;",
    "P.H.cerrar('ase-caja'); r.s_otro_cierra = P.estado(P.ase);",
    "r.s_cerrable = [P.H.cerrable('staff-caja'), P.H.cerrable('ase-caja'), P.H.cerrable('no-existe')];"))

  cat("== 1. Estados ==\n")
  ok("1.1 al entrar: cerrado y sin burbujas", identical(r$ini, "cerrado") && r$ini_burbujas == 0L)
  ok("1.2 abrir: abierto, sin burbujas; el clic devuelve false", isTRUE(r$ret) && identical(r$abierto, "abierto") && r$b_abierto == 0L)
  ok("1.3 cada cambio va al servidor en hdpanel_<id> con «-» como «_»",
     identical(unlist(r$enviados), c("hdpanel_ase_caja=abierto", "hdpanel_ase_caja=oculto", "hdpanel_ase_caja=oculto")))
  ok("1.4 cerrar: cerrado y nada en pantalla", identical(r$cerrar, "cerrado") && r$b_cerrar == 0L)
  cat("\n== 2. Burbujas ==\n")
  ok("2.1 ocultar deja dos burbujas: el icono de la funcion y la «x»",
     identical(r$oculto, "oculto") && r$b_oculto == 1L && r$b_botones == 2L && identical(r$b_icono, "<i>A</i>") &&
       grepl("hd-burbuja-x", r$b_x, fixed = TRUE))
  ok("2.2 ocultar dos veces no duplica las burbujas", r$b_dos_veces == 1L)
  ok("2.3 la burbuja del icono reabre y se van las burbujas", identical(r$reabre, "abierto") && r$b_reabre == 0L)
  ok("2.4 la «x» cierra y se van las burbujas", identical(r$x_cierra, "cerrado") && r$b_x_cierra == 0L)
  ok("2.5 dos funciones ocultas: un par por funcion", r$dos_pares == 2L)
  cat("\n== 3. Ancho ==\n")
  ok("3.1 340 px al abrir por primera vez", identical(r$a_ini, "340px"))
  ok("3.2 nunca menos de 280 ni mas de la mitad de la ventana",
     identical(unlist(r$lim), c(280L, 646L, 400L, 280L)))
  ok("3.3 arrastrar el borde interior lo ensancha (panel derecho: hacia la izquierda)",
     identical(r$arrastre, "440px") && isTRUE(r$arrastrando))
  ok("3.4 arrastrado de mas, se queda en la mitad de la ventana", identical(r$arrastre_tope, "646px"))
  ok("3.5 al soltar se guarda el ancho de ese panel y se recuerda al abrirlo otra vez",
     identical(r$guardado, "646") && isTRUE(r$suelto) && identical(r$recordado, "646px"))
  ok("3.6 una ventana mas chica lo deja en su mitad", identical(r$achica, "350px"))
  cat("\n== 4. Pantalla angosta ==\n")
  ok("4.1 en el telefono abrir uno oculta el otro (con sus burbujas) y no fija ancho",
     identical(r$m_notas, "oculto") && identical(r$m_ase, "abierto") && r$m_burbujas == 1L && isTRUE(r$m_sin_ancho))
  ok("4.2 en la laptop los dos quedan abiertos", identical(r$l_dos, "abierto,abierto"))
  cat("\n== 5. Mensaje del servidor ==\n")
  ok("5.1 «hd-panel» abre el panel", identical(r$srv, "abierto"))
  ok("5.2 un paso que no existe, o una funcion interna (limitar, poner), no hace nada",
     identical(r$srv_raro, "abierto") && identical(r$srv_interno, "abierto"))
  ok("5.3 alternar: abierto -> cerrado -> abierto; oculto -> abierto sin burbujas",
     identical(r$alt1, "cerrado") && identical(r$alt2, "abierto") && identical(r$alt3, "abierto,0"))
  cat("\n== 6. Burbujas tras el panel derecho ==\n")
  ok("6.1 el panel izquierdo no mueve las burbujas (abajo a la derecha)", isTRUE(r$der_con_izq))
  ok("6.2 con el Asesor abierto la variable lleva su ancho; oculto, 0",
     identical(r$der_abierto, "340px") && identical(r$der_oculto, "0px"))
  cat("\n== 7. Sobre los avisos de Shiny ==\n")
  ok("7.1 sin panel de avisos no se toca la variable (el :root da 0px) y se vigila body para cuando Shiny lo cree",
     isTRUE(r$av_sin_panel) && isTRUE(r$av_mira_body))
  ok("7.2 Shiny crea su panel (vacio): 0, y se sigue su tamano", identical(r$av_vacio, "0px") && isTRUE(r$av_ro))
  ok("7.3 con un aviso las burbujas suben su altura; sin avisos, vuelven",
     identical(r$av_uno, "120px") && identical(r$av_fin, "0px"))
  ok("7.4 el mismo panel no se engancha dos veces", isTRUE(r$av_una_vez))
  cat("\n== 8. Shiny sabe cuando se ve; el foco ==\n")
  ok("8.1 abrir = «shown»; ocultar y cerrar = «hidden»", identical(r$jq, "ase-caja:shown,ase-caja:hidden,ase-caja:shown,ase-caja:hidden"))
  ok("8.2 la pregunta que llega despues de abrir recibe el foco", isTRUE(r$foco_tarde))
  ok("8.3 en el telefono no se enfoca (no abre el teclado)", isTRUE(r$foco_tel))
  ok("8.4 si nunca llega, deja de buscarla (40 intentos)", isTRUE(r$foco_tope))
  cat("\n== 9. Panel que no se cierra (asesor de Staff) ==\n")
  ok("9.1 al cargar: oculto, con su burbuja y sin «x», y el servidor lo sabe",
     identical(r$s_ini, "oculto") && isTRUE(r$s_par) && r$s_botones == 1L && isTRUE(r$s_envio))
  ok("9.2 su burbuja va primero aunque otra funcion se oculte despues, y tambien al ocultarla despues de otra",
     isTRUE(r$s_primero) && isTRUE(r$s_primero2))
  ok("9.3 abrir: abierto y sin burbuja", identical(r$s_abre, "abierto,false"))
  ok("9.4 cerrar lo oculta y deja su burbuja", identical(r$s_cerrar, "oculto,true"))
  ok("9.5 alternar abierto -> oculto; el «cerrar» del servidor tambien oculta",
     identical(r$s_alternar, "oculto") && identical(r$s_srv, "oculto"))
  ok("9.6 iniciar otra vez no duplica la burbuja ni vuelve a avisar al servidor", r$s_una == 1L && isTRUE(r$s_sin_reenvio))
  ok("9.7 los demas paneles se siguen cerrando", identical(r$s_otro_cierra, "cerrado"))
  ok("9.8 cerrable(): no / si / si (uno que no existe no cambia nada)", identical(unlist(r$s_cerrable), c(FALSE, TRUE, TRUE)))
}

if (!exists("tr", mode = "function")) tr <- function(k, ...) k
h_si <- as.character(panel_lateral("p1", "der", "Uno", "robot", "cuerpo"))
h_no <- as.character(panel_lateral("p2", "der", "Dos", "user-shield", "cuerpo", cerrar = FALSE))
ok("9.9 R: por omision trae Cerrar, empieza cerrado y sin data-cerrable",
   grepl("hd-panel-cerrar", h_si, fixed = TRUE) && grepl('data-estado="cerrado"', h_si, fixed = TRUE) && !grepl("data-cerrable", h_si, fixed = TRUE))
ok("9.10 R: cerrar = FALSE no trae Cerrar, empieza oculto y lleva data-cerrable=\"0\"; Ocultar sigue",
   !grepl("hd-panel-cerrar", h_no, fixed = TRUE) && grepl('data-estado="oculto"', h_no, fixed = TRUE) &&
     grepl('data-cerrable="0"', h_no, fixed = TRUE) && grepl("hd-panel-ocultar", h_no, fixed = TRUE))

cat(sprintf("\n=== test_panel_lateral_js: %d pass, %d fail ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
