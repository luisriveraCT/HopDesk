# =============================================================================
# tests/test_asesor_js.R -- www/hd_asesor.js, the advisor panel's own moves
# (Luis, 2026-12-25), in node with a fake page:
#   1  Enviar: the user's bubble and the "thinking" line appear in the same
#      frame as the click, before Shiny.setInputValue (no trip to the server);
#      the text travels with the event ({texto, n}, priority event)
#   2  Enter sends; Shift+Enter, Enter while composing, Enter in another
#      textarea, or another key do not
#   3  nothing leaves when the text is blank or the footer has no Enviar
#      (the advisor is busy)
#   4  the suggestion: the one after the last this browser showed (by id, in
#      localStorage), wrapping around; the same within one page; a stored id
#      no longer listed starts at the first; no list, no change; a click
#      sends its text like a typed question, never while the advisor is busy
# Opening, hiding and closing are the shared side panel's: test_panel_lateral_js.R.
# Run from project root:  Rscript tests/test_asesor_js.R
# =============================================================================
cat("=== test_asesor_js ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

ruta_js <- normalizePath("www/hd_asesor.js", winslash = "/")
node <- Sys.which("node")
correr_node <- function(lineas) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "var vm = require('vm'), fs = require('fs');",
    sprintf("var CODIGO = fs.readFileSync(%s, 'utf8');", jsonlite::toJSON(ruta_js, auto_unbox = TRUE)),
    # a fake page: the panel's elements by id, a keydown listener, Shiny
    "function pagina(conEnviar) {",
    "  var P = { porId: {}, teclas: null, enviados: [], log: [], guardado: {} };",
    "  function el(id, tag, clases) {",
    "    var e = { id: id, tagName: tag || 'DIV', cls: new Set((clases || '').split(' ').filter(Boolean)), hijos: [], attrs: {},",
    "              innerHTML: '', value: '', textContent: '', scrollTop: 0, scrollHeight: 100 };",
    "    e.classList = { add: function (c) { e.cls.add(c); }, remove: function (c) { e.cls.delete(c); }, contains: function (c) { return e.cls.has(c); } };",
    "    e.appendChild = function (h) { e.hijos.push(h); P.log.push('burbuja'); };",
    "    e.getAttribute = function (a) { return a in e.attrs ? e.attrs[a] : null; };",
    "    e.focus = function () {};",
    "    e.closest = function (sel) { return sel === '.hd-panel' ? (e.enCaja ? P.porId['ase-caja'] : P.porId['notas']) : (sel === '.hd-asesor-msjs' ? P.lista : null); };",
    "    if (id) P.porId[id] = e;",
    "    return e;",
    "  }",
    "  var caja = el('ase-caja', 'DIV', 'hd-panel hd-panel-der'); el('notas', 'DIV', 'hd-panel hd-panel-izq');",
    "  var t = el('ase-pregunta', 'TEXTAREA'); t.enCaja = true;",
    "  var otra = el('nota-pregunta', 'TEXTAREA'); otra.enCaja = false;",
    "  el('ase-mensajes'); P.lista = el(null);",
    "  var pie = el('ase-pie_estado'); pie.innerHTML = '<button id=\"ase-enviar\">';",
    "  var pl = el('ase-pensando_plantilla'); pl.innerHTML = '<div>PENSANDO</div>';",
    "  if (conEnviar !== false) el('ase-enviar', 'BUTTON');",
    "  var sug = el('ase-sugerencia'); var sb = el('ase-sugerencia_txt', 'BUTTON');",
    "  sug.attrs['data-hd-sugerencias'] = JSON.stringify([{ id: 'a', texto: 'A?' }, { id: 'b', texto: 'B?' }, { id: 'c', texto: 'C?' }]);",
    "  sb.textContent = 'A?'; sb.setAttribute = function (k, v) { sb.attrs[k] = v; };",
    "  var ctx = {",
    "    setTimeout: function (f) { f(); },",
    "    localStorage: { getItem: function (k) { return k in P.guardado ? P.guardado[k] : null; }, setItem: function (k, v) { P.guardado[k] = String(v); } },",
    "    document: {",
    "      getElementById: function (id) { return P.porId[id] || null; },",
    "      createElement: function (tag) { return el(null, tag.toUpperCase()); },",
    "      addEventListener: function (tipo, f) { if (tipo === 'keydown') P.teclas = f; }",
    "    },",
    "    Shiny: { setInputValue: function (id, v, o) { P.log.push('enviado'); P.enviados.push({ id: id, v: v, o: o, pie: pie.innerHTML }); } }",
    "  };",
    "  ctx.window = ctx;",
    "  vm.createContext(ctx); vm.runInContext(CODIGO, ctx);",
    "  P.A = ctx.hdAsesor; P.t = t; P.otra = otra; P.pie = pie; P.caja = caja; P.sug = sug; P.sb = sb;",
    "  P.tecla = function (obj, key, extra) { var e = Object.assign({ target: obj, key: key, shiftKey: false, isComposing: false, def: false }, extra || {});",
    "    e.preventDefault = function () { e.def = true; }; P.teclas(e); return e.def; };",
    "  return P;",
    "}",
    "var r = {};",
    lineas,
    "process.stdout.write(JSON.stringify(r));"), js)
  jsonlite::fromJSON(paste(system2(node, js, stdout = TRUE), collapse = ""), simplifyVector = FALSE)
}

if (!nzchar(node)) {
  cat("SKIP: node no está instalado\n")
} else {
  r <- correr_node(c(
    # 1. Enviar
    "var P = pagina(); P.t.value = '  ¿Cuánto debo?  '; P.A.enviar('ase-');",
    "r.e_n = P.enviados.length; r.e_id = P.enviados[0].id; r.e_texto = P.enviados[0].v.texto; r.e_prio = P.enviados[0].o.priority;",
    "r.e_pie_antes = P.enviados[0].pie; r.e_orden = P.log.join(',');",
    "r.e_burbuja = P.porId['ase-mensajes'].hijos[0].textContent; r.e_clase = P.porId['ase-mensajes'].hijos[0].className;",
    "P.t.value = 'otra'; P.A.enviar('ase-'); r.e_n2 = P.enviados[1].v.n > P.enviados[0].v.n;",
    # 2. teclas
    "P = pagina(); P.t.value = 'hola';",
    "r.k_enter = P.tecla(P.t, 'Enter'); r.k_enter_n = P.enviados.length;",
    "r.k_shift = P.tecla(P.t, 'Enter', { shiftKey: true }); r.k_comp = P.tecla(P.t, 'Enter', { isComposing: true });",
    "r.k_otra = P.tecla(P.otra, 'Enter'); r.k_a = P.tecla(P.t, 'a'); r.k_n = P.enviados.length;",
    # 3. nada sale
    "P = pagina(); P.t.value = '   '; P.A.enviar('ase-'); P.tecla(P.t, 'Enter'); r.v_n = P.enviados.length; r.v_pie = P.pie.innerHTML;",
    "P = pagina(false); P.t.value = 'hola'; P.A.enviar('ase-'); r.o_n = P.enviados.length; r.o_pie = P.pie.innerHTML;",
    "r.solo = Object.keys(P.A).sort().join(',');",
    # 4. la sugerencia
    "P = pagina(); P.A.sugerencia('ase-'); r.s1 = P.sb.textContent + '/' + P.sb.attrs['data-id'] + '/' + P.guardado.hdAsesorSugerencia;",
    "P.A.sugerencia('ase-'); r.s1_misma = P.sb.textContent;",
    "var g = P.guardado; P = pagina(); P.guardado = g; P.A.sugerencia('ase-'); r.s2 = P.sb.textContent;",
    "g = P.guardado; P = pagina(); P.guardado = g; P.A.sugerencia('ase-'); r.s3 = P.sb.textContent;",
    "g = P.guardado; P = pagina(); P.guardado = g; P.A.sugerencia('ase-'); r.s4 = P.sb.textContent;",
    "P = pagina(); P.guardado = { hdAsesorSugerencia: 'zz' }; P.A.sugerencia('ase-'); r.s_vieja = P.sb.textContent;",
    "P = pagina(); P.sug.attrs['data-hd-sugerencias'] = '[]'; P.A.sugerencia('ase-'); r.s_vacia = P.sb.textContent;",
    "P = pagina(); P.guardado = { hdAsesorSugerencia: 'a' }; P.A.sugerencia('ase-'); P.A.sugerir('ase-');",
    "r.c_n = P.enviados.length; r.c_texto = P.enviados[0] && P.enviados[0].v.texto; r.c_burbuja = P.porId['ase-mensajes'].hijos.length;",
    "P = pagina(false); P.A.sugerencia('ase-'); P.A.sugerir('ase-'); r.c_ocupado = P.enviados.length;"))

  cat("== 1. Enviar ==\n")
  ok("1.1 una sola entrada enviar_txt, con el texto recortado y prioridad event",
     r$e_n == 1L && identical(r$e_id, "ase-enviar_txt") && identical(r$e_texto, "¿Cuánto debo?") && identical(r$e_prio, "event"))
  ok("1.2 el «pensando» ya está en el pie cuando sale la pregunta (mismo instante)",
     identical(r$e_pie_antes, "<div>PENSANDO</div>"))
  ok("1.3 la burbuja del usuario aparece antes del envío, como texto",
     identical(r$e_orden, "burbuja,enviado") && identical(r$e_burbuja, "¿Cuánto debo?") && identical(r$e_clase, "hd-asesor-msj usuario"))
  ok("1.4 cada envío lleva un n nuevo", isTRUE(r$e_n2))
  cat("\n== 2. Teclas ==\n")
  ok("2.1 Enter envía y no salta línea", isTRUE(r$k_enter) && r$k_enter_n == 1L)
  ok("2.2 Shift+Enter, Enter al componer, un textarea de otro panel u otra tecla: no envían ni se bloquean",
     identical(r$k_shift, FALSE) && identical(r$k_comp, FALSE) && identical(r$k_otra, FALSE) && identical(r$k_a, FALSE) && r$k_n == 1L)
  cat("\n== 3. Nada sale ==\n")
  ok("3.1 texto en blanco: no envía y el pie no cambia", r$v_n == 0L && identical(r$v_pie, "<button id=\"ase-enviar\">"))
  ok("3.2 sin el botón Enviar (el asesor está ocupado): no envía ni toca el pie",
     r$o_n == 0L && identical(r$o_pie, "<button id=\"ase-enviar\">"))
  ok("3.3 abrir y ocultar ya no son del asesor (son del panel lateral compartido)", identical(r$solo, "enviar,sugerencia,sugerir"))
  cat("\n== 4. La sugerencia ==\n")
  ok("4.1 primera visita: la primera de la lista, y queda guardada", identical(r$s1, "A?/a/a"))
  ok("4.2 en la misma pagina no cambia aunque el panel se dibuje otra vez", identical(r$s1_misma, "A?"))
  ok("4.3 cada sesion la siguiente, y da la vuelta", identical(c(r$s2, r$s3, r$s4), c("B?", "C?", "A?")))
  ok("4.4 la guardada ya no esta en la lista: empieza por la primera", identical(r$s_vieja, "A?"))
  ok("4.5 sin lista no cambia nada", identical(r$s_vacia, "A?"))
  ok("4.6 el clic la manda como pregunta escrita (burbuja y enviar_txt)",
     r$c_n == 1L && identical(r$c_texto, "B?") && r$c_burbuja == 1L)
  ok("4.7 con el asesor ocupado (sin Enviar) el clic no manda nada", r$c_ocupado == 0L)
}

cat(sprintf("\n=== test_asesor_js: %d pass, %d fail ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
