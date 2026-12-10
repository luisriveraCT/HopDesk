# =============================================================================
# tests/test_vel_clic.R  (VEL-CLIC)
# R/diagnostico_cliente.R: the browser's clicks and JS errors (input$hd_diag,
# sent by www/hd_diagnostico.js) become one log line each, capped per session
# and with no user data.
#   C  a valid click: one [CLIC] line with retraso, s= and cid=
#   E  an error: one [JS_ERROR] line, cut, no run of 4+ digits
#   V  bad input (unknown tipo, a list for a text, NULL, a foreign zone): nothing, no error
#   T  the server's cap: click 151 writes nothing, "[DIAG] tope" once; the
#      browser's own tope, repeated, writes once per kind
#   S  two sessions do not share the counter
#   A  app.R: the 3 lines, in place (source, the script in the app page's head,
#      the server call after secure_server)
#   J  the browser side with node (cap, digits, the layer on top, what waits for
#      Shiny: DOMContentLoaded hook and the 1 s backup), if node exists
# Run from project root:  Rscript tests/test_vel_clic.R
# =============================================================================
cat("=== test_vel_clic ===\n\n")
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
source("R/diagnostico_cliente.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# Run the module in a testServer with a collector; `pasos(session)` sends the
# events. Returns the log lines written.
correr <- function(pasos, cid = "networks", sn = 2L, ...) {
  lineas <- character()
  extra <- list(...)
  srv <- function(input, output, session)
    do.call(diagnostico_cliente_server, c(list(input, session, sesion_n = sn, cliente = function() cid,
                                               escribir = function(l) lineas <<- c(lineas, l),
                                               ahora_ms = function() 1e12 + 400), extra))
  # One flush first: the session is up before the first event comes, as in the
  # app (ignoreInit = TRUE skips the observer's run at start, not a later click).
  shiny::testServer(srv, { session$flushReact(); pasos(session) })
  lineas
}
clic <- function(que = "nav:CAL", n = 1, t = 1e12, ...) list(tipo = "clic", que = que, t = t, n = n, ...)

# ── C: a valid click ────────────────────────────────────────────────────────
l <- correr(function(s) s$setInputs(hd_diag = clic("nav:CAL", n = 7)))
ok("C1 one [CLIC] line", length(l) == 1L && startsWith(l, "[CLIC] que=nav:CAL n=7"))
ok("C2 ... with retraso in seconds, 1 decimal (server - browser)", grepl("retraso=0.4s", l, fixed = TRUE))
ok("C3 ... with s=<session> and cid=<client_id>", grepl(" s=2 cid=networks", l, fixed = TRUE))
l <- correr(function(s) s$setInputs(hd_diag = clic("cal_dia:AP", tapado = "div#hopdesk-loading.hld-x")), cid = NULL)
ok("C4 no client yet: cid=-", grepl(" cid=-", l, fixed = TRUE))
ok("C5 a layer on top: tapado=", grepl("tapado=div#hopdesk-loading.hld-x", l, fixed = TRUE))
l <- correr(function(s) s$setInputs(hd_diag = clic("cal_toggle:AP")), cid = "../../etc")
ok("C6 a client_id that is not a slug never reaches the line (cid=-)", grepl(" cid=-$", l))

# ── E: a JS error ───────────────────────────────────────────────────────────
largo <- paste0("RFC ABC123456XYZ monto 1234567.89 ", strrep("x", 400))
l <- correr(function(s) s$setInputs(hd_diag = list(tipo = "error", msg = largo, donde = "app.js:120:5", t = 1e12, n = 3)))
ok("E1 one [JS_ERROR] line with donde and n", length(l) == 1L && startsWith(l, "[JS_ERROR] msg=\"") &&
   grepl("donde=app.js:120:5 n=3 s=2 cid=networks", l, fixed = TRUE))
ok("E2 no run of 4+ digits left (RFC, amount)", !grepl("[0-9]{4,}", l) && !grepl("123456", l, fixed = TRUE) &&
   !grepl("1234567", l, fixed = TRUE) && grepl("ABC#XYZ", l, fixed = TRUE))
msg_en_linea <- sub("^\\[JS_ERROR\\] msg=\"(.*)\" donde=.*$", "\\1", l)
ok("E3 the message cut to 200 characters", nchar(msg_en_linea) == 200L)
l <- correr(function(s) s$setInputs(hd_diag = list(tipo = "error", msg = "a\"b\nc", donde = "x.js:1:1", n = 1)))
ok("E4 no double quote or line break from the browser inside the line", grepl("msg=\"a'b c\"", l, fixed = TRUE))

# ── V: bad input -> nothing, no error ───────────────────────────────────────
l <- correr(function(s) {
  s$setInputs(hd_diag = list(tipo = "otro", que = "nav:CAL"))
  s$setInputs(hd_diag = list(tipo = "clic", que = list("nav:CAL")))
  s$setInputs(hd_diag = list(tipo = "clic", que = c("nav:A", "nav:B")))
  s$setInputs(hd_diag = list(tipo = "clic", que = "fecha:2026-12-06"))
  s$setInputs(hd_diag = list(tipo = "error", msg = NULL))
  s$setInputs(hd_diag = list(tipo = c("clic", "error")))
  s$setInputs(hd_diag = "texto")
  s$setInputs(hd_diag = NULL)
  s$setInputs(hd_diag = list(tipo = "tope", cual = "otro"))
})
ok("V1 unknown tipo, a list or a vector for a text, a foreign zone, NULL: no line, no error", length(l) == 0L)

# ── T: the server's cap ─────────────────────────────────────────────────────
l <- correr(function(s) for (i in 1:153) s$setInputs(hd_diag = clic(n = i)))
ok("T1 150 clicks write, the 151st does not", sum(startsWith(l, "[CLIC]")) == 150L && !any(grepl("n=151 ", l, fixed = TRUE)))
ok("T2 '[DIAG] tope de clics alcanzado (servidor)' once", sum(grepl("[DIAG] tope de clics alcanzado (servidor)", l, fixed = TRUE)) == 1L)
l <- correr(function(s) for (i in 1:5) s$setInputs(hd_diag = list(tipo = "error", msg = paste("e", letters[i]), n = i)), tope_errores = 3L)
ok("T3 errors have their own cap (3 here): 3 lines + one tope", sum(startsWith(l, "[JS_ERROR]")) == 3L &&
   sum(grepl("tope de errores alcanzado (servidor)", l, fixed = TRUE)) == 1L)
l <- correr(function(s) s$setInputs(hd_diag = list(tipo = "tope", cual = "clic", n = 101)))
ok("T4 the browser's own tope: one [DIAG] line", identical(l, "[DIAG] tope de clics alcanzado (navegador) s=2 cid=networks"))
l <- correr(function(s) for (i in 1:200) for (cual in c("clic", "error"))
  s$setInputs(hd_diag = list(tipo = "tope", cual = cual, n = i)))
ok("T5 a browser that repeats its tope 200 times: one line per kind",
   identical(l, c("[DIAG] tope de clics alcanzado (navegador) s=2 cid=networks",
                  "[DIAG] tope de errores alcanzado (navegador) s=2 cid=networks")))

# ── S: two sessions do not share the counter ────────────────────────────────
a <- correr(function(s) for (i in 1:3) s$setInputs(hd_diag = clic(n = i)), tope_clics = 3L)
b <- correr(function(s) for (i in 1:3) s$setInputs(hd_diag = clic(n = i)), tope_clics = 3L)
ok("S1 each session writes its own 3 clicks and no tope", sum(startsWith(a, "[CLIC]")) == 3L && sum(startsWith(b, "[CLIC]")) == 3L &&
   !any(grepl("tope", c(a, b))))

# ── A: app.R's 3 lines ──────────────────────────────────────────────────────
app <- readLines("app.R", warn = FALSE)
i_src <- which(startsWith(app, 'source("R/diagnostico_cliente.R")'))
ok("A1 app.R sources R/diagnostico_cliente.R once", length(i_src) == 1L)
i_js <- grep('tags$script(src = "hd_diagnostico.js?v=3", `data-pagina` = "app")', app, fixed = TRUE)   # VEL-TIEMPO: v=2, the app page says so; PERF9: v=3
i_bot <- grep('tags$script(src = "hd_botones.js?v=1")', app, fixed = TRUE)
i_ui <- grep("^ui <- bslib::page_navbar\\(", app)
ok("A2 the script goes once, right after hd_botones.js, in the app page (page_navbar)",
   length(i_js) == 1L && length(i_bot) == 1L && i_js == i_bot + 1L && length(i_ui) == 1L && i_js > i_ui)
i_srv <- grep("diagnostico_cliente_server(input, session, sesion_n = .sn", app, fixed = TRUE)
i_auth <- grep("res_auth <- shinymanager::secure_server(", app, fixed = TRUE)
ok("A3 the server call once, after secure_server()", length(i_srv) == 1L && length(i_auth) == 1L && i_srv > i_auth)

# ── J: the browser side with node ───────────────────────────────────────────
node <- Sys.which("node")
if (nzchar(node)) {
  js <- tempfile(fileext = ".js")
  writeLines(c(
    "const fs = require('fs'), vm = require('vm');",
    "const enviados = [], timers = [];",
    "const h = { doc: {}, win: {} };",
    "const document = { addEventListener: (t, f) => { h.doc[t] = f; }, elementsFromPoint: () => [] };",
    "const window = { addEventListener: (t, f) => { h.win[t] = f; },",
    "  Shiny: { setInputValue: (n, v) => enviados.push(v), shinyapp: { isConnected: () => true } } };",
    "const sb = { window, document, setTimeout: (f) => timers.push(f), Date, String, Array, Math, console };",
    "vm.runInNewContext(fs.readFileSync(process.argv[2], 'utf8'), sb);",
    "const drenar = () => { while (timers.length) timers.shift()(); };",
    "const zona = (sel, attrs, temaAP) => ({ closest: (q) => q.split(',').map(s => s.trim()).includes(sel) ? zonaEl(attrs, temaAP) : null });",
    "const zonaEl = (attrs, temaAP) => ({ getAttribute: (k) => attrs[k] || null, contains: () => true,",
    "  closest: (q) => temaAP === undefined ? null : { classList: { contains: (c) => c === (temaAP ? 'cal-theme-ap' : 'cal-theme-ar') } } });",
    "const d = window.hdDiag;",
    "const r = {};",
    "r.limpiar = d.limpiar('RFC ABC123456XYZ 1234567.89 y 123', 200);",
    "for (let i = 0; i < 105; i++) h.doc.click({ target: zona('nav.navbar .nav-link', { 'data-value': 'CAL' }), clientX: 1, clientY: 1 });",
    "drenar();",
    "r.clics = enviados.filter(e => e.tipo === 'clic').length;",
    "r.topes = enviados.filter(e => e.tipo === 'tope').length;",
    "r.que = enviados[0].que;",
    "enviados.length = 0;",
    "for (let i = 0; i < 25; i++) h.win.error({ message: 'falla ' + 'abcdefghijklmnopqrstuvwxyz'[i], filename: 'https://x/app.js?v=3', lineno: 10, colno: 2 });",
    "h.win.error({ message: 'falla a', filename: 'https://x/app.js?v=3', lineno: 10, colno: 2 });",
    "drenar();",
    "r.errores = enviados.filter(e => e.tipo === 'error').length;",
    "r.topeErr = enviados.filter(e => e.tipo === 'tope' && e.cual === 'error').length;",
    "r.donde = enviados[0].donde;",
    "enviados.length = 0;",
    "const capa = { tagName: 'DIV', id: 'capa', className: 'hd-x otra', closest: () => null };",
    "document.elementsFromPoint = () => [capa, { closest: (q) => q.includes('.cal-tile[onclick]') ? zonaEl({}, true) : null }];",
    "d.estado.topeClic = false; d.estado.clics = 0;",
    "h.doc.click({ target: capa, clientX: 5, clientY: 5 });",
    "drenar();",
    "r.tapado = enviados[0] && enviados[0].tapado; r.queTapado = enviados[0] && enviados[0].que;",
    "console.log(JSON.stringify(r));"), js)
  out <- tryCatch(system2(node, c(js, normalizePath("www/hd_diagnostico.js")), stdout = TRUE, stderr = TRUE), error = function(e) "")
  r <- tryCatch(jsonlite::fromJSON(paste(out, collapse = "")), error = function(e) NULL)
  ok("J1 node: runs 4+ digit series become #, 3 digits stay", identical(r$limpiar, "RFC ABC#XYZ #.89 y 123"))
  ok("J2 node: 100 clicks go, then one tope and silence", identical(r$clics, 100L) && identical(r$topes, 1L) && identical(r$que, "nav:CAL"))
  ok("J3 node: 20 errors, the same error once, then one tope", identical(r$errores, 20L) && identical(r$topeErr, 1L))
  ok("J4 node: donde is file:line:col, no query", identical(r$donde, "app.js:10:2"))
  ok("J5 node: a layer on top of a calendar day -> the day's zone with tapado=tag#id.class",
     identical(r$queTapado, "cal_dia:AP") && identical(r$tapado, "div#capa.hd-x"))
  if (is.null(r)) cat(paste(out, collapse = "\n"), "\n")

  # What waits for Shiny: a fresh page each time, with or without jQuery at load.
  js2 <- tempfile(fileext = ".js")
  writeLines(c(
    "const fs = require('fs'), vm = require('vm');",
    "const src = fs.readFileSync(process.argv[2], 'utf8');",
    "function cargar(conJQ) {",
    "  const s = { enviados: [], timers: [], intervalos: [], limpiados: [], doc: {}, jq: {}, conectado: false };",
    "  const document = { addEventListener: (t, f) => { s.doc[t] = f; }, elementsFromPoint: () => [] };",
    "  const window = { addEventListener: () => {},",
    "    Shiny: { setInputValue: (n, v) => s.enviados.push(v), shinyapp: { isConnected: () => s.conectado } } };",
    "  const jq = () => ({ on: (ev, f) => { s.jq[ev] = f; } });",
    "  if (conJQ) window.jQuery = jq;",
    "  s.ponerJQ = () => { window.jQuery = jq; };",
    "  const sb = { window, document, setTimeout: (f) => s.timers.push(f),",
    "    setInterval: (f, ms) => { s.intervalos.push({ f, ms }); return s.intervalos.length; },",
    "    clearInterval: (id) => s.limpiados.push(id), Date, String, Array, Math, console };",
    "  vm.runInNewContext(src, sb);",
    "  s.d = window.hdDiag; s.drenar = () => { while (s.timers.length) s.timers.shift()(); };",
    "  return s;",
    "}",
    "const r = {};",
    "const a = cargar(false);",
    "a.d.alError('falla al cargar', 'app.js:1:1');",
    "r.j6_antes = a.enviados.length;",
    "r.j6_dcl = typeof a.doc.DOMContentLoaded === 'function';",
    "a.ponerJQ(); if (r.j6_dcl) a.doc.DOMContentLoaded();",
    "r.j6_jq = typeof a.jq['shiny:connected'] === 'function';",
    "a.conectado = true; if (r.j6_jq) a.jq['shiny:connected'](); a.drenar();",
    "r.j6_despues = a.enviados.length;",
    "const b = cargar(false);",
    "b.d.alError('x', 'a.js:1:1'); b.d.alError('y', 'a.js:2:1');",
    "const bi = b.intervalos.find(x => x.ms === 1000);   // VEL-TIEMPO adds its own 250 ms interval",
    "r.j7_ms = bi ? bi.ms : null;",
    "if (bi) { bi.f(); b.drenar(); }",
    "r.j7_desconectado = b.enviados.length;",
    "b.conectado = true; if (bi) { bi.f(); b.drenar(); }",
    "r.j7_conectado = b.enviados.length;",
    "const c = cargar(true);",
    "r.j8_jq = typeof c.jq['shiny:connected'] === 'function' && c.doc.DOMContentLoaded === undefined;",
    "const ci = c.intervalos.find(x => x.ms === 1000);",
    "if (ci) for (let i = 0; i < 70; i++) ci.f();",
    "r.j8_limpiado = c.limpiados.length;",
    "console.log(JSON.stringify(r));"), js2)
  out2 <- tryCatch(system2(node, c(js2, normalizePath("www/hd_diagnostico.js")), stdout = TRUE, stderr = TRUE), error = function(e) "")
  r2 <- tryCatch(jsonlite::fromJSON(paste(out2, collapse = "")), error = function(e) NULL)
  ok("J6 node: no jQuery at load -> hooked on DOMContentLoaded; a load error waits and goes on shiny:connected",
     identical(r2$j6_antes, 0L) && isTRUE(r2$j6_dcl) && isTRUE(r2$j6_jq) && identical(r2$j6_despues, 1L))
  ok("J7 node: backup every 1 s sends what waits only once connected",
     identical(r2$j7_ms, 1000L) && identical(r2$j7_desconectado, 0L) && identical(r2$j7_conectado, 2L))
  ok("J8 node: jQuery at load -> hooked right away; the backup stops itself once, after 60 rounds",
     isTRUE(r2$j8_jq) && identical(r2$j8_limpiado, 1L))
  if (is.null(r2)) cat(paste(out2, collapse = "\n"), "\n")
} else cat(" SKIP: J (no node in PATH): the browser side goes to the T15 in Chrome\n")

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
