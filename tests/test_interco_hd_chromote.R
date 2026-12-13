# =============================================================================
# tests/test_interco_hd_chromote.R
# Intercompany on the hd_table engine (T13), in a real headless Chrome,
# against tests/helpers/interco_fixture_app.R: the real module and the real
# agenda persistence over an in-memory S3 (no aws.s3). Every click is a real
# input event. Blocks follow the T13 inventory
# (hopdesk_coord/tablas/reportes/T13_inventario.md): S balances (§1).
#
# Run from project root:  Rscript tests/test_interco_hd_chromote.R
# IC_RAIZ=<older checkout> runs the same test against that checkout's code.
# =============================================================================
cat("=== test_interco_hd_chromote ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

source("tests/helpers/live_app_harness.R")
source("tests/helpers/montos_esperados.R")   # T170: amounts as the app writes them since T55 (f7bba3ad), never "$"
repo <- normalizePath(".", winslash = "/")
PORT <- 39001L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
arrancar <- function(falla = "", sin_permiso = FALSE, vacio = FALSE, sin_ic = FALSE) {
  if (!is.null(app)) stop_bg_app(app)
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(IC_FALLA = "%s", IC_SIN_PERMISO = "%s", IC_VACIO = "%s", IC_SIN_IC = "%s", IC_RAIZ = "%s"); setwd("%s"); source("tests/helpers/interco_fixture_app.R")$value',
                                        falla, if (sin_permiso) "1" else "0", if (vacio) "1" else "0", if (sin_ic) "1" else "0",
                                        Sys.getenv("IC_RAIZ", repo), repo), PORT, timeout_s = 120),
                   error = function(e) { message(conditionMessage(e)); NULL })
  !is.null(app)
}
ok("fixture app started", arrancar())
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
base <- sprintf("http://127.0.0.1:%d", PORT)
# T170: right after a fixture restart the target table can still be empty. An
# id looked up then was NULL, sprintf() turned the JS into character(0), and
# Chrome refused it (CDP -32602, "string value expected"), which ended the
# whole run (seen in the TANDA93 sweep's base run and at 9d798e8e). Now ev()
# only ever sends one string; anything else is an error a check turns into a
# readable FAIL.
ev <- function(js) {
  if (!is.character(js) || length(js) != 1L || is.na(js))
    stop("ev(): no JS to run (", length(js), " values): its target is not there yet")
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L, n = 1L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved") "none" else "left",
                             buttons = botones, clickCount = n)
# T170: a click on something that is not there is a FAIL with its reason and
# returns FALSE; the run goes on. contar = FALSE only for the R case below.
clic <- function(js_el, contar = TRUE) {
  p <- tryCatch(centro(js_el), error = function(e) e)
  if (inherits(p, "error") || length(p) != 2L) {
    if (contar) {
      cat(" FAIL: click on something that is not there:", if (inherits(p, "error")) conditionMessage(p) else "no position", "\n")
      .fail <<- .fail + 1L
    }
    return(invisible(FALSE))
  }
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p)
  Sys.sleep(0.6)
  invisible(TRUE)
}
doble <- function(js_el) {
  p <- centro(js_el)
  raton("mouseMoved", p)
  raton("mousePressed", p, 1L, 1L); raton("mouseReleased", p, 0L, 1L)
  raton("mousePressed", p, 1L, 2L); raton("mouseReleased", p, 0L, 2L)
  Sys.sleep(0.8)
}
escribir <- function(js_input, texto) {
  p <- centro(js_input); raton("mousePressed", p, 1L); raton("mouseReleased", p)
  ev(sprintf("var i=%s; i.value=''; i.dispatchEvent(new Event('input'))", js_input))
  if (nzchar(texto)) b$Input$insertText(text = texto)
  Sys.sleep(0.5)
}
listo <- function(t) poll_until(function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && !!document.getElementById('%s')", t, t))), timeout_s = 30)
estado <- function(t) ev(sprintf("HDT.estado('%s')", t))
vis <- function(t) unlist(estado(t)$visibles)
fila <- function(t, id, sel = "") sprintf("HDT.fila('%s', '%s')%s", t, id, sel)
boton <- function(t, id, accion) fila(t, id, sprintf(".querySelector('td.hdt-acc button[data-accion=%s]')", accion))
titulos <- function(t) unlist(ev(sprintf("Array.from(document.querySelectorAll('#%s thead th')).filter(function(th){ return th.dataset.col != null; }).map(function(th){ return th.firstChild.textContent; })", t)))
texto_fila <- function(t, id) ev(sprintf("%s.textContent", fila(t, id)))
celdas_fila <- function(t, id) ev(js_celdas(fila(t, id)))   # T170: the cells apart, " | " between them
registro <- function() strsplit(ev("document.getElementById('registro').textContent") %||% "", "\n")[[1]]
aviso <- function() ev("Array.from(document.querySelectorAll('.shiny-notification')).map(function(n){ return n.textContent; }).join(' / ')")
detalle_abierto <- function() ev("(document.getElementById('ic-ic_detail')||{}).textContent || ''")
abrir <- function() {
  invisible(b$Page$navigate(base, wait_ = TRUE))
  poll_until(function() isTRUE(ev("!!window.Shiny && !!document.getElementById('ic-ic_body')")), timeout_s = 60)
}

ok("the Intercompany tab loads", abrir())

# ── S · Saldos por empresa y contraparte (grouped summary B) ────────────────
S <- "ic-saldos_t-hdt"
PAR_NCS <- "NCS|AP|Networks Trucking Services SA de CV|MXN"
PAR_NTS <- "NTS|AR|NETWORKS CROSSDOCKING SERVICES|MXN"
ok("S: the balances are on the engine", listo(S))
ok("S: one row per pair, keyed by company|ledger|counterpart|currency, in the factory order",
   identical(vis(S), c(PAR_NCS, PAR_NTS)))
ok("S: columns Empresa / Tipo / Contraparte / Moneda / Total / Facturas",
   identical(titulos(S), c("Empresa", "Tipo", "Contraparte", "Moneda", "Total", "Facturas")))
ok("S4/S5: Tipo is a badge; Total is money; Facturas a number",
   grepl("CxP — Pago", texto_fila(S, PAR_NCS)) && grepl("CxC — Cobro", texto_fila(S, PAR_NTS)) &&
   tiene_cifra(celdas_fila(S, PAR_NCS), monto_celda(15002.5)) && grepl("5", texto_fila(S, PAR_NCS)))   # [CAMBIA T55, f7bba3ad]
ok("S: the counter counts balances (pairs), not invoices",
   identical(trimws(ev(sprintf("document.querySelector('#%s .hdt-contador').textContent", S))), "2 saldos"))
clic(fila(S, PAR_NCS, ".children[2]")); Sys.sleep(0.6)
ok("S1: a click on a row no longer opens the detail", !nzchar(detalle_abierto()))
clic(boton(S, PAR_NCS, "detalle")); Sys.sleep(1)
ok("S1/S2: ℹ opens that pair's detail below, by its id",
   grepl("Networks Crossdocking Services \\(NCS\\)", detalle_abierto()) &&
   grepl("Networks Trucking Services SA de CV", detalle_abierto()))
doble(fila(S, PAR_NTS, ".children[2]"))
ok("S1: a double click opens the other pair",
   grepl("Networks Trucking Services \\(NTS\\)", detalle_abierto()) && grepl("CxC", detalle_abierto()))
escribir(sprintf("document.querySelector('#%s .hdt-buscar')", S), "(nts)")
ok("S3: the engine's search finds a pair", identical(vis(S), PAR_NTS))
busqueda_antes <- estado(S)$busqueda
clic("document.getElementById('otra_sesion_confirma')"); Sys.sleep(1.5)
ok("S7: another session confirms P-1 -- the table repaints and keeps its search",
   identical(estado(S)$busqueda, busqueda_antes) && identical(vis(S), PAR_NTS))
escribir(sprintf("document.querySelector('#%s .hdt-buscar')", S), "")
ok("S7: and the NCS pair no longer counts P-1 (4 invoices, 14,002.00)",
   tiene_cifra(celdas_fila(S, PAR_NCS), paste0(monto_celda(14002), " | 4")))   # [CAMBIA T55, f7bba3ad]

# ── D · the pair's invoices (line items A) ──────────────────────────────────
D <- "ic-detalle_t-hdt"
agenda <- function() { w <- grep("^escribe pagar_hoy", registro(), value = TRUE); if (length(w)) sub("^escribe \\S+ \\d+ ", "", w[length(w)]) else "" }
doc_de <- function(id) sub("^[^|]*\\|[^|]*\\|[^|]*\\|([^|]*)\\|.*$", "\\1", id)
# T170: waits for the invoice to be in the table (after a restart its data can
# still be on the way); NA when it never comes, never NULL.
id_en <- function(t, doc, espera_s = 15) {
  id <- NA_character_
  poll_until(function() { v <- tryCatch(vis(t), error = function(e) NULL); x <- v[doc_de(v) == doc]; if (length(x)) id <<- x[1]; !is.na(id) }, timeout_s = espera_s)
  id
}
id_doc <- function(doc, espera_s = 15) id_en(D, doc, espera_s)
ok("D: fixture restarted", arrancar() && abrir() && listo(S))
clic(boton(S, PAR_NCS, "detalle"))
ok("D: the NCS→NTS pair's detail is on the engine, its 5 invoices by due date",
   listo(D) && identical(doc_de(vis(D)), paste0("P-", 1:5)))
ok("D: columns Documento / Factura / Contabilización / Vencimiento / Saldo / Moneda / Vencida / Días",
   identical(titulos(D), c("Documento", "Factura", "Contabilización", "Vencimiento", "Saldo", "Moneda", "Vencida", "Días")))
ok("P2: how overdue, as a badge by the old colour cuts (40 → +30, 30 and 20 → 1–30, 0 → al día)",
   grepl("Más de 30 días", texto_fila(D, id_doc("P-1"))) && grepl("1–30 días", texto_fila(D, id_doc("P-2"))) &&
   grepl("1–30 días", texto_fila(D, id_doc("P-3"))) && grepl("Al día", texto_fila(D, id_doc("P-5"))))
ok("D: Saldo is money (3,000.50 for P-3)", tiene_cifra(celdas_fila(D, id_doc("P-3")), monto_celda(3000.5)))   # [CAMBIA T55, f7bba3ad]

# Seen in passing 4: the row's ＋ sends THAT invoice even after another
# session confirmed one above it. Confirmed ERP invoices stay, locked at 0
# (Luis, 2026-11-04): P-1 keeps its place as "Pagada", with no ＋.
clic("document.getElementById('otra_sesion_confirma')"); Sys.sleep(1.5)
ok("VP4: another session confirms P-1 -- it stays, locked at 0 as Pagada, with no ＋",
   identical(doc_de(vis(D)), paste0("P-", 1:5)) && tiene_cifra(celdas_fila(D, id_doc("P-1")), monto_celda(0)) &&   # [CAMBIA T55, f7bba3ad]
   grepl("Pagada", texto_fila(D, id_doc("P-1"))) && !isTRUE(ev(sprintf("!!%s", boton(D, id_doc("P-1"), "agregar")))))
clic(boton(D, id_doc("P-3"), "agregar")); Sys.sleep(1.2)
ok("VP4: the ＋ of P-3 sends P-3 to the Agenda, not another invoice",
   identical(agenda(), "P-3") && grepl("1 factura añadida a Agenda de Hoy", aviso()))
ok("Helper: the Agenda row carries P-3's posting date, the key that closes it when confirmed",
   any(grepl(sprintf("^fechas pagar_hoy[^ ]* .*P-3=%s", format(Sys.Date() - 40)), registro())))
p <- centro(fila(D, id_doc("P-4"), ".children[0]")); raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.3)
q <- centro(fila(D, id_doc("P-5"), ".children[0]")); raton("mouseMoved", q)
b$Input$dispatchMouseEvent(type = "mousePressed", x = q[[1]], y = q[[2]], button = "left", buttons = 1L, clickCount = 1L, modifiers = 8L)
b$Input$dispatchMouseEvent(type = "mouseReleased", x = q[[1]], y = q[[2]], button = "left", clickCount = 1L, modifiers = 8L)
Sys.sleep(0.6)
ok("D3: Mayús+clic marks P-4 and P-5", setequal(unlist(estado(D)$seleccion), c(id_doc("P-4"), id_doc("P-5"))))
clic(sprintf("document.querySelector('#%s .hdt-acciones button[data-accion=agregar_seleccion]')", D))
ok("D3: the bar's Agregar selección asks first (a batch)",
   grepl("¿Agregar 2 facturas seleccionadas a la Agenda del día?", ev(sprintf("document.querySelector('#%s .hdt-confirmar-texto').textContent", D))) &&
   identical(agenda(), "P-3"))
clic(sprintf("document.querySelector('#%s .hdt-confirmar-si')", D)); Sys.sleep(1.2)
ok("D3: confirmed, P-4 and P-5 join P-3 in the Agenda", identical(agenda(), "P-3,P-4,P-5"))
ids_agenda <- strsplit(sub("^ids \\S+ ", "", tail(grep("^ids pagar_hoy", registro(), value = TRUE), 1)), ",")[[1]]
ok("VP5: the Agenda rows' ids are UUIDs, all different (they were IC_<ini>_<doc>_<seconds>)",
   length(ids_agenda) == 3L && !anyDuplicated(ids_agenda) &&
   all(grepl("^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$", ids_agenda)))

# ── F · a failed save to the Agenda is never silent (seen in passing 1) ─────
ok("F: fixture restarted with the Agenda's save failing", arrancar(falla = "pagar_hoy") && abrir() && listo(S))
clic(boton(S, PAR_NCS, "detalle")); invisible(listo(D))
clic(boton(D, id_doc("P-2"), "agregar")); Sys.sleep(3)
ok("F: the user is told it did NOT reach the Agenda, and never reads 'añadida'",
   grepl("No se pudo enviar a Agenda", aviso()) && !grepl("añadida", aviso()))
ok("F: it was tried (and retried), and the failure is logged with the invoice",
   sum(grepl("^falla pagar_hoy", registro())) >= 1L &&
   any(grepl("^log enviar_a_agenda_ic_incompleto P-2$", registro())))


# ── M · the Mapa IC's edge on the engine ────────────────────────────────────
# The NCS -> NTS edge lists NTS's AR invoices to NCS (A-1, A-2). A-1 carries
# P-1's folio, so the send pays P-1 (the debtor's own AP invoice, 0ea8e37);
# A-2 has no AP and stays in the plan.
M <- "ic-icmap-arista_t-hdt"
id_m <- function(doc, espera_s = 15) id_en(M, doc, espera_s)   # T170: waits, as id_doc()
abrir_arista <- function() {
  clic("document.getElementById('ic-view_map_btn')"); Sys.sleep(2)
  ev("Shiny.setInputValue('ic-icmap-net_click', {nodes: [], edges: [1], nonce: Math.random()}, {priority: 'event'}); 0")
  listo(M)
}
marcar <- function(doc) {
  p <- centro(fila(M, id_m(doc), ".children[0]"))
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.5)
}
existe <- function(id) isTRUE(ev(sprintf("!!document.getElementById('%s')", id)))
envio_visible <- function() isTRUE(ev("(function(){ var w = document.getElementById('ic-icmap-send_btn_wrap');
  return !!w && getComputedStyle(w).display !== 'none'; })()"))
plan_texto <- function() ev("(document.getElementById('ic-icmap-payment_plan_ui')||{}).textContent || ''")
errores_app <- function() { l <- c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
                            l[grepl("Warning: Error in|Execution halted", l)] }

ok("M: fixture restarted (with the permission)", arrancar() && abrir() && listo(S))
ok("M: the edge's invoices are on the engine, by invoice id, by due date (A-1, A-2)",
   abrir_arista() && identical(doc_de(vis(M)), c("A-1", "A-2")))
ok("M: columns Documento / Factura / Contabilización / Vencimiento / Saldo / Moneda / Vencida / Días",
   identical(titulos(M), c("Documento", "Factura", "Contabilización", "Vencimiento", "Saldo", "Moneda", "Vencida", "Días")))
ok("M: Saldo is money and Días a badge by the same cuts (2,500.00 for A-1, 1–30 días)",
   tiene_cifra(celdas_fila(M, id_m("A-1")), monto_celda(2500)) && grepl("1–30 días", texto_fila(M, id_m("A-1"))))   # [CAMBIA T55, f7bba3ad]
ok("M: with the permission, Agregar al plan is there; Enviar waits for a plan",
   existe("ic-icmap-add_to_plan") && !envio_visible())

marcar("A-1")
ok("M: a click marks A-1, by its id", identical(unlist(estado(M)$seleccion), id_m("A-1")))
clic("document.getElementById('ic-icmap-add_to_plan')"); Sys.sleep(1)
ok("M: Agregar al plan takes the marked invoice (A-1), and Enviar shows", grepl("A-1", plan_texto()) && envio_visible())
clic("document.getElementById('ic-icmap-send_to_agenda')"); Sys.sleep(1.5)
ok("M: Enviar pays the debtor's AP invoice found by folio (P-1), as 0ea8e37 does, with its posting date",
   any(grepl("^escribe pagar_hoy[^ ]* 1 P-1$", registro())) && !any(grepl("^permiso ", registro())) &&
   any(grepl(sprintf("^fechas pagar_hoy[^ ]* P-1=%s$", format(Sys.Date() - 40)), registro())))

# Two sessions: the user marks A-2; another session collects A-1, which the
# edge keeps locked at 0 (an ERP invoice is never removed from a view). The
# mark stays on A-2 (by id) and Agregar al plan takes A-2.
marcar("A-2")
clic("document.getElementById('otra_sesion_cobra')"); Sys.sleep(1.5)
ok("M (two sessions): another session collects A-1 -- it stays at 0 as Pagada, and A-2 stays marked",
   identical(doc_de(vis(M)), c("A-1", "A-2")) && tiene_cifra(celdas_fila(M, id_m("A-1")), monto_celda(0)) &&   # [CAMBIA T55, f7bba3ad]
   grepl("Pagada", texto_fila(M, id_m("A-1"))) && identical(unlist(estado(M)$seleccion), id_m("A-2")))
clic("document.getElementById('ic-icmap-add_to_plan')"); Sys.sleep(1)
ok("M (two sessions): Agregar al plan takes A-2, the invoice the user marked",
   grepl("A-2", plan_texto()) && !grepl("A-1", plan_texto()))
ok("M: no error in the app's output", !length(errores_app()))

# ── M0 · the Mapa at a cold start, before any snapshot ──────────────────────
ok("M0: fixture restarted with no SAP snapshot (sap_data() is NULL)", arrancar(vacio = TRUE) && abrir())
clic("document.getElementById('ic-view_map_btn')"); Sys.sleep(2)
ev("Shiny.setInputValue('ic-icmap-net_click', {nodes: [], edges: [1], nonce: Math.random()}, {priority: 'event'}); 0"); Sys.sleep(1.5)
ok("M0: the session is alive and nothing failed: the edge table's datos() is empty, never an error",
   isTRUE(ev("Shiny.shinyapp.isConnected()")) && !length(errores_app()))
# Snapshots loaded but no IC invoice (a client without an IC registry): the
# balances came as a tibble with no columns and sorting it closed the session.
ok("M0: fixture restarted with snapshots but no intercompany invoice", arrancar(sin_ic = TRUE) && abrir())
Sys.sleep(3)
ok("M0: the session is alive and nothing failed (balances and edge empty, never an error)",
   isTRUE(ev("Shiny.shinyapp.isConnected()")) && !length(errores_app()))

# ── P · sending to the Agenda needs can_register_payments ───────────────────
ok("P: fixture restarted without can_register_payments", arrancar(sin_permiso = TRUE) && abrir() && listo(S))
clic(boton(S, PAR_NCS, "detalle")); invisible(listo(D))
clic(boton(D, id_doc("P-2"), "agregar")); Sys.sleep(1.2)
ok("P: the ＋ asks for the permission, says no, and nothing reaches the Agenda",
   any(grepl("^permiso can_register_payments no$", registro())) && grepl("No tienes permiso", aviso()) &&
   !any(grepl("^escribe pagar_hoy", registro())) && !grepl("añadida", aviso()))
ok("P: in the Mapa the edge's invoices are there to read, without Agregar al plan",
   abrir_arista() && identical(doc_de(vis(M)), c("A-1", "A-2")) && !existe("ic-icmap-add_to_plan"))
# The server still checks: a plan forced through the inputs is never sent.
marcar("A-1")
ev("Shiny.setInputValue('ic-icmap-add_to_plan', 1, {priority: 'event'}); 0"); Sys.sleep(1)
ok("P: even with a plan, Enviar a Agenda stays hidden", grepl("A-1", plan_texto()) && !envio_visible())
negados <- sum(grepl("^permiso can_register_payments no$", registro()))
ev("Shiny.setInputValue('ic-icmap-send_to_agenda', 1, {priority: 'event'}); 0"); Sys.sleep(1.5)
ok("P: and its server asks for the permission, says no, and nothing reaches the Agenda",
   sum(grepl("^permiso can_register_payments no$", registro())) == negados + 1L &&
   !any(grepl("^escribe pagar_hoy", registro())))

# ── R · T170: right after a restart, a target that is not there yet ─────────
# The run used to end here with CDP -32602. Now the click is a FAIL with its
# reason (not counted in this case, which expects it) and the run goes on.
ok("R: fixture restarted, the detail table not open yet", arrancar() && abrir())
ok("R: ev() refuses an empty JS without asking Chrome, and the session answers after it",
   inherits(tryCatch(ev(character(0)), error = function(e) e), "error") && isTRUE(ev("1 + 1 === 2")))
ok("R: the id of an invoice that is not there is NA after its wait, never NULL",
   identical(id_doc("P-2", espera_s = 2), NA_character_))
ok("R: a click on its button returns FALSE instead of ending the run, and the session is still alive",
   identical(clic(boton(D, id_doc("P-2", espera_s = 2), "agregar"), contar = FALSE), FALSE) &&
     isTRUE(ev("Shiny.shinyapp.isConnected()")))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
