# =============================================================================
# tests/test_t142_formulario_chromote.R
# T142 F2: the vendor form in 3 blocks (quién / cómo se le paga /
# administración), at Luis's 1293x632 in a real headless Chrome against
# tests/helpers/proveedores_fixture_app.R (no S3; every save lands in
# #registro). Real clicks and typing:
#   - the modal fits (no sideways scroll) and Guardar is reachable;
#   - the account type decides the bank: the selector shows only for
#     "Tarjeta u otra"; the line under the account says, as it is typed,
#     whether it is a CLABE, its bank and how the file will pay it;
#   - the 0 Excel dropped is offered back with one click;
#   - the alias is capped at 15 and written in capitals;
#   - a new CLABE vendor saves the bank from its CLABE and shows "Listo para
#     pagar"; an account another vendor has is not saved;
#   - editing a vendor opens with its account and keeps it.
#
# Run from project root:  Rscript tests/test_t142_formulario_chromote.R
# =============================================================================
cat("=== test_t142_formulario_chromote ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

clabe <- function(d17) {
  d <- as.integer(strsplit(d17, "")[[1]])
  paste0(d17, (10L - sum((d * rep(c(3L, 7L, 1L), 6L)[1:17]) %% 10L) %% 10L) %% 10L)
}
nueva  <- clabe("01218000555555555")                    # BBVA, nobody's
sin0   <- sub("^0", "", clabe("00218000666666666"))      # Banamex without its leading 0 (17)
ACEROS <- "012180001111111119"                          # the fixture's ACEROS

source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 38142L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
app <- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/proveedores_fixture_app.R")$value', repo),
                             PORT, timeout_s = 90),
                error = function(e) { message(conditionMessage(e)); NULL })
ok("fixture app started", !is.null(app))
if (is.null(app)) { cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n"); quit(status = 1L) }

b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.15)
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved") "none" else "left",
                             buttons = botones, clickCount = 1L)
# Click once the element sits still (a modal fading in moves under the pointer).
clic <- function(js_el) {
  p <- centro(js_el)
  for (k in 1:20) { Sys.sleep(0.1); q <- centro(js_el); if (identical(p, q)) break; p <- q }
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p)
  Sys.sleep(0.2)
}
NS <- "prov_mod-"
el <- function(id) sprintf("document.getElementById('%s%s')", NS, id)
escribir <- function(id, texto) {
  clic(el(id))
  ev(sprintf("var i=%s; i.select(); 0", el(id)))
  b$Input$dispatchKeyEvent(type = "keyDown", key = "Delete", code = "Delete", windowsVirtualKeyCode = 46L)
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Delete", code = "Delete", windowsVirtualKeyCode = 46L)
  if (nzchar(texto)) b$Input$insertText(text = texto)
  Sys.sleep(0.2)
}
valor <- function(id) ev(sprintf("%s.value", el(id)))
# radioGroupButtons: the radio sits inside its button (BS3/4) or next to its <label for> (BS5).
tipo <- function(v) clic(sprintf("(function(){ var i = %s.querySelector('input[value=\"%s\"]');
  return i.closest('button') || document.querySelector('label[for=\"' + i.id + '\"]'); })()", el("prov_tipo_cuenta"), v))
linea <- function() ev(sprintf("(%s || {}).innerText || ''", el("prov_cuenta_info")))
visible <- function(id) isTRUE(ev(sprintf("(function(){ var e = %s; return !!e && e.offsetParent !== null; })()", el(id))))
modal <- function() ev("(document.querySelector('.modal.show') || {}).innerText || ''")
sin_modal <- function() espera(function() isTRUE(ev("!document.querySelector('.modal, .modal-backdrop')")), 10)
registro <- function() strsplit(ev("document.getElementById('registro').textContent") %||% "", "\n")[[1]]
avisos <- function() ev("Array.from(document.querySelectorAll('.shiny-notification')).map(function(n){ return n.innerText; }).join(' | ')")
CAT <- "prov_mod-catalogo-hdt"

invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
ok("the catalog loads (4 active)", espera(function() length(unlist(ev(sprintf("HDT.estado('%s').visibles", CAT)))) == 4L, 60))
invisible(ev("window.__errs = []; window.addEventListener('error', function(e) { window.__errs.push(String(e.message)); }); 0"))

# ── A new vendor ──
clic(el("cat_new"))
ok("＋ Nuevo proveedor opens the form", espera(function() visible("prov_no_cuenta")))
Sys.sleep(0.5)
ok("the form shows its 3 blocks, in order: Quién es / Cómo se le paga / Administración",
   identical(unlist(ev("Array.from(document.querySelectorAll('.modal.show .modal-body h6')).map(function(h){ return h.textContent.trim(); })")),
             c("Quién es", "Cómo se le paga", "Administración")))
med <- ev("(function(){ var d = document.querySelector('.modal.show .modal-dialog').getBoundingClientRect();
  var c = document.querySelector('.modal.show .modal-body'); var m = document.querySelector('.modal.show');
  return { izq: d.left, der: d.right, ancho: innerWidth, cuerpo: c.scrollWidth - c.clientWidth, pagina: m.scrollWidth - m.clientWidth }; })()")
cat(sprintf("  modal %.0f..%.0f of %d; body overflow %s; modal overflow %s\n", med$izq, med$der, med$ancho, med$cuerpo, med$pagina))
ok("at 1293x632 the modal fits sideways (no horizontal scroll)", med$izq >= 0 && med$der <= med$ancho && med$cuerpo <= 1 && med$pagina <= 1)
ok("Guardar can be reached (scrolling the modal) and is clickable", {
  p <- centro(el("prov_modal_save"))
  isTRUE(ev(sprintf("(function(){ var x = document.elementFromPoint(%f, %f); return !!x && !!x.closest('#%sprov_modal_save'); })()",
                    p[[1]], p[[2]], NS)))
})
ok("CLABE is the default type, and the bank selector is hidden", identical(ev(sprintf("%s.querySelector('input:checked').value", el("prov_tipo_cuenta"))), "clabe") &&
   !visible("prov_banco_wrap"))

escribir("prov_no_cuenta", nueva)
ok("a valid CLABE: the line says so with its bank, and how the file pays it (SPEI)",
   espera(function() { l <- linea(); grepl("CLABE válida", l) && grepl("012", l) && grepl("BBVA", l, ignore.case = TRUE) && grepl("SPEI", l) }))
escribir("prov_no_cuenta", sin0)
ok("17 digits that square with a leading 0: the line offers the account with its 0",
   espera(function() grepl("18 dígitos", linea()) && grepl(paste0("0", sin0), linea())))
clic(el("prov_usar_sugerida"))
ok("one click on «Usar …» puts the 18 digits in the field, and the line turns valid",
   espera(function() identical(valor("prov_no_cuenta"), paste0("0", sin0)) && grepl("CLABE válida", linea())))

tipo("otra")
ok("«Tarjeta u otra» shows the bank selector", espera(function() visible("prov_banco_wrap")))
ok("with the valid CLABE still typed, the line says it is one and to choose «CLABE (otro banco)»",
   espera(function() grepl("es una CLABE válida", linea())))
ok("Cuenta, Banco and Moneda share the row; Moneda reads in one line (T142: it wrapped at col-md-3)", {
  h <- ev(sprintf("(function(){ var w = %s.closest('div[class*=col-]'); var c = w.querySelector('.selectize-input') || %s;
                   return [c.getBoundingClientRect().height, %s.getBoundingClientRect().top, w.getBoundingClientRect().top]; })()",
                   el("prov_moneda"), el("prov_moneda"), el("prov_no_cuenta")))
  cat(sprintf("  moneda height %.0f px
", h[[1]])); h[[1]] <= 45 && abs(h[[2]] - h[[3]]) < 40 })
tipo("bb")
ok("«Cuenta BanBajío» hides it again", espera(function() !visible("prov_banco_wrap")))
escribir("prov_no_cuenta", "12345678901")
ok("an 11-digit BanBajío account: the line offers the 12 with its 0, and says traspaso BanBajío",
   espera(function() grepl("12 dígitos", linea()) && grepl("012345678901", linea()) && grepl("traspaso BanBajío", linea())))

escribir("prov_alias", "abcdefghijklmnopqrst")
ok("the alias field takes at most 15 characters and shows them in capitals",
   identical(nchar(valor("prov_alias")), 15L) &&
   identical(ev(sprintf("getComputedStyle(%s).textTransform", el("prov_alias"))), "uppercase"))

# Save a new CLABE vendor.
tipo("clabe")
escribir("prov_no_cuenta", nueva)
escribir("prov_nombre", "MATERIALES NUEVOS SA")
escribir("prov_alias", "matnuevos")
n0 <- length(registro())
clic(el("prov_modal_save"))
ok("Guardar saves it: alias in capitals, account and bank from the CLABE", espera(function() {
  r <- registro(); length(r) > n0 && any(grepl("MATERIALES NUEVOS SA@", r[(n0 + 1):length(r)], fixed = TRUE)) &&
    any(grepl(nueva, r[(n0 + 1):length(r)], fixed = TRUE)) }))
sin_modal()
ok("the catalog shows it, «012 · BBVA», «Listo para pagar»", espera(function() {
  t <- ev(sprintf("(function(){ var f = Array.from(document.querySelectorAll('#%s tbody tr')).filter(function(tr){ return /MATERIALES NUEVOS SA/.test(tr.innerText); })[0];
                  return f ? f.innerText : ''; })()", CAT))
  grepl("MATNUEVOS", t) && grepl("012 · BBVA", t) && grepl("Listo para pagar", t) }))

# An account another vendor already has is not saved.
clic(el("cat_new"))
espera(function() visible("prov_no_cuenta")); Sys.sleep(0.4)
escribir("prov_nombre", "OTRO SA"); escribir("prov_alias", "OTRO")
escribir("prov_no_cuenta", ACEROS)
n0 <- length(registro())
clic(el("prov_modal_save"))
ok("ACEROS's account is refused: «Esa cuenta ya es de ACEROS MONTERREY SA», nothing saved, the form stays open",
   espera(function() grepl("ya es de ACEROS MONTERREY SA", avisos())) && length(registro()) == n0 && visible("prov_no_cuenta"))
clic("Array.from(document.querySelectorAll('.modal.show .modal-footer button')).filter(function(b){ return /Cancelar/.test(b.textContent); })[0]")
sin_modal()

# Editing opens with the vendor's account and keeps it.
clic(sprintf("HDT.fila('%s', 'p-flet').querySelector('td.hdt-acc button[data-accion=editar]')", CAT))
ok("editing FLETES opens as CLABE with its account", espera(function() identical(valor("prov_no_cuenta"), "072180002222222224")) &&
   identical(ev(sprintf("%s.querySelector('input:checked').value", el("prov_tipo_cuenta"))), "clabe"))
ok("and its line says valid CLABE · 072", espera(function() grepl("CLABE válida", linea()) && grepl("072", linea())))
n0 <- length(registro())
clic(el("prov_modal_save"))
ok("saving it unchanged keeps the account (no 'ya es de' about itself)", espera(function() {
  r <- registro(); length(r) > n0 && any(grepl("FLETES EL GÜERO@072180002222222224", r[(n0 + 1):length(r)], fixed = TRUE)) }) &&
  !grepl("ya es de FLETES", avisos()))
if (.fail) cat("  registro:", tail(registro(), 3), "
  avisos:", avisos(), "
")
sin_modal()

ok(sprintf("no uncaught JS error along the way (%s)", paste(unlist(ev("window.__errs")), collapse = " | ")),
   !length(unlist(ev("window.__errs"))))
writeBin(jsonlite::base64_dec(b$Page$captureScreenshot()$data), Sys.getenv("T142_SHOT", file.path(tempdir(), "t142_f2.png")))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
