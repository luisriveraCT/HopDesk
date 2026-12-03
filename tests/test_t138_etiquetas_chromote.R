# =============================================================================
# tests/test_t138_etiquetas_chromote.R
# T138 F2 in a real headless Chrome, at Luis's screen (1293 x 632 CSS px),
# against tests/helpers/requisiciones_fixture_app.R as "jefe" (admin):
#   - the new Etiqueta column and its filter, without horizontal scroll;
#   - marking a row shows the four tag actions in the bar;
#   - "Etiqueta A" puts the red A pill on that row, "Quitar etiqueta" takes
#     it off, and neither leaves the page wider than the window.
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t138_etiquetas_chromote.R
# =============================================================================
cat("=== test_t138_etiquetas_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("REQ_CAPTURAS", "")
T <- "req-t-hdt"
app <- NULL; b <- NULL
cerrar_todo <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); b <<- NULL; app <<- NULL }
on.exit(cerrar_todo(), add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  invisible(b$screenshot(file.path(capturas, nombre), show = FALSE))
}
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1 && document.body.scrollWidth <= document.body.clientWidth + 1")
visibles <- function() unlist(ev(sprintf("(HDT.estado('%s')||{visibles:[]}).visibles", T)))
# The table fits its own box: no column pushed past the right edge.
tabla_cabe <- function() isTRUE(ev(sprintf("(function(){ var c = document.getElementById('%s'), t = c && c.querySelector('table');
  return !!t && t.getBoundingClientRect().right <= c.getBoundingClientRect().right + 1; })()", T)))
fila <- function(id, sel = "") sprintf("(function(){ var v = HDT.estado('%s').visibles; return document.querySelectorAll('#%s tbody tr:not(.hdt-esp)')[v.indexOf('%s')]%s; })()", T, T, id, sel)
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved") "none" else "left",
                             buttons = botones, clickCount = 1L)
clic <- function(js_el) { p <- centro(js_el); raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.25) }
boton_barra <- function(accion) sprintf("document.querySelector('#%s .hdt-acciones button[data-accion=%s]')", T, accion)
# The row's tag pill (A / B / C), "" without one.
celda_etiqueta <- function(id) ev(sprintf("(function(){ var r = %s; if (!r) return null;
  var s = Array.from(r.querySelectorAll('.hdt-ins')).find(function(x){ return ['A','B','C'].indexOf(x.textContent.trim()) >= 0; });
  return s ? [s.textContent.trim(), s.className] : ''; })()", fila(id)))

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(REQ_NIVEL = "admin", REQ_USUARIO = "jefe"); setwd("%s"); source("tests/helpers/requisiciones_fixture_app.R")$value', repo),
                             38995L, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
ok("0 la app de prueba arranca como jefe (admin) y pinta la lista", !is.null(app) && {
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate("http://127.0.0.1:38995", wait_ = TRUE))
  espera(function() length(visibles()) >= 4L, 90)
})
Sys.sleep(0.6); foto("t138_etiquetas_lista.png")
ok("1 la columna «Etiqueta» está en el encabezado",
   isTRUE(ev(sprintf("Array.from(document.querySelectorAll('#%s thead th')).some(function(h){ return h.textContent.trim() === 'Etiqueta'; })", T))))
ok("2 1293 x 632: sin scroll horizontal y la tabla cabe en su caja", sin_scroll_h() && tabla_cabe())
ok("3 hay filtro de Etiqueta en la barra",
   isTRUE(ev(sprintf("Array.from(document.querySelectorAll('#%s .hdt-filtro')).some(function(x){ return x.textContent.indexOf('Etiqueta') >= 0; })", T))))
# A row that is not paid (a paid one is not selectable).
id1 <- ev(sprintf("(function(){ var e = HDT.estado('%s'), f = document.querySelectorAll('#%s tbody tr:not(.hdt-esp)');
  for (var i = 0; i < e.visibles.length; i++) if (f[i] && !f[i].classList.contains('hdt-bloq') && !f[i].classList.contains('hdt-tachada')) return e.visibles[i];
  return null; })()", T, T))
ok("4 hay una fila que se puede marcar", is.character(id1) && nzchar(id1))
clic(fila(id1, ".children[1]"))
ok("5 al marcarla, la barra trae Etiqueta A, B, C y Quitar etiqueta",
   espera(function() isTRUE(ev(sprintf("['etiqueta_a','etiqueta_b','etiqueta_c','quitar_etiqueta'].every(function(a){
     var x = document.querySelector('#%s .hdt-acciones button[data-accion=' + a + ']'); return x && x.offsetParent !== null; })", T))), 10))
foto("t138_etiquetas_barra.png")
ok("6 la barra con las acciones no ensancha la página", sin_scroll_h())
clic(boton_barra("etiqueta_a"))
ok("7 «Etiqueta A» pone la pastilla A roja en esa fila",
   espera(function() { e <- celda_etiqueta(id1); length(e) == 2L && identical(e[[1]], "A") && grepl("hdt-tono-rojo", e[[2]]) }, 20))
Sys.sleep(0.4); foto("t138_etiquetas_puesta.png")
ok("8 con la pastilla puesta: sin scroll horizontal y la tabla cabe", sin_scroll_h() && tabla_cabe())
clic(fila(id1, ".children[1]"))
espera(function() isTRUE(ev(sprintf("!!(%s)", boton_barra("quitar_etiqueta")))), 10)
clic(boton_barra("quitar_etiqueta"))
ok("9 «Quitar etiqueta» la quita", espera(function() identical(celda_etiqueta(id1), ""), 20))
cerrar_todo()

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
