# =============================================================================
# tests/test_t138_notif_usuarios_chromote.R
# T138 F3 in a real headless Chrome at Luis's screen (1293 x 632), over
# tests/helpers/tiers_fixture_app.R as the client's Dev: Usuarios -> edit
# ana (Admin). The new Notificaciones row is in the Panorama group, checked
# (deduced from the weekly email, on for Admin), with its "Igual que el
# correo semanal" badge, and nothing in the editor overflows sideways.
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t138_notif_usuarios_chromote.R
# =============================================================================
cat("=== test_t138_notif_usuarios_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 38997L
CAPTURAS <- Sys.getenv("T138_CAPTURAS", "")
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(f, s = 15) poll_until(function() isTRUE(tryCatch(f(), error = function(e) FALSE)), timeout_s = s)
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved" && !botones) "none" else "left",
                             buttons = botones, clickCount = 1L)
clic <- function(js_el) {
  p <- ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
    var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.4)
}
captura <- function(n) if (nzchar(CAPTURAS)) { dir.create(CAPTURAS, showWarnings = FALSE, recursive = TRUE); b$screenshot(file.path(CAPTURAS, n), show = FALSE) }
tabla <- "tiers-usuarios-tabla-hdt"
vis <- function() unlist(ev(sprintf("(HDT.estado('%s') || {}).visibles", tabla)))

app <- tryCatch(start_bg_app(sprintf('Sys.setenv(TIERS_ROL = "dev"); setwd("%s"); source("tests/helpers/tiers_fixture_app.R")$value', repo),
                             PORT, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
ok("0 la fixture de Usuarios arranca como el Dev del cliente", !is.null(app) && {
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d/", PORT), wait_ = TRUE))
  espera(function() isTRUE(ev("!!document.querySelector('a[data-value=\"usuarios\"]')")), 60)
})
sel <- "document.querySelector('a[data-value=\"usuarios\"]')"
clic(sel); if (!espera(function() isTRUE(ev(sprintf("%s.classList.contains('active')", sel))), 3)) ev(sprintf("%s.click()", sel))
ok("1 la tabla de Usuarios trae a ana", espera(function() "ana" %in% vis(), 30))
clic(sprintf("HDT.fila('%s', 'ana').querySelector('button[data-accion=\"editar\"]')", tabla))
editor <- "document.getElementById('tiers-perm_editor_ui')"
ok("2 el editor de ana abre con el renglón de Notificaciones",
   espera(function() isTRUE(ev(sprintf("!!document.getElementById('tiers-perm_can_receive_notifications') && %s.textContent.indexOf('ana') >= 0", editor))), 20))
Sys.sleep(0.6)
ok("3 la casilla está marcada (deducida: Admin recibe el correo semanal)",
   isTRUE(ev("document.getElementById('tiers-perm_can_receive_notifications').checked")))
ok("4 dice su nombre y la insignia «Igual que el correo semanal»",
   isTRUE(ev(sprintf("(function(){ var t = %s.textContent; return t.indexOf('Recibir Notificaciones por correo') >= 0 && t.indexOf('Igual que el correo semanal') >= 0; })()", editor))))
ev("document.getElementById('tiers-perm_can_receive_notifications').scrollIntoView({block:'center', behavior:'instant'}); 0")
Sys.sleep(0.4); captura("t138_notif_usuarios.png")
ok("5 el editor no se desborda a lo ancho y la página tampoco",
   isTRUE(ev(sprintf("(function(){ var e = %s; return e.scrollWidth <= e.clientWidth + 1 &&
     document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1; })()", editor))))
ok("6 la insignia se ve completa dentro de la ventana (ni cortada ni recortada)",
   isTRUE(ev(sprintf("(function(){ var e = %s, i = Array.from(e.querySelectorAll('span')).find(function(s){ return s.textContent.trim() === 'Igual que el correo semanal'; });
     if (!i) return false; var r = i.getBoundingClientRect();
     return r.width > 0 && r.right <= window.innerWidth + 1 && i.scrollWidth <= i.clientWidth + 1; })()", editor))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
