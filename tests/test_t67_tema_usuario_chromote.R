# =============================================================================
# tests/test_t67_tema_usuario_chromote.R
# TEMA 6-7 (b) in the real app at 1293 x 632 (tests/helpers/arranque_app.R:
# dev bucket, and NOTHING is written -- its write functions are no-ops):
#   1  the client user signs in; in the ☰ panel's foot, under the name, the
#      «Mi tema» selector: one line, inside the window, reachable where it is
#      drawn, with no id or name (Shiny never binds it);
#   2  its options: «Como mi empresa (X)», Clásico and Marca, the first chosen;
#   3  choosing Marca paints the page Marca at once (attribute and tokens), no
#      "not saved" notice; the selector is drawn again with Marca;
#   4  «Como mi empresa» goes back to the client's theme; the page sent
#      mi_tema only for the two choices;
#   5  HopDesk staff (the test staff account read as principal in this
#      process, ARR_FORZAR_NIVEL, so it may jump) has «Mi tema» at home;
#      jumping into the client there is none and the theme is the client's.
# Screenshots to T67T_SALIDA.
# Run it with the cwd in a checkout that has dev's .Renviron (the main one) and
# the test users in the environment; T67T_RAIZ = the checkout to test:
#   T67T_RAIZ=C:/temp/t67 [T67T_SALIDA=<folder>] \
#   Rscript --vanilla C:/temp/t67/tests/test_t67_tema_usuario_chromote.R
# =============================================================================
cat("=== test_t67_tema_usuario_chromote ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source(file.path(Sys.getenv("T67T_RAIZ", "."), "tests/helpers/credenciales_prueba.R")); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)

usuarios <- list(
  prueba  = c(user = Sys.getenv("HOPDESK_TEST_USER"),         pass = Sys.getenv("HOPDESK_TEST_PASS")),
  cliente = c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS")))
if (!all(nzchar(unlist(usuarios)))) { cat("SKIP: faltan las credenciales de prueba.\n     Esta prueba NO paso: no se corrio.\n"); quit(status = 2L) }
RAIZ <- normalizePath(Sys.getenv("T67T_RAIZ", "."), winslash = "/")
ENV_DIR <- normalizePath(".", winslash = "/")   # where dev's .Renviron is
SALIDA <- Sys.getenv("T67T_SALIDA", file.path(tempdir(), "t67_tema_usuario"))
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
LIMITE <- as.numeric(Sys.getenv("ARR_LIMITE", "300"))
MARINO <- "#13213A"; AZUL <- "#0A58CA"   # Marca's and Clásico's primario (R/tema_registro.R)

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source(file.path(RAIZ, "tests/helpers/live_app_harness.R"))
PORT <- 39067L
app <- NULL; pes <- list()
guardar_log <- function() if (!is.null(app)) tryCatch({
  x <- readLines(app$proc$get_error_file(), warn = FALSE, encoding = "UTF-8")
  quien <- tolower(unlist(lapply(usuarios, `[[`, "user")))
  x <- x[grepl("TEMA|preferencias|escritura omitida|S3_WRITE|Error|error|WARN", x) &
         !Reduce(`|`, lapply(quien, function(u) grepl(u, tolower(x), fixed = TRUE)))]
  writeLines(x, file.path(SALIDA, "app_log.txt"), useBytes = TRUE)
}, error = function(e) message("  (log: ", conditionMessage(e), ")"))
cerrar_todo <- function() {
  guardar_log()
  for (k in names(pes)) try(pes[[k]]$close(), silent = TRUE)
  pes <<- list(); stop_bg_app(app); app <<- NULL
}
fin <- function() {
  cerrar_todo()
  cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
  quit(status = if (.fail > 0L) 1L else 0L)
}
options(error = function() { try(cerrar_todo(), silent = TRUE); quit(status = 1L) })

ev <- function(b, js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
TRAZA_JS <- "window.__hdTemaMsgs = [];
  document.addEventListener('DOMContentLoaded', function(){ if (window.jQuery) jQuery(document).on('shiny:message', function(e){
    var c = e.message && e.message.custom; if (c && c.hdTema) window.__hdTemaMsgs.push(c.hdTema); }); });"
tema_de  <- function(b) tryCatch(ev(b, "document.documentElement.getAttribute('data-hd-tema') || ''"), error = function(e) "?")
primario <- function(b) tryCatch(toupper(ev(b, "getComputedStyle(document.documentElement).getPropertyValue('--hd-primario').trim()")),
                                 error = function(e) "?")
mensajes <- function(b) as.integer(tryCatch(ev(b, "(window.__hdTemaMsgs || []).length"), error = function(e) 0L))
cliente_visto <- function(b) tryCatch(ev(b, "(function(){ try { return localStorage.getItem('hd-tema-cliente') || ''; } catch(e) { return ''; } })()"),
                                      error = function(e) "")
cargada <- function(b) isTRUE(tryCatch(ev(b,
  "(function(){ var f = document.getElementById('auth-user_id'), o = document.getElementById('hopdesk-loading');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') &&
            (!o || o.style.display === 'none' || o.classList.contains('hld-fadeout')); })()"), error = function(e) FALSE))
OVERLAY_FUERA <- "(function(){ var o = document.getElementById('hopdesk-loading'); if (!o || !o.isConnected) return true;
  var s = getComputedStyle(o); return s.display === 'none' || s.visibility === 'hidden' || parseFloat(s.opacity) < 0.05; })()"
OVERLAY_ESTADO <- "(function(){ var o = document.getElementById('hopdesk-loading'); if (!o) return 'no overlay';
  var s = getComputedStyle(o); return 'display=' + s.display + ' opacity=' + s.opacity + ' class=' + o.className; })()"
captura <- function(b, nombre) tryCatch({
  s <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(s$data), file.path(SALIDA, paste0(nombre, ".png")))
}, error = function(e) message("  (captura ", nombre, ": ", conditionMessage(e), ")"))
espera_tema <- function(b, valor, etiqueta, tope = 120) {
  t0 <- Sys.time()
  llego <- poll_until(function() identical(tema_de(b), valor), timeout_s = tope, interval_s = 0.5)
  cat(sprintf("      | %s: %s after %.1f s\n", etiqueta, if (llego) valor else paste("still", tema_de(b)),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  llego
}

arrancar <- function() {
  cerrar_todo()
  codigo <- sprintf(paste0('setwd("%s"); Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s", ARR_FORZAR_NIVEL = "principal", ',
                           'ARR_FORZAR_USUARIO = Sys.getenv("HOPDESK_TEST_USER")); ',
                           'source("%s/tests/helpers/arranque_app.R")$value'), ENV_DIR, RAIZ, RAIZ)
  app <<- tryCatch(start_bg_app(codigo, PORT, timeout_s = 300, www = file.path(RAIZ, "www")),
                   error = function(e) { message(conditionMessage(e)); NULL })
  !is.null(app)
}
nueva <- function(nombre) {
  try(pes[[nombre]]$close(), silent = TRUE)
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$addScriptToEvaluateOnNewDocument(source = TRAZA_JS))
  pes[[nombre]] <<- b
  b
}
entrar <- function(b, quien) {
  for (k in 1:2) if (!inherits(tryCatch(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE, timeout_ = 120),
                                        error = function(e) e), "error")) break
  if (!poll_until(function() isTRUE(tryCatch(ev(b, "!!document.getElementById('auth-user_id')"), error = function(e) FALSE)),
                  timeout_s = 120)) return(FALSE)
  Sys.sleep(1)
  u <- usuarios[[quien]]
  ev(b, sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  Sys.sleep(0.5)
  ev(b, "document.getElementById('auth-go_auth').click(); true")
  if (!poll_until(function() cargada(b), timeout_s = LIMITE, interval_s = 1)) return(FALSE)
  # The theme message comes once the client's group_config is read (Phase 2);
  # the user's own theme is read on the same tema_cargado.
  llego <- poll_until(function() mensajes(b) > 0L, timeout_s = LIMITE, interval_s = 0.5)
  # The overlay may still be on screen while it fades: wait until it is gone.
  t0 <- Sys.time()
  fuera <- poll_until(function() isTRUE(tryCatch(ev(b, OVERLAY_FUERA), error = function(e) FALSE)), timeout_s = 120, interval_s = 0.5)
  cat(sprintf("      | %s: overlay %s after %.1f s (%s)\n", quien, if (fuera) "gone" else "STILL ON SCREEN",
              as.numeric(difftime(Sys.time(), t0, units = "secs")), tryCatch(ev(b, OVERLAY_ESTADO), error = function(e) "?")))
  Sys.sleep(3)
  llego && fuera
}
saltar <- function(b, cid) {
  n0 <- mensajes(b)
  ev(b, sprintf("Shiny.setInputValue('trs-modal_ctx_select', %s, {priority: 'event'});
                 Shiny.setInputValue('trs-modal_ctx_confirm', Math.random(), {priority: 'event'}); true",
                jsonlite::toJSON(cid, auto_unbox = TRUE)))
  nzchar(cid) && poll_until(function() mensajes(b) > n0 && identical(cliente_visto(b), cid), timeout_s = LIMITE, interval_s = 1) &&
    { Sys.sleep(3); TRUE }
}
# At 1293 px the navbar collapses behind its ☰ (#hd-menu-btn, R/ui_components.R;
# Bootstrap's .navbar-toggler otherwise): open it, the name lives in its foot.
# The panel is always laid out (visibility: hidden while closed), so a size says
# nothing: open = nav.navbar.hd-menu-abierto, with the user's foot drawn.
BADGE_VISIBLE <- "(function(){ var nav = document.querySelector('nav.navbar'), n = document.querySelector('#navbar_user_badge > span');
    if (!nav || !nav.classList.contains('hd-menu-abierto') || !n) return false;
    var r = n.getBoundingClientRect(); return r.height > 0 && r.width > 0 && getComputedStyle(n).visibility === 'visible'; })()"
abrir_hamburguesa <- function(b) {
  if (isTRUE(tryCatch(ev(b, BADGE_VISIBLE), error = function(e) FALSE))) return(TRUE)
  ev(b, "(function(){ var m = document.getElementById('hd-menu-btn'); if (m && m.offsetParent !== null) { m.click(); return true; }
    var t = document.querySelector('.navbar-toggler'); if (t && t.offsetParent !== null) t.click(); return true; })()")
  poll_until(function() isTRUE(tryCatch(ev(b, BADGE_VISIBLE), error = function(e) FALSE)), timeout_s = 20, interval_s = 0.5)
}
# The «Mi tema» selector under the name: NULL when there is none. It is
# scrolled into view inside the panel first (the panel scrolls; a user does
# the same), then measured: one line, inside the window, the point at its
# centre is the selector itself (not clipped or covered), its options.
# (.hd-mi-tema: a staff visit has another select there, «Ver como».)
SELECTOR <- "document.querySelector('#navbar_user_badge .hd-mi-tema select')"
selector_info <- function(b) tryCatch(ev(b, sprintf("(function(){ var s = %s; if (!s) return null;
    s.scrollIntoView({block: 'nearest'});
    var r = s.getBoundingClientRect(), e = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2);
    var l = s.closest('label'), cs = getComputedStyle(s);
    return {etiqueta: l ? l.textContent.replace(s.textContent, '').trim() : '', alto: r.height, ancho: r.width,
            id: s.id || '', name: s.name || '',
            dentro: r.left >= 0 && r.top >= 0 && r.right <= innerWidth && r.bottom <= innerHeight,
            alcanzable: !!e && (e === s || s.contains(e)), color: cs.color, fondo: cs.backgroundColor,
            opciones: Array.from(s.options).map(function(o){ return o.textContent.trim(); }),
            valor: s.value}; })()", SELECTOR)), error = function(e) NULL)
# The badge's rows: how many distinct tops its direct children have.
filas_badge <- function(b) tryCatch(ev(b, "(function(){ var n = document.querySelector('#navbar_user_badge > span');
    if (!n) return -1; var t = {}; Array.from(n.children).forEach(function(c){ var r = c.getBoundingClientRect();
      if (r.height > 0) t[Math.round(r.top)] = 1; }); return Object.keys(t).length; })()"), error = function(e) -1)
# What a user does: pick an option (the change event runs its onchange).
elegir <- function(b, valor) isTRUE(ev(b, sprintf("(function(){ var s = %s; if (!s) return false;
    s.value = %s; s.dispatchEvent(new Event('change', {bubbles: true})); return true; })()",
    SELECTOR, jsonlite::toJSON(valor, auto_unbox = TRUE))))
avisos <- function(b) tryCatch(ev(b, "Array.from(document.querySelectorAll('.shiny-notification-content'))
    .map(function(n){ return n.textContent.trim(); }).join(' | ')"), error = function(e) "")
NO_GUARDADO <- "No se pudo guardar tu tema"
# Inputs the page sent while drawing: the selector must send none.
ENTRADAS_JS <- "window.__mi_tema = 0; jQuery(document).on('shiny:inputchanged', function(e){ if (e.name === 'mi_tema') window.__mi_tema++; }); true"

# ── Client ───────────────────────────────────────────────────────────────────
if (!ok("A the real app starts on dev (staff read as principal)", arrancar())) fin()
bc <- nueva("cliente")
if (!ok("1 the client user signs in", entrar(bc, "cliente"))) fin()
ev(bc, ENTRADAS_JS)
CID <- cliente_visto(bc); EMP <- tema_de(bc)
nombre_emp <- if (identical(EMP, "marca")) "Marca" else "Clásico"
cat(sprintf("      | client theme: %s, primario %s\n", EMP, primario(bc)))
if (ok("1 the ☰ opens with the user's foot", abrir_hamburguesa(bc))) {
  si <- selector_info(bc)
  cat(sprintf("      | selector: label «%s», %.0f×%.0f px, colour %s on %s; badge rows: %s\n",
              si$etiqueta %||% "?", si$ancho %||% NA, si$alto %||% NA, si$color %||% "?", si$fondo %||% "?", filas_badge(bc)))
  cat("      | options:", paste(unlist(si$opciones), collapse = " · "), "\n")
  ok("1 «Mi tema» under the name: one line, inside the window, reachable where it is drawn, no id or name",
     identical(si$etiqueta, "Mi tema") && isTRUE(si$alto < 34) && isTRUE(si$dentro) && isTRUE(si$alcanzable) &&
       identical(si$id, "") && identical(si$name, ""))
  ok("2 options «Como mi empresa (X)», Clásico and Marca; «Como mi empresa» selected",
     identical(unlist(si$opciones), c(sprintf("Como mi empresa (%s)", nombre_emp), "Clásico", "Marca")) && identical(si$valor, ""))
  captura(bc, "1_cliente_selector")
}
ok("3 choosing Marca paints the page Marca at once (attribute and tokens), no 'not saved' notice",
   elegir(bc, "marca") && espera_tema(bc, "marca", "after Marca") && identical(primario(bc), MARINO) &&
     { Sys.sleep(2); !grepl(NO_GUARDADO, avisos(bc), fixed = TRUE) })
ok("3 the selector is drawn again with Marca selected", abrir_hamburguesa(bc) &&
     poll_until(function() identical(selector_info(bc)$valor, "marca"), timeout_s = 20, interval_s = 0.5))
captura(bc, "3_cliente_marca")
ok("4 «Como mi empresa» goes back to the client's theme",
   elegir(bc, "") && espera_tema(bc, EMP, "after Como mi empresa") && { Sys.sleep(2); !grepl(NO_GUARDADO, avisos(bc), fixed = TRUE) })
n_env <- as.integer(tryCatch(ev(bc, "window.__mi_tema"), error = function(e) -1L))
ok("4 the page sent mi_tema only for the two choices (drawing the selector sends nothing)", identical(n_env, 2L))
cat(sprintf("      | mi_tema sent %s time(s)\n", n_env))
captura(bc, "4_cliente_empresa")
try(bc$close(), silent = TRUE); pes$cliente <- NULL

# ── Staff ────────────────────────────────────────────────────────────────────
bs <- nueva("staff")
if (ok("5 staff signs in", entrar(bs, "prueba"))) {
  CASA <- cliente_visto(bs)
  ok("5 staff at home has «Mi tema»", abrir_hamburguesa(bs) && identical(selector_info(bs)$etiqueta, "Mi tema"))
  cat(sprintf("      | staff at home: badge rows %s\n", filas_badge(bs)))
  captura(bs, "5_staff_casa")
  if (ok("5 staff jumps into the client", nzchar(CID) && saltar(bs, CID))) {
    abrir_hamburguesa(bs)
    sin_selector <- poll_until(function() is.null(selector_info(bs)), timeout_s = 30, interval_s = 0.5)
    cat(sprintf("      | staff visiting: selector %s, theme %s (client's %s)\n",
                if (sin_selector) "gone" else "STILL THERE", tema_de(bs), EMP))
    ok("5 visiting: no «Mi tema» (the name is still there) and the theme is the client's",
       sin_selector && identical(tema_de(bs), EMP) &&
         isTRUE(ev(bs, "(function(){ var n = document.getElementById('navbar_user_badge'); return !!n && n.textContent.trim().length > 0; })()")))
    cat(sprintf("      | staff visiting: badge rows %s\n", filas_badge(bs)))
    captura(bs, "5_staff_visita")
  }
}
fin()
