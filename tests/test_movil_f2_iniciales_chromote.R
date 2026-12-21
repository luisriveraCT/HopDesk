# =============================================================================
# tests/test_movil_f2_iniciales_chromote.R  (MÓVIL F2 punto 3) -- NEEDS THE CHROME TURN
# The REAL app (tests/helpers/arranque_app.R: dev, every write a no-op), as
# the dev test client. Bancos -> Libro de Banco, every account:
#   - on a phone (390x844) the Empresa column shows each company's initials
#     (shared$company_map()), never the full name, and touching a cell's
#     bubble says the full name;
#   - on a laptop (1293x632) the same column shows the full names as before.
# Credentials as tests/test_movil_f2_banda_chromote.R (never printed; without
# them SKIP, exit status 2).
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_iniciales_chromote.R
# =============================================================================
cat("=== test_movil_f2_iniciales_chromote ===\n\n")
if (file.exists(".Renviron.local")) readRenviron(".Renviron.local")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
usuarios <- list(
  cliente = c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS")),
  staff   = c(user = Sys.getenv("HOPDESK_TEST_USER"),         pass = Sys.getenv("HOPDESK_TEST_PASS")))
if (!all(vapply(usuarios, function(u) all(nzchar(u)), logical(1)))) {
  cat("SKIP: faltan las credenciales de prueba (cliente y staff). Esta prueba NO paso: no se corrio.\n"); quit(status = 2L)
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
BASE_RAIZ <- Sys.getenv("MOVIL_BASE_RAIZ", "C:/Temp/base_movilf2")
app <- NULL; b <- NULL

ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 60000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
pantalla <- function(w, h, movil = FALSE) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = movil, maxTouchPoints = if (movil) 5L else 1L))
}
arrancar <- function(raiz, puerto) {
  if (!is.null(app)) { try(b$close(), silent = TRUE); b <<- NULL; stop_bg_app(app); app <<- NULL }
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                        raiz, raiz), puerto, timeout_s = 400, www = file.path(raiz, "www")),
                   error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  TRUE
}
CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
  var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
  var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
entrar <- function(puerto, quien) {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE, timeout_ = 180))
  if (!poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 120)) return(FALSE)
  u <- usuarios[[quien]]
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  pausa(0.5)
  ev("document.getElementById('auth-go_auth').click(); true")
  r <- poll_until(function() isTRUE(tryCatch(ev(CARGA_JS), error = function(e) FALSE)), timeout_s = 300, interval_s = 1)
  pausa(4)
  r
}
ir <- function(v) {
  ev(sprintf("(function(){ var a = document.querySelector(\".navbar a[data-value='%s']\"); if (!a) return false;
    bootstrap.Tab.getOrCreateInstance(a).show(); return true; })()", v))
  pausa(2.5)
}

# The Empresa column of Bancos' movements: its cells' text.
EMP_JS <- "(function(){ var w = document.getElementById('bnc-libro_wrap'); if (!w) return null;
  var ths = Array.from(w.querySelectorAll('thead th')); var j = -1;
  ths.forEach(function (th, k) { if (j < 0 && /^Empresa\\b/.test(th.textContent.trim())) j = k; });
  if (j < 0) return { j: -1, celdas: [] };
  var filas = Array.from(w.querySelectorAll('tbody tr')).filter(function (tr) { return tr.children.length > j && tr.children[j].tagName === 'TD'; });
  return { j: j, celdas: filas.slice(0, 40).map(function (tr) { return tr.children[j].textContent.trim(); }) }; })()"
BURBUJA_JS <- "(function(){ var w = document.getElementById('bnc-libro_wrap'), j = %d;
  var td = Array.from(w.querySelectorAll('tbody tr')).map(function (tr) { return tr.children[j]; })
    .filter(function (td) { return td && td.tagName === 'TD' && td.textContent.trim(); })[0];
  if (!td) return null;
  var r = td.getBoundingClientRect();
  td.dispatchEvent(new MouseEvent('mousemove', { bubbles: true, clientX: r.x + 4, clientY: r.y + 4 }));
  return new Promise(function (ok) { setTimeout(function () {
    var t = document.querySelector('.hdt-tip:not([hidden]) .hdt-tip-texto');
    ok({ celda: td.textContent.trim(), burbuja: t ? t.textContent.trim() : null }); }, 900); }); })()"
libro <- function() {
  ir("BNC")
  poll_until(function() { e <- tryCatch(ev(EMP_JS), error = function(e) NULL); isTRUE(length(e$celdas) > 0) }, timeout_s = 90, interval_s = 1)
  ev(EMP_JS)
}

tryCatch({
  ok("the real app starts (this branch)", arrancar(repo, 39183L))
  # ── Phone ────────────────────────────────────────────────────────────────
  pantalla(390L, 844L, movil = TRUE)
  ok("[phone] the client signs in on a phone and the load finishes", entrar(39183L, "cliente"))
  e <- libro()
  cel <- unlist(e$celdas)
  ok(sprintf("[phone] Bancos' movements have an Empresa column with rows (%d)", length(cel)), isTRUE(e$j >= 0) && length(cel) > 0L)
  ok(sprintf("[phone] each company shows as its initials: %s", paste(head(unique(cel), 6), collapse = ", ")),
     length(cel) > 0L && all(nchar(cel) <= 6L) && !any(grepl(" ", cel, fixed = TRUE)))
  bb <- ev(sprintf(BURBUJA_JS, as.integer(e$j)))
  ok(sprintf("[phone] the bubble of «%s» says the full name: «%s»", bb$celda %||% "-", bb$burbuja %||% "-"),
     !is.null(bb$burbuja) && nchar(bb$burbuja) > nchar(bb$celda) && grepl(" ", bb$burbuja, fixed = TRUE))
  ok(sprintf("[phone] nothing wider than the screen in the table's box (%s)",
             ev("(function(){ var w = document.getElementById('bnc-libro_wrap'); return w.scrollWidth + ' of ' + w.clientWidth; })()")),
     isTRUE(ev("(function(){ var w = document.getElementById('bnc-libro_wrap'); return w.scrollWidth <= w.clientWidth + 1; })()")))
  # ── Laptop: the full names, as before ────────────────────────────────────
  pantalla(1293L, 632L)
  ok("[laptop] the client signs in and the load finishes", entrar(39183L, "cliente"))
  el <- libro()
  cl <- unlist(el$celdas)
  ok(sprintf("[laptop] the same column shows the full names: %s", paste(head(unique(cl), 3), collapse = ", ")),
     length(cl) > 0L && any(grepl(" ", cl, fixed = TRUE)))
  ok("[laptop] the session is still connected", isTRUE(ev("Shiny.shinyapp.isConnected()")))
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
