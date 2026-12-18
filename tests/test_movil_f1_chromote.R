# =============================================================================
# tests/test_movil_f1_chromote.R  (VERSIÓN MÓVIL F1) -- NEEDS THE CHROME TURN
# The table engine on a phone: its own zoom (--hdt-zoom: − % +, pinch, double
# tap on the header), the first column fixed, the box almost the screen's
# height -- and, on a laptop, NOTHING changes.
# The fixture is tests/helpers/pasivos_tabla_fixture_app.R (the real Pasivos
# table, 60+ columns, fake shared, no S3).
#   A. Laptop (1293x632 and 1772x866): the table's boxes and styles with
#      THIS www/ are identical to those with the base's www/ (MOVIL_BASE_WWW,
#      default C:/Temp/base_d518d675/www); no zoom node, no --hdt-zoom.
#   B. Phone (390x844, mobile, touch): the checks below; the same checks
#      against the base's www/ are printed (they must fail there).
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f1_chromote.R
# =============================================================================
cat("=== test_movil_f1_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
BASE_RAIZ <- Sys.getenv("MOVIL_BASE_RAIZ", "C:/Temp/base_d518d675")   # the fixture serves getwd()/www: the base runs from its own checkout
T <- "pt-tabla-hdt"
app <- NULL; b <- NULL

arrancar <- function(raiz, puerto) {
  if (!is.null(app)) { stop_bg_app(app); app <<- NULL }
  app <<- tryCatch(start_bg_app(sprintf('setwd("%s"); source("tests/helpers/pasivos_tabla_fixture_app.R")$value', raiz),
                                puerto, timeout_s = 120, www = file.path(raiz, "www")), error = function(e) { message(conditionMessage(e)); NULL })
  !is.null(app)
}
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pantalla <- function(w, h, movil = FALSE) {
  invisible(b$Emulation$setDeviceMetricsOverride(width = w, height = h, deviceScaleFactor = if (movil) 3 else 1, mobile = movil))
  invisible(b$Emulation$setTouchEmulationEnabled(enabled = movil, maxTouchPoints = if (movil) 5L else 1L))
}
abrir <- function(puerto) {
  b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE)
  r <- poll_until(function() isTRUE(ev(sprintf("!!window.HDT && !!HDT.estado('%s') && HDT.estado('%s').visibles.length > 0", T, T))),
                  timeout_s = 60)
  Sys.sleep(1)
  r
}
# Every element of the table: its box and the styles that make its size.
FOTO_JS <- sprintf("(function(){ var r = document.getElementById('%s'); if (!r) return null;
  var out = [], els = [r].concat(Array.from(r.querySelectorAll('*')));
  els.forEach(function (e) { var b = e.getBoundingClientRect(), s = getComputedStyle(e);
    out.push([e.tagName, e.className && e.className.baseVal == null ? e.className : '', Math.round(b.x), Math.round(b.y),
              Math.round(b.width), Math.round(b.height), s.fontSize, s.padding, s.position, s.display, s.left, s.touchAction].join('|')); });
  return { n: out.length, filas: out, zoom: r.style.getPropertyValue('--hdt-zoom'), nodoZoom: !!r.querySelector('.hdt-zoom') }; })()", T)

# What a phone must show. Returns a named list of TRUE/FALSE (and numbers).
MOVIL_JS <- sprintf("(async function(){
  var T = '%s', r = document.getElementById(T), sc = r.querySelector('.hdt-scroll'), tb = r.querySelector('table.hdt-tabla');
  var cuadro = function () { return new Promise(function (ok) { requestAnimationFrame(function () { requestAnimationFrame(ok); }); }); };
  var o = {};
  var enviados = 0;
  var s0 = Shiny.shinyapp.$sendMsg; Shiny.shinyapp.$sendMsg = function (m) { enviados++; return s0.apply(this, arguments); };
  var bz = r.querySelectorAll('.hdt-zoom .hdt-btn');
  o.botones = bz.length;
  o.botones44 = Array.from(bz).every(function (x) { var q = x.getBoundingClientRect(); return q.height >= 44 && q.width >= 44; });
  o.pct0 = bz.length ? bz[1].textContent : '';
  o.letra0 = parseFloat(getComputedStyle(tb).fontSize);
  var th0 = r.querySelector('thead th:not(.hdt-cb)');
  o.fija = !!th0 && th0.classList.contains('hdt-fija') && getComputedStyle(th0).position === 'sticky';
  sc.scrollLeft = 600; await cuadro();
  var td0 = r.querySelector('tbody tr td.hdt-fija');
  o.fijaQueda = !!td0 && Math.abs(td0.getBoundingClientRect().left - sc.getBoundingClientRect().left) <= 2;
  sc.scrollLeft = 0;
  o.alto = Math.round(sc.getBoundingClientRect().height); o.altoTabla = Math.round(tb.getBoundingClientRect().height);
  o.altoVentana = window.innerHeight;
  o.cajaGrande = o.alto >= Math.min(o.altoTabla, 0.85 * window.innerHeight) - 2;
  o.touch = getComputedStyle(sc).touchAction;
  // minus and plus: six fast touches, each one painted at once
  var t0 = performance.now(), maxi = 0;
  for (var k = 0; k < 3; k++) { var a = performance.now(); bz[2].click(); maxi = Math.max(maxi, performance.now() - a); }
  o.letraMas = parseFloat(getComputedStyle(tb).fontSize);
  for (k = 0; k < 3; k++) { a = performance.now(); bz[0].click(); maxi = Math.max(maxi, performance.now() - a); }
  o.letraVuelta = parseFloat(getComputedStyle(tb).fontSize);
  o.msMax = Math.round(maxi); o.pctVuelta = bz[1].textContent;
  // Pinch: two fingers from 100 to 200 px apart on the table
  function toque(id, x, y) { return new Touch({ identifier: id, target: sc, clientX: x, clientY: y }); }
  var q = sc.getBoundingClientRect(), cx = q.left + q.width / 2, cy = q.top + Math.min(q.height / 2, 120);
  var z0 = parseFloat(r.style.getPropertyValue('--hdt-zoom')) || 1;
  var t1 = [toque(1, cx - 50, cy), toque(2, cx + 50, cy)];
  sc.dispatchEvent(new TouchEvent('touchstart', { touches: t1, targetTouches: t1, changedTouches: t1, bubbles: true }));
  var t2 = [toque(1, cx - 100, cy), toque(2, cx + 100, cy)];
  sc.dispatchEvent(new TouchEvent('touchmove', { touches: t2, targetTouches: t2, changedTouches: t2, bubbles: true }));
  await cuadro();
  sc.dispatchEvent(new TouchEvent('touchend', { touches: [], targetTouches: [], changedTouches: t2, bubbles: true }));
  await cuadro();
  o.zoomPinza = parseFloat(r.style.getPropertyValue('--hdt-zoom'));
  o.pinzaDoble = Math.abs(o.zoomPinza - Math.min(2.5, z0 * 2)) < 0.02;
  o.guardado = Object.keys(localStorage).filter(function (k) { return k.indexOf('hdt.zoom.') === 0; }).map(function (k) { return localStorage.getItem(k); })[0] || null;
  // Double tap on the header: the whole table fits the width
  var th = r.querySelector('thead th:not(.hdt-cb)'), w = th.getBoundingClientRect();
  var flecha0 = Array.from(r.querySelectorAll('thead th')).map(function (x) { return x.textContent; }).join('|');
  for (k = 0; k < 2; k++) {
    var tt = [new Touch({ identifier: 9, target: th, clientX: w.left + 10, clientY: w.top + 5 })];
    th.dispatchEvent(new TouchEvent('touchstart', { touches: tt, targetTouches: tt, changedTouches: tt, bubbles: true }));
    th.dispatchEvent(new TouchEvent('touchend', { touches: [], targetTouches: [], changedTouches: tt, bubbles: true, cancelable: true }));
  }
  await cuadro(); await cuadro();
  o.zoomDoble = parseFloat(r.style.getPropertyValue('--hdt-zoom'));
  o.cabeAncho = tb.scrollWidth <= sc.clientWidth + 2;
  o.ordenIgual = Array.from(r.querySelectorAll('thead th')).map(function (x) { return x.textContent; }).join('|') === flecha0;
  await new Promise(function (ok) { setTimeout(ok, 400); });
  th = r.querySelector('thead th:not(.hdt-cb)'); w = th.getBoundingClientRect();
  for (k = 0; k < 2; k++) {
    var tu = [new Touch({ identifier: 9, target: th, clientX: w.left + 10, clientY: w.top + 5 })];
    th.dispatchEvent(new TouchEvent('touchstart', { touches: tu, targetTouches: tu, changedTouches: tu, bubbles: true }));
    th.dispatchEvent(new TouchEvent('touchend', { touches: [], targetTouches: [], changedTouches: tu, bubbles: true, cancelable: true }));
  }
  await cuadro(); await cuadro();
  o.zoomRegreso = parseFloat(r.style.getPropertyValue('--hdt-zoom'));
  o.enviados = enviados;
  Shiny.shinyapp.$sendMsg = s0;
  return o; })()", T)

revisar_movil <- function(etq, m, contar = TRUE) {
  f <- if (contar) ok else function(label, expr) { cat(sprintf("   (%s) %s: %s\n", etq, label, if (isTRUE(tryCatch(expr, error = function(e) FALSE))) "sí" else "no")) }
  f(sprintf("[%s] the bar has − %% + (3 buttons, 44 px), at \"100 %%\"", etq), m$botones == 3L && isTRUE(m$botones44) && identical(m$pct0, "100 %"))
  f(sprintf("[%s] the table's text is 16 px at 100 %%", etq), isTRUE(abs(m$letra0 - 16) < 0.5))
  f(sprintf("[%s] the first column is fixed (sticky) and stays at the left when scrolled", etq), isTRUE(m$fija) && isTRUE(m$fijaQueda))
  f(sprintf("[%s] the box is the table's height or 85 %% of the screen (%s px of %s; table %s)", etq, m$alto, m$altoVentana, m$altoTabla), isTRUE(m$cajaGrande))
  f(sprintf("[%s] two fingers are the table's (touch-action: %s)", etq, m$touch), identical(m$touch, "pan-x pan-y"))
  f(sprintf("[%s] + three times: the text grows (%s px, 200 %%); − three times: back to 100 %% (%s px, \"%s\")", etq, m$letraMas, m$letraVuelta, m$pctVuelta),
    isTRUE(abs(m$letraMas - 2 * m$letra0) < 0.5) && isTRUE(abs(m$letraVuelta - m$letra0) < 0.5) && identical(m$pctVuelta, "100 %"))
  f(sprintf("[%s] each touch of − / + takes < 50 ms (max %s ms)", etq, m$msMax), isTRUE(m$msMax < 50))
  f(sprintf("[%s] pinch 100 → 200 px doubles the zoom (%s) and remembers it (%s)", etq, m$zoomPinza, m$guardado %||% "-"),
    isTRUE(m$pinzaDoble) && !is.null(m$guardado))
  f(sprintf("[%s] double tap on the header: the table fits the width, or the smallest zoom when it can't (zoom %s, cabe %s), the order untouched", etq, m$zoomDoble, m$cabeAncho),
    (isTRUE(m$cabeAncho) || isTRUE(m$zoomDoble <= 0.501)) && isTRUE(m$zoomDoble < 1) && isTRUE(m$ordenIgual))
  f(sprintf("[%s] a second double tap goes back to 100 %% (zoom %s)", etq, m$zoomRegreso), isTRUE(abs(m$zoomRegreso - 1) < 0.01))
  f(sprintf("[%s] nothing went to the server while zooming (%s messages)", etq, m$enviados), identical(as.integer(m$enviados), 0L))
}

tryCatch({
  # ── A. Laptop: identical with the base's www/ ─────────────────────────────
  ok("the base checkout exists, at d518d675, with the fixture", file.exists(file.path(BASE_RAIZ, "tests/helpers/pasivos_tabla_fixture_app.R")) &&
       identical(substr(system2("git", c("-C", BASE_RAIZ, "rev-parse", "HEAD"), stdout = TRUE), 1, 8), "d518d675"))
  fotos <- list()
  for (lado in c("base", "rama")) {
    if (!ok(sprintf("fixture app started (%s www)", lado), arrancar(if (lado == "base") BASE_RAIZ else repo,
                                                                    if (lado == "base") 38711L else 38712L))) next
    if (is.null(b)) b <- new_chromote_session()
    for (tam in list(c(1293L, 632L), c(1772L, 866L))) {
      pantalla(tam[1], tam[2])
      k <- sprintf("%s_%dx%d", lado, tam[1], tam[2])
      ok(sprintf("[%s] the table has rows", k), abrir(if (lado == "base") 38711L else 38712L))
      ev("try { localStorage.clear(); } catch (e) {} true")
      fotos[[k]] <- ev(FOTO_JS)
    }
  }
  for (tam in c("1293x632", "1772x866")) {
    a <- fotos[[paste0("base_", tam)]]; r <- fotos[[paste0("rama_", tam)]]
    dif <- if (!is.null(a) && !is.null(r)) which(unlist(a$filas) != unlist(r$filas)[seq_along(a$filas)]) else integer()
    ok(sprintf("[laptop %s] the same %s elements, every box and style identical to the base (%d differ)", tam, a$n %||% "?", length(dif)),
       !is.null(a) && !is.null(r) && a$n > 50 && identical(a$n, r$n) && identical(a$filas, r$filas))
    if (length(dif)) cat("      | first differences:\n", paste0("      |   ", head(unlist(a$filas)[dif], 3), "\n      |   → ", head(unlist(r$filas)[dif], 3), "\n"))
    ok(sprintf("[laptop %s] no zoom node and no --hdt-zoom", tam), !is.null(r) && !isTRUE(r$nodoZoom) && !nzchar(r$zoom %||% ""))
  }

  # ── B. Phone: the branch passes, the base is printed ──────────────────────
  for (lado in c("base", "rama")) {
    puerto <- if (lado == "base") 38713L else 38714L
    if (!arrancar(if (lado == "base") BASE_RAIZ else repo, puerto)) { ok(sprintf("fixture app started (%s, phone)", lado), FALSE); next }
    pantalla(390L, 844L, movil = TRUE)
    if (!ok(sprintf("[%s phone] the table has rows", lado), abrir(puerto))) next
    ev("try { localStorage.clear(); } catch (e) {} true"); abrir(puerto)
    m <- tryCatch(ev(MOVIL_JS), error = function(e) { message("  ", conditionMessage(e)); list() })
    if (lado == "base") { cat("  The base on a phone (must be «no»):\n"); revisar_movil("base", m, contar = FALSE) }
    else revisar_movil("phone", m)
  }
}, error = function(e) { cat(" ERROR:", conditionMessage(e), "\n"); .fail <<- .fail + 1L },
finally = {
  try(if (!is.null(b)) b$close(), silent = TRUE)
  try(stop_bg_app(app), silent = TRUE)
})
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
