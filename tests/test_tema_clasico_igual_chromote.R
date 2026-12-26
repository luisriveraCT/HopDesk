# =============================================================================
# tests/test_tema_clasico_igual_chromote.R
# TEMA: under Clásico, a branch must look like master (colours within ΔE
# TEMA_DE_MAX, 2 by default; everything else exactly). For every user
# (staff and client) and every main tab, at 1293 x 632 (Luis' window), it
# reads the COMPUTED style of every visible element (colours, borders, fonts,
# radius, shadow) in the real app (tests/helpers/arranque_app.R, dev bucket,
# no writes) started from TEMA_BASE (a worktree of master) and from TEMA_RAMA
# (a worktree of the branch's commit), and compares them element by element.
# Text and numbers that change between two runs do not matter: only styles.
# A screenshot of each tab and run goes to TEMA_SALIDA.
#
# It also checks the branch puts data-hd-tema="clasico" on <html> and that
# its tokens load (--hd-primario resolves), and the sign-in page.
#
# Needs the test users (.Renviron.local of the checkout that runs it:
# HOPDESK_TEST_USER/_PASS, HOPDESK_TEST_CLIENTE_USER/_PASS) and Chrome's turn
# (rule 28). Neither root may have its own .Renviron (arranque_app.R stops).
#
#   TEMA_BASE=C:/temp/tema_base_<hash> TEMA_RAMA=C:/temp/tema_<hash> \
#   TEMA_SALIDA=<folder> Rscript --vanilla tests/test_tema_clasico_igual_chromote.R
# TEMA_USUARIOS narrows it ("prueba", "cliente").
# =============================================================================
# [CAMBIA NAVIDAD] Not a test of the season: a day outside every theme window
# (the app process inherits it), so a Marca client is Marca any day of the
# year. tests/test_tema_navidad.R covers the season; R/tema_registro.R tema_hoy().
Sys.setenv(HD_TEMA_HOY = "2026-07-01")
cat("=== test_tema_clasico_igual_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

usuarios <- list(
  prueba  = c(user = Sys.getenv("HOPDESK_TEST_USER"),         pass = Sys.getenv("HOPDESK_TEST_PASS")),
  cliente = c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS")))
quienes <- strsplit(Sys.getenv("TEMA_USUARIOS", "prueba,cliente"), ",")[[1]]
faltan <- quienes[!vapply(usuarios[quienes], function(u) all(nzchar(u)), logical(1))]
if (length(faltan)) {
  cat("SKIP: faltan las credenciales de prueba de:", paste(faltan, collapse = ", "),
      "en .Renviron.local.\n     Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}
BASE <- Sys.getenv("TEMA_BASE"); RAMA <- Sys.getenv("TEMA_RAMA", ".")
if (!nzchar(BASE) || !dir.exists(BASE)) { cat("SKIP: TEMA_BASE (worktree de master) no existe.\n"); quit(status = 2L) }
BASE <- normalizePath(BASE, winslash = "/"); RAMA <- normalizePath(RAMA, winslash = "/")
SALIDA <- Sys.getenv("TEMA_SALIDA", file.path(tempdir(), "tema_clasico"))
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
LIMITE <- as.numeric(Sys.getenv("ARR_LIMITE", "300"))
# Each tab is measured only once no visible output is still recalculating
# (2026-11-20: the dev took 30-60 s to draw Agenda de Hoy, master and
# branch alike, and a 7 s wait compared a half-drawn tab). Generous cap.
ESPERA_DATOS <- as.numeric(Sys.getenv("TEMA_ESPERA_DATOS", "180"))
RECALCULANDO_JS <- "Array.prototype.filter.call(document.querySelectorAll('.recalculating'),
  function(e){ return e.offsetParent !== null; }).length"
# Colours (tests/helpers/tema_comparar_estilos.R): the same within ΔE76
# TEMA_DE_MAX (2 by default, Coordinador 2026-11-20; 0 = strict) and alpha
# 0.01. Each colour that moved but passes is a warning, listed at the end.
source("tests/helpers/tema_comparar_estilos.R")
# TEMA 6-6 (the Coordinador, legibility): a tier badge's background goes from
# the bare tier colour (master) to that colour mixed with Clásico's encabezado
# (the branch, nivel_fondo()). That exact pair is an expected change; any
# other difference on a badge still fails.
.INSIGNIAS <- local({
  t <- new.env(); n <- new.env()
  if (file.exists(file.path(RAMA, "R/tier_registry.R"))) sys.source(file.path(RAMA, "R/tier_registry.R"), envir = n)
  if (file.exists(file.path(RAMA, "R/tema_registro.R"))) sys.source(file.path(RAMA, "R/tema_registro.R"), envir = t)
  if (!exists("nivel_fondo_hex", envir = t) || !exists("TIER_REGISTRY", envir = n)) list() else
    lapply(names(n$TIER_REGISTRY), function(x) {
      c(antes = n$nivel_color(x), despues = t$nivel_fondo_hex(n$nivel_color(x), "clasico", n$.NIVEL_MEZCLA)) })
})
# rgb(0-255) or, for a color-mix, color(srgb 0-1) as Chrome returns it.
.rgb_de <- function(v) {
  x <- suppressWarnings(as.numeric(regmatches(v, gregexpr("[0-9.]+", v))[[1]]))
  if (length(x) < 3L) return(c(NA, NA, NA))
  if (startsWith(trimws(v), "color(srgb")) round(x[1:3] * 255) else x[1:3]
}
es_insignia <- function(p, a, b) {
  if (!identical(p, "background-color") || !length(.INSIGNIAS)) return(FALSE)
  ra <- .rgb_de(a); rb <- .rgb_de(b)
  any(vapply(.INSIGNIAS, function(i) {
    ia <- as.numeric(grDevices::col2rgb(i[["antes"]])[, 1]); ib <- as.numeric(grDevices::col2rgb(i[["despues"]])[, 1])
    isTRUE(all(abs(ra - ia) <= 1)) && isTRUE(all(abs(rb - ib) <= 1)) }, logical(1)))
}
DE_MAX <- as.numeric(Sys.getenv("TEMA_DE_MAX", "2"))
if (is.na(DE_MAX) || DE_MAX < 0) stop("TEMA_DE_MAX must be a number >= 0")
AVISOS <- list()
TIEMPOS <- list()   # sign-in page timings per run (TEMA stage 4, app.R)
# A rise of the sign-in page's median paint over this many ms is a FAIL.
LOGIN_MS_MAX <- as.numeric(Sys.getenv("TEMA_LOGIN_MS_MAX", "100"))
# Views that had nothing to open on (dev data, the user's tabs): not a pass,
# not a fail -- listed at the end so they never go unnoticed (Coordinador).
NO_CUBIERTAS <- character()
no_cubierta <- function(etiqueta, quien, vista, por_que) {
  linea <- sprintf("[%s · %s] %s: %s", etiqueta, quien, vista, por_que)
  cat("      | NOT COVERED", linea, "\n")
  NO_CUBIERTAS <<- c(NO_CUBIERTAS, linea)
}
# TEMA_SOLO (T6-11, as in the Marca measurement): a short re-check of some
# views only, by prefix ("TIERS" = Usuarios and its panels). The access
# pages and the ☰ menu are always measured; every view left out is listed
# at the end, never skipped in silence. Unset = every view.
SOLO <- toupper(trimws(strsplit(Sys.getenv("TEMA_SOLO", ""), ",")[[1]]))
SOLO <- SOLO[nzchar(SOLO)]
OMITIDAS <- character()
toca <- function(v) !length(SOLO) || any(startsWith(v, SOLO))
omitida <- function(v) { OMITIDAS <<- union(OMITIDAS, v); FALSE }

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 39030L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"),
  error = function(e) FALSE))
carga_terminada <- function() dentro() && isTRUE(tryCatch(ev(
  "(function(){ var o = document.getElementById('hopdesk-loading');
     return !o || o.style.display === 'none' || o.classList.contains('hld-fadeout'); })()"), error = function(e) FALSE))

PESTANAS <- c(PAN = "Panorama", CAL = "Calendario", VEN = "Vencidos", PH = "Agenda de Hoy", BNC = "Bancos",
              IC = "Intercompany", PSV = "Pasivos", FC = "Pronósticos", RPT = "Reporte", GRUPO = "Grupo",
              REQ = "Requisiciones")
# Tabs forced open when the user's menu does not show them (TEMA 6-10).
.FORZADAS <- "REQ"
# Bootstrap's own tab show, nested tabs included (the same as the Marca
# measurement, tests/test_tema_marca_paleta_chromote.R). Defined after ev().
MOSTRAR_JS <- "function(v){
  var a = document.querySelector(\"a[data-bs-toggle='tab'][data-value='\" + v + \"'], a[data-toggle='tab'][data-value='\" + v + \"']\");
  if (!a) return false;
  var cadena = [], p = a;
  while (p) { var pane = p.closest && p.closest('.tab-pane'); if (!pane) break;
    var l = document.querySelector(\"a[data-bs-toggle='tab'][href='#\" + pane.id + \"'], a[data-bs-toggle='tab'][data-bs-target='#\" + pane.id + \"']\");
    if (!l) break; cadena.unshift(l); p = l; }
  cadena.push(a);
  cadena.forEach(function(x){ bootstrap.Tab.getOrCreateInstance(x).show(); });
  return true; }"
mostrar_pestana <- function(v) isTRUE(tryCatch(ev(sprintf("(%s)(%s)", MOSTRAR_JS, jsonlite::toJSON(v, auto_unbox = TRUE))),
                                               error = function(e) FALSE))

# CAMBIO ESPERADO (TEMA 6-10, Luis 2026-11-24: Panorama follows the chosen
# theme). These views hold .hd-marca elements, which under Clásico now take
# Clásico's roles instead of Marca's fixed values. Inside .hd-marca they may
# differ from master (debe = TRUE: they must, or the change is not there);
# outside .hd-marca they stay the same. Every other view: 0 differences.
# Once the base itself carries T6-10 (.HD_MARCA_MAPA in its tema_registro.R,
# master since 8739e70f), the "must change" views can no longer change
# against it: they are reported, not required (T6-11 Chrome run, 2026-11-27).
.BASE_CON_610 <- nzchar(BASE) && file.exists(file.path(BASE, "R/tema_registro.R")) &&
  any(grepl(".HD_MARCA_MAPA", readLines(file.path(BASE, "R/tema_registro.R"), warn = FALSE), fixed = TRUE))
.CAMBIO_ESPERADO <- list(
  PAN       = list(debe = TRUE,  motivo = "Panorama (.hd-marca.hd-panorama) in Clásico's roles"),
  REQ       = list(debe = TRUE,  motivo = "Requisiciones' folders panel (.hdreq-lado.hd-marca)"),
  REQ_NUEVA = list(debe = FALSE, motivo = "the new-request form is NOT .hd-marca (Bootstrap, every theme): only the folders panel behind it"),
  REQ_CARPETA = list(debe = TRUE, motivo = "the folder form (modal_carpeta: .hdreq-form.hd-marca)"),
  MENU      = list(debe = TRUE,  motivo = "the ☰ menu panel (R/ui_components.R adds .hd-marca)"),
  REQ_EVID  = list(debe = FALSE, motivo = "a request's detail, only if it sits inside .hd-marca"),
  REQ_COM   = list(debe = FALSE, motivo = "a request's detail, only if it sits inside .hd-marca")
)

# Every visible element: a stable key (its path of tag#id.class:nth-of-type)
# and the style properties a theme can touch.
ESTILOS_JS <- "(function(){
  var props = ['color','background-color','background-image','border-top-color','border-right-color',
    'border-bottom-color','border-left-color','border-top-width','border-top-style','font-family','font-size',
    'font-weight','font-style','border-top-left-radius','border-bottom-right-radius','box-shadow',
    'outline-color','opacity','text-decoration-color','fill','stroke'];
  function paso(e){
    var s = e.tagName.toLowerCase();
    if (e.id && !/[0-9]{4,}/.test(e.id)) s += '#' + e.id;
    var c = (typeof e.className === 'string' ? e.className : (e.getAttribute('class')||'')).trim().split(/\\s+/)
      .filter(function(x){ return x && !/active|show|open|hover|focus|selected|shiny-bound|recalculating|[0-9]{4,}/.test(x); }).sort();
    if (c.length) s += '.' + c.join('.');
    var i = 1, h = e; while ((h = h.previousElementSibling)) if (h.tagName === e.tagName) i++;
    return s + ':' + i;
  }
  function clave(e){ var p = [], n = e; for (var k = 0; n && n.nodeType === 1 && k < 6; k++, n = n.parentElement) p.unshift(paso(n)); return p.join('>'); }
  var out = {}, marca = [];
  document.querySelectorAll('body *').forEach(function(e){
    if (!(e.offsetParent !== null || getComputedStyle(e).position === 'fixed')) return;
    var r = e.getBoundingClientRect(); if (r.width === 0 || r.height === 0) return;
    // Clipped away by a 0x0 box with overflow hidden: never painted. That is
    // selectize's hidden measurer (measureString: body > div[aria-hidden] >
    // span), which copies the font of the last input it measured; after the
    // .hd-marca folder form it followed the theme (T6-10, 2026-11-26).
    for (var a = e.parentElement; a && a !== document.body; a = a.parentElement) {
      var ra = a.getBoundingClientRect();
      if ((ra.width === 0 || ra.height === 0) && getComputedStyle(a).overflow !== 'visible') return;
    }
    if (r.bottom < 0 || r.top > window.innerHeight) return;
    var s = getComputedStyle(e), v = {};
    props.forEach(function(p){ v[p] = s.getPropertyValue(p); });
    var k = clave(e);
    out[k] = v;
    if (e.closest('.hd-marca')) marca.push(k);
  });
  out['__marca__'] = marca;
  var hs = getComputedStyle(document.documentElement);
  out['__html__'] = { tema: document.documentElement.getAttribute('data-hd-tema') || '',
                      primario: hs.getPropertyValue('--hd-primario').trim(), body_bg: getComputedStyle(document.body).backgroundColor };
  return JSON.stringify(out);
})()"

# Every same-origin stylesheet and script the page asks for, with the HTTP
# status the browser got for it ("sin-registro": no Resource Timing entry).
# The buffer holds 250 entries by default: widened before every document.
AMPLIA_BUFER_JS <- "performance.setResourceTimingBufferSize(10000);"
ESTADO_RECURSOS_JS <- "(function(){
  var urls = Array.from(document.querySelectorAll('link[rel=stylesheet][href], script[src]'))
    .map(function(e){ return e.href || e.src; }).filter(function(u){ return u.indexOf(location.origin) === 0; });
  var ent = performance.getEntriesByType('resource');
  return JSON.stringify(urls.map(function(u){
    var e = ent.filter(function(x){ return x.name === u; }).pop();
    var s = !e ? 'sin-registro' : (typeof e.responseStatus === 'number' && e.responseStatus > 0 ? e.responseStatus : 'sin-estado');
    return s + ' ' + u.replace(location.origin, '');
  }));
})()"

captura <- function(nombre) tryCatch({
  s <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(s$data), file.path(SALIDA, paste0(nombre, ".png")))
}, error = function(e) message("  (captura ", nombre, ": ", conditionMessage(e), ")"))
# The same view under Marca, for a person to look at (not compared): the
# branch only, then back to Clásico before anything else is measured.
captura_marca <- function(etiqueta, nombre) if (identical(etiqueta, "rama")) {
  ev("document.documentElement.setAttribute('data-hd-tema', 'marca'); true"); Sys.sleep(1)
  captura(paste0(nombre, "_marca"))
  ev("document.documentElement.setAttribute('data-hd-tema', 'clasico'); true"); Sys.sleep(1)
}

# One run: start the app from `raiz`, sign in as `quien`, read every tab.
recorrer <- function(raiz, etiqueta, quien) {
  res <- list()
  if (!is.null(app)) { try(b$close(), silent = TRUE); b <<- NULL; stop_bg_app(app); app <<- NULL }
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                        raiz, repo), PORT, timeout_s = 300, www = file.path(raiz, "www")),
                   error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok(sprintf("[%s · %s] the real app starts on dev", etiqueta, quien), !is.null(app))) return(res)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$addScriptToEvaluateOnNewDocument(source = AMPLIA_BUFER_JS))   # before the page loads
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  if (!ok(sprintf("[%s · %s] the sign-in form shows", etiqueta, quien),
          poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)))
    return(res)
  Sys.sleep(2)
  res[["ENTRAR"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
  captura(sprintf("%s_%s_ENTRAR", etiqueta, quien))
  # TEMA stage 4 (app.R): the sign-in page must not get slower (Coordinador:
  # report a rise over ~100 ms). Five reloads; per run the median of the
  # browser's part (first contentful paint - responseEnd: what the page itself
  # costs once its HTML is in), of first contentful paint and of DOM ready.
  # Only the browser's part is checked: the total also holds the server's wait,
  # 0.1 s or ~3 s depending on whether R is still busy with the session the
  # previous load opened, on both sides alike (2026-11-24: total +2268 ms,
  # browser's part +39 ms, p = 0.27). The total is printed, never checked.
  t_fcp <- t_campo <- t_nav <- numeric()
  for (k in 1:5) {
    invisible(b$Page$reload(ignoreCache = FALSE, wait_ = TRUE))
    poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60, interval_s = 0.1)
    # The field exists before the first paint is recorded: wait for its entry.
    poll_until(function() isTRUE(tryCatch(ev("performance.getEntriesByName('first-contentful-paint').length > 0"),
                                          error = function(e) FALSE)), timeout_s = 15, interval_s = 0.1)
    m <- tryCatch(ev("(function(){ var p = performance.getEntriesByName('first-contentful-paint')[0];
      var n = performance.getEntriesByType('navigation')[0];
      return [p ? p.startTime : -1, n ? n.domContentLoadedEventEnd : -1, n ? n.responseEnd : -1]; })()"),
      error = function(e) list(-1, -1, -1))
    t_fcp <- c(t_fcp, as.numeric(m[[1]])); t_campo <- c(t_campo, as.numeric(m[[2]]))
    t_nav <- c(t_nav, if (as.numeric(m[[1]]) > 0 && as.numeric(m[[3]]) > 0) as.numeric(m[[1]]) - as.numeric(m[[3]]) else NA_real_)
  }
  TIEMPOS[[length(TIEMPOS) + 1L]] <<- data.frame(corrida = etiqueta, usuario = quien,
                                                fcp = stats::median(t_fcp), dom = stats::median(t_campo),
                                                nav = if (any(!is.na(t_nav))) stats::median(t_nav, na.rm = TRUE) else NA_real_,
                                                n_nav = sum(!is.na(t_nav)))
  cat(sprintf("      | [%s · %s] sign-in page: browser's part (FCP - responseEnd) %.0f ms (%d of 5 loads with a paint); total first contentful paint %.0f ms, DOM ready %.0f ms (median of 5)\n",
              etiqueta, quien, utils::tail(TIEMPOS, 1)[[1]]$nav, sum(!is.na(t_nav)), stats::median(t_fcp), stats::median(t_campo)))
  # TEMA stage 4 (app.R): the activation and forgot-password pages live above
  # secure_app; opened with a fake token and the blank form, nothing submitted.
  for (vp in list(c("ACT_INVALIDA", "?invite=tema-token-falso-0000"), c("OLVIDE", "?olvide=1"))) {
    invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d/%s", PORT, vp[[2]]), wait_ = TRUE))
    abre <- poll_until(function() isTRUE(tryCatch(ev("(function(){ var c = document.querySelector('.hd-activate-card');
      return !!c && c.getClientRects().length > 0 && !!c.querySelector('h5'); })()"), error = function(e) FALSE)), timeout_s = 60)
    if (ok(sprintf("[%s · %s] %s: the page opens", etiqueta, quien, vp[[1]]), abre)) {
      Sys.sleep(2)
      res[[vp[[1]]]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_%s", etiqueta, quien, vp[[1]]))
      captura_marca(etiqueta, sprintf("%s_%s_%s", etiqueta, quien, vp[[1]]))
    }
  }
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)
  Sys.sleep(1)
  captura_marca(etiqueta, sprintf("%s_%s_ENTRAR", etiqueta, quien))
  # TEMA 5b: the loading overlay (www/overlay_init.js) is built hidden on the
  # sign-in page and shown on the click. Shown here as it is (no message yet),
  # its pulse and fades frozen (the icon's opacity would differ by the
  # instant), measured, hidden again before signing in. The sign-in field
  # under it may or may not have the focus yet at that instant (it flipped
  # between runs and users): the focused element is blurred before measuring
  # and gets its focus back when the overlay hides, so ENTRAR is unchanged.
  if (isTRUE(tryCatch(ev("(function(){ var o = document.getElementById('hopdesk-loading'); if (!o) return false;
        window.__temaFoco = document.activeElement;
        if (document.activeElement && document.activeElement.blur) document.activeElement.blur();
        var c = document.createElement('style'); c.id = 'tema-carga-quieta';
        c.textContent = '#hopdesk-loading, #hopdesk-loading *, #auth-user_id, #auth-user_pwd { animation: none !important; transition: none !important; }';
        document.head.appendChild(c); o.style.display = 'flex'; return true; })()"), error = function(e) FALSE))) {
    Sys.sleep(1.5)
    # The field may take the focus after the blur above (its autofocus came
    # late in 2 of 2 runs of 2026-11-25, branch only): blur again just now.
    ev("(function(){ var a = document.activeElement; if (a && a !== document.body && a.blur) { window.__temaFoco = a; a.blur(); } return true; })()")
    Sys.sleep(0.3)
    res[["CARGA"]] <-jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
    captura(sprintf("%s_%s_CARGA", etiqueta, quien))
    captura_marca(etiqueta, sprintf("%s_%s_CARGA", etiqueta, quien))
    ev("(function(){ document.getElementById('hopdesk-loading').style.display = 'none';
        var c = document.getElementById('tema-carga-quieta'); if (c) c.remove();
        var f = window.__temaFoco; if (f && f !== document.body && f.focus) f.focus(); return true; })()")
  } else no_cubierta(etiqueta, quien, "Pantalla de carga", "no #hopdesk-loading on the sign-in page")
  u <- usuarios[[quien]]
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  Sys.sleep(0.5)
  ev("document.getElementById('auth-go_auth').click(); true")
  poll_until(carga_terminada, timeout_s = LIMITE, interval_s = 1)
  if (!ok(sprintf("[%s · %s] signed in and loaded", etiqueta, quien), carga_terminada())) return(res)
  Sys.sleep(6)
  # The status the browser itself got (Resource Timing's responseStatus), read
  # synchronously: asking the app again from R timed out while it was busy.
  # A failure to read is a FAIL with its message, never "0 resources".
  recursos <- tryCatch(unlist(jsonlite::fromJSON(ev(ESTADO_RECURSOS_JS))),
                       error = function(x) { message("  ERROR reading resources: ", conditionMessage(x)); character() })
  malos <- recursos[!grepl("^(200|304) ", recursos)]
  if (!ok(sprintf("[%s · %s] every local stylesheet and script answers 200 (%d)", etiqueta, quien, length(recursos)),
          length(recursos) > 5L && !length(malos))) cat(paste0("      | ", malos), sep = "\n")
  if (identical(etiqueta, "rama"))
    ok(sprintf("[rama · %s] the page asks for hd_temas.css and hd_clasico_legado.css", quien),
       any(grepl("hd_temas\\.css", recursos)) && any(grepl("hd_clasico_legado\\.css", recursos)))
  captura(sprintf("%s_%s_DENTRO", etiqueta, quien))
  # At 1293 px the navbar collapses behind its ☰ button (2026-11-20): open
  # it to find and click a tab, close it again before measuring.
  menu <- function(abrir) tryCatch(ev(sprintf("(function(){
      var t = document.querySelector('.navbar-toggler'); if (!t || t.offsetParent === null) return false;
      var c = document.querySelector(t.getAttribute('data-bs-target') || '.navbar-collapse');
      var abierto = !!c && c.classList.contains('show');
      if (abierto !== %s) t.click(); return true; })()", if (abrir) "true" else "false")), error = function(x) FALSE)
  # The server reveals each user's tabs once their data loads (~35 s on a
  # busy machine): wait until one of them shows, menu open.
  hay_pestana <- function() {
    menu(TRUE)
    isTRUE(tryCatch(ev(sprintf("[%s].some(function(v){ var a = document.querySelector(\".nav-link[data-value='\" + v + \"']\");
      return !!a && a.offsetParent !== null; })", paste0("'", names(PESTANAS), "'", collapse = ","))), error = function(x) FALSE))
  }
  poll_until(hay_pestana, timeout_s = LIMITE, interval_s = 2)
  Sys.sleep(4)
  for (v in names(PESTANAS)) {
    if (!toca(v)) { omitida(v); next }   # TEMA_SOLO: listed at the end
    menu(TRUE); Sys.sleep(1)   # the collapse animates; offsetParent is null until it opens
    visible <- isTRUE(tryCatch(ev(sprintf("(function(){ var a = document.querySelector(\".nav-link[data-value='%s']\");
      return !!a && a.offsetParent !== null; })()", v)), error = function(x) FALSE))
    # A tab the user does not see is NOT COVERED, never skipped in silence
    # (2026-11-25: Requisiciones was never measured and nothing said so).
    # Requisiciones is forced open (Bootstrap's own tab show, as the Marca
    # measurement does): the dev test users do not see it, and T6-10 must
    # measure it.
    if (!visible && v %in% .FORZADAS) {
      if (!mostrar_pestana(v)) { menu(FALSE); no_cubierta(etiqueta, quien, PESTANAS[[v]], "the tab could not be forced open"); next }
      cat(sprintf("      | [%s · %s] %s: not in this user's menu, forced open\n", etiqueta, quien, PESTANAS[[v]]))
    } else if (!visible) {
      menu(FALSE); no_cubierta(etiqueta, quien, PESTANAS[[v]], "not in this user's menu"); next
    } else ev(sprintf("document.querySelector(\".nav-link[data-value='%s']\").click(); true", v))
    Sys.sleep(1); menu(FALSE)
    Sys.sleep(7)   # data drawn (R takes its time on a busy machine)
    quieta <- poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                         timeout_s = ESPERA_DATOS, interval_s = 1)
    if (!ok(sprintf("[%s · %s] %s: nothing still recalculating before measuring (cap %d s)", etiqueta, quien,
                    PESTANAS[[v]], as.integer(ESPERA_DATOS)), quieta)) next
    Sys.sleep(2)   # what the last output drew settles
    ev("window.scrollTo(0, 0); document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
    Sys.sleep(1)
    res[[v]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
    captura(sprintf("%s_%s_%s", etiqueta, quien, v))
    if (v %in% c("CAL", "PH", "PSV", "VEN")) captura_marca(etiqueta, sprintf("%s_%s_%s", etiqueta, quien, v))
  }
  # TEMA 6-10: the ☰ menu panel (R/ui_components.R, it carries .hd-marca)
  # measured open. A panel that does not open is NOT COVERED, never "the same".
  menu(TRUE); Sys.sleep(1.5)
  panel_js <- "(function(){ var p = document.querySelector('nav.navbar .navbar-collapse.hd-marca');
    return !!p && p.getClientRects().length > 0 && getComputedStyle(p).display !== 'none'; })()"
  if (!isTRUE(tryCatch(ev(panel_js), error = function(x) FALSE))) {
    tryCatch(ev("(function(){ var b = document.getElementById('hd-menu-btn'); if (b && b.offsetParent !== null) b.click(); return true; })()"),
             error = function(x) FALSE)
    Sys.sleep(1.5)
  }
  if (isTRUE(tryCatch(ev(panel_js), error = function(x) FALSE))) {
    ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
    Sys.sleep(1)
    res[["MENU"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
    captura(sprintf("%s_%s_MENU", etiqueta, quien))
  } else no_cubierta(etiqueta, quien, "Menú ☰ abierto", "the .hd-marca menu panel did not open")
  menu(FALSE)
  tryCatch(ev("(function(){ var n = document.querySelector('nav.navbar'); var b = document.getElementById('hd-menu-btn');
    if (n && b && n.classList.contains('hd-menu-abierto')) b.click(); return true; })()"), error = function(x) FALSE)
  Sys.sleep(1)
  # Signed in but no tab measured would make "the same" out of nothing.
  if (!ok(sprintf("[%s · %s] at least one tab measured (%s)", etiqueta, quien,
                  paste(setdiff(names(res), "ENTRAR"), collapse = ",")), length(setdiff(names(res), "ENTRAR")) > 0L)) {
    menu(TRUE); Sys.sleep(1)
    cat("      | pestañas:", tryCatch(ev("Array.from(document.querySelectorAll('.nav-link[data-value]')).map(function(a){
      return a.getAttribute('data-value') + (a.offsetParent === null ? '(oculta)' : ''); }).join(',')"), error = function(x) "?"), "\n")
  }
  # The cash-flow preview (www/cashflow_preview.css) is not a tab: it opens
  # from the Calendar's arrow.
  if ("CAL" %in% names(res)) {
    menu(TRUE); Sys.sleep(0.5)
    ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
    Sys.sleep(1); menu(FALSE)
    Sys.sleep(3)
    abierto <- isTRUE(tryCatch(ev("(function(){ var a = document.querySelector('.cf-preview-toggle-btn');
      if (!a || a.offsetParent === null) return false; a.click(); return true; })()"), error = function(x) FALSE))
    if (abierto) {
      Sys.sleep(10)
      ev("window.scrollTo(0, 0); document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[["FLUJO"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_FLUJO", etiqueta, quien))
      captura_marca(etiqueta, sprintf("%s_%s_FLUJO", etiqueta, quien))   # the table engine's summary band
    }
  }
  # TEMA stage 4 (ui_components.R): the Calendario's Pagos mode and the open
  # notes panel are styles no tab shows by default. Both must open: a view
  # that silently fails to open would compare nothing. The notes panel and its
  # floating button are position: fixed, whose offsetParent is always null:
  # visibility is getClientRects() there.
  if ("CAL" %in% names(res)) {
    menu(TRUE); Sys.sleep(0.5)
    ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
    Sys.sleep(1); menu(FALSE)
    ev("Shiny.setInputValue('cal_ledger_toggle', 'AP', {priority: 'event'}); true")
    en_pagos <- poll_until(function() isTRUE(tryCatch(ev("(function(){ var c = document.querySelector('.cal-theme-ap');
      return !!c && c.offsetParent !== null && document.querySelectorAll('.cal-theme-ap .cal-tile').length > 0; })()"),
      error = function(x) FALSE)), timeout_s = ESPERA_DATOS, interval_s = 1)
    quieta <- en_pagos && poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                                     timeout_s = ESPERA_DATOS, interval_s = 1)
    if (ok(sprintf("[%s · %s] Calendario · Pagos: the AP mode opens and settles", etiqueta, quien), quieta)) {
      Sys.sleep(2)
      ev("window.scrollTo(0, 0); document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[["CAL_AP"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_CAL_AP", etiqueta, quien))
      captura_marca(etiqueta, sprintf("%s_%s_CAL_AP", etiqueta, quien))
    }
    # Since the side panel (R/panel_lateral.R) Notas opens with hdPanel.abrir
    # (its ☰ entry); a root from before it still has the floating button.
    abre <- isTRUE(tryCatch(ev("(function(){ if (window.hdPanel) { hdPanel.abrir('notas'); return true; }
      var b = Array.from(document.querySelectorAll('.notes-bar-btn'))
      .filter(function(x){ return x.getClientRects().length > 0; })[0]; if (!b) return false; b.click(); return true; })()"),
      error = function(x) FALSE))
    notas <- abre && poll_until(function() isTRUE(tryCatch(ev("(function(){
      var w = document.querySelector('#notas .notes-panel-header') || document.querySelector('#notes_panel .notes-panel-wrapper');
      return !!w && w.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 60, interval_s = 1)
    if (ok(sprintf("[%s · %s] Notas: the notes panel opens", etiqueta, quien), notas)) {
      Sys.sleep(2)
      ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[["NOTAS"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_NOTAS", etiqueta, quien))
      captura_marca(etiqueta, sprintf("%s_%s_NOTAS", etiqueta, quien))
    }
    # Notas stays open until closed and would cover what is measured next:
    # closed on both sides (the side panel, or before it the toggle button).
    tryCatch(ev("(function(){ if (window.hdPanel) { hdPanel.cerrar('notas'); return true; }
      var w = document.querySelector('#notes_panel .notes-panel-wrapper'), t = document.getElementById('toggle_notes');
      if (w && w.getClientRects().length > 0 && t) t.click(); return true; })()"), error = function(x) NULL)
    Sys.sleep(2)
  }
  # TEMA stage 4 (hdtable.css): the value bubble (.hdt-tip) hangs from body,
  # outside every .hdt, and shows only after a pointer rests on a cell; no tab
  # shows it by default. The first tab with a table cell that has text: a
  # mousemove there, and the bubble must open (hdtable.js waits 350 ms).
  # No candidate cell at all (no such tab, or no row with text: the dev data)
  # is NOT COVERED, listed at the end; a cell with no bubble is a FAIL.
  candidatas <- intersect(c("VEN", "PSV", "PH", "BNC"), names(res))
  burbuja <- FALSE; hubo_celda <- FALSE
  for (v in candidatas) {
    menu(TRUE); Sys.sleep(0.5)
    ev(sprintf("document.querySelector(\".nav-link[data-value='%s']\").click(); true", v))
    Sys.sleep(1); menu(FALSE)
    Sys.sleep(3)
    ev("window.scrollTo(0, 0); document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
    # A real pointer (CDP), as test_hd_matriz_chromote does: a synthetic
    # mousemove on the cell never opened the bubble (2026-11-21, master too).
    # TEMA-P6 (E2): a DATA cell. hdtable.js opens the bubble only where td._c
    # is set; the currency band row (tr.hdt-grupo) has none, by design.
    p <- tryCatch(ev("(function(){ var td = Array.from(document.querySelectorAll('.hdt-tabla tbody td'))
      .filter(function(x){ return x.getClientRects().length > 0 && x.textContent.trim() !== '' && !x.querySelector('button, input') &&
        x._c != null && !x.closest('tr.hdt-grupo'); })[0];
      if (!td) return null; td.scrollIntoView({block: 'center', inline: 'nearest'});
      var r = td.getBoundingClientRect(); return [r.left + Math.min(12, r.width / 2), r.top + r.height / 2]; })()"),
      error = function(x) NULL)
    if (is.null(p) || length(p) < 2L) next
    hubo_celda <- TRUE
    Sys.sleep(0.5)
    invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = p[[1]] + 30, y = p[[2]], button = "none", buttons = 0L))
    invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = p[[1]], y = p[[2]], button = "none", buttons = 0L))
    burbuja <- poll_until(function() isTRUE(tryCatch(ev("(function(){ var t = document.querySelector('.hdt-tip');
      return !!t && !t.hidden && t.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 10, interval_s = 0.5)
    if (burbuja) break
  }
  if (!hubo_celda) no_cubierta(etiqueta, quien, "Burbuja de valor",
                               sprintf("no table cell with text in %s", if (length(candidatas)) paste(candidatas, collapse = ",") else "any tab (none of VEN, PSV, PH, BNC)"))
  if (hubo_celda && ok(sprintf("[%s · %s] Burbuja de valor: it opens over a table cell (%s)", etiqueta, quien,
                               paste(candidatas, collapse = ",")), burbuja)) {
    res[["BURBUJA"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
    captura(sprintf("%s_%s_BURBUJA", etiqueta, quien))
    captura_marca(etiqueta, sprintf("%s_%s_BURBUJA", etiqueta, quien))
  }
  # TEMA stage 4 (requisiciones.css): the evidence zone lives in the new-request
  # form, and the folio, thumbnails, type badges and comments in a request's
  # detail; no tab shows them by default. "Requisición abierta" prefers the
  # dev request "PRUEBA TEMA…" (integrador, 2026-11-21) and says which row it
  # opened; with no rows it reports itself not covered, never "the same".
  if ("REQ" %in% names(res)) {
    cerrar_modal <- function() {
      ev("(function(){ var b = document.querySelector('.modal.show .hd-modal-cerrar'); if (b) b.click(); return true; })()")
      poll_until(function() identical(tryCatch(as.integer(ev("document.querySelectorAll('.modal.show').length")),
                                               error = function(x) NA_integer_), 0L), timeout_s = 15, interval_s = 0.5)
      Sys.sleep(1)
    }
    medir_req <- function(clave) {
      Sys.sleep(2)
      ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[[clave]] <<- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_%s", etiqueta, quien, clave))
      captura_marca(etiqueta, sprintf("%s_%s_%s", etiqueta, quien, clave))
    }
    menu(TRUE); Sys.sleep(0.5)
    if (isTRUE(tryCatch(ev("(function(){ var a = document.querySelector(\".nav-link[data-value='REQ']\");
          return !!a && a.offsetParent !== null; })()"), error = function(x) FALSE)))
      ev("document.querySelector(\".nav-link[data-value='REQ']\").click(); true")
    else mostrar_pestana("REQ")
    Sys.sleep(1); menu(FALSE)
    Sys.sleep(5)
    nueva <- isTRUE(tryCatch(ev("(function(){ var b = document.getElementById('req-nueva');
      if (!b || b.getClientRects().length === 0) return false; b.click(); return true; })()"), error = function(x) FALSE)) &&
      poll_until(function() isTRUE(tryCatch(ev("(function(){ var z = document.querySelector('.modal.show .hdreq-zona');
        return !!z && z.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 30, interval_s = 1)
    if (ok(sprintf("[%s · %s] Nueva requisición: the form opens with its evidence zone", etiqueta, quien), nueva)) {
      medir_req("REQ_NUEVA")
      cerrar_modal()
    }
    # TEMA 6-10: the .hd-marca form of Requisiciones is the folder one
    # (requisiciones_module.R, modal_carpeta: .hdreq-form.hd-marca), opened by
    # the folders panel's "+" (#req-carpeta_nueva). Nothing is written: closed
    # without Guardar. Not opening is NOT COVERED, never "the same".
    carpeta <- isTRUE(tryCatch(ev("(function(){ var b = document.getElementById('req-carpeta_nueva');
      if (!b || b.getClientRects().length === 0) return false; b.click(); return true; })()"), error = function(x) FALSE)) &&
      poll_until(function() isTRUE(tryCatch(ev("(function(){ var f = document.querySelector('.modal.show .hdreq-form.hd-marca');
        return !!f && f.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 30, interval_s = 1)
    if (carpeta) {
      medir_req("REQ_CARPETA")
      cerrar_modal()
    } else no_cubierta(etiqueta, quien, "Nueva carpeta", "the folder form (.hdreq-form.hd-marca) did not open")
    fila <- tryCatch(ev("(function(){
      var trs = Array.from(document.querySelectorAll('.hdreq .hdt-tabla tbody tr'))
        .filter(function(r){ return r.getClientRects().length > 0 && r.querySelector('button[data-accion]'); });
      var r = trs.filter(function(x){ return x.textContent.indexOf('PRUEBA TEMA') >= 0; })[0] || trs[0];
      if (!r) return '';
      (r.querySelector('button[data-accion=\"adjuntos\"]') || r.querySelector('button[data-accion=\"detalle\"]')).click();
      return r.textContent.replace(/\\s+/g, ' ').trim().slice(0, 80); })()"), error = function(x) "")
    abierta <- nzchar(fila) && poll_until(function() isTRUE(tryCatch(ev("(function(){ var f = document.querySelector('.modal.show .hdreq-folio');
      return !!f && f.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 30, interval_s = 1)
    if (!nzchar(fila)) no_cubierta(etiqueta, quien, "Requisición abierta", "no request rows in dev")
    if (nzchar(fila) && ok(sprintf("[%s · %s] Requisición abierta: the detail opens (%s)", etiqueta, quien, fila), abierta)) {
      vistas_det <- c(evidencia = "REQ_EVID", comentarios = "REQ_COM")
      for (pest in names(vistas_det)) {
        ev(sprintf("(function(){ var a = document.querySelector(\".modal.show .nav-link[data-value='%s']\"); if (a) a.click(); return true; })()", pest))
        Sys.sleep(3)
        medir_req(vistas_det[[pest]])
      }
      cerrar_modal()
    }
  }
  # TEMA stage 4 (settings_policies.R): the payment policies' calendar
  # simulator lives in Configuración (the gear, btn_settings) → Políticas de
  # Pago → "Nueva política"; nothing is written until Guardar, which is never
  # pressed. A click on a day shows the selected and projected glows. A user
  # with no gear reports itself not covered, never "the same".
  if ("CAL" %in% names(res)) {
    menu(TRUE); Sys.sleep(0.5)
    ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
    Sys.sleep(1); menu(FALSE); Sys.sleep(2)
    clic <- function(js) poll_until(function() isTRUE(tryCatch(ev(js), error = function(x) FALSE)), timeout_s = 60, interval_s = 1)
    engrane <- isTRUE(tryCatch(ev("(function(){ var b = document.getElementById('btn_settings');
      return !!b && b.getClientRects().length > 0; })()"), error = function(x) FALSE))
    if (!engrane) no_cubierta(etiqueta, quien, "Ajustes · Políticas", "no settings button (btn_settings) for this user")
    if (engrane) {
      pol <- clic("(function(){ var b = document.getElementById('btn_settings'); b.click(); return true; })()") &&
        clic("(function(){ var b = document.getElementById('stg_btn_policies');
          if (!b || b.getClientRects().length === 0) return false; b.click(); return true; })()") &&
        clic("(function(){ var b = document.getElementById('pol_btn_new');
          if (!b || b.getClientRects().length === 0) return false; b.click(); return true; })()") &&
        clic("(function(){ var d = Array.from(document.querySelectorAll('#pol_preview_ui span[onclick*=\"pol_cal_click\"]'))
          .filter(function(x){ return x.getClientRects().length > 0; })[3]; if (!d) return false; d.click(); return true; })()") &&
        poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                   timeout_s = ESPERA_DATOS, interval_s = 1)
      if (ok(sprintf("[%s · %s] Ajustes · Políticas: the simulator opens and shows a selected day", etiqueta, quien), pol)) {
        Sys.sleep(3)
        ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
        Sys.sleep(1)
        res[["POL"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
        captura(sprintf("%s_%s_POL", etiqueta, quien))
        captura_marca(etiqueta, sprintf("%s_%s_POL", etiqueta, quien))
      }
      # TEMA 5b (settings_hub.R): the IC partners' labels (ic_lbl_*) in the
      # same Configuración modal → Intercompany. They live in an accordion
      # that opens closed (one panel per company): the first panel is opened.
      # No company in the accordion is NOT COVERED. Nothing is saved.
      panel <- clic("(function(){ var b = document.getElementById('stg_btn_interco');
          if (!b || b.getClientRects().length === 0) return false; b.click(); return true; })()") &&
        poll_until(function() isTRUE(tryCatch(ev("(function(){ var a = document.getElementById('ic_empresa_accordion');
          return !!a && a.getClientRects().length > 0; })()"), error = function(x) FALSE)), timeout_s = 60, interval_s = 1)
      hay_empresa <- panel && isTRUE(tryCatch(ev("(function(){ var b = document.querySelector('#ic_empresa_accordion .accordion-button');
          if (!b) return false; if (b.classList.contains('collapsed')) b.click(); return true; })()"), error = function(x) FALSE))
      if (panel && !hay_empresa) no_cubierta(etiqueta, quien, "Ajustes · Intercompany", "no company in the IC accordion")
      ic <- hay_empresa &&
        poll_until(function() isTRUE(tryCatch(ev("(function(){ return Array.from(document.querySelectorAll('[id^=\"ic_lbl_\"]'))
          .some(function(x){ return x.getClientRects().length > 0; }); })()"), error = function(x) FALSE)), timeout_s = 30, interval_s = 1) &&
        poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                   timeout_s = ESPERA_DATOS, interval_s = 1)
      if ((!panel || hay_empresa) &&
          ok(sprintf("[%s · %s] Ajustes · Intercompany: the first company opens and its partners' labels show", etiqueta, quien), ic)) {
        Sys.sleep(2)
        ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
        Sys.sleep(1)
        res[["AJ_IC"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
        captura(sprintf("%s_%s_AJ_IC", etiqueta, quien))
        captura_marca(etiqueta, sprintf("%s_%s_AJ_IC", etiqueta, quien))
      }
      ev("(function(){ var b = document.querySelector('.modal.show .hd-modal-cerrar'); if (b) b.click(); return true; })()")
      poll_until(function() identical(tryCatch(as.integer(ev("document.querySelectorAll('.modal.show').length")),
                                               error = function(x) NA_integer_), 0L), timeout_s = 15, interval_s = 0.5)
    }
  }
  # TEMA 5b (empresas_module.R): Grupo → Empresas is an item of the Grupo
  # dropdown, hidden until the menu opens, so the tab loop never sees it.
  # A user with no Grupo menu reports it NOT COVERED.
  grupo <- isTRUE(tryCatch(ev("(function(){ return !!document.querySelector(\".nav-link[data-value='GRUPO'], .dropdown-toggle[data-value='GRUPO']\"); })()"),
                           error = function(x) FALSE))
  if (!grupo) no_cubierta(etiqueta, quien, "Grupo · Empresas", "no Grupo menu for this user")
  if (grupo && (toca("EMP") || omitida("EMP"))) {
    menu(TRUE); Sys.sleep(0.5)
    abre <-isTRUE(tryCatch(ev("(function(){
        var t = document.querySelector(\".nav-link[data-value='GRUPO'], .dropdown-toggle[data-value='GRUPO']\");
        if (t && !(t.getAttribute('aria-expanded') === 'true')) t.click();
        return true; })()"), error = function(x) FALSE)) &&
      poll_until(function() isTRUE(tryCatch(ev("(function(){ var a = document.querySelector(\"[data-value='EMP']\");
        if (!a || a.getClientRects().length === 0) return false; a.click(); return true; })()"), error = function(x) FALSE)),
        timeout_s = 20, interval_s = 0.5) &&
      poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                 timeout_s = ESPERA_DATOS, interval_s = 1)
    menu(FALSE)
    if (ok(sprintf("[%s · %s] Grupo · Empresas: the page opens from the Grupo menu", etiqueta, quien), abre)) {
      Sys.sleep(3)
      ev("window.scrollTo(0, 0); document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[["EMP"]] <- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_EMP", etiqueta, quien))
      captura_marca(etiqueta, sprintf("%s_%s_EMP", etiqueta, quien))
    }
  }
  # TEMA 6-1 (tiers_module.R): Grupo → Usuarios, the permissions editor of
  # the first account (✎ scrolls to its card), and the panels this user sees
  # (Invitaciones; Notificaciones and Niveles for staff / Dev). A panel the
  # user does not have is NOT COVERED for that user.
  if (grupo && (toca("TIERS") || omitida("TIERS*"))) {
    menu(TRUE); Sys.sleep(0.5)
    usuarios <-isTRUE(tryCatch(ev("(function(){
        var t = document.querySelector(\".nav-link[data-value='GRUPO'], .dropdown-toggle[data-value='GRUPO']\");
        if (t && !(t.getAttribute('aria-expanded') === 'true')) t.click();
        return true; })()"), error = function(x) FALSE)) &&
      poll_until(function() isTRUE(tryCatch(ev("(function(){ var a = document.querySelector(\"[data-value='TIERS']\");
        if (!a || a.getClientRects().length === 0) return false; a.click(); return true; })()"), error = function(x) FALSE)),
        timeout_s = 20, interval_s = 0.5) &&
      poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                 timeout_s = ESPERA_DATOS, interval_s = 1)
    menu(FALSE)
    if (!usuarios) no_cubierta(etiqueta, quien, "Grupo · Usuarios", "no Usuarios item in the Grupo menu for this user")
    medir_t61 <- function(clave) {
      Sys.sleep(3)
      ev("document.activeElement && document.activeElement.blur && document.activeElement.blur(); true")
      Sys.sleep(1)
      res[[clave]] <<- jsonlite::fromJSON(ev(ESTILOS_JS), simplifyVector = FALSE)
      captura(sprintf("%s_%s_%s", etiqueta, quien, clave))
      captura_marca(etiqueta, sprintf("%s_%s_%s", etiqueta, quien, clave))
    }
    if (usuarios && ok(sprintf("[%s · %s] Grupo · Usuarios: the page opens from the Grupo menu", etiqueta, quien), TRUE)) {
      ev("window.scrollTo(0, 0); true")
      medir_t61("TIERS")
      editor <- isTRUE(tryCatch(ev("(function(){ var b = document.querySelector(\"#trs-usuarios-tabla-hdt button[data-accion='editar']\");
          if (!b) return false; b.click(); return true; })()"), error = function(x) FALSE)) &&
        poll_until(function() isTRUE(tryCatch(ev("(function(){ var c = document.getElementById('trs-editor_permisos_card');
          return !!c && c.getClientRects().length > 0 && !!c.querySelector('.tiers-perm-grupo'); })()"), error = function(x) FALSE)),
          timeout_s = 60, interval_s = 1)
      if (!editor) no_cubierta(etiqueta, quien, "Usuarios · editor de permisos", "no ✎ on the first account, or its card never drew")
      else medir_t61("TIERS_ED")
      PANELES_T61 <- c(actividad = "TIERS_ACT", invites = "TIERS_INV", notifications = "TIERS_NOT", tier_config = "TIERS_CFG")
      for (sub in names(PANELES_T61)) {
        pan <- PANELES_T61[sub]
        abre_sub <- isTRUE(tryCatch(ev(sprintf("(function(){ var a = document.querySelector(\"a[data-value='%s']\");
            if (!a || a.getClientRects().length === 0) return false; bootstrap.Tab.getOrCreateInstance(a).show(); return true; })()", sub)),
            error = function(x) FALSE)) &&
          poll_until(function() identical(tryCatch(as.integer(ev(RECALCULANDO_JS)), error = function(x) NA_integer_), 0L),
                     timeout_s = ESPERA_DATOS, interval_s = 1)
        if (!abre_sub) no_cubierta(etiqueta, quien, sprintf("Usuarios · %s", sub), "this user has no such panel")
        else { ev("window.scrollTo(0, 0); true"); medir_t61(pan[[1]]) }
      }
    }
  }
  res
}

for (quien in quienes) {
  cat(sprintf("\n── %s ──\n", quien))
  base <- recorrer(BASE, "master", quien)
  rama <- recorrer(RAMA, "rama", quien)
  saveRDS(list(base = base, rama = rama), file.path(SALIDA, sprintf("estilos_%s.rds", quien)))
  if ("PAN" %in% names(rama) || length(rama) > 1L) {
    # The first view INSIDE the app: the access pages (sign-in, activation,
    # forgot) carry only the acceso-* sheet, no theme attribute (app.R).
    h <- rama[[setdiff(names(rama), c("ENTRAR", "CARGA", "ACT_INVALIDA", "OLVIDE"))[1]]][["__html__"]]
    ok(sprintf("[rama · %s] <html data-hd-tema=\"clasico\"> and the tokens load (--hd-primario = %s)", quien, h$primario %||% ""),
       identical(h$tema, "clasico") && toupper(h$primario %||% "") == "#0A58CA")
  }
  for (v in intersect(names(base), names(rama))) {
    eb <- base[[v]]; er <- rama[[v]]
    eb[["__html__"]] <- NULL; er[["__html__"]] <- NULL
    en_marca <- unique(c(unlist(eb[["__marca__"]]), unlist(er[["__marca__"]])))
    eb[["__marca__"]] <- NULL; er[["__marca__"]] <- NULL
    # Shiny puts .shiny-busy on <html> while it works: one side measured busy
    # and the other not would share no key at all (the overlay was skipped so).
    sin_busy <- function(x) { names(x) <- gsub("\\.shiny-busy", "", names(x)); x }
    eb <- sin_busy(eb); er <- sin_busy(er)
    comunes <- intersect(names(eb), names(er))
    difs <- character(); difs_k <- character(); n_insignias <- 0L
    nombre <- switch(v, ENTRAR = "sign-in page", CARGA = "Pantalla de carga", FLUJO = "Flujo (vista previa)",
                     ACT_INVALIDA = "Activación (enlace inválido)", OLVIDE = "Olvidé mi contraseña",
                     CAL_AP = "Calendario · Pagos", NOTAS = "Notas abiertas", BURBUJA = "Burbuja de valor",
                     REQ_NUEVA = "Nueva requisición", REQ_CARPETA = "Nueva carpeta", MENU = "Menú ☰ abierto", REQ_EVID = "Requisición abierta · Evidencia",
                     REQ_COM = "Requisición abierta · Comentarios", POL = "Ajustes · Políticas (simulador)", AJ_IC = "Ajustes · Intercompany", EMP = "Grupo · Empresas",
                     TIERS = "Grupo · Usuarios", TIERS_ED = "Usuarios · editor de permisos", TIERS_INV = "Usuarios · Invitaciones",
                     TIERS_NOT = "Usuarios · Notificaciones", TIERS_CFG = "Usuarios · Niveles", TIERS_ACT = "Usuarios · Actividad (barra fija)",
                     PESTANAS[[v]])
    for (k in comunes) for (p in names(eb[[k]])) {
      r <- tema_comparar_valor(p, eb[[k]][[p]], er[[k]][[p]], de_max = DE_MAX, alfa_max = 0.01)
      if (r$estado == "falla" && es_insignia(p, eb[[k]][[p]], er[[k]][[p]])) n_insignias <- n_insignias + 1L
      else if (r$estado == "falla") {
        difs <- c(difs, sprintf("%s { %s: %s -> %s }", k, p, eb[[k]][[p]], er[[k]][[p]]))
        difs_k <- c(difs_k, k)
      }
      else if (r$estado == "aviso")
        AVISOS[[length(AVISOS) + 1L]] <- data.frame(pestana = nombre, usuario = quien, elemento = k, propiedad = p,
                                                     master = eb[[k]][[p]], rama = er[[k]][[p]], dE = round(r$de, 2))
    }
    # Never "the same" out of two empty or signed-out screens (Coordinador,
    # 2026-11-20): past the sign-in page, a visible login form fails, and
    # every comparison needs more than 20 elements measured.
    login <- function(e) any(grepl("#auth-user_id", names(e), fixed = TRUE))
    # The two access pages above secure_app are small by design (the
    # invalid-link card has 20 elements) and were only measured once their
    # card and title showed: more than 10 there; more than 20 everywhere else.
    min_elementos <- if (v %in% c("ACT_INVALIDA", "OLVIDE")) 10L else 20L
    # The loading overlay is measured over the sign-in page, form included.
    if (!v %in% c("ENTRAR", "CARGA"))
      ok(sprintf("[%s] %s: no sign-in form in master or branch", quien, nombre), !login(eb) && !login(er))
    # Expected change (TEMA 6-10): inside .hd-marca the view may change, and
    # where the list says so it must; outside .hd-marca it stays the same.
    # (Never name a local here "dentro": it is the sign-in check's function.)
    if (v %in% names(.CAMBIO_ESPERADO)) {
      en_mk <- difs_k %in% en_marca
      if (.CAMBIO_ESPERADO[[v]]$debe && .BASE_CON_610)
        cat(sprintf("      | [%s] %s: la base ya trae la T6-10 (%s): no se exige cambio, %d differences inside .hd-marca\n",
                    quien, nombre, .CAMBIO_ESPERADO[[v]]$motivo, sum(en_mk)))
      else if (.CAMBIO_ESPERADO[[v]]$debe)
        ok(sprintf("[%s] %s: CAMBIO ESPERADO (%s): %d differences inside .hd-marca (must be > 0)",
                   quien, nombre, .CAMBIO_ESPERADO[[v]]$motivo, sum(en_mk)), sum(en_mk) > 0L)
      else cat(sprintf("      | [%s] %s: cambio permitido dentro de .hd-marca (%s): %d differences\n",
                       quien, nombre, .CAMBIO_ESPERADO[[v]]$motivo, sum(en_mk)))
      difs <- difs[!en_mk]; difs_k <- difs_k[!en_mk]
    }
    if (n_insignias > 0L)
      cat(sprintf("      | [%s] %s: cambio esperado en insignias de nivel (color del nivel -> nivel_fondo): %d\n", quien, nombre, n_insignias))
    # The ☰ panel (nav .navbar-collapse.hd-marca, R/ui_components.R) is on
    # every signed-in view: its change is allowed in all of them (the MENU
    # view above is where it must change). Only that panel, nothing else.
    # A key starts at the nearest id, so the panel's tabs and their dropdowns
    # are keyed from ul#nav (the tab bar, which lives only in that panel).
    en_menu <- difs_k %in% en_marca &
      (grepl(".hd-marca.navbar-collapse", difs_k, fixed = TRUE) | startsWith(difs_k, "ul#nav."))
    if (any(en_menu)) {
      cat(sprintf("      | [%s] %s: cambio permitido en el panel ☰ (.hd-marca): %d differences\n", quien, nombre, sum(en_menu)))
      difs <- difs[!en_menu]; difs_k <- difs_k[!en_menu]
    }
    # T6-11: contraste de la banda de Tiers, cambio intencional. The context
    # switcher in Usuarios' header (uiOutput header_badge on .tiers-header)
    # left #555 / acento / btn-outline-secondary for the band's own tokens.
    # Only that piece, only in the Usuarios views; its contrast is checked in
    # tests/test_temas_guardian.R.
    # Its new classes (opacity-75, btn-outline-light) change the elements'
    # keys, so the piece shows up as "only in master / only in branch" rather
    # than as compared differences: both count as the change (first Chrome
    # run, 2026-11-27, printed nothing).
    en_badge <- startsWith(v, "TIERS") & grepl("-header_badge", difs_k, fixed = TRUE)
    solo_badge <- if (startsWith(v, "TIERS"))
      sum(grepl("-header_badge", c(setdiff(names(eb), comunes), setdiff(names(er), comunes)), fixed = TRUE)) else 0L
    if (any(en_badge) || solo_badge > 0L) {
      cat(sprintf("      | [%s] %s: cambio permitido (T6-11: contraste de la banda de Tiers, cambio intencional): %d differences, %d elements only on one side (new classes)\n",
                  quien, nombre, sum(en_badge), solo_badge))
      difs <- difs[!en_badge]; difs_k <- difs_k[!en_badge]
    }
    # [CAMBIA HOY PASIVOS] Today's column in Pasivos stands out in every
    # theme, Clásico included (Luis, 2026-12-21; R/ui_components.R): its
    # cells (.hdt-destacar) may change, only in PSV. The rule itself is
    # checked in tests/test_temas_guardian.R.
    en_hoy <- identical(v, "PSV") & grepl("hdt-destacar", difs_k, fixed = TRUE)
    if (any(en_hoy)) {
      cat(sprintf("      | [%s] %s: cambio permitido (CAMBIA HOY PASIVOS: la columna de hoy resalta): %d differences\n",
                  quien, nombre, sum(en_hoy)))
      difs <- difs[!en_hoy]; difs_k <- difs_k[!en_hoy]
    }
    if (!ok(sprintf("[%s] %s: %d elements compared, same computed style within ΔE %g (only in master %d, only in branch %d)",
                    quien, nombre, length(comunes), DE_MAX, length(setdiff(names(eb), comunes)), length(setdiff(names(er), comunes))),
            length(difs) == 0L && length(comunes) > min_elementos))
      cat(paste0("      | ", utils::head(difs, 12)), sep = "\n")
  }
  faltan_v <- setdiff(names(base), names(rama))
  ok(sprintf("[%s] the branch shows every tab master shows (%s)", quien, paste(names(base), collapse = ",")), !length(faltan_v))
}

if (length(AVISOS)) {
  av <- do.call(rbind, AVISOS)
  utils::write.csv(av, file.path(SALIDA, "avisos_color.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("\nAvisos de color (Clásico se movió, dentro de ΔE %g):\n", DE_MAX))
  for (i in seq_len(nrow(av)))
    cat(sprintf("  AVISO [%s · %s] %s { %s: %s -> %s } ΔE %.2f\n", av$pestana[i], av$usuario[i], av$elemento[i],
                av$propiedad[i], av$master[i], av$rama[i], av$dE[i]))
}
cat(sprintf("\nAvisos de color: %d (lista en %s)\n", length(AVISOS), file.path(SALIDA, "avisos_color.csv")))
cat(sprintf("\nCapturas y estilos: %s\n", SALIDA))
if (length(TIEMPOS)) {
  tt <- do.call(rbind, TIEMPOS)
  for (u in unique(tt$usuario)) {
    m <- tt[tt$usuario == u & tt$corrida == "master", ]; r <- tt[tt$usuario == u & tt$corrida == "rama", ]
    if (!nrow(m) || !nrow(r)) next
    if (m$fcp > 0 && r$fcp > 0)   # informative: holds the server's wait
      cat(sprintf("      | [%s] sign-in page, total first contentful paint (not checked): master %.0f ms, branch %.0f ms (%+.0f ms)\n",
                  u, m$fcp, r$fcp, r$fcp - m$fcp))
    ok(sprintf("[%s] sign-in page, browser's part (FCP - responseEnd): master %.0f ms, branch %.0f ms (rise %+.0f ms, cap %g)",
               u, m$nav, r$nav, r$nav - m$nav, LOGIN_MS_MAX),
       m$n_nav >= 3L && r$n_nav >= 3L && r$nav - m$nav <= LOGIN_MS_MAX)
  }
}
cat(sprintf("\nVistas NO CUBIERTAS: %d%s\n", length(NO_CUBIERTAS),
            if (length(NO_CUBIERTAS)) " (nothing measured there: say so in the report)" else ""))
for (x in NO_CUBIERTAS) cat("  NOT COVERED", x, "\n")
if (length(SOLO))
  cat(sprintf("\nTEMA_SOLO=%s: vistas OMITIDAS (no medidas en esta corrida, no es la prueba completa): %s\n",
              paste(SOLO, collapse = ","), if (length(OMITIDAS)) paste(OMITIDAS, collapse = ",") else "ninguna"))
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
