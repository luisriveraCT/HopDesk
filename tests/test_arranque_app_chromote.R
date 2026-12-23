# =============================================================================
# tests/test_arranque_app_chromote.R
# Start-up test of the REAL app before every deploy (T15). The 2026-11-03
# incident: a hd_table datos() threw with its source still NULL at start-up,
# closed the whole session, and production stayed on "Cargando… 14%"; no
# module test saw it because every fixture starts with its data loaded.
#
# For each mode (normal: dev's real data; vacio: every tenant read empty) and
# each test user it starts app.R through tests/helpers/arranque_app.R (own
# Rscript, dev bucket, no S3 writes, no production reads), signs in, and
# requires:
#   - the loading screen reaches 100% and goes, within LIMITE seconds;
#   - the session stays connected;
#   - no "Warning: Error in" / "Execution halted" in the R process's output;
#   - every main tab (and Ajustes) opens with no new error in that output;
#   - client user, normal mode: the Flujo de caja preview opens from the
#     Calendario, and its PDF export downloads with full amounts ("1,234,567",
#     never "1.2M") and visible zeros ("0") -- the .cf_fmt clash of 3e93b92;
#     and its Excel export (a callr::r_bg child, T74 F1): the workbook is
#     built and downloads as a zip ("PK"). Nothing else tested the Excel;
#     it failed on Connect Cloud with "Error desconocido". On a failure the
#     app's "[EXCEL]" log line (when the branch has it) is shown.
#
# Credentials come from the environment (.Renviron.local), never the repo;
# the passwords are never printed:
#   HOPDESK_TEST_USER / HOPDESK_TEST_PASS                 staff (hd-admin, at home: Grupo)
#   HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS a Networks client user
# Without them the test SKIPS with a clear message and exit status 2: a
# skip is never a pass.
#
# Run from project root:  Rscript tests/test_arranque_app_chromote.R
# ARR_RAIZ=<checkout> runs it against that checkout's app.R (ebfbf5c must fail).
# ARR_MODOS / ARR_USUARIOS narrow it ("normal" or "vacio"; "prueba" or "cliente").
# =============================================================================
cat("=== test_arranque_app_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

# The app's R output per mode is always kept (T150): without the server's
# [LOAD] lines a slow run can't tell "Phase 1 slow" from "machine slow".
# ARR_REGISTRO=<folder> chooses where; by default, next to the checkout.
if (!nzchar(Sys.getenv("ARR_REGISTRO")))
  Sys.setenv(ARR_REGISTRO = file.path(dirname(normalizePath(".", winslash = "/")),
                                      paste0("t15_registro_", basename(normalizePath(".", winslash = "/")))))
dir.create(Sys.getenv("ARR_REGISTRO"), recursive = TRUE, showWarnings = FALSE)
LIMITE <- as.numeric(Sys.getenv("ARR_LIMITE", "300"))   # from "Entrar" to the overlay gone: ~27 s idle, up to ~180 s on a busy machine
usuarios <- list(
  prueba  = c(user = Sys.getenv("HOPDESK_TEST_USER"),         pass = Sys.getenv("HOPDESK_TEST_PASS")),
  cliente = c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS")))
faltan <- names(usuarios)[!vapply(usuarios, function(u) all(nzchar(u)), logical(1))]
if (length(faltan)) {
  cat("SKIP: faltan las credenciales de prueba de:", paste(faltan, collapse = ", "),
      "(HOPDESK_TEST_USER / HOPDESK_TEST_PASS, HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS",
      "en .Renviron.local).\n     Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}
# The exported PDF is read with poppler's pdftotext (Git for Windows ships it).
PDFTOTEXT <- Sys.which("pdftotext")
if (!nzchar(PDFTOTEXT)) PDFTOTEXT <- "C:/Program Files/Git/mingw64/bin/pdftotext.exe"
modos <- strsplit(Sys.getenv("ARR_MODOS", "normal,vacio"), ",")[[1]]
quienes <- strsplit(Sys.getenv("ARR_USUARIOS", paste(names(usuarios), collapse = ",")), ",")[[1]]

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))   # callers branch on it (if (!ok(...)) next)
}
# T160: every write the app tries during the T15 (the harness voids it and
# logs "[ARRANQUE] escritura omitida <fn> <key>", now never hidden by a
# suppressMessages()) must be one of these, by key pattern, each with its
# reason. A write nobody foresaw fails the T15, and the tanda shows it until
# someone accepts it here by name.
# PEND164 (TANDA106, d518d675): the harness no longer fetches the market data
# (tests/helpers/arranque_app.R replaces mercado_datos_refrescar()), so the
# global market and FX caches under hd-admin/(mercado|fx)/ are no longer an
# accepted write: one now fails the T15 and is named. With ARR_MERCADO_RED = "1"
# (the real fetch) the T15 names those writes on purpose.
ACEPTADAS_T15 <- c(
  "^[^/]+/sync_versions\\.rds$" =
    "sello del bus (bump_sync_version) que acompaña a una escritura aceptada: la siembra de pronósticos",
  "^[^/]+/forecasting_(metrics|sources|subscriptions)\\.rds$" =
    "siembra de pronósticos: se repite en cada arranque porque la T15 anula las escrituras (en prod PERF7 siembra una vez)",
  "^[^/]+/app_audit\\.rds$" =
    "flush de Actividad (app_audit): el inicio de sesión y lo que la T15 hace",
  "^[^/]+/pagos_generados\\.rds$" =
    "el archivo de pago que genera la T15 al exportar desde el Calendario",
  "^[^/]+/preferencias\\.rds$" =
    "la última visita a Panorama (prefs_guardar)",
  "^[^/]+/pasivos_(provisions|audit)\\.rds$" =
    "el refresco diario de Pasivos escribe cuando el horizonte avanza (dev tiene los pasivos de networks desde el ensayo de la EJD4, 2026-12-18)")
# ARR_MODO = vacio ONLY (the empty tenant), on top of ACEPTADAS_T15. PERF11
# (2026-12-10, Coordinador's counter-proof): with the harness empty for the
# GET and the HEAD alike (43038cb7), base bbd3c908 and the PERF11 branch both
# make these writes; before, the HEAD saw dev's real file and the strict read
# refused, so the T15 never got here. The normal mode still accepts neither.
ACEPTADAS_T15_VACIO <- c(
  "^[^/]+/(pagar_hoy_sync|agenda_sync_config)\\.rds$" =
    "primera vez de la Agenda compartida (CM34a): en vacío no hay config ni agenda; la T15 anula la escritura y se repite en cada arranque")
# The keys of the voided writes in `lineas` that no pattern accepts.
t15_no_aceptadas <- function(lineas, aceptadas = ACEPTADAS_T15) {
  llaves <- sub("^.*\\[ARRANQUE\\] escritura omitida \\S+ ", "", grep("\\[ARRANQUE\\] escritura omitida", lineas, value = TRUE))
  llaves[!vapply(llaves, function(k) any(vapply(names(aceptadas), grepl, logical(1), x = k, perl = TRUE)), logical(1))]
}
# T197 (2026-12-23): ARR_MODO = normal, a client that never opened the shared
# Agenda (dev's Colibrí demo, 2026-12-21: 37/1). Its first opening migrates the
# Agenda and writes both files (app.R, CM34a: only when S3 says neither
# exists); the T15 voids them, so that first time repeats on every run. Accepted
# ONLY when S3 answers 404 for the key in a dev bucket: an existing file (a write
# over a real Agenda), no answer (NA: fail closed) or any other bucket keeps it
# "no aceptada". The T15 voids every write, so dev after the session is dev
# before it: the HEAD is asked once the session ends.
ACEPTADAS_T15_PRIMERA <- c(
  "^[^/]+/(pagar_hoy_sync|agenda_sync_config)\\.rds$" =
    "primera vez de la Agenda compartida de un cliente (app.R, migración de CM34a): solo si el archivo no existía en dev (HEAD 404)")
# The keys of `llaves` that ACEPTADAS_T15_PRIMERA names and that S3 says do not
# exist (FALSE, never NA) in `bucket`, a dev bucket; else none, and `existe`
# is not asked.
t15_primera_vez <- function(llaves, bucket = Sys.getenv("S3_BUCKET"),
                            existe = function(k) s3_objeto_existe(k, bucket)) {
  if (!length(llaves) || !grepl("-dev$", bucket)) return(character())
  llaves <- unique(llaves)
  cand <- llaves[vapply(llaves, function(k) any(vapply(names(ACEPTADAS_T15_PRIMERA), grepl, logical(1), x = k, perl = TRUE)),
                        logical(1))]
  cand[vapply(cand, function(k) identical(existe(k), FALSE), logical(1))]
}
# The app's one HEAD with three answers (TRUE / FALSE on a 404 / NA), taken by
# name from this checkout's R/persistence.R (it calls nothing of that file).
for (e in parse("R/persistence.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "s3_objeto_existe")) eval(e)
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
raiz <- Sys.getenv("ARR_RAIZ", repo)
PORT <- 39030L
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

ok("T160 every accepted write (ACEPTADAS_T15) has its reason", length(ACEPTADAS_T15) > 0L && all(nzchar(trimws(ACEPTADAS_T15))))
ok("PERF11 every write accepted only in vacio (ACEPTADAS_T15_VACIO) has its reason",
   length(ACEPTADAS_T15_VACIO) > 0L && all(nzchar(trimws(ACEPTADAS_T15_VACIO))))
ok("T197 every write accepted on its first time (ACEPTADAS_T15_PRIMERA) has its reason, and the HEAD is loaded",
   length(ACEPTADAS_T15_PRIMERA) > 0L && all(nzchar(trimws(ACEPTADAS_T15_PRIMERA))) && is.function(get0("s3_objeto_existe")))
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE),
                         readLines(app$proc$get_error_file(), warn = FALSE))
errores <- function(desde = 0L) {
  l <- registro(); l <- l[seq_along(l) > desde]
  l[grepl("Warning: Error in|Execution halted", l)]
}
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
conectado <- function() isTRUE(tryCatch(ev("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"),
                                        error = function(e) FALSE))
# Signed in = the sign-in form is gone and the app's navbar is there. Without
# this, "no loading screen" was also true before signing in at all: the first
# run passed while the session had died at the sign-in gate.
dentro <- function() isTRUE(tryCatch(ev(
  "(function(){ var f = document.getElementById('auth-user_id');
     return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"),
  error = function(e) FALSE))
# Loading is over when the overlay came and went (T150). "No overlay" alone is
# not enough: the navbar is in the HTML before DOMContentLoaded, and the overlay
# is created only then (hidden at first), so with a slow R the old check
# "!o || hidden" ended the wait in that window and the next look found the
# overlay just born at 14 % (TANDA84, PERF2_14pct.md). _hld.salida.motivo is set
# once the overlay leaves for good (_hldSoltar). A page with no overlay at all
# counts only when fully loaded and after CARGA_MIN_S seconds signed in.
# test_t150_carga_terminada.R runs this same text in node: keep it one string.
CARGA_MIN_S <- 10
CARGA_TERMINADA_JS <- "function(seg){
  var o = document.getElementById('hopdesk-loading');
  var H = window._hld, se = H && H.salida;
  var visible = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  if (se && se.motivo) return !visible;
  return !visible && document.readyState === 'complete' && seg >= %d;
}"
carga_terminada <- function(desde) dentro() && isTRUE(tryCatch(ev(sprintf("(%s)(%.0f)",
  sprintf(CARGA_TERMINADA_JS, CARGA_MIN_S), as.numeric(Sys.time() - desde, units = "secs"))), error = function(e) FALSE))
pct <- function() tryCatch(ev("(document.getElementById('hld-pct')||{}).textContent || ''"), error = function(e) "?")
mostrar <- function(lineas) if (length(lineas)) cat(paste0("      | ", utils::head(lineas, 8)), sep = "\n")

PESTANAS <- c(PAN = "Panorama", CAL = "Calendario", VEN = "Vencidos", PH = "Agenda de Hoy", BNC = "Bancos", IC = "Intercompany",
              PSV = "Pasivos", FC = "Pronósticos", RPT = "Reporte", GRUPO = "Grupo")
tiempos <- list()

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

visible_js <- function(sel) sprintf("(function(){ var a = document.querySelector(%s); return !!a && a.offsetParent !== null; })()",
                                    jsonlite::toJSON(sel, auto_unbox = TRUE))
esperar_visible <- function(sel, timeout_s) poll_until(function() isTRUE(tryCatch(ev(visible_js(sel)), error = function(x) FALSE)),
                                                       timeout_s = timeout_s, interval_s = 1)
clic <- function(sel) ev(sprintf("document.querySelector(%s).click(); true", jsonlite::toJSON(sel, auto_unbox = TRUE)))

# T126: the default week may hold nothing in dev's data, which ages (its SAP
# snapshot is from 25/09/2026; Monday 30/11 the week 30/11-06/12 was empty and
# the PDF answered 500). An empty week is a valid answer, checked: the server
# warns "Sin datos para el período" (Excel: "No hay datos para el período").
# Then the export is asked again for a fixed week that had rows in dev,
# 23-29/11/2026 (PERIODO_RESPALDO); if that one is empty too, the document's
# content is NO CUBIERTA -- printed, never a silent pass, not a failure.
PERIODO_RESPALDO <- c("2026-11-23", "2026-11-29")
periodo_flujo <- NULL   # NULL: the default week; c(desde, hasta): the one that had rows; "vacio": neither
SIN_DATOS_JS <- "Array.from(document.querySelectorAll('#shiny-notification-panel .shiny-notification')).map(function(e){ return (e.textContent||'').trim(); }).filter(function(t){ return t.indexOf('Sin datos para el per') >= 0 || t.indexOf('No hay datos para el per') >= 0; }).join(' | ')"
aviso_sin_datos <- function(timeout_s = 15) poll_until(function() nzchar(tryCatch(ev(SIN_DATOS_JS), error = function(x) "") %||% ""),
                                                      timeout_s = timeout_s, interval_s = 1)
limpiar_avisos <- function() ev("$('#shiny-notification-panel .shiny-notification').remove(); true")
# ARR_AVISOS=1 (VEL-403): every notification the page shows, even the ones
# limpiar_avisos() removes, is kept in sessionStorage (it survives the
# sign-in reload) and printed per run, with its class (error/warning/...).
# ARR_ESPERA_FINAL=<s>: after the run, hold the session that long (does
# app_audit stop retrying? does the log keep growing?).
AVISOS_JS <- "(function(){ function guarda(n){ if (!n.classList || !n.classList.contains('shiny-notification')) return;
  setTimeout(function(){ var a = JSON.parse(sessionStorage.getItem('hdAvisos') || '[]');
    a.push({t: new Date().toISOString().slice(11,19), c: n.className.replace('shiny-notification','').trim(), x: (n.textContent||'').replace(/\\s+/g,' ').trim().slice(0,160)});
    sessionStorage.setItem('hdAvisos', JSON.stringify(a)); }, 300); }
  function arranca(){ new MutationObserver(function(ms){ ms.forEach(function(m){ m.addedNodes.forEach(guarda); }); })
    .observe(document.body, {childList: true, subtree: true}); }
  if (document.body) arranca(); else document.addEventListener('DOMContentLoaded', arranca); })()"
avisos_vistos <- function() tryCatch(jsonlite::fromJSON(ev("sessionStorage.getItem('hdAvisos') || '[]'")), error = function(x) NULL)
# The export window's two dates, through the datepicker Shiny's dateInput
# binds (it listens to changeDate/change); a moment for the server to have them.
fijar_periodo <- function(p) {
  a <- as.integer(strsplit(p[1], "-")[[1]]); z <- as.integer(strsplit(p[2], "-")[[1]])
  ev(sprintf("(function(){ function f(id, y, m, d){ var i = document.querySelector('.modal.show #' + id + ' input');
       $(i).bsDatepicker('setUTCDate', new Date(Date.UTC(y, m - 1, d))); $(i).trigger('change'); }
     f('export_date_from', %d, %d, %d); f('export_date_to', %d, %d, %d); return true; })()", a[1], a[2], a[3], z[1], z[2], z[3]))
  Sys.sleep(2)
}
# The PDF link fetched as a click would (status, type, bytes in base64).
pedir_pdf <- function(et) {
  if (!ok(paste(et, "Flujo: the PDF link gets its download href"), poll_until(function() isTRUE(tryCatch(ev("((document.getElementById('btn_export_pdf') || {}).href || '').indexOf('/download/') >= 0"), error = function(x) FALSE)), timeout_s = 30, interval_s = 1))) return(NULL)
  r <- tryCatch(b$Runtime$evaluate(
    "(function(){ var a = document.getElementById('btn_export_pdf');
       return fetch(a.href, {credentials: 'same-origin'}).then(function(r){
         return r.arrayBuffer().then(function(buf){
           var u = new Uint8Array(buf), s = '', i;
           for (i = 0; i < u.length; i += 32768) s += String.fromCharCode.apply(null, u.subarray(i, i + 32768));
           return JSON.stringify({status: r.status, type: r.headers.get('content-type'), b64: btoa(s)});
         });
       }); })()", awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 240),
    error = function(x) { message("  ERROR: ", conditionMessage(x)); NULL })
  tryCatch(jsonlite::fromJSON(r$result$value), error = function(x) list(status = NA))
}

# Calendario -> Flujo de caja preview -> Exportar -> PDF, read back with pdftotext.
flujo_pdf <- function(et) {
  # Every way out closes the export window: one left open after an early
  # return hid the Excel step's button behind a stale copy (T126).
  on.exit(try(ev("$('.modal').modal('hide'); true"), silent = TRUE), add = TRUE)
  periodo_flujo <<- NULL
  n <- length(registro())
  ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
  if (!ok(paste(et, "Flujo: the Calendario shows the preview arrow"), esperar_visible(".cf-preview-toggle-btn", 90))) return()
  clic(".cf-preview-toggle-btn")
  ok(paste(et, "Flujo: the preview opens, with its Exportar button"), esperar_visible("#cfp-btn_export", 60))
  e <- errores(n); ok(paste(et, "Flujo: no new error opening the preview"), conectado() && !length(e)); mostrar(e)

  clic("#cfp-btn_export")
  if (!ok(paste(et, "Flujo: Exportar opens the export window"),
          poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('export_format')"), error = function(x) FALSE)),
                     timeout_s = 30, interval_s = 1))) return()
  ev("(function(){ var s = document.getElementById('export_format');
       if (s.selectize) s.selectize.setValue('pdf'); else $(s).val('pdf').trigger('change'); return true; })()")
  if (!ok(paste(et, "Flujo: choosing PDF shows its Exportar button"), esperar_visible("#btn_export_pdf", 30))) return()
  # The button is Shiny's download link; a headless session's own browser
  # context ignores download settings, so the page fetches the link itself:
  # the same request a click sends, served by the same downloadHandler.
  # Until Shiny binds the output the link has no download href, and fetching it returns the page (HTML).
  n <- length(registro())
  limpiar_avisos()
  res <- pedir_pdf(et); if (is.null(res)) return()
  if (!identical(as.integer(res$status), 200L)) {
    # T126: an empty default week -- the warning is the valid answer.
    if (!ok(sprintf("%s Flujo: the default week answers HTTP %s with «Sin datos para el período»", et, res$status %||% "?"),
            aviso_sin_datos())) { mostrar(errores(n)); return() }
    e <- errores(n); e <- e[!grepl("Sin datos para el per", e)]
    ok(paste(et, "Flujo: no other error for the empty week"), conectado() && !length(e)); mostrar(e)
    cat(sprintf("   (la semana por omisión no tiene filas en dev: reintento con %s..%s)\n", PERIODO_RESPALDO[1], PERIODO_RESPALDO[2]))
    fijar_periodo(PERIODO_RESPALDO)
    n <- length(registro()); limpiar_avisos()
    res <- pedir_pdf(et); if (is.null(res)) return()
    if (!identical(as.integer(res$status), 200L) && aviso_sin_datos()) {
      periodo_flujo <<- "vacio"
      cat(sprintf(" NO CUBIERTA: %s Flujo: el contenido del PDF (la semana %s..%s tampoco tiene filas en dev)\n",
                  et, PERIODO_RESPALDO[1], PERIODO_RESPALDO[2]))
      return()
    }
    periodo_flujo <<- PERIODO_RESPALDO
  }
  pdf <- file.path(tempdir(), "arranque_flujo.pdf")
  if (!is.null(res) && identical(as.integer(res$status), 200L)) writeBin(jsonlite::base64_dec(res$b64), pdf)
  es_pdf <- file.exists(pdf) && identical(readBin(pdf, "raw", 4L), charToRaw("%PDF"))
  if (!ok(sprintf("%s Flujo: the PDF downloads (HTTP %s, %s)", et, res$status %||% "?", res$type %||% "?"), es_pdf)) {
    mostrar(errores(n)); return()
  }
  texto <- tryCatch(system2(PDFTOTEXT, c("-layout", shQuote(pdf), "-"), stdout = TRUE, stderr = FALSE),
                    error = function(x) character())
  if (!ok(sprintf("%s Flujo: the PDF has text (%s, %d lines)", et, basename(pdf), length(texto)), length(texto) > 0L)) return()
  # [CAMBIA T55b] the amounts carry no "$" any more (monto_moneda(), whole
  # units): the three checks look for the figure itself, with or without one.
  compactos <- regmatches(texto, gregexpr("(?<![0-9,.])\\$? ?(-|−)?[0-9]+([.][0-9]+)? ?[KkMm]\\b", texto, perl = TRUE))
  compactos <- unlist(compactos)
  ok(sprintf("%s Flujo: no compact amounts in the PDF (%s)", et,
             if (length(compactos)) paste(utils::head(unique(compactos), 4), collapse = " ") else "none"),
     !length(compactos))
  completos <- unlist(regmatches(texto, gregexpr("(?<![0-9,.])(-|−)?[0-9]{1,3}(,[0-9]{3})+([.][0-9]{2})?", texto, perl = TRUE)))
  ok(sprintf("%s Flujo: full amounts in the PDF (e.g. %s)", et, paste(utils::head(unique(completos), 3), collapse = " ")),
     length(completos) > 0L)
  ceros <- unlist(regmatches(texto, gregexpr("(?<=\\s)0(?=\\s|$)", texto, perl = TRUE)))   # a cell that says just "0"
  ok(sprintf("%s Flujo: zeros show as 0 in the PDF (%d)", et, length(ceros)), length(ceros) > 0L)
  e <- errores(n); ok(paste(et, "Flujo: no new error exporting the PDF"), conectado() && !length(e)); mostrar(e)
  ev("$('.modal').modal('hide'); true")
  if (nzchar(Sys.getenv("ARR_REGISTRO"))) file.copy(pdf, file.path(Sys.getenv("ARR_REGISTRO"), "arranque_flujo.pdf"), overwrite = TRUE)
}

# Calendario -> Flujo de caja preview -> Exportar -> Excel: the workbook is
# built in a callr::r_bg child; "Seguir esperando" is clicked if the 60 s
# dialog shows; the ready link is fetched and must be a zip ("PK").
flujo_excel <- function(et) {
  n <- length(registro())
  ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
  # Right after the PDF the preview is still open (its arrow hidden): open it
  # only when its Exportar button is not already there.
  if (!esperar_visible("#cfp-btn_export", 5)) {
    if (!esperar_visible(".cf-preview-toggle-btn", 90)) return(invisible(ok(paste(et, "Excel: the preview arrow"), FALSE)))
    clic(".cf-preview-toggle-btn")
    if (!esperar_visible("#cfp-btn_export", 60)) return(invisible(ok(paste(et, "Excel: the preview opens"), FALSE)))
  }
  Sys.sleep(2)   # the PDF's export window is closing; its hidden copy is still in the page
  clic("#cfp-btn_export")
  if (!poll_until(function() isTRUE(tryCatch(ev("!!document.querySelector('.modal.show #export_format')"), error = function(x) FALSE)),
                  timeout_s = 30, interval_s = 1)) return(invisible(ok(paste(et, "Excel: the export window"), FALSE)))
  ev("(function(){ var s = document.querySelector('.modal.show #export_format');
       if (s.selectize) s.selectize.setValue('xlsx'); else $(s).val('xlsx').trigger('change'); return true; })()")
  if (!ok(paste(et, "Excel: choosing Excel shows its Exportar button"), esperar_visible("#btn_trigger_xlsx", 30))) return()
  # T126: the period the PDF step found with rows (NULL: the default week).
  if (is.character(periodo_flujo) && length(periodo_flujo) == 2L) fijar_periodo(periodo_flujo)
  limpiar_avisos()
  clic("#btn_trigger_xlsx")
  if (identical(periodo_flujo, "vacio")) {
    ok(paste(et, "Excel: an empty period warns «No hay datos para el período»"), aviso_sin_datos(120))
    cat(sprintf(" NO CUBIERTA: %s Excel: el contenido del libro (sin filas en dev)\n", et))
    ev("$('.modal').modal('hide'); true"); return()
  }
  listo_js <- "((document.getElementById('btn_download_excel_ready') || {}).href || '').indexOf('/download/') >= 0"
  error_js <- "Array.from(document.querySelectorAll('#shiny-notification-panel .shiny-notification-error')).map(function(e){ return (e.textContent||'').trim(); }).join(' | ')"
  t0 <- Sys.time()
  listo <- poll_until(function() {
    if (isTRUE(tryCatch(ev("(function(){ var a = document.getElementById('btn_xl_continue'); return !!a && a.offsetParent !== null; })()"), error = function(x) FALSE)))
      clic("#btn_xl_continue")
    isTRUE(tryCatch(ev(listo_js), error = function(x) FALSE)) || nzchar(tryCatch(ev(error_js), error = function(x) "") %||% "")
  }, timeout_s = 320, interval_s = 2) && isTRUE(tryCatch(ev(listo_js), error = function(x) FALSE))
  t_gen <- as.numeric(Sys.time() - t0, units = "secs")
  if (!ok(sprintf("%s Excel: the workbook is built (%.0f s)", et, t_gen), listo)) {
    mostrar(tryCatch(ev(error_js), error = function(x) "?"))
    mostrar(grep("\\[EXCEL\\]", registro(), value = TRUE))   # the child's real error, when the app logs it
    mostrar(errores(n)); ev("$('.modal').modal('hide'); true"); return()
  }
  r <- tryCatch(b$Runtime$evaluate(
    "(function(){ var a = document.getElementById('btn_download_excel_ready');
       return fetch(a.href, {credentials: 'same-origin'}).then(function(r){ return r.arrayBuffer().then(function(buf){
         var u = new Uint8Array(buf.slice(0, 4)); return JSON.stringify({status: r.status, size: buf.byteLength, head: String.fromCharCode.apply(null, u)}); }); }); })()",
    awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 120), error = function(x) NULL)
  res <- tryCatch(jsonlite::fromJSON(r$result$value), error = function(x) NULL)
  ok(sprintf("%s Excel: it downloads as a workbook (HTTP %s, %s bytes)", et, res$status %||% "?", res$size %||% "?"),
     identical(as.integer(res$status), 200L) && startsWith(res$head %||% "", "PK"))
  e <- errores(n); ok(paste(et, "Excel: no new error exporting"), conectado() && !length(e)); mostrar(e)
  ev("$('.modal').modal('hide'); true")
}

for (modo in modos) for (quien in quienes) {
  et <- sprintf("[%s · %s]", modo, quien)
  cat(sprintf("\n── %s ──\n", et))
  if (!is.null(app)) { try(b$close(), silent = TRUE); b <- NULL; stop_bg_app(app); app <- NULL }
  t_arranque <- Sys.time()
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "%s", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                       modo, raiz, repo), PORT, timeout_s = 300),
                  error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok(paste(et, "the real app starts on dev"), !is.null(app))) next
  t_proceso <- as.numeric(Sys.time() - t_arranque, units = "secs")
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$addScriptToEvaluateOnNewDocument(source = AMPLIA_BUFER_JS))   # before the page loads
  if (nzchar(Sys.getenv("ARR_AVISOS"))) invisible(b$Page$addScriptToEvaluateOnNewDocument(source = AVISOS_JS))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  ok(paste(et, "the sign-in form shows"),
     poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60))

  u <- usuarios[[quien]]
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  Sys.sleep(0.5)
  t_entrada <- Sys.time()
  ev("document.getElementById('auth-go_auth').click(); true")
  n_antes <- length(registro())

  # A session that died can't finish loading: stop waiting at the first error
  # in R's output. (Not on a dropped connection: signing in reloads the page,
  # so the socket drops for a moment by design.)
  poll_until(function() dentro() || length(errores()) > 0L, timeout_s = LIMITE, interval_s = 1)
  t_vio_dentro <- Sys.time()
  t_dentro <- as.numeric(t_vio_dentro - t_entrada, units = "secs")
  poll_until(function() carga_terminada(t_vio_dentro) || length(errores()) > 0L,
             timeout_s = max(1, LIMITE - t_dentro), interval_s = 1)
  terminada <- carga_terminada(t_vio_dentro)
  t_carga <- as.numeric(Sys.time() - t_entrada, units = "secs")
  tiempos[[et]] <- c(proceso = round(t_proceso), dentro = round(t_dentro), carga = round(t_carga))
  ok(paste(et, "signed in: the sign-in form is gone and the app is there"), dentro())
  ok(sprintf("%s the loading screen reaches 100%% and goes (%.0f s; it stood at %s)", et, t_carga, pct()), terminada)
  Sys.sleep(5)   # what the first flush queued after the overlay went
  ok(paste(et, "the session is still connected"), conectado())
  e <- errores(); ok(paste(et, "no 'Warning: Error in' / 'Execution halted' in the R output"), !length(e)); mostrar(e)
  # Every stylesheet and script of the app's own the page asks for answers
  # 200 (TEMA, 2026-11-19): a branch that adds www/x.css, run from another
  # checkout, used to get a 404 nobody saw.
  # The status the browser itself got (Resource Timing's responseStatus), read
  # synchronously: asking the app again from R timed out while it was busy.
  # A failure to read is a FAIL with its message, never "0 resources".
  recursos <- tryCatch(unlist(jsonlite::fromJSON(ev(ESTADO_RECURSOS_JS))),
                       error = function(x) { message("  ERROR reading resources: ", conditionMessage(x)); character() })
  malos <- recursos[!grepl("^(200|304) ", recursos)]
  ok(sprintf("%s every local stylesheet and script answers 200 (%d asked)", et, length(recursos)),
     length(recursos) > 5L && !length(malos)); mostrar(malos)

  # Panorama is every client tier's home screen (Luis, 2026-11-10; on since
  # B4). Staff at home land on Grupo instead (app.R moves them there).
  if (identical(quien, "cliente")) {
    poll_until(function() identical(tryCatch(ev("(function(){ var a = document.querySelector('.navbar .nav-link.active');
      return a ? a.getAttribute('data-value') : ''; })()"), error = function(x) ""), "PAN"), timeout_s = 30, interval_s = 1)
    activa <- tryCatch(ev("(function(){ var a = document.querySelector('.navbar .nav-link.active');
      return a ? a.getAttribute('data-value') : ''; })()"), error = function(x) "")
    ok(sprintf("%s the client lands on Panorama (it is home)", et), identical(activa, "PAN"))
  }

  # The server reveals the tabs a user may see after the overlay goes (GRUPO
  # for staff, app.R): give it a moment on a busy machine.
  poll_until(function() isTRUE(tryCatch(ev(sprintf("[%s].some(function(v){
      var a = document.querySelector(\".nav-link[data-value='\" + v + \"']\"); return !!a && a.offsetParent !== null; })",
      paste0("'", names(PESTANAS), "'", collapse = ","))), error = function(x) FALSE)), timeout_s = 60, interval_s = 1)
  probadas <- 0L
  for (v in names(PESTANAS)) {
    visible <- isTRUE(tryCatch(ev(sprintf("(function(){ var a = document.querySelector(\".nav-link[data-value='%s']\");
      return !!a && a.offsetParent !== null; })()", v)), error = function(x) FALSE))
    if (!visible) { cat(sprintf("   (pestaña %s no visible para %s)\n", PESTANAS[[v]], quien)); next }
    probadas <- probadas + 1L
    n <- length(registro())
    ev(sprintf("document.querySelector(\".nav-link[data-value='%s']\").click(); true", v))
    Sys.sleep(4)
    e <- errores(n)
    ok(sprintf("%s %s opens with no new error and the session alive", et, PESTANAS[[v]]), conectado() && !length(e)); mostrar(e)
  }
  if (!ok(sprintf("%s at least one main tab was there to open (%d)", et, probadas), probadas > 0L))
    cat("      | pestañas en la página:", tryCatch(ev("Array.from(document.querySelectorAll('.nav-link[data-value]')).map(function(a){
      var s = getComputedStyle(a); return a.getAttribute('data-value') + '(' + s.display + ',' + (a.offsetParent ? 'en' : 'sin') + ' offsetParent)'; }).join(' ')"),
      error = function(x) "?"), "\n")
  if (identical(quien, "cliente") && identical(modo, "normal")) { flujo_pdf(et); flujo_excel(et) }
  if (isTRUE(tryCatch(ev("!!document.getElementById('btn_settings')"), error = function(x) FALSE))) {
    n <- length(registro())
    ev("document.getElementById('btn_settings').click(); true"); Sys.sleep(4)
    e <- errores(n)
    ok(paste(et, "Ajustes opens with no new error and the session alive"), conectado() && !length(e)); mostrar(e)
    ev("$('.modal').modal('hide'); true")
  }
  espera <- as.numeric(Sys.getenv("ARR_ESPERA_FINAL", "0"))
  if (espera > 0) {
    cat(sprintf("   (sosteniendo la sesión %0.f s)\n", espera))
    n_espera <- length(registro())
    Sys.sleep(espera)
    ok(paste(et, "after the final hold the session is still connected"), conectado())
    e <- errores(n_espera); ok(paste(et, "during the final hold: no new error in the R output"), !length(e)); mostrar(e)
    en_espera <- registro(); en_espera <- en_espera[seq_along(en_espera) > n_espera]
    cat(sprintf("   durante la espera: %d líneas nuevas de R, %d escrituras negadas\n", length(en_espera),
                sum(grepl("[ARRANQUE] escritura negada", en_espera, fixed = TRUE))))
  }
  if (nzchar(Sys.getenv("ARR_AVISOS"))) {
    av <- avisos_vistos()
    cat(sprintf("   avisos vistos: %d\n", if (is.data.frame(av)) nrow(av) else 0L))
    if (is.data.frame(av) && nrow(av)) cat(sprintf("      | %s [%s] %s\n", av$t, av$c, av$x), sep = "")
    reg <- registro()
    neg <- sub(".*escritura negada ", "", grep("\\[ARRANQUE\\] escritura negada", reg, value = TRUE))
    cat(sprintf("   escrituras negadas: %d\n", length(neg)))
    if (length(neg)) { tn <- sort(table(neg), decreasing = TRUE); cat(sprintf("      | %4d %s\n", as.integer(tn), names(tn)), sep = "") }
    cat(sprintf("   app_audit: %d flush fallidos, %d lotes descartados; registro de R: %d líneas, %.0f KB\n",
                sum(grepl("[APP_AUDIT] flush failed", reg, fixed = TRUE)),
                sum(grepl("[APP_AUDIT] Gave up", reg, fixed = TRUE)),
                length(reg), sum(nchar(reg, type = "bytes") + 1) / 1024))
  }
  escrituras <- grep("\\[ARRANQUE\\] escritura omitida", registro(), value = TRUE)
  cat(sprintf("   (%d escritura(s) que la app intentó y la prueba no dejó llegar a S3)\n", length(escrituras)))
  fuera <- t15_no_aceptadas(escrituras)
  if (identical(modo, "vacio")) {   # the empty tenant's own first-run writes (ACEPTADAS_T15_VACIO)
    fuera <- intersect(fuera, t15_no_aceptadas(escrituras, aceptadas = ACEPTADAS_T15_VACIO))
  } else {                          # a client's first opening of the Agenda (T197): HEAD 404 only
    primera <- t15_primera_vez(fuera)
    if (length(primera)) cat(sprintf("   primera vez aceptada (no existía en %s): %s\n", Sys.getenv("S3_BUCKET"),
                                     paste(sort(primera), collapse = ", ")))
    fuera <- fuera[!fuera %in% primera]
  }
  ok(sprintf("%s every write the app tried is an accepted one (ACEPTADAS_T15)%s", et,
             if (length(fuera)) paste0(" -- no aceptadas: ", paste(unique(fuera), collapse = ", ")) else ""), !length(fuera))
  # ARR_REGISTRO=<folder> keeps the app's R output per mode, to see where the time goes.
  if (nzchar(Sys.getenv("ARR_REGISTRO")))
    writeLines(registro(), file.path(Sys.getenv("ARR_REGISTRO"), sprintf("arranque_%s_%s.log", modo, quien)))
}

cat("\nTiempos (s): proceso = arranque de R hasta servir; dentro = de 'Entrar' a la app en pantalla;",
    "carga = de 'Entrar' a la pantalla de carga fuera\n")
for (k in names(tiempos)) cat(sprintf("  %-22s proceso %4.0f   dentro %4.0f   carga %4.0f\n", k,
                                      tiempos[[k]][["proceso"]], tiempos[[k]][["dentro"]], tiempos[[k]][["carga"]]))
cat("\nLogs del servidor (ARR_REGISTRO):", Sys.getenv("ARR_REGISTRO"), "\n")
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
