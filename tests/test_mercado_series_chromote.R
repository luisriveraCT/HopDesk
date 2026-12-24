# =============================================================================
# tests/test_mercado_series_chromote.R  -- NEEDS THE CHROME TURN
# «Series de mercado» (Ajustes, staff) in the REAL app against dev
# (tests/helpers/arranque_app.R: every S3 write is a no-op), at Luis's
# 1293x632. What only a browser shows (SERIES_MERCADO_pantalla_paso0.md):
#   S1  staff: the hub has «Series de mercado»; the panel opens with its
#       table, source, code and «Revisar»; no raw keys, no horizontal scroll;
#   S2  a malformed code says so without a child;
#   S3  an ECB series not in the catalog: «Revisando...», then its title,
#       frequency, last date and licence, and «Agregar»;
#   S4  FRED without a key in this process (the test environment removes it):
#       «sin configurar», no «Agregar»;
#   S5  «Agregar» answers at once and the history child ends with a notice
#       naming the series (written nowhere: the harness cancels writes, so
#       here it is always «no se pudo cargar»; the write is 3.13 of
#       tests/test_mercado_series_extra.R);
#   C1  a client: no button in the hub, and sending its input opens nothing.
# Run with cwd = this checkout, through entorno_pruebas.R (dev, test users):
#   Rscript --vanilla -e 'source("C:/Users/luisr/hopdesk_coord/tablas/scripts/entorno_pruebas.R"); source("tests/test_mercado_series_chromote.R")'
# Without the test users: SKIP, exit status 2.
# =============================================================================
cat("=== test_mercado_series_chromote ===\n\n")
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
if (!identical(Sys.getenv("S3_BUCKET"), "antiguedad-rds-dev") || identical(Sys.getenv("HOPDESK_PRODUCTION"), "1")) {
  cat("SKIP: no es el bucket de dev.\n"); quit(status = 3L)
}
source("tests/helpers/live_app_harness.R")
raiz <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("MSER_CAPTURAS", "")
if (nzchar(capturas)) unlink(list.files(capturas, pattern = "^mser_.*[.]png$", full.names = TRUE))
app <- NULL; b <- NULL
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); b <<- NULL; stop_bg_app(app); app <<- NULL }

ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE, awaitPromise = TRUE, timeout = 60000)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
pausa <- function(s) { fin <- Sys.time() + s; while (Sys.time() < fin) later::run_now(0.2) }
espera <- function(cond, timeout_s = 20)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.3)
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  s <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(s$data), file.path(capturas, nombre))
}
arrancar <- function() {
  limpiar()
  puerto <- httpuv::randomPort()
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                        raiz, raiz), puerto, timeout_s = 400, www = file.path(raiz, "www")),
                   error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(NULL)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  puerto
}
CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
  var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
  var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
entrar <- function(puerto, quien) {
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE, timeout_ = 180))
  if (!espera(function() ev("!!document.getElementById('auth-user_id')"), 120)) return(FALSE)
  u <- usuarios[[quien]]
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
  pausa(0.5)
  ev("document.getElementById('auth-go_auth').click(); true")
  r <- espera(function() ev(CARGA_JS), 300)
  pausa(4)
  r && !isTRUE(ev("(function(){ var f = document.getElementById('auth-user_id'); return !!f && f.offsetParent !== null; })()"))
}
abrir_ajustes <- function() {
  ev("Shiny.setInputValue('btn_settings', Math.random(), {priority: 'event'}); true")
  espera(function() ev("!!document.querySelector('.modal.show .settings-hub')"), 30)
}
texto <- function(id) ev(sprintf("(document.getElementById('%s')||{innerText:''}).innerText", id))
notas <- function() ev("(document.getElementById('shiny-notification-panel')||{innerText:''}).innerText")
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1")
modal_cabe <- function() ev("(function(){ var d = document.querySelector('.modal.show .modal-dialog'); if (!d) return false;
  var r = d.getBoundingClientRect(); return r.left >= 0 && r.right <= window.innerWidth + 1; })()")
llaves_crudas <- function() ev("(function(){ var m = document.querySelector('.modal.show'); return m ? (m.innerText.match(/tablas[.][a-z_.]+/g) || []) : []; })()")
revisar <- function(fuente, codigo) {
  ev(sprintf("(function(){ document.getElementById('mser_fuente').selectize.setValue(%s);
      var c = document.getElementById('mser_codigo'); $(c).val(%s).trigger('change'); return true; })()",
     jsonlite::toJSON(fuente, auto_unbox = TRUE), jsonlite::toJSON(codigo, auto_unbox = TRUE)))
  pausa(0.8)
  ev("document.getElementById('mser_revisar').click(); true")
}
ver <- function(x) cat("    ", gsub("\n", " | ", paste(x, collapse = " ")), "\n")

resultado <- tryCatch({
  # ── Staff ──────────────────────────────────────────────────────────────────
  puerto <- arrancar()
  ok("la app real arranca contra dev", !is.null(puerto))
  if (is.null(puerto)) stop("sin app")
  ok("staff entra", entrar(puerto, "staff"))
  ok("S1 Ajustes abre", abrir_ajustes())
  ok("S1 el hub tiene «Series de mercado»", ev("!!document.getElementById('stg_btn_mercado_series')"))
  ver(texto("stg_btn_mercado_series"))
  ev("document.getElementById('stg_btn_mercado_series').click(); true")
  ok("S1 el panel abre con su tabla", espera(function() ev("!!window.HDT && !!document.getElementById('mercado_series_t-hdt') && !!HDT.estado('mercado_series_t-hdt')"), 30))
  pausa(1.5)
  ok("S1 fuente, código y «Revisar» visibles",
     ev("['mser_fuente','mser_codigo','mser_revisar','mser_desactivar'].every(function(i){ var e = document.getElementById(i); return !!e; })"))
  est <- ev("HDT.estado('mercado_series_t-hdt')")
  ver(c("filas visibles:", length(unlist(est$visibles))))
  ok("S1 la tabla trae el catálogo (usd_mxn, wti, oro)", all(c("usd_mxn", "wti", "oro") %in% unlist(est$visibles)))
  ver(texto("settings_panel"))
  ok("S1 sin aviso de lectura fallida", !nzchar(trimws(texto("mser_estado"))))
  ok("S1 sin llaves crudas", length(unlist(llaves_crudas())) == 0L)
  ok("S1 sin scroll horizontal", sin_scroll_h())
  ok("S1 la ventana cabe a lo ancho", modal_cabe())
  foto("mser_1_panel.png")

  revisar("fred", "ab$c")
  ok("S2 un código mal formado se avisa", espera(function() nzchar(trimws(texto("mser_revision"))), 10))
  ver(texto("mser_revision"))
  ok("S2 sin «Agregar»", !ev("!!document.getElementById('mser_agregar')"))
  foto("mser_2_codigo.png")

  revisar("ecb", "EXR/D.NOK.EUR.SP00.A")
  ok("S3 «Consultando la fuente...» mientras el proceso hijo trabaja",
     espera(function() grepl("Consultando", texto("mser_revision"), fixed = TRUE), 10))
  ver(texto("mser_revision"))
  ok("S3 la revisión del BCE termina con «Agregar»", espera(function() ev("!!document.getElementById('mser_agregar')"), 130))
  ver(texto("mser_revision"))
  ok("S3 sin llaves crudas", length(unlist(llaves_crudas())) == 0L)
  ok("S3 sin scroll horizontal", sin_scroll_h())
  foto("mser_3_bce_ok.png")

  revisar("fred", "DEXBZUS")
  ok("S4 FRED sin llave en este proceso da un aviso", espera(function() grepl("alert", ev("(document.getElementById('mser_revision')||{innerHTML:''}).innerHTML")), 130))
  ver(texto("mser_revision"))
  ok("S4 sin «Agregar»", !ev("!!document.getElementById('mser_agregar')"))
  foto("mser_4_fred_sin_llave.png")

  revisar("ecb", "EXR/D.NOK.EUR.SP00.A")
  ok("S5 la revisión vuelve a dar «Agregar»", espera(function() ev("!!document.getElementById('mser_agregar')"), 130))
  antes <- notas()
  ev("document.getElementById('mser_agregar').click(); true")
  ok("S5 «Agregar» avisa en seguida", espera(function() !identical(notas(), antes) && nzchar(notas()), 15))
  ver(notas())
  foto("mser_5_agregada.png")
  ok("S5 la carga de la historia termina con un aviso",
     espera(function() grepl("datos cargados|no se pudo cargar", notas()), 150))
  # Here the history cannot be written: the harness cancels the catalog's
  # write, so the new id is in no saved catalog and mercado_serie_agregar()
  # refuses it («no se pudo cargar»). The write itself is checked with the
  # in-memory store in tests/test_mercado_series_extra.R (3.13, 3.14).
  ok("S5 el segundo aviso nombra la serie", grepl("ecb_exr_d_nok_eur_sp00_a", notas(), fixed = TRUE))
  ver(notas())
  foto("mser_5_cargada.png")

  # ── Client ─────────────────────────────────────────────────────────────────
  limpiar()
  puerto <- arrancar()
  ok("C1 la app arranca otra vez", !is.null(puerto))
  if (is.null(puerto)) stop("sin app")
  ok("C1 el cliente entra", entrar(puerto, "cliente"))
  ok("C1 Ajustes abre", abrir_ajustes())
  ok("C1 sin «Series de mercado» en el hub", !ev("!!document.getElementById('stg_btn_mercado_series')"))
  ev("Shiny.setInputValue('stg_btn_mercado_series', 1, {priority: 'event'}); true")
  pausa(3)
  ok("C1 mandar el input a mano no abre el panel", !ev("!!document.getElementById('mser_codigo')"))
  foto("mser_6_cliente.png")
  TRUE
}, error = function(e) { message("  ERROR: ", conditionMessage(e)); .fail <<- .fail + 1L; FALSE },
   finally = limpiar())

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
