# =============================================================================
# tests/test_multifirma_intervencion_chromote.R  -- NEEDS THE CHROME TURN
# Multifirma, rama 5 (la intervención de HopDesk), en la app REAL contra dev,
# de punta a punta, a 1293x632.
#
# La app corre con tests/helpers/arranque_app.R, ARR_ESCRIBIBLE=networks y
# ARR_ESCRIBIBLE_HD=multifirma_intervenciones.rds: lo que escribe en networks/
# de dev y en hd-admin/multifirma_intervenciones.rds de dev pasa de verdad
# (para releerlo); todo lo demás se anula. networks/ se respalda antes y se
# restaura después, byte por byte; la llave de hd-admin se restaura, o se borra
# si no existía.
#
# Siembra: multifirma encendida en networks con «nadie puede cambiarla», 2 de 3
# firmantes (el usuario cliente de prueba y dos cuentas más del cliente).
#   I1  en la tarjeta, el firmante pide la intervención (vuelve a «los
#       firmantes»): queda como propuesta y se abre su firma, que cancela;
#   I2  la prueba agrega en dev la firma de otro firmante; en la tarjeta el
#       usuario firma la propuesta y, con las 2 firmas, la solicitud llega a
#       HopDesk: lo avisa, y en hd-admin de dev hay una intervención caso A
#       «pedida» de networks; la configuración del cliente no cambió;
#   I3  la autorización la da el nivel tope, que la prueba no tiene: se pone en
#       dev igual que modificar_multifirma_intervencion_autorizar() (el usuario
#       de staff de prueba como quien aplica, 72 h de aviso). La ventana de
#       autorizar está cubierta en tests/test_multifirma_intervencion_staff.R;
#   I4  el usuario de staff de prueba entra: en Usuarios › Accesos de Salto ve
#       la solicitud autorizada con su detalle, no ve «Autorizar» (no es el
#       nivel tope), y «Aplicar» durante el aviso solo avisa; nada cambia;
#   I5  el usuario cliente vuelve a entrar, ve la intervención en la tarjeta,
#       la objeta, y en dev queda cancelada; la configuración sigue igual;
#   G   sin llaves crudas ni scroll horizontal en cada paso, sin errores en el
#       registro, y las únicas escrituras reales fueron a networks/ y a la
#       llave de hd-admin.
# Credenciales: las de entorno_pruebas.R (nunca se imprimen). Sin ellas: SKIP,
# estado 2. Correr con cwd = este checkout:
#   Rscript --vanilla -e 'source("C:/Users/luisr/hopdesk_coord/tablas/scripts/entorno_pruebas.R"); source("tests/test_multifirma_intervencion_chromote.R")'
# MF_CAPTURAS=<carpeta> guarda capturas.
# =============================================================================
cat("=== test_multifirma_intervencion_chromote ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
U <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
S <- c(user = Sys.getenv("HOPDESK_TEST_USER"), pass = Sys.getenv("HOPDESK_TEST_PASS"))
if (!all(nzchar(c(U, S)))) { cat("SKIP: faltan las credenciales de prueba (cliente y staff). Esta prueba NO pasó: no se corrió.\n"); quit(status = 2L) }
DEV <- "antiguedad-rds-dev"; CID <- "networks"; HD <- "hd-admin"; KEY_HD <- paste0(HD, "/multifirma_intervenciones.rds")
if (!identical(Sys.getenv("S3_BUCKET"), DEV) || identical(Sys.getenv("HOPDESK_PRODUCTION"), "1")) {
  cat("SKIP: no es el bucket de dev.\n"); quit(status = 3L)
}
suppressPackageStartupMessages(library(aws.s3))
raiz <- normalizePath(".", winslash = "/")
source("tests/helpers/live_app_harness.R")
capturas <- Sys.getenv("MF_CAPTURAS", "")
callado <- function(expr) { x <- NULL; utils::capture.output(x <- suppressMessages(suppressWarnings(expr))); x }
leer_dev <- function(archivo) callado(tryCatch(s3readRDS(paste0(CID, "/", archivo), bucket = DEV), error = function(e) NULL))
escribir_dev <- function(x, archivo) invisible(callado(s3saveRDS(x, object = paste0(CID, "/", archivo), bucket = DEV)))
ints_dev <- function() callado(tryCatch(s3readRDS(KEY_HD, bucket = DEV), error = function(e) NULL))

# ── Respaldo y restauración de networks/ y de la llave de hd-admin en dev ───
listar <- function() {
  l <- callado(get_bucket_df(DEV, prefix = paste0(CID, "/"), max = Inf))
  stats::setNames(as.character(l$ETag), l$Key)
}
etag_hd <- function() {
  l <- callado(get_bucket_df(DEV, prefix = KEY_HD, max = 10))
  e <- as.character(l$ETag[l$Key %in% KEY_HD]); if (length(e)) e[1] else NA_character_
}
respaldo_etags <- listar()
stopifnot("networks/ en dev demasiado grande para respaldar" = length(respaldo_etags) > 0L && length(respaldo_etags) < 500L)
respaldo <- lapply(names(respaldo_etags), function(k) callado(get_object(k, bucket = DEV)))
names(respaldo) <- names(respaldo_etags)
hd_etag0 <- etag_hd()
hd_respaldo <- if (is.na(hd_etag0)) NULL else callado(get_object(KEY_HD, bucket = DEV))
cat(sprintf("respaldo: %d objetos de %s/ en dev; la llave de %s %s\n", length(respaldo), CID, HD,
            if (is.na(hd_etag0)) "no existía (se borrará al final)" else "existía (se restaurará)"))
restaurado <- FALSE
restaurar <- function() {
  if (restaurado) return(invisible(TRUE))
  ahora <- tryCatch(listar(), error = function(e) NULL)
  if (is.null(ahora)) { cat(" FAIL: no se pudo listar networks/ para restaurar\n"); return(invisible(FALSE)) }
  nuevos  <- setdiff(names(ahora), names(respaldo_etags))
  cambian <- names(respaldo_etags)[is.na(ahora[names(respaldo_etags)]) | ahora[names(respaldo_etags)] != respaldo_etags]
  for (k in nuevos) callado(delete_object(k, bucket = DEV))
  for (k in cambian) callado(put_object(respaldo[[k]], object = k, bucket = DEV))
  if (is.na(hd_etag0)) { if (!is.na(etag_hd())) callado(delete_object(KEY_HD, bucket = DEV)) }
  else if (!identical(etag_hd(), hd_etag0)) callado(put_object(hd_respaldo, object = KEY_HD, bucket = DEV))
  despues <- listar()
  igual <- setequal(names(despues), names(respaldo_etags)) && identical(unname(despues[names(respaldo_etags)]), unname(respaldo_etags))
  igual_hd <- identical(etag_hd(), hd_etag0)
  cat(sprintf("restauración: %d restaurados, %d borrados; networks/ igual que antes: %s; la llave de %s igual que antes: %s\n",
              length(cambian), length(nuevos), igual, HD, igual_hd))
  restaurado <<- isTRUE(igual) && isTRUE(igual_hd)
  invisible(restaurado)
}
app <- NULL; b <- NULL
cerrar_b <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); b <<- NULL }
limpiar <- function() { cerrar_b(); stop_bg_app(app); app <<- NULL }

resultado <- tryCatch({   # la siembra también: si algo falla, se restaura igual
# ── Siembra ─────────────────────────────────────────────────────────────────
iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
usuarios <- leer_dev("usuarios.rds")
stopifnot(is.data.frame(usuarios))
yo <- tolower(U[["user"]]); staff_yo <- tolower(S[["user"]])
vivos <- usuarios[!(usuarios$activo %in% FALSE) & !(usuarios$deleted %in% TRUE), , drop = FALSE]
sys.source("R/tier_registry.R", envir = (niv <- new.env()))
otros <- setdiff(tolower(vivos$username[vivos$tier %in% niv$niveles_cliente()]), yo)
stopifnot("faltan dos cuentas vivas más en networks para firmar" = length(otros) >= 2L, yo %in% tolower(vivos$username))
FIRMANTES <- c(yo, otros[1:2]); OTRO <- otros[1]
firmantes_df <- data.frame(usuario = FIRMANTES, obligatorio = FALSE, acepto_en = iso(Sys.time() - 86400),
                           suspendido_en = NA_character_, stringsAsFactors = FALSE)
CFG0 <- data.frame(id = "config", estado = "encendida", m = 2L, acciones = '["cuentas_bancarias"]',
                   quien_cambia = "nadie",
                   firmantes = as.character(jsonlite::toJSON(firmantes_df, dataframe = "rows", na = "null", null = "null")),
                   armado_vence_en = as.POSIXct(NA, tz = "UTC"), cambiada_por = yo,
                   cambiada_en = as.POSIXct(Sys.time() - 86400, tz = "UTC"), stringsAsFactors = FALSE)
escribir_dev(CFG0, "multifirma.rds")
if (!is.null(leer_dev("multifirma_propuestas.rds"))) callado(delete_object(paste0(CID, "/multifirma_propuestas.rds"), bucket = DEV))
# Una intervención abierta de networks en dev (de otra corrida) bloquearía la
# solicitud: la prueba arranca sin ellas. La llave se restaura al final.
ints0 <- ints_dev()
if (is.data.frame(ints0) && any(ints0$client_id %in% CID)) callado(s3saveRDS(ints0[!ints0$client_id %in% CID, , drop = FALSE], object = KEY_HD, bucket = DEV))
cat(sprintf("siembra: multifirma 2 de %d en %s, «nadie puede cambiarla»\n", length(FIRMANTES), CID))
cfg_dev <- function() leer_dev("multifirma.rds")
cfg_igual <- function() { x <- cfg_dev(); is.data.frame(x) && identical(x$quien_cambia, "nadie") && identical(x$firmantes, CFG0$firmantes) }
props_dev <- function() { x <- leer_dev("multifirma_propuestas.rds"); if (is.data.frame(x)) x else data.frame(accion = character(), estado = character(), firmas = character()) }
prop_int <- function() { p <- props_dev(); p[p$accion %in% "intervencion", , drop = FALSE] }
firmas_de <- function(p) if (!nrow(p) || is.na(p$firmas[1]) || !nzchar(p$firmas[1])) data.frame() else {
  x <- jsonlite::fromJSON(p$firmas[1]); if (is.data.frame(x)) x else data.frame() }
int_net <- function() { x <- ints_dev(); if (is.data.frame(x)) x[x$client_id %in% CID, , drop = FALSE] else data.frame() }

# ── La app y el navegador ───────────────────────────────────────────────────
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
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores  <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L) b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]],
  button = if (tipo == "mouseMoved" && !botones) "none" else "left", buttons = botones, clickCount = 1L)
clic <- function(js_el) { p <- centro(js_el); raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); pausa(0.4) }
existe <- function(css) isTRUE(ev(sprintf("!!document.querySelector(%s)", jsonlite::toJSON(css, auto_unbox = TRUE))))
visible <- function(css) isTRUE(ev(sprintf("(function(){ var e = document.querySelector(%s); return !!e && e.offsetParent !== null; })()",
                                           jsonlite::toJSON(css, auto_unbox = TRUE))))
texto <- function(id) ev(sprintf("(document.getElementById('%s')||{innerText:''}).innerText", id))
notas <- function() ev("(document.getElementById('shiny-notification-panel')||{innerText:''}).innerText")
quitar_notas <- function() ev("(function(){ document.querySelectorAll('#shiny-notification-panel .shiny-notification').forEach(function(n){ n.remove(); }); return true; })()")
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1")
llaves_crudas <- function() ev("(function(){ var m = document.querySelector('.modal.show') || document.body; return (m.innerText.match(/tablas[.][a-z_.]+|[{][a-z_]+[}]/g) || []); })()")
limpio <- function(paso) {
  ok(paste(paso, "sin llaves crudas ni huecos sin llenar"), length(unlist(llaves_crudas())) == 0L)
  ok(paste(paso, "sin scroll horizontal"), sin_scroll_h())
}
ES <- jsonlite::fromJSON("www/i18n/es.json")
tx <- function(k) { s <- ES[[k]]; stopifnot(!is.null(s)); sub("\\{[a-z_]+\\}.*$", "", s) }   # el texto hasta su primer hueco
poner <- function(id, valor) ev(sprintf("(function(){ var e = document.getElementById('%s'); $(e).val(%s).trigger('change'); return true; })()",
                                       id, jsonlite::toJSON(valor, auto_unbox = TRUE)))
firma_abierta <- function() existe(".modal.show #mfc_pwd")
firmar_con <- function(pwd) {
  poner("mfc_pwd", pwd); pausa(0.6)
  ev("document.getElementById('mfc_firma_ok').click(); true")
}
TP <- "mfc_propuestas_t-hdt"; TI <- "mfc_intervenciones_t-hdt"
vis_de <- function(t) unlist(ev(sprintf("(window.HDT && HDT.estado('%s') || {}).visibles || []", t)))
abrir_tarjeta <- function() {
  ev("Shiny.setInputValue('btn_settings', Math.random(), {priority: 'event'}); true")
  if (!espera(function() existe(".modal.show .settings-hub"), 30)) return(FALSE)
  if (!existe("#stg_btn_multifirma")) return(FALSE)
  ev("document.getElementById('stg_btn_multifirma').click(); true")
  espera(function() existe("#mfc_intervencion") || existe(sprintf("#%s", TI)), 30)
}
entrar <- function(cred, puerto) {
  cerrar_b()
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE, timeout_ = 180))
  if (!espera(function() existe("#auth-user_id"), 120)) return(FALSE)
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(cred[["user"]], auto_unbox = TRUE), jsonlite::toJSON(cred[["pass"]], auto_unbox = TRUE)))
  pausa(0.5); ev("document.getElementById('auth-go_auth').click(); true")
  CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
    var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
    var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
    return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
  r <- espera(function() ev(CARGA_JS), 300)
  if (r) pausa(4)
  r
}

  puerto <- httpuv::randomPort()
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_ESCRIBIBLE = "%s", ARR_ESCRIBIBLE_HD = "multifirma_intervenciones.rds", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                       CID, raiz, raiz), puerto, timeout_s = 400, www = file.path(raiz, "www")),
                  error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok("la app real arranca contra dev, con escrituras solo a networks/ y a la llave de hd-admin", !is.null(app))) stop("sin app")
  if (!ok("el usuario cliente de networks entra y la carga termina", entrar(U, puerto))) stop("sin entrada")

  # ── I1: pedir la intervención en la tarjeta ──────────────────────────────
  ok("I1 la tarjeta de Multifirma abre", abrir_tarjeta())
  ok("I1 con «nadie», el firmante ve «Pedir intervención»", visible("#mfc_intervencion"))
  limpio("I1 tarjeta:")
  foto("mfi_1_tarjeta.png")
  ev("document.getElementById('mfc_intervencion').click(); true")
  ok("I1 se abre la solicitud con la configuración", espera(function() existe(".modal.show #mfc_intervencion_ok") && existe(".modal.show input[name='mfc_quien']"), 15))
  limpio("I1 solicitud:")
  ev("(function(){ var r = document.querySelector(\".modal.show input[name='mfc_quien'][value='firmantes']\"); r.click(); $(r).trigger('change'); return true; })()")
  pausa(0.6)
  foto("mfi_1_solicitud.png")
  ev("document.getElementById('mfc_intervencion_ok').click(); true")
  ok("I1 queda como propuesta y se abre la firma de quien pide", espera(firma_abierta, 20))
  pI <- prop_int()
  ok("I1 en dev hay una propuesta «intervencion» pendiente, sin firmas",
     nrow(pI) == 1L && identical(pI$estado, "pendiente") && nrow(firmas_de(pI)) == 0L)
  ok("I1 la configuración no cambió en dev", cfg_igual())
  ev("document.getElementById('mfc_firma_cancelar').click(); true")
  ok("I1 cancelar cierra la firma", espera(function() !firma_abierta(), 10))

  # ── I2: con las dos firmas, la solicitud llega a HopDesk ─────────────────
  todas <- props_dev(); i <- which(todas$accion %in% "intervencion")
  todas$firmas[i] <- as.character(jsonlite::toJSON(data.frame(usuario = OTRO, en = iso(Sys.time()), metodo = "contrasena"), dataframe = "rows"))
  escribir_dev(todas, "multifirma_propuestas.rds")
  quitar_notas()
  ok("I2 la tarjeta abre otra vez", abrir_tarjeta())
  ok("I2 la tarjeta lista la propuesta", espera(function() pI$id[1] %in% vis_de(TP), 30))
  clic(sprintf("HDT.fila('%s', %s).children[2]", TP, jsonlite::toJSON(pI$id[1], auto_unbox = TRUE)))
  ok("I2 elegirla muestra su resumen", espera(function() nzchar(trimws(texto("mfc_detalle"))), 10))
  ev("document.getElementById('mfc_firmar').click(); true")
  ok("I2 «Firmar» abre la firma", espera(firma_abierta, 10))
  firmar_con(U[["pass"]])
  if (!ok("I2 la segunda firma manda la solicitud a HopDesk: lo avisa (no dice «aplicada»)",
          espera(function() grepl(tx("tablas.ajustes.multifirma.intervencion.aviso.pedida"), notas(), fixed = TRUE), 30) &&
          !grepl(tx("tablas.ajustes.multifirma.aviso.aplicada"), notas(), fixed = TRUE))) {
    cat("    DIAG avisos:", gsub("\n", " / ", notas()), "| propuesta:", prop_int()$estado, "\n")
    cat(paste0("    DIAG ", utils::tail(registro()[grepl("multifirma|ARRANQUE|Warning|Execution", registro())], 10), collapse = "\n"), "\n")
  }
  iA <- int_net()
  ok("I2 en hd-admin de dev hay UNA intervención caso A «pedida» de networks, con las 2 firmas",
     nrow(iA) == 1L && identical(iA$caso, "A") && identical(iA$estado, "pedida") &&
     all(c(yo, OTRO) %in% tolower(jsonlite::fromJSON(iA$respaldo)$firmas$usuario)))
  ok("I2 la propuesta quedó aplicada (su efecto es la solicitud) y la configuración no cambió",
     identical(prop_int()$estado, "aplicada") && cfg_igual())
  ok("I2 la tarjeta lista la intervención", espera(function() abrir_tarjeta() && iA$id[1] %in% vis_de(TI), 30))
  limpio("I2 tarjeta con la intervención:")
  foto("mfi_2_pedida.png")

  # ── I3: la autorización del nivel tope, puesta en dev ────────────────────
  d <- ints_dev(); j <- which(d$id %in% iA$id[1]); a <- as.POSIXct(Sys.time(), tz = "UTC")
  d$estado[j] <- "autorizada"; d$decidida_por[j] <- "tope-de-prueba"; d$decidida_en[j] <- a; d$grantee[j] <- staff_yo
  d$aviso_hasta[j] <- a + 72 * 3600; d$expires_at[j] <- d$aviso_hasta[j] + 48 * 3600
  callado(s3saveRDS(d, object = KEY_HD, bucket = DEV))
  ok("I3 en dev la intervención quedó autorizada, con el usuario de staff de prueba como quien aplica",
     identical(int_net()$estado, "autorizada") && identical(int_net()$grantee, staff_yo))

  # ── I4: el staff ve la solicitud y no puede aplicarla durante el aviso ───
  if (!ok("I4 el usuario de staff de prueba entra y la carga termina", entrar(S, puerto))) stop("sin entrada de staff")
  sel_tab <- function(v) {
    s <- sprintf("document.querySelector('a[data-value=\"%s\"]')", v)
    if (!isTRUE(ev(sprintf("!!%s", s)))) return(FALSE)
    clic(s); espera(function() isTRUE(ev(sprintf("%s.classList.contains('active')", s))), 10)
  }
  ok("I4 abre Usuarios", sel_tab("TIERS"))
  ok("I4 abre Accesos de Salto", sel_tab("hop_perms"))
  TS <- function() ev("(function(){ var e = document.querySelector('[id$=\"mf_intervenciones-tabla-hdt\"]'); return e ? e.id : ''; })()")
  ok("I4 la lista de intervenciones aparece con la de networks", espera(function() nzchar(TS()) && iA$id[1] %in% vis_de(TS()), 40))
  ok("I4 no es el nivel tope: no ve «Autorizar»; tiene el permiso: ve «Aplicar»",
     !existe("[id$='mf_intervenciones-autorizar']") && visible("[id$='mf_intervenciones-aplicar']"))
  clic(sprintf("HDT.fila('%s', %s).children[2]", TS(), jsonlite::toJSON(iA$id[1], auto_unbox = TRUE)))
  ok("I4 elegirla muestra el detalle, con el folio", espera(function() grepl(iA$folio[1], texto(sub("-tabla-hdt$", "-detalle", TS())), fixed = TRUE) ||
                                                            grepl(substr(iA$cambio_sha256[1], 1, 12), ev("document.body.innerText"), fixed = TRUE), 10))
  limpio("I4 Accesos de Salto:")
  foto("mfi_4_staff.png")
  quitar_notas()
  ev("document.querySelector('[id$=\"mf_intervenciones-aplicar\"]').click(); true")
  ok("I4 «Aplicar» durante el aviso solo avisa que faltan las 72 horas, sin abrir la firma",
     espera(function() grepl(tx("tablas.ajustes.multifirma.intervencion.motivo.en_aviso"), notas(), fixed = TRUE), 15) && !existe(".modal.show"))
  ok("I4 en dev nada cambió", identical(int_net()$estado, "autorizada") && is.na(int_net()$usada_at) && cfg_igual())

  # ── I5: el cliente objeta y se cancela ───────────────────────────────────
  if (!ok("I5 el usuario cliente vuelve a entrar", entrar(U, puerto))) stop("sin segunda entrada")
  ok("I5 la tarjeta lista la intervención autorizada", abrir_tarjeta() && espera(function() iA$id[1] %in% vis_de(TI), 30))
  clic(sprintf("HDT.fila('%s', %s).children[2]", TI, jsonlite::toJSON(iA$id[1], auto_unbox = TRUE)))
  pausa(0.6)
  ev("document.getElementById('mfc_objetar').click(); true")
  ok("I5 «Objetar» pide confirmar", espera(function() existe(".modal.show #mfc_objetar_ok"), 10))
  limpio("I5 objetar:")
  foto("mfi_5_objetar.png")
  quitar_notas()
  ev("document.getElementById('mfc_objetar_ok').click(); true")
  ok("I5 objetar en caso A la cancela: lo avisa",
     espera(function() grepl(tx("tablas.ajustes.multifirma.intervencion.aviso.objetada_cancelada"), notas(), fixed = TRUE), 20))
  fin <- int_net()
  ok("I5 en dev quedó cancelada, objetada por el usuario, y la configuración sigue igual",
     identical(fin$estado, "cancelada") && identical(tolower(fin$objetada_por), yo) && !is.na(fin$cerrada_en) && cfg_igual())
  foto("mfi_5_cancelada.png")

  # ── G ────────────────────────────────────────────────────────────────────
  pausa(5)   # la bitácora de acciones se escribe en lotes
  e <- errores()
  if (length(e)) cat(paste0("    ", utils::tail(e, 5), collapse = "\n"), "\n")
  ok("G sin errores en el registro de la app", !length(e))
  reales <- regmatches(registro(), regexpr("escritura real \\(ARR_ESCRIBIBLE\\) \\S+ \\S+", registro()))   # <función> <llave>
  ok("G hubo escrituras reales a la llave de hd-admin (lo que se revisa no está vacío)", any(grepl(KEY_HD, reales, fixed = TRUE)))
  ok("G las únicas escrituras reales fueron a networks/ y a la llave de hd-admin",
     all(grepl(paste0(" (", CID, "/|", KEY_HD, ")"), reales)))
  TRUE
}, error = function(e) { message("  ERROR: ", conditionMessage(e)); .fail <<- .fail + 1L; FALSE },
   finally = limpiar())

ok("restauración: networks/ y la llave de hd-admin en dev quedaron como antes", restaurar())
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
