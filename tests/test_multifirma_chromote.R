# =============================================================================
# tests/test_multifirma_chromote.R  -- NEEDS THE CHROME TURN
# Multifirma, paso 1, en la app REAL contra dev, de punta a punta, a 1293x632.
#
# La app corre con tests/helpers/arranque_app.R y ARR_ESCRIBIBLE=networks: lo
# que escribe en networks/ de dev pasa de verdad (para releerlo); todo lo demás
# (hd-admin, otro cliente) se anula. networks/ se respalda antes y se restaura
# después, byte por byte (como tests/test_calendario_operaciones_chromote.R).
#
# Siembra: multifirma encendida en networks, 2 de 3 firmantes (el usuario de
# prueba y dos cuentas más del cliente), protegiendo las cuentas bancarias.
#   F1  cambiar la CLABE de una cuenta queda como propuesta: la cuenta no cambia
#       en dev, y como quien propone es firmante se abre su firma; una
#       contraseña equivocada no firma; la buena firma y faltan 1;
#   F2  otra CLABE: se cancela la firma, la prueba agrega en dev la firma de
#       otro firmante, y en la tarjeta de Multifirma el usuario elige la
#       propuesta, ve el resumen (sin el número completo), firma, y el cambio
#       se aplica en dev; la propuesta de F1 sigue pendiente;
#   F3  cambiar solo el alias de una cuenta se guarda en seguida, sin propuesta;
#   G   sin llaves crudas ni scroll horizontal, y sin errores en el registro;
#       la CLABE completa no sale en ningún aviso, ni en el registro de la app,
#       ni en ningún archivo que la prueba haya cambiado en networks/ (bitácora
#       de acciones incluida) salvo la cuenta misma y la propuesta, que la
#       guarda tal cual para firmarla.
# Credenciales: las de entorno_pruebas.R (nunca se imprimen). Sin ellas: SKIP,
# estado 2. Correr con cwd = este checkout:
#   Rscript --vanilla -e 'source("C:/Users/luisr/hopdesk_coord/tablas/scripts/entorno_pruebas.R"); source("tests/test_multifirma_chromote.R")'
# MF_CAPTURAS=<carpeta> guarda capturas.
# =============================================================================
cat("=== test_multifirma_chromote ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
U <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(U))) { cat("SKIP: faltan las credenciales del usuario cliente de prueba. Esta prueba NO pasó: no se corrió.\n"); quit(status = 2L) }
DEV <- "antiguedad-rds-dev"; CID <- "networks"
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

# ── Respaldo y restauración de networks/ en dev ─────────────────────────────
listar <- function() {
  l <- callado(get_bucket_df(DEV, prefix = paste0(CID, "/"), max = Inf))
  stats::setNames(as.character(l$ETag), l$Key)
}
respaldo_etags <- listar()
stopifnot("networks/ en dev demasiado grande para respaldar" = length(respaldo_etags) > 0L && length(respaldo_etags) < 500L)
respaldo <- lapply(names(respaldo_etags), function(k) callado(get_object(k, bucket = DEV)))
names(respaldo) <- names(respaldo_etags)
cat(sprintf("respaldo: %d objetos de %s/ en dev\n", length(respaldo), CID))
restaurado <- FALSE
restaurar <- function() {
  if (restaurado) return(invisible(TRUE))
  ahora <- tryCatch(listar(), error = function(e) NULL)
  if (is.null(ahora)) { cat(" FAIL: no se pudo listar networks/ para restaurar\n"); return(invisible(FALSE)) }
  nuevos  <- setdiff(names(ahora), names(respaldo_etags))
  cambian <- names(respaldo_etags)[is.na(ahora[names(respaldo_etags)]) | ahora[names(respaldo_etags)] != respaldo_etags]
  for (k in nuevos) callado(delete_object(k, bucket = DEV))
  for (k in cambian) callado(put_object(respaldo[[k]], object = k, bucket = DEV))
  despues <- listar()
  igual <- setequal(names(despues), names(respaldo_etags)) && identical(unname(despues[names(respaldo_etags)]), unname(respaldo_etags))
  cat(sprintf("restauración: %d restaurados, %d borrados; networks/ igual que antes: %s\n", length(cambian), length(nuevos), igual))
  restaurado <<- isTRUE(igual)
  invisible(igual)
}
app <- NULL; b <- NULL
limpiar <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); b <<- NULL; stop_bg_app(app); app <<- NULL }

resultado <- tryCatch({   # la siembra también: si algo falla, se restaura igual
# ── Siembra ─────────────────────────────────────────────────────────────────
iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
usuarios <- leer_dev("usuarios.rds")
stopifnot(is.data.frame(usuarios))
yo <- tolower(U[["user"]])
vivos <- usuarios[!(usuarios$activo %in% FALSE) & !(usuarios$deleted %in% TRUE), , drop = FALSE]
sys.source("R/tier_registry.R", envir = (niv <- new.env()))   # firman las cuentas del cliente (multifirma_elegibles)
otros <- setdiff(tolower(vivos$username[vivos$tier %in% niv$niveles_cliente()]), yo)
stopifnot("faltan dos cuentas vivas más en networks para firmar" = length(otros) >= 2L, yo %in% tolower(vivos$username))
FIRMANTES <- c(yo, otros[1:2]); OTRO <- otros[1]
firmantes_df <- data.frame(usuario = FIRMANTES, obligatorio = FALSE, acepto_en = iso(Sys.time() - 86400),
                           suspendido_en = NA_character_, stringsAsFactors = FALSE)
escribir_dev(data.frame(id = "config", estado = "encendida", m = 2L, acciones = '["cuentas_bancarias"]',
                        quien_cambia = "firmantes",
                        firmantes = as.character(jsonlite::toJSON(firmantes_df, dataframe = "rows", na = "null", null = "null")),
                        armado_vence_en = as.POSIXct(NA, tz = "UTC"), cambiada_por = yo,
                        cambiada_en = as.POSIXct(Sys.time() - 86400, tz = "UTC"), stringsAsFactors = FALSE),
             "multifirma.rds")
if (!is.null(leer_dev("multifirma_propuestas.rds"))) callado(delete_object(paste0(CID, "/multifirma_propuestas.rds"), bucket = DEV))
ctas0 <- leer_dev("ctas_cuentas.rds")
stopifnot(is.data.frame(ctas0))
vivas <- ctas0[ctas0$activa %in% TRUE, , drop = FALSE]
stopifnot("hacen falta tres cuentas activas en networks" = nrow(vivas) >= 3L)
A <- vivas$id[1]; B <- vivas$id[2]; C <- vivas$id[3]
SELLO <- format(Sys.time(), "%m%d%H%M%S")
CLABE_A <- paste0("01218000", SELLO); CLABE_B <- paste0("01218001", SELLO)   # 18 dígitos
ALIAS_C <- paste0("E2E ", substr(SELLO, 5, 10))
avisos_vistos <- character()   # cada aviso que la prueba alcanza a leer
# Lo que la prueba cambió o creó en networks/, como texto, salvo la cuenta y la propuesta.
cambiados_texto <- function() {
  ahora <- listar()
  ks <- names(ahora)[is.na(respaldo_etags[names(ahora)]) | ahora != respaldo_etags[names(ahora)]]
  ks <- setdiff(ks, paste0(CID, c("/ctas_cuentas.rds", "/multifirma_propuestas.rds")))
  stats::setNames(vapply(ks, function(k) {
    r <- callado(get_object(k, bucket = DEV))
    x <- tryCatch(readRDS(gzcon(rawConnection(r))), error = function(e) tryCatch(rawToChar(r), error = function(e2) ""))
    paste(tryCatch(as.character(jsonlite::toJSON(x, force = TRUE, auto_unbox = TRUE)), error = function(e) utils::capture.output(str(x))), collapse = " ")
  }, character(1)), ks)
}
cat(sprintf("siembra: multifirma 2 de %d en %s; cuentas A, B y C de %s\n", length(FIRMANTES), CID, paste(unique(vivas$Empresa[1:3]), collapse = "/")))
cta_dev <- function(id) { x <- leer_dev("ctas_cuentas.rds"); x[x$id %in% id, , drop = FALSE] }
props_dev <- function() { x <- leer_dev("multifirma_propuestas.rds"); if (is.data.frame(x)) x else data.frame(objetivo = character(), estado = character(), firmas = character()) }
prop_de <- function(id) { p <- props_dev(); p[p$objetivo %in% id, , drop = FALSE] }
firmas_de <- function(p) if (!nrow(p) || is.na(p$firmas[1]) || !nzchar(p$firmas[1])) data.frame() else {
  x <- jsonlite::fromJSON(p$firmas[1]); if (is.data.frame(x)) x else data.frame() }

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
texto <- function(id) ev(sprintf("(document.getElementById('%s')||{innerText:''}).innerText", id))
notas <- function() { n <- ev("(document.getElementById('shiny-notification-panel')||{innerText:''}).innerText")
  if (exists("avisos_vistos")) avisos_vistos <<- c(avisos_vistos, n); n }
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1")
llaves_crudas <- function() ev("(function(){ var m = document.querySelector('.modal.show') || document.body; return (m.innerText.match(/tablas[.][a-z_.]+/g) || []); })()")
ES <- jsonlite::fromJSON("www/i18n/es.json")
tx <- function(k) { s <- ES[[k]]; stopifnot(!is.null(s)); sub("\\{[a-z_]+\\}.*$", "", s) }   # el texto hasta su primer hueco
poner <- function(id, valor) ev(sprintf("(function(){ var e = document.getElementById('%s'); $(e).val(%s).trigger('change'); return true; })()",
                                       id, jsonlite::toJSON(valor, auto_unbox = TRUE)))
firma_abierta <- function() existe(".modal.show #mfc_pwd")
firmar_con <- function(pwd) {
  poner("mfc_pwd", pwd); pausa(0.6)
  ev("document.getElementById('mfc_firma_ok').click(); true")
}
abrir_ajustes <- function() {
  ev("Shiny.setInputValue('btn_settings', Math.random(), {priority: 'event'}); true")
  espera(function() existe(".modal.show .settings-hub"), 30)
}
TC <- "cuentas_t-hdt"; TP <- "mfc_propuestas_t-hdt"
abrir_cuentas <- function() {
  if (!abrir_ajustes()) return(FALSE)
  ev("document.getElementById('stg_btn_cuentas').click(); true")
  espera(function() ev(sprintf("!!window.HDT && !!HDT.estado('%s') && (HDT.estado('%s').visibles || []).length >= 3", TC, TC)), 30)
}
editar_cuenta <- function(id) {
  # Los avisos se apilan abajo a la derecha, encima de la columna de acciones:
  # se leen (para G) y se cierran antes del clic.
  invisible(notas())
  ev("(function(){ document.querySelectorAll('#shiny-notification-panel .shiny-notification').forEach(function(n){ n.remove(); }); return true; })()")
  pausa(0.3)
  clic(sprintf("HDT.fila('%s', %s).querySelector('button.hdt-accion[data-accion=\"editar\"]')", TC, jsonlite::toJSON(id, auto_unbox = TRUE)))
  r <- espera(function() existe("#cta_clabe") && existe("#cuenta_save"), 15)
  if (!r) { foto(paste0("mf_fallo_editar_", substr(id, 1, 8), ".png"))
    cat("    DIAG fila:", isTRUE(ev(sprintf("!!HDT.fila('%s', %s)", TC, jsonlite::toJSON(id, auto_unbox = TRUE)))),
        "| modal:", existe(".modal.show"), "| título:", ev("(function(){ var t = document.querySelector('.modal.show .modal-title, .modal.show h5, .modal.show h6'); return t ? t.innerText : ''; })()"), "| hub:", existe(".modal.show .settings-hub"), "| form:", texto("cuentas_edit_form"), "| avisos:", gsub("\n", " / ", notas()), "\n") }
  r
}
# Guardar una cuenta pide la credencial fresca (credencial_fresca(), 12 h desde
# la entrada). Recién entrados está vigente y no se pide; si se pide, se
# confirma con la contraseña y la acción sigue (la app la vuelve a disparar).
cf_pedidas <- 0L
guardar_cuenta <- function() {
  ev("document.getElementById('cuenta_save').click(); true")
  if (espera(function() existe('.modal.show #hd_cf_pwd'), 3)) {
    cf_pedidas <<- cf_pedidas + 1L
    poner("hd_cf_pwd", U[["pass"]]); pausa(0.5)
    ev("document.getElementById('hd_cf_ok').click(); true")
    espera(function() !existe('.modal.show #hd_cf_pwd'), 15)
  }
  pausa(1)
}

  puerto <- httpuv::randomPort()
  app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_ESCRIBIBLE = "%s", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                                       CID, raiz, raiz), puerto, timeout_s = 400, www = file.path(raiz, "www")),
                  error = function(e) { message(conditionMessage(e)); NULL })
  if (!ok("la app real arranca contra dev, con escrituras solo a networks/", !is.null(app))) stop("sin app")
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", puerto), wait_ = TRUE, timeout_ = 180))
  if (!espera(function() existe("#auth-user_id"), 120)) stop("sin pantalla de entrada")
  ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
     u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
     jsonlite::toJSON(U[["user"]], auto_unbox = TRUE), jsonlite::toJSON(U[["pass"]], auto_unbox = TRUE)))
  pausa(0.5); ev("document.getElementById('auth-go_auth').click(); true")
  CARGA_JS <- "(function(){ var f = document.getElementById('auth-user_id');
    var o = document.getElementById('hopdesk-loading'), H = window._hld, se = H && H.salida;
    var tapada = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
    return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]') && !!(se && se.motivo) && !tapada; })()"
  if (!ok("el usuario cliente de networks entra y la carga termina", espera(function() ev(CARGA_JS), 300))) stop("sin entrada")
  pausa(4)

  # ── F1: una CLABE nueva queda como propuesta, y quien propone firma ──────
  ok("F1 Cuentas abre con la tabla", abrir_cuentas())
  ok("F1 se abre la edición de la cuenta A", editar_cuenta(A))
  poner("cta_clabe", CLABE_A); pausa(0.6)
  antes <- notas()
  guardar_cuenta()
  ok("F1 guardar avisa que quedó propuesta", espera(function() grepl(tx("tablas.ajustes.multifirma.aviso.propuesta_faltan"), notas(), fixed = TRUE), 20))
  ok("F1 como quien propone es firmante, se abre su firma", espera(firma_abierta, 15))
  ok("F1 la credencial fresca (12 h) está vigente desde la entrada: no se pidió, y la propuesta se creó igual",
     cf_pedidas == 0L && nrow(prop_de(A)) == 1L)
  foto("mf_1_firma.png")
  pA <- prop_de(A)
  ok("F1 en dev hay una propuesta pendiente para A, sin firmas",
     nrow(pA) == 1L && identical(pA$estado, "pendiente") && identical(pA$accion, "cuentas_bancarias") && nrow(firmas_de(pA)) == 0L)
  ok("F1 la cuenta A no cambió en dev", identical(cta_dev(A)$clabe_interbancaria, ctas0$clabe_interbancaria[ctas0$id == A]))
  firmar_con(paste0(U[["pass"]], "x"))
  ok("F1 una contraseña equivocada no firma: lo dice y la ventana sigue",
     espera(function() grepl(tx("tablas.ajustes.multifirma.motivo.contrasena_incorrecta"), notas(), fixed = TRUE), 15) && firma_abierta())
  ok("F1 ... y en dev sigue sin firmas", nrow(firmas_de(prop_de(A))) == 0L)
  firmar_con(U[["pass"]])
  ok("F1 la contraseña buena firma: avisa que falta una",
     espera(function() !firma_abierta() && grepl(tx("tablas.ajustes.multifirma.aviso.firmada"), notas(), fixed = TRUE), 20))
  fA <- firmas_de(prop_de(A))
  ok("F1 en dev la propuesta tiene la firma del usuario, con contraseña",
     nrow(fA) == 1L && identical(tolower(fA$usuario), yo) && identical(fA$metodo, "contrasena"))
  ok("F1 la cuenta A sigue sin cambiar en dev", identical(cta_dev(A)$clabe_interbancaria, ctas0$clabe_interbancaria[ctas0$id == A]))

  # ── F2: la última firma, desde la tarjeta, aplica el cambio ──────────────
  ok("F2 Cuentas abre otra vez", abrir_cuentas())
  ok("F2 se abre la edición de la cuenta B", editar_cuenta(B))
  poner("cta_clabe", CLABE_B); pausa(0.6)
  guardar_cuenta()
  ok("F2 se abre la firma", espera(firma_abierta, 20))
  ev("document.getElementById('mfc_firma_cancelar').click(); true")
  ok("F2 cancelar cierra la firma", espera(function() !firma_abierta(), 10))
  pB <- prop_de(B)
  ok("F2 en dev hay una propuesta pendiente para B, sin firmas", nrow(pB) == 1L && identical(pB$estado, "pendiente") && nrow(firmas_de(pB)) == 0L)
  # Otro firmante firma (en dev, a mano: la prueba solo tiene una contraseña).
  todas <- props_dev(); i <- which(todas$objetivo %in% B)
  todas$firmas[i] <- as.character(jsonlite::toJSON(data.frame(usuario = OTRO, en = iso(Sys.time()), metodo = "contrasena"), dataframe = "rows"))
  escribir_dev(todas, "multifirma_propuestas.rds")
  ok("F2 Ajustes abre", abrir_ajustes())
  ok("F2 el hub tiene «Multifirma»", existe("#stg_btn_multifirma"))
  ev("document.getElementById('stg_btn_multifirma').click(); true")
  ok("F2 la tarjeta lista las dos propuestas",
     espera(function() ev(sprintf("!!window.HDT && !!HDT.estado('%s') && (HDT.estado('%s').visibles || []).length >= 2", TP, TP)), 30))
  idB <- pB$id[1]; idA <- pA$id[1]
  ok("F2 ... con sus ids", all(c(idA, idB) %in% unlist(ev(sprintf("HDT.estado('%s').visibles", TP)))))
  clic(sprintf("HDT.fila('%s', %s).children[2]", TP, jsonlite::toJSON(idB, auto_unbox = TRUE)))
  ok("F2 elegir la propuesta de B muestra su resumen", espera(function() nzchar(trimws(texto("mfc_detalle"))), 10))
  det <- texto("mfc_detalle"); cat("    ", gsub("\n", " | ", det), "\n")
  numB <- gsub("\\s", "", ctas0$cuenta[ctas0$id == B])
  ok("F2 el resumen no trae la CLABE ni el número completos",
     !grepl(CLABE_B, det, fixed = TRUE) && (nchar(numB) <= 4L || !grepl(numB, gsub("\\s", "", det), fixed = TRUE)))
  ok("F2 sin llaves crudas", length(unlist(llaves_crudas())) == 0L)
  ok("F2 sin scroll horizontal", sin_scroll_h())
  foto("mf_2_tarjeta.png")
  ev("document.getElementById('mfc_firmar').click(); true")
  ok("F2 «Firmar» abre la firma", espera(firma_abierta, 10))
  firmar_con(U[["pass"]])
  if (!ok("F2 la segunda firma aplica: lo avisa",
          espera(function() grepl(tx("tablas.ajustes.multifirma.aviso.aplicada"), notas(), fixed = TRUE), 30))) {
    pb <- prop_de(B)
    cat("    DIAG avisos vistos:", paste(unique(gsub("\n", " / ", utils::tail(avisos_vistos, 400))), collapse = " || "), "\n    DIAG propuesta B:", pb$estado, "| firmas:", pb$firmas,
        "| firmantes:", paste(FIRMANTES, collapse = ","), "\n")
    l <- registro()
    if (nzchar(Sys.getenv("MF_REGISTRO"))) writeLines(l, Sys.getenv("MF_REGISTRO"))
    cat(paste0("    DIAG ", utils::tail(l[grepl("no se aplic|\\[multifirma\\]|\\[CTAS\\]|Warning|Execution", l)], 10), collapse = "\n"), "\n")
  }
  ok("F2 la cuenta B tiene la CLABE nueva en dev", identical(cta_dev(B)$clabe_interbancaria, CLABE_B))
  ok("F2 la propuesta de B quedó aplicada", identical(prop_de(B)$estado, "aplicada"))
  ok("F2 la propuesta de A sigue pendiente y A sin cambiar",
     identical(prop_de(A)$estado, "pendiente") && identical(cta_dev(A)$clabe_interbancaria, ctas0$clabe_interbancaria[ctas0$id == A]))
  foto("mf_2_aplicada.png")

  # ── F3: un cambio que no se protege se guarda en seguida ─────────────────
  ok("F3 Cuentas abre otra vez", abrir_cuentas())
  ok("F3 se abre la edición de la cuenta C", editar_cuenta(C))
  poner("cta_alias", ALIAS_C); pausa(0.6)
  n_props <- nrow(props_dev())
  guardar_cuenta()
  ok("F3 se guarda en seguida, sin firma",
     espera(function() identical(cta_dev(C)$alias, ALIAS_C), 20) && !firma_abierta())
  ok("F3 sin propuesta nueva", nrow(props_dev()) == n_props && !nrow(prop_de(C)))
  ok("F3 ... sin pedir la credencial fresca en ningún guardado (vigente desde la entrada)", cf_pedidas == 0L)
  foto("mf_3_alias.png")

  # ── G ────────────────────────────────────────────────────────────────────
  pausa(5)   # la bitácora de acciones se escribe en lotes, unos 2 s después
  ok("G ningún aviso trajo una CLABE completa", !any(grepl(CLABE_A, avisos_vistos, fixed = TRUE) | grepl(CLABE_B, avisos_vistos, fixed = TRUE)))
  ok("G el registro de la app no trae una CLABE completa", !any(grepl(CLABE_A, registro(), fixed = TRUE) | grepl(CLABE_B, registro(), fixed = TRUE)))
  ct <- cambiados_texto()
  cat("    archivos cambiados en networks/ (sin la cuenta ni la propuesta):", paste(basename(names(ct)), collapse = ", "), "\n")
  con_clabe <- names(ct)[grepl(CLABE_A, ct, fixed = TRUE) | grepl(CLABE_B, ct, fixed = TRUE)]
  if (length(con_clabe)) cat("    con la CLABE:", paste(basename(con_clabe), collapse = ", "), "\n")
  ok("G la bitácora de acciones de networks/ se escribió (lo que se revisa no está vacío)", any(grepl("/app_audit", names(ct), fixed = TRUE)))
  ok("G ningún otro archivo de networks/ (bitácora incluida) guarda una CLABE completa", !length(con_clabe))
  e <- errores()
  if (length(e)) cat(paste0("    ", utils::tail(e, 5), collapse = "\n"), "\n")
  ok("G sin errores en el registro de la app", !length(e))
  ok("G las escrituras fuera de networks/ se anularon (ninguna real)",
     !any(grepl("escritura real \\(ARR_ESCRIBIBLE\\) \\S+ (?!networks/)", registro(), perl = TRUE)))
  TRUE
}, error = function(e) { message("  ERROR: ", conditionMessage(e)); .fail <<- .fail + 1L; FALSE },
   finally = limpiar())

ok("restauración: networks/ en dev quedó byte por byte como antes", restaurar())
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
