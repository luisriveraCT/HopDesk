# =============================================================================
# tests/test_calendario_operaciones_chromote.R
# El Calendario, de punta a punta, en la APP REAL (app.R) contra el bucket de
# DESARROLLO y con escrituras reales a dev (Luis, 2026-12-21: «que mover,
# provisionar, pagar o cualquier gestión de items en el Calendario sea
# impecable»). Cada operación se hace como la hace Tesorería -- en la ventana
# del día, con el ratón -- y revisa DOS cosas: el dato guardado en dev (leído
# de S3 por esta prueba) y dónde se dibuja (el día de origen y el de destino).
#
# Cómo:
#  - La app corre con tests/helpers/arranque_app.R y ARR_ESCRIBIBLE=networks:
#    solo las escrituras a networks/ del bucket de dev pasan; las demás se
#    anulan, como en la T15.
#  - Antes de arrancar, esta prueba RESPALDA toda la carpeta networks/ de dev
#    (unos 50 objetos, < 1 MB, byte por byte) y al final la RESTAURA siempre
#    (on.exit): lo que cambió vuelve a sus bytes, lo nuevo se borra, y se
#    comprueba que quedó igual. Siembra sus propias provisiones con un nombre
#    único («E2E Calendario <sello>»), que se van con la restauración.
#  - Cada caso es una función en CASOS (nombre -> function()). Para agregar uno:
#    una entrada más, que use los ayudantes de abajo (abrir_dia, ids_del_dia,
#    marcar, mover_a, leer_dev). E3 agrega los de grupos (mover una factura de
#    un grupo, dos de grupos distintos, el grupo completo).
#
# Credenciales: HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS (un
# usuario de networks en dev) de .Renviron.local, nunca del repo; no se
# imprimen. Sin ellas: SKIP con estado 2 (un skip nunca es un pase).
# Chrome: un turno para toda la máquina (pídelo en la bitácora).
# Correr desde un checkout con .Renviron.local (el principal) apuntando al
# árbol a probar:   ARR_RAIZ=<worktree> Rscript --vanilla <worktree>/tests/test_calendario_operaciones_chromote.R
# o desde la raíz:  Rscript --vanilla tests/test_calendario_operaciones_chromote.R
# CAL_CASOS=<a,b> corre solo esos casos.
# =============================================================================
cat("=== test_calendario_operaciones_chromote ===\n\n")
source(file.path(Sys.getenv("ARR_RAIZ", "."), "tests/helpers/credenciales_prueba.R")); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
Sys.unsetenv("HOPDESK_PRODUCTION")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  isTRUE(r)
}
fin <- function(estado = NULL) {
  cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
  quit(status = estado %||% if (.fail > 0L) 1L else 0L)
}
U <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(U))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS en .Renviron.local.\n",
      "    Esta prueba NO pasó: no se corrió.\n")
  quit(status = 2L)
}
DEV <- "antiguedad-rds-dev"; CID <- "networks"
if (!identical(Sys.getenv("S3_BUCKET"), DEV)) { cat("SKIP: S3_BUCKET no es el de desarrollo.\n"); quit(status = 2L) }
suppressPackageStartupMessages(library(aws.s3))
repo <- normalizePath(".", winslash = "/")
raiz <- normalizePath(Sys.getenv("ARR_RAIZ", repo), winslash = "/")
source(file.path(raiz, "tests/helpers/live_app_harness.R"))
PORT <- 38991L

# ── Respaldo y restauración de networks/ en dev ─────────────────────────────
listar <- function() {
  l <- get_bucket_df(DEV, prefix = paste0(CID, "/"), max = Inf)
  stats::setNames(as.character(l$ETag), l$Key)
}
respaldo_etags <- listar()
stopifnot("networks/ en dev demasiado grande para respaldar" = length(respaldo_etags) < 500L)
respaldo <- lapply(names(respaldo_etags), function(k) get_object(k, bucket = DEV))
names(respaldo) <- names(respaldo_etags)
cat(sprintf("respaldo: %d objetos de %s/ en dev\n", length(respaldo), CID))
restaurar <- function() {
  ahora <- tryCatch(listar(), error = function(e) NULL)
  if (is.null(ahora)) { cat(" FAIL: no se pudo listar networks/ para restaurar\n"); return(invisible(FALSE)) }
  nuevos  <- setdiff(names(ahora), names(respaldo_etags))
  cambian <- names(respaldo_etags)[is.na(ahora[names(respaldo_etags)]) | ahora[names(respaldo_etags)] != respaldo_etags]
  for (k in nuevos) delete_object(k, bucket = DEV)
  for (k in cambian) put_object(respaldo[[k]], object = k, bucket = DEV)
  despues <- listar()
  igual <- setequal(names(despues), names(respaldo_etags)) && identical(unname(despues[names(respaldo_etags)]), unname(respaldo_etags))
  cat(sprintf("restauración: %d restaurados, %d borrados; networks/ igual que antes: %s\n",
              length(cambian), length(nuevos), igual))
  invisible(igual)
}
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); restaurar() }, add = TRUE)

leer_dev <- function(archivo) tryCatch(s3readRDS(paste0(CID, "/", archivo), bucket = DEV), error = function(e) NULL)
escribir_dev <- function(x, archivo) s3saveRDS(x, object = paste0(CID, "/", archivo), bucket = DEV)

# ── Siembra: provisiones propias, con un nombre único ───────────────────────
SELLO <- format(Sys.time(), "%Y%m%d%H%M%S")
NOMBRE <- paste("E2E Calendario", SELLO)
emp <- leer_dev("empresas.rds")
EMPRESA <- as.character(emp$initials[(is.na(emp$deleted) | !emp$deleted) & emp$activa %in% TRUE][1])
HOY <- Sys.Date()
D1 <- as.Date(format(HOY + 40, "%Y-%m-17"))   # el 17 del mes que viene (el caso de Luis)
D2 <- D1 + 4                                    # ... movida al 21
D3 <- D1 + 31                                   # su repetición del mes siguiente, mismo nombre
provs0 <- leer_dev("pasivos_provisions.rds")
stopifnot(is.data.frame(provs0))
sembrada <- function(id, fecha) {
  f <- provs0[0, , drop = FALSE][1, , drop = FALSE]
  f$id <- id; f$origin <- "manual"; f$estado <- "provisional"; f$empresa <- EMPRESA
  f$parte <- "Proveedor E2E"; f$moneda_pago <- "MXN"; f$amount_pago <- 1234.56
  f$documento <- NOMBRE; f$referencia <- paste0("E2E-", SELLO)
  f$fecha_calculada <- fecha; f$fecha_efectiva <- fecha
  if ("fecha_efectiva_override" %in% names(f)) f$fecha_efectiva_override <- as.Date(NA)
  f
}
P1 <- paste0("e2e-", SELLO, "-1"); P2 <- paste0("e2e-", SELLO, "-2")
# Grupos (E3): la tabla del día agrupa por Empresa + Parte. Tres proveedores con dos
# provisiones cada uno, el mismo día hábil DG, para mover una de un grupo (A), dos de
# grupos distintos (B y A) y un grupo completo (C) a DM.
habil <- function(d) { while (format(d, "%u") %in% c("6", "7")) d <- d + 1; d }
DG <- habil(D1 + 7); DM <- habil(DG + 1)
G <- stats::setNames(paste0("e2e-", SELLO, "-g", 1:6), c("A1", "A2", "B1", "B2", "C1", "C2"))
PARTE_G <- function(k) paste0("Proveedor E2E grupo ", substr(k, 1, 1))
sembrada_g <- function(k) { f <- sembrada(G[[k]], DG); f$parte <- PARTE_G(k)
  f$amount_pago <- 100 + match(k, names(G)); f$referencia <- paste0("E2E-", SELLO, "-", k); f }
escribir_dev(dplyr::bind_rows(provs0, sembrada(P1, D1), sembrada(P2, D3), lapply(names(G), sembrada_g)), "pasivos_provisions.rds")
cat(sprintf("siembra de grupos: A, B y C (dos provisiones cada uno) el %s; destino %s\n", DG, DM))
cat(sprintf("siembra: %s (%s, %s) y su repetición (%s), empresa %s\n", NOMBRE, P1, D1, D3, EMPRESA))

# ── La app real, con escrituras a networks/ de dev ──────────────────────────
app <- tryCatch(start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_ESCRIBIBLE = "%s", ARR_RAIZ = "%s"); setwd("%s"); source("%s/tests/helpers/arranque_app.R")$value',
                                     CID, raiz, repo, raiz), PORT, timeout_s = 300,
                                     www = file.path(raiz, "www")),
                error = function(e) { message(conditionMessage(e)); NULL })
if (!ok("la app real arranca contra dev, con escrituras solo a networks/", !is.null(app))) fin()
registro <- function() c(readLines(app$proc$get_output_file(), warn = FALSE), readLines(app$proc$get_error_file(), warn = FALSE))
errores  <- function() { l <- registro(); l[grepl("Warning: Error in|Execution halted", l)] }
b <- new_chromote_session()
invisible(b$Emulation$setDeviceMetricsOverride(width = 1400L, height = 1000L, deviceScaleFactor = 1, mobile = FALSE))
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
poll_until(function() isTRUE(tryCatch(ev("!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 60)
ev(sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(U[["user"]], auto_unbox = TRUE), jsonlite::toJSON(U[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.5); ev("document.getElementById('auth-go_auth').click(); true")
dentro <- function() isTRUE(tryCatch(ev("(function(){ var f = document.getElementById('auth-user_id');
  return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"), error = function(e) FALSE))
cargada <- function() dentro() && isTRUE(tryCatch(ev("(function(){ var o = document.getElementById('hopdesk-loading');
  var H = window._hld, se = H && H.salida; var v = !!o && o.style.display !== 'none' && !o.classList.contains('hld-fadeout');
  return se && se.motivo ? !v : (!v && document.readyState === 'complete'); })()"), error = function(e) FALSE))
if (!ok("inicia sesión el usuario cliente de networks y la carga termina",
        poll_until(function() cargada() || length(errores()) > 0L, timeout_s = 300, interval_s = 1) && cargada())) fin()
Sys.sleep(5)

# ── Ayudantes de la ventana del día (los de tests/test_dia_hd_chromote.R) ───
R <- "ap-resumen-hdt"; DT <- "ap-detalle-hdt"
estado <- function(t) ev(sprintf("HDT.estado('%s')", t))
# Solo la tabla que está dentro de la ventana abierta: un día vacío abre «Sin movimientos»,
# sin tabla, y HDT.estado() seguiría dando las filas del día anterior.
ids_del_dia <- function(t = R) {
  if (!isTRUE(ev(sprintf("!!document.querySelector('.modal.show #%s')", t)))) return(character())
  e <- estado(t); unique(c(unlist(e$visibles), unlist(e$bloqueadas)))
}
sel <- function(t = R) unlist(estado(t)$seleccion)
del_id <- function(ids, pid) ids[grepl(paste0("\\|", pid, "\\|"), ids, fixed = FALSE) | endsWith(ids, paste0("|", pid))]
centro <- function(js_el) ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
  var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
raton <- function(tipo, p, botones = 0L) b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]],
  button = if (tipo == "mouseMoved" && !botones) "none" else "left", buttons = botones, clickCount = 1L)
clic <- function(js_el) { p <- centro(js_el); raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.35) }
barra <- function(t, a) sprintf("document.querySelector('#%s .hdt-acciones button[data-accion=%s]')", t, a)
modal_abierta <- function() isTRUE(ev("!!document.querySelector('.modal.show')"))
cerrar_modal <- function() {
  if (modal_abierta()) invisible(ev("(function(){ var x = document.querySelector('.modal.show [data-dismiss=modal], .modal.show [data-bs-dismiss=modal]'); if (x) x.click(); return true; })()"))
  poll_until(function() !modal_abierta(), timeout_s = 10); Sys.sleep(0.5)
}
# Abre la ventana de un día del Calendario de Cuentas por pagar, como un clic en su celda.
# El Calendario de Cuentas por pagar a la vista: su pestaña y el conmutador AR/AP. Sus
# datos son perezosos (se leen al abrir la pestaña), y un clic en un día sin ellos no abre nada.
ir_a_cxp <- function() {
  # #ap-calendar es display: contents (mide 0); lo que se ve es su #ap-cal_outer.
  visible <- function() isTRUE(tryCatch(ev("(function(){ var c = document.getElementById('ap-cal_outer');
    return !!c && c.getBoundingClientRect().height > 0; })()"), error = function(e) FALSE))
  if (visible()) return(TRUE)
  ev("document.querySelector(\".nav-link[data-value='CAL']\").click(); true")
  Sys.sleep(1)
  ev("Shiny.setInputValue('cal_ledger_toggle', 'AP', {priority: 'event'}); true")
  poll_until(visible, timeout_s = 120, interval_s = 1) && { Sys.sleep(2); TRUE }
}
abrir_dia <- function(fecha) {
  cerrar_modal()
  if (!ir_a_cxp()) return(FALSE)
  # Los datos de ESTE día: sin esperar a que lleguen, la tabla todavía trae los del día anterior.
  n0 <- tryCatch(as.integer(ev("window.HDT ? HDT.recibidos() : 0")), error = function(e) 0L)
  invisible(ev(sprintf("Shiny.setInputValue('ap-cal_click', {date: '%s'}, {priority: 'event'})", format(as.Date(fecha)))))
  poll_until(function() modal_abierta() && isTRUE(tryCatch(ev(sprintf("!!(window.HDT && HDT.estado('%s'))", R)), error = function(e) FALSE)),
             timeout_s = 30) && {
    # La tabla llega después de la ventana («Cargando…»): espera sus filas. Un día que
    # quedó vacío no las trae; la ventana abierta basta para mirarlo.
    poll_until(function() isTRUE(tryCatch(as.integer(ev("HDT.recibidos()")) > n0, error = function(e) FALSE)), timeout_s = 60, interval_s = 0.5)
    poll_until(function() length(tryCatch(ids_del_dia(), error = function(e) NULL)) > 0L, timeout_s = 30, interval_s = 0.5)
    Sys.sleep(1); TRUE
  }
}
# Lo que se ve cuando un día no abre o no trae la fila: para arreglar el caso, no para pasarlo.
diag_dia <- function() {
  d <- tryCatch(ev("(function(){ var m = document.querySelector('.modal.show');
    return { modal: !!m, titulo: m ? (m.querySelector('.modal-title') || {}).textContent : null,
             texto: m ? m.innerText.slice(0, 400) : null,
             tablas: Array.from(document.querySelectorAll('[id$=-hdt]')).map(function(x){ return x.id; }),
             cxp: (function(){ var c = document.getElementById('ap-calendar'); return !!c && c.getBoundingClientRect().height > 0; })(),
             cal: (function(){ var c = document.getElementById('ap-calendar'), w = document.getElementById('cal_ap_wrapper'), a = document.getElementById('cal_ar_wrapper');
               return { existe: !!c, hijos: c ? c.children.length : -1, clases: c ? c.className : null,
                        ap_wrapper: w ? getComputedStyle(w).display : null, ar_wrapper: a ? getComputedStyle(a).display : null,
                        fijo: document.body.classList.contains('hd-cal-fijo'),
                        rect: c ? [c.getBoundingClientRect().width, c.getBoundingClientRect().height] : null,
                        wrect: w ? [w.getBoundingClientRect().width, w.getBoundingClientRect().height] : null,
                        html: c ? c.innerHTML.slice(0, 500) : null,
                        cadena: (function(){ var out = [], e = c; while (e && e !== document.body) { var r = e.getBoundingClientRect();
                          out.push((e.id || e.className || e.tagName).toString().slice(0, 40) + ':' + Math.round(r.height) + ':' + getComputedStyle(e).display); e = e.parentElement; } return out; })(),
                        panel: (function(){ var p = document.getElementById('cf-panel-calendar'); return p ? p.offsetParent !== null : null; })() }; })(),
             pestana: (document.querySelector('.nav-link.active[data-value]') || {}).getAttribute ? document.querySelector('.nav-link.active[data-value]').getAttribute('data-value') : null }; })()"),
    error = function(e) list(error = conditionMessage(e)))
  cat("  DIAG:", jsonlite::toJSON(d, auto_unbox = TRUE), "\n")
  e <- tryCatch(estado(R), error = function(e) NULL)
  cat("  DIAG ids:", paste(utils::head(unique(c(unlist(e$visibles), unlist(e$bloqueadas))), 8), collapse = " ; "), "\n")
}
# Si la fila vive dentro de un grupo cerrado, lo abre; luego la marca con su casilla.
marcar <- function(id, t = R) {
  if (!isTRUE(ev(sprintf("!!HDT.fila('%s', %s)", t, jsonlite::toJSON(id, auto_unbox = TRUE))))) {
    clic(sprintf("document.querySelector('#%s .hdt-grupos-todos')", t))   # ▶▶ abre todos los grupos
    Sys.sleep(0.6)
  }
  # La tabla del día marca con un clic en la fila (sel_fila), como test_dia_hd; con casillas, la casilla.
  f   <- sprintf("HDT.fila('%s', %s)", t, jsonlite::toJSON(id, auto_unbox = TRUE))
  cbx <- sprintf("%s.querySelector('input.hdt-cbx')", f)
  clic(if (isTRUE(ev(sprintf("!!(%s)", cbx)))) cbx else sprintf("%s.children[2]", f))
  id %in% sel(t)
}
# «Mover» de la barra, con la fecha escrita en su campo.
mover_a <- function(fecha, t = R) {
  ed <- sprintf("document.querySelector('#%s .hdt-editar')", t)
  if (!isTRUE(ev(sprintf("!!document.querySelector('#%s .hdt-acciones input.hdt-fecha') && document.querySelector('#%s .hdt-acciones input.hdt-fecha').offsetParent !== null", t, t))))
    clic(ed)
  invisible(ev(sprintf("var i = document.querySelector('#%s .hdt-acciones input.hdt-fecha'); i.value = '%s'; i.dispatchEvent(new Event('input')); i.dispatchEvent(new Event('change'))",
                       t, format(as.Date(fecha)))))
  clic(barra(t, "mover")); Sys.sleep(2)
  TRUE
}
prov_dev <- function(pid) { p <- leer_dev("pasivos_provisions.rds"); p[p$id %in% pid, , drop = FALSE] }
moves_de <- function(doc) { m <- leer_dev("invoice_moves.rds"); if (is.data.frame(m)) m[m$Documento %in% doc, , drop = FALSE] else data.frame() }

# ── Ayudante de los casos de grupos (E3) ────────────────────────────────────
movidas_g <- character()          # las que ya están en DM, de casos anteriores
lineas_mover <- function() { l <- registro(); l[grepl("\\[dia\\] accion=mover ids=", l)] }
grupo_caso <- function(caso, marca = character(), grupo = NULL, mueven) {
  et <- function(x) sprintf("[%s] %s", caso, x)
  if (!ok(et(sprintf("el %s muestra las provisiones de grupos que siguen ahí", DG)), {
      abrir_dia(DG); ids <- ids_del_dia()
      all(vapply(setdiff(names(G), movidas_g), function(k) length(del_id(ids, G[[k]])) == 1L, logical(1)))
    })) { diag_dia(); return(invisible()) }
  ids <- ids_del_dia()
  n0 <- length(lineas_mover())
  for (k in marca) ok(et(sprintf("se marca la fila de %s (y solo se agrega esa)", k)), {
    antes <- sel(); marcar(del_id(ids, G[[k]])); identical(sort(setdiff(sel(), antes)), del_id(ids, G[[k]]))
  })
  if (!is.null(grupo)) {
    tr <- sprintf("Array.from(document.querySelectorAll('#%s tr.hdt-grupo')).filter(function (tr) { return tr.textContent.indexOf(%s) >= 0; })[0]",
                  R, jsonlite::toJSON(PARTE_G(grupo), auto_unbox = TRUE))
    ok(et(sprintf("el grupo %s tiene su casilla", grupo)), isTRUE(ev(sprintf("!!(%s && %s.querySelector('input.hdt-cbx-grupo'))", tr, tr))))
    clic(sprintf("%s.querySelector('input.hdt-cbx-grupo')", tr))
  }
  quiero_ids <- unname(vapply(mueven, function(k) del_id(ids, G[[k]]), ""))
  ok(et(sprintf("la selección es exactamente %s", paste(mueven, collapse = "+"))), setequal(sel(), quiero_ids))
  mover_a(DM)
  ok(et(sprintf("la tabla mandó %d id(s) al servidor", length(mueven))), poll_until(function() {
    l <- lineas_mover(); if (n0) l <- l[-seq_len(n0)]; length(l) == 1L && grepl(sprintf("ids=%d\\b", length(mueven)), l)
  }, timeout_s = 20))
  movidas_g <<- c(movidas_g, mueven)
  ok(et(sprintf("DATO: en dev, %s en %s y las demás en %s", paste(movidas_g, collapse = "+"), DM, DG)),
     poll_until(function() { p <- prov_dev(G); nrow(p) == length(G) &&
       all(as.Date(p$fecha_efectiva[match(G[movidas_g], p$id)]) == DM) &&
       all(as.Date(p$fecha_efectiva[match(G[setdiff(names(G), movidas_g)], p$id)]) == DG) }, timeout_s = 20))
  ok(et("DATO: ninguna fila de invoice_moves con su nombre"), !nrow(moves_de(NOMBRE)))
  ok(et(sprintf("DIBUJO: el %s ya no las muestra y conserva las demás", DG)), {
    abrir_dia(DG); ids <- ids_del_dia()
    all(vapply(names(G), function(k) length(del_id(ids, G[[k]])) == as.integer(!k %in% movidas_g), logical(1)))
  })
  ok(et(sprintf("DIBUJO: el %s muestra las movidas", DM)), {
    abrir_dia(DM); ids <- ids_del_dia()
    all(vapply(movidas_g, function(k) length(del_id(ids, G[[k]])) == 1L, logical(1)))
  })
  cerrar_modal()
}

# ── Los casos ───────────────────────────────────────────────────────────────
CASOS <- list(
  # La provisión del 17 se mueve al 21 (Luis, 2026-12-21; HOTFIX1 62384c01).
  mover_provision = function() {
    if (!ok("[mover_provision] el día 17 muestra la provisión sembrada", abrir_dia(D1) && length(del_id(ids_del_dia(), P1)) == 1L)) {
      diag_dia(); return(invisible())
    }
    id <- del_id(ids_del_dia(), P1)
    if (nzchar(Sys.getenv("CAL_DIAG"))) {
      e <- estado(R)
      cat("  DIAG id:", id, "\n  DIAG lista:", paste(utils::head(unlist(e$lista), 12), collapse = " ; "),
          "\n  DIAG ▶▶:", ev(sprintf("!!document.querySelector('#%s .hdt-grupos-todos')", R)),
          " fila:", ev(sprintf("!!HDT.fila('%s', %s)", R, jsonlite::toJSON(id, auto_unbox = TRUE))),
          " titulo:", ev("(document.querySelector('.modal.show .modal-title') || {}).textContent || ''"), "\n")
    }
    ok("[mover_provision] se marca su fila", marcar(id))
    mover_a(D2)
    ok("[mover_provision] DATO: la provisión guardada en dev dice el 21 (fecha_efectiva y override)",
       poll_until(function() { p <- prov_dev(P1); nrow(p) == 1L && identical(as.Date(p$fecha_efectiva), D2) &&
         identical(as.Date(p$fecha_efectiva_override), D2) }, timeout_s = 20))
    ok("[mover_provision] DATO: su repetición del mes siguiente (mismo nombre) no se movió",
       identical(as.Date(prov_dev(P2)$fecha_efectiva), D3))
    ok("[mover_provision] DATO: ninguna fila de invoice_moves con su nombre", !nrow(moves_de(NOMBRE)))
    ok("[mover_provision] DIBUJO: ya no está el 17", abrir_dia(D1) && !length(del_id(ids_del_dia(), P1)))
    ok("[mover_provision] DIBUJO: está el 21", abrir_dia(D2) && length(del_id(ids_del_dia(), P1)) == 1L)
    if (nzchar(Sys.getenv("CAL_DIAG")))
      cat("  DIAG 21:", ev("(document.querySelector('.modal.show .modal-title') || {}).textContent || ''"), "|",
          paste(utils::head(ids_del_dia(), 6), collapse = " ; "), "\n")
    ok("[mover_provision] DIBUJO: la repetición sigue en su día", abrir_dia(D3) && length(del_id(ids_del_dia(), P2)) == 1L)
    cerrar_modal()
  },
  # PENDIENTES (esqueleto): mover_varias, provisionar, confirmar_pagar, deshacer.

  # ── Grupos (E3; el bug de prod «mover 1 de un grupo mueve todas», f2dfb883) ──
  # Cada caso mueve de DG a DM y revisa: cuántos ids mandó la tabla («[dia] accion=mover
  # ids=n» en la salida de R), la fecha guardada en dev de las 6 provisiones, ninguna
  # fila de invoice_moves, y el dibujo de los dos días. Corren en este orden.
  mover_factura_de_grupo = function() {
    grupo_caso("mover_factura_de_grupo", marca = "A1", mueven = "A1")
  },
  mover_dos_de_grupos_distintos = function() {
    grupo_caso("mover_dos_de_grupos_distintos", marca = c("B1", "A2"), mueven = c("B1", "A2"))
  },
  mover_grupo_completo = function() {
    grupo_caso("mover_grupo_completo", grupo = "C", mueven = c("C1", "C2"))
  }
)

quiero <- strsplit(Sys.getenv("CAL_CASOS", paste(names(CASOS), collapse = ",")), ",")[[1]]
for (n in intersect(names(CASOS), quiero)) {
  cat(sprintf("\n── %s ──\n", n))
  tryCatch(CASOS[[n]](), error = function(e) ok(sprintf("[%s] sin error: %s", n, conditionMessage(e)), FALSE))
}
e <- errores()
ok("sin 'Warning: Error in' ni 'Execution halted' en la salida de R", !length(e))
if (length(e)) cat(paste0("      | ", utils::head(e, 8)), sep = "\n")
fuera <- registro(); fuera <- fuera[grepl("\\[ARRANQUE\\] escritura (omitida|negada)", fuera)]
cat(sprintf("escrituras anuladas fuera de networks/: %d\n", length(fuera)))
if (length(fuera)) cat(paste0("      | ", utils::head(unique(sub(".*escritura (omitida|negada) ", "", fuera)), 10)), sep = "\n")
try(b$close(), silent = TRUE); b <- NULL; stop_bg_app(app); app <- NULL
ok("restauración: networks/ en dev quedó byte por byte como antes", restaurar())
fin()
