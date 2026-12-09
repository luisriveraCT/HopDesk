# =============================================================================
# tests/test_t156_requisiciones_actividad.R
# T156: everything in a requisition's history also reaches the Actividad log,
# and the log says WHICH requisition.
#   1. one event = one log entry per history event, same action, author and
#      requisition (.req_evento); client_id and viewer_home_client_id always;
#   2. the description names folio «título» (up to 3, "y N más"), with the
#      title as it is after an edit; the metadata carries `folios`;
#   3. creating with a provision logs the link too; removing a tag is its own
#      action (quitar_etiqueta_requisiciones);
#   4. decisions carry etapa_antes / etapa_despues / comentario;
#   5. a refused attempt (requisicion_intento_rechazado) logs and writes
#      nothing else;
#   6. a log that fails never fails the action nor its history;
#   7. the viewer: module names in the filter, a "requisiciones" detail that
#      reads like the Historial tab.
# Harness: the one of tests/test_t138_aprobacion.R (in-memory S3 local to
# this test, aws.s3 never patched); log_action is a recorder.
# Run from the repo root: Rscript tests/test_t156_requisiciones_actividad.R
# Counter-test: on 95dcab50 blocks 1-5 and 7 fail.
# =============================================================================
library(testthat)
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble); library(htmltools) })
`%||%` <- function(a, b) if (is.null(a)) b else a

.tomar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% nombres)
      eval(e, globalenv())
}
.tomar("R/global.R", "S3_KEYS")
.tomar("R/persistence.R", c(".normalize", "leer_tabla_para_escribir", ".s3_leer_para_escribir",
                            "modificar_tabla", "rebase_por_id", "confirmaciones_vigentes", ".schema_manual",
                            ".schema_empresas", "safe_load_pagar_hoy", "agenda_sync_activa", ".pagar_hoy_vivo",
                            "s3_key_pagar_hoy_user", ".schema_agenda_sync_config", ".schema_pagar_hoy"))
.tomar("R/erp_connector_registry.R", "SAP_B1_ERP_TYPE")
.tomar("R/bancos_persistence.R", ".schema_bancos_confirmados")
.tomar("R/pasivos_persistence.R", c("etapa_de_provision_en", "PROVISION_PAGADA"))
source("R/pasivos_schemas.R")
source("R/i18n.R")
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
source("R/adjuntos_s3.R")
source("R/empresas_identidad.R")
source("R/agenda_filas.R")
source("R/requisiciones_persistence.R")

# ── In-memory S3 ─────────────────────────────────────────────────────────────
.mem <- new.env()
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.s3_key <- function(key, client_id = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("sin client_id en .s3_key")
  paste0(tolower(client_id), "/", key)
}
.s3_read_with <- function(key, client_id = NULL) .mem[[.s3_key(key, client_id)]]
.s3_existe <- function(key, client_id) exists(.s3_key(key, client_id), envir = .mem, inherits = FALSE)
ESCRITAS <- character()
.s3_write <- function(obj, key, client_id = NULL, permitir_reduccion = FALSE, ...) {
  ESCRITAS <<- c(ESCRITAS, key)
  assign(.s3_key(key, client_id), obj, envir = .mem)
}
.adj_s3_poner <- function(bytes, llave, mime) invisible(TRUE)

LOG <- list()
grabadora <- function(user, module, action, description, target_id = NA_character_, s3_key = NA_character_,
                      metadata = NULL, client_id = NULL, viewer_home_client_id = NULL) {
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                   target_id = target_id, metadata = metadata,
                                   client_id = client_id, home = viewer_home_client_id)
  invisible(NULL)
}
log_action <- grabadora

CID <- "cliente_prueba"
T0 <- as.POSIXct(Sys.time() - 3600, tz = "UTC")
reiniciar <- function(encendido = TRUE) {
  rm(list = ls(.mem), envir = .mem); ESCRITAS <<- character(); LOG <<- list()
  log_action <<- grabadora
  .req_ultimo$reqs <- NULL
  assign(.s3_key(S3_KEYS$group_config, CID),
         list(group_name = "Prueba", req_aprobacion = encendido, req_aprobacion_desde = T0), envir = .mem)
  assign(.s3_key(S3_KEYS$usuarios, CID), data.frame(
    username = c("compras1", "jefe", "jefe2", "mirón"),
    tier     = c("compras", "admin", "admin", "analysis"),
    permisos = "{}", deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE), envir = .mem)
}
tabla <- function(clave) .mem[[.s3_key(REQ_KEYS[[clave]], CID)]]
poner_provision <- function(id) {
  k <- .s3_key(S3_KEYS$pasivos_provisions, CID)
  p <- .normalize(.mem[[k]], .schema_pasivos_provision)
  p <- dplyr::bind_rows(p[p$id != id, ], tibble::tibble(id = id, estado = "provisional", amount_pago = 20000,
         empresa = "NCS", parte = "CFE", moneda_pago = "MXN", fecha_efectiva = as.Date("2026-12-15")))
  assign(k, p, envir = .mem)
}
base_req <- list(titulo = "Cemento", empresa = "NCS", proveedor = "Cemex", monto = 15000, moneda = "MXN")
acciones <- function() vapply(LOG, `[[`, "", "action")
ultima <- function(a) { x <- Filter(function(e) identical(e$action, a), LOG); if (length(x)) x[[length(x)]] else NULL }

# Each history row <-> one log entry: (requisition, history action, author).
huella_historial <- function() {
  h <- tabla("historial")
  sort(paste(h$requisicion_id, h$accion, h$por))
}
huella_log <- function() {
  x <- unlist(lapply(Filter(function(e) e$action %in% names(.REQ_ACCION_DE_LOG), LOG), function(e) {
    ids <- strsplit(as.character(e$target_id), ",", fixed = TRUE)[[1]]
    paste(ids, unname(.REQ_ACCION_DE_LOG[[e$action]]), e$user)
  }))
  sort(x %||% character())
}

# ── 1. Every history event has its log entry ────────────────────────────────
test_that("1. cada evento del historial tiene su entrada en Actividad (misma acción, persona y requisición)", {
  reiniciar(encendido = TRUE)
  carp <- requisiciones_carpeta_crear(CID, list(nombre = "Obra norte"), "jefe")
  a <- requisicion_crear(CID, base_req, "compras1")$id
  b <- requisicion_crear(CID, modifyList(base_req, list(titulo = "Varilla")), "compras1")$id
  requisicion_editar(CID, a, list(notas = "para el lunes"), "compras1")
  requisiciones_mover(CID, c(a, b), carp, "jefe")
  requisicion_comentar(CID, a, "¿ya llegó?", "jefe")
  ev <- evidencia_tabla_agregar(CID, a, tabla_pegada_preparar("Concepto\tMonto\nCemento\t15000"), "Cotización", TRUE, "compras1")
  evidencia_papelera(CID, ev, "compras1")
  evidencia_restaurar(CID, ev, "compras1")
  requisiciones_etiquetar(CID, c(a, b), "urgent", "jefe")
  requisiciones_etiquetar(CID, b, NA, "jefe")
  requisicion_devolver(CID, a, "jefe", "falta la cotización firmada")
  requisicion_reenviar(CID, a, "compras1")
  requisicion_aprobar(CID, a, "jefe2", "ok")
  requisicion_rechazar(CID, b, "jefe", "no se necesita")
  requisiciones_papelera(CID, b, "jefe")
  requisiciones_restaurar(CID, b, "jefe")

  expect_true(length(huella_historial()) >= 18L)
  expect_identical(huella_log(), huella_historial())
  # Every entry: module, client and home (a client's own user: home = the client).
  for (e in LOG) {
    expect_identical(e$module, "requisiciones")
    expect_identical(e$client_id, CID)
    expect_identical(e$home, CID)
  }
  # Removing a tag is its own action now.
  expect_true("quitar_etiqueta_requisiciones" %in% acciones())
  q <- ultima("quitar_etiqueta_requisiciones")
  expect_identical(q$target_id, b)
  expect_identical(tabla("historial")$accion[tabla("historial")$requisicion_id == b &
                                              grepl("etiqueta", tabla("historial")$accion)],
                   c("etiquetada", "etiqueta_quitada"))
})

test_that("1b. staff saltado: home = su cliente de origen, en todas las acciones", {
  reiniciar(encendido = FALSE)
  a <- requisicion_crear(CID, base_req, "luis", home = "hd-admin")$id
  requisicion_comentar(CID, a, "hola", "luis", home = "hd-admin")
  requisiciones_papelera(CID, a, "luis", home = "hd-admin")
  expect_identical(acciones(), c("crear_requisicion", "comentar_requisicion", "papelera_requisiciones"))
  expect_true(all(vapply(LOG, function(e) identical(e$home, "hd-admin") && identical(e$client_id, CID), logical(1))))
})

# ── 2. The description says which requisition ───────────────────────────────
test_that("2. la descripción lleva folio «título» y la metadata los folios; más de 3 = «y N más»", {
  reiniciar(encendido = FALSE)
  r <- requisicion_crear(CID, base_req, "compras1")
  requisicion_comentar(CID, r$id, "hola", "jefe")
  e <- ultima("comentar_requisicion")
  expect_match(e$description, paste0(r$folio, " «Cemento»"), fixed = TRUE)
  expect_identical(unlist(e$metadata$folios), r$folio)
  # After an edit of the title, the next line says the new one.
  requisicion_editar(CID, r$id, list(titulo = "Cemento gris"), "compras1")
  expect_match(ultima("editar_requisicion")$description, "«Cemento gris»", fixed = TRUE)
  requisiciones_papelera(CID, r$id, "jefe")
  expect_match(ultima("papelera_requisiciones")$description, "«Cemento gris»", fixed = TRUE)
  # Five at once: three named, "y 2 más"; all five folios in the metadata.
  ids <- vapply(1:5, function(i) requisicion_crear(CID, modifyList(base_req, list(titulo = paste("Pieza", i))), "compras1")$id, "")
  requisiciones_papelera(CID, ids, "jefe")
  e <- ultima("papelera_requisiciones")
  expect_match(e$description, tr("requisiciones.log.y_mas", n = "2"), fixed = TRUE)
  expect_match(e$description, "«Pieza 1»", fixed = TRUE)
  expect_false(grepl("Pieza 5", e$description, fixed = TRUE))
  expect_length(unlist(e$metadata$folios), 5L)
  # A long title is cut in the line (the metadata keeps the folio).
  largo <- strrep("x", 200)
  r2 <- requisicion_crear(CID, modifyList(base_req, list(titulo = largo)), "compras1")
  expect_false(grepl(largo, ultima("crear_requisicion")$description, fixed = TRUE))
  expect_match(ultima("crear_requisicion")$description, r2$folio, fixed = TRUE)
})

# ── 3. Creating with a provision logs the link ──────────────────────────────
test_that("3. crear con provisión: el log también tiene la liga (como el historial)", {
  reiniciar(encendido = FALSE)
  poner_provision("prov-1")
  r <- requisicion_crear(CID, modifyList(base_req, list(provision_id = "prov-1")), "compras1")
  expect_identical(acciones(), c("crear_requisicion", "ligar_provision"))
  l <- ultima("ligar_provision")
  expect_identical(l$target_id, r$id)
  expect_identical(l$metadata$provision_id, "prov-1")
  expect_true(isTRUE(l$metadata$al_crear))
  expect_match(l$description, r$folio, fixed = TRUE)
  expect_identical(huella_log(), huella_historial())
  # The link's entry does not carry the history table's change as its own.
  expect_false(identical(l$metadata$tabla, "historial"))
})

# ── 4. Decisions: stage before and after, comment ───────────────────────────
test_that("4. decisiones: quién, etapa antes y después, comentario y folio", {
  reiniciar(encendido = TRUE)
  r <- requisicion_crear(CID, base_req, "compras1")
  requisicion_devolver(CID, r$id, "jefe", "falta la cotización")
  d <- ultima("devolver_requisicion")
  expect_identical(d$user, "jefe")
  expect_identical(d$metadata$etapa_antes, "por_aprobar")
  expect_identical(d$metadata$etapa_despues, "devuelta")
  expect_identical(d$metadata$comentario, "falta la cotización")
  expect_match(d$description, r$folio, fixed = TRUE)
  expect_match(d$description, paste0(tr("requisiciones.etapa.por_aprobar"), " → ", tr("requisiciones.etapa.devuelta")), fixed = TRUE)
  requisicion_reenviar(CID, r$id, "compras1")
  e <- ultima("reenviar_requisicion")
  expect_identical(c(e$metadata$etapa_antes, e$metadata$etapa_despues), c("devuelta", "por_aprobar"))
  requisicion_aprobar(CID, r$id, "jefe2")
  a <- ultima("aprobar_requisicion")
  expect_identical(c(a$metadata$etapa_antes, a$metadata$etapa_despues), c("por_aprobar", "aprobada"))
  expect_identical(a$user, "jefe2")
  # P2: editing the amount of an approved one sends it back (system), logged as such.
  requisicion_editar(CID, r$id, list(monto = 99999), "compras1")
  s <- ultima("reenviar_requisicion")
  expect_identical(c(s$metadata$etapa_antes, s$metadata$etapa_despues), c("aprobada", "por_aprobar"))
  expect_true(isTRUE(s$metadata$sistema))
  expect_identical(huella_log(), huella_historial())
})

# ── 5. A refused attempt ────────────────────────────────────────────────────
test_that("5. intento rechazado: queda en Actividad y no escribe nada más", {
  reiniciar(encendido = TRUE)
  r <- requisicion_crear(CID, base_req, "compras1")
  LOG <<- list(); ESCRITAS <<- character()
  requisicion_intento_rechazado(CID, r$id, "aprobada", "mirón", "can_approve_requisiciones", home = CID)
  expect_identical(acciones(), "intento_rechazado_requisicion")
  e <- LOG[[1]]
  expect_identical(e$user, "mirón")
  expect_identical(e$target_id, r$id)
  expect_identical(e$client_id, CID)
  expect_identical(e$metadata$decision, "aprobada")
  expect_identical(e$metadata$permiso, "can_approve_requisiciones")
  expect_identical(e$metadata$resultado, "rechazado")
  expect_match(e$description, r$folio, fixed = TRUE)
  expect_match(e$description, tr("requisiciones.log.verbo.aprobada"), fixed = TRUE)
  expect_length(ESCRITAS, 0L)                       # no decision, no history row
  expect_null(tabla("aprobaciones"))
  # Never throws, even without an id or with a log that fails.
  log_action <<- function(...) stop("S3 caído")
  expect_silent(suppressMessages(requisicion_intento_rechazado(CID, NULL, "rechazada", "mirón", "can_approve_requisiciones")))
})

# ── 6. A log that fails ─────────────────────────────────────────────────────
test_that("6. un log que falla no rompe la acción ni su historial", {
  reiniciar(encendido = FALSE)
  log_action <<- function(...) stop("S3 caído")
  r <- suppressMessages(requisicion_crear(CID, base_req, "compras1"))
  suppressMessages(requisicion_comentar(CID, r$id, "hola", "jefe"))
  suppressMessages(requisiciones_papelera(CID, r$id, "jefe"))
  expect_identical(nrow(tabla("requisiciones")), 1L)
  expect_false(is.na(tabla("requisiciones")$papelera_en))
  expect_identical(sort(tabla("historial")$accion), c("comentario", "creada", "papelera"))
})

# ── 7. The viewer ───────────────────────────────────────────────────────────
source("R/audit_log_viewer_module.R")
test_that("7a. el filtro de Módulo muestra nombres; el valor sigue siendo el módulo guardado", {
  o <- audit_modulo_opciones(c("requisiciones", "bancos", "modulo_raro", NA, ""))
  expect_identical(unname(o[1]), "Todos")
  expect_identical(unname(o[names(o) == "Requisiciones"]), "requisiciones")
  expect_identical(unname(o[names(o) == "modulo_raro"]), "modulo_raro")   # no name: as written
  expect_length(o, 4L)
  expect_identical(audit_modulo_nombre("pagar_hoy"), "Pagar hoy")
})

test_that("7b. el detalle de Requisiciones se lee como su Historial", {
  expect_identical(.audit_detail_kind("requisiciones", "aprobar_requisicion"), "requisiciones")
  reiniciar(encendido = TRUE)
  r <- requisicion_crear(CID, base_req, "compras1")
  requisicion_devolver(CID, r$id, "jefe", "falta la cotización")
  d <- ultima("devolver_requisicion")
  fila <- data.frame(ts = format(Sys.time()), user = "jefe", module = "requisiciones", action = "devolver_requisicion",
                     description = d$description, target_id = d$target_id,
                     metadata = as.character(jsonlite::toJSON(d$metadata, auto_unbox = TRUE, null = "null")),
                     stringsAsFactors = FALSE)
  h <- as.character(.audit_detail_modal_body(fila))
  expect_match(h, tr("requisiciones.historial.devuelta"), fixed = TRUE)
  expect_match(h, r$folio, fixed = TRUE)
  expect_match(h, tr("requisiciones.etapa.por_aprobar"), fixed = TRUE)
  expect_match(h, tr("requisiciones.etapa.devuelta"), fixed = TRUE)
  expect_match(h, "falta la cotización", fixed = TRUE)
  expect_match(h, "Requisiciones", fixed = TRUE)                    # Módulo: by name
  # An edit shows the field, before and after.
  requisicion_editar(CID, r$id, list(notas = "nota nueva"), "compras1")
  e <- ultima("editar_requisicion")
  fila$action <- "editar_requisicion"
  fila$metadata <- as.character(jsonlite::toJSON(e$metadata, auto_unbox = TRUE, null = "null"))
  h <- as.character(.audit_detail_modal_body(fila))
  expect_match(h, "nota nueva", fixed = TRUE)
  expect_match(h, tr("requisiciones.historial.editada"), fixed = TRUE)
  # The refused attempt says so.
  requisicion_intento_rechazado(CID, r$id, "aprobada", "mirón", "can_approve_requisiciones")
  i <- ultima("intento_rechazado_requisicion")
  fila$action <- "intento_rechazado_requisicion"; fila$user <- "mirón"
  fila$metadata <- as.character(jsonlite::toJSON(i$metadata, auto_unbox = TRUE, null = "null"))
  h <- as.character(.audit_detail_modal_body(fila))
  expect_match(h, tr("tablas.actividad.req.resultado"), fixed = TRUE)
  expect_match(h, permiso_nombre("can_approve_requisiciones"), fixed = TRUE)
  # A pre-T156 row (no folios, no stages) still renders, with its id.
  fila$action <- "papelera_requisiciones"
  fila$metadata <- as.character(jsonlite::toJSON(list(tabla = "requisiciones", ids = list("abcdef1234")), auto_unbox = TRUE))
  h <- as.character(.audit_detail_modal_body(fila))
  expect_match(h, "abcdef12", fixed = TRUE)
})
