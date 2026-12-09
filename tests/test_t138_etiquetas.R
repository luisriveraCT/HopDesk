# T138 F2: the A/B/C tags of requisitions (R/requisiciones_persistence.R),
# on the same in-memory S3 as tests/test_t138_aprobacion.R.
# Counter-test: on 4d50322d there is no requisiciones_etiquetar() nor tag table.
# --- (prelude copied from test_t138_aprobacion.R; its header follows) ---
# T138 F1: approval of requisitions (R/requisiciones_persistence.R).
#   1. the pure stage rule (requisiciones_aprobacion_en / requisiciones_etapas_en)
#   2. decisions on the server: separation of duties, required comment, only
#      when needed and without a live provision, two approvers at once, a
#      failed read writes nothing, T72 and Panorama notices
#   3. the door: a provision only for an approved one (and P5: a rejection
#      stays even with the switch off)
#   4. P2: changing the amount / currency / supplier / company of an approved
#      one sends it back to por_aprobar; other fields do not
#   5. the switch off (or before its date, or born linked) = exactly as before
# Counter-test: on 4b5004ab requisicion_ligar_provision links a requisition
# "por aprobar" (there is no door) and the decision functions do not exist.
# S3 is an in-memory store local to this test (aws.s3 is never patched).
# Run from the repo root: Rscript tests/test_t138_etiquetas.R
library(testthat)
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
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
                            "s3_key_pagar_hoy_user", ".schema_agenda_sync_config", ".schema_pagar_hoy",
                            # P7: the Agenda's own write, with its door
                            "save_pagar_hoy", ".agenda_exigir_aprobadas", "rebase_pagar_hoy", ".ph_clave", ".ph_firma"))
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
source("R/notificaciones.R")   # T138 F3: the queue a tag enters

# ── In-memory S3 ─────────────────────────────────────────────────────────────
.mem <- new.env()
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.fallar_lecturas <- FALSE
.s3_key <- function(key, client_id = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("sin client_id en .s3_key")
  paste0(tolower(client_id), "/", key)
}
.s3_read_with <- function(key, client_id = NULL) { if (.fallar_lecturas) return(NULL); .mem[[.s3_key(key, client_id)]] }
.s3_existe <- function(key, client_id) { if (.fallar_lecturas) return(NA); exists(.s3_key(key, client_id), envir = .mem, inherits = FALSE) }
ESCRITAS <- character()
.s3_write <- function(obj, key, client_id = NULL, permitir_reduccion = FALSE, ...) {
  ESCRITAS <<- c(ESCRITAS, key)
  assign(.s3_key(key, client_id), obj, envir = .mem)
}
LOG <- list()
log_action <- function(user, module, action, ...) { LOG[[length(LOG) + 1L]] <<- list(user = user, action = action, ...); invisible(TRUE) }

CID <- "cliente_prueba"
T0 <- as.POSIXct(Sys.time() - 3600, tz = "UTC")   # the switch went on an hour ago
reiniciar <- function(encendido = TRUE, desde = T0) {
  rm(list = ls(.mem), envir = .mem); .fallar_lecturas <<- FALSE; ESCRITAS <<- character(); LOG <<- list()
  assign(.s3_key(S3_KEYS$group_config, CID),
         list(group_name = "Prueba", req_aprobacion = if (is.na(encendido)) NA else encendido,
              req_aprobacion_desde = desde), envir = .mem)
  assign(.s3_key(S3_KEYS$usuarios, CID), data.frame(
    username = c("compras1", "jefe", "jefe2", "mirón"),
    tier     = c("compras", "admin", "admin", "analysis"),
    permisos = "{}", deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE), envir = .mem)
}
apagar <- function() {
  k <- .s3_key(S3_KEYS$group_config, CID); g <- .mem[[k]]; g$req_aprobacion <- FALSE; assign(k, g, envir = .mem)
}
tabla <- function(clave) .mem[[.s3_key(REQ_KEYS[[clave]], CID)]]
poner_provision <- function(id, estado = "provisional") {
  k <- .s3_key(S3_KEYS$pasivos_provisions, CID)
  p <- .normalize(.mem[[k]], .schema_pasivos_provision)
  p <- dplyr::bind_rows(p[p$id != id, ], tibble::tibble(id = id, estado = estado, amount_pago = 20000,
         empresa = "NCS", parte = "CFE", moneda_pago = "MXN", fecha_efectiva = as.Date("2026-12-15")))
  assign(k, p, envir = .mem)
}
base_req <- list(titulo = "Cemento", empresa = "NCS", proveedor = "Cemex", monto = 15000, moneda = "MXN")
etapa <- function(id) { v <- requisiciones_vista(CID); v$etapa[v$id == id] }
clave_err <- function(expr) {
  e <- tryCatch({ force(expr); NULL }, error = identity)
  if (is.null(e)) return("sin_error")
  e$clave %||% conditionMessage(e)
}
# Who got the aviso `clave` (avisos_personales() stores one row per person, clave|user).
dest_de <- function(clave) { a <- avisos(); k <- startsWith(a$clave %||% character(), paste0(clave, "|")); sort(vapply(a$usuarios[k], function(x) paste(jsonlite::fromJSON(x), collapse = ","), character(1), USE.NAMES = FALSE)) }
cuerpo_de <- function(clave) { a <- avisos(); a$cuerpo[startsWith(a$clave %||% character(), paste0(clave, "|"))] }
avisos <- function() { a <- avisos_leer(CID); if (is.null(a)) tibble::tibble(clave = character(), usuarios = character(), titulo = character(), cuerpo = character()) else a }

# The dictionary's list of tags (R/hd_columnas.R) only, without loading the engine.
.tomar("R/hd_columnas.R", "HD_ETIQUETAS")
usuarios_mas <- function() {
  k <- .s3_key(S3_KEYS$usuarios, CID); u <- .mem[[k]]
  u <- rbind(u, data.frame(username = "compras2", tier = "compras", permisos = "{}", deleted = FALSE, activo = TRUE))
  assign(k, u, envir = .mem)
}
etq <- function(id) { v <- requisiciones_vista(CID); v$etiqueta[match(id, v$id)] }

test_that("E1. las tres etiquetas son las de las facturas (HD_ETIQUETAS), en su orden", {
  expect_identical(REQ_ETIQUETAS, names(HD_ETIQUETAS))
})

test_that("E2. poner, repetir, cambiar y quitar: solo escribe cuando cambia; la vigente es la última", {
  reiniciar(encendido = FALSE)
  a <- requisicion_crear(CID, base_req, "compras1")$id; b <- requisicion_crear(CID, base_req, "compras1")$id
  r <- requisiciones_etiquetar(CID, c(a, b), "urgent", "jefe")
  expect_setequal(r$hechas, c(a, b)); expect_identical(etq(c(a, b)), c("urgent", "urgent"))
  k <- length(LOG)
  r <- requisiciones_etiquetar(CID, c(a, b), "urgent", "jefe")
  expect_length(r$hechas, 0); expect_setequal(r$omitidas, c(a, b)); expect_equal(nrow(tabla("etiquetas")), 2L)
  expect_equal(length(LOG), k)                            # nothing changed: no activity line either
  requisiciones_etiquetar(CID, a, "important", "jefe")
  expect_identical(etq(c(a, b)), c("important", "urgent"))
  requisiciones_etiquetar(CID, a, NA, "jefe")
  expect_true(is.na(etq(a)))
  expect_length(requisiciones_etiquetar(CID, a, NA, "jefe")$hechas, 0)    # already without one
  expect_equal(nrow(tabla("etiquetas")), 4L)                                # only grows
  expect_identical(clave_err(requisiciones_etiquetar(CID, a, "rojo", "jefe")), "requisiciones.error.etiqueta")
  expect_equal(nrow(tabla("etiquetas")), 4L)
})

test_that("E3. pagada y papelera no se etiquetan; a una rechazada solo se le quita", {
  reiniciar()
  x <- requisicion_crear(CID, base_req, "compras1")$id
  requisiciones_etiquetar(CID, x, "both", "jefe")
  requisicion_rechazar(CID, x, "jefe", "no")
  expect_length(requisiciones_etiquetar(CID, x, "urgent", "jefe")$hechas, 0)
  expect_identical(etq(x), "both")
  expect_identical(requisiciones_etiquetar(CID, x, NA, "jefe")$hechas, x)
  y <- requisicion_crear(CID, base_req, "compras1")$id
  requisiciones_papelera(CID, y, "compras1")
  expect_length(requisiciones_etiquetar(CID, y, "urgent", "jefe")$hechas, 0)
  # Paid: a confirmation of its provision.
  reiniciar(encendido = FALSE)
  poner_provision("p1", estado = "item_confirmed")
  z <- requisicion_crear(CID, modifyList(base_req, list(provision_id = "p1")), "compras1")$id
  k <- .s3_key(S3_KEYS$bancos_confirmados, CID)
  assign(k, .normalize(tibble::tibble(confirmacion_id = "c1", provision_id = "p1", importe = 1, moneda = "MXN",
                                      eliminado = FALSE, action = "confirmed", confirmado_at = Sys.time()),
                       .schema_bancos_confirmados), envir = .mem)
  expect_identical(requisiciones_vista(CID)$etapa[requisiciones_vista(CID)$id == z], "pagada")
  expect_length(requisiciones_etiquetar(CID, z, "urgent", "jefe")$hechas, 0)
})

test_that("E4. dos sesiones etiquetando a la vez: ninguna fila se pierde y manda la última", {
  reiniciar(encendido = FALSE)
  a <- requisicion_crear(CID, base_req, "compras1")$id
  orig <- .req_modificar
  .req_modificar <<- function(tabla, cid, cambio) {
    if (identical(tabla, "etiquetas") && !exists(".carrera_hecha", envir = globalenv())) {
      assign(".carrera_hecha", TRUE, envir = globalenv())
      orig("etiquetas", cid, function(df) dplyr::bind_rows(df, tibble::tibble(
        id = "de_A", requisicion_id = a, etiqueta = "urgent", por = "jefe2", en = .req_ahora() - 1)))
    }
    orig(tabla, cid, cambio)
  }
  requisiciones_etiquetar(CID, a, "important", "jefe")
  .req_modificar <<- orig; rm(".carrera_hecha", envir = globalenv())
  expect_setequal(tabla("etiquetas")$etiqueta, c("urgent", "important"))
  expect_identical(etq(a), "important")
})

test_that("E6 (F3). poner una etiqueta la encola para Notificaciones; quitarla o repetirla no; la cola que falla no quita la etiqueta", {
  reiniciar(encendido = FALSE)
  a <- requisicion_crear(CID, base_req, "compras1")$id; b <- requisicion_crear(CID, base_req, "compras1")$id
  cola <- function() .mem[[.s3_key(NOTIF_PENDIENTES_KEY, CID)]]
  r <- requisiciones_etiquetar(CID, c(a, b), "urgent", "jefe")
  expect_equal(nrow(cola()), 2L)
  expect_setequal(cola()$requisicion_id, c(a, b))
  expect_setequal(cola()$etiqueta_fila_id, r$filas)                 # the tag rows, the key of the decision
  expect_true(all(cola()$etiqueta == "urgent") && all(cola()$por == "jefe"))
  requisiciones_etiquetar(CID, c(a, b), "urgent", "jefe")           # the same again: nothing written
  expect_equal(nrow(cola()), 2L)
  requisiciones_etiquetar(CID, a, NA, "jefe")                       # taking it off queues nothing
  expect_equal(nrow(cola()), 2L)
  requisiciones_etiquetar(CID, a, "important", "jefe")
  expect_equal(nrow(cola()), 3L)
  # The queue's write fails: the tag is still put (and logged).
  orig <- .s3_modificar
  .s3_modificar <<- function(key, ...) if (identical(key, NOTIF_PENDIENTES_KEY)) stop("S3 caído") else orig(key, ...)
  on.exit(.s3_modificar <<- orig, add = TRUE)
  k <- length(LOG)
  expect_message(requisiciones_etiquetar(CID, b, "both", "jefe"), "cola de Notificaciones")
  expect_identical(etq(b), "both")
  expect_equal(length(LOG), k + 1L)
  expect_equal(nrow(cola()), 3L)
})

test_that("E5. T72, historial, línea del tiempo y aviso a todos los que ven Requisiciones menos el autor", {
  reiniciar(encendido = FALSE); usuarios_mas()
  a <- requisicion_crear(CID, base_req, "compras1")$id
  r <- requisiciones_etiquetar(CID, a, "urgent", "jefe")
  expect_true("etiquetar_requisiciones" %in% vapply(LOG, function(x) x$action, character(1)))
  desc <- LOG[[length(LOG)]]$description                  # the letter people see, never the code
  expect_true(grepl("^Etiqueta A puesta a REQ-", desc) && !grepl("urgent", desc, fixed = TRUE))   # T156
  expect_true("etiquetada" %in% tabla("historial")$accion)
  ev <- requisiciones_eventos(CID); ev <- ev[ev$requisicion_id == a, ]
  expect_true("etiquetada" %in% ev$detalle)
  expect_identical(dest_de(paste("etiquetas", r$filas, "urgent", sep = "|")), c("compras1", "compras2", "jefe2"))
  n <- nrow(avisos())
  requisiciones_etiquetar(CID, a, NA, "jefe")
  expect_equal(nrow(avisos()), n)                         # taking it off tells nobody
})
