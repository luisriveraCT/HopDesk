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
# Run from the repo root: Rscript tests/test_t138_aprobacion.R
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

# ── 1. The pure rule ─────────────────────────────────────────────────────────
test_that("1. regla pura: estado por la última decisión, solo donde se requiere", {
  r <- tibble::tibble(id = c("a", "b", "c", "d", "e", "f"),
                      creado = T0 + c(10, 10, 10, -10, 10, 10),
                      ligada_en = as.POSIXct(c(NA, NA, NA, NA, T0 + 10, NA), tz = "UTC", origin = "1970-01-01"))
  ap <- tibble::tibble(id = paste0("x", 1:5), requisicion_id = c("b", "c", "c", "f", "d"),
                       decision = c("aprobada", "devuelta", "reenviada", "rechazada", "rechazada"),
                       comentario = NA_character_, motivo = NA_character_, por = "jefe", en = T0 + 1:5)
  on <- list(req_aprobacion = TRUE, req_aprobacion_desde = T0)
  expect_identical(requisiciones_aprobacion_en(r, ap, on),
                   c("por_aprobar", "aprobada", "por_aprobar", "rechazada", NA, "rechazada"))
  # d: before the date, needs none -- but its rejection stays (P5); e: born linked
  # Off: only rejections stay.
  expect_identical(requisiciones_aprobacion_en(r, ap, list(req_aprobacion = FALSE)),
                   c(NA, NA, NA, "rechazada", NA, "rechazada"))
  expect_identical(requisiciones_aprobacion_en(r, NULL, NULL), rep(NA_character_, 6))
  # Switch on with an unreadable date: every one needs it (fail closed), except born linked.
  expect_identical(.req_aprobacion_requerida(r, list(req_aprobacion = TRUE, req_aprobacion_desde = "no es fecha")),
                   c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE))
  # A tie in `en`: the file's order decides.
  empate <- tibble::tibble(id = c("y1", "y2"), requisicion_id = "a", decision = c("devuelta", "reenviada"),
                           comentario = NA, motivo = NA, por = "jefe", en = T0 + 1)
  expect_identical(requisiciones_aprobacion_en(r[1, ], empate, on), "por_aprobar")
  # Anything that is not TRUE is off.
  for (x in list(NA, "TRUE", 1L, NULL, list(), FALSE)) expect_false(any(.req_aprobacion_requerida(r, list(req_aprobacion = x))))
})

# ── 2. Decisions ─────────────────────────────────────────────────────────────
test_that("2a. por aprobar al crearse; la propia no; devolver/rechazar exigen comentario", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  expect_identical(etapa(r$id), "por_aprobar")
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, "compras1")), "requisiciones.error.propia")
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, "COMPRAS1 ")), "requisiciones.error.propia")
  expect_identical(clave_err(requisicion_rechazar(CID, r$id, "compras1", "no")), "requisiciones.error.propia")
  expect_identical(clave_err(requisicion_devolver(CID, r$id, "jefe", "  ")), "requisiciones.error.comentario_obligatorio")
  expect_identical(clave_err(requisicion_rechazar(CID, r$id, "jefe", NULL)), "requisiciones.error.comentario_obligatorio")
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, NA)), "requisiciones.error.sin_usuario")
  expect_null(tabla("aprobaciones"))   # nothing was written
})

test_that("2b. devuelta -> solo el solicitante la reenvía -> aprobada; T72 y avisos", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  expect_identical(dest_de(paste("requisiciones", r$id, "por_aprobar", sep = "|")), c("jefe", "jefe2"))
  # approvers only: not the author, not a user without the permission
  requisicion_devolver(CID, r$id, "jefe", "Falta la cotización")
  expect_identical(etapa(r$id), "devuelta")
  u <- tabla("aprobaciones"); cl <- paste("aprobaciones", u$id[1], "devuelta", sep = "|")
  expect_identical(dest_de(cl), "compras1")
  expect_true(grepl("Falta la cotización", cuerpo_de(cl)[1], fixed = TRUE))
  expect_identical(clave_err(requisicion_reenviar(CID, r$id, "jefe")), "requisiciones.error.reenviar_solo_solicitante")
  requisicion_reenviar(CID, r$id, "compras1")
  expect_identical(etapa(r$id), "por_aprobar")
  requisicion_aprobar(CID, r$id, "jefe2")
  expect_identical(etapa(r$id), "aprobada")
  acciones <- vapply(LOG, function(x) x$action, character(1))
  expect_true(all(c("devolver_requisicion", "reenviar_requisicion", "aprobar_requisicion") %in% acciones))
  expect_identical(tabla("aprobaciones")$decision, c("devuelta", "reenviada", "aprobada"))
  # Decided: no second decision.
  expect_identical(clave_err(requisicion_rechazar(CID, r$id, "jefe", "tarde")), "requisiciones.error.ya_decidida")
})

test_that("2c. dos aprobadores a la vez: gana el primero, el segundo ve el aviso y no se escribe nada más", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  vista_b <- requisiciones_vista(CID)                 # session B sees it "por aprobar"
  expect_identical(vista_b$etapa, "por_aprobar")
  requisicion_aprobar(CID, r$id, "jefe")              # session A decides first
  # B's decision is checked inside modificar_tabla, on S3 as it is NOW.
  e <- tryCatch(requisicion_rechazar(CID, r$id, "jefe2", "No hay presupuesto"), error = identity)
  expect_s3_class(e, "req_error")
  expect_identical(e$clave, "requisiciones.error.ya_decidida")
  expect_true(grepl(tr("requisiciones.etapa.aprobada"), conditionMessage(e), fixed = TRUE))
  expect_equal(nrow(tabla("aprobaciones")), 1L)
  expect_identical(etapa(r$id), "aprobada")
  # The race inside the write itself: A's row lands between B's checks and B's write.
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  orig <- .req_modificar
  .req_modificar <<- function(tabla, cid, cambio) {
    if (identical(tabla, "aprobaciones") && !exists(".carrera_hecha", envir = globalenv())) {
      assign(".carrera_hecha", TRUE, envir = globalenv())
      orig("aprobaciones", cid, function(df) dplyr::bind_rows(df, tibble::tibble(
        id = "de_A", requisicion_id = r$id, decision = "aprobada", comentario = NA_character_,
        motivo = NA_character_, por = "jefe", en = .req_ahora())))
    }
    orig(tabla, cid, cambio)
  }
  e <- tryCatch(requisicion_rechazar(CID, r$id, "jefe2", "No hay presupuesto"), error = identity)
  .req_modificar <<- orig; rm(".carrera_hecha", envir = globalenv())
  expect_identical(e$clave, "requisiciones.error.ya_decidida")
  expect_identical(tabla("aprobaciones")$id, "de_A")
})

test_that("2d. una lectura fallida no escribe nada; con provisión, pagada o en papelera no se decide", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  n0 <- length(ESCRITAS)
  .fallar_lecturas <<- TRUE
  expect_error(requisicion_aprobar(CID, r$id, "jefe"))
  .fallar_lecturas <<- FALSE
  expect_null(tabla("aprobaciones")); expect_equal(length(ESCRITAS), n0)
  requisiciones_papelera(CID, r$id, "compras1")
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, "jefe")), "requisiciones.error.en_papelera")
  # Needs none (switch off): nothing to decide.
  reiniciar(encendido = FALSE)
  r <- requisicion_crear(CID, base_req, "compras1")
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, "jefe")), "requisiciones.error.no_requiere")
  # With a live provision (linked before approvals were on).
  reiniciar(desde = T0 + 1e9)
  r <- requisicion_crear(CID, base_req, "compras1")
  poner_provision("p1"); requisicion_ligar_provision(CID, r$id, "p1", "jefe")
  k <- .s3_key(S3_KEYS$group_config, CID); g <- .mem[[k]]; g$req_aprobacion_desde <- T0 - 1e9; assign(k, g, envir = .mem)
  expect_identical(clave_err(requisicion_aprobar(CID, r$id, "jefe")), "requisiciones.error.decision_con_provision")
})

# ── 3. The door ──────────────────────────────────────────────────────────────
test_that("3. la provisión solo para una aprobada; Rechazada sigue cerrada con el interruptor apagado (P5)", {
  reiniciar()
  poner_provision("p1"); poner_provision("p2")
  r <- requisicion_crear(CID, base_req, "compras1")
  expect_identical(clave_err(requisicion_ligar_provision(CID, r$id, "p1", "jefe")), "requisiciones.error.no_aprobada")
  expect_true(all(is.na(tabla("requisiciones")$provision_id)))
  requisicion_devolver(CID, r$id, "jefe", "corrige")
  expect_identical(clave_err(requisicion_ligar_provision(CID, r$id, "p1", "jefe")), "requisiciones.error.no_aprobada")
  requisicion_reenviar(CID, r$id, "compras1"); requisicion_aprobar(CID, r$id, "jefe")
  expect_identical(clave_err(requisicion_ligar_provision(CID, r$id, "p1", "jefe")), "sin_error")
  expect_identical(etapa(r$id), "provisionada")
  # Rejected: closed, also with the switch off.
  x <- requisicion_crear(CID, base_req, "compras1")
  requisicion_rechazar(CID, x$id, "jefe", "No procede")
  expect_identical(etapa(x$id), "rechazada")
  expect_identical(clave_err(requisicion_ligar_provision(CID, x$id, "p2", "jefe")), "requisiciones.error.no_aprobada")
  expect_identical(clave_err(requisicion_editar(CID, x$id, list(titulo = "otro"), "compras1")), "requisiciones.error.rechazada")
  apagar()
  expect_identical(etapa(x$id), "rechazada")
  expect_identical(clave_err(requisicion_ligar_provision(CID, x$id, "p2", "jefe")), "requisiciones.error.no_aprobada")
  # In the trash and back: still rejected.
  requisiciones_papelera(CID, x$id, "compras1"); requisiciones_restaurar(CID, x$id, "compras1")
  expect_identical(etapa(x$id), "rechazada")
  # A failed read of the switch keeps the door shut.
  y <- requisicion_crear(CID, base_req, "compras1")
  orig <- .req_config; .req_config <<- function(cid) stop("S3 caído")
  expect_error(requisicion_ligar_provision(CID, y$id, "p2", "jefe"), "S3")
  .req_config <<- orig
  expect_false("p2" %in% tabla("requisiciones")$provision_id)
})

# ── 4. P2 ────────────────────────────────────────────────────────────────────
test_that("4. P2: cambiar monto/moneda/proveedor/empresa de una aprobada la regresa a Por aprobar", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  requisicion_aprobar(CID, r$id, "jefe")
  requisicion_editar(CID, r$id, list(notas = "con entrega", titulo = "Cemento gris"), "compras1")
  expect_identical(etapa(r$id), "aprobada")
  requisicion_editar(CID, r$id, list(monto = 15000), "compras1")     # same amount: nothing changes
  expect_identical(etapa(r$id), "aprobada")
  n_av <- nrow(avisos())
  requisicion_editar(CID, r$id, list(monto = 99000, proveedor = "Holcim"), "compras1")
  expect_identical(etapa(r$id), "por_aprobar")
  u <- tabla("aprobaciones"); u <- u[nrow(u), ]
  expect_identical(u$decision, "reenviada"); expect_identical(u$motivo, "cambio:monto,proveedor")
  expect_gt(nrow(avisos()), n_av)                                     # the approvers are told again
  expect_equal(tabla("requisiciones")$monto, 99000)
  # Still por_aprobar: further edits write no new decision.
  requisicion_editar(CID, r$id, list(monto = 1), "compras1")
  expect_equal(nrow(tabla("aprobaciones")), 2L)
  # The decision is written BEFORE the edit: an edit that fails leaves it por_aprobar, never approved with other data.
  requisicion_aprobar(CID, r$id, "jefe")
  orig <- .req_modificar
  .req_modificar <<- function(tabla, cid, cambio) {
    if (identical(tabla, "requisiciones")) stop("S3 caído al guardar")
    orig(tabla, cid, cambio)
  }
  expect_error(requisicion_editar(CID, r$id, list(empresa = "NCS2"), "compras1"))
  .req_modificar <<- orig
  expect_identical(etapa(r$id), "por_aprobar")
})

# ── 5. Off = as before ───────────────────────────────────────────────────────
test_that("5. apagado, antes de la fecha o nacida ligada: igual que antes; los ids de eventos no cambian", {
  reiniciar(encendido = FALSE)
  poner_provision("p1"); poner_provision("p9")
  a <- requisicion_crear(CID, base_req, "compras1")
  b <- requisicion_crear(CID, modifyList(base_req, list(provision_id = "p9")), "compras1")
  v <- requisiciones_vista(CID)
  expect_identical(v$etapa[match(c(a$id, b$id), v$id)], c("sin_provision", "provisionada"))
  expect_true(all(is.na(v$aprobacion)))
  expect_identical(clave_err(requisicion_ligar_provision(CID, a$id, "p1", "jefe")), "sin_error")
  # Turned on now: what exists counts as approved, nothing written.
  v1 <- requisiciones_vista(CID)
  expect_identical(v1$etapa[match(c(a$id, b$id), v1$id)], c("provisionada", "provisionada"))
  k <- .s3_key(S3_KEYS$group_config, CID); g <- .mem[[k]]
  g$req_aprobacion <- TRUE; g$req_aprobacion_desde <- .req_ahora() + 5; assign(k, g, envir = .mem)
  v2 <- requisiciones_vista(CID)
  expect_identical(v2$etapa, v1$etapa)
  expect_null(tabla("aprobaciones"))
  # The pure pieces with NULL approvals and NULL switch give exactly the old answer.
  reqs <- tabla("requisiciones")
  e0 <- requisiciones_eventos_en(reqs, tabla("historial"), NULL, NULL)
  e1 <- requisiciones_eventos_en(reqs, tabla("historial"), NULL, NULL, aprob = NULL,
                                 cfg = list(req_aprobacion = TRUE, req_aprobacion_desde = T0 - 1e9))
  expect_identical(e0$id, e1$id)                     # an aviso's clave never changes (R2)
  expect_identical(e1$a[e1$requisicion_id == a$id][1], "por_aprobar")   # with approvals, it starts there
  expect_identical(e0$a[e0$requisicion_id == a$id][1], "sin_provision")
})

test_that("6. eventos de las decisiones: estatus con el id = clave de su aviso; Rechazada vuelve de la papelera", {
  reiniciar()
  r <- requisicion_crear(CID, base_req, "compras1")
  requisicion_rechazar(CID, r$id, "jefe", "No")
  requisiciones_papelera(CID, r$id, "compras1"); requisiciones_restaurar(CID, r$id, "compras1")
  ev <- requisiciones_eventos(CID)
  ev <- ev[ev$requisicion_id == r$id & ev$tipo == "estatus", ]
  expect_identical(ev$a, c("por_aprobar", "rechazada", "papelera", "rechazada"))
  u <- tabla("aprobaciones")
  expect_true(paste("aprobaciones", u$id, "rechazada", sep = "|") %in% ev$id)
  expect_identical(dest_de(paste("aprobaciones", u$id, "rechazada", sep = "|")), "compras1")
})

test_that("7. Pendiente: por aprobar al aprobador (nunca la suya), devuelta al solicitante, aprobada a quien provisiona", {
  reiniciar()
  r1 <- requisicion_crear(CID, base_req, "compras1")
  r2 <- requisicion_crear(CID, base_req, "jefe")
  r3 <- requisicion_crear(CID, base_req, "compras1"); requisicion_devolver(CID, r3$id, "jefe", "x")
  r4 <- requisicion_crear(CID, base_req, "compras1"); requisicion_aprobar(CID, r4$id, "jefe2")
  reqs <- tabla("requisiciones"); ap <- tabla("aprobaciones"); cfg <- .req_config(CID)
  usr <- function(u, tier) list(user = u, tier = tier, permisos = permisos_resueltos(tier))
  pend <- function(u) { p <- requisiciones_pendientes_de(reqs, NULL, NULL, u, aprob = ap, cfg = cfg); if (!nrow(p)) return(character()); setNames(p$etapa, p$id) }
  pj <- pend(usr("jefe", "admin"))
  expect_identical(unname(pj[r1$id]), "por_aprobar"); expect_false(r2$id %in% names(pj))    # never their own
  expect_identical(unname(pj[r4$id]), "aprobada")                                           # admin provisions
  pc <- pend(usr("compras1", "compras"))
  expect_identical(unname(pc[r3$id]), "devuelta"); expect_false(r1$id %in% names(pc))      # compras does not approve
  expect_identical(unname(pc[r4$id]), "aprobada")                                           # compras may provision
  pm <- pend(usr("mirón", "analysis"))
  expect_length(pm, 0)
})

# ── 8. P7: the second door, in the Agenda's own write ────────────────────────
test_that("8. P7: la Agenda no toma una provisión de una requisición sin aprobar; lo que ya estaba no se revisa", {
  reiniciar()
  poner_provision("p7"); poner_provision("p8")
  fila_ag <- function(id, pid) tibble::tibble(id = id, provision_id = pid, Documento = id, Empresa = "NCS",
                                              ledger = "AP", Moneda = "MXN", Importe = 100, status = "pending")
  llave_ag <- .s3_key(s3_key_pagar_hoy_user("jefe"), CID)
  # A por_aprobar one linked by a path that skips the first door (legacy data, a hand edit).
  x <- requisicion_crear(CID, base_req, "compras1")
  k <- .s3_key(REQ_KEYS$requisiciones, CID); rq <- .mem[[k]]; rq$provision_id[rq$id == x$id] <- "p7"; assign(k, rq, envir = .mem)
  vacia <- .normalize(NULL, .schema_pagar_hoy)
  e <- tryCatch(save_pagar_hoy(fila_ag("a1", "p7"), username = "jefe", client_id = CID, base = vacia), error = identity)
  expect_s3_class(e, "req_error"); expect_identical(e$clave, "requisiciones.error.agenda_no_aprobada")
  expect_true(grepl(x$folio, conditionMessage(e), fixed = TRUE))
  expect_null(.mem[[llave_ag]])                                        # nothing written
  e <- tryCatch(save_pagar_hoy(fila_ag("a1", "p7"), username = "jefe", client_id = CID), error = identity)   # without base too
  expect_identical(e$clave, "requisiciones.error.agenda_no_aprobada")
  # An approved one goes in.
  y <- requisicion_crear(CID, base_req, "compras1"); requisicion_aprobar(CID, y$id, "jefe")
  requisicion_ligar_provision(CID, y$id, "p8", "jefe")
  expect_identical(clave_err(save_pagar_hoy(fila_ag("a2", "p8"), username = "jefe", client_id = CID, base = vacia)), "sin_error")
  # A row already in the Agenda is never checked (confirming, archiving, rewriting).
  assign(llave_ag, .normalize(dplyr::bind_rows(fila_ag("a2", "p8"), fila_ag("a1", "p7")), .schema_pagar_hoy), envir = .mem)
  ag <- .mem[[llave_ag]]; ag$status[ag$id == "a1"] <- "confirmed"
  expect_identical(clave_err(save_pagar_hoy(ag, username = "jefe", client_id = CID, base = .mem[[llave_ag]])), "sin_error")
  # Switch off and needs none: as before.
  apagar()
  z <- requisicion_crear(CID, base_req, "compras1")
  rq <- .mem[[k]]; rq$provision_id[rq$id == z$id] <- "p9"; assign(k, rq, envir = .mem); poner_provision("p9")
  expect_identical(clave_err(save_pagar_hoy(fila_ag("a3", "p9"), username = "jefe", client_id = CID, base = .mem[[llave_ag]])), "sin_error")
})
