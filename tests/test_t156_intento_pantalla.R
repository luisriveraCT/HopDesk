# T156 (the screen): only can_approve_requisiciones decides, and the SERVER
# checks it. R/requisiciones_module.R under shiny::testServer over
# tests/helpers/requisiciones_fixture_app.R (in-memory S3; aws.s3 is never
# patched), approvals switch on:
#   - a user without the permission forces apr_aprobar / apr_rechazar and
#     apr_confirmar: the stage does not change, no decision is written, and
#     Actividad gets an "intento_rechazado_requisicion" (who, which, what);
#   - an approver's decision reaches Actividad with the stage before and after;
#   - the permission lost with the modal open (Aprobar pressed with it,
#     Confirmar without it): apr_confirmar's own check stops the decision
#     and leaves one rejected attempt (the second lock, Coordinador T156).
# Counter-test: on 95dcab50 both blocks fail (the forced attempt leaves no
# log entry; the decision's entry has no stages).
# Run from the repo root: Rscript tests/test_t156_intento_pantalla.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

LOG <- list()
cargar_app <- function(nivel = "compras", usuario = "dani") {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "1", REQ_VACIO = "1")
  app <- suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
  assign(paste0(CID, "/", S3_KEYS$group_config),
         list(group_name = "Prueba", req_aprobacion = TRUE,
              req_aprobacion_desde = as.POSIXct(Sys.time() - 3600, tz = "UTC")), envir = .req_mem)
  # After the fixture (it sets a silent log_action): a recorder.
  LOG <<- list()
  assign("log_action", function(user, module, action, description, target_id = NA_character_,
                                s3_key = NA_character_, metadata = NULL, client_id = NULL,
                                viewer_home_client_id = NULL) {
    LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                     target_id = target_id, metadata = metadata, client_id = client_id,
                                     home = viewer_home_client_id)
    invisible(NULL)
  }, envir = globalenv())
  app
}
accion <- function(session, tabla, accion, ids, n = stats::runif(1))
  do.call(session$setInputs, stats::setNames(list(list(accion = accion, ids = as.list(ids), nonce = n)),
                                             paste0("req-", tabla, "-accion")))
aprob <- function() .req_mem[[paste0(CID, "/", REQ_KEYS$aprobaciones)]]
nueva <- function(por = "otro") requisicion_crear(CID, list(titulo = "Cemento", empresa = "NCS", monto = 100, moneda = "MXN"), por)
etapa <- function(id) { v <- requisiciones_vista(CID); v$etapa[v$id == id] }
intentos <- function() Filter(function(e) identical(e$action, "intento_rechazado_requisicion"), LOG)

test_that("sin can_approve_requisiciones: aprobar forzado no cambia la etapa y queda como intento rechazado", {
  app <- cargar_app(nivel = "compras", usuario = "dani")
  r <- nueva("otro")
  LOG <<- list()
  expect_false(puede(list(user = "dani", tier = "compras", is_staff = FALSE), "can_approve_requisiciones"))
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", r$id)
    session$setInputs(`req-apr_aprobar` = 1)
    session$setInputs(`req-apr_confirmar` = 1)
    session$setInputs(`req-apr_rechazar` = 1, `req-apr_comentario` = "no")
    session$setInputs(`req-apr_confirmar` = 2)
  })
  expect_null(aprob())                                  # no decision written
  expect_identical(etapa(r$id), "por_aprobar")          # the stage did not change
  i <- intentos()
  expect_length(i, 2L)
  expect_identical(vapply(i, function(e) e$metadata$decision, ""), c("aprobada", "rechazada"))
  for (e in i) {
    expect_identical(e$user, "dani")
    expect_identical(e$module, "requisiciones")
    expect_identical(e$client_id, CID)
    expect_identical(e$target_id, r$id)
    expect_identical(e$metadata$permiso, "can_approve_requisiciones")
    expect_match(e$description, r$folio, fixed = TRUE)
  }
  # Nothing else reached the log (no decision entry).
  expect_false(any(vapply(LOG, function(e) e$action %in% c("aprobar_requisicion", "rechazar_requisicion"), logical(1))))
})

test_that("con can_approve_requisiciones: la decisión llega a Actividad con etapa antes y después", {
  app <- cargar_app(nivel = "admin", usuario = "jefe")
  r <- nueva("dani")
  LOG <<- list()
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", r$id)
    session$setInputs(`req-apr_aprobar` = 1)
    session$setInputs(`req-apr_confirmar` = 1)
  })
  expect_identical(etapa(r$id), "aprobada")
  expect_length(intentos(), 0L)
  a <- Filter(function(e) identical(e$action, "aprobar_requisicion"), LOG)
  expect_length(a, 1L)
  expect_identical(a[[1]]$user, "jefe")
  expect_identical(c(a[[1]]$metadata$etapa_antes, a[[1]]$metadata$etapa_despues), c("por_aprobar", "aprobada"))
  expect_match(a[[1]]$description, r$folio, fixed = TRUE)
})

test_that("permiso perdido con el modal abierto: confirmar no decide y queda un intento rechazado", {
  app <- cargar_app(nivel = "admin", usuario = "jefe")
  r <- nueva("dani")
  LOG <<- list()
  # puede_o_avisa() asks puede() (globalenv, where the fixture sources
  # R/permisos.R); after Aprobar the approval permission goes away, as when
  # another session takes it from this user with the modal still open.
  puede0 <- get("puede", envir = globalenv())
  on.exit(assign("puede", puede0, envir = globalenv()), add = TRUE)
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", r$id)
    session$setInputs(`req-apr_aprobar` = 1)            # with the permission: the decision waits
    assign("puede", function(u, permiso, ...)
      if (identical(permiso, "can_approve_requisiciones")) FALSE else puede0(u, permiso, ...), envir = globalenv())
    session$setInputs(`req-apr_confirmar` = 1)          # without it: apr_confirmar's own check
  })
  assign("puede", puede0, envir = globalenv())
  expect_null(aprob())                                  # no decision written
  expect_identical(etapa(r$id), "por_aprobar")          # the stage did not change
  i <- intentos()
  expect_length(i, 1L)
  expect_identical(i[[1]]$metadata$decision, "aprobada")
  expect_identical(i[[1]]$user, "jefe")
  expect_identical(i[[1]]$target_id, r$id)
  expect_false(any(vapply(LOG, function(e) identical(e$action, "aprobar_requisicion"), logical(1))))
})
