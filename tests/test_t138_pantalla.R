# T138 F1 (the screen): R/requisiciones_module.R under shiny::testServer over
# tests/helpers/requisiciones_fixture_app.R (in-memory S3; aws.s3 is never
# patched), with the client's approvals switch on.
#   - a new one is "Por aprobar", pinned on top, without "Crear provisión";
#   - the detail offers Aprobar / Devolver / Rechazar only to an approver who
#     did not create it; every button confirms first;
#   - each observer checks the permission again (a forced input writes nothing);
#   - the server refuses one's own and a return without a comment;
#   - only an approved one opens the provision form.
# Counter-test: on 4b5004ab there are no approval stages (the new one is
# "sin_provision" and "Crear provisión" opens the form at once).
# Run from the repo root: Rscript tests/test_t138_pantalla.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

cargar_app <- function(nivel = "compras", usuario = "dani") {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "1", REQ_VACIO = "1")
  app <- suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
  assign(paste0(CID, "/", S3_KEYS$group_config),
         list(group_name = "Prueba", req_aprobacion = TRUE,
              req_aprobacion_desde = as.POSIXct(Sys.time() - 3600, tz = "UTC")), envir = .req_mem)
  app
}
accion <- function(session, tabla, accion, ids, n = stats::runif(1))
  do.call(session$setInputs, stats::setNames(list(list(accion = accion, ids = as.list(ids), nonce = n)),
                                             paste0("req-", tabla, "-accion")))
html <- function(output, id) paste(as.character(output[[paste0("req-", id)]]$html), collapse = "")
aprob <- function() .req_mem[[paste0(CID, "/", REQ_KEYS$aprobaciones)]]
nueva <- function(por = "dani") requisicion_crear(CID, list(titulo = "Cemento", empresa = "NCS", monto = 100, moneda = "MXN"), por)$id

test_that("compras: su requisición sale Por aprobar, fija arriba, sin Crear provisión ni botones de decisión", {
  app <- cargar_app()
  id <- nueva()
  testServer(app, {
    session$flushReact()
    d <- mod$datos()
    expect_identical(d$etapa[d$id == id], "por_aprobar")
    expect_true(d$.fijar[d$id == id])
    expect_identical(d$.acciones[d$id == id], "detalle")
    accion(session, "t", "detalle", id)
    h <- html(output, "aprobacion")
    expect_true(grepl(tr("requisiciones.etapa.por_aprobar"), h, fixed = TRUE))
    expect_false(grepl("apr_aprobar", h, fixed = TRUE))
    expect_true(grepl(tr("requisiciones.aprobacion.espera_propia"), h, fixed = TRUE))
    # Forced inputs: compras may not approve -> nothing written.
    session$setInputs(`req-apr_aprobar` = 1); session$setInputs(`req-apr_confirmar` = 1)
    expect_null(aprob())
    # "Crear provisión" forced on a por_aprobar one: the form never opens.
    accion(session, "t", "crear_provision", id)
    expect_length(.req_llamadas, 0L)
  })
})

test_that("admin: aprueba con confirmación; la propia no; devolver exige comentario; después sí Crear provisión", {
  app <- cargar_app(nivel = "admin", usuario = "jefe")
  ajena <- nueva("dani"); propia <- nueva("jefe")
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", ajena)
    h <- html(output, "aprobacion")
    expect_true(all(vapply(c("apr_aprobar", "apr_devolver", "apr_rechazar"), grepl, logical(1), h, fixed = TRUE)))
    # Devolver without a comment: the confirmation, then the server refuses; nothing written.
    session$setInputs(`req-apr_devolver` = 1)
    expect_true(grepl("apr_confirmar", html(output, "aprobacion"), fixed = TRUE))
    session$setInputs(`req-apr_comentario` = "  ", `req-apr_confirmar` = 1)
    expect_null(aprob())
    # Aprobar: first click only asks; the confirmation writes.
    session$setInputs(`req-apr_aprobar` = 2)
    expect_null(aprob())
    session$setInputs(`req-apr_confirmar` = 2)
    expect_identical(aprob()$decision, "aprobada"); expect_identical(aprob()$por, "jefe")
    session$flushReact()
    d <- mod$datos()
    expect_identical(d$etapa[d$id == ajena], "aprobada")
    expect_identical(d$.acciones[d$id == ajena], "detalle,crear_provision")
    accion(session, "t", "crear_provision", ajena)
    expect_length(.req_llamadas, 1L)
    # Their own: no buttons; forcing them, the server refuses (separation of duties).
    accion(session, "t", "detalle", propia)
    expect_false(grepl("apr_aprobar", html(output, "aprobacion"), fixed = TRUE))
    session$setInputs(`req-apr_aprobar` = 3); session$setInputs(`req-apr_confirmar` = 3)
    expect_equal(nrow(aprob()), 1L)
    expect_identical(mod$datos()$etapa[mod$datos()$id == propia], "por_aprobar")
  })
})

test_that("devuelta: el solicitante ve «Mandar otra vez a aprobar» y la reenvía; rechazada queda de solo lectura", {
  app <- cargar_app()
  id <- nueva(); requisicion_devolver(CID, id, "jefe", "Falta la cotización")
  x <- nueva(); requisicion_rechazar(CID, x, "jefe", "No procede")
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", id)
    h <- html(output, "aprobacion")
    expect_true(grepl("apr_reenviar", h, fixed = TRUE))
    expect_true(grepl("Falta la cotización", h, fixed = TRUE))
    session$setInputs(`req-apr_reenviar` = 1); session$setInputs(`req-apr_confirmar` = 1)
    expect_identical(tail(aprob()$decision, 1), "reenviada")
    session$flushReact()
    expect_identical(mod$datos()$etapa[mod$datos()$id == id], "por_aprobar")
    expect_identical(mod$datos()$etapa[mod$datos()$id == x], "rechazada")
    expect_false(mod$datos()$.fijar[mod$datos()$id == x])
  })
})
