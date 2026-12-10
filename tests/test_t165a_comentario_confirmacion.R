# T165a: the approver's comment survives the confirmation. A real approver
# types the reason FIRST and presses Devolver / Rechazar AFTER; the button
# redraws the approval block to ask for the confirmation, and the box came
# back empty -- confirming then hit "el comentario es obligatorio" (found in
# the T164 walkthrough, with approvals on in prod). R/requisiciones_module.R
# under shiny::testServer over tests/helpers/requisiciones_fixture_app.R
# (in-memory S3; aws.s3 is never patched). The browser's own order is checked
# in tests/test_t165a_comentario_chromote.R.
# Counter-test: on bbd3c908 the redrawn box is empty (the first two blocks fail).
# Run from the repo root: Rscript tests/test_t165a_comentario_confirmacion.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

cargar_app <- function(nivel = "admin", usuario = "jefe") {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "", REQ_VACIO = "1", REQ_APROBACION = "")
  app <- suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
  assign(paste0(CID, "/", S3_KEYS$group_config),
         list(group_name = "Prueba", req_aprobacion = TRUE,
              req_aprobacion_desde = as.POSIXct(Sys.time() - 3600, tz = "UTC")), envir = .req_mem)
  app
}
accion <- function(session, id, n = stats::runif(1))
  session$setInputs(`req-t-accion` = list(accion = "detalle", ids = list(id), nonce = n))
html <- function(output) paste(as.character(output$`req-aprobacion`$html), collapse = "")
# The text inside the rendered <textarea> of the approval comment.
caja <- function(output) {
  h <- html(output)
  m <- regmatches(h, regexec('<textarea[^>]*id="req-apr_comentario"[^>]*>([^<]*)</textarea>', h))[[1]]
  if (length(m) < 2) NA_character_ else m[2]
}
aprob <- function() .req_mem[[paste0(CID, "/", REQ_KEYS$aprobaciones)]]
nueva <- function(titulo, por = "dani") requisicion_crear(CID, list(titulo = titulo, empresa = "NCS", monto = 100, moneda = "MXN"), por)$id
MOTIVO <- "Falta la cotización firmada."

test_that("devolver: lo escrito antes de pulsar sigue en la confirmación y se guarda con la decisión", {
  app <- cargar_app()
  a <- nueva("Andamios")
  testServer(app, {
    session$flushReact()
    accion(session, a)
    expect_identical(caja(output), "")
    session$setInputs(`req-apr_comentario` = MOTIVO)      # types first
    session$setInputs(`req-apr_devolver` = 1)             # presses after: the block redraws
    expect_true(grepl("apr_confirmar", html(output), fixed = TRUE))
    expect_identical(caja(output), MOTIVO)                 # the box comes back with the text
    session$setInputs(`req-apr_confirmar` = 1)
    expect_identical(aprob()$decision, "devuelta")
    expect_identical(aprob()$comentario, MOTIVO)
  })
})

test_that("rechazar: igual; y cancelar no borra lo escrito", {
  app <- cargar_app()
  g <- nueva("Grúa")
  testServer(app, {
    session$flushReact()
    accion(session, g)
    session$setInputs(`req-apr_comentario` = "Ya hay una grúa rentada.")
    session$setInputs(`req-apr_rechazar` = 1)
    expect_identical(caja(output), "Ya hay una grúa rentada.")
    session$setInputs(`req-apr_cancelar` = 1)              # changes their mind...
    expect_identical(caja(output), "Ya hay una grúa rentada.")
    session$setInputs(`req-apr_rechazar` = 2)              # ...and back
    session$setInputs(`req-apr_confirmar` = 1)
    expect_identical(aprob()$decision, "rechazada")
    expect_identical(aprob()$comentario, "Ya hay una grúa rentada.")
  })
})

test_that("lo escrito no pasa a otra requisición: otro detalle y una decisión guardada lo limpian", {
  app <- cargar_app()
  a <- nueva("Andamios"); c <- nueva("Cimbra")
  testServer(app, {
    session$flushReact()
    accion(session, a)
    session$setInputs(`req-apr_comentario` = "Borrador de Andamios")
    accion(session, c)                                      # another detail opens
    expect_identical(caja(output), "")
    session$setInputs(`req-apr_comentario` = "Visto bueno")
    session$setInputs(`req-apr_aprobar` = 1); session$setInputs(`req-apr_confirmar` = 1)
    expect_identical(aprob()$decision, "aprobada")
    accion(session, a)                                      # back to the first one
    expect_identical(caja(output), "")
  })
})
