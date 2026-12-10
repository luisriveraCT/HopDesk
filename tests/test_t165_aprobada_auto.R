# T165 §1: with approvals on, a requisition created before they were turned
# on reads "Aprobada" (not "Abierta") and its detail says why -- "Aprobada
# automáticamente: se creó el …, cuando la aprobación … no estaba encendida" --
# instead of an approval block with no buttons (Luis, 2026-12-10: "no
# encuentro el botón de aprobar"). Only the screen: its approval stage stays
# NA, so editing it never sends it to approval. R/requisiciones_module.R under
# shiny::testServer over tests/helpers/requisiciones_fixture_app.R (in-memory
# S3; aws.s3 is never patched).
# Run from the repo root: Rscript tests/test_t165_aprobada_auto.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

# The fixture's requisitions are created at load; approvals turned on a
# moment LATER, so they are all from before the switch.
cargar_app <- function(nivel = "admin", usuario = "jefe", encendida = TRUE) {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "", REQ_VACIO = "", REQ_APROBACION = "")
  app <- suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
  Sys.sleep(1.1)
  assign(paste0(CID, "/", S3_KEYS$group_config),
         list(group_name = "Prueba", req_aprobacion = encendida, req_aprobacion_desde = as.POSIXct(Sys.time(), tz = "UTC")),
         envir = .req_mem)
  Sys.sleep(1.1)
  app
}
fila <- function(titulo) { v <- requisiciones_vista(CID); v[startsWith(v$titulo, titulo), , drop = FALSE] }
accion <- function(session, id) session$setInputs(`req-t-accion` = list(accion = "detalle", ids = list(id), nonce = stats::runif(1)))
html <- function(output) paste(as.character(output$`req-aprobacion`$html), collapse = "")

test_that("encendida: la anterior se lee «Aprobada» y automática; su etapa de aprobación sigue NA; la nueva pide aprobación", {
  invisible(cargar_app())
  vieja <- fila("Cemento")
  expect_identical(vieja$etapa, "aprobada")
  expect_true(vieja$aprobacion_auto)
  expect_true(is.na(vieja$aprobacion))
  nueva <- requisicion_crear(CID, list(titulo = "Nueva tras encender", empresa = "NCS", monto = 10, moneda = "MXN"), "dani")$id
  v <- requisiciones_vista(CID)
  expect_identical(v$etapa[v$id == nueva], "por_aprobar")
  expect_false(v$aprobacion_auto[v$id == nueva])
  # Ones already further on keep their stage (a provision, paid, trashed).
  expect_false(any(v$aprobacion_auto[v$etapa %in% c("provisionada", "por_pagar", "en_agenda", "pagada", "papelera")]))
})

test_that("apagada: nada cambia («Abierta», sin automática)", {
  invisible(cargar_app(encendida = FALSE))
  vieja <- fila("Cemento")
  expect_identical(vieja$etapa, "sin_provision")
  expect_false(vieja$aprobacion_auto)
})

test_that("editar el monto de una aprobada automáticamente no la manda a aprobar (el servidor no cambia)", {
  invisible(cargar_app())
  id <- fila("Cemento")$id
  requisicion_editar(CID, id, list(monto = 190000), "dani")
  f <- fila("Cemento")
  expect_identical(f$etapa, "aprobada"); expect_true(f$aprobacion_auto)
  expect_null(.req_mem[[paste0(CID, "/", REQ_KEYS$aprobaciones)]])
})

test_that("el detalle lo explica, sin botones de decidir, y la insignia lo dice al pasar el mouse", {
  app <- cargar_app()
  id <- fila("Cemento")$id
  testServer(app, {
    session$flushReact()
    accion(session, id)
    h <- html(output)
    expect_match(h, tr("requisiciones.aprobacion.automatica_corta"), fixed = TRUE)
    expect_match(h, "cuando la aprobación de requisiciones no estaba encendida", fixed = TRUE)
    expect_false(grepl("apr_aprobar", h, fixed = TRUE))
    d <- mod$datos()
    expect_identical(d$etapa[d$id == id], "aprobada")
    expect_match(d$.acciones[d$id == id], "detalle")
  })
})

test_that("las claves nuevas existen en es y en", {
  for (idioma in c("es", "en")) {
    d <- jsonlite::fromJSON(file.path("www/i18n", paste0(idioma, ".json")))
    expect_true(all(c("requisiciones.aprobacion.automatica", "requisiciones.aprobacion.automatica_corta") %in% names(d)), label = idioma)
  }
})
