# T138 F2 (the screen): the A/B/C tags on the Requisiciones list, under
# shiny::testServer over tests/helpers/requisiciones_fixture_app.R (in-memory
# S3; aws.s3 is never patched).
#   - the bar's Etiqueta A/B/C/Quitar put and take off the tag of the marked rows;
#   - the column shows it and the engine's tags piece is on for this table;
#   - without can_edit_requisiciones the actions are hidden and a forced one
#     writes nothing (puede_o_avisa).
# Counter-test: on 4d50322d the table has no tag column nor tag actions.
# Run from the repo root: Rscript tests/test_t138_etiquetas_pantalla.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

cargar_app <- function(overrides = "") {
  Sys.setenv(REQ_NIVEL = "compras", REQ_USUARIO = "dani", HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = overrides, REQ_ABRIR_PROVISION = "", REQ_VACIO = "", REQ_APROBACION = "")
  suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
}
accion <- function(session, ids, accion, n = stats::runif(1))
  session$setInputs(`req-t-accion` = list(accion = accion, ids = as.list(ids), nonce = n))
ids_de <- function(titulos) { r <- .req_mem[["fixture/requisiciones.rds"]]; r$id[match(titulos, r$titulo)] }
etq <- function() .req_mem[[paste0("fixture/", REQ_KEYS$etiquetas)]]
# The hidden actions the list's last data message carried to the browser
# (hd_table sends acciones_ocultas inside every hdt-datos message, T38).
mensajes <- list()
capturar <- function(session) {
  unlockBinding("sendCustomMessage", session)
  session$sendCustomMessage <- function(type, message) mensajes[[length(mensajes) + 1L]] <<- list(type = type, msg = message)
}
ocultas_lista <- function() {
  m <- Filter(function(x) identical(x$type, "hdt-datos") && identical(x$msg$id, "req-t-hdt"), mensajes)
  if (!length(m)) return(NULL)
  as.character(m[[length(m)]]$msg$ocultas)
}

test_that("la pieza de etiquetas está encendida y la columna existe", {
  invisible(cargar_app())   # loads the engine and the module
  expect_true("etiquetas" %in% hd_piezas_de("requisiciones"))
  expect_true("etiqueta" %in% vapply(.reqm_columnas(c()), `[[`, character(1), "campo"))
})

test_that("Etiqueta A a dos filas, C a una, quitar: la columna lo muestra", {
  app <- cargar_app()
  mensajes <<- list()
  testServer(app, {
    capturar(session)
    session$flushReact()
    oc <- ocultas_lista()                                 # with the permission: the four show
    expect_false(is.null(oc))
    expect_false(any(REQM_ACCIONES_ETIQUETA %in% oc))
    ids <- ids_de(c("Luz bodega 3", "Extintores"))
    accion(session, ids, "etiqueta_a")
    session$flushReact()
    d <- mod$datos()
    expect_identical(d$etiqueta[match(ids, d$id)], c("urgent", "urgent"))
    accion(session, ids[2], "etiqueta_c")
    accion(session, ids[1], "quitar_etiqueta")
    session$flushReact()
    d <- mod$datos()
    expect_identical(d$etiqueta[match(ids, d$id)], c(NA, "important"))
    expect_equal(nrow(etq()), 4L)
  })
})

test_that("sin can_edit_requisiciones: acciones escondidas y una forzada no escribe", {
  app <- cargar_app(overrides = '{"can_edit_requisiciones": false}')
  mensajes <<- list()
  testServer(app, {
    capturar(session)
    session$flushReact()
    oc <- ocultas_lista()
    expect_false(is.null(oc))
    expect_true(all(REQM_ACCIONES_ETIQUETA %in% oc))
    accion(session, ids_de("Extintores"), "etiqueta_b")
    expect_null(etq())
  })
  expect_true(all(c("etiqueta_a", "etiqueta_b", "etiqueta_c", "quitar_etiqueta") %in% REQM_ACCIONES_ETIQUETA))
})
