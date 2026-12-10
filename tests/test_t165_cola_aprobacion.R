# T165 §2, the app's side: each approval step leaves its row in the
# Notificaciones queue (<cliente>/avisos/notificaciones_pendientes.rds), after
# the write and through .s3_modificar -- creating one that needs approval and
# sending it again (por_aprobar, to the approvers), and each decision
# (decision, to its requester). A queue that cannot be written never undoes
# the step. Over tests/helpers/requisiciones_fixture_app.R (in-memory S3;
# aws.s3 is never patched), with R/notificaciones.R as app.R loads it.
# Run from the repo root: Rscript tests/test_t165_cola_aprobacion.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

cargar <- function(encendida = TRUE) {
  Sys.setenv(REQ_NIVEL = "admin", REQ_USUARIO = "jefe", HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "", REQ_VACIO = "1", REQ_APROBACION = "")
  invisible(suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value))
  source("R/notificaciones.R")
  assign(paste0(CID, "/", S3_KEYS$group_config),
         list(group_name = "Prueba", req_aprobacion = encendida, req_aprobacion_desde = as.POSIXct(Sys.time() - 3600, tz = "UTC")),
         envir = .req_mem)
}
cola <- function() .req_mem[[paste0(CID, "/", NOTIF_PENDIENTES_KEY)]]
nueva <- function() requisicion_crear(CID, list(titulo = "Cemento", empresa = "NCS", monto = 100, moneda = "MXN"), "dani")$id

test_that("crear una que requiere aprobación encola un por_aprobar (ronda «alta»)", {
  cargar()
  id <- nueva()
  q <- cola()
  expect_identical(q$id, paste("por_aprobar", id, "alta", sep = "|"))
  expect_identical(q$tipo, "por_aprobar"); expect_identical(q$por, "dani")
})

test_that("con la aprobación apagada no se encola nada", {
  cargar(encendida = FALSE)
  nueva()
  expect_true(is.null(cola()) || !nrow(cola()))
})

test_that("devolver encola la decisión; reenviar, otra ronda por_aprobar; aprobar, su decisión", {
  cargar()
  id <- nueva()
  d <- requisicion_devolver(CID, id, "jefe", "Falta la cotización.")
  r <- requisicion_reenviar(CID, id, "dani")
  a <- requisicion_aprobar(CID, id, "jefe")
  q <- cola()
  expect_identical(q$id, c(paste("por_aprobar", id, "alta", sep = "|"), paste("decision", id, d$id, sep = "|"),
                           paste("por_aprobar", id, r$id, sep = "|"), paste("decision", id, a$id, sep = "|")))
  expect_identical(q$por, c("dani", "jefe", "dani", "jefe"))
})

test_that("si la cola no se puede escribir, la decisión igual queda guardada", {
  cargar()
  id <- nueva()
  original <- .s3_modificar
  assign(".s3_modificar", function(key, ...) if (identical(key, NOTIF_PENDIENTES_KEY)) stop("S3 caído") else original(key, ...),
         envir = globalenv())
  on.exit(assign(".s3_modificar", original, envir = globalenv()))
  expect_no_error(suppressMessages(requisicion_aprobar(CID, id, "jefe")))
  ap <- .req_mem[[paste0(CID, "/", REQ_KEYS$aprobaciones)]]
  expect_identical(ap$decision, "aprobada")
})
