# T156b: a cap on "intento rechazado" lines per session. R/requisiciones_module.R
# under shiny::testServer over tests/helpers/requisiciones_fixture_app.R
# (in-memory S3; aws.s3 is never patched), approvals switch on, a user
# without can_approve_requisiciones forcing the decision buttons:
#   - the same (requisition, decision) 50 times: 1 line;
#   - 50 different pairs: N lines (option hopdesk.req_intentos_tope, 20) and
#     one "tope" line at the attempt N+1; nothing after it;
#   - the warning to the user shows all 50 times;
#   - the cap is per session: a second session logs again.
# Counter-test: on bbd3c908 5 of the 6 blocks fail (one line per attempt;
# only "con permiso" passes).
# Run from the repo root: Rscript tests/test_t156b_tope_intentos.R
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
nueva <- function(por = "otro") requisicion_crear(CID, list(titulo = "Cemento", empresa = "NCS", monto = 100, moneda = "MXN"), por)
de <- function(a) Filter(function(e) identical(e$action, a), LOG)
intentos <- function() de("intento_rechazado_requisicion")
topes    <- function() de("intentos_tope_requisicion")
BOTON <- c(aprobada = "req-apr_aprobar", devuelta = "req-apr_devolver", rechazada = "req-apr_rechazar")
# Runs `expr` counting the "[permisos] denegado" warnings (puede_o_avisa),
# which come with the notification shown to the user.
con_avisos <- function(expr) {
  n <- 0L
  withCallingHandlers(expr, message = function(m) {
    if (grepl("[permisos] denegado", conditionMessage(m), fixed = TRUE)) n <<- n + 1L
    invokeRestart("muffleMessage")
  })
  n
}

test_that("el mismo (requisición, decisión) 50 veces: 1 línea y 50 avisos", {
  app <- cargar_app(); r <- nueva("otro"); LOG <<- list()
  avisos <- con_avisos(testServer(app, {
    session$flushReact(); accion(session, "t", "detalle", r$id)
    for (k in 1:50) do.call(session$setInputs, stats::setNames(list(k), BOTON[["aprobada"]]))
  }))
  expect_identical(avisos, 50L)
  expect_length(intentos(), 1L)
  expect_length(topes(), 0L)
  expect_identical(intentos()[[1]]$target_id, r$id)
})

test_that("50 pares distintos: N líneas, una del tope en el intento N+1 y nada después; 50 avisos", {
  app <- cargar_app(); N <- getOption("hopdesk.req_intentos_tope", 20L)
  reqs <- lapply(1:17, function(i) nueva("otro")); LOG <<- list()
  pares <- head(expand.grid(d = names(BOTON), i = seq_along(reqs), stringsAsFactors = FALSE), 50L)
  avisos <- con_avisos(testServer(app, {
    session$flushReact()
    for (k in seq_len(nrow(pares))) {
      accion(session, "t", "detalle", reqs[[pares$i[k]]]$id)
      do.call(session$setInputs, stats::setNames(list(k), BOTON[[pares$d[k]]]))
    }
  }))
  expect_identical(avisos, 50L)
  expect_identical(N, 20L)
  expect_length(intentos(), N)
  t <- topes(); expect_length(t, 1L)
  # The cap line is written at the attempt N+1, after the N attempts.
  expect_identical(LOG[[N + 1L]]$action, "intentos_tope_requisicion")
  expect_identical(t[[1]]$user, "dani")
  expect_identical(t[[1]]$module, "requisiciones")
  expect_identical(t[[1]]$client_id, CID)
  expect_identical(t[[1]]$home, CID)
  expect_identical(t[[1]]$metadata$tope, N)
  expect_identical(t[[1]]$metadata$resultado, "tope")
  expect_match(t[[1]]$description, as.character(N), fixed = TRUE)
  # The logged ones are the first N pairs, each once.
  llaves <- vapply(intentos(), function(e) paste(e$target_id, e$metadata$decision), "")
  expect_identical(llaves, paste(vapply(reqs[pares$i[1:N]], function(r) r$id, ""), pares$d[1:N]))
})

test_that("repetir un par ya registrado después del tope no escribe nada", {
  app <- cargar_app(); op <- options(hopdesk.req_intentos_tope = 2L); on.exit(options(op), add = TRUE)
  reqs <- lapply(1:2, function(i) nueva("otro")); LOG <<- list()
  testServer(app, {
    session$flushReact()
    accion(session, "t", "detalle", reqs[[1]]$id)
    session$setInputs(`req-apr_aprobar` = 1, `req-apr_rechazar` = 1)   # 2 lines (the cap)
    accion(session, "t", "detalle", reqs[[2]]$id)
    session$setInputs(`req-apr_aprobar` = 2)                          # the cap line
    session$setInputs(`req-apr_devolver` = 3)                         # nothing
    accion(session, "t", "detalle", reqs[[1]]$id)
    session$setInputs(`req-apr_aprobar` = 4)                          # already logged: nothing
  })
  expect_length(intentos(), 2L)
  expect_length(topes(), 1L)
  expect_length(LOG, 3L)
})

test_that("el tope es por sesión: una sesión nueva vuelve a registrar", {
  app <- cargar_app(); op <- options(hopdesk.req_intentos_tope = 1L); on.exit(options(op), add = TRUE)
  r <- nueva("otro"); LOG <<- list()
  una <- function() testServer(app, {
    session$flushReact(); accion(session, "t", "detalle", r$id)
    session$setInputs(`req-apr_aprobar` = 1, `req-apr_rechazar` = 1, `req-apr_devolver` = 1)
  })
  una(); expect_length(intentos(), 1L); expect_length(topes(), 1L)
  una(); expect_length(intentos(), 2L); expect_length(topes(), 2L)
})

test_that("con permiso no pasa por el tope: la decisión se escribe", {
  app <- cargar_app(nivel = "admin", usuario = "jefe"); r <- nueva("dani"); LOG <<- list()
  testServer(app, {
    session$flushReact(); accion(session, "t", "detalle", r$id)
    session$setInputs(`req-apr_aprobar` = 1); session$setInputs(`req-apr_confirmar` = 1)
  })
  expect_length(intentos(), 0L); expect_length(topes(), 0L)
  expect_length(de("aprobar_requisicion"), 1L)
})

test_that("requisicion_intento_tope(): escribir, repetido, tope y omitir", {
  e <- new.env(); e$vistos <- character(); e$tope_escrito <- FALSE
  expect_identical(requisicion_intento_tope(e, "a", "aprobada", 2L), "escribir")
  expect_identical(requisicion_intento_tope(e, "a", "aprobada", 2L), "repetido")
  expect_identical(requisicion_intento_tope(e, "a", "rechazada", 2L), "escribir")
  expect_identical(requisicion_intento_tope(e, "b", "aprobada", 2L), "tope")
  expect_identical(requisicion_intento_tope(e, "c", "aprobada", 2L), "omitir")
  expect_identical(requisicion_intento_tope(e, NA, "aprobada", 2L), "omitir")
  expect_identical(e$vistos, c("a|aprobada", "a|rechazada"))
})
