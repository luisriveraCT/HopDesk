# T164: a folder's budget in amounts. The rule of what consumes it
# (REQ_ETAPAS_PRESUPUESTO: approved, open, provisioned, payable, scheduled and
# PAID; never rejected or trashed; those awaiting approval apart) and the band
# above the list when a folder with a budget is selected (Presupuesto ·
# Comprometido · Disponible), under shiny::testServer over
# tests/helpers/requisiciones_fixture_app.R (in-memory S3; aws.s3 is never
# patched). The look at 1293 x 632 is checked in Chrome.
# Run from the repo root: Rscript tests/test_t164_presupuesto_carpeta.R
library(testthat)
suppressPackageStartupMessages(library(shiny))

cargar_app <- function(nivel = "compras", usuario = "dani", aprobacion = FALSE) {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = "", REQ_ABRIR_PROVISION = "", REQ_APROBACION = if (aprobacion) "1" else "")
  suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value)
}
invisible(cargar_app())
CID <- "fixture"
CARP <- function() .req_mem[["fixture/requisiciones_carpetas.rds"]]
id_carpeta <- function(nombre) { c <- CARP(); c$id[c$nombre == nombre] }
texto <- function(h) gsub("\\s+", " ", gsub("<[^>]+>", " ", h))
franja <- function(output) { h <- output$`req-presupuesto`$html; if (is.null(h)) "" else as.character(h) }

test_that("regla pura: consumen las aprobadas, abiertas, provisionadas, por pagar, en agenda y pagadas; aparte las que esperan aprobación", {
  obra <- id_carpeta("Obra nave 2")
  etapas <- REQ_ETAPAS
  vista <- tibble::tibble(id = paste0("r", seq_along(etapas)), carpeta_id = obra, etapa = etapas,
                          monto_mostrado = 2^(seq_along(etapas) - 1), moneda_mostrada = "MXN")
  monto <- function(e) sum(vista$monto_mostrado[vista$etapa %in% e])
  r <- requisiciones_carpetas_resumen(.req_leer("carpetas", CID), vista)
  f <- r[r$id == obra, ]
  expect_equal(f$comprometido, monto(c("aprobada", "sin_provision", "provisionada", "por_pagar", "en_agenda", "pagada")))
  expect_equal(f$en_aprobacion, monto(c("por_aprobar", "devuelta")))
  # The count of the folder list does not change: live ones, not paid, not trashed.
  expect_identical(f$n_requisiciones, sum(!etapas %in% c("pagada", "papelera")))
  # Every stage is placed somewhere on purpose: a new stage must be classified here.
  expect_setequal(c(REQ_ETAPAS_PRESUPUESTO, REQ_ETAPAS_EN_APROBACION, "rechazada", "papelera"), REQ_ETAPAS)
  # Another currency: neither summed nor hidden, of either kind.
  vista$moneda_mostrada[vista$etapa %in% c("pagada", "por_aprobar", "rechazada")] <- "USD"
  f <- requisiciones_carpetas_resumen(.req_leer("carpetas", CID), vista)
  f <- f[f$id == obra, ]
  expect_equal(f$comprometido, monto(c("aprobada", "sin_provision", "provisionada", "por_pagar", "en_agenda")))
  expect_equal(f$en_aprobacion, monto("devuelta"))
  expect_identical(f$n_otra_moneda, 2L)   # pagada and por_aprobar; the rejected one never counts
})

test_that("franja con presupuesto: las tres cifras, el porcentaje y la regla sin aprobación; nada con Todas ni General", {
  app <- cargar_app()
  testServer(app, {
    session$flushReact()
    expect_identical(franja(output), "")                       # Todas
    session$setInputs(`req-carpeta_click` = id_carpeta("Obra nave 2"))
    h <- franja(output); t <- texto(h)
    expect_match(t, "Presupuesto de Obra nave 2", fixed = TRUE)
    expect_match(t, "Presupuesto 1,500,000 MXN", fixed = TRUE)
    expect_match(t, "Comprometido 185,000 MXN 12 %", fixed = TRUE)
    expect_match(t, "Disponible 1,315,000 MXN", fixed = TRUE)
    expect_match(t, tr("requisiciones.presupuesto.regla_sin_aprobacion"), fixed = TRUE)
    expect_false(grepl("hdreq-ppto--excedido", h, fixed = TRUE))
    expect_false(grepl("hdreq-ppto-extras", h, fixed = TRUE))   # nothing apart to say
    expect_match(h, "width:12%;", fixed = TRUE)
    # The folder list shows the amount as text, not only in a title.
    expect_match(texto(output$`req-carpetas`$html), "185,000 de 1,500,000 MXN", fixed = TRUE)
    session$setInputs(`req-carpeta_click` = "general")
    expect_identical(franja(output), "")
  })
})

test_that("franja sin presupuesto: no aparece", {
  app <- cargar_app()
  testServer(app, {
    session$flushReact()
    session$setInputs(`req-carpeta_click` = id_carpeta("Mantenimiento"))
    expect_identical(franja(output), "")
  })
})

test_that("franja excedida: Disponible en negativo, «Excedido por», clase de alerta y barra a 100", {
  invisible(cargar_app())
  obra <- id_carpeta("Obra nave 2")
  requisiciones_carpeta_editar(CID, obra, list(presupuesto = 150000), "dani")
  app <- get("app", envir = globalenv())
  testServer(app, {
    session$flushReact()
    session$setInputs(`req-carpeta_click` = obra)
    h <- franja(output); t <- texto(h)
    expect_match(h, "hdreq-ppto--excedido", fixed = TRUE)
    expect_match(h, "hdreq-ppto-cifra--alerta", fixed = TRUE)
    expect_match(t, "Disponible −35,000 MXN Excedido por 35,000 MXN", fixed = TRUE)
    expect_match(t, "Comprometido 185,000 MXN 123 %", fixed = TRUE)
    expect_match(h, "width:100%;", fixed = TRUE)
    expect_match(output$`req-carpetas`$html, "hdreq-presupuesto--excedido", fixed = TRUE)
  })
})

test_that("franja con otra moneda: «+ 1 en otra moneda, fuera del cálculo», y no se suma", {
  invisible(cargar_app())
  obra <- id_carpeta("Obra nave 2")
  requisicion_crear(CID, list(titulo = "Bomba importada", empresa = "NCS", monto = 4000, moneda = "USD", carpeta_id = obra), "dani")
  app <- get("app", envir = globalenv())
  testServer(app, {
    session$flushReact()
    session$setInputs(`req-carpeta_click` = obra)
    t <- texto(franja(output))
    expect_match(t, "+ 1 en otra moneda, fuera del cálculo", fixed = TRUE)
    expect_match(t, "Comprometido 185,000 MXN", fixed = TRUE)
  })
})

test_that("con aprobación: cuentan la aprobada y la pagada; la rechazada no; lo que espera va aparte; regla con aprobación", {
  invisible(cargar_app(aprobacion = TRUE))
  obra <- id_carpeta("Obra nave 2")
  reqs <- .req_mem[["fixture/requisiciones.rds"]]
  cemento <- reqs$id[startsWith(reqs$titulo, "Cemento")]
  requisicion_aprobar(CID, cemento, "jefe")                                    # 185,000 counts
  espera <- requisicion_crear(CID, list(titulo = "Andamios", empresa = "NCS", monto = 30000, moneda = "MXN", carpeta_id = obra), "dani")
  no <- requisicion_crear(CID, list(titulo = "Grúa", empresa = "NCS", monto = 70000, moneda = "MXN", carpeta_id = obra), "dani")
  requisicion_rechazar(CID, no$id, "jefe", "Ya tenemos una grúa rentada.")    # never counts
  # The paid one (3,100 MXN, confirmed in Bancos) moves into the folder: paying never frees budget.
  k <- "fixture/requisiciones.rds"; r <- .req_mem[[k]]
  r$carpeta_id[r$titulo == "Papelería octubre"] <- obra; assign(k, r, envir = .req_mem)
  app <- get("app", envir = globalenv())
  testServer(app, {
    session$flushReact()
    session$setInputs(`req-carpeta_click` = obra)
    t <- texto(franja(output))
    expect_match(t, "Comprometido 188,100 MXN", fixed = TRUE)
    expect_match(t, "Disponible 1,311,900 MXN", fixed = TRUE)
    expect_match(t, "+ 30,000 MXN en aprobación", fixed = TRUE)
    expect_match(t, tr("requisiciones.presupuesto.regla"), fixed = TRUE)
  })
})

test_that("las claves nuevas existen en es y en", {
  claves <- c("titulo", "presupuesto", "comprometido", "disponible", "pct", "excedido", "en_aprobacion",
              "otra_moneda_n.uno", "otra_moneda_n.otros", "regla", "regla_sin_aprobacion")
  for (idioma in c("es", "en")) {
    d <- jsonlite::fromJSON(file.path("www/i18n", paste0(idioma, ".json")))
    falta <- setdiff(paste0("requisiciones.presupuesto.", claves), names(d))
    expect_identical(falta, character(), label = idioma)
  }
})
