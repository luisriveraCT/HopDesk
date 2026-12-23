# hd_table engine: a table creates only the reactive objects its pieces use
# (VEL, hd_table_server paso 1). Setting up a table cost ~8 ms at each
# session's start, mostly reactive() for outputs whose piece was off.
# - With the piece off, each output is a plain function that gives exactly
#   what the old reactive gave (the module's interface doesn't change).
# - With the piece on, the output is a reactive and follows the browser and
#   the data, as before.
# Run from the repo root: Rscript tests/test_hd_table_montaje.R
suppressPackageStartupMessages({ library(testthat); library(shiny) })
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
}
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R")) source(f)

D <- data.frame(id = c("1", "2", "3"), Nombre = c("UNO", "DOS", "TRES"), Estado = c("a", "b", "a"),
                stringsAsFactors = FALSE)
COLS <- list(col_texto("Nombre", "Nombre"), col_texto("Estado", "Estado"))
SALIDAS_FIJAS <- c("opciones", "ediciones", "casillas", "periodo", "visibles", "exportado")

simple <- function(input, output, session) {
  session$userData$t <- hd_table_server("t", tabla = "revision_excel_prov", datos = reactive(D), piezas = c("fichas"),
                                        columnas = COLS, fichas = list(campo = "Estado", orden = c("a", "b"), inicial = "b"))
}

test_that("pieces off: every output gives what the old reactive gave", {
  testServer(simple, {
    t <- session$userData$t
    expect_identical(names(t), c("seleccion", "visibles", "periodo", "ir_mes", "exportado", "ediciones",
                                 "limpiar_ediciones", "opciones", "casillas", "limpiar_casillas", "poner_opcion", "accion"))
    for (k in names(t)) expect_true(is.function(t[[k]]), info = k)
    expect_identical(t$opciones(), hd_opciones(NULL, NULL, NULL, "id"))
    expect_identical(t$ediciones(), hd_ediciones(NULL, NULL, NULL, "id"))
    expect_identical(t$casillas(), hd_casillas(NULL, NULL, NULL, "id"))
    expect_null(t$periodo()); expect_null(t$visibles()); expect_null(t$exportado())
    session$setInputs(`t-vis` = list(filtrada = TRUE, ids = list("1")), `t-periodo` = "2026-03")
    expect_null(t$visibles()); expect_null(t$periodo())   # not configured: still NULL, as before
    expect_identical(t$seleccion(), character(0))
    session$setInputs(`t-sel` = list("1", "3"))
    expect_identical(t$seleccion(), c("1", "3"))
    expect_null(t$accion())
    session$setInputs(`t-accion` = list(accion = "copiar", ids = list("2"), nonce = 1))
    expect_identical(t$accion()$accion, "copiar"); expect_identical(t$accion()$ids, "2")
  })
})

test_that("pieces off: those outputs are not reactives (nothing is created for them)", {
  testServer(simple, {
    t <- session$userData$t
    for (k in SALIDAS_FIJAS) expect_false(is.reactive(t[[k]]), info = k)
  })
})

test_that("seleccion is created the first time a module reads it, inside an observer too", {
  testServer(function(input, output, session) {
    t <- hd_table_server("t", tabla = "revision_excel_prov", datos = reactive(D), columnas = COLS)
    visto <- reactiveVal(NULL)
    observe(visto(t$seleccion()))
    session$userData$visto <- visto
  }, {
    session$flushReact()
    expect_identical(session$userData$visto(), character(0))
    session$setInputs(`t-sel` = list("2"))
    expect_identical(session$userData$visto(), "2")
  })
})

CONF <- data.frame(id = c("p1", "p2"), antes = c(100, 200), importe = c(0, 0), decision = c("mantener", "aplicar"),
                   .bloqueada = c(FALSE, FALSE), stringsAsFactors = FALSE)
COLS_CONF <- list(col_dinero("antes", "Antes", sumar = FALSE),
                  col_opcion("decision", "Decisión", opciones = c(aplicar = "Nuevo", mantener = "Mantener")),
                  col_dinero("importe", "Importe", editable = list(min = 0)))

test_that("opcion_fila and edicion_celda on: reactives that follow the data and the browser", {
  testServer(function(input, output, session) {
    datos <- reactiveVal(CONF)
    session$userData$datos <- datos
    session$userData$t <- hd_table_server("c", tabla = "conflictos_pasivo", datos = datos, columnas = COLS_CONF,
                                          piezas = c("casillas", "opcion_fila", "edicion_celda"))
  }, {
    t <- session$userData$t
    expect_true(is.reactive(t$opciones)); expect_true(is.reactive(t$ediciones))
    expect_identical(t$opciones()$opcion, c("mantener", "aplicar"))
    session$setInputs(`c-opciones` = list(ids = list("p2"), valores = list("mantener")))
    expect_identical(t$opciones()$opcion, c("mantener", "mantener"))
    d <- CONF; d$decision <- c("aplicar", "aplicar"); session$userData$datos(d)
    expect_identical(t$opciones()$opcion, c("aplicar", "mantener"))   # the data's, then the person's choice
    expect_identical(nrow(t$ediciones()), 0L)
    session$setInputs(`c-ediciones` = list(ids = list("p1"), valores = list(120)))
    expect_identical(t$ediciones()$valor, 120); expect_true(t$ediciones()$valido)
  })
})

AV <- data.frame(id = c("u1", "u2"), nombre = c("Ana", "Beto"), req = c(TRUE, FALSE), stringsAsFactors = FALSE)

test_that("casillas_columna on: a reactive that follows the browser", {
  testServer(function(input, output, session) {
    session$userData$t <- hd_table_server("a", tabla = "avisos_de", datos = reactive(AV),
                                          columnas = list(col_texto("nombre"), col_casilla("req", "Requisiciones")))
  }, {
    t <- session$userData$t
    expect_true(is.reactive(t$casillas))
    expect_identical(t$casillas()$req, c(TRUE, FALSE))
    session$setInputs(`a-casillas` = list(ids = list("u2"), campos = list("req"), valores = list(TRUE)))
    expect_identical(t$casillas()$req, c(TRUE, TRUE))
  })
})

FL <- data.frame(id = c("f1", "f2"), Nombre = c("A", "B"), Fecha = as.Date(c("2026-03-05", "2026-04-07")),
                 stringsAsFactors = FALSE)

test_that("periodo, visibles, excel and acciones_ocultas on: reactives, as before", {
  testServer(function(input, output, session) {
    session$userData$t <- hd_table_server("f", tabla = "facturas_lupa", datos = reactive(FL),
                                          columnas = list(col_texto("Nombre"), col_fecha("Fecha", "Fecha")),
                                          periodo = list(campo = "Fecha", inicial = "2026-03"), visibles = TRUE,
                                          acciones_ocultas = reactive("borrar"))
  }, {
    t <- session$userData$t
    expect_true("excel" %in% hd_piezas_de("facturas_lupa"))
    for (k in c("periodo", "visibles", "exportado")) expect_true(is.reactive(t[[k]]), info = k)
    expect_identical(t$periodo(), "2026-03")
    session$setInputs(`f-periodo` = "2026-04")
    expect_identical(t$periodo(), "2026-04")
    expect_null(t$visibles())
    session$setInputs(`f-vis` = list(filtrada = TRUE, ids = list("f2")))
    expect_identical(t$visibles(), "f2")
    expect_null(t$exportado())
    session$flushReact()   # the hidden actions arrive through their observer
    session$setInputs(`f-accion` = list(accion = "borrar", ids = list("f1"), nonce = 1))
    expect_null(t$accion())   # a hidden action never reaches the module
    session$setInputs(`f-accion` = list(accion = "copiar", ids = list("f1"), nonce = 2))
    expect_identical(t$accion()$accion, "copiar")
  })
})
