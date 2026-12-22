# =============================================================================
# tests/test_libro_sap.R
# Libro completo (SAP) (Luis, 2026-12-21: «un lugar para ver la antigüedad de
# saldos completa tal como sale de SAP, para auditorías»): the button in
# Vencidos opens the read-only SAP viewer with every raw row of the ledgers
# the tier sees, without the date filter of «Ver datos SAP».
#   1. libro_sap_crudos(): every row, future ones too; only the tier's
#      ledgers; the global company filter; Ledger set.
#   2. libro_sap_encabezado(): rows per ledger and the snapshot's date/time.
#   3. libro_sap_nombre(): client, ledgers and the snapshot's date.
#   4. the screen (testServer over the Vencidos fixture): the button opens
#      the viewer with the whole book, and a tier that sees only AP gets AP.
# Run from the project root: Rscript --vanilla tests/test_libro_sap.R
# =============================================================================
suppressPackageStartupMessages(library(testthat))
invisible(suppressMessages(source("tests/helpers/vencidos_fixture_app.R")))
source("R/tier_registry.R")

hoy <- Sys.Date()
crudos <- list(
  AR = data.frame(Empresa = c("NTS", "NCS", "NTS"), `Número de documento` = c("1001", "1004", "1010"),
                  `Fecha de vencimiento` = hoy + c(-5, -20, 45), Total = c(12000, 45000.5, 900), check.names = FALSE),
  AP = data.frame(Empresa = c("NTS", "OTRA"), `Número de documento` = c("3001", "3002"),
                  `Fecha de vencimiento` = hoy + c(-3, 90), Total = c(22000, 10), check.names = FALSE))
info <- list(AR = list(ts = as.POSIXct("2026-12-21 14:05:00", tz = "UTC")),
             AP = list(ts = as.POSIXct("2026-12-21 15:30:00", tz = "UTC")))

test_that("1. libro_sap_crudos: todo el libro, sin filtro de fecha; libros del nivel; empresas del filtro", {
  d <- libro_sap_crudos(crudos, c("AR", "AP"))
  expect_equal(nrow(d), 5L)
  expect_true(any(d[["Fecha de vencimiento"]] > hoy))        # what Ver datos SAP leaves out
  expect_setequal(d$Ledger, c("AR", "AP"))
  expect_equal(sum(d$Ledger == "AR"), 3L)
  expect_true(all(libro_sap_crudos(crudos, "AP")$Ledger == "AP"))
  e <- libro_sap_crudos(crudos, c("AR", "AP"), empresas = c("NTS", "NCS"))
  expect_false("OTRA" %in% e$Empresa)
  expect_equal(nrow(e), 4L)
  expect_null(libro_sap_crudos(NULL, c("AR", "AP")))
  expect_equal(NROW(libro_sap_crudos(list(AR = crudos$AR[0, ]), "AR")), 0L)
  # The overdue-only viewer, for contrast: it leaves the future rows out.
  sh <- list(sap_data = function() crudos, empresa_sel = function() character(0))
  expect_lt(nrow(vencidos_crudos(sh)), nrow(d))
})

test_that("2. libro_sap_encabezado: partidas por libro y fecha y hora de la foto", {
  d <- libro_sap_crudos(crudos, c("AR", "AP"))
  x <- libro_sap_encabezado(d, info, c("AR", "AP"), zona = "America/Mexico_City")
  expect_match(x, tr("tablas.escalera.libro.ar"), fixed = TRUE)
  expect_match(x, tr("tablas.escalera.libro.ap"), fixed = TRUE)
  expect_match(x, "21/12/2026 08:05", fixed = TRUE)
  expect_match(x, "21/12/2026 09:30", fixed = TRUE)
  expect_match(x, tr("tablas.libro_sap.solo_lectura"), fixed = TRUE)
  expect_match(x, tr("tablas.libro_sap.libro", libro = tr("tablas.escalera.libro.ar"), n = "3",
                     fecha = "21/12/2026 08:05", zona = "America/Mexico_City"), fixed = TRUE)
  y <- libro_sap_encabezado(d[d$Ledger == "AP", ], list(AP = list(ts = NULL)), "AP")
  expect_false(grepl(tr("tablas.escalera.libro.ar"), y, fixed = TRUE))
  expect_match(y, tr("tablas.libro_sap.libro_sin_foto", libro = tr("tablas.escalera.libro.ap"), n = "2"), fixed = TRUE)
  expect_match(libro_sap_encabezado(data.frame(Ledger = rep("AR", 1234)), info, "AR"), "1,234", fixed = TRUE)
})

test_that("3. libro_sap_nombre: cliente, libros y fecha de la foto", {
  n <- libro_sap_nombre("networks", c("AR", "AP"), info, zona = "America/Mexico_City")
  expect_identical(n, paste("networks", tr("tablas.libro_sap.archivo"), "AR-AP", "2026-12-21_0930", sep = "_"))
  expect_match(libro_sap_nombre("", "AP", info, zona = "UTC"), paste0("^", tr("tablas.libro_sap.archivo"), "_AP_2026-12-21_1530$"))
  expect_match(libro_sap_nombre("x", "AR", list(), zona = "UTC"), format(Sys.Date()), fixed = TRUE)
})

# ── 4. The screen ───────────────────────────────────────────────────────────
compartido <- function(tier = NULL) {
  de <- function(l) reactive({ d <- facturas0; d[d$Ledger == l, setdiff(names(d), "Ledger"), drop = FALSE] })
  s <- list(interco_v2 = reactive(list()), tags_db = reactive(tags0), pagar_hoy_db = reactive(agenda0),
            ic_mode = list(AR = function() "include", AP = function() "include"),
            df_combined_AR = de("AR"), df_combined_AP = de("AP"),
            empresa_sel = reactive(c("NTS", "NCS")), company_map = reactive(CMAP),
            current_user = reactive("luis"), sap_data = reactive(crudos), amount_col = reactive("Saldo vencido"),
            sap_snapshot_info = reactive(info), effective_client_id = reactive("networks"))
  if (!is.null(tier)) s$tier_efectivo <- reactive(tier)
  s
}
# What the button showed: the viewer is built once, so record its calls.
visto <- NULL
con_visor_grabado <- function(expr) {
  original <- datos_sap_visor
  assign("datos_sap_visor", function(id = "datos_sap_t", session = shiny::getDefaultReactiveDomain(), nombre_excel = NULL) {
    mostrar <- original(id, session, nombre_excel)
    if (!identical(id, "libro_sap_t")) return(mostrar)
    function(datos, ...) { visto <<- list(datos = datos, args = list(...), nombre = nombre_excel()); mostrar(datos, ...) }
  }, envir = globalenv())
  on.exit(assign("datos_sap_visor", original, envir = globalenv()))
  force(expr)
}

test_that("4a. pantalla: el botón abre el visor con todo el libro, encabezado y nombre del Excel", {
  visto <<- NULL
  con_visor_grabado(testServer(vencidosServer, args = list(shared = compartido(), accion_factura = function(...) NULL), {
    session$setInputs(libro_sap = 1)
  }))
  expect_false(is.null(visto))
  expect_equal(nrow(visto$datos), 4L)                       # OTRA is out: the global company filter
  expect_true(any(visto$datos[["Fecha de vencimiento"]] > hoy))
  expect_identical(visto$args$titulo, tr("tablas.libro_sap.boton"))
  expect_match(paste(as.character(visto$args$encabezado), collapse = ""), tr("tablas.libro_sap.solo_lectura"), fixed = TRUE)
  expect_match(visto$nombre, paste0("^networks_", tr("tablas.libro_sap.archivo"), "_AR-AP_2026-12-21_"))
})

test_that("4b. pantalla: un nivel que solo ve CxP abre solo CxP", {
  solo_ap <- Filter(function(t) nivel_ve_libro(t, "AP") && !nivel_ve_libro(t, "AR"), niveles_cliente())
  skip_if(!length(solo_ap), "ningún nivel ve solo CxP")
  visto <<- NULL
  con_visor_grabado(testServer(vencidosServer, args = list(shared = compartido(solo_ap[[1]]), accion_factura = function(...) NULL), {
    session$setInputs(libro_sap = 1)
  }))
  expect_true(all(visto$datos$Ledger == "AP"))
  expect_false(grepl(tr("tablas.escalera.libro.ar"), paste(as.character(visto$args$encabezado), collapse = ""), fixed = TRUE))
  expect_match(visto$nombre, "_AP_", fixed = TRUE)
})
