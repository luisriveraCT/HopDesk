# The day's actions act on exactly the marked rows (bug of 2026-12-21:
# "moving one invoice of a group moved the whole group"). dia_server in
# testServer with recording handlers: the ids that arrive vs the keys each
# handler gets; an id the day doesn't show now stops the action.
# Run from the repo root: Rscript --vanilla tests/test_dia_mover_seleccion.R
suppressPackageStartupMessages({ library(testthat); library(shiny) })
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
}
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/vencidos_module.R", "R/dia_module.R", "R/policy_engine.R")) source(f)
SAP_B1_ERP_TYPE <- "sap_b1_service_layer"
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && length(e) > 1L && identical(e[[2]], as.name("is_erp_sourced"))) eval(e)
has_capability <- function(user, cap, empresa = NULL) TRUE
puede <- function(usuario, clave) TRUE

DIA <- as.Date("2026-12-17")
# Two groups of Resumen (Empresa + Parte): NR / ACEROS with three invoices
# (two of them with the same amount) and NTS / CFE with two.
detalle <- data.frame(
  Empresa = c("NR", "NR", "NR", "NTS", "NTS"), Moneda = "MXN",
  Documento = c("10012", "10013", "10014", "2001", "2002"), Factura = "",
  Parte = c("ACEROS", "ACEROS", "ACEROS", "CFE", "CFE"),
  Importe = c(5000, 5000, 1200, 800, 300), FechaVenc_Original = DIA, Movida = "Falso",
  source = SAP_B1_ERP_TYPE, confirmed = FALSE, has_sap_override = FALSE,
  provision_id = NA_character_, id = NA_character_,
  `Fecha de contabilización` = as.Date("2026-11-30"), check.names = FALSE, stringsAsFactors = FALSE)
id_de <- function(doc, det = detalle) dia_ids(det)[match(doc, det$Documento)]

G <- new.env()
compartido <- function() list(current_user = function() "u", usuario = function() list(user = "u"),
                              tags_db = function() NULL, pagar_hoy_db = function() NULL, company_map = function() NULL,
                              partner_policies_db = function() NULL, policy_catalog_db = function() NULL)
graba <- function(nombre) function(llaves, ...) {
  G$llamadas[[length(G$llamadas) + 1L]] <- list(manejador = nombre, llaves = llaves, extra = list(...))
  invisible(NULL)
}
manejadores <- list(agregar = graba("agregar"), quitar = graba("quitar"), etiquetar = graba("etiquetar"),
                    mover = graba("mover"), restaurar = graba("restaurar"), eliminar = graba("eliminar"),
                    editar = graba("editar"), crudos = function() invisible(NULL))
modulo <- function(id, ctx, shared) shiny::moduleServer(id, function(input, output, session)
  dia_server(input, output, session, ctx, "AP", shared, manejadores))
accion <- function(session, tabla, accion, ids, valor = NULL) {
  G$nonce <- (G$nonce %||% 0L) + 1L
  a <- list(accion = accion, ids = as.list(ids), nonce = G$nonce)
  if (!is.null(valor)) a$valor <- valor
  do.call(session$setInputs, setNames(list(a), paste0(tabla, "-accion")))
  session$flushReact()
}
movidas <- function() {
  m <- Filter(function(x) identical(x$manejador, "mover"), G$llamadas)
  if (!length(m)) return(NULL)
  m[[length(m)]]$llaves
}
con_dia <- function(codigo, det = detalle) {
  G$llamadas <- list()
  ctx <- reactiveVal(list(detail = det, sel_date = DIA))
  testServer(modulo, args = list(ctx = ctx, shared = compartido()), { session$flushReact(); codigo(session) })
}

# One view since ac174ee6 (Resumen); Detalle is gone.
for (vista in "resumen") {
  test_that(sprintf("%s: moving one row of a group moves that row only", vista), {
    con_dia(function(session) {
      accion(session, vista, "mover", id_de("10013"), "2027-01-31")
      ll <- movidas()
      expect_identical(nrow(ll), 1L)
      expect_identical(ll$Documento, "10013")
      expect_identical(G$llamadas[[1]]$extra[[1]], as.Date("2027-01-31"))
      # The other row with the same amount (5000) in the same group is not reached.
      expect_false("10012" %in% ll$Documento)
    })
  })

  test_that(sprintf("%s: two rows of different groups move those two", vista), {
    con_dia(function(session) {
      accion(session, vista, "mover", id_de(c("10014", "2002")), "2027-01-31")
      expect_setequal(movidas()$Documento, c("10014", "2002"))
      expect_identical(nrow(movidas()), 2L)
    })
  })

  test_that(sprintf("%s: the whole group moves its three rows and nothing else", vista), {
    con_dia(function(session) {
      accion(session, vista, "mover", id_de(c("10012", "10013", "10014")), "2027-01-31")
      expect_setequal(movidas()$Documento, c("10012", "10013", "10014"))
      expect_identical(nrow(movidas()), 3L)
    })
  })

  test_that(sprintf("%s: an id the day doesn't show now stops the action (no partial move)", vista), {
    con_dia(function(session) {
      accion(session, vista, "mover", c(id_de("10013"), "NR|MXN|99999|1.00||"), "2027-01-31")
      expect_null(movidas())
      accion(session, vista, "mover", character(0), "2027-01-31")
      expect_null(movidas())
    })
  })
}

test_that("every handler gets exactly the marked rows (tags, restore, delete, Agenda)", {
  con_dia(function(session) {
    for (a in c("etiqueta_a", "restaurar", "eliminar", "agregar_seleccion", "quitar_agenda")) {
      G$llamadas <- list()
      accion(session, "resumen", a, id_de("10012"))
      expect_identical(length(G$llamadas), 1L)
      expect_identical(G$llamadas[[1]]$llaves$Documento, "10012")
    }
  })
})

test_that("the day refreshed in another order: the same ids still reach the same rows", {
  ctx <- reactiveVal(list(detail = detalle, sel_date = DIA))
  G$llamadas <- list()
  testServer(modulo, args = list(ctx = ctx, shared = compartido()), {
    session$flushReact()
    ctx(list(detail = detalle[5:1, ], sel_date = DIA)); session$flushReact()
    accion(session, "resumen", "mover", id_de("10013"), "2027-01-31")
    expect_identical(movidas()$Documento, "10013")
  })
})
