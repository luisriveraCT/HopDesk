# =============================================================================
# tests/test_t146_agenda.R
# T146 (Agenda piece, zone granted by the Integrador on R/pagar_hoy_module.R):
# the Agenda shows the medio the file will carry, computed from the vendor's
# bank and account (ppl_medio_pago), not the vendor's stored copy -- 88 of
# Networks' BanBajío vendors had "SPI" stored while the file sent them BCO.
#   1  .annotate_ap(): "030-BAJIO" with "SPI" stored, MXN -> BCO; USD -> SPD;
#      "BAJIO" with another bank's CLABE and "BCO" stored -> SPI; another
#      bank stays SPI; a row with a vendor but no Moneda keeps the stored
#      medio (BCO here, where computing would say SPI); no vendor stays NA.
#   2  the file of the real download (one company, MXN): the BanBajío vendor
#      goes BCO to 40030, the "BAJIO" vendor with CIBANCO's CLABE (143, 40
#      series, outside BanBajío's catalog) goes SPI as before (40143), and
#      the log of :651 (.ph_log_bancos_como_antes, fed the medio computed at
#      :1907) records that one -- the same decision as the file.
# The real pagarHoyServer (testServer), the harness of test_cm30.
#
# Run from project root:  Rscript tests/test_t146_agenda.R
# =============================================================================
cat("=== test_t146_agenda ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
fmt_money <- function(x) paste0("$ ", formatC(x, format = "f", digits = 2, big.mark = ","))

for (e in parse("R/erp_connector_registry.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "SAP_B1_ERP_TYPE"))
    eval(e, globalenv())
for (e in parse("R/global.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "is_erp_sourced"))
    eval(e, globalenv())
for (e in parse("R/data_pipeline.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".politica_doc_unica"))
    eval(e, globalenv())
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/monedas.R",
            "R/zona.R", "R/ppl_generator.R", "R/pagos_layouts.R"))
  source(f)
for (e in parse("R/search_module.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c(".datos_sap_filas", ".datos_sap_columnas", "datos_sap_tabla", "datos_sap_visor"))
    eval(e, globalenv())
source("R/agenda_filas.R")
source("R/pagar_hoy_module.R")
source("tests/helpers/hd_icono.R")   # its buttons carry hd_icono (93b41666)
for (e in parse("R/settings/settings_helpers.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".get_cuenta_origen_legacy"))
    eval(e, globalenv())

PPL <- list(); ultimo_modal <- NULL
.log_pago_generado <- function(...) invisible(NULL)
LOGS <- list()
log_action <- function(user, module, action, ...) { LOGS[[length(LOGS) + 1L]] <<- list(action = action, args = list(...)); invisible(NULL) }
avisos_actividad <- function(...) invisible(NULL)
bump_sync_version <- function(...) invisible(NULL)
puede_o_avisa <- function(...) TRUE
source("tests/helpers/credencial_fresca_prueba.R")   # the fresh credential is not what this tests
puede <- function(...) TRUE
showModal <- function(ui, ...) ultimo_modal <<- as.character(ui)
removeModal <- function(...) invisible(NULL)
showNotification <- function(ui, ...) invisible("id")
Sys.time <- function() as.POSIXct("2026-11-18 12:00:00", tz = "America/Mexico_City")
ORIGEN <- c(MXN = "073543010201", USD = "013386156002")
get_cuenta_ppl <- function(emp, cur, shared) unname(ORIGEN[toupper(cur)]) %||% ""
get_cuentas_ppl_data <- function(emp, cur, shared)
  data.frame(cuenta = get_cuenta_ppl(emp, cur, shared), banco = "030", alias = "Operativa", is_ppl_default = TRUE,
             stringsAsFactors = FALSE)

EMP <- "Networks"
BBVA    <- "012180001111111119"
CIBANCO <- "143180001234567893"
catalogo <- tibble::tibble(
  nombre     = c("BAJIO SPI SA", "BBVA SA", "MAL MARCADO SA", "CIBANCO BAJIO SA"),
  alias      = c("BAJIOSPI", "BBVASA", "MALMARCADO", "CIBANCOBAJIO"),
  clabe      = c("012345678901", BBVA, BBVA, CIBANCO),
  medio_pago = c("SPI", "SPI", "BCO", "BCO"),          # what is stored (stale)
  banco      = c("030-BAJIO", "012-BBVA BANCOMER", "BAJIO", "BAJIO"),
  Empresa    = NA_character_)
fila <- function(id, doc, parte, moneda = "MXN", imp = 100)
  tibble::tibble(id = id, ledger = "AP", Empresa = EMP, Moneda = moneda, Documento = doc, Parte = parte,
                 Codigo = "", Importe = imp, FechaVenc = as.Date("2026-11-20"), status = "pending",
                 tipo_item = NA_character_, source = SAP_B1_ERP_TYPE, provision_id = NA_character_,
                 fecha_factura = as.Date("2026-11-01"))
AGENDA <- dplyr::bind_rows(fila("A1", "D1", "BAJIO SPI SA"), fila("A2", "D2", "BBVA SA"),
                           fila("A3", "D3", "CIBANCO BAJIO SA"))
SAP <- data.frame(Empresa = "NTS", Documento = c("D1", "D2", "D3"), Factura = c("F-1", "F-2", "F-3"),
                  Parte = c("BAJIO SPI SA", "BBVA SA", "CIBANCO BAJIO SA"), Moneda = "MXN",
                  `Fecha de contabilización` = as.Date("2026-11-01"), check.names = FALSE)

res <- list()
shared <- list(
  company_map = reactiveVal(c(NTS = EMP)), proveedores_db = reactiveVal(catalogo),
  parte_alias_map_db = reactiveVal(NULL), pagar_hoy_db = reactiveVal(AGENDA),
  sap_data = reactiveVal(list(AP = SAP)), sap_ov_db = reactiveVal(NULL), manual_inv = reactiveVal(NULL),
  bancos_confirmados = reactiveVal(tibble::tibble()), abonos_db = reactiveVal(NULL),
  effective_client_id = function() "dev", current_user = function() "luis",
  usuario = reactiveVal(list(user = "luis", permisos = list(can_register_payments = TRUE))),
  home_client_id = function() "dev")
invisible(capture.output(testServer(pagarHoyServer, args = list(shared = shared), {
  session$userData$anota <- function(...) invisible(NULL)
  session$flushReact()
  filas <- dplyr::bind_rows(
    fila("B1", "X1", "BAJIO SPI SA"), fila("B2", "X2", "BAJIO SPI SA", moneda = "USD"),
    fila("B3", "X3", "MAL MARCADO SA"), fila("B4", "X4", "BBVA SA"),
    fila("B5", "X5", "MAL MARCADO SA", moneda = NA_character_), fila("B6", "X6", "NADIE SA"))
  res$ann <<- .annotate_ap(filas, EMP)
  session$setInputs(dl_preview_Networks = 1)
  res$archivo <<- tryCatch(readLines(output$dl_ppl_Networks, warn = FALSE), error = function(e) paste("ERROR", conditionMessage(e)))
})))

medio <- function(id) res$ann$medio_pago[res$ann$id == id]
ok("1 the Agenda: «030-BAJIO» with «SPI» stored, MXN, says BCO", identical(medio("B1"), "BCO"))
ok("1 …the same vendor in USD says SPD", identical(medio("B2"), "SPD"))
ok("1 «BAJIO» with BBVA's CLABE and «BCO» stored says SPI (another bank's CLABE)", identical(medio("B3"), "SPI"))
ok("1 another bank stays SPI", identical(medio("B4"), "SPI"))
ok("1 a vendor's row with no Moneda keeps the stored medio (BCO; computing would say SPI), never a guess", identical(medio("B5"), "BCO"))
ok("1 a row with no vendor stays NA", is.na(medio("B6")))

lineas <- res$archivo[startsWith(res$archivo, "02")]
campo <- function(l, p, n) substr(l, p, p + n - 1L)
de <- function(cuenta) lineas[campo(lineas, 69, 18) == stringr::str_pad(cuenta, 18, "left", "0")]
ok(sprintf("2 the real download wrote the 3 lines (%s)", length(lineas)), length(lineas) == 3L)
ok("2 the BanBajío vendor goes BCO to 40030", identical(c(campo(de("012345678901"), 34, 5), campo(de("012345678901"), 62, 3)),
                                                         c("40030", "BCO")))
ok("2 «BAJIO» with CIBANCO's CLABE goes SPI to 40143, as before (40 series outside the catalog)",
   identical(c(campo(de(CIBANCO), 34, 5), campo(de(CIBANCO), 62, 3)), c("40143", "SPI")))
fuera <- Filter(function(x) identical(x$action, "ppl_banco_fuera_catalogo"), LOGS)
ok("2 :651's log (fed the medio of :1907) records that CIBANCO line, the same decision as the file",
   length(fuera) == 1L && grepl("1 pago", fuera[[1]]$args[[1]]) && grepl("143", fuera[[1]]$args[[1]]))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
