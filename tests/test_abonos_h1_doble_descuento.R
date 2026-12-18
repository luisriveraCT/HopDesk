# =============================================================================
# tests/test_abonos_h1_doble_descuento.R
# Hallazgo H1 de los abonos parciales (hopdesk_coord tareas/ABONOS_mejor_practica.md):
# un abono confirmado en HopDesk queda "active" para siempre. Cuando el ERP
# registra ese mismo pago, su saldo (DocTotal - PaidToDate) ya baja, y
# build_ledger_df() le vuelve a restar el abono: el pago se descuenta dos veces.
# Si después se manda "el resto" que muestra HopDesk y se confirma, la factura
# queda pagada y bloqueada aunque el proveedor siga cobrando la diferencia.
#
# Corre todo en memoria con las funciones reales (build_ledger_df,
# active_abonos_summary, agenda_filas_factura, compute_confirmed_flags), sin S3
# ni prod. Afirma lo CORRECTO: en d518d675 fallan los checks 2 y 3, y así queda
# reproducido el H1. Con la etapa 1 (abonos_por_reflejar(), data_pipeline.R)
# pasa 3/0: el abono guarda lo que el ERP debía al mandarlo (saldo_erp_ref =
# 100,000), y la baja del ERP desde ahí cuenta como el abono ya registrado.
#
# Run from project root:  Rscript tests/test_abonos_h1_doble_descuento.R
# =============================================================================
cat("=== test_abonos_h1_doble_descuento ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% nombres)
      eval(e, globalenv())
}

SAP_B1_ERP_TYPE <- "sap_b1_service_layer"
source("R/monedas.R")
source("R/empresas_identidad.R")
source("R/data_pipeline.R")
cargar("R/global.R", "is_erp_sourced")
cargar("R/persistence.R", c("active_abonos_summary", ".normalize", ".schema_moves", ".schema_abonos",
                            ".schema_pagar_hoy", "agenda_filas_factura", "confirmaciones_vigentes"))
cargar("R/bancos_persistence.R", ".schema_bancos_confirmados")

FC <- "Fecha de contabilización"
# Una factura de pagos (AP) de 100,000 en el ERP; `saldo` es DocTotal - PaidToDate.
erp <- function(saldo) tibble::tibble(
  Documento = "5001", Empresa = "NCS", Parte = "Proveedor A", Moneda = "MXN",
  `Saldo vencido` = saldo,
  `Fecha de contabilización` = as.Date("2026-11-02"),
  `Fecha de vencimiento`     = as.Date("2026-12-02"),
  check.names = FALSE)
# El abono como lo escribe la Agenda al confirmar (pagar_hoy_module.R, .ph_confirmar_ap).
abono <- function(importe) .normalize(tibble::tibble(
  id = "ab1", ledger = "AP", Empresa = "NCS", Moneda = "MXN", Documento = "5001",
  Parte = "Proveedor A", importe = importe, fecha_abono = as.Date("2026-12-10"),
  notas = "", created_by = "tester", created_at = Sys.time(), status = "active",
  fecha_factura = as.Date("2026-11-02"), saldo_erp_ref = 100000), .schema_abonos)
libro <- function(saldo_erp, abonos = NULL)
  build_ledger_df(erp(saldo_erp), "AP", NULL, moves_df = NULL, abonos_df = abonos)
saldo <- function(d) d$`Saldo vencido`[d$Documento == "5001"][1]
# Lo que bancos_confirmados guarda al confirmar una fila de la Agenda (AP).
confirmar <- function(filas) .normalize(data.frame(
  confirmacion_id = "c1", agenda_item_id = filas$id,
  empresa = filas$Empresa, parte = filas$Parte, documento = filas$Documento, codigo = filas$Codigo,
  importe = filas$Importe, moneda = filas$Moneda, tipo = "pago", eliminado = FALSE,
  confirmado_at = Sys.time(), fecha_factura = filas$fecha_factura, stringsAsFactors = FALSE),
  .schema_bancos_confirmados)

# ── Paso 1: abono de 40,000 confirmado en HopDesk; el ERP todavía no lo tiene ─
d1 <- libro(100000, abono(40000))
cat(sprintf("  paso 1: ERP 100,000 + abono activo 40,000 -> HopDesk muestra %s\n", format(saldo(d1), big.mark = ",")))
ok("1 antes de que el ERP registre el pago, HopDesk muestra 60,000", isTRUE(all.equal(saldo(d1), 60000)))

# ── Paso 2: contabilidad registra ese mismo pago en el ERP (saldo 60,000) ────
d2 <- libro(60000, abono(40000))
cat(sprintf("  paso 2: ERP 60,000 + el mismo abono, aún activo -> HopDesk muestra %s\n", format(saldo(d2), big.mark = ",")))
ok("2 cuando el ERP ya absorbió el abono, HopDesk sigue mostrando 60,000 (no lo resta dos veces)",
   isTRUE(all.equal(saldo(d2), 60000)))

# ── Paso 3: tesorería manda "el resto" que ve y lo confirma ──────────────────
fila <- d2[d2$Documento == "5001", , drop = FALSE]
fila$confirmed <- FALSE
ag <- agenda_filas_factura(fila, "tester", ledger = "AP", importe = saldo(d2))
conf <- confirmar(ag)
cerrada <- compute_confirmed_flags(fila, "AP", conf, NULL)$confirmed %in% TRUE
saldo_erp_despues <- 60000 - ag$Importe[1]   # cuando el ERP registre también este pago
cat(sprintf("  paso 3: «el resto» mandado = %s; la factura queda %s; el ERP seguiría debiendo %s\n",
            format(ag$Importe[1], big.mark = ","), if (cerrada) "PAGADA y bloqueada" else "abierta",
            format(saldo_erp_despues, big.mark = ",")))
ok("3 nunca queda pagada y bloqueada mientras el ERP sigue debiendo",
   !(cerrada && saldo_erp_despues > 0))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
