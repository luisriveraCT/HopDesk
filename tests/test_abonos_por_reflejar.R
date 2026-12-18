# =============================================================================
# tests/test_abonos_por_reflejar.R
# Abonos etapa 1 (H1 y H3; hopdesk_coord tareas/ABONOS_etapa1_paso0.md): a
# partial payment weighs only while the ERP has not recorded it.
# abonos_por_reflejar() (R/data_pipeline.R) is the one rule; build_ledger_df(),
# the Abono parcial modal (abono_facturas()) and Intercompany use it. Every
# abono keeps saldo_erp_ref (what the ERP owed when it was sent / confirmed):
# what the ERP dropped since the oldest active abono counts as recorded.
# Runs in memory over the real functions; no S3.
# Mutants: ABONOS_DP=<a mutated copy of R/data_pipeline.R> (see the end of the
# paso 0): reference ignored, newest reference instead of the oldest, and
# fecha_factura out of the key each make some case fail.
#
# Run from project root:  Rscript tests/test_abonos_por_reflejar.R
# =============================================================================
cat("=== test_abonos_por_reflejar ===\n\n")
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
source(Sys.getenv("ABONOS_DP", "R/data_pipeline.R"))
cargar("R/persistence.R", c("active_abonos_summary", ".normalize", ".schema_abonos", ".schema_pagar_hoy"))
cargar("R/staging_browse_module.R", "abono_facturas")
cargar("R/pagar_hoy_module.R", ".ph_abono_saldo_ref")
igual <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b)))

FC <- "Fecha de contabilización"
F26 <- as.Date("2026-11-02")
# AP invoices of the ERP: Documento, saldo (DocTotal - PaidToDate), posting date.
erp <- function(doc = "5001", saldo = 100000, fecha = F26) {
  d <- tibble::tibble(Documento = doc, Empresa = "NCS", Parte = "Proveedor A", Moneda = "MXN",
                      `Saldo vencido` = saldo, `Fecha de contabilización` = as.Date(fecha),
                      `Fecha de vencimiento` = as.Date(fecha) + 30)
  d
}
ab <- function(importe, ref = NA_real_, fecha_factura = F26, fecha_abono = "2026-12-01", doc = "5001", id = "a1")
  .normalize(tibble::tibble(id = id, ledger = "AP", Empresa = "NCS", Moneda = "MXN", Documento = doc,
                            Parte = "Proveedor A", importe = importe, fecha_abono = as.Date(fecha_abono),
                            notas = "", created_by = "t", created_at = Sys.time(), status = "active",
                            fecha_factura = as.Date(fecha_factura), saldo_erp_ref = ref), .schema_abonos)
muestra <- function(raw, abonos) {
  d <- build_ledger_df(raw, "AP", NULL, moves_df = NULL, abonos_df = abonos)
  d$`Saldo vencido`[order(as.Date(d[[FC]]))]
}

# ── 1. The ERP records the abono: all, half, nothing ────────────────────────
cat("-- 1. el ERP registra el abono --\n")
a40 <- ab(40000, ref = 100000)
ok("1a nada registrado: ERP 100,000 -> 60,000", igual(muestra(erp(saldo = 100000), a40), 60000))
ok("1b la mitad registrada: ERP 80,000 -> 60,000", igual(muestra(erp(saldo = 80000), a40), 60000))
ok("1c todo registrado: ERP 60,000 -> 60,000 (no lo resta dos veces)", igual(muestra(erp(saldo = 60000), a40), 60000))

# ── 2. Two abonos; the second sent after the ERP recorded the first ─────────
cat("-- 2. dos abonos --\n")
dos <- dplyr::bind_rows(ab(40000, ref = 100000, fecha_abono = "2026-12-01", id = "a1"),
                        ab(30000, ref = 60000,  fecha_abono = "2026-12-05", id = "a2"))
ok("2a el ERP registró solo el primero: ERP 60,000 -> 30,000", igual(muestra(erp(saldo = 60000), dos), 30000))
ok("2b el ERP registró los dos: ERP 30,000 -> 30,000", igual(muestra(erp(saldo = 30000), dos), 30000))

# ── 3. The ERP drops for another reason (a credit note) ─────────────────────
cat("-- 3. nota de crédito --\n")
v <- muestra(erp(saldo = 50000), a40)   # ERP 100,000 -> 50,000 by a credit note; the abono not recorded yet
ok("3a la baja se toma primero como abono: muestra 50,000 (de más, nunca de menos)", igual(v, 50000))
ok("3b nunca por debajo de saldo - abonos (10,000) ni de 0", v >= 10000 && v >= 0)

# ── 4. The ERP reverses a payment: the abono weighs again ───────────────────
cat("-- 4. pago revertido --\n")
ok("4 el ERP vuelve a 100,000 -> 60,000 otra vez", igual(muestra(erp(saldo = 100000), a40), 60000))

# ── 5. An abono without reference weighs in full, as before ─────────────────
cat("-- 5. sin referencia --\n")
sin <- ab(40000, ref = NA_real_)
ok("5a sin saldo_erp_ref pesa completo: ERP 100,000 -> 60,000", igual(muestra(erp(saldo = 100000), sin), 60000))
ok("5b sin saldo_erp_ref pesa completo aunque el ERP haya bajado: ERP 60,000 -> 20,000",
   igual(muestra(erp(saldo = 60000), sin), 20000))
mix <- dplyr::bind_rows(ab(10000, ref = NA_real_, id = "v1"), ab(40000, ref = 100000, id = "n1"))
ok("5c uno viejo sin referencia y uno nuevo registrado: ERP 60,000 -> 50,000",
   igual(muestra(erp(saldo = 60000), mix), 50000))

# ── 6. Identity: a reused DocNum does not inherit (H3) ──────────────────────
cat("-- 6. número reutilizado --\n")
dos_fact <- dplyr::bind_rows(erp(doc = "1001", saldo = 100, fecha = "2025-03-01"),
                             erp(doc = "1001", saldo = 200, fecha = "2026-10-01"))
ok("6a con fecha_factura solo pesa en su factura (2025)",
   identical(muestra(dos_fact, ab(30, ref = 100, fecha_factura = "2025-03-01", doc = "1001")), c(70, 200)))
ok("6b sin fecha_factura y con dos facturas del documento: no pesa en ninguna",
   identical(muestra(dos_fact, ab(30, fecha_factura = NA, doc = "1001")), c(100, 200)))
ok("6c sin fecha_factura y una sola factura del documento: pesa, como antes",
   igual(muestra(erp(), ab(40000, fecha_factura = NA)), 60000))

# ── 7. The modal and Intercompany use the same rule ─────────────────────────
cat("-- 7. el modal e Intercompany --\n")
f <- abono_facturas(erp(saldo = 60000), a40, "AP", desde = as.Date("2026-01-01"), hasta = as.Date("2027-12-31"))
ok("7a el modal ofrece el mismo saldo que build_ledger_df (60,000)", igual(f$Saldo, 60000))
ok("7b la fila lleva el saldo del ERP y la fecha de la factura a la Agenda",
   igual(f$SaldoERP, 60000) && identical(f$FechaFactura, F26))
ic <- paste(deparse(parse("R/interco_module.R", keep.source = FALSE)), collapse = "\n")
ok("7c Intercompany resta con abonos_por_reflejar() y ya no con su propia suma",
   grepl("abonos_por_reflejar(", ic, fixed = TRUE) && !grepl("active_abonos_summary(", ic, fixed = TRUE))
ok("7d el esquema de la Agenda y el de abonos tienen saldo_erp_ref y fecha_factura",
   all(c("saldo_erp_ref", "fecha_factura") %in% names(.schema_abonos())) &&
     all(c("saldo_erp_ref", "fecha_factura") %in% names(.schema_pagar_hoy())))

# ── 8. Confirming: the larger of the sent reference and the ERP's balance now ─
cat("-- 8. al confirmar --\n")
fila <- .normalize(tibble::tibble(id = "g1", ledger = "AP", Empresa = "NCS", Moneda = "MXN", Documento = "5001",
                                  tipo_item = "abono", Importe = 40000, status = "pending",
                                  fecha_factura = F26, saldo_erp_ref = 100000), .schema_pagar_hoy)
sh <- function(saldo) list(sap_data = function() list(AP = erp(saldo = saldo)))
ok("8a el ERP ya registró el pago antes de confirmar: se queda la referencia del envío (100,000)",
   igual(.ph_abono_saldo_ref(sh(60000), fila, "AP"), 100000))
ok("8b el ERP subió entre el envío y la confirmación: se toma la de ahora (120,000)",
   igual(.ph_abono_saldo_ref(sh(120000), fila, "AP"), 120000))
fila_sin <- fila; fila_sin$saldo_erp_ref <- NA_real_
ok("8c sin referencia del envío: la de ahora", igual(.ph_abono_saldo_ref(sh(90000), fila_sin, "AP"), 90000))
ok("8d sin ninguna de las dos: NA (pesa completo)",
   is.na(.ph_abono_saldo_ref(list(sap_data = function() list(AP = NULL)), fila_sin, "AP")))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
