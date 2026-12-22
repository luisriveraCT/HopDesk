# =============================================================================
# tests/test_agenda_parcialidad.R
# La Agenda por parcialidad (Coordinador, 2026-12-21, sobre 43975ecc). An
# invoice in installments is one Documento and posting date with several due
# dates; 43975ecc keyed the Calendar's moves on the installment. The Agenda
# and its confirmation still took the invoice as one, so one installment
# dragged its siblings:
#   - Vencidos/Buscar sent with upsert_pagar_hoy() keyed (ledger, Empresa,
#     Moneda, Documento): sending the 01-17 installment took the 12-17 one
#     out of the Agenda;
#   - the day joined its keys to the ledger by Importe: two installments of
#     the same amount, one ＋, two rows; and the rebase kept one of them;
#   - moving one installment moved every Agenda row of its invoice
#     (.sync_staged);
#   - confirming one closed the invoice (compute_confirmed_flags), so the
#     other installment left the Calendar unpaid, and the Agenda refused it.
# Now each carries `parcialidad` (.parcialidad_filas()):
#   1  upsert_pagar_hoy(): a row with it replaces only its installment's row;
#   2  agenda_filas_factura() copies it (Date or a payload's string);
#      rebase_pagar_hoy() keeps two installments of the same amount;
#   3  compute_confirmed_flags(): a confirmation with it closes that
#      installment only (by the row's parcialidad, else its original due
#      date); without it, the invoice, as before;
#   4  agenda_filas_factura() refuses only the confirmed installment;
#   5  .sync_staged() moves only the key's installment's Agenda row;
#   6  the writers carry it: both confirmations (AP and AR), the day's ＋,
#      Vencidos/Buscar; the schemas keep it.
# Run from project root:  Rscript --vanilla tests/test_agenda_parcialidad.R
# =============================================================================
cat("=== test_agenda_parcialidad ===\n\n")
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
SAP_B1_ERP_TYPE <- "sap_b1_service_layer"
source("R/monedas.R"); source("R/empresas_identidad.R"); source("R/data_pipeline.R")
cargar <- function(archivo, nombres)
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      eval(e, globalenv())
cargar("R/persistence.R", c("upsert_pagar_hoy", ".agenda_parcialidad", "agenda_filas_factura", "rebase_pagar_hoy",
                            ".ph_clave", ".ph_firma", ".schema_pagar_hoy", ".normalize", "is_erp_sourced",
                            "confirmaciones_vigentes"))
cargar("R/bancos_persistence.R", ".schema_bancos_confirmados")
cargar("R/ledger_module.R", ".sync_staged")
if (!exists("is_erp_sourced")) is_erp_sourced <- function(x) !is.na(x) & x != "manual" & x != "provision"
if (!exists("confirmaciones_vigentes")) confirmaciones_vigentes <- function(x) x
leer <- function(f) gsub("\r", "", paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n"))

F  <- as.Date("2026-11-30")
P1 <- as.Date("2026-12-17"); P2 <- as.Date("2027-01-17")
# The ledger: 7001 in two installments of the same amount; 7002 one invoice.
libro <- data.frame(ledger = "AP", Empresa = "NR", Moneda = "MXN", Documento = c("7001", "7001", "7002"),
                    Parte = "Prov", Codigo = "P1", Importe = 500, FechaEff = c(P1, P2, P1),
                    FechaVenc_Original = c(P1, P2, P1), `Fecha de contabilización` = F,
                    source = SAP_B1_ERP_TYPE, check.names = FALSE, stringsAsFactors = FALSE)
libro$parcialidad <- .parcialidad_filas(libro)
fila <- function(doc, parc = NA, importe = 500, id = paste0("id-", doc, "-", format(parc)), fecha = parc)
  tibble(id = id, ledger = "AP", Empresa = "NR", Moneda = "MXN", Documento = doc, Parte = "Prov",
         Codigo = "P1", tipo_item = "factura", Importe = importe, FechaVenc = as.Date(fecha), staged_by = "t",
         staged_at = as.POSIXct("2026-12-21", tz = "UTC"), status = "pending", source = SAP_B1_ERP_TYPE,
         fecha_factura = F, parcialidad = as.Date(parc))

# ── 1. upsert_pagar_hoy ─────────────────────────────────────────────────────
ag <- upsert_pagar_hoy(fila("7001", P1)[0, ], fila("7001", P1))
ag <- upsert_pagar_hoy(ag, fila("7001", P2))
ok("1a Vencidos/Buscar (key ledger·Empresa·Moneda·Documento): sending the second installment keeps the first",
   nrow(ag) == 2L && setequal(ag$parcialidad, c(P1, P2)))
ag2 <- upsert_pagar_hoy(ag, fila("7001", P1, id = "otra"))
ok("1b sending the first again replaces its row only", nrow(ag2) == 2L && "otra" %in% ag2$id && "id-7001-2027-01-17" %in% ag2$id)
ag3 <- upsert_pagar_hoy(ag, fila("7001", NA))
ok("1c a row of the whole invoice (no parcialidad) replaces every row of it, as before",
   nrow(ag3) == 1L && is.na(ag3$parcialidad))
dia <- upsert_pagar_hoy(fila("7001", P1)[0, ], bind_rows(fila("7001", P1), fila("7001", P2)),
                        keys = c("ledger", "Empresa", "Moneda", "Documento", "Importe"))
dia <- upsert_pagar_hoy(dia, fila("7001", P2, id = "otra"), keys = c("ledger", "Empresa", "Moneda", "Documento", "Importe"))
ok("1d the day's key (with Importe): two installments of the same amount stay two", nrow(dia) == 2L && "otra" %in% dia$id)
viejo <- fila("7002")[, setdiff(names(fila("7002")), "parcialidad")]
ok("1e an Agenda without the column and rows without it: exactly as before",
   identical(upsert_pagar_hoy(viejo, viejo), dplyr::bind_rows(dplyr::anti_join(viejo, viejo, by = c("ledger", "Empresa", "Moneda", "Documento")), viejo)))
ok("1f keys = \"id\" (an edit by id): unchanged",
   nrow(upsert_pagar_hoy(ag, fila("7001", P1, id = "id-7001-2026-12-17"), keys = "id")) == 2L)
ok("1g a payload's string (\"2027-01-17\", \"\") reads as a date or NA",
   identical(.agenda_parcialidad(c("2027-01-17", "", NA)), as.Date(c("2027-01-17", NA, NA))))

# ── 2. agenda_filas_factura and the rebase ──────────────────────────────────
a <- agenda_filas_factura(libro[2, ], "t")
ok("2a agenda_filas_factura() copies the row's installment", nrow(a) == 1L && identical(a$parcialidad, P2))
s <- libro[1, ]; s$parcialidad <- "2026-12-17"
ok("2b ...also from a payload's string", identical(agenda_filas_factura(s, "t")$parcialidad, P1))
ok("2c an invoice of one due date: NA", is.na(agenda_filas_factura(libro[3, ], "t")$parcialidad))
ok("2d rows without the column (Intercompany, the Mapa IC): NA, as before",
   is.na(agenda_filas_factura(libro[3, setdiff(names(libro), "parcialidad")], "t")$parcialidad))
base <- fila("7002", importe = 9)
mia  <- bind_rows(base, fila("7001", P1)); otra <- bind_rows(base, fila("7001", P2, id = "de-otra-sesion"))
r <- rebase_pagar_hoy(mia, base, otra)
ok("2e two sessions each sending one installment of the same amount: the rebase keeps both",
   nrow(r) == 3L && setequal(r$parcialidad[r$Documento == "7001"], c(P1, P2)))
ok("2f ...and still keeps one row when both send the SAME installment",
   nrow(rebase_pagar_hoy(mia, base, bind_rows(base, fila("7001", P1, id = "x")))) == 2L)

# ── 3. compute_confirmed_flags ──────────────────────────────────────────────
conf <- function(parc = NA) tibble(empresa = "NR", documento = "7001", moneda = "MXN", importe = 500, tipo = "pago",
                                   fecha_factura = F, parcialidad = as.Date(parc), eliminado = FALSE)
cf <- function(d, c) compute_confirmed_flags(d, "AP", c, NULL)$confirmed
ok("3a confirming the first installment closes it, not the second", identical(cf(libro, conf(P1)), c(TRUE, FALSE, FALSE)))
ok("3b the second, the second", identical(cf(libro, conf(P2)), c(FALSE, TRUE, FALSE)))
ok("3c a confirmation without parcialidad (all written before) closes the invoice, as before",
   identical(cf(libro, conf(NA)), c(TRUE, TRUE, FALSE)))
ok("3d rows without the parcialidad column (Flujo, Interco, Reporte: build_ledger_df()): by their original due date",
   identical(cf(libro[, setdiff(names(libro), "parcialidad")], conf(P2)), c(FALSE, TRUE, FALSE)))
ok("3e one row of the other installment alone (a day, a Monday's list): not closed",
   identical(cf(libro[2, ], conf(P1)), FALSE))
ok("3f a confirmations table without the column: as before",
   identical(cf(libro, conf(P1)[, setdiff(names(conf()), "parcialidad")]), c(TRUE, TRUE, FALSE)))

# ── 4. The Agenda refuses only the confirmed installment ────────────────────
r2 <- agenda_filas_factura(libro[2, ], "t", confirmaciones = conf(P1))
r1 <- agenda_filas_factura(libro[1, ], "t", confirmaciones = conf(P1))
ok("4a with the first installment confirmed, the second can still be sent", nrow(r2) == 1L && !length(attr(r2, "rechazadas")))
ok("4b the first is refused", nrow(r1) == 0L && identical(attr(r1, "rechazadas"), "7001"))

# ── 5. .sync_staged: moving one installment moves its Agenda row only ───────
AG <- bind_rows(fila("7001", P1), fila("7001", P2), fila("7002", NA, fecha = P1))
guardado <- NULL
safe_load_pagar_hoy <- function(...) AG
save_pagar_hoy_with_retry <- function(df, ...) { guardado <<- df; list(ok = TRUE) }
rv <- function(x) if (missing(x)) AG else invisible(NULL)
llave <- data.frame(Empresa = "NR", Moneda = "MXN", Documento = "7001", fecha_factura = F, parcialidad = P2,
                    stringsAsFactors = FALSE)
.sync_staged(llave, "AP", rv, new_date = as.Date("2027-02-28"), facturas = NULL)
ok("5a moving the 01-17 installment moves its Agenda row only",
   identical(guardado$FechaVenc[guardado$Documento == "7001"], as.Date(c(P1, "2027-02-28"))))
guardado <- NULL
.sync_staged(llave[, setdiff(names(llave), "parcialidad")], "AP", rv, new_date = as.Date("2027-02-28"), facturas = NULL)
ok("5b a key without parcialidad (a move of the whole invoice): every row of it, as before",
   identical(guardado$FechaVenc[guardado$Documento == "7001"], as.Date(c("2027-02-28", "2027-02-28"))))
guardado <- NULL
AG$parcialidad[1] <- NA
.sync_staged(llave, "AP", rv, new_date = as.Date("2027-03-31"), facturas = NULL)
ok("5c an Agenda row sent before (no parcialidad) still moves with it",
   identical(guardado$FechaVenc[guardado$Documento == "7001"], as.Date(c("2027-03-31", "2027-03-31"))))

# ── 6. The writers carry it ─────────────────────────────────────────────────
ok("6a pagar_hoy and the confirmations keep it as a date",
   inherits(.schema_pagar_hoy()$parcialidad, "Date") && inherits(.schema_bancos_confirmados()$parcialidad, "Date"))
ph <- leer("R/pagar_hoy_module.R")
ok("6b both confirmations (AP, AR) copy the Agenda row's installment",
   lengths(regmatches(ph, gregexpr("parcialidad     = as.Date(factura_rows$parcialidad[i] %||% NA)", ph, fixed = TRUE))) == 2L)
lm <- leer("R/ledger_module.R")
ok("6c the day's ＋ joins its keys on the installment and keeps the column",
   grepl('new_rows <- merge(keys[, por, drop = FALSE], detail_lu, by = por)', lm, fixed = TRUE) &&
   grepl('por <- c("Empresa","Moneda","Documento","Importe","parcialidad")', lm, fixed = TRUE) &&
   grepl('"fecha_factura", "parcialidad"), drop = FALSE]', lm, fixed = TRUE) &&
   grepl('"Importe","FechaEff","parcialidad"), names(df_now))', lm, fixed = TRUE))
sm <- leer("R/search_module.R")
ok("6d Vencidos/Buscar send it to agenda_filas_factura()",
   grepl("libro$parcialidad <- keys$parcialidad %||% rep(NA_character_, nrow(keys))", sm, fixed = TRUE))

# Found by the Chrome case agenda_parcialidad (2026-12-21): the day's two
# fixed column lists dropped `parcialidad`, so in the real app dia_llaves()
# never had it and moving one installment moved the whole invoice.
lml <- strsplit(lm, "\n", fixed = TRUE)[[1]]
listas <- vapply(grep("keep <- intersect(", lml, fixed = TRUE), function(k) paste(lml[k:min(k + 10L, length(lml))], collapse = " "), "")
listas <- listas[grepl('"FechaVenc_Original"', listas, fixed = TRUE)]
ok("6e every fixed column list of ledger_module.R that keeps FechaVenc_Original keeps parcialidad (the day's detail)",
   length(listas) >= 2L && all(grepl('"parcialidad"', listas, fixed = TRUE)))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
