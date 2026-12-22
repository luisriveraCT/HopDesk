# =============================================================================
# tests/test_parcialidades_mudanza.R
# Parcialidades (found by E3, 2026-12-21): an invoice paid in installments is
# one Documento and posting date with several due dates (dedupe_invoices()
# keeps them apart by FechaVenc_Original). A move was keyed on the invoice
# (ledger, Empresa, Moneda, Documento, fecha_factura), so moving ONE
# installment moved all of them. Now:
#   1  .parcialidad_filas(): a row's installment is its FechaVenc_Original
#      only when its invoice has more than one; NA for an invoice of one due
#      date (its move keeps holding when the ERP changes that date), a
#      provision, a row without the posting date;
#   2  mudanza_por_factura(): a move with parcialidad reaches only its
#      installment, and wins over the whole invoice's row; a move without it
#      (all the rows written before) reaches the whole invoice, as before;
#   3  mudanzas_mover() / upsert_moves(): one row per installment; a move of
#      the whole invoice replaces its installments' rows;
#   4  mudanzas_restaurar(): an installment's key removes its row and the
#      whole invoice's, never a sibling's; a key without it, every row;
#   5  the writers carry it: build_ledger_df() puts it on each row,
#      dia_llaves() and facturas_payload() pass it, the Day's, Buscar's and
#      the SAP edit's moves write it, Restaurar sends it; moves.rds keeps it.
# Run from project root:  Rscript --vanilla tests/test_parcialidades_mudanza.R
# =============================================================================
cat("=== test_parcialidades_mudanza ===\n\n")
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
cargar("R/persistence.R", c("upsert_moves", ".schema_moves", ".normalize"))
cargar("R/dia_module.R", c("dia_ids", "dia_llaves"))
cargar("R/vencidos_module.R", "facturas_payload")
leer <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")

F  <- as.Date("2026-11-30")
D1 <- as.Date("2026-12-17"); D2 <- as.Date("2027-01-17")
# 7001 in two installments; 7002 one invoice; a provision; a manual row without the posting date.
filas <- data.frame(Empresa = "NR", Moneda = "MXN",
                    Documento = c("7001", "7001", "7002", "Renta", "M-1"),
                    `Fecha de contabilización` = c(F, F, F, NA, NA),
                    FechaVenc_Original = c(D1, D2, D1, D1, D1),
                    source = c("sap", "sap", "sap", "provision", "manual"),
                    check.names = FALSE, stringsAsFactors = FALSE)
mv <- function(doc, a, parcialidad = NA, fecha_factura = F, cuando = "2026-12-01")
  tibble(ledger = "AP", Empresa = "NR", Moneda = "MXN", Documento = doc,
         fecha_factura = as.Date(fecha_factura), parcialidad = as.Date(parcialidad),
         FechaVenc_Proyectada = as.Date(a), notas = NA_character_, moved_by = "tesoreria",
         last_updated = as.POSIXct(cuando, tz = "UTC"))

# ── 1. Which rows are an installment ────────────────────────────────────────
p <- .parcialidad_filas(filas)
ok("1a the two installments of 7001 carry their due date; 7002, the provision and the manual row none",
   identical(p, as.Date(c(D1, D2, NA, NA, NA))))
dup <- filas[c(1, 1, 3), ]
ok("1b the same row twice (one due date) is not an installment",
   all(is.na(.parcialidad_filas(dup))))
ok("1c without FechaVenc_Original or the posting date: none",
   all(is.na(.parcialidad_filas(filas[, c("Empresa", "Moneda", "Documento")]))) &&
   all(is.na(.parcialidad_filas(filas[, setdiff(names(filas), "Fecha de contabilización")]))))
otra_emp <- filas[1:2, ]; otra_emp$Empresa <- c("NR", "NCS")
ok("1d the same number in two companies is two invoices of one due date each",
   all(is.na(.parcialidad_filas(otra_emp))))
prov <- filas[c(4, 4), ]; prov$`Fecha de contabilización` <- F; prov$FechaVenc_Original <- c(D1, D2)
ok("1e two provisions of one name (a recurring liability) are no installments: they move by id",
   all(is.na(.parcialidad_filas(prov))) && identical(.parcialidad_filas(within(prov, source <- "sap")), c(D1, D2)))

# ── 2. The reader ───────────────────────────────────────────────────────────
fv <- function(moves) mudanza_por_factura(filas, moves, "AP")$FechaVenc_Proyectada
ok("2a E3's case: moving the 12-17 installment moves that one only",
   identical(fv(mv("7001", "2027-01-31", parcialidad = D1)), as.Date(c("2027-01-31", NA, NA, NA, NA))))
ok("2b the other installment, the other only",
   identical(fv(mv("7001", "2027-02-28", parcialidad = D2)), as.Date(c(NA, "2027-02-28", NA, NA, NA))))
ok("2c a move without parcialidad (every row written before) reaches the whole invoice, as before",
   identical(fv(mv("7001", "2027-01-31")), as.Date(c("2027-01-31", "2027-01-31", NA, NA, NA))))
ambas <- bind_rows(mv("7001", "2027-03-31", cuando = "2026-12-05"),
                   mv("7001", "2027-01-05", parcialidad = D1, cuando = "2026-12-01"))
ok("2d an installment's row wins over the whole invoice's (even a later date); the sibling keeps the whole one",
   identical(fv(ambas), as.Date(c("2027-01-05", "2027-03-31", NA, NA, NA))))
ok("2e a parcialidad no row has (the ERP changed it) reaches nobody, and no other invoice",
   all(is.na(fv(mv("7001", "2027-01-31", parcialidad = as.Date("2026-12-20"))))))
erp <- filas; erp$FechaVenc_Original[3] <- as.Date("2026-12-24")
ok("2f an invoice of one due date: its move (no parcialidad) holds when the ERP changes that date",
   identical(mudanza_por_factura(erp, mv("7002", "2027-01-31"), "AP")$FechaVenc_Proyectada[3], as.Date("2027-01-31")))
sin_col <- mv("7001", "2027-01-31") |> select(-parcialidad)
ok("2g a moves table without the column (moves.rds before): as before",
   identical(fv(sin_col), as.Date(c("2027-01-31", "2027-01-31", NA, NA, NA))))
ok("2h the policy date stays per invoice (politica_por_factura has no parcialidad)",
   identical(politica_por_factura(filas, tibble(ledger = "AP", Empresa = "NR", Moneda = "MXN", Documento = "7001",
                                                fecha_factura = F, parcialidad = D1, FechaVenc_Politica = as.Date("2027-02-01")), "AP"),
             as.Date(c("2027-02-01", "2027-02-01", NA, NA, NA))))

# ── 3. Writing ──────────────────────────────────────────────────────────────
db <- mudanzas_mover(mv("7001", "2027-01-31")[0, ], mv("7001", "2027-01-31", parcialidad = D1))
db <- mudanzas_mover(db, mv("7001", "2027-02-28", parcialidad = D2))
ok("3a moving each installment: two rows, each one reaches its own",
   nrow(db) == 2L && identical(fv(db), as.Date(c("2027-01-31", "2027-02-28", NA, NA, NA))))
db <- mudanzas_mover(db, mv("7001", "2027-01-10", parcialidad = D1))
ok("3b moving the first again replaces its row only",
   nrow(db) == 2L && identical(fv(db), as.Date(c("2027-01-10", "2027-02-28", NA, NA, NA))))
db2 <- mudanzas_mover(db, mv("7001", "2027-04-30"))
ok("3c a move of the whole invoice replaces its installments' rows",
   nrow(db2) == 1L && is.na(db2$parcialidad) && identical(fv(db2), as.Date(c("2027-04-30", "2027-04-30", NA, NA, NA))))
vieja <- mudanzas_mover(mv("7001", "2027-03-31"), mv("7001", "2027-01-05", parcialidad = D1))
ok("3d over an old whole-invoice row, an installment's move adds its row (the sibling keeps the old one)",
   nrow(vieja) == 2L && identical(fv(vieja), as.Date(c("2027-01-05", "2027-03-31", NA, NA, NA))))
otra <- mudanzas_mover(db, mv("7002", "2027-05-31"))
ok("3e another invoice's move leaves the installments alone",
   nrow(otra) == 3L && identical(fv(otra), as.Date(c("2027-01-10", "2027-02-28", "2027-05-31", NA, NA))))

# ── 4. Restoring ────────────────────────────────────────────────────────────
llave <- function(doc, parcialidad = NA)
  tibble(ledger = "AP", Empresa = "NR", Moneda = "MXN", Documento = doc, fecha_factura = F,
         parcialidad = as.Date(parcialidad))
r <- mudanzas_restaurar(db, llave("7001", D1))
ok("4a restoring the first installment leaves the second's row",
   nrow(r) == 1L && identical(fv(r), as.Date(c(NA, "2027-02-28", NA, NA, NA))))
r <- mudanzas_restaurar(vieja, llave("7001", D1))
ok("4b and the whole invoice's old row (else the installment would stay moved)",
   !nrow(r))
r <- mudanzas_restaurar(db, llave("7001"))
ok("4c a key without parcialidad removes every row of the invoice", !nrow(r))
r <- mudanzas_restaurar(db, llave("7001") |> select(-parcialidad))
ok("4d keys without the column (as before): every row of the invoice", !nrow(r))
r <- mudanzas_restaurar(otra, llave("7001", D2))
ok("4e another invoice's row stays", nrow(r) == 2L && "7002" %in% r$Documento)

# ── 5. The writers carry it ─────────────────────────────────────────────────
dp <- leer("R/data_pipeline.R")
lm0 <- gsub("\r", "", leer("R/ledger_module.R"))
pos <- function(x) regexpr(x, lm0, fixed = TRUE)
ok("5a the Calendar's rows carry .parcialidad_filas(): df_with_moves(), before its fast path",
   pos("df_with_moves <- reactive({") > 0 &&
   pos("df$parcialidad <- .parcialidad_filas(df)") > pos("df_with_moves <- reactive({") &&
   pos("if (!n_mv && !n_pm) return(df)") > pos("df$parcialidad <- .parcialidad_filas(df)"))
ok("5b mudanza_por_factura() reads the installment",
   grepl('fila_por_factura(df, moves_df, ledger, "FechaVenc_Proyectada", solo_unica = TRUE, parcialidad = TRUE)', dp, fixed = TRUE))
det <- filas[1:2, ]; det$Importe <- c(500, 500); det$Parte <- "Prov"; det$parcialidad <- p[1:2]
ll <- dia_llaves(det, dia_ids(det))
ok("5c dia_llaves() passes each installment's parcialidad (two of the same amount, the same day)",
   nrow(ll) == 2L && identical(sort(as.Date(ll$parcialidad)), c(D1, D2)))
det$.id_tabla <- c("a", "b"); det$Ledger <- "AP"; det$Fecha <- det$FechaVenc_Original
pl <- facturas_payload(det, "b")
ok("5d facturas_payload() (Vencidos, Buscar) sends it", identical(pl[[1]]$parcialidad, "2027-01-17"))
ok("5e facturas_payload() without the column sends \"\"",
   identical(facturas_payload(det[, setdiff(names(det), "parcialidad")], "a")[[1]]$parcialidad, ""))
sm <- leer("R/search_module.R")
ok("5f Buscar's keys read it from the payload",
   grepl('parcialidad   = vapply(rows, function(r) as.character(r[["parcialidad"]] %||% ""), character(1))', sm, fixed = TRUE))
ok("5g Buscar's move and restore write it",
   lengths(regmatches(sm, gregexpr("parcialidad\\s*= \\.fecha_factura_de_llaves\\(\\.data\\$parcialidad\\)", sm))) == 2L)
lm <- leer("R/ledger_module.R")
ok("5h the SAP edit's move writes its row's installment",
   grepl('parcialidad          = as.Date(row[["parcialidad"]] %||% NA_character_)', lm, fixed = TRUE))
sch <- .schema_moves()
ok("5i moves.rds keeps it as a date", inherits(sch$parcialidad, "Date") &&
   inherits(.normalize(data.frame(ledger = "AP", parcialidad = "2026-12-17"), .schema_moves)$parcialidad, "Date"))
nuevas <- ll |> mutate(ledger = "AP", FechaVenc_Proyectada = as.Date("2027-03-01"),
                       moved_by = "t", last_updated = Sys.time())
ok("5j the Day's move (.apply_move: the keys plus the date) writes one row per installment",
   nrow(mudanzas_mover(mv("7001", "2027-01-31")[0, ], nuevas[1, ])) == 1L &&
   identical(fv(mudanzas_mover(mv("7001", "2027-01-31")[0, ], nuevas[ll$parcialidad %in% D2, ])),
             as.Date(c(NA, "2027-03-01", NA, NA, NA))))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
