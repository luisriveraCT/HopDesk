# =============================================================================
# tests/test_hotfix_provision_mudanza.R
# Hotfix 2026-12-21 (Luis: «la provisión que muevo del 17 al 21 sigue en el 17
# en el Calendario; al abrirla dice 21»). In prod, networks: 313 future
# provisions were drawn in the past (2026-08-29, 2026-09-25, 2027-01-31).
# Cause: the Calendar applied invoice_moves to provisions by (Empresa, Moneda,
# Documento); a provision has no posting date and its Documento is often its
# name, shared by every occurrence of a recurring liability, so ONE undated
# move (fecha_factura NA) reached every provision of that name -- and won over
# the provision's own date. Since T52b the test enshrined it ("a provision
# takes the move of its document"). Now:
#   1  mudanza_por_factura() and politica_por_factura() give a provision row
#      nothing; a manual row and an invoice keep theirs;
#   2  pasivos_provisions_as_ledger_rows(): its own date, override first;
#   3  df_prov_rows (the Calendar's provisions block) and build_ledger_df()
#      (Flujo, Exportar) draw each provision on its own date with an undated
#      move of its name in invoice_moves -- the prod case;
#   4  pasivos_mover_provisiones(): moves ONE provision by id (both date
#      fields), not the others of its name, not a converted one; nothing in
#      invoice_moves; S3 as it is now (another session's row survives); a
#      failed write stop()s;
#   5  the Day's and Buscar's «Mover» send provisions there, never to
#      invoice_moves; Buscar's «Restaurar» skips them.
# Run from project root:  Rscript --vanilla tests/test_hotfix_provision_mudanza.R
# =============================================================================
cat("=== test_hotfix_provision_mudanza ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
SAP_B1_ERP_TYPE <- "sap_b1_service_layer"
source("R/monedas.R"); source("R/empresas_identidad.R"); source("R/data_pipeline.R")
source("R/pasivos_schemas.R")
for (e in parse("R/pasivos_engine.R", keep.source = FALSE, encoding = "UTF-8")) eval(e, globalenv())
source("R/pasivos_calendar_glue.R")

mv <- function(doc, fecha, fecha_factura = NA, empresa = "NCS")
  tibble(ledger = "AP", Empresa = empresa, Moneda = "MXN", Documento = doc,
         fecha_factura = as.Date(fecha_factura), FechaVenc_Proyectada = as.Date(fecha),
         notas = "movida", moved_by = "tesoreria", last_updated = as.POSIXct("2026-08-25", tz = "UTC"))
# The prod case: «Fondo de ahorro patrón» of NCS moved once, undated, to 2026-08-29.
MOVES <- bind_rows(mv("Fondo de ahorro patrón", "2026-08-29"), mv("Anticipo de Maniobras", "2026-12-17"))

# ── 1. The readers ──────────────────────────────────────────────────────────
filas <- data.frame(Empresa = "NCS", Moneda = "MXN",
                    Documento = c("Fondo de ahorro patrón", "Fondo de ahorro patrón", "Fondo de ahorro patrón"),
                    source = c("provision", "provision", "manual"), stringsAsFactors = FALSE)
m <- mudanza_por_factura(filas, MOVES, "AP")
ok("1a an undated move of a provision's name reaches no provision; the manual item of that name keeps it",
   identical(m$FechaVenc_Proyectada, as.Date(c(NA, NA, "2026-08-29"))) && identical(m$notas, c(NA, NA, "movida")))
pol <- tibble(ledger = "AP", Empresa = "NCS", Moneda = "MXN", Documento = "Fondo de ahorro patrón",
              fecha_factura = as.Date(NA), FechaVenc_Politica = as.Date("2026-09-01"))
ok("1b nor a policy date", identical(politica_por_factura(filas, pol, "AP"), as.Date(c(NA, NA, "2026-09-01"))))
ok("1c rows without a source column (an invoice): as before",
   identical(mudanza_por_factura(filas[, 1:3], MOVES, "AP")$FechaVenc_Proyectada, as.Date(rep("2026-08-29", 3))))

# ── 2. The provision's own date ─────────────────────────────────────────────
prov <- function(id, doc, fecha, override = NA, estado = "provisional")
  tibble(id = id, liability_id = NA_character_, empresa = "NCS", estado = estado, origin = "rule",
         documento = doc, referencia = NA_character_, parte = "X", codigo_parte = NA_character_,
         amount_pago = 100, amount_pago_override = NA_real_, moneda_pago = "MXN",
         amount_cotizado = 100, cotizado_en = "MXN", notas = NA_character_,
         fecha_calculada = as.Date(fecha), fecha_efectiva = as.Date(fecha),
         fecha_efectiva_override = as.Date(override))
P <- bind_rows(prov("p-dic", "Fondo de ahorro patrón", "2026-12-30"),
               prov("p-ene", "Fondo de ahorro patrón", "2027-01-15"),
               prov("p-ant", "Anticipo de Maniobras", "2026-12-17", override = "2026-12-21"))
pr <- pasivos_provisions_as_ledger_rows(P, NULL, ledger = "AP", fx = NULL)
ok("2 each provision on its own date, the override first (17 -> 21 is drawn on the 21)",
   identical(pr$FechaEff, as.Date(c("2026-12-30", "2027-01-15", "2026-12-21"))))

# ── 3. The Calendar's provisions block and build_ledger_df(), with the prod moves ─
buscar <- function(e, nombre) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(nombre))) return(e[[3]][[2]])
  if (is.call(e) || is.expression(e)) for (x in as.list(e)) { r <- buscar(x, nombre); if (!is.null(r)) return(r) }
  NULL
}
cuerpo <- NULL
for (e in parse("R/ledger_module.R", keep.source = FALSE)) { cuerpo <- buscar(e, "df_prov_rows"); if (!is.null(cuerpo)) break }
env <- new.env(parent = globalenv()); env$ledger <- "AP"
env$shared <- list(pasivos_provisions_db = function() P, pasivos_liabilities_db = function() NULL,
                   company_map = function() NULL, moves_db = function() MOVES)
d <- eval(cuerpo, env)
ok("3a df_prov_rows: with «Fondo de ahorro patrón» moved to 2026-08-29 in invoice_moves, December and January stay",
   identical(d$FechaEff[d$provision_id == "p-dic"], as.Date("2026-12-30")) &&
   identical(d$FechaEff[d$provision_id == "p-ene"], as.Date("2027-01-15")) &&
   all(d$Movida == "Falso"))
ok("3b df_prov_rows: Luis's provision, moved 17 -> 21 with a stale undated move on the 17: drawn on the 21",
   identical(d$FechaEff[d$provision_id == "p-ant"], as.Date("2026-12-21")))
bl <- tryCatch(build_ledger_df(NULL, "AP", empresa = NULL, moves_df = MOVES, provs_df = P, liabs_df = NULL),
               error = function(e) { message("  build_ledger_df: ", conditionMessage(e)); NULL })
ok("3c build_ledger_df (Flujo, Exportar): the same dates",
   is.data.frame(bl) && identical(sort(bl$FechaEff[bl$source %in% "provision"]),
                                  as.Date(c("2026-12-21", "2026-12-30", "2027-01-15"))))

# ── 4. pasivos_mover_provisiones(): by id, on the provision ─────────────────
CID <- "networks"
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, globalenv())
cargar("R/pasivos_persistence.R", "pasivos_mover_provisiones")
# The provisions' S3 file in memory; load/save as the app's (strict; base = rebase by id).
PK <- paste0(CID, "/pasivos_provisions.rds")
load_pasivos_provisions <- function(client_id) {
  if (PK %in% .mem_falla) stop("simulated S3 timeout")
  get(PK, envir = .mem)
}
save_pasivos_provisions <- function(df, client_id, base = NULL, ...) {
  if (PK %in% .mem_falla_escritura) stop("simulated S3 write failure")
  fresco <- get(PK, envir = .mem)
  cambia <- df$id[vapply(seq_len(nrow(df)), function(i) { j <- match(df$id[i], base$id)
    is.na(j) || !identical(as.list(df[i, ]), as.list(base[j, ])) }, logical(1))]
  for (id in cambia) fresco[fresco$id == id, ] <- df[df$id == id, ]
  assign(PK, fresco, envir = .mem); fresco
}
auditoria <- list()
pasivos_log_audit <- function(...) { auditoria[[length(auditoria) + 1L]] <<- list(...); invisible(NULL) }
P4 <- bind_rows(P, prov("p-conv", "Anticipo de Maniobras", "2026-12-17", estado = "converted"))
P4$last_edited_by <- NA_character_; P4$last_edited_at <- as.POSIXct(NA)
s3_memoria_reset(); assign(PK, P4, envir = .mem)
r <- pasivos_mover_provisiones(c("p-dic", "p-conv"), "2027-01-05", "tesoreria", CID)
g <- get(PK, envir = .mem)
ok("4a one provision of a recurring name moves, by id: both date fields; its sibling and the converted one do not",
   r$n == 1L && identical(r$ids, "p-dic") &&
   identical(g$fecha_efectiva[g$id == "p-dic"], as.Date("2027-01-05")) &&
   identical(g$fecha_efectiva_override[g$id == "p-dic"], as.Date("2027-01-05")) &&
   identical(g$fecha_efectiva[g$id == "p-ene"], as.Date("2027-01-15")) &&
   identical(g$fecha_efectiva[g$id == "p-conv"], as.Date("2026-12-17")))
ok("4b its audit line (provision.edited, before and after)",
   length(auditoria) == 1L && identical(auditoria[[1]]$action_type, "provision.edited") &&
   identical(auditoria[[1]]$target_id, "p-dic"))
# Another session edited p-ene meanwhile: it survives.
s3_memoria_reset(); assign(PK, P4, envir = .mem)
otra <- P4; otra$notas[otra$id == "p-ene"] <- "de otra sesión"
viejo <- load_pasivos_provisions
load_pasivos_provisions <- function(client_id) { x <- viejo(client_id); assign(PK, otra, envir = .mem); x }
pasivos_mover_provisiones("p-dic", "2027-01-06", "tesoreria", CID)
load_pasivos_provisions <- viejo
g <- get(PK, envir = .mem)
ok("4c S3 as it is now: another session's change to a sibling survives the move",
   identical(g$notas[g$id == "p-ene"], "de otra sesión") && identical(g$fecha_efectiva[g$id == "p-dic"], as.Date("2027-01-06")))
s3_memoria_reset(); assign(PK, P4, envir = .mem); .mem_falla_escritura <- PK
e <- tryCatch(pasivos_mover_provisiones("p-dic", "2027-01-07", "tesoreria", CID), error = function(e) e)
.mem_falla_escritura <- character()
ok("4d a failed write stop()s (the Day says «no se pudo mover»), nothing changed",
   inherits(e, "error") && identical(get(PK, envir = .mem)$fecha_efectiva[1], as.Date("2026-12-30")))

# ── 5. The «Mover» paths ────────────────────────────────────────────────────
ok("5a .llaves_provision(): only source provision with an id",
   identical(.llaves_provision(data.frame(source = c("provision", "provision", "manual", "sap"),
                                          provision_id = c("p1", "", "p2", NA), stringsAsFactors = FALSE)),
             c(TRUE, FALSE, FALSE, FALSE)))
lm  <- paste(readLines("R/ledger_module.R", encoding = "UTF-8"), collapse = "\n")
sm  <- paste(readLines("R/search_module.R", encoding = "UTF-8"), collapse = "\n")
dia <- regmatches(lm, regexpr("\\.dia_mover <- function[\\s\\S]*?\\.apply_move\\(keys", lm, perl = TRUE))
ok("5b the Day's Mover: provisions go to pasivos_mover_provisiones() BEFORE any invoice_moves write, and leave the keys",
   length(dia) == 1L && grepl("pasivos_mover_provisiones(prov_ids", dia, fixed = TRUE) &&
   grepl("es_prov  <- .llaves_provision(keys)", dia, fixed = TRUE) &&
   grepl("keys[!es_prov, , drop = FALSE]", dia, fixed = TRUE))
mov <- regmatches(sm, regexpr('action == "move"[\\s\\S]*?mudanzas_mover\\(', sm, perl = TRUE))
ok("5c Buscar's Mover: the same, before mudanzas_mover()",
   length(mov) == 1L && grepl("pasivos_mover_provisiones(", mov, fixed = TRUE) &&
   grepl("keys_df <- keys_df[!es_prov, , drop = FALSE]", mov, fixed = TRUE))
res <- regmatches(sm, regexpr('action == "restore"[\\s\\S]*?restore_keys <-', sm, perl = TRUE))
ok("5d Buscar's Restaurar skips provisions (their key would undo the move of every item of the name)",
   length(res) == 1L && grepl("keys_df[!.llaves_provision(keys_df), , drop = FALSE]", res, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
