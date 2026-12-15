# =============================================================================
# tests/test_t178_ocurrencia_na.R
# T178 (found in PERF20). A pending provision whose occurrence is NA -- for a
# regular / tarjeta liability, a date with no place in the recurrence or a
# second row on one place; for any other, an NA stored index -- matches
# nothing and is KEPT as it is stored. pasivos_reconcile_provisions() used to
# "match" it to an all-NA row whenever its liability had generated rows: it
# went to update with NA dates, amount and currency, or to conflicts if edited
# by hand, and the wizard's save wrote those rows to S3.
#   A  the engine: off the recurrence, a second row on one place, edited by
#      hand, an NA stored index, rate_update. Each case is first shown to be
#      the bug on the code before T178 (tests/helpers/perf20_oraculo.R).
#   B  the real wizard save on in-memory S3 (as tests/test_t70_t71_fin_nota.R):
#      editing the liability writes no provision with NA dates or amount, and
#      the two rows with no place stay exactly as stored.
#   C  the mutant: T178 undone must fail A and B.
# Run from project root:  Rscript --vanilla tests/test_t178_ocurrencia_na.R
# =============================================================================
cat("=== test_t178_ocurrencia_na ===\n")
suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(tibble); library(lubridate); library(uuid)
})
source("tests/helpers/s3_memoria.R")
`%||%` <- function(a, b) if (!is.null(a) && !all(is.na(a))) a else b
source("R/monedas.R")
source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R",
            "R/pasivos_capabilities.R", "R/pasivos_audit.R", "R/forecasting_resolve.R",
            "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_wizard_validate.R",
            "R/pasivos_wizard_module.R", "R/pasivos_wizard_steps.R", "R/pasivos_edit_confirm_module.R",
            "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/pasivos_list_module.R"))
  suppressMessages(source(f))
source("tests/helpers/hd_numero.R")
source("tests/helpers/perf20_oraculo.R")   # pasivos_reconcile_provisions_viejo: the code before T178
has_capability    <- function(user, cap) TRUE
bump_sync_version <- function(...) invisible(NULL)
fmt_money         <- function(x) format(round(x, 2), nsmall = 2)
pasivos_log_audit <- function(...) invisible(NULL)
load_papelera     <- function(...) data.frame()
add_to_papelera   <- function(df, detail, ledger, deleted_by) df
save_papelera     <- function(df, ...) invisible(TRUE)
pasivos_edit_confirm_open <- function(...) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
CID <- "acme"
HOY <- Sys.Date()   # the wizard generates from the client's today (T75b)
borrador <- function(...) modifyList(list(
  categoria = "regular", nombre = "Renta bodega", empresa = "NG", parte = "Inmobiliaria",
  moneda_pago = "MXN", recurrence_type = "monthly_day", recurrence_params = list(day = 15L),
  fecha_inicio = HOY, amount_default = 100), list(...))
liab0 <- pasivos_wizard_draft_to_liability(borrador(), mode = "create", user = "ana"); liab0$id <- "L1"
p <- pasivos_generate_provisions(liab0, window_start = HOY)
p$id <- sprintf("P%02d", seq_len(nrow(p)))
# What the engine generates now: the same rows with ids of their own (uuids in the app).
gen <- p; gen$id <- sprintf("G%02d", seq_len(nrow(gen)))

# The stored rows: row 4 moved 14 days off its 15th (no place: half the
# shortest gap is 14), amount 777; a second row on row 6's place, amount 555.
guardadas <- p
guardadas$fecha_calculada[4] <- guardadas$fecha_efectiva[4] <- p$fecha_calculada[4] + 14
guardadas$amount_pago[4] <- 777
dup <- p[6, , drop = FALSE]; dup$id <- "DUP6"; dup$amount_pago <- 555
guardadas <- dplyr::bind_rows(guardadas, dup)
sin_lugar <- c("P04", "DUP6")

con_na <- function(df) any(is.na(df$fecha_calculada) | is.na(df$fecha_efectiva) | is.na(df$amount_pago) | is.na(df$moneda_pago))
guardada_igual <- function(r, ex, ids) !any(ids %in% c(r$update$id, r$conflicts$id, r$insert$id)) &&
  identical(as.list(r$keep[r$keep$id %in% ids, , drop = FALSE]), as.list(ex[ex$id %in% ids, , drop = FALSE]))

# ── A: the engine ────────────────────────────────────────────────────────────
casos_a <- function(rec) {
  ex1 <- guardadas
  r1 <- rec(ex1, gen, mode = "regenerate", liability = liab0)
  ex3 <- guardadas; ex3$amount_pago_override[4] <- 777                      # edited by hand
  r3 <- rec(ex3, gen, mode = "regenerate", liability = liab0)
  ex4 <- p[1:3, , drop = FALSE]; ex4$occurrence_index[2] <- NA_integer_      # an NA stored index, no liability
  r4 <- rec(ex4, gen, mode = "regenerate")
  g5 <- gen; g5$occurrence_index[1] <- NA_integer_; g5$componente_interes[1] <- 5
  ex5 <- p[1:2, , drop = FALSE]; ex5$occurrence_index[2] <- NA_integer_
  r5 <- rec(ex5, g5, mode = "rate_update")
  list(r1 = r1, r3 = r3, r4 = r4, r5 = r5, ex3 = ex3, ex4 = ex4, ex5 = ex5)
}
chequeos_a <- function(x) c(
  fuera_y_doble = guardada_igual(x$r1, guardadas, sin_lugar) && !con_na(x$r1$update) && nrow(x$r1$update) > 0L,
  a_mano        = guardada_igual(x$r3, x$ex3, "P04") && !con_na(x$r3$conflicts),
  indice_na     = guardada_igual(x$r4, x$ex4, "P02") && !con_na(x$r4$update),
  rate_update   = guardada_igual(x$r5, x$ex5, "P02"))

cat("\n-- A. the engine --\n")
claves <- .pasivos_claves_recurrencia(guardadas, liab0, liab0, gen)
ok(all(is.na(claves[guardadas$id %in% sin_lugar])) && !anyNA(claves[!guardadas$id %in% sin_lugar]),
   "A: the case: P04 (14 days off) and DUP6 (a second row on P06's place) have no place; every other row has one")
viejo <- casos_a(pasivos_reconcile_provisions_viejo)
ok(con_na(viejo$r1$update) && all(sin_lugar %in% viejo$r1$update$id) && "P04" %in% viejo$r3$conflicts$id &&
     "P02" %in% viejo$r4$update$id && "P02" %in% viejo$r5$update$id,
   "A: before T178 the bug is there: update with NA dates/amount, the edited one in conflicts, rate_update too")
ca <- chequeos_a(casos_a(pasivos_reconcile_provisions))
ok(ca[["fuera_y_doble"]], "A1: off the recurrence and a second row on one place: kept as stored; no update row has NA dates, amount or currency")
ok(ca[["a_mano"]], "A2: the same row edited by hand: kept as stored, never a conflict")
ok(ca[["indice_na"]], "A3: an NA stored index (no liability given): kept as stored")
ok(ca[["rate_update"]], "A4: rate_update: an NA occurrence is never updated")

# ── B: the real wizard save ──────────────────────────────────────────────────
nuevo_shared <- function(liab, provs) {
  list(pasivos_liabilities_db = reactiveVal(liab), pasivos_provisions_db = reactiveVal(provs),
       company_map = function() list(NG = "Nuevo Grupo"),
       holiday_overrides_db = function() list(),
       effective_client_id = function() CID, current_user = function() "ana",
       suppress_ledger_prov_refresh = function(...) invisible(NULL))
}
guardar_b <- function() {
  s3_memoria_reset()
  save_pasivos_liabilities(liab0, client_id = CID)
  .s3_write(guardadas, S3_KEYS$pasivos_provisions, client_id = CID)
  draft <- modifyList(pasivos_liability_to_draft(liab0), list(nombre = "Renta bodega norte"))
  wiz <- list(mode = "edit", edit_target_id = "L1", draft = draft)
  res <- NULL
  suppressMessages(testServer(function(input, output, session)
    res <<- .pasivos_wizard_save(wiz, nuevo_shared(liab0, guardadas), session, "ana"), {}))
  list(res = res, s3 = load_pasivos_provisions(client_id = CID))
}
chequeos_b <- function(x) {
  mias <- x$s3[!is.na(x$s3$liability_id) & x$s3$liability_id == "L1", , drop = FALSE]
  g <- guardadas[guardadas$id %in% sin_lugar, c("id", "fecha_calculada", "fecha_efectiva", "amount_pago", "estado")]
  s <- mias[match(g$id, mias$id), c("id", "fecha_calculada", "fecha_efectiva", "amount_pago", "estado")]
  c(guarda   = isTRUE(x$res$ok),
    sin_na   = nrow(mias) > 0L && !con_na(mias),
    intactas = identical(as.data.frame(s), as.data.frame(g)),
    todas    = nrow(mias) >= nrow(guardadas) && all(guardadas$id %in% mias$id))
}
cat("\n-- B. the wizard's save --\n")
cb <- chequeos_b(guardar_b())
ok(cb[["guarda"]], "B: the edit saves")
ok(cb[["sin_na"]], "B: no provision of the liability is written with NA dates, amount or currency")
ok(cb[["intactas"]], "B: the two rows with no place stay exactly as stored (date, amount, estado)")
ok(cb[["todas"]], "B: every other provision is still there")

# ── C: the mutant ────────────────────────────────────────────────────────────
cat("\n-- C. the mutant --\n")
ex <- parse("R/pasivos_engine.R", keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref")
i <- which(vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                    identical(as.character(e[[2]]), "pasivos_reconcile_provisions"), logical(1)))
TXT <- paste(as.character(src[[i]]), collapse = "\n")
de <- "con_g <- !is.na(k)"
a  <- "con_g <- !is.na(k) | (is.na(mutable$occurrence_index) & mutable$liability_id %in% gl[con_clave])"
if (grepl(de, TXT, fixed = TRUE)) {
  eval(parse(text = sub(de, a, TXT, fixed = TRUE)), globalenv())
  vivo_a <- tryCatch(all(chequeos_a(casos_a(pasivos_reconcile_provisions))), error = function(e) FALSE)
  vivo_b <- tryCatch(all(chequeos_b(guardar_b())), error = function(e) FALSE)
  eval(parse(text = TXT), globalenv())
  ok(!vivo_a && !vivo_b, "C: mutant killed: T178 undone (the NA occurrence updated again) fails the engine and the save")
} else ok(FALSE, "C: the mutant no longer applies to pasivos_reconcile_provisions")
ok(all(chequeos_a(casos_a(pasivos_reconcile_provisions))) && all(chequeos_b(guardar_b())), "C: the true code still passes")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
