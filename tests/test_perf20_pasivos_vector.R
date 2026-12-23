# =============================================================================
# tests/test_perf20_pasivos_vector.R
# PERF20 B. Three Pasivos functions built a tibble per row (and grew data
# frames with bind_rows() in loops): in prod's first [PERFIL] (2026-12-15, a
# cold opening) they took ~23 s through the daily refresh and the Pasivos
# table. They now build by columns, and the rule is hard: the result must be
# identical() to the code they replace, kept VERBATIM as the oracle in
# tests/helpers/perf20_oraculo.R (master a2e5d64a):
#   1. pasivos_generate_provisions(): every category and recurrence (the
#      quincenal fixed dates, the bimestral, "custom" fixed dates, weekly,
#      quarterly, yearly, nth weekday, every N days), with and without a
#      start / an end, FX (and none: NA), taxes, document templates,
#      policies and holidays, initial fees of their own currency; its
#      warnings too;
#   2. pasivos_reconcile_provisions(): regenerate, extend and rate_update,
#      over stored tables that lived (paid, converted, edited by hand,
#      deleted, months left empty, orphans, notes of their own, NA
#      occurrences), with and without the liability, the wizard's "before".
#      T178 changed one thing on purpose: a pending row whose occurrence is
#      NA is kept as it is (the old code updated it to NA dates and amounts).
#      Both sides are compared without those rows, and the new side must
#      keep them exactly as stored (tests/test_t178_ocurrencia_na.R);
#   3. pasivos_table_build_long(): the stored tables with manual items (one
#      with no due date at all) and confirmations, every filter, the FIX
#      "≈"; a row that fails is still left out alone (CM21) with the same
#      message.
# Random scenarios (tests/helpers/pasivos_sintetico.R, no real data) plus
# hand-written edges. The ids (uuid) and the clock are fixed so both sides
# can be compared whole; the new code reads the clock once per generation
# instead of once per row (the only difference: microseconds).
# Mutants of the new code (15) must each fail somewhere, over the same
# cases: each case keeps the oracle's answer, computed once (the old code
# is the slow side), and the mutants run only the new code.
# Run from project root:  Rscript --vanilla tests/test_perf20_pasivos_vector.R
#   By default 60 scenarios in part 1 (they cover every recurrence and every
#   path above) and 3 clients in parts 2-3: well under the battery's 600 s
#   per test.
#   PERF20_ESCENARIOS=300  the deep run: 300 scenarios and 30 clients (from
#   100 on, parts 2-3 take n/10 clients).
# =============================================================================
cat("=== test_perf20_pasivos_vector ===\n\n")
source("tests/helpers/pasivos_arnes.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R", "R/catalogo_mercado.R", "R/fx_banxico.R", "R/pasivos_table_pivot.R"))
  suppressMessages(source(f))
source("tests/helpers/pasivos_sintetico.R")
source("tests/helpers/perf20_oraculo.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
N_ESC <- as.integer(Sys.getenv("PERF20_ESCENARIOS", "60"))
N_CLI <- if (N_ESC < 100L) 3L else N_ESC %/% 10L

# The new functions' source text, for the mutants.
fuente <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref"); t <- list()
  for (i in seq_along(ex)) { e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      t[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n") }
  t
}
TXT <- c(fuente("R/pasivos_engine.R", c("pasivos_generate_provisions", "pasivos_reconcile_provisions",
                                         ".pasivos_provisiones_tabla", ".pasivos_documentos")),
         fuente("R/pasivos_table_pivot.R", c(".pasivos_filas_provision", ".pasivos_filas_item", ".pasivos_filas_seguras")))
ok("the new functions and the oracle load", length(TXT) == 7L && is.function(pasivos_generate_provisions_viejo) &&
     is.function(pasivos_reconcile_provisions_viejo) && is.function(pasivos_table_build_long_viejo))

# ── Fixed ids and clock ─────────────────────────────────────────────────────
.uuid_n <- 0L
utils::assignInNamespace("UUIDgenerate", function(use.time = NA, n = 1L, output = c("string", "raw", "uid")) {
  .uuid_n <<- .uuid_n + 1L; sprintf("id%07d", .uuid_n)
}, ns = "uuid")
RELOJ <- as.POSIXct("2026-12-15 03:00:00", tz = "UTC")
Sys.time <- function() RELOJ   # the functions are defined in globalenv: they read this one

# The estimates: TIIE28 and USD->MXN from 2025 on (a variable rate and a
# quoted amount convert); FX_HASTA before 2025 leaves no FX at all (NA and
# the engine's warning: a later date takes the last known rate).
FX_HASTA <- as.Date("2099-01-01")
load_pasivos_estimates <- function(client_id = NULL) {
  f <- seq(as.Date("2025-01-01"), as.Date("2029-12-01"), by = "month")
  f_fx <- f[f <= FX_HASTA]
  tibble::tibble(metric = c(rep("tiie28", length(f)), rep("fx_usd_mxn", length(f_fx))),
                 fecha = c(f, f_fx), value = c(9 + seq_along(f) / 100, 17 + seq_along(f_fx) / 50),
                 source_method = "manual", is_frozen = FALSE, updated_by = "t", updated_at = RELOJ)
}

# One call, with what it warned and said, ids drawn from 0.
correr <- function(f, ...) {
  .uuid_n <<- 0L
  avisos <- character(); dichos <- character()
  r <- withCallingHandlers(tryCatch(f(...), error = function(e) structure(conditionMessage(e), class = "falla")),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { dichos <<- c(dichos, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(r = r, avisos = avisos, dichos = dichos)
}
mismo <- function(a, b) identical(a$r, b$r) && identical(a$avisos, b$avisos) && identical(a$dichos, b$dichos)
primera_diferencia <- function(a, b) {
  if (inherits(a$r, "falla") || inherits(b$r, "falla")) return(paste("falla:", unclass(a$r), "|", unclass(b$r)))
  if (!identical(a$avisos, b$avisos)) return("avisos")
  if (!identical(a$dichos, b$dichos)) return("mensajes")
  if (is.data.frame(a$r)) {
    if (!identical(names(a$r), names(b$r))) return("nombres")
    for (cl in names(a$r)) if (!identical(a$r[[cl]], b$r[[cl]])) return(paste("columna", cl))
    return("atributos")
  }
  paste(names(a$r)[!mapply(identical, a$r, b$r)], collapse = ",")
}
pp <- ps_politicas()

# ── The cases: built once, each with the oracle's answer ────────────────────
# A case is the arguments of one call, the FX cut it ran with and what the
# old code answered. The parts below and every mutant run the new code over
# the same cases.
caso <- function(et, viejo, args) list(et = et, args = args, fx_hasta = FX_HASTA, a = do.call(correr, c(list(viejo), args)))

# The new code (looked up by name: a mutant replaces it) over the cases: what
# differs, case by case; `parar` stops at the first difference. A reconcile
# case's NA occurrences (T178, below) are compared apart.
diferencia <- function(k, b) {
  if (!na_guardadas(b, k$args[[1]], k$ids)) return("T178: an NA occurrence not kept as stored")
  a <- sin_ids(k$a, k$ids); b <- sin_ids(b, k$ids)
  if (mismo(a, b)) NULL else primera_diferencia(a, b)
}
comparar <- function(casos, nombre, parar = FALSE) {
  fallos <- character()
  for (k in casos) {
    FX_HASTA <<- k$fx_hasta
    d <- diferencia(k, do.call(correr, c(list(get(nombre, globalenv())), k$args)))
    if (!is.null(d)) { fallos <- c(fallos, paste0(k$et, ": ", d)); if (parar) break }
  }
  FX_HASTA <<- as.Date("2099-01-01")
  fallos
}

casos_generate <- function(n_esc) {
  casos <- vector("list", n_esc); n_filas <- 0L; cubre <- character(); vistos <- character()
  for (s in seq_len(n_esc)) {
    set.seed(1000L + s)
    hoy <- as.Date("2026-12-15") + sample(-400:400, 1L)
    l <- ps_pasivo(s, hoy)
    pol <- ps_politicas_de(pp)
    FX_HASTA <<- if (runif(1) < 0.2) as.Date("2000-01-01") else as.Date("2099-01-01")
    fin <- if (runif(1) < 0.2) hoy + sample(10:500, 1L) else NULL
    args <- list(l, window_start = hoy, window_end = fin, policies_for_liability = pol, client_id = PASIVOS_CID)
    casos[[s]] <- caso(sprintf("%d (%s)", s, l$categoria), pasivos_generate_provisions_viejo, args)
    r <- casos[[s]]$a$r
    if (is.data.frame(r) && nrow(r)) {
      n_filas <- n_filas + nrow(r)
      vistos <- c(vistos, if (any(r$origin %in% "initial_fee")) "cargo inicial",
        if (any(!is.na(r$fx_rate_used))) "tipo de cambio",
        if (any(!is.na(r$cotizado_en) & is.na(r$amount_pago))) "sin tipo de cambio (NA)",
        if (any(!is.na(r$componente_iva))) "impuestos", if (any(!is.na(r$documento))) "plantilla",
        if (any(nzchar(r$policy_ids))) "politicas",
        if (any(r$fecha_efectiva != r$fecha_calculada, na.rm = TRUE)) "fecha movida")
    }
    cubre <- c(cubre, if (identical(l$categoria, "financiero")) paste0("financiero/", l$frecuencia_pago) else l$recurrence_type)
  }
  FX_HASTA <<- as.Date("2099-01-01")
  list(casos = casos, n_filas = n_filas, cubre = unique(cubre), vistos = unique(vistos))
}

# T178: the pending rows whose occurrence is NA (the key reconcile matches
# by: the date's place for a regular / tarjeta liability, else the stored
# index). A reconcile case carries their ids: both sides are compared
# without them, and the new one must keep them as stored.
ids_na <- function(ex, g, mode = "regenerate", nota_anterior = NULL, liability = NULL, liability_antes = liability) {
  if (!mode %in% c("regenerate", "rate_update") || !NROW(ex)) return(character())
  clave <- ex$occurrence_index
  if (!is.null(liability) && NROW(liability) && isTRUE(liability$categoria[1] %in% c("regular", "tarjeta")))
    clave <- .pasivos_claves_recurrencia(ex, if (!is.null(liability_antes) && NROW(liability_antes)) liability_antes else liability,
                                         liability, g)
  ex$id[!is.na(ex$liability_id) & ex$estado %in% "provisional" & is.na(clave)]
}
sin_ids <- function(x, ids) {
  if (length(ids) && is.list(x$r) && !inherits(x$r, "falla"))
    x$r <- lapply(x$r, function(p) p[!p$id %in% ids, , drop = FALSE])
  x
}
na_guardadas <- function(b, ex, ids) {
  if (!length(ids)) return(TRUE)
  if (!is.list(b$r) || inherits(b$r, "falla")) return(FALSE)
  !any(ids %in% c(b$r$update$id, b$r$conflicts$id, b$r$insert$id)) &&
    identical(as.list(b$r$keep[b$r$keep$id %in% ids, , drop = FALSE]), as.list(ex[ex$id %in% ids, , drop = FALSE]))
}
caso_reconcile <- function(et, args) {
  k <- caso(et, pasivos_reconcile_provisions_viejo, args)
  k$ids <- do.call(ids_na, args)
  k
}

casos_reconcile <- function(n_cli) {
  casos <- list(); con <- c(update = 0L, conflicts = 0L, insert = 0L, keep = 0L, na = 0L)
  for (s in seq_len(n_cli)) {
    hoy <- as.Date("2026-12-15") + (s %% 7L) * 37L
    cli <- suppressWarnings(ps_cliente(12L, hoy, seed = 2000L + s))
    for (i in seq_len(nrow(cli$liabs))) {
      L <- cli$liabs[i, , drop = FALSE]
      ex <- cli$provs[!is.na(cli$provs$liability_id) & cli$provs$liability_id == L$id, , drop = FALSE]
      if (i %% 4L == 0L) ex <- dplyr::bind_rows(ex, cli$provs[is.na(cli$provs$liability_id), , drop = FALSE])   # orphans in
      g <- suppressWarnings(pasivos_generate_provisions(L, window_start = hoy, policies_for_liability = cli$politicas[[i]],
                                                        client_id = PASIVOS_CID))
      # Ids of their own: every oracle run starts the fixed ids from 0 again,
      # so a generated row could take a stored row's id (real uuids never
      # do), and T178 tells the stored rows by id.
      g$id <- sprintf("g%03d.%02d.%03d", s, i, seq_len(nrow(g)))
      # The wizard's edit: the terms the rows were generated with, and the new ones.
      antes <- L
      if (i %% 3L == 0L && !identical(L$categoria, "financiero")) antes$amount_default <- L$amount_default * 0.9
      for (modo in c("regenerate", "extend", "rate_update")) for (con_liab in c(TRUE, FALSE)) {
        args <- list(ex, g, mode = modo, nota_anterior = if (i %% 2L) "nota propia" else NULL,
                     liability = if (con_liab) L else NULL, liability_antes = if (con_liab) antes else NULL)
        k <- caso_reconcile(sprintf("cliente %d pasivo %d %s liab=%s", s, i, modo, con_liab), args)
        casos[[length(casos) + 1L]] <- k; a <- k$a
        if (is.list(a$r) && !inherits(a$r, "falla")) {
          partes <- c("update", "conflicts", "insert", "keep")
          con[partes] <- con[partes] + (vapply(a$r[partes], NROW, 1L) > 0L)
          # where T178 changed something: the old code updated an NA occurrence
          if (any(k$ids %in% c(a$r$update$id, a$r$conflicts$id))) con[["na"]] <- con[["na"]] + 1L
        }
      }
    }
  }
  list(casos = casos, con = con)
}

items_de <- function(provs) {
  cv <- provs[provs$estado %in% c("converted", "item_confirmed"), , drop = FALSE]
  if (!nrow(cv)) return(data.frame())
  k <- seq_len(nrow(cv))
  data.frame(id = paste0("MI", k), provision_id = cv$id, ledger = "AP",
             FechaVenc = ifelse(k %% 9L == 0L, NA, as.character(cv$fecha_efectiva + (k %% 5L))),
             Importe = round(cv$amount_pago, 2), stringsAsFactors = FALSE)
}
bc_de <- function(provs) {
  cv <- provs$id[provs$estado %in% c("converted", "item_confirmed")]
  if (!length(cv)) return(data.frame())
  data.frame(id = paste0("BC", seq_len(ceiling(length(cv) / 3))), provision_id = cv[seq(1, length(cv), by = 3)],
             stringsAsFactors = FALSE)
}
filtros_de <- function(s) switch(s %% 6L + 1L, list(), list(empresa = "NG"), list(categorias = c("regular", "tarjeta")),
  list(provision_type = "manuales"), list(search = "pasivo l00", currency = "MXN"), list(provision_type = "programadas"))

casos_build <- function(n_cli) {
  casos <- list(); n_filas <- 0L
  for (s in seq_len(n_cli)) {
    hoy <- as.Date("2026-12-15") + (s %% 5L) * 41L
    cli <- suppressWarnings(ps_cliente(15L, hoy, seed = 3000L + s))
    p <- cli$provs
    set.seed(4000L + s)
    if (s %% 4L == 0L) p$fecha_efectiva[sample.int(nrow(p), 3L)] <- as.Date(NA)       # no payment date: out
    if (s %% 2L == 1L) p$cotizado_en[sample.int(nrow(p), 5L)] <- "USD"                 # the FIX "≈"
    mi <- items_de(p)
    if (s %% 3L == 0L && nrow(mi)) { mi$FechaVenc[1] <- NA; p$fecha_efectiva[p$id == mi$provision_id[1]] <- as.Date(NA) }   # CM21's row
    fx <- if (s %% 2L) list(fecha = hoy, valor = 18.25) else NULL
    for (f in list(filtros_de(s), list())) {
      args <- list(p, mi, bc_de(p), cli$liabs, filters = f, fx = fx, base = "MXN", hoy = hoy)
      k <- caso(sprintf("cliente %d filtros %s", s, paste(names(f), collapse = "+")), pasivos_table_build_long_viejo, args)
      casos[[length(casos) + 1L]] <- k
      if (is.data.frame(k$a$r)) n_filas <- n_filas + nrow(k$a$r)
    }
  }
  list(casos = casos, n_filas = n_filas)
}

# CM21: a provision whose cells fail (here: the FIX conversion) is left out
# alone, said by id, the same as before. The case and the oracle's answer
# are built once.
CM21 <- new.env()
caso_cm21 <- function() {
  fx_real <- fx_monto_aprox
  on.exit(assign("fx_monto_aprox", fx_real, envir = globalenv()))
  assign("fx_monto_aprox", function(amount_cotizado, ...) {
    if (any(amount_cotizado %in% -999)) stop("FX roto")
    fx_real(amount_cotizado, ...)
  }, envir = globalenv())
  if (is.null(CM21$a)) {
    cli <- suppressWarnings(ps_cliente(15L, as.Date("2026-12-15"), seed = 3999L))
    p <- cli$provs; k <- which(p$estado == "provisional")[2]; p$amount_cotizado[k] <- -999
    CM21$p <- p; CM21$k <- k
    CM21$args <- list(p, items_de(p), bc_de(p), cli$liabs, filters = list(), fx = NULL, base = "MXN", hoy = as.Date("2026-12-15"))
    CM21$a <- do.call(correr, c(list(pasivos_table_build_long_viejo), CM21$args))
  }
  p <- CM21$p; k <- CM21$k; a <- CM21$a
  b <- do.call(correr, c(list(pasivos_table_build_long), CM21$args))
  mismo(a, b) && is.data.frame(b$r) && !p$id[k] %in% b$r$cell_provision_id && nrow(b$r) > 10L &&
    any(grepl(paste0("provision ", p$id[k], " left out: FX roto"), b$dichos, fixed = TRUE))
}

# ── 1. pasivos_generate_provisions ──────────────────────────────────────────
cat("== 1. pasivos_generate_provisions ==\n")
r1 <- casos_generate(N_ESC)
f1 <- comparar(r1$casos, "pasivos_generate_provisions")
if (length(f1)) cat("   ", head(f1, 8), sep = "\n    ")
ok(sprintf("1.1 %d random liabilities (%d rows): identical() rows and warnings", N_ESC, r1$n_filas), !length(f1))
ok(sprintf("1.2 every recurrence, the quincenal, the bimestral and the fixed dates (%s)", paste(sort(r1$cubre), collapse = ", ")),
   all(c("biweekly", "bimestral", "custom", "monthly_day", "weekly", "quarterly", "yearly", "monthly_nth_weekday",
         "interval_days", "financiero/mensual") %in% r1$cubre))
ok(sprintf("1.3 every path (%s)", paste(sort(r1$vistos), collapse = ", ")), length(r1$vistos) == 7L)

# ── 2. pasivos_reconcile_provisions ─────────────────────────────────────────
cat("\n== 2. pasivos_reconcile_provisions ==\n")
r2 <- casos_reconcile(N_CLI)
f2 <- comparar(r2$casos, "pasivos_reconcile_provisions")
if (length(f2)) cat("   ", head(f2, 8), sep = "\n    ")
ok(sprintf("2.1 %d reconciliations (%d clients x 12 liabilities x 3 modes x with/without liability): identical()",
           length(r2$casos), N_CLI), !length(f2))
ok(sprintf("2.2 they reach update %d, conflicts %d, insert %d, keep %d, and the NA occurrence T178 keeps %d times",
           r2$con[["update"]], r2$con[["conflicts"]], r2$con[["insert"]], r2$con[["keep"]], r2$con[["na"]]),
   all(r2$con > 0L))
# Hand-written edges: nothing stored; a duplicated generated occurrence (the
# first wins); a pending row whose occurrence is NA (T178: kept as stored); a
# row edited by hand whose amount is the engine's within all.equal()'s
# tolerance (no conflict: the edit still protects it, the stored amount
# stays); nothing generated.
L <- ps_cliente(3L, as.Date("2026-12-15"), seed = 5L)$liabs[1, , drop = FALSE]
g <- suppressWarnings(pasivos_generate_provisions(L, window_start = as.Date("2026-12-15"), client_id = PASIVOS_CID))
ex <- g[seq_len(min(4L, nrow(g))), , drop = FALSE]; ex$id <- paste0("E", seq_len(nrow(ex)))
ex$occurrence_index[2] <- NA_integer_
ex$amount_pago[3] <- ex$amount_pago[3] + 1e-9; ex$amount_pago_override[3] <- ex$amount_pago[3]
dup <- g[1, , drop = FALSE]; dup$id <- "DUP"; dup$amount_pago <- -1
BORDES <- lapply(list(list(ex[0, ], g), list(ex, dplyr::bind_rows(g, dup)), list(ex, g[0, ]), list(ex, g)),
                 function(x) caso_reconcile("borde", x))
bordes_ok <- function() !length(comparar(BORDES, "pasivos_reconcile_provisions"))
ok("2.3 edges (nothing stored, a duplicated occurrence, an NA occurrence, an override within tolerance, nothing generated)",
   nrow(ex) == 4L && bordes_ok())

# ── 3. pasivos_table_build_long ─────────────────────────────────────────────
cat("\n== 3. pasivos_table_build_long ==\n")
r3 <- casos_build(N_CLI)
f3 <- comparar(r3$casos, "pasivos_table_build_long")
if (length(f3)) cat("   ", head(f3, 8), sep = "\n    ")
ok(sprintf("3.1 %d stored tables x 2 filters (%d cells): identical() rows, messages and warnings", N_CLI, r3$n_filas),
   !length(f3))
ok("3.2 CM21: a provision whose cells fail is left out alone, said by id, the same as before", caso_cm21())
vacio <- list(ps_cliente(2L, as.Date("2026-12-15"), seed = 6L)$provs[0, ], data.frame(), data.frame(),
              .schema_pasivos_liability()[0, ], filters = list(), fx = NULL, base = "MXN", hoy = as.Date("2026-12-15"))
ok("3.3 nothing at all: the same empty table",
   identical(do.call(pasivos_table_build_long_viejo, vacio), do.call(pasivos_table_build_long, vacio)))

# ── 4. Mutants: each must fail somewhere ────────────────────────────────────
cat("\n== 4. mutants ==\n")
ORIGINAL <- mget(names(TXT), envir = globalenv())
de_vuelta <- function() all(vapply(names(TXT), function(n) identical(get(n, globalenv()), ORIGINAL[[n]],
  ignore.bytecode = TRUE, ignore.environment = TRUE, ignore.srcref = TRUE), logical(1)))
mutar <- function(nombre, de, a, chequeo) {
  txt <- TXT[[nombre]]
  if (!grepl(de, txt, fixed = TRUE)) return(NA)   # the mutant no longer applies: says so
  eval(parse(text = sub(de, a, txt, fixed = TRUE)), globalenv())
  on.exit(eval(parse(text = txt), globalenv()))
  vivo <- tryCatch(chequeo(), error = function(e) FALSE)
  !isTRUE(vivo)   # TRUE = killed
}
# The cases of parts 1-3, the oracle's answers already in them: only the
# new code runs, and it stops at the first difference.
gen_ok   <- function() !length(comparar(r1$casos, "pasivos_generate_provisions", parar = TRUE))
rec_ok   <- function() !length(comparar(r2$casos, "pasivos_reconcile_provisions", parar = TRUE)) && bordes_ok()
build_ok <- function() !length(comparar(r3$casos, "pasivos_table_build_long", parar = TRUE)) && caso_cm21()
MUTANTES <- list(
  list("pasivos_generate_provisions", "con_imp <- !is_fee_row & length(imps) > 0L", "con_imp <- length(imps) > 0L",
       gen_ok, "taxes on initial fees"),
  list("pasivos_generate_provisions", "moneda[is_fee_row] <- fee_moneda[is_fee_row]", "NULL",
       gen_ok, "a fee in the liability's currency"),
  list("pasivos_generate_provisions", "conv[nz] <- amount_pago[nz] / amt_cot[nz]", "NULL",
       gen_ok, "interest taxed unconverted"),
  list("pasivos_generate_provisions", "fecha_ef <- .pasivos_fechas_politica(dates,", "fecha_ef <- dates; .pasivos_fechas_politica(dates,",
       gen_ok, "policies ignored (recurring)"),
  list(".pasivos_documentos", "format(fechas[i], \"%m\")", "format(fechas[i], \"%d\")",
       gen_ok, "the template's month"),
  list(".pasivos_provisiones_tabla", "vapply(seq_len(n), function(i) uuid::UUIDgenerate(), character(1))", "uuid::UUIDgenerate()",
       gen_ok, "one id for every row"),
  list("pasivos_reconcile_provisions", "k <- match(clave_m, clave_g, incomparables = NA)", "k <- length(clave_g) + 1L - match(clave_m, rev(clave_g), incomparables = NA)",
       rec_ok, "the last generated row instead of the first"),
  list("pasivos_reconcile_provisions", "copia <- if (!is.na(ov_col) && ov_col %in% names(u)) is.na(u[[ov_col]]) else rep(TRUE, nrow(u))", "copia <- rep(TRUE, nrow(u))",
       rec_ok, "an edit by hand overwritten"),
  list("pasivos_reconcile_provisions", "con_g <- !is.na(k)", "con_g <- !is.na(k) | (is.na(mutable$occurrence_index) & mutable$liability_id %in% gl[con_clave])",
       rec_ok, "T178 undone: the NA occurrence updated again"),
  list("pasivos_reconcile_provisions", "copia <- copia & !vapply(", "copia <- copia | !vapply(",
       rec_ok, "a note of its own overwritten"),
  list(".pasivos_filas_provision", "parent_label <- .pasivos_o(p$parte, tr(\"tablas.pasivos.sin_nombre\"), n)", "parent_label <- .pasivos_o(p$parte, \"\", n)",
       build_ok, "an orphan with no name"),
  list(".pasivos_filas_provision", "amount[aprox] <- ax$importe_aprox[aprox]", "NULL",
       build_ok, "the FIX \"≈\" not applied"),
  list(".pasivos_filas_item", "r[!fuera & !pagada, , drop = FALSE]", "r[!fuera, , drop = FALSE]",
       build_ok, "a paid item still shown"),
  list(".pasivos_filas_item", "else message(\"[pasivos_table] manual item \"", "else if (FALSE) message(\"[pasivos_table] manual item \"",
       build_ok, "the no-due-date message lost"),
  list(".pasivos_filas_seguras", "partes <- lapply(seq_len(nrow(df)), function(k)", "stop(r); partes <- lapply(seq_len(nrow(df)), function(k)",
       build_ok, "CM21 lost: one bad row takes the table"))
for (m in MUTANTES) {
  muerto <- mutar(m[[1]], m[[2]], m[[3]], m[[4]])
  ok(sprintf("4. mutant killed: %s (%s)", m[[5]], m[[1]]), isTRUE(muerto))
}
# Each mutant undone: the seven functions are the true ones again (parts 1-3
# already ran them over every case), a mutant left in place would show, and
# the hand-written cases, which patch a helper, still pass.
mutante_a_la_vista <- function() {
  m <- MUTANTES[[1]]; txt <- TXT[[m[[1]]]]
  eval(parse(text = sub(m[[2]], m[[3]], txt, fixed = TRUE)), globalenv())
  on.exit(eval(parse(text = txt), globalenv()))
  !de_vuelta()
}
ok("4. the true code is back after the mutants", de_vuelta() && mutante_a_la_vista() && de_vuelta() &&
     bordes_ok() && caso_cm21())

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
