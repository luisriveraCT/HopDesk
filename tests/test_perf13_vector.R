# =============================================================================
# tests/test_perf13_vector.R
# PERF13. Two functions that took ~3 s of every opening in the lab
# (VEL_esperas_resultado.md, Rprof) were vectorized, and the rule is hard: the
# result must be identical() to the code they replace, kept below VERBATIM as
# the oracle (from master 2b66c5f6):
#   - dedupe_invoices() (R/data_pipeline.R) against its summarise() +
#     slice_head() version: the whole result (columns, types, order, NA,
#     class) AND its [DEDUPE] messages, on hand-written edge cases and 300
#     random scenarios (exact copies and near copies, NA/NaN/0/-0 balances,
#     missing key columns, C-locale order, accents, data.frame and tibble);
#   - .filter_ic() (R/interco_module.R) walks no row by row (no mapply()).
#     Its vectorized helper ic_es_codigo_ic() and its oracle left with T195
#     (2026-12-17): Intercompany now asks the one IC rule of every screen,
#     apply_ic_filter() (tests/test_t195_interco_regla_unica.R).
# Mutants of dedupe (keeping the wrong copy, out of group order, NA counted as
# a balance, copies flagged without different balances) must each fail
# somewhere.
# Run from project root:  Rscript --vanilla tests/test_perf13_vector.R
# =============================================================================
cat("=== test_perf13_vector ===\n\n")
suppressPackageStartupMessages({ library(dplyr); library(tibble) })
`%||%` <- function(x, y) {   # R/global.R's, the one the app runs with
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && (is.atomic(x) || is.list(x)) && isTRUE(is.na(x)))) y else x
}
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
# Only the named functions of a file (fixtures load the rest of the app by
# pieces), plus their source text for the mutants.
cargar <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8")
  src <- attr(ex, "srcref"); textos <- list()
  for (i in seq_along(ex)) {
    e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres) {
      eval(e, globalenv())
      textos[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n")
    }
  }
  textos
}
TXT <- cargar("R/data_pipeline.R", "dedupe_invoices")
ok("the function loads", is.function(dedupe_invoices) && length(TXT) == 1L)

# ── The oracle: master 2b66c5f6, verbatim ───────────────────────────────────
.dedupe_dplyr <- function(df) {
  has_doc <- !is.na(df$Documento) & nzchar(df$Documento)
  # A snapshot may lack them (NA: keyed as before); taken out again below.
  faltan <- setdiff(c("Fecha de contabilización", "Parte"), names(df))
  for (n in faltan) df[[n]] <- NA

  with_doc <- df[has_doc, ] |>
    arrange(desc(!is.na(FechaVenc_Original)), desc(FechaVenc_Original)) |>
    group_by(Empresa, Moneda, Documento, FechaVenc_Original, `Fecha de contabilización`, Parte)

  if ("Saldo vencido" %in% names(df)) {
    copias <- with_doc |>
      summarise(n = n(), saldos = dplyr::n_distinct(.data[["Saldo vencido"]], na.rm = TRUE), .groups = "drop")
    distintas <- sum(copias$n > 1L & copias$saldos > 1L)
    if (distintas > 0L) {
      tipo <- unique(stats::na.omit(as.character(df$Tipo)))
      message(sprintf("[DEDUPE] %s: %d invoice(s) arrived more than once with different balances; kept the first row",
                      if (length(tipo)) paste(tipo, collapse = "/") else "?", distintas))
    }
  }

  out <- bind_rows(with_doc |> slice_head(n = 1) |> ungroup(), df[!has_doc, ])
  out[, setdiff(names(out), faltan), drop = FALSE]
}
ok("the oracle and the code key on the same posting-date column",
   grepl("`Fecha de contabilización`, Parte)", TXT$dedupe_invoices, fixed = TRUE))

# Value and messages (an error is a value too: both sides must fail alike).
con_mensajes <- function(expr) {
  msgs <- character()
  val <- tryCatch(withCallingHandlers(expr, message = function(m) {
    msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }),
    error = function(e) structure(list(conditionMessage(e)), class = "error_perf13"))
  list(valor = val, mensajes = msgs)
}

# ── Scenarios: dedupe_invoices ──────────────────────────────────────────────
FC <- "Fecha de contabilización"
EMP <- c("Networks SA", "Hub SA", "hub SA", "Ñandú SA", "B Corp", "a Corp", NA)
gen_dd <- function() {
  k <- sample(1:40, 1)
  m <- if (runif(1) < 0.2) sample(0:5, 1) else sample(6:300, 1)
  pool <- data.frame(
    Empresa = sample(EMP, k, TRUE),
    Moneda = sample(c("MXN", "USD", "EUR", NA), k, TRUE),
    Documento = sample(c(as.character(100:110), "A-1", "a-1", "", NA), k, TRUE),
    FechaVenc_Original = sample(c(as.Date("2026-01-15") + c(0, 30, 31, 400), NA), k, TRUE),
    x = sample(c(as.Date("2025-12-01") + c(0, 365), NA), k, TRUE),
    Parte = sample(c("Proveedor A", "proveedor a", "B", "Ñu Co", NA), k, TRUE),
    saldo = sample(c(100, 250.5, 0, -0, NA, NaN, 1e6), k, TRUE),
    stringsAsFactors = FALSE)
  names(pool)[names(pool) == "x"] <- FC
  df <- pool[sample.int(k, m, TRUE), , drop = FALSE]
  if (m) for (i in which(runif(m) < 0.2)) {   # near copies: one field from another invoice
    col <- sample(setdiff(names(pool), "saldo"), 1)
    df[[col]][i] <- pool[[col]][sample.int(k, 1)]
  }
  otro <- runif(m) < 0.25   # the same invoice with another balance
  df$saldo[otro] <- sample(c(100, 250.5, 0, -0, NA, NaN, 1e6), sum(otro), TRUE)
  names(df)[names(df) == "saldo"] <- "Saldo vencido"
  df$Tipo <- rep(sample(c("AP", "AR", NA), 1), m)
  df$Fila <- seq_len(m)   # tells every copy apart: keeping the wrong one shows
  rownames(df) <- NULL
  if (runif(1) < 0.15) df[[FC]] <- NULL
  if (runif(1) < 0.15) df$Parte <- NULL
  if (runif(1) < 0.10) df[["Saldo vencido"]] <- NULL
  if (runif(1) < 0.20) df$Tipo <- NULL
  if (runif(1) < 0.5) df <- tibble::as_tibble(df)
  df
}
dd <- function(...) { d <- data.frame(..., stringsAsFactors = FALSE, check.names = FALSE); d$Fila <- seq_len(nrow(d)); d }
F1 <- as.Date("2026-02-01"); F2 <- as.Date("2026-03-01"); P1 <- as.Date("2025-11-01")
DD_MANO <- list(
  sin_documento    = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c(NA, "", NA), FechaVenc_Original = F1,
                        x = P1, Parte = "A", `Saldo vencido` = c(1, 2, 3), Tipo = "AP"),
  cincuenta_copias = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = "100", FechaVenc_Original = F1,
                        Parte = "A", `Saldo vencido` = rep(c(10, 20), 25), Tipo = "AR"),
  todas_distintas  = dd(Empresa = "Hub SA", Moneda = "USD", Documento = as.character(1:30), FechaVenc_Original = F1 + 0:29,
                        Parte = "B", `Saldo vencido` = 1:30, Tipo = "AP"),
  cero_filas       = dd(Empresa = character(), Moneda = character(), Documento = character(),
                        FechaVenc_Original = as.Date(character()), Parte = character(), `Saldo vencido` = numeric()),
  sin_fc_ni_parte  = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1", "2"), FechaVenc_Original = c(F1, F1, NA),
                        `Saldo vencido` = c(5, 6, 7), Tipo = "AP"),
  sin_saldo        = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1"), FechaVenc_Original = F1, Parte = "A"),
  sin_tipo         = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1"), FechaVenc_Original = F1, Parte = "A",
                        `Saldo vencido` = c(1, 2)),
  cero_y_menos_cero = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1"), FechaVenc_Original = F1, Parte = "A",
                         `Saldo vencido` = c(0, -0), Tipo = "AP"),
  na_y_nan         = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1", "1"), FechaVenc_Original = F1, Parte = "A",
                        `Saldo vencido` = c(NA, NaN, 4), Tipo = "AP"),
  orden_locale_c   = dd(Empresa = c("a Corp", "B Corp", "Ñandú SA", "a Corp"), Moneda = "MXN", Documento = c("2", "1", "1", "2"),
                        FechaVenc_Original = c(F2, F1, F1, F2), Parte = c("b", "A", "Á", "b"), `Saldo vencido` = c(1, 2, 3, 9), Tipo = "AR"),
  fv_na_mezcla     = dd(Empresa = "Networks SA", Moneda = "MXN", Documento = c("1", "1", "1", "1"), FechaVenc_Original = c(NA, F1, NA, F1),
                        Parte = "A", `Saldo vencido` = c(1, 2, 3, 4), Tipo = "AP"))
names(DD_MANO$sin_documento)[names(DD_MANO$sin_documento) == "x"] <- FC
DD_MANO$como_tibble <- tibble::as_tibble(DD_MANO$cincuenta_copias)

set.seed(2626)
DD_AZAR <- replicate(300, gen_dd(), simplify = FALSE)
DD_TODOS <- c(DD_MANO, DD_AZAR)
t0 <- proc.time()[["elapsed"]]
DD_ORACULO <- lapply(DD_TODOS, function(d) con_mensajes(.dedupe_dplyr(d)))
cat(sprintf("      | oracle: %d scenarios in %.1f s\n", length(DD_TODOS), proc.time()[["elapsed"]] - t0))
dd_difiere <- function(f, casos = seq_along(DD_TODOS)) {
  for (k in casos) if (!identical(DD_ORACULO[[k]], con_mensajes(f(DD_TODOS[[k]])))) return(k)
  0L
}
for (nm in names(DD_MANO)) {
  k <- match(nm, names(DD_TODOS))
  ok(sprintf("dedupe_invoices: %s, identical() to dplyr's (rows and messages)", nm), dd_difiere(dedupe_invoices, k) == 0L)
}
k <- dd_difiere(dedupe_invoices, length(DD_MANO) + seq_along(DD_AZAR))
ok(sprintf("dedupe_invoices: 300 random scenarios identical() to dplyr's (rows and messages)%s",
           if (k) paste0(" (first difference: #", k - length(DD_MANO), ")") else ""), k == 0L)
rnd <- DD_ORACULO[length(DD_MANO) + seq_along(DD_AZAR)]
ok("the random scenarios do reach every case (copies collapsed, [DEDUPE] lines, no rows, missing columns, tibble and data.frame)",
   sum(vapply(rnd, function(o) length(o$mensajes) > 0L, TRUE)) > 50 &&
     sum(vapply(seq_along(DD_AZAR), function(i) NROW(rnd[[i]]$valor) < nrow(DD_AZAR[[i]]), TRUE)) > 100 &&
     any(vapply(DD_AZAR, nrow, 0L) == 0L) && any(vapply(DD_AZAR, function(d) !FC %in% names(d), TRUE)) &&
     any(vapply(DD_AZAR, function(d) !"Saldo vencido" %in% names(d), TRUE)) &&
     any(vapply(DD_AZAR, tibble::is_tibble, TRUE)) && any(!vapply(DD_AZAR, tibble::is_tibble, TRUE)) &&
     # Both versions fail alike on a 0-row data.frame without the posting
     # date or Parte (df[[n]] <- NA: "replacement has 1 row"). build_ledger_df()
     # never calls it with 0 rows; any other error would be news.
     all(vapply(which(vapply(rnd, function(o) inherits(o$valor, "error_perf13"), TRUE)),
                function(i) nrow(DD_AZAR[[i]]) == 0L && !is_tibble(DD_AZAR[[i]]), TRUE)))

# ── The module uses it; nothing walks group by group any more ───────────────
mod <- readLines("R/interco_module.R", warn = FALSE, encoding = "UTF-8")
ini_f <- grep("^\\s*\\.filter_ic <- function", mod); fin_f <- grep("out\\$Ledger\\s*<- ledger", mod)
cuerpo <- if (length(ini_f) == 1L && length(fin_f) == 1L && fin_f > ini_f) mod[ini_f:fin_f] else character()
ok(".filter_ic() takes the IC rows of the one rule (.es_ic(), T195) and has no mapply() left",
   length(cuerpo) > 0L && any(grepl("keep <- es_ic & ", cuerpo, fixed = TRUE)) &&
     !any(grepl("mapply(", cuerpo, fixed = TRUE)))
ok("dedupe_invoices() has no summarise() nor slice_head() left",
   !any(grepl("summarise|slice_head", deparse(body(dedupe_invoices)))))

# ── Mutants: each must fail the equivalence somewhere ───────────────────────
mutante <- function(texto, de, a) {
  n <- lengths(regmatches(texto, gregexpr(de, texto, fixed = TRUE)))
  if (n != 1L) stop("mutant anchor found ", n, " times: ", de)
  eval(parse(text = sub(de, a, texto, fixed = TRUE), keep.source = FALSE)[[1]][[3]], globalenv())
}
MUT_DD <- list(
  `keeps the wrong copy (the last)`       = c("orden[cumsum(n_fil) - n_fil + 1L][n_fil > 0L]", "orden[cumsum(n_fil)][n_fil > 0L]"),
  `out of group order`                    = c("orden[cumsum(n_fil) - n_fil + 1L][n_fil > 0L]", "sort(orden[cumsum(n_fil) - n_fil + 1L][n_fil > 0L])"),
  `NA counted as a balance`               = c("hay <- !is.na(s)", "s[is.na(s)] <- -999; hay <- !is.na(s)"),
  `copies flagged with the same balance`  = c("varias <- base::unique(g[s != s[match(g, g)]])", "varias <- which(n_fil > 1L)"))
for (nm in names(MUT_DD))
  ok(sprintf("mutant caught -- dedupe_invoices %s", nm),
     dd_difiere(mutante(TXT$dedupe_invoices, MUT_DD[[nm]][1], MUT_DD[[nm]][2])) > 0L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
