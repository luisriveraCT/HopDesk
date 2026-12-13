# =============================================================================
# tests/test_perf13_vector.R
# PERF13. Two functions that took ~3 s of every opening in the lab
# (VEL_esperas_resultado.md, Rprof) are vectorized, and the rule is hard: the
# result must be identical() to the code they replace, kept below VERBATIM as
# the oracle (from master 2b66c5f6):
#   - ic_es_codigo_ic() (R/interco_module.R) against .filter_ic()'s mapply per
#     row: the logical keep, names included;
#   - dedupe_invoices() (R/data_pipeline.R) against its summarise() +
#     slice_head() version: the whole result (columns, types, order, NA,
#     class) AND its [DEDUPE] messages;
# on hand-written edge cases and 300 random scenarios each (NA, "", spaces,
# tabs, case, IC codes of another company, factor and numeric codes, named
# and unnamed initials; exact copies and near copies, NA/NaN/0/-0 balances,
# missing key columns, C-locale order, accents, data.frame and tibble).
# Mutants of the new code (no trimws, no toupper, NA as "NA", another
# company's codes, names dropped; dedupe keeping the wrong copy, out of group
# order, NA counted as a balance, copies flagged without different balances)
# must each fail somewhere.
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
TXT <- c(cargar("R/interco_module.R", "ic_es_codigo_ic"), cargar("R/data_pipeline.R", "dedupe_invoices"))
ok("the two functions load", is.function(ic_es_codigo_ic) && is.function(dedupe_invoices) && length(TXT) == 2L)

# ── The oracles: master 2b66c5f6, verbatim ──────────────────────────────────
# .filter_ic()'s keep (R/interco_module.R:153-156), as a function of its free
# variables.
.ic_keep_mapply <- function(ini_vec, code_vec, ic_codes, slot) {
          mapply(function(ini, code) {
            if (is.na(ini) || !nzchar(ini %||% "")) return(FALSE)
            toupper(trimws(code %||% "")) %in% (ic_codes[[ini]][[slot]] %||% character())
          }, ini_vec, code_vec)
}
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

# ── Scenarios: ic_es_codigo_ic ──────────────────────────────────────────────
INIS  <- c("NRS", "NLM", "NWG", "HUB", "TRK")
POOL  <- c("C001", "C002", "C010", "P001", "P002", "P777", "123", "45", "C 001", "CÑ01", "c001x")
OTROS <- c("C999", "PROV1", "X", "P0001")
gen_ic_codes <- function() {
  inis <- sample(INIS, sample(1:5, 1))
  r <- lapply(inis, function(i) {
    elegir <- function() {
      v <- sample(POOL, sample(0:4, 1), replace = TRUE)
      # A registry prefix "" with a code NA or "" gives "NA" / "" (paste0).
      if (runif(1) < 0.2) v <- c(v, sample(c("", "NA"), 1))
      v
    }
    list(ar = elegir(), ap = elegir())
  })
  names(r) <- inis
  r
}
gen_ic <- function() {
  icc <- gen_ic_codes()
  n <- if (runif(1) < 0.3) sample(1:5, 1) else sample(6:400, 1)
  ini <- sample(c(names(icc), "ZZZ", NA, ""), n, replace = TRUE)
  if (runif(1) < 0.6) names(ini) <- sample(c("Networks SA", "Hub SA", NA), n, replace = TRUE)   # inv_map[df$Empresa]
  cod <- sample(c(unlist(icc, use.names = FALSE), POOL, OTROS), n, replace = TRUE)
  d <- runif(n)
  i <- which(d < 0.15); cod[i] <- tolower(cod[i])
  i <- which(d >= 0.15 & d < 0.30)
  cod[i] <- paste0(sample(c(" ", "  ", "\t", "\n "), length(i), TRUE), cod[i], sample(c("", " ", "\t", "\r\n"), length(i), TRUE))
  cod[d >= 0.30 & d < 0.37] <- NA
  cod[d >= 0.37 & d < 0.42] <- ""
  cod[d >= 0.42 & d < 0.45] <- "NA"
  t <- runif(1)
  cod <- if (t < 0.10) factor(cod) else if (t < 0.15) suppressWarnings(as.numeric(cod)) else cod
  list(ini = ini, cod = cod, icc = icc, slot = sample(c("ar", "ap"), 1))
}
ICC_A <- list(NRS = list(ar = c("C001", "C002"), ap = c("P001")), NLM = list(ar = c("C010"), ap = character()),
              HUB = list(ar = c("", "NA"), ap = c("123")))
IC_MANO <- list(
  uno_normalizado   = list(ini = "NRS", cod = " c001\t", icc = ICC_A, slot = "ar"),
  ini_na_y_vacia    = list(ini = c(NA, "", "NRS"), cod = c("C001", "C001", "C001"), icc = ICC_A, slot = "ar"),
  todo_na           = list(ini = c(NA_character_, NA_character_), cod = c(NA_character_, NA_character_), icc = ICC_A, slot = "ar"),
  cod_na_con_vacio  = list(ini = c("HUB", "HUB", "HUB"), cod = c(NA, "", "na"), icc = ICC_A, slot = "ar"),
  codigo_de_otra    = list(ini = c("NLM", "NRS"), cod = c("C001", "C010"), icc = ICC_A, slot = "ar"),
  sin_filas         = list(ini = character(), cod = character(), icc = ICC_A, slot = "ar"),
  ini_ausente       = list(ini = c("ZZZ", "NRS"), cod = c("C001", "C001"), icc = ICC_A, slot = "ar"),
  ranura_vacia      = list(ini = c("NLM", "NLM"), cod = c("P001", ""), icc = ICC_A, slot = "ap"),
  ap_contra_ar      = list(ini = c("NRS", "NRS"), cod = c("P001", "C001"), icc = ICC_A, slot = "ap"),
  factor            = list(ini = c("NRS", "NRS", "NRS"), cod = factor(c(" c002", NA, "C001")), icc = ICC_A, slot = "ar"),
  numerico          = list(ini = c("HUB", "HUB"), cod = c(123, NA), icc = ICC_A, slot = "ap"),
  ini_con_nombres   = list(ini = c(`Networks SA` = "NRS", `NA` = NA, Hub = "HUB"), cod = c("C001", "C001", "NA"), icc = ICC_A, slot = "ar"),
  nombres_na        = list(ini = setNames(c("NRS", NA), c("Networks SA", NA)), cod = c("C002", "C002"), icc = ICC_A, slot = "ar"),
  espacio_interno   = list(ini = c("NRS", "NRS"), cod = c("C 001", "C001 "), icc = ICC_A, slot = "ar"))

set.seed(1313)
IC_AZAR <- replicate(300, gen_ic(), simplify = FALSE)
IC_TODOS <- c(IC_MANO, IC_AZAR)
IC_ORACULO <- lapply(IC_TODOS, function(s) con_mensajes(.ic_keep_mapply(s$ini, s$cod, s$icc, s$slot)))
ic_difiere <- function(f, casos = seq_along(IC_TODOS)) {
  for (k in casos) {
    s <- IC_TODOS[[k]]
    if (!identical(IC_ORACULO[[k]], con_mensajes(f(s$ini, s$cod, s$icc, s$slot)))) return(k)
  }
  0L
}
for (nm in names(IC_MANO)) {
  k <- match(nm, names(IC_TODOS))
  ok(sprintf("ic_es_codigo_ic: %s, identical() to the mapply", nm), ic_difiere(ic_es_codigo_ic, k) == 0L)
}
k <- ic_difiere(ic_es_codigo_ic, length(IC_MANO) + seq_along(IC_AZAR))
ok(sprintf("ic_es_codigo_ic: 300 random scenarios identical() to the mapply%s", if (k) paste0(" (first difference: #", k - length(IC_MANO), ")") else ""),
   k == 0L)
ok("the random scenarios do reach every case (IC rows, non-IC rows, NA codes, factor, numeric, named)",
   sum(vapply(IC_ORACULO, function(o) sum(o$valor %in% TRUE), 0)) > 500 &&
     sum(vapply(IC_ORACULO, function(o) sum(o$valor %in% FALSE), 0)) > 5000 &&
     any(vapply(IC_AZAR, function(s) is.factor(s$cod), TRUE)) && any(vapply(IC_AZAR, function(s) is.numeric(s$cod), TRUE)) &&
     any(vapply(IC_AZAR, function(s) !is.null(names(s$ini)), TRUE)) && any(vapply(IC_AZAR, function(s) anyNA(s$cod), TRUE)))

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
ok(".filter_ic() calls ic_es_codigo_ic() and has no mapply() left",
   length(cuerpo) > 0L && any(grepl("ic_es_codigo_ic(df$.ini, df[[code_col]], ic_codes, slot)", cuerpo, fixed = TRUE)) &&
     !any(grepl("mapply(", cuerpo, fixed = TRUE)))
ok("dedupe_invoices() has no summarise() nor slice_head() left",
   !any(grepl("summarise|slice_head", deparse(body(dedupe_invoices)))))

# ── Mutants: each must fail the equivalence somewhere ───────────────────────
mutante <- function(texto, de, a) {
  n <- lengths(regmatches(texto, gregexpr(de, texto, fixed = TRUE)))
  if (n != 1L) stop("mutant anchor found ", n, " times: ", de)
  eval(parse(text = sub(de, a, texto, fixed = TRUE), keep.source = FALSE)[[1]][[3]], globalenv())
}
MUT_IC <- list(
  `without trimws`            = c("cod <- base::trimws(codigos)", "cod <- as.character(codigos)"),
  `without toupper`           = c("cod <- base::toupper(cod)", "cod <- cod"),
  `NA code read as "NA"`      = c("cod[is.na(codigos)] <- \"\"", "cod[is.na(codigos)] <- \"NA\""),
  `another company's codes`   = c("(ic_codes[[u]][[slot]] %||% character())", "unlist(lapply(ic_codes, `[[`, slot))"),
  `mapply's names dropped`    = c("if (!is.null(nombres)) names(r) <- nombres", "NULL"))
for (nm in names(MUT_IC))
  ok(sprintf("mutant caught -- ic_es_codigo_ic %s", nm),
     ic_difiere(mutante(TXT$ic_es_codigo_ic, MUT_IC[[nm]][1], MUT_IC[[nm]][2])) > 0L)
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
