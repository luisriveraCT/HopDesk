# =============================================================================
# tests/test_filter_ic_prefijo.R
# PENDIENTES 347: Intercompany's per-company CardCode sets
# (ic_codigos_por_empresa(), R/interco_module.R) hold only codes the registry
# really has. paste0("C", character()) is "C": every company without codes
# used to get the set {"C"} ({"P"} in AP), which marked a partner whose code
# is the bare prefix as IC.
# T195 (Luis, 2026-12-17): Intercompany no longer asks its own per-company
# sets row by row (ic_es_codigo_ic() is gone); it asks the one IC rule of
# every screen, apply_ic_filter() with build_ic_fullcodes(): the registry's
# codes of the WHOLE group. ic_codigos_por_empresa() stays for app.R's
# manual-entry supplier match.
#   A  the sets (pure), and the rows under the one rule: the default registry
#      gives no IC row, not even a partner coded "C"/"P"; a code registered
#      under any company is IC in every company's books
#   B  against the old builder (8764cde2, verbatim, as the oracle) on 300
#      random registries and ledgers: the same sets wherever a company has
#      codes; the one rule's rows are the old union of the group's sets
#      without the bare prefix
#   C  the app uses it: .load_ic_data() asks apply_ic_filter() with
#      build_ic_fullcodes(); app.R's manual-entry match keeps
#      ic_codigos_por_empresa(); ic_es_codigo_ic() exists nowhere
# Run from project root:  Rscript --vanilla tests/test_filter_ic_prefijo.R
# =============================================================================
cat("=== test_filter_ic_prefijo ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat(det, sep = "\n") }
}

# ic_codigos_por_empresa() from R/interco_module.R, and the one IC rule
# (apply_ic_filter(), build_ic_fullcodes(), normalize_code()), without the app.
.trae <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% nombres)
      eval(e, globalenv())
}
.trae("R/interco_module.R", c("ic_es_codigo_ic", "ic_codigos_por_empresa"))
.trae("R/data_pipeline.R", c("apply_ic_filter", "build_ic_fullcodes"))
.trae("R/persistence.R", "normalize_code")
ok("A0 R/interco_module.R define ic_codigos_por_empresa() y ya no ic_es_codigo_ic(); la regla única está a la mano",
   exists("ic_codigos_por_empresa", mode = "function") && !exists("ic_es_codigo_ic") &&
     exists("apply_ic_filter", mode = "function") && exists("build_ic_fullcodes", mode = "function") &&
     exists("normalize_code", mode = "function"))
if (.fail) { cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail)); quit(status = 1L, save = "no") }

CMAP <- c(NTS = "Networks TS", NL = "Networks Logistics", NG = "Networks G")
# Which rows the one rule calls IC, as .load_ic_data() asks it (no RFCs, no
# identity table: the registry's codes only). Parte is a third party's name,
# so the name fallback (no registry at all) never marks a row.
regla <- function(cod, reg, ledger) {
  col <- if (ledger == "AR") "C\u00f3digo de cliente" else "C\u00f3digo de proveedor"
  df <- data.frame(Parte = rep("TERCERO SA DE CV", length(cod)), stringsAsFactors = FALSE)
  df[[col]] <- cod
  df$.fila <- seq_along(cod)
  r <- suppressMessages(apply_ic_filter(df, mode = "only", code_col = col,
                                        ic_codes = build_ic_fullcodes(reg, ledger), ic_rfcs = character(),
                                        cmap = CMAP, empresas = NULL))
  df$.fila %in% r$.fila
}
# The old row rule (ic_es_codigo_ic() / the mapply before PERF13): a row is IC
# when its code is in ITS company's set.
fila_vieja <- function(ini, cod, sets, slot) {
  c2 <- toupper(trimws(ifelse(is.na(cod), "", cod)))
  vapply(seq_along(ini), function(i)
    !is.na(ini[i]) && nzchar(ini[i]) && c2[i] %in% (sets[[ini[i]]][[slot]] %||% character()), logical(1))
}

# The oracle: .load_ic_data()'s sets at 8764cde2, verbatim.
viejo <- function(reg, cmap_ini) {
  ar_pre <- toupper(reg$ar_prefix %||% "C")
  ap_pre <- toupper(reg$ap_prefix %||% "P")
  ic_codes <- lapply(cmap_ini, function(ini) {
    list(
      ar = paste0(ar_pre, reg$companies[[ini]]$ar %||% character()),
      ap = paste0(ap_pre, reg$companies[[ini]]$ap %||% character())
    )
  })
  names(ic_codes) <- cmap_ini
  ic_codes
}
POR_OMISION <- list(ar_prefix = "C", ap_prefix = "P", companies = list())   # app.R:1556
INI <- c("NTS", "NL", "NG")

cat("== A. los conjuntos ==\n")
s0 <- ic_codigos_por_empresa(POR_OMISION, INI)
ok("A1 con el registro por omisión, cada empresa tiene conjuntos vacíos (antes: {\"C\"} y {\"P\"})",
   identical(names(s0), INI) && all(lengths(unlist(s0, recursive = FALSE)) == 0L) &&
     identical(viejo(POR_OMISION, INI)$NL, list(ar = "C", ap = "P")))
ini <- c("NTS", "NL", "NL", NA); cod <- c("C", "c ", "C1027", "C")
ok("A2 un socio de código «C» (AR) o «P» (AP) no sale IC con el registro por omisión",
   !any(regla(cod, POR_OMISION, "AR")) && !any(regla(c("P", "p", "P0045", "P"), POR_OMISION, "AP")),
   paste(capture.output(print(regla(cod, POR_OMISION, "AR"))), collapse = "\n"))
ok("A2b (y con los conjuntos viejos sí salía: es el hueco que se cerró)",
   any(fila_vieja(ini, cod, viejo(POR_OMISION, INI), "ar")))
REAL <- list(ar_prefix = "C", ap_prefix = "P",
             companies = list(NTS = list(ar = c("1027", "1047"), ap = "0045"), NL = list(ar = character(), ap = NULL)))
s1 <- ic_codigos_por_empresa(REAL, INI)
ok("A3 con un registro real, cada empresa recibe sus códigos con su prefijo; la que no tiene, nada",
   identical(s1$NTS, list(ar = c("C1027", "C1047"), ap = "P0045")) &&
     identical(s1$NL, list(ar = character(), ap = character())) &&
     identical(s1$NG, list(ar = character(), ap = character())))
k <- regla(c(" C1027 ", "C9999", "C1027", "C", NA, ""), REAL, "AR")
ok("A4 filas con la regla única: el código de NTS es IC (espacios aparte); «C» solo, vacío o NA no",
   identical(k, c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE)), paste(k, collapse = " "))
ok("A4b T195: un código registrado para NTS es IC también en los libros de NL (antes no: solo los de la propia empresa)",
   regla("C1027", REAL, "AR") && !fila_vieja("NL", "C1027", s1, "ar"))
ok("A4c en AP igual: P0045 es IC en cualquier empresa; P0046 no",
   identical(regla(c("P0045", "P0045 ", "P0046"), REAL, "AP"), c(TRUE, TRUE, FALSE)))
ok("A5 prefijos propios del registro, en mayúsculas como antes (\"cl\" -> \"CL1027\")",
   identical(ic_codigos_por_empresa(list(ar_prefix = "cl", ap_prefix = "pr", companies = list(NTS = list(ar = "1027", ap = "7"))), "NTS")$NTS,
             list(ar = "CL1027", ap = "PR7")))
ok("A6 un registro sin `companies` (formato viejo) o sin prefijos no falla y da conjuntos vacíos",
   all(lengths(unlist(ic_codigos_por_empresa(list(ar_clients = "C1"), INI), recursive = FALSE)) == 0L) &&
     identical(ic_codigos_por_empresa(list(companies = list(NTS = list(ar = "1"))), "NTS")$NTS$ar, "C1"))
ok("A7 sin empresas, una lista vacía con nombres", identical(ic_codigos_por_empresa(POR_OMISION, character()), stats::setNames(list(), character())))

cat("\n== B. contra el armado viejo (300 registros al azar) ==\n")
set.seed(347)
malos_conj <- malos_filas <- 0L; vistos_prefijo <- vistos_grupo <- 0L
for (r in 1:300) {
  inis <- sample(c("NTS", "NL", "NG", "NCS", "NRS"), sample(1:5, 1))
  comp <- list()
  for (i in inis) if (runif(1) < 0.7) comp[[i]] <- list(
    ar = if (runif(1) < 0.6) as.character(sample(1000:1100, sample(1:4, 1))) else character(),
    ap = if (runif(1) < 0.6) sprintf("%04d", sample(1:60, sample(1:4, 1))) else NULL)
  reg <- list(ar_prefix = sample(c("C", "c", "CL"), 1), ap_prefix = sample(c("P", "PR"), 1), companies = comp)
  nuevo <- ic_codigos_por_empresa(reg, inis); ant <- viejo(reg, inis)
  for (i in inis) for (sl in c("ar", "ap")) {
    pre <- toupper(if (sl == "ar") reg$ar_prefix else reg$ap_prefix)
    esperado <- if (identical(ant[[i]][[sl]], pre)) character() else ant[[i]][[sl]]
    if (!identical(nuevo[[i]][[sl]], esperado)) malos_conj <- malos_conj + 1L
  }
  n <- 40
  fila_ini <- sample(c(inis, NA, ""), n, replace = TRUE)
  pres <- toupper(c(reg$ar_prefix, reg$ap_prefix))
  todos <- unique(unlist(ant, use.names = FALSE))
  fila_cod <- sample(c(todos, pres, "C0001", NA, ""), n, replace = TRUE)
  for (sl in c("ar", "ap")) {
    pre <- pres[if (sl == "ar") 1 else 2]
    # the oracle: the old sets of ALL the group, without the bare prefix
    grupo <- setdiff(unique(unlist(lapply(ant, `[[`, sl), use.names = FALSE)), pre)
    c2 <- toupper(trimws(ifelse(is.na(fila_cod), "", fila_cod)))
    kn <- regla(fila_cod, reg, if (sl == "ar") "AR" else "AP")
    ko <- fila_vieja(fila_ini, fila_cod, ant, sl)
    solo_prefijo <- c2 == pre
    vistos_prefijo <- vistos_prefijo + sum(solo_prefijo & ko)
    vistos_grupo   <- vistos_grupo + sum(kn & !ko)
    if (!identical(kn, c2 %in% grupo)) malos_filas <- malos_filas + 1L
  }
}
ok("B1 mismos conjuntos que antes donde la empresa tiene códigos; vacío donde antes era el prefijo solo",
   malos_conj == 0L, sprintf("  %d conjuntos distintos", malos_conj))
ok(sprintf("B2 las filas IC de la regla única son la unión de los conjuntos viejos de todo el grupo, sin el prefijo solo (%d filas de prefijo solo que antes salían)", vistos_prefijo),
   malos_filas == 0L && vistos_prefijo > 0L, sprintf("  %d escenarios distintos", malos_filas))
ok(sprintf("B3 T195: hay filas IC por un código de otra empresa del grupo, que antes no salían (%d)", vistos_grupo),
   vistos_grupo > 0L)

cat("\n== C. la app lo usa ==\n")
ic_txt <- readLines("R/interco_module.R", warn = FALSE, encoding = "UTF-8")
app_txt <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
codigo <- function(x) sub("#.*$", "", x)   # comments aside
ok("C1 .load_ic_data() pregunta la regla única: apply_ic_filter(mode = \"only\") con build_ic_fullcodes(reg, ledger), los RFCs y la identidad",
   any(grepl("apply_ic_filter(df, mode = \"only\"", ic_txt, fixed = TRUE)) &&
     any(grepl("ic_codes = build_ic_fullcodes(reg, ledger), ic_rfcs = ic_rfcs", ic_txt, fixed = TRUE)) &&
     any(grepl("empresas = empresas", ic_txt, fixed = TRUE)) &&
     any(grepl("empresas <- isolate(ic_empresas_de(shared))", ic_txt, fixed = TRUE)))
ok("C1b el módulo ya no usa ic_codigos_por_empresa() (solo la define) y ic_es_codigo_ic() no existe en R/ ni en app.R",
   !any(grepl("ic_codigos_por_empresa(", codigo(ic_txt), fixed = TRUE)) &&
     !any(vapply(c(list.files("R", "\\.R$", full.names = TRUE), "app.R"), function(f)
       any(grepl("ic_es_codigo_ic", codigo(readLines(f, warn = FALSE, encoding = "UTF-8")), fixed = TRUE)), logical(1))))
ok("C2 .filter_ic() ya no tiene has_any_codes ni la rama por nombre (Parte contra el nombre corto)",
   !any(grepl("has_any_codes|company_names_up|name-fallback", codigo(ic_txt))))
ok("C3 fuera de ic_codigos_por_empresa(), interco_module.R ya no pega el prefijo con paste0 a los códigos del registro",
   !any(grepl("paste0\\((ar_pre|ap_pre)", codigo(ic_txt))))
ok("C4 la sugerencia de proveedor de la captura manual (app.R) usa ic_codigos_por_empresa(), sin paste0 del prefijo",
   any(grepl("ic_codigos_por_empresa(registry, empresa_init)", app_txt, fixed = TRUE)) &&
     !any(grepl("paste0(prefix, registry$companies", codigo(app_txt), fixed = TRUE)))
ok("C5 app.R carga R/interco_module.R (donde vive la función)", any(grepl("source(\"R/interco_module.R\")", app_txt, fixed = TRUE)))

cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
