# =============================================================================
# tests/test_filter_ic_prefijo.R
# PENDIENTES 347: Intercompany's per-company CardCode sets
# (ic_codigos_por_empresa(), R/interco_module.R) hold only codes the registry
# really has. paste0("C", character()) is "C": every company without codes
# used to get the set {"C"} ({"P"} in AP), which made .filter_ic()'s
# has_any_codes TRUE for any client with companies (its name fallback never
# ran, since the first commit) and marked a partner whose code is the bare
# prefix as IC.
#   A  the sets (pure): the default registry gives empty sets and no IC row,
#      not even a partner coded "C"/"P"; a real registry gives each company its
#      own prefixed codes; custom prefixes; a registry without `companies`
#   B  against the old builder (8764cde2, verbatim, as the oracle) on 300
#      random registries and ledgers: the same sets wherever a company has
#      codes, and the same IC rows except a partner coded with the bare prefix
#   C  the app uses it: .load_ic_data() and app.R's manual-entry supplier
#      match call ic_codigos_por_empresa(); has_any_codes and the name
#      fallback are gone from .filter_ic()
# Run from project root:  Rscript --vanilla tests/test_filter_ic_prefijo.R
# =============================================================================
cat("=== test_filter_ic_prefijo ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat(det, sep = "\n") }
}

# The two top-level functions of R/interco_module.R, without the module.
local({
  for (e in parse("R/interco_module.R", keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% c("ic_es_codigo_ic", "ic_codigos_por_empresa"))
      eval(e, globalenv())
})
ok("A0 R/interco_module.R define ic_codigos_por_empresa() e ic_es_codigo_ic()",
   exists("ic_codigos_por_empresa", mode = "function") && exists("ic_es_codigo_ic", mode = "function"))
if (.fail) { cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail)); quit(status = 1L, save = "no") }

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
ok("A2 un socio de código «C» (AR) o «P» (AP) ya no sale IC con el registro por omisión",
   !any(ic_es_codigo_ic(ini, cod, s0, "ar")) && !any(ic_es_codigo_ic(ini, c("P", "p", "P0045", "P"), s0, "ap")),
   paste(capture.output(print(ic_es_codigo_ic(ini, cod, s0, "ar"))), collapse = "\n"))
ok("A2b (y con los conjuntos viejos sí salía: es el hueco que se cierra)",
   any(ic_es_codigo_ic(ini, cod, viejo(POR_OMISION, INI), "ar")))
REAL <- list(ar_prefix = "C", ap_prefix = "P",
             companies = list(NTS = list(ar = c("1027", "1047"), ap = "0045"), NL = list(ar = character(), ap = NULL)))
s1 <- ic_codigos_por_empresa(REAL, INI)
ok("A3 con un registro real, cada empresa recibe sus códigos con su prefijo; la que no tiene, nada",
   identical(s1$NTS, list(ar = c("C1027", "C1047"), ap = "P0045")) &&
     identical(s1$NL, list(ar = character(), ap = character())) &&
     identical(s1$NG, list(ar = character(), ap = character())))
k <- ic_es_codigo_ic(c("NTS", "NTS", "NL", "NTS"), c("c1027 ", "C9999", "C1027", "C"), s1, "ar")
ok("A4 filas: el código de NTS es IC en NTS (mayúsculas y espacios aparte), no en NL; «C» solo no es IC",
   identical(unname(k), c(TRUE, FALSE, FALSE, FALSE)))
ok("A5 prefijos propios del registro, en mayúsculas como antes (\"cl\" -> \"CL1027\")",
   identical(ic_codigos_por_empresa(list(ar_prefix = "cl", ap_prefix = "pr", companies = list(NTS = list(ar = "1027", ap = "7"))), "NTS")$NTS,
             list(ar = "CL1027", ap = "PR7")))
ok("A6 un registro sin `companies` (formato viejo) o sin prefijos no falla y da conjuntos vacíos",
   all(lengths(unlist(ic_codigos_por_empresa(list(ar_clients = "C1"), INI), recursive = FALSE)) == 0L) &&
     identical(ic_codigos_por_empresa(list(companies = list(NTS = list(ar = "1"))), "NTS")$NTS$ar, "C1"))
ok("A7 sin empresas, una lista vacía con nombres", identical(ic_codigos_por_empresa(POR_OMISION, character()), stats::setNames(list(), character())))

cat("\n== B. contra el armado viejo (300 registros al azar) ==\n")
set.seed(347)
malos_conj <- malos_filas <- 0L; vistos_prefijo <- 0L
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
    kn <- ic_es_codigo_ic(fila_ini, fila_cod, nuevo, sl); ko <- ic_es_codigo_ic(fila_ini, fila_cod, ant, sl)
    pre <- pres[if (sl == "ar") 1 else 2]
    solo_prefijo <- toupper(trimws(ifelse(is.na(fila_cod), "", fila_cod))) == pre
    vistos_prefijo <- vistos_prefijo + sum(solo_prefijo & ko)
    if (!identical(unname(kn), unname(ko & !solo_prefijo))) malos_filas <- malos_filas + 1L
  }
}
ok("B1 mismos conjuntos que antes donde la empresa tiene códigos; vacío donde antes era el prefijo solo",
   malos_conj == 0L, sprintf("  %d conjuntos distintos", malos_conj))
ok(sprintf("B2 mismas filas IC que antes, salvo el código igual al prefijo solo (%d de esas filas en los escenarios)", vistos_prefijo),
   malos_filas == 0L && vistos_prefijo > 0L, sprintf("  %d escenarios distintos", malos_filas))

cat("\n== C. la app lo usa ==\n")
ic_txt <- readLines("R/interco_module.R", warn = FALSE, encoding = "UTF-8")
app_txt <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
codigo <- function(x) sub("#.*$", "", x)   # comments aside
ok("C1 .load_ic_data() arma ic_codes con ic_codigos_por_empresa(reg, names(cmap))",
   any(grepl("ic_codes <- ic_codigos_por_empresa(reg, names(cmap))", ic_txt, fixed = TRUE)))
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
