# =============================================================================
# tests/test_perf20_pasivos_perezosa.R
# PERF20 A. The Pasivos table is built when Pasivos is opened, never in an
# opening that does not show it. Before, an observe of the requisition clip
# (CM-E3b) read mapa_clip() -> long_df() -> pasivos_table_build_long() at
# every session's start (an observe is never suspended): ~7.4 s of a cold
# opening in prod's first [PERFIL] (2026-12-15), though the table itself
# waits to be seen (T102, options(hdt.esperar_vista = TRUE)). On the real
# module with testServer and a fake `shared` (as tests/test_pasivos_requisicion.R):
#   1. the session opens with the table not seen: nothing but an output (a
#      hidden one, in the app) runs build_long, and req_clip is never asked;
#   2. the table is seen: req_clip asked once with the orphan
#      provisions' ids; the orphan row carries its clip total, the rest 0;
#   3. a refresh that keeps the orphan ids: rebuilt, req_clip not asked
#      again; req_version() moving: asked again, once;
#   4. a new orphan provision: asked again with the new ids; 4b. the orphans
#      go and the same ones come back: asked again (as the reactiveVal did);
#   5. hidden again, the provisions change: nothing is built.
# Mutants (the observe back; no memory; memory blind to the version or to
# the ids; memory kept while there are no orphans) must each fail somewhere.
# Run from project root:  Rscript --vanilla tests/test_perf20_pasivos_perezosa.R
# =============================================================================
cat("=== test_perf20_pasivos_perezosa ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble); library(lubridate) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, envir = globalenv())
cargar("R/global.R", c("strip_accents", "fmt_money"))
source("R/monedas.R"); source("R/zona.R")
cargar("R/persistence.R", "confirmaciones_vigentes")
cargar("R/pasivos_observers.R", "isTRUE_safe")
cargar("R/pasivos_capabilities.R", c("PASIVOS_CAPABILITIES", "pasivos_autoriza"))
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/pasivos_schemas.R", "R/pasivos_table_pivot.R", "R/pasivos_table_styles.R",
            "R/pasivos_table_module.R", "R/pasivos_list_module.R",
            "R/forecasting_resolve.R", "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_deuda.R")) suppressMessages(source(f))
source("tests/helpers/hd_numero.R")
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
source("tests/helpers/pasivos_datos_prueba.R")
options(hdt.esperar_vista = TRUE)   # as app.R:47 (T102)

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
has_capability <- function(user, cap, empresa = NULL) TRUE
avisos_actividad <- function(...) invisible(TRUE)
permiso_nombre <- function(p) p
save_pasivos_provisions <- function(df, client_id, base = NULL) invisible(TRUE)
bump_sync_version <- function(...) invisible(NULL)
pasivos_log_audit <- function(...) invisible(NULL)
find_proveedor_matches <- function(...) NULL

# Every build of the long table is counted, except the ones an output asks
# for: testServer has no browser, so it renders every output; in the app
# Shiny suspends a hidden output (suspendWhenHidden), and the Pasivos tab's
# outputs are hidden while it is (the real browser:
# tests/test_perf20_pasivos_perezosa_chromote.R). What runs whether it is
# seen or not -- an observe, the T102 table -- is what this counts.
G <- new.env()
.build_real <- pasivos_table_build_long
pasivos_table_build_long <- function(...) {
  pila <- vapply(sys.calls(), function(x) paste(deparse(x[[1]]), collapse = ""), "")
  if (!any(pila == "renderFunc")) G$builds <- G$builds + 1L
  .build_real(...)
}

D <- pasivos_datos_prueba()
huerfanas <- sort(D$provisions$id[is.na(D$provisions$liability_id) & D$provisions$estado %in% "provisional"])
con_clip <- function(ids) data.frame(provision_id = intersect(ids, "p0"), total = rep(3L, length(intersect(ids, "p0"))))
nuevo_shared <- function() list(
  pasivos_provisions_db = reactiveVal(D$provisions), pasivos_liabilities_db = reactiveVal(D$liabilities),
  manual_inv = reactiveVal(D$manual_inv), bancos_confirmados = reactiveVal(D$bancos_confirmados),
  visible_initials = reactiveVal(D$visibles), empresa_sel = reactiveVal(D$visibles),
  proveedores_db = reactiveVal(NULL), current_user = reactiveVal("tester"), effective_client_id = function() "prueba",
  suppress_ledger_prov_refresh = reactiveVal(FALSE), company_map = reactive(c(NG = "Grupo")),
  req_version = reactiveVal(0L),
  req_clip = function(ids) { G$clips <- G$clips + 1L; G$clip_ids <- ids; con_clip(ids) },
  req_abrir_evidencia = function(pid) invisible(TRUE))

# The whole story on one session; what it saw goes to G.
historia <- function() {
  G$builds <- 0L; G$clips <- 0L; G$clip_ids <- NULL; G$r <- list()
  sh <- nuevo_shared()
  err <- tryCatch(suppressWarnings(suppressMessages(testServer(pasivos_table_module_server, args = list(shared = sh), {
    session$flushReact()
    G$r$abre <- c(builds = G$builds, clips = G$clips)                                   # 1
    session$setInputs(`tabla-hdt_vista` = list(v = 1L, n = 1L)); session$flushReact()
    f <- session$getReturned()$filas()
    G$r$vista <- c(builds = G$builds, clips = G$clips); G$r$ids <- G$clip_ids          # 2
    G$r$adj_huerfana <- f$.adjuntos[f$id == "orphan_p0"]; G$r$adj_resto <- f$.adjuntos[f$id != "orphan_p0"]
    p <- D$provisions; k <- which(!is.na(p$liability_id))[1]; p$amount_pago[k] <- p$amount_pago[k] + 1
    sh$pasivos_provisions_db(p); session$flushReact(); f2 <- session$getReturned()$filas()
    G$r$refresco <- c(builds = G$builds, clips = G$clips); G$r$reconstruida <- !identical(f2, f)   # 3
    sh$req_version(1L); session$flushReact(); invisible(session$getReturned()$filas())
    G$r$version <- c(builds = G$builds, clips = G$clips)
    p2 <- p[p$id == "p0", , drop = FALSE]; p2$id <- "p0b"; p2$fecha_efectiva <- p2$fecha_efectiva + 3
    p <- dplyr::bind_rows(p, p2)
    sh$pasivos_provisions_db(p); session$flushReact(); invisible(session$getReturned()$filas())
    G$r$nueva <- c(builds = G$builds, clips = G$clips); G$r$ids_nueva <- G$clip_ids     # 4
    sh$pasivos_provisions_db(p[!is.na(p$liability_id), , drop = FALSE]); session$flushReact()
    invisible(session$getReturned()$filas()); G$r$sin_huerfanas <- G$clips
    sh$pasivos_provisions_db(p); session$flushReact(); invisible(session$getReturned()$filas())
    G$r$vuelven <- G$clips                                                              # 4b
    session$setInputs(`tabla-hdt_vista` = list(v = 0L, n = 1L)); session$flushReact()
    n0 <- G$builds
    p$amount_pago[k] <- p$amount_pago[k] + 1; sh$pasivos_provisions_db(p); session$flushReact()
    G$r$oculta <- G$builds - n0                                                         # 5
  }))), error = function(e) conditionMessage(e))
  if (!is.null(err)) message("  testServer: ", err)
  G$r
}
# How many builds once the table is seen is not checked here: testServer's
# outputs (above) already built it, and the reactive keeps it.
chequeos <- function(r) c(
  abre    = identical(unname(r$abre), c(0L, 0L)),
  vista   = identical(r$vista[["clips"]], 1L) && identical(sort(r$ids), huerfanas) &&
              identical(r$adj_huerfana, 3L) && length(r$adj_resto) > 0L && all(r$adj_resto == 0L),
  refresco = isTRUE(r$reconstruida) && r$refresco[["clips"]] == 1L,
  version = r$version[["clips"]] == 2L,
  nueva   = r$nueva[["clips"]] == 3L && "p0b" %in% r$ids_nueva,
  vuelven = identical(r$sin_huerfanas, 3L) && identical(r$vuelven, 4L),
  oculta  = identical(r$oculta, 0L))

r <- historia()
c1 <- chequeos(r)
ok("1. the session opens, Pasivos not seen: build_long never runs, req_clip never asked", c1[["abre"]])
ok("2. Pasivos seen: req_clip asked once with the orphan ids; the orphan row carries its total, the rest 0", c1[["vista"]])
ok("3. a refresh with the same orphan ids: rebuilt, req_clip not asked again", c1[["refresco"]])
ok("3. req_version() moving: req_clip asked again, once", c1[["version"]])
ok("4. a new orphan provision: req_clip asked again, with it", c1[["nueva"]])
ok("4b. the orphans go and the same ones come back: req_clip asked again, as before PERF20 A", c1[["vuelven"]])
ok("5. hidden again, the provisions change: nothing is built", c1[["oculta"]])

# ── Mutants of the module ───────────────────────────────────────────────────
ex <- parse("R/pasivos_table_module.R", keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref")
i <- which(vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                    identical(as.character(e[[2]]), "pasivos_table_module_server"), logical(1)))
TXT <- paste(as.character(src[[i]]), collapse = "\n")
mutante <- function(de, a) {
  if (!grepl(de, TXT, fixed = TRUE)) return(NA)
  eval(parse(text = sub(de, a, TXT, fixed = TRUE)), globalenv())
  on.exit(eval(parse(text = TXT), globalenv()))
  !all(chequeos(historia()))   # TRUE = killed
}
M <- list(
  c("clip_memo <- new.env(parent = emptyenv())", "clip_memo <- new.env(parent = emptyenv()); shiny::observe(mapa_clip())",
    "the eager observe back"),
  c("if (identical(clip_memo$hay, TRUE) && identical", "if (FALSE && identical", "no memory: every rebuild reads S3 again"),
  c("identical(clip_memo$v, v)", "TRUE", "memory blind to req_version()"),
  c("identical(clip_memo$ids, ids)", "TRUE", "memory blind to the orphan ids"),
  c("{ clip_memo$hay <- FALSE; return(NULL) }", "return(NULL)", "the memory kept while there are no orphans"))
for (m in M) ok(sprintf("mutant killed: %s", m[3]), isTRUE(mutante(m[1], m[2])))
ok("the true module still passes after the mutants", all(chequeos(historia())))

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
