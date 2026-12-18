# =============================================================================
# tests/test_t195_interco_regla_unica.R
# T195 (Luis, 2026-12-17): Intercompany asks the ONE intercompany rule of every
# other screen (Calendario, Panorama, Vencidos, Búsqueda, flujo, avisos):
# apply_ic_filter() with the registry's codes of the whole group, its RFCs
# (both ways) and the companies' identity (T47/T90). Until T195 it asked only
# whether a row's code was one of ITS OWN company's registered codes, so the
# same invoice could be IC in the Calendar and not in Intercompany.
#
# On the REAL intercoServer() (testServer), over SAP snapshots in NTS's and
# NCS's books, with a registry (codes + RFCs) and an empresas table:
#   1  an invoice IC only by RFC (its code is not registered) shows up
#   2  an invoice IC only by code (no RFC) shows up
#   3  a code registered under ANOTHER company of the group is IC too
#   4  a third party (code and RFC unknown) does not
#   5  a registered code with a third party's RFC does not (RFC beats code)
#   6  a group company found only by identity (its RFC in empresas) shows up
#   7  a row whose Empresa is not in the company map does not
#   8  Intercompany's set is exactly apply_ic_filter(mode = "only")'s, the
#      Calendar's, over the group's books
#   9  the company pills still filter on the owning company
# Must FAIL at d518d675 (1, 3, 5, 6, 8).
# Run from project root:  Rscript --vanilla tests/test_t195_interco_regla_unica.R
# =============================================================================
cat("=== test_t195_interco_regla_unica ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })

.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else   { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat("   ", det, "\n") }
}
assign("%||%", function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x,
       envir = globalenv())

# The module and what it calls, as the Intercompany fixture app loads them
# (tests/helpers/interco_fixture_app.R); S3 is never reached: shared is fixed.
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% nombres)
      eval(e, envir = globalenv())
}
cargar("R/global.R", c("S3_KEYS", "S3_KEYS_CRITICAL", "is_erp_sourced"))
cargar("R/erp_connector_registry.R", "SAP_B1_ERP_TYPE")
if (file.exists("R/zona.R")) sys.source("R/zona.R", envir = globalenv())
cargar("R/vencidos_module.R", "facturas_ids")
for (f in c("R/tema_registro.R", "R/i18n.R", "R/monedas.R", "R/ppl_generator.R", "R/pagos_layouts.R", "R/hd_registro.R",
            "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/persistence.R", "R/empresas_identidad.R",
            "R/data_pipeline.R", "R/ic_mapa_llave.R", "R/treasury_map_module.R", "R/interco_module.R"))
  if (file.exists(f)) suppressMessages(sys.source(f, envir = globalenv()))
assign(".s3_read_with", function(...) stop("S3 no se toca en esta prueba"), envir = globalenv())
assign(".s3_write", function(...) stop("S3 no se toca en esta prueba"), envir = globalenv())
assign("log_action", function(...) invisible(NULL), envir = globalenv())
assign("puede", function(...) TRUE, envir = globalenv())
assign("puede_o_avisa", function(...) TRUE, envir = globalenv())

# ── The data ────────────────────────────────────────────────────────────────
CMAP <- c(NTS = "Networks Trucking Services", NCS = "Networks Crossdocking Services")
RFC_GRUPO <- "NTS010101AA1"                       # registered IC RFC (NTS's)
RFC_NCS   <- "NCS020202BB2"                       # NCS's RFC: only in empresas, not in the registry
REG <- list(ar_prefix = "C", ap_prefix = "P", rfcs = RFC_GRUPO,
            companies = list(NTS = list(ar = "1003", ap = character()),
                             NCS = list(ar = character(), ap = "1039")))
EMPRESAS <- data.frame(initials = c("NTS", "NCS"), razon_social = c("NETWORKS TRUCKING SERVICES SA DE CV",
                       "NETWORKS CROSSDOCKING SERVICES SA DE CV"), rfc = c(RFC_GRUPO, RFC_NCS),
                       deleted = FALSE, activa = TRUE, stringsAsFactors = FALSE)
hoy <- as.Date("2026-12-17")
fila <- function(empresa, doc, parte, rfc, cliente = NA, proveedor = NA)
  tibble(Documento = doc, Factura = doc, `Código de cliente` = cliente, `Código de proveedor` = proveedor,
         Parte = parte, RFC = rfc, `Fecha de contabilización` = hoy - 40, `Fecha de vencimiento` = hoy + 5,
         Moneda = "MXN", `Saldo vencido` = 1000, Empresa = empresa)
NCSn <- CMAP[["NCS"]]; NTSn <- CMAP[["NTS"]]
SNAP_AR <- bind_rows(
  fila(NCSn, "A-RFC",   "TRANSPORTES DEL NORTE SA",   RFC_GRUPO,      cliente = "C7777"),  # 1: only by RFC
  fila(NTSn, "A-COD",   "CLIENTE SIN RFC",            NA,             cliente = "C1003"),  # 2: only by code
  fila(NCSn, "A-OTRA",  "CLIENTE SIN RFC",            "",             cliente = "C1003"),  # 3: NTS's code in NCS's books
  fila(NTSn, "A-TER",   "CLIENTE EXTERNO SA",         "EXT990101ZZ9", cliente = "C5555"),  # 4: third party
  fila(NTSn, "A-RFCNO", "OTRO CLIENTE SA",            "OTR880808YY8", cliente = "C1003"),  # 5: code, third party's RFC
  fila(NTSn, "A-IDENT", "NETWORKS CROSSDOCKING SERVICES SA DE CV", RFC_NCS, cliente = "C8888"),  # 6: identity
  fila("Empresa Ajena SA", "A-AJENA", "CLIENTE SIN RFC", NA,          cliente = "C1003"))  # 7: not in the map
SNAP_AP <- bind_rows(
  fila(NTSn, "P-RFC", "PROVEEDOR CON RFC DEL GRUPO", RFC_GRUPO,      proveedor = "P0001"),
  fila(NTSn, "P-COD", "PROVEEDOR SIN RFC",           NA,             proveedor = "P1039"),  # NCS's code in NTS's books
  fila(NTSn, "P-TER", "PROVEEDOR EXTERNO SA",        "EXT990101ZZ9", proveedor = "P9999"))

correr <- function(emp_sel = character()) {
  shared <- list(
    interco_v2 = reactiveVal(REG), company_map = reactiveVal(CMAP),
    sap_data = reactiveVal(list(AR = SNAP_AR, AP = SNAP_AP)),
    empresa_sel = reactiveVal(emp_sel), empresas_db = reactiveVal(EMPRESAS),
    bancos_confirmados = reactiveVal(tibble()), papelera_rv = reactiveVal(tibble()),
    abonos_db = reactiveVal(tibble()), pagar_hoy_db = reactiveVal(tibble()),
    ic_map_target = reactiveVal(NULL), current_user = function() "dev",
    effective_client_id = function() "fixture", home_client_id = function() "fixture")
  out <- NULL
  suppressMessages(suppressWarnings(
    testServer(intercoServer, args = list(shared = shared), {
      session$flushReact()
      out <<- ic_invoices()
    })))
  out
}
docs <- function(x) sort(c(x$ar$Documento, x$ar_pagadas$Documento, x$ap$Documento, x$ap_pagadas$Documento))

r <- correr()
d <- docs(r)
det <- paste("salen:", paste(d, collapse = ", "))
ok("0 intercoServer() real carga Intercompany", is.list(r) && length(d) > 0L, det)
ok("1 una factura IC solo por RFC (su código no está registrado) sale en Intercompany", all(c("A-RFC", "P-RFC") %in% d), det)
ok("2 una factura IC solo por código (sin RFC) sale", "A-COD" %in% d, det)
ok("3 un código registrado en OTRA empresa del grupo es IC también (A-OTRA, P-COD)", all(c("A-OTRA", "P-COD") %in% d), det)
ok("4 la de un tercero (código y RFC desconocidos) no sale", !any(c("A-TER", "P-TER") %in% d), det)
ok("5 un código registrado con el RFC de un tercero no sale (el RFC manda)", !"A-RFCNO" %in% d, det)
ok("6 una empresa del grupo que solo reconoce la identidad (su RFC en empresas) sale", "A-IDENT" %in% d, det)
ok("7 una fila de una empresa fuera del mapa no sale", !"A-AJENA" %in% d, det)
ok("7b exactamente esas: A-COD, A-IDENT, A-OTRA, A-RFC, P-COD, P-RFC",
   identical(d, sort(c("A-COD", "A-IDENT", "A-OTRA", "A-RFC", "P-COD", "P-RFC"))), det)

# 8: the Calendar's rule (ledger_module.R's call shape) over the group's books
regla <- function(df, ledger) {
  col <- if (ledger == "AR") "Código de cliente" else "Código de proveedor"
  df <- df[df$Empresa %in% CMAP, , drop = FALSE]
  suppressMessages(apply_ic_filter(df, "only", col, ic_codes = build_ic_fullcodes(REG, ledger),
                                   ic_rfcs = REG$rfcs, cmap = CMAP, empresas = EMPRESAS))$Documento
}
ok("8 el conjunto de Intercompany es el de apply_ic_filter(mode = \"only\"), el del Calendario, en AR y en AP",
   identical(sort(c(r$ar$Documento, r$ar_pagadas$Documento)), sort(regla(SNAP_AR, "AR"))) &&
     identical(sort(c(r$ap$Documento, r$ap_pagadas$Documento)), sort(regla(SNAP_AP, "AP"))), det)
ok("8b las filas IC llevan .ini de su empresa y su Ledger",
   identical(sort(unique(r$ar$.ini)), c("NCS", "NTS")) && all(r$ap$.ini == "NTS") &&
     all(r$ar$Ledger == "AR") && all(r$ap$Ledger == "AP"))

r2 <- correr(emp_sel = NCSn)
d2 <- docs(r2)
ok("9 con la píldora de NCS solo salen las de los libros de NCS (A-RFC, A-OTRA)",
   identical(d2, c("A-OTRA", "A-RFC")), paste("salen:", paste(d2, collapse = ", ")))

cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
