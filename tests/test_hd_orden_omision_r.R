# =============================================================================
# tests/test_hd_orden_omision_r.R
# Luis (2026-12-21): «se suponía que estaba en orden de montos». A table can
# be born sorted: hd_registro's `orden = list(campo, dir)`. The day's table
# (detalle_dia_resumen) comes sorted by Importe, largest first -- with its
# groups (Empresa, Parte), sorting by the summed column orders the groups by
# their total (hdtable.js, agrupar()). The server sends it in the data
# message ($orden); a table without a default sends exactly what it sent.
# The browser side (the arrow, the rows' order, the user's click winning):
# test_dia_hd_chromote.R.
# Run from project root:  Rscript tests/test_hd_orden_omision_r.R
# =============================================================================
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/i18n.R"); source("R/hd_registro.R"); source("R/hd_piezas.R"); source("R/monedas.R"); source("R/hd_columnas.R")
source("R/hd_table.R")
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (e in parse("R/dia_module.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("dia_columnas"))) eval(e)

.pass <- 0L; .fail <- 0L
ok <- function(label, cond) {
  cond <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
falla <- function(expr, patron) {
  m <- tryCatch({ force(expr); "" }, error = function(e) conditionMessage(e))
  nzchar(m) && grepl(patron, m, fixed = TRUE)
}

cat("=== test_hd_orden_omision_r ===\n")
# ── 1. The registry ──────────────────────────────────────────────────────────
ok("1.1 the day's table is born sorted by ImporteVer, largest first",
   identical(hd_registro$detalle_dia_resumen$orden, list(campo = "ImporteVer", dir = "desc")))
ok("1.2 ImporteVer is the day's real money column (dia_columnas)",
   "ImporteVer" %in% vapply(dia_columnas(), function(c) c$campo, character(1)))
piezas_dia <- hd_piezas_de("detalle_dia_resumen", "adjuntos")
ok("1.3 its payload: list(campo = 'ImporteVer', dir = -1)",
   identical(hd_orden_payload("detalle_dia_resumen", dia_columnas(), piezas_dia), list(campo = "ImporteVer", dir = -1L)))
ok("1.4 a table without `orden` (vencidos): NULL",
   is.null(hd_orden_payload("vencidos", dia_columnas(), hd_piezas_de("vencidos"))))
ok("1.5 columns without the field (a test's own): NULL, no error",
   is.null(hd_orden_payload("detalle_dia_resumen", list(col_texto("Parte", "tablas.facturas.parte")), piezas_dia)))

# ── 2. A badly written entry stops at once ──────────────────────────────────
real <- hd_registro$detalle_dia_resumen
probar <- function(orden, piezas = piezas_dia) {
  hd_registro$detalle_dia_resumen$orden <<- orden
  on.exit(hd_registro$detalle_dia_resumen <<- real)
  hd_orden_payload("detalle_dia_resumen", dia_columnas(), piezas)
}
ok("2.1 dir other than asc/desc stops", falla(probar(list(campo = "ImporteVer", dir = "mayor")), "must be list(campo"))
ok("2.2 no campo stops", falla(probar(list(dir = "desc")), "must be list(campo"))
ok("2.3 an unknown name stops", falla(probar(list(campo = "ImporteVer", sentido = "desc")), "must be list(campo"))
ok("2.4 without the piece 'ordenar' it stops", falla(probar(list(campo = "ImporteVer"), setdiff(piezas_dia, "ordenar")), "needs the piece 'ordenar'"))
ok("2.5 dir omitted is ascending", identical(probar(list(campo = "ImporteVer"))$dir, 1L))
ok("... and the registry is untouched after the probes", identical(hd_registro$detalle_dia_resumen, real))

# ── 3. The data message ──────────────────────────────────────────────────────
d <- data.frame(id = c("a", "b"), Empresa = "NTS", Parte = c("UNO", "DOS"), Referencia = "", Documento = c("1", "2"),
                FechaOriginal = as.Date(NA), Movida = "", ImporteVer = c(10, 20), Moneda = "MXN", Etiqueta = "",
                Origen = "sap", stringsAsFactors = FALSE)
mensajes <- list()
srv <- function(id) moduleServer(id, function(input, output, session) {
  rs <- session$rootScope()
  unlockBinding("sendCustomMessage", rs)
  rs$sendCustomMessage <- function(type, message) mensajes[[length(mensajes) + 1L]] <<- list(type = type, msg = message)
  hd_table_server("dia", tabla = "detalle_dia_resumen", datos = reactive(d), columnas = dia_columnas(), piezas = "adjuntos")
  hd_table_server("ven", tabla = "vencidos", datos = reactive(d), columnas = dia_columnas())
})
datos_de <- function(t) Filter(function(m) identical(m$type, "hdt-datos") && grepl(paste0(t, "-hdt$"), m$msg$id), mensajes)
testServer(srv, {
  session$flushReact()
  dia <- datos_de("dia"); ven <- datos_de("ven")
  ok("3.1 the day's data message carries orden = ImporteVer, -1",
     length(dia) >= 1L && identical(dia[[length(dia)]]$msg$orden, list(campo = "ImporteVer", dir = -1L)))
  ok("3.2 a table without a default: no 'orden' in its message (nothing else changes)",
     length(ven) >= 1L && !"orden" %in% names(ven[[length(ven)]]$msg))
})

# ── 4. The browser keeps the user's choice ───────────────────────────────────
js <- paste(readLines("www/hdtable.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("4.1 hdtable.js applies msg.orden only while the user hasn't sorted (st.ordenElegido)",
   grepl("if (msg.orden && !st.ordenElegido)", js, fixed = TRUE) && grepl("st.ordenElegido = true;", js, fixed = TRUE))
ok("4.2 the page asks for the new hdtable.js (cache version above 52)",
   as.integer(sub(".*hdtable\\.js\\?v=([0-9]+).*", "\\1", paste(readLines("R/hd_table.R", warn = FALSE), collapse = " "))) > 52L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
