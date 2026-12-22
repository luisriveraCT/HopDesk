# =============================================================================
# tests/test_movil_f2_iniciales.R  (MÓVIL F2 punto 3) -- no Chrome
# Bancos' movements table showed each company's full name on a phone
# («Networks Trucking Services») and the name ate half the screen (Luis,
# 2026-12-18). col_empresa(iniciales_movil = shared$company_map()) sends each
# row's initials as `corto`; www/hdtable.js paints them only on a phone
# (esMovil(), <= 768 px). A laptop, sorting, copying and the bubble keep the
# full name. The Chrome check at 390 px is tests/test_movil_f2_iniciales_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_iniciales.R
# =============================================================================
cat("=== test_movil_f2_iniciales ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
`%||%` <- function(a, b) if (is.null(a)) b else a
suppressPackageStartupMessages(library(shiny))
for (f in c("R/i18n.R", "R/monedas.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R")) source(f)

mapa <- c(NTS = "Networks Trucking Services", NCS = "Networks Crossdocking Services", NR = "Networks Realtors")
x <- c("Networks Trucking Services", "Networks Realtors", "Otra Empresa SA", NA)
sin <- col_empresa("Empresa", "tablas.facturas.empresa")$valores(x)
con <- col_empresa("Empresa", "tablas.facturas.empresa", iniciales_movil = mapa)$valores(x)
ok("each row's initials travel as `corto` (\"\" when the company is not in the map)",
   identical(con$corto, c("NTS", "NR", "", "")))
ok("what a laptop shows, sorts and copies is unchanged (mostrar, orden, copiar)",
   identical(con$mostrar, sin$mostrar) && identical(con$orden, sin$orden) && identical(con$copiar, sin$copiar))
ok("no `completo` either: the laptop's bubble is as it was",
   is.null(con$completo) && is.null(sin$completo))
ok("without iniciales_movil the column is exactly as before (no `corto`)",
   is.null(sin$corto) && identical(names(sin), names(col_empresa("Empresa")$valores(x))))
ok("iniciales (initials everywhere, the day view) still wins: no `corto` with both",
   is.null(col_empresa("Empresa", iniciales = mapa, iniciales_movil = mapa)$valores(x)$corto))

js <- leer("www/hdtable.js")
ok("the engine reads `corto` from the server", grepl("corto: c.corto ? arr(c.corto) : null", js, fixed = TRUE))
ok("and paints it only on a phone, on any column that sends it (col_empresa or col_texto with iniciales_movil)",
   grepl("if (esMovil() && st.celdas[j].corto && st.celdas[j].corto[i]) v = st.celdas[j].corto[i];", js, fixed = TRUE))
ok("the bubble still takes the full name (completo or mostrar, never corto)",
   grepl("(st.celdas[j].completo && st.celdas[j].completo[i]) || st.celdas[j].mostrar[i];", js, fixed = TRUE) && !grepl("var texto = [^;]*corto", js))
ok("hd_table asks for the new script (cache)", grepl("hdtable.js?v=60", leer("R/hd_table.R"), fixed = TRUE))

bn <- leer("R/bancos_module.R")
ok("Bancos' movements table passes shared$company_map() as iniciales_movil (never COMPANY_MAP)",
   grepl('iniciales_movil = tryCatch(shared$company_map(), error = function(e) NULL)', bn, fixed = TRUE) &&
     !grepl("iniciales_movil = COMPANY_MAP", bn, fixed = TRUE))

# ── The other four Empresa columns (Interco, Pagar hoy, Pasivos x2) ────────
mapa <- c(NTS = "Networks Trucking", NCS = "Networks Crossdocking")
vt <- col_texto("Empresa", iniciales_movil = mapa)$valores(c("Networks Trucking", "NCS", "Networks Crossdocking (NCS)", "Otra SA", NA, "Algo (XYZ)"))
ok(sprintf("col_texto's iniciales_movil: a name, initials, «Name (INI)» get them; the rest \"\" (%s)", paste(vt$corto, collapse = "|")),
   identical(vt$corto, c("NTS", "NCS", "NCS", "", "", "")))
ok("…and the laptop, copying and sorting keep the value as it came",
   identical(vt$mostrar, c("Networks Trucking", "NCS", "Networks Crossdocking (NCS)", "Otra SA", "", "Algo (XYZ)")) &&
     identical(vt$copiar, vt$mostrar))
leido <- 0L
mapa_r <- function() { leido <<- leido + 1L; mapa }
cf <- col_texto("Empresa", iniciales_movil = mapa_r)
ok("a function as the map (shared$company_map) is read when the values are computed, not when the column is made",
   leido == 0L && identical(cf$valores("Networks Trucking")$corto, "NTS") && leido == 1L)
ok("a map that fails or is empty: no `corto`, the column as before",
   is.null(col_texto("E", iniciales_movil = function() stop("x"))$valores("Networks Trucking")$corto) &&
     is.null(col_texto("E", iniciales_movil = function() c())$valores("Networks Trucking")$corto) &&
     is.null(col_texto("E")$valores("Networks Trucking")$corto))
ok("col_empresa(iniciales_movil) still gives the same `corto` as before",
   identical(col_empresa("Empresa", iniciales_movil = mapa)$valores(c("Networks Trucking", "Otra"))$corto, c("NTS", "")))
for (sitio in list(c("R/interco_module.R", 'col_texto("Empresa",     "tablas.interco.empresa", recorte = FALSE, iniciales_movil = shared$company_map)'),
                   c("R/pagar_hoy_module.R", 'col_texto("Empresa", "tablas.pagos.empresa", iniciales_movil = shared$company_map)'),
                   c("R/pasivos_list_module.R", 'col_texto("empresa", "tablas.pasivos.empresa", recorte = FALSE, iniciales_movil = shared$company_map)')))
  ok(sprintf("%s passes shared$company_map as iniciales_movil", sitio[1]), grepl(sitio[2], leer(sitio[1]), fixed = TRUE))
ok("Pasivos: both tables (list and trash)",
   lengths(regmatches(leer("R/pasivos_list_module.R"), gregexpr("iniciales_movil = shared$company_map", leer("R/pasivos_list_module.R"), fixed = TRUE))) == 2L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
