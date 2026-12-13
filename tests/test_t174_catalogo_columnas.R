# =============================================================================
# tests/test_t174_catalogo_columnas.R
# T174: the Proveedores catalog's columns, read from the real
# hd_table_server("catalogo", ...) call in R/proveedores_module.R (no Chrome;
# the width itself is measured by tests/test_t174_catalogo_chromote.R).
# At Luis's 1293x632 the catalog scrolled 10 px sideways since T142 F1's
# Estado (65898e8f). T09b (a36fcb45) had hidden RFC and kept Vigencia in
# sight on purpose: it carries the red "Expirado". So Activo hasta is the one
# hidden now; Vigencia stays.
#   1. Activo hasta: optional and hidden at first (it stays in Columnas).
#   2. Vigencia: optional, in sight, with its red Expirado.
#   3. RFC and Tipo de cuenta still hidden; Estado and the rest always shown.
# Mutants: Activo hasta back to always shown fails 1; Vigencia hidden instead
# fails 2.
#
# Run from project root:  Rscript tests/test_t174_catalogo_columnas.R
# =============================================================================
cat("=== test_t174_catalogo_columnas ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

e <- new.env()
for (f in c("R/i18n.R", "R/monedas.R", "R/hd_columnas.R")) sys.source(f, envir = e)
ex <- parse("R/proveedores_module.R", keep.source = FALSE)
# PROV_ESTADO_PAGO (Estado's badges) is a top-level definition of the module.
for (x in ex) if (is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("PROV_ESTADO_PAGO")))
  eval(x, e)
# The columnas = list(...) of the call hd_table_server("catalogo", ...).
buscar <- function(x) {
  if (!is.call(x)) return(NULL)
  if (identical(x[[1]], as.name("hd_table_server")) && length(x) > 1L && identical(x[[2]], "catalogo")) return(x$columnas)
  # (an empty argument, as in x[, 1], cannot be passed on: skipped)
  for (k in seq_along(x)[-1]) { r <- tryCatch(buscar(x[[k]]), error = function(err) NULL); if (!is.null(r)) return(r) }
  NULL
}
expr <- NULL
for (x in ex) { expr <- tryCatch(buscar(x), error = function(err) NULL); if (!is.null(expr)) break }
ok("the catalog's hd_table_server(\"catalogo\", columnas = ...) is found", !is.null(expr))
cols <- eval(expr, e)
de <- setNames(cols, vapply(cols, `[[`, "", "campo"))
opc <- function(campo) isTRUE(de[[campo]]$opcional)
vis <- function(campo) !isTRUE(de[[campo]]$opcional) || isTRUE(de[[campo]]$visible)

ok("1. Activo hasta: optional and hidden at first (T174)", opc("activo_hasta") && !vis("activo_hasta"))
ok("2. Vigencia: optional and in sight (T09b), with the red Expirado",
   opc("vigencia") && vis("vigencia") && identical(de$vigencia$mapa$expirado$tono, "rojo"))
ok("3. RFC and Tipo de cuenta still hidden at first",
   opc("rfc") && !vis("rfc") && opc("tipo_cuenta") && !vis("tipo_cuenta"))
ok("3. what is shown at first: Nombre, Alias, Banco, No. Cuenta, Moneda, Empresas, Vigencia, Estado",
   identical(names(de)[vapply(names(de), vis, NA)],
             c("nombre", "alias", "banco", "no_cuenta", "moneda", "empresas", "vigencia", "status")))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
