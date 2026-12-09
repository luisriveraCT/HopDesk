# =============================================================================
# tests/test_t159_hd_table_log_action.R
# T159: when a table's datos() fails, hd_table writes "datos_fallido" to the
# Actividad filed under the SESSION's client (session$userData$hd_cliente /
# hd_cliente_casa, set by app.R) -- before, it had neither argument and went
# to the CLIENT_ID default ("hd-admin"). Without those userData functions (a
# fixture that loads hd_table alone) both stay NULL, nothing throws, and the
# entry is what it was.
# Run from project root:  Rscript tests/test_t159_hd_table_log_action.R
# =============================================================================
cat("=== test_t159_hd_table_log_action ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R")) source(f)

# log_action as a recorder: every call's arguments, as given.
LLAMADAS <- list()
log_action <- function(...) { LLAMADAS[[length(LLAMADAS) + 1L]] <<- list(...); invisible(NULL) }
cols <- list(col_texto("Referencia", "Referencia"), col_dinero("Saldo", "Saldo", sumar = FALSE))
falla <- reactive(stop("la fuente se cayó"))

correr <- function(con_cliente) {
  LLAMADAS <<- list()
  testServer(function(input, output, session) {
    if (con_cliente) {
      session$userData$hd_cliente <- function() "acme"
      session$userData$hd_cliente_casa <- function() "hd-admin"
    }
    session$userData$usuario <- function() list(user = "ana")
    hd_table_server("tab", tabla = "abono_parcial", datos = falla, columnas = cols)
  }, { session$flushReact(); session$flushReact() })
  Filter(function(a) identical(a$action, "datos_fallido"), LLAMADAS)
}

suppressMessages(e <- correr(TRUE))
ok("1 datos() falla: una entrada «datos_fallido» de hd_table, del usuario de la sesión",
   length(e) >= 1L && identical(e[[1]]$module, "hd_table") && identical(e[[1]]$user, "ana") &&
     grepl("abono_parcial", e[[1]]$description, fixed = TRUE))
ok("2 la entrada va al cliente de la sesión: client_id = hd_cliente(), viewer_home_client_id = hd_cliente_casa()",
   length(e) >= 1L && identical(e[[1]]$client_id, "acme") && identical(e[[1]]$viewer_home_client_id, "hd-admin"))
suppressMessages(e2 <- tryCatch(correr(FALSE), error = function(err) err))
ok("3 sin hd_cliente en la sesión (fixture suelto): no truena, la entrada sale y los dos van NULL (el CLIENT_ID de antes)",
   is.list(e2) && length(e2) >= 1L && "client_id" %in% names(e2[[1]]) && is.null(e2[[1]]$client_id) &&
     "viewer_home_client_id" %in% names(e2[[1]]) && is.null(e2[[1]]$viewer_home_client_id))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
