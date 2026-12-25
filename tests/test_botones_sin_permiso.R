# tests/test_botones_sin_permiso.R
# Buttons that write are not shown to who may not use them (the server
# refused anyway, but the person saw buttons that did nothing for them):
#   1. Bancos: Importar, Reasignar and Eliminar sesión draw nothing without
#      can_manage_bancos (.bnc_puede_ver_escritura(), as the Libro's ＋ and ✎).
#   2. Interco: the detail's ＋ (row) and «Agregar selección» (bar) only with
#      can_register_payments, the permission .ic_send_rows() asks.
# Read from the code (parse), so a mutant that drops a check fails here.
# Run from the repo root:  Rscript tests/test_botones_sin_permiso.R
B <- Sys.getenv("BNC_R", "R/bancos_module.R")
I <- Sys.getenv("IC_R",  "R/interco_module.R")

n_ok <- 0L; n_fail <- 0L
ok <- function(msg, cond) {
  if (isTRUE(cond)) { n_ok <<- n_ok + 1L; cat(" PASS:", msg, "\n") }
  else              { n_fail <<- n_fail + 1L; cat(" FAIL:", msg, "\n") }
}

vacio <- function(x) is.symbol(x) && !nzchar(as.character(x))
llamadas_de <- function(archivo) {
  out <- list()
  recorrer <- function(e) {
    if (is.call(e)) out[[length(out) + 1L]] <<- e
    if (is.call(e) || is.expression(e) || is.pairlist(e) || is.list(e)) {
      partes <- if (is.call(e)) as.list(e)[-1] else as.list(e)
      for (i in seq_along(partes)) if (!vacio(partes[[i]])) recorrer(partes[[i]])
    }
  }
  recorrer(parse(archivo, keep.source = FALSE))
  out
}
texto <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")

# First statement of `output$<salida> <- renderUI({...})`.
primera_render <- function(llamadas, salida) {
  for (cl in llamadas) {
    if (!identical(cl[[1]], as.name("<-")) || !identical(texto(cl[[2]]), paste0("output$", salida))) next
    r <- cl[[3]]
    if (is.call(r) && identical(r[[1]], as.name("renderUI")) && is.call(r[[2]]) &&
        identical(r[[2]][[1]], as.name("{")) && length(r[[2]]) > 1) return(r[[2]][[2]])
  }
  NULL
}

cat("== 1. Bancos ==\n")
LB <- llamadas_de(B)
for (s in c("import_btn_ui", "reasig_btn_ui", "delete_sesion_btn_ui"))
  ok(sprintf("1 %s draws nothing without can_manage_bancos (first: .bnc_puede_ver_escritura())", s),
     grepl("!.bnc_puede_ver_escritura()", texto(primera_render(LB, s)), fixed = TRUE))

cat("== 2. Interco ==\n")
LI <- llamadas_de(I)
gate <- NULL
for (cl in LI) if (identical(cl[[1]], as.name("<-")) && identical(cl[[2]], as.name(".ic_puede_agregar"))) gate <- cl[[3]]
ok("2.1 .ic_puede_agregar() is puede(..., \"can_register_payments\")",
   !is.null(gate) && grepl('puede(shared$usuario(), "can_register_payments")', texto(gate), fixed = TRUE))
fuente <- paste(readLines(I, warn = FALSE), collapse = "\n")
ok("2.2 the row's ＋ (.acciones \"agregar\") only with .ic_puede_agregar()",
   grepl('.acciones   = ifelse(pagada | !isTRUE(.ic_puede_agregar()), "", "agregar")', fuente, fixed = TRUE))
ok("2.3 the bar («Agregar selección») is hidden without it (ic-solo-lectura around the table)",
   grepl('div(class = if (!isTRUE(.ic_puede_agregar())) "ic-solo-lectura", hd_table_ui(ns("detalle_t")))', fuente, fixed = TRUE) &&
   grepl(".ic-solo-lectura .hdt-acciones { display: none !important; }", fuente, fixed = TRUE))
ok("2.4 the server still checks (.ic_send_rows asks can_register_payments)",
   grepl('puede_o_avisa(shared, "can_register_payments")', fuente, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", n_ok, n_fail))
if (n_fail > 0L) quit(status = 1L)
