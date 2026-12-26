# tests/test_agenda_permisos.R
# Agenda (R/pagar_hoy_module.R): the per-company payment file and linking a
# supplier ask for their permission on the server.
#   1. The per-company file (preview and download) asks can_register_payments,
#      as the ZIP of every company already did.
#   2. Linking and unlinking a supplier ask can_manage_proveedores (it decides
#      which bank account a vendor is paid to); .can_link() was TRUE for all.
# Read from the code (parse), so a mutant that drops a check fails here.
# Run from the repo root:  Rscript tests/test_agenda_permisos.R
F <- Sys.getenv("PH_R", "R/pagar_hoy_module.R")
src <- parse(F, keep.source = FALSE)

n_ok <- 0L; n_fail <- 0L
ok <- function(msg, cond) {
  if (isTRUE(cond)) { n_ok <<- n_ok + 1L; cat(" PASS:", msg, "\n") }
  else              { n_fail <<- n_fail + 1L; cat(" FAIL:", msg, "\n") }
}

# Every call in the file, walked once.
llamadas <- list()
vacio <- function(x) is.symbol(x) && !nzchar(as.character(x))
recorrer <- function(e) {
  if (is.call(e)) llamadas[[length(llamadas) + 1L]] <<- e
  if (is.call(e) || is.expression(e) || is.pairlist(e) || is.list(e)) {
    partes <- if (is.call(e)) as.list(e)[-1] else as.list(e)
    for (i in seq_along(partes)) if (!vacio(partes[[i]])) recorrer(partes[[i]])
  }
}
for (e in src) recorrer(e)
texto <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")

# The first statement of an observeEvent body whose event mentions `patron`.
primera_de <- function(patron) {
  for (cl in llamadas) {
    if (!identical(cl[[1]], as.name("observeEvent")) || length(cl) < 3) next
    if (!grepl(patron, texto(cl[[2]]), fixed = TRUE)) next
    cuerpo <- cl[[3]]
    if (is.call(cuerpo) && identical(cuerpo[[1]], as.name("{")) && length(cuerpo) > 1) return(cuerpo[[2]])
  }
  NULL
}
pide <- function(st, permiso)
  !is.null(st) && grepl(sprintf('puede_o_avisa(shared, "%s")', permiso), texto(st), fixed = TRUE)

cat("== 1. The per-company payment file ==\n")
ok("1.1 the per-company preview (dl_preview_<emp>) asks can_register_payments first",
   pide(primera_de('"dl_preview_"'), "can_register_payments"))
ok("1.2 the ZIP's preview (preview_all) still does", pide(primera_de("preview_all"), "can_register_payments"))

# downloadHandler content of `salida`: its first statement.
contenido_de <- function(patron) {
  for (cl in llamadas) {
    if (!identical(cl[[1]], as.name("<-")) || !grepl(patron, texto(cl[[2]]), fixed = TRUE)) next
    dh <- cl[[3]]
    if (!is.call(dh) || !identical(dh[[1]], as.name("downloadHandler"))) next
    f <- dh[["content"]]
    if (is.call(f) && identical(f[[1]], as.name("function"))) {
      cuerpo <- f[[3]]
      if (is.call(cuerpo) && identical(cuerpo[[1]], as.name("{"))) return(cuerpo[[2]])
    }
  }
  NULL
}
ok("1.3 the per-company download (dl_ppl_<emp>) writes nothing without can_register_payments",
   pide(contenido_de('"dl_ppl_"'), "can_register_payments"))
ok("1.4 the ZIP (download_all) still does", pide(contenido_de("download_all"), "can_register_payments"))

cat("== 2. Linking a supplier ==\n")
ok("2.1 linking (ph_link_supplier) asks can_manage_proveedores first",
   pide(primera_de("ph_link_supplier"), "can_manage_proveedores"))
ok("2.2 unlinking (ph_unlink_supplier) asks can_manage_proveedores first",
   pide(primera_de("ph_unlink_supplier"), "can_manage_proveedores"))
can_link <- NULL
for (cl in llamadas)
  if (identical(cl[[1]], as.name("<-")) && identical(cl[[2]], as.name(".can_link"))) can_link <- cl[[3]]
ok("2.3 .can_link() asks puede(..., \"can_manage_proveedores\"), not a bare TRUE",
   !is.null(can_link) && grepl('puede(', texto(can_link), fixed = TRUE) &&
     grepl('"can_manage_proveedores"', texto(can_link), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", n_ok, n_fail))
if (n_fail > 0L) quit(status = 1L)
