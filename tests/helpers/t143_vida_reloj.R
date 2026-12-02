# =============================================================================
# tests/helpers/t143_vida_reloj.R
# T143: run by tests/test_t143_vida.R under correr_con_reloj() (T123), with the
# clock at some day after 2026-12-01. On S3 in memory: a parte whose only
# liability is closed by modificar_pasivos_liabilities() ON 2026-12-01 (its
# last live day), then read with the app's rule at the fake "today".
#   T143_ALTA=1: the parte is also in the Proveedores catalog (permanent).
# Prints PASS/FAIL lines and "N passed, M failed"; exits 1 on a failure.
# =============================================================================
source("tests/helpers/t143_base.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
hoy <- hoy_en()
cat("reloj:", format(hoy), "\n")
D0 <- as.Date("2026-12-01")
dias <- as.integer(hoy - D0)
alta <- identical(Sys.getenv("T143_ALTA"), "1")

t143_reset()
t143_sembrar(tibble::tibble(id = "l1", parte = "Banco Uno", codigo_parte = "BUNO", estado = "active",
                            updated_at = as.POSIXct("2026-11-01 12:00", tz = "UTC")))
# The close happens ON D0: registrar() is called with hoy = D0 as the app
# would have on that day (the process clock is already later).
fresco <- t143_liabs()
cerrado <- fresco; cerrado$estado <- "closed"; cerrado$updated_at <- as.POSIXct("2026-12-01 18:00", tz = "UTC")
quieto(pasivos_proveedores_registrar("acme", antes = fresco, despues = cerrado, hoy = D0))
suppressMessages(.s3_write(cerrado, S3_KEYS$pasivos_liabilities, client_id = "acme"))

prov <- if (alta) tibble::tibble(nombre = "Otro nombre", alias = "BUNO", codigo = "", activo = TRUE,
                                 activo_hasta = "indefinido") else NULL
v <- pasivos_proveedores_visibles(t143_liabs(), load_pasivos_proveedores("acme"), prov)   # hoy = the fake clock
esta <- "banco uno" %in% v$parte_clave
if (alta) {
  ok(sprintf("R1 dado de alta en Proveedores: sigue en la lista el día %d", dias), esta)
  ok("R2 su estado es «permanente», sin fecha de salida", esta && v$estado[v$parte_clave == "banco uno"] == "permanente" &&
       is.na(v$sale_el[v$parte_clave == "banco uno"]))
} else if (dias <= 30L) {
  ok(sprintf("R1 día %d sin pasivos vivos: sigue en la lista", dias), esta)
  ok("R2 sale el 2027-01-01 (día 31), con last_seen = 2026-12-01", esta &&
       identical(v$sale_el[v$parte_clave == "banco uno"], as.Date("2027-01-01")) &&
       identical(v$last_seen[v$parte_clave == "banco uno"], D0))
} else {
  ok(sprintf("R1 día %d sin pasivos vivos: ya no está en la lista", dias), !esta)
  ok("R2 su fila en la tabla sigue ahí (salir de la lista no borra nada)",
     "banco uno" %in% load_pasivos_proveedores("acme")$parte_clave)
}
# The default `hoy` of registrar() is the (fake) clock: a save today records today.
t143_sembrar(tibble::tibble(id = "l2", parte = "Arrendadora Dos", codigo_parte = "", estado = "active",
                            updated_at = as.POSIXct("2026-11-01 12:00", tz = "UTC")), agregar = TRUE)
quieto(modificar_pasivos_liabilities("acme", function(f) { f$notas[f$id == "l2"] <- "x"; f }))
t <- load_pasivos_proveedores("acme")
ok("R3 un guardado con el reloj de hoy registra last_seen = hoy", identical(t$last_seen[t$parte_clave == "arrendadora dos"], hoy))

s3_memoria_restaurar()
cat(sprintf("%d passed, %d failed\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
