# =============================================================================
# tests/test_hd_ordenes_registro.R
# The registry's default orders (hd_registro `orden`, tablas/tareas/
# ORDENES_omision.md, OK del Coordinador 2026-12-21). hd_orden_payload()
# gives no default when the field isn't one of the table's columns (so a
# test's own columns work): a misspelt field would pass silently. Here each
# `orden` is checked against the code: its field is the field of some
# col_*() in R/, the table has the piece 'ordenar', and the entry is well
# formed. Plus the list Luis approved, so a line can't vanish unnoticed.
# Run from project root:  Rscript tests/test_hd_ordenes_registro.R
# =============================================================================
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
suppressMessages({ source("R/i18n.R"); source("R/hd_registro.R"); source("R/hd_piezas.R") })
.pass <- 0L; .fail <- 0L
ok <- function(label, cond, detalle = NULL) {
  cond <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else { cat("  FAIL ", label, "\n"); if (length(detalle)) cat("        ", paste(detalle, collapse = "\n         "), "\n"); .fail <<- .fail + 1L }
}
cat("=== test_hd_ordenes_registro ===\n")

con_orden <- Filter(function(d) !is.null(d$orden), hd_registro)
ESPERADO <- c(
  vencidos = "Fecha asc", facturas_lupa = "Fecha asc", escalera_facturas = "ImporteVer desc",
  detalle_dia_resumen = "ImporteVer desc", ic_detalle = "Vence asc", mapa_ic = "Vence asc",
  ic_saldos = "Total desc", abono_parcial = "Vence asc", agenda_pagos = "Importe desc",
  agenda_cobros = "Importe desc", descargar_pagos = "Importe desc", provisiones = "fecha asc",
  libro_banco = "FechaHora desc", historial_conf = "ConfirmadoEl desc", papelera = "EliminadoEl desc",
  actividad = "ts desc", archivos_pago = "ts desc", bitacora_pronosticos = "attempted_at desc",
  avisos_historial = "cuando desc", avisos_publicados = "creado desc", proveedores = "nombre asc",
  proveedores_inactivos = "nombre asc", empresas = "initials asc", usuarios = "nombre asc",
  clientes = "nombre asc", contactos = "nombre asc", invitaciones = "expira asc", solicitudes = "fecha desc",
  accesos_salto = "expira asc", cuentas_bloqueadas = "bloqueado_el desc", papelera_pasivos = "borrado_el desc",
  deuda_pasivos = "Saldo desc")
hoy <- vapply(con_orden, function(d) paste(d$orden$campo, d$orden$dir %||% "asc"), "")
ok(sprintf("1 the registry has the approved list (%d tables), no more, no less", length(ESPERADO)),
   setequal(names(hoy), names(ESPERADO)) && identical(hoy[names(ESPERADO)], ESPERADO),
   c(paste("missing:", setdiff(names(ESPERADO), names(hoy))), paste("extra:", setdiff(names(hoy), names(ESPERADO))),
     paste("differs:", names(ESPERADO)[names(ESPERADO) %in% names(hoy) & hoy[names(ESPERADO)] != ESPERADO])))

bien <- vapply(con_orden, function(d) {
  o <- d$orden
  is.list(o) && is.character(o$campo) && length(o$campo) == 1L && nzchar(o$campo) &&
    all(names(o) %in% c("campo", "dir")) && (o$dir %||% "asc") %in% c("asc", "desc")
}, TRUE)
ok("2 every `orden` is list(campo, dir = asc|desc)", all(bien), names(bien)[!bien])

sin_pieza <- names(con_orden)[!vapply(names(con_orden), function(t) "ordenar" %in% hd_piezas_de(t), TRUE)]
ok("3 every table with `orden` has the piece 'ordenar'", !length(sin_pieza), sin_pieza)

# The fields of every col_*() in R/ (first argument or campo =).
campos <- character()
for (f in list.files("R", "\\.R$", recursive = TRUE, full.names = TRUE)) {
  pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
  fc <- which(pd$token == "SYMBOL_FUNCTION_CALL" & grepl("^col_", pd$text))
  for (k in fc) {
    llamada <- pd$parent[pd$id == pd$parent[k]]
    hijos <- pd[pd$parent == llamada, ]; hijos <- hijos[order(hijos$line1, hijos$col1), ]
    e <- hijos$id[hijos$token == "expr"]
    if (length(e) >= 2L) {
      s <- pd[pd$parent == e[2] & pd$token == "STR_CONST", "text"]
      if (length(s)) campos <- c(campos, eval(parse(text = s[1])))
    }
    sub_ <- which(hijos$token == "SYMBOL_SUB" & hijos$text == "campo")
    for (j in sub_) {
      v <- pd[pd$parent == hijos$id[j + 2L] & pd$token == "STR_CONST", "text"]
      if (length(v)) campos <- c(campos, eval(parse(text = v[1])))
    }
  }
}
campos <- unique(campos)
falta <- names(con_orden)[!vapply(con_orden, function(d) d$orden$campo %in% campos, TRUE)]
ok("4 every `orden` field is a column of some col_*() in R/ (no misspelt field)", !length(falta),
   vapply(falta, function(t) paste0(t, ": ", con_orden[[t]]$orden$campo), ""))

# A mutant: a misspelt field is caught by 4.
ok("4b a misspelt field would not be in the columns", !"ImporteVerr" %in% campos && "ImporteVer" %in% campos)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
