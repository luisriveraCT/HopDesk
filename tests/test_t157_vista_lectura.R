# =============================================================================
# tests/test_t157_vista_lectura.R  (T157)
# The requisition's detail opens READ-ONLY (R/requisiciones_module.R) and
# "Editar" switches to the full form. shiny::testServer over
# tests/helpers/requisiciones_fixture_app.R (in-memory S3, invented data).
#   L  opens in read view: amount, card, notes, evidence, comments, history
#      folded; no form, no Guardar
#   P  without can_edit_requisiciones there is no "Editar" (and a forced
#      click does nothing); a paid or trashed one stays read-only
#   E  Editar -> Cancelar writes nothing; Editar -> Guardar writes and comes
#      back to reading with what was saved; remove buttons only while editing;
#      a late second Guardar and a forced ev_quitar in reading (or for another
#      requisition's evidence) write nothing
#   N  long notes: whole text with "Ver más"; comments: the last 5, "Ver los N"
#   A  approval buttons in the read view, never in the edit form
# Run from the repo root: Rscript tests/test_t157_vista_lectura.R
# =============================================================================
cat("=== test_t157_vista_lectura ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
suppressPackageStartupMessages(library(shiny))
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
cargar_app <- function(nivel = "compras", usuario = "dani", overrides = "", aprobacion = FALSE) {
  Sys.setenv(REQ_NIVEL = nivel, REQ_USUARIO = usuario, HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "",
             REQ_OVERRIDES = overrides, REQ_VACIO = "", REQ_APROBACION = if (aprobacion) "1" else "")
  q(source("tests/helpers/requisiciones_fixture_app.R")$value)
}
reqs   <- function() .req_mem[["fixture/requisiciones.rds"]]
ids_de <- function(titulos) { r <- reqs(); r$id[match(titulos, r$titulo)] }
accion <- function(session, tabla, accion, ids, n = stats::runif(1))
  do.call(session$setInputs, stats::setNames(list(list(accion = accion, ids = as.list(ids), nonce = n)),
                                             paste0("req-", tabla, "-accion")))
html <- function(output, id) tryCatch(paste(as.character(output[[paste0("req-", id)]]$html), collapse = ""), error = function(e) "")
CEMENTO <- "Cemento y varilla para la cimentación de la nave 2"

app <- cargar_app()
q(testServer(app, {
  session$flushReact()
  id <- ids_de(CEMENTO)
  accion(session, "t", "detalle", id); session$flushReact()
  cuerpo <- html(output, "det_cuerpo"); barra <- html(output, "det_barra"); ficha <- html(output, "det_ficha")
  cat("== L. Lectura ==\n")
  ok("L1 abre en lectura: sin formulario ni Guardar", grepl("hdreq-det-lectura", cuerpo, fixed = TRUE) &&
       !grepl("req-f_titulo", cuerpo, fixed = TRUE) && !grepl("req-guardar_det", cuerpo, fixed = TRUE))
  ok("L2 una sola página: evidencia, comentarios e historial plegado, sin pestañas", grepl("req-det_evidencia", cuerpo, fixed = TRUE) &&
       grepl("req-comentarios", cuerpo, fixed = TRUE) && grepl("<details", cuerpo, fixed = TRUE) && !grepl("nav-link", cuerpo, fixed = TRUE))
  ok("L3 la ficha: carpeta, empresa con su nombre, proveedor, creada por, provisión, etiqueta",
     all(vapply(c(tr("requisiciones.campo.carpeta"), "NCS · Networks Crossdocking Services", tr("requisiciones.campo.proveedor"),
                  tr("requisiciones.det.creada"), "dani · ", tr("requisiciones.det.provision"), tr("requisiciones.col.etiqueta")),
                function(x) grepl(x, ficha, fixed = TRUE), logical(1))), ficha)
  ok("L4 el monto, en grande, con monto_moneda()", grepl("hdreq-det-monto-valor", barra, fixed = TRUE) &&
       grepl(monto_moneda(reqs()$monto[reqs()$id == id], reqs()$moneda[reqs()$id == id]), barra, fixed = TRUE), barra)
  ok("L5 el historial no se lee hasta abrirlo", !nzchar(html(output, "historial")))
  session$setInputs(`req-hist_toggle` = TRUE)
  ok("L6 ... y abierto, sí", nzchar(html(output, "historial")))
  ok("L7 en lectura la evidencia no tiene botones de quitar", grepl("hdreq-ev-galeria", html(output, "ev_lista"), fixed = TRUE) &&
       !grepl("req-ev_quitar", html(output, "ev_lista"), fixed = TRUE))

  cat("== E. Editar ==\n")
  ok("E0 con permiso aparece «Editar»", grepl("req-det_editar", barra, fixed = TRUE))
  antes <- reqs()
  session$setInputs(`req-det_editar` = 1); session$flushReact()
  cuerpo <- html(output, "det_cuerpo")
  ok("E1 Editar pasa al formulario con Guardar, Cancelar y la evidencia editable",
     grepl("hdreq-det-edicion", cuerpo, fixed = TRUE) && grepl("req-f_titulo", cuerpo, fixed = TRUE) &&
       grepl("req-guardar_det", cuerpo, fixed = TRUE) && grepl("req-det_cancelar", cuerpo, fixed = TRUE) &&
       grepl("req-archivo", cuerpo, fixed = TRUE))
  ok("E2 editando, la evidencia sí tiene quitar", grepl("req-ev_quitar", html(output, "ev_lista"), fixed = TRUE))
  session$setInputs(`req-f_titulo` = "Título cambiado y cancelado"); session$setInputs(`req-det_cancelar` = 1); session$flushReact()
  ok("E3 Cancelar vuelve a lectura y no escribe nada", grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE) &&
       identical(reqs(), antes))
  notas <- paste(sprintf("Línea %d de la justificación", 1:20), collapse = "\n")
  session$setInputs(`req-det_editar` = 2); session$flushReact()
  session$setInputs(`req-f_titulo` = "Cemento y varilla (nave 2)", `req-f_notas` = notas, `req-f_proveedor` = "Cemex",
                    `req-f_empresa` = "NCS", `req-f_monto` = 98000, `req-f_moneda` = "MXN")
  session$setInputs(`req-guardar_det` = 1); session$flushReact()
  f <- reqs()[reqs()$id == id, ]
  ficha <- html(output, "det_ficha")
  ok("E4 Guardar escribe y vuelve a lectura con lo guardado", identical(f$titulo, "Cemento y varilla (nave 2)") &&
       identical(f$notas, notas) && grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE) && grepl("Cemex", ficha, fixed = TRUE))
  antes <- reqs()
  session$setInputs(`req-f_titulo` = "Segundo clic en Guardar"); session$setInputs(`req-guardar_det` = 2); session$flushReact()
  ok("E5 un segundo clic en Guardar que llega ya en lectura no vuelve a guardar", identical(reqs(), antes))
  evs <- function() .req_mem[["fixture/requisiciones_evidencia.rds"]]
  ev_id <- evs()$id[evs()$requisicion_id == id][1]
  session$setInputs(`req-ev_quitar` = ev_id); session$flushReact()
  ok("E6 en lectura, un ev_quitar forzado no quita la evidencia", is.na(evs()$papelera_en[evs()$id == ev_id]))
  cat("== N. Notas y comentarios ==\n")
  ok("N1 notas largas: el texto completo (sin caja), recortado a 12 líneas con «Ver más»",
     grepl("hdreq-notas-larga", ficha, fixed = TRUE) && grepl("Línea 20 de la justificación", ficha, fixed = TRUE) &&
       grepl(tr("requisiciones.det.ver_mas"), ficha, fixed = TRUE) && !grepl("<textarea", ficha, fixed = TRUE))
  for (i in 1:7) {   # from the read view's own comment box
    session$setInputs(`req-comentario` = sprintf("Comentario número %d", i)); session$setInputs(`req-comentar` = i); session$flushReact()
  }
  cm <- html(output, "comentarios")
  n_total <- nrow(requisicion_comentarios("fixture", id))
  ok("N2 comentarios: los últimos 5 y «Ver los N comentarios»", lengths(regmatches(cm, gregexpr("<li", cm, fixed = TRUE))) == 5L &&
       grepl(tr("requisiciones.det.ver_todos_comentarios", n = n_total), cm, fixed = TRUE) && grepl("Comentario número 7", cm, fixed = TRUE), cm)
  session$setInputs(`req-com_todos` = 1)
  cm <- html(output, "comentarios")
  ok("N3 ... «Ver todos» los muestra todos", lengths(regmatches(cm, gregexpr("<li", cm, fixed = TRUE))) == n_total)

  otra <- ids_de("Extintores")
  accion(session, "t", "detalle", otra); session$flushReact()
  session$setInputs(`req-det_editar` = 9); session$flushReact()
  session$setInputs(`req-ev_quitar` = ev_id); session$flushReact()
  ok("E7 editando otra requisición, la evidencia de ésta no se quita", grepl("hdreq-det-edicion", html(output, "det_cuerpo"), fixed = TRUE) &&
       is.na(evs()$papelera_en[evs()$id == ev_id]))
  accion(session, "t", "detalle", id); session$flushReact()
  session$setInputs(`req-det_editar` = 10); session$flushReact()
  session$setInputs(`req-ev_quitar` = ev_id); session$flushReact()
  ok("E8 ... y editando la suya, sí", !is.na(evs()$papelera_en[evs()$id == ev_id]))
  session$setInputs(`req-det_cancelar` = 3); session$flushReact()
  cat("== P. Solo lectura ==\n")
  pag <- ids_de("Papelería octubre")
  accion(session, "t", "detalle", pag); session$flushReact()
  ok("P1 una pagada abre en lectura y sin «Editar»", grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE) &&
       !grepl("req-det_editar", html(output, "det_barra"), fixed = TRUE))
  antes <- reqs()
  session$setInputs(`req-det_editar` = 3); session$flushReact()
  session$setInputs(`req-guardar_det` = 2); session$flushReact()
  ok("P2 ... y un Editar / Guardar forzado no cambia el modo ni escribe", grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE) &&
       identical(reqs(), antes))
  session$setInputs(`req-papelera_toggle` = 1); session$flushReact()
  pap <- ids_de("Sillas de oficina (cotización vieja)")
  accion(session, "t", "detalle", pap); session$flushReact()
  ok("P3 una en papelera: lectura, sin «Editar»", identical(mod$detalle_id(), pap) &&
       grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE) && !grepl("req-det_editar", html(output, "det_barra"), fixed = TRUE))
  session$setInputs(`req-papelera_toggle` = 2); session$flushReact()
  accion(session, "t", "adjuntos", id); session$flushReact()
  ok("P4 desde el clip abre en lectura y baja a la evidencia", grepl("scrollIntoView", html(output, "det_cuerpo"), fixed = TRUE))
}))

app <- cargar_app(overrides = '{"can_edit_requisiciones": false}')
q(testServer(app, {
  session$flushReact()
  id <- ids_de(CEMENTO)
  accion(session, "t", "detalle", id); session$flushReact()
  ok("P5 sin can_edit_requisiciones no hay «Editar»", nzchar(html(output, "det_barra")) && !grepl("req-det_editar", html(output, "det_barra"), fixed = TRUE))
  session$setInputs(`req-det_editar` = 1); session$flushReact()
  ok("P6 ... y un clic forzado no abre el formulario", grepl("hdreq-det-lectura", html(output, "det_cuerpo"), fixed = TRUE))
}))

app <- cargar_app(nivel = "admin", usuario = "jefe", aprobacion = TRUE)
q(testServer(app, {
  session$flushReact()
  id <- ids_de("Laptop para el almacén de Querétaro")
  accion(session, "t", "detalle", id); session$flushReact()
  cat("== A. Aprobación ==\n")
  ok("A1 en lectura: el bloque de aprobación con Aprobar / Devolver / Rechazar", grepl("req-aprobacion", html(output, "det_cuerpo"), fixed = TRUE) &&
       grepl("req-apr_aprobar", html(output, "aprobacion"), fixed = TRUE) && grepl("req-apr_rechazar", html(output, "aprobacion"), fixed = TRUE))
  session$setInputs(`req-det_editar` = 1); session$flushReact()
  ok("A2 en el formulario de edición no hay botones de decisión", grepl("hdreq-det-edicion", html(output, "det_cuerpo"), fixed = TRUE) &&
       !grepl("req-aprobacion", html(output, "det_cuerpo"), fixed = TRUE))
}))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
