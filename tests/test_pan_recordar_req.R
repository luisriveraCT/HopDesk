# =============================================================================
# tests/test_pan_recordar_req.R
# Panorama, «recordar requisiciones» (Luis via the Coordinador, 2026-12-18):
#   A  a requisition to provision (sin_provision, aprobada) is not a
#      condition in Pendiente every day any more: it is ONE reminder,
#      "reqrec|<id>|<k>", new once, then in «Antes»; after N days without a
#      change of stage (default 30) the next k is new again -- never 30 rows.
#   B  a change of stage (its last approval decision) starts the count again.
#   C  por_aprobar and devuelta stay conditions in Pendiente; a reminder
#      never clouds the Clima and opens REQ.
#   D  «Antes» holds at most X (default 15, the client's panorama_antes_max),
#      the newest, the rest in the history (attr "fuera"); nothing older
#      than 30 days stays in it, not even a comunicado with a long vence.
#   E  the client's settings: panorama_ajustes() (NA / out of range =
#      default), and the module passes them; «ver N más» in «Antes» is now a
#      link to the history.
# Must FAIL on feat/b-panorama-clima 7cf8870a.
# Run from project root:  Rscript --vanilla tests/test_pan_recordar_req.R
# =============================================================================
cat("=== test_pan_recordar_req ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat("   ", det, "\n") }
  invisible(isTRUE(result))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/agenda_filas.R", "R/panorama_datos.R"))
  suppressMessages(source(f))
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      eval(e, envir = globalenv())
}
cargar("R/requisiciones_persistence.R", c("REQ_DECISIONES", ".req_ultima_decision_i"))
g0 <- function(n, d) get0(n, ifnotfound = d)   # names the base does not have yet

T0 <- as.POSIXct("2026-11-01 10:00", tz = "UTC")
dia <- function(n) T0 + n * 86400
pend <- function(etapa = "aprobada", id = "r1", creado = T0)
  tibble::tibble(id = id, folio = paste0("REQ-", id), titulo = paste("Compra", id), empresa = "Networks Trucking",
                 creado = creado, etapa = etapa)
rec <- function(p, ahora, ...) requisiciones_pendientes_avisos(p, ahora = ahora, ...)
# The feed and its blocks as Panorama draws them, for a user whose last visit is `uv`.
bloques <- function(av, uv, ahora, ...)
  panorama_bloques(panorama_feed(av, format(uv, tz = "UTC", usetz = TRUE), usuario = "ana"), "ana",
                   format(uv, tz = "UTC", usetz = TRUE), ahora, ...)

cat("== A. un recordatorio, cada N días ==\n")
a0 <- rec(pend(), dia(0) + 3600)
ok("A1 día 0: una fila reqrec|r1|0, info, enlace REQ", nrow(a0) == 1L && identical(a0$clave, "reqrec|r1|0") &&
     identical(a0$severidad, "info") && identical(a0$enlace, "REQ"))
b <- bloques(a0, dia(0) - 60, dia(0) + 3600)
ok("A2 día 0: en Nuevo, no en Pendiente, sin x", nrow(b$nuevo) == 1L && !nrow(b$pendiente) && !any(b$nuevo$descartable %in% TRUE))
b <- bloques(rec(pend(), dia(1)), dia(0) + 7200, dia(1))
ok("A3 visto: pasa a Antes", nrow(b$antes) == 1L && !nrow(b$nuevo) && !nrow(b$pendiente))
a29 <- rec(pend(), dia(29) + 3600)
ok("A4 día 29: la misma clave (nada nuevo)", identical(a29$clave, "reqrec|r1|0") &&
     !nrow(bloques(a29, dia(5), dia(29) + 3600)$nuevo))
a30 <- rec(pend(), dia(30) + 3600)
b <- bloques(a30, dia(29) + 3600, dia(30) + 3600)
ok("A5 día 30: otra clave, otra vez en Nuevo, una sola", identical(a30$clave, "reqrec|r1|1") && nrow(b$nuevo) == 1L &&
     a30$creado == dia(30))
ok("A6 día 95: una sola fila (k = 3), nunca una por día", nrow(rec(pend(), dia(95))) == 1L &&
     identical(rec(pend(), dia(95))$clave, "reqrec|r1|3"))
ok("A7 el cuerpo dice cuántos días lleva sin cambio de etapa",
   grepl("30", a30$cuerpo, fixed = TRUE) && !grepl("panorama.req_recordar", a30$cuerpo, fixed = TRUE))
ok("A8 sin_provision también se recuerda", identical(rec(pend("sin_provision"), dia(31))$clave, "reqrec|r1|1"))
ok("A9 cada N días del cliente (7): día 15 = k 2", identical(rec(pend(), dia(15), dias = 7L)$clave, "reqrec|r1|2"))
ok("A10 N inválido (0, NA): 30", identical(rec(pend(), dia(15), dias = 0L)$clave, "reqrec|r1|0") &&
     identical(rec(pend(), dia(15), dias = NA)$clave, "reqrec|r1|0"))

cat("== B. un cambio de etapa reinicia la cuenta ==\n")
aprob <- tibble::tibble(id = "a1", requisicion_id = "r1", decision = "aprobada", por = "beto",
                        en = dia(20), comentario = NA_character_, motivo = NA_character_)
ab <- tryCatch(rec(pend(), dia(31), aprob = aprob), error = function(e) NULL)
ok("B1 aprobada el día 20: el día 31 sigue en k 0 desde el día 20", identical(ab$clave, "reqrec|r1|0") && ab$creado == dia(20))
ok("B2 el día 50 (30 desde la aprobación): k 1", identical(rec(pend(), dia(50), aprob = aprob)$clave, "reqrec|r1|1"))
ok("B3 una decisión de otra requisición no cuenta", identical(rec(pend(), dia(31), aprob = transform(aprob, requisicion_id = "r9"))$clave,
                                                             "reqrec|r1|1"))

cat("== C. lo que pide a una persona sigue en Pendiente; el Clima ==\n")
pa <- rec(pend("por_aprobar"), dia(40))
ok("C1 por_aprobar: reqpend en Pendiente, atención", identical(pa$clave, "reqpend|r1|por_aprobar") &&
     nrow(bloques(pa, dia(41), dia(42))$pendiente) == 1L)
ok("C2 devuelta: reqpend en Pendiente", identical(rec(pend("devuelta"), dia(40))$clave, "reqpend|r1|devuelta"))
f <- panorama_feed(a30, usuario = "ana")
ok("C3 el recordatorio es del tipo req y no tiene origen de Clima", identical(f$tipo_feed, "req") &&
     is.na(panorama_clima_origen(f)))
cl <- panorama_clima(panorama_feed(dplyr::bind_rows(lapply(1:5, function(i) rec(pend(id = paste0("r", i)), dia(30)))), usuario = "ana"),
                     sap = list(viejo = FALSE), ahora = dia(30), tz = "UTC")
ok("C4 cinco recordatorios: despejado", identical(cl$clima, "despejado"))

cat("== D. Antes: tope y 30 días ==\n")
fila <- function(i, hace_d, tipo = "automatico", vence = NA) {
  t <- dia(60) - hace_d * 86400
  tibble::tibble(id = sprintf("v%02d", i), tipo = tipo, clase = if (tipo == "publicado") "comunicado" else NA_character_,
                 titulo = "t", cuerpo = "", severidad = "info", niveles = "[]", usuarios = "[]", permiso = NA_character_,
                 clave = if (tipo == "publicado") NA_character_ else sprintf("requisiciones|v%02d|creada|beto", i), contador = 1L, enlace = NA_character_,
                 creado_por = "beto", creado = t, actualizado = t, vence = as.POSIXct(vence, tz = "UTC"),
                 retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
                 hechos = "[]", descartados = NA_character_)
}
veinte <- dplyr::bind_rows(lapply(1:20, function(i) fila(i, i * 0.2)))   # 20 seen, all inside the req window (7 d)
b <- bloques(veinte, dia(60), dia(60))
ok("D1 20 vistos, tope por omisión 15: los 15 más recientes", nrow(b$antes) == 15L &&
     identical(b$antes$id, sprintf("v%02d", 1:15)))
ok("D2 los 5 que no caben quedan para el Historial (attr fuera = 5)", identical(attr(b$antes, "fuera"), 5L))
b8 <- tryCatch(bloques(veinte, dia(60), dia(60), antes_max = 8L), error = function(e) NULL)
ok("D3 tope del cliente 8: los 8 más recientes, fuera 12", nrow(b8$antes) == 8L && identical(attr(b8$antes, "fuera"), 12L))
ok("D4 tope inválido (0, 999, NA): 15", all(vapply(list(0L, 999L, NA), function(x)
     nrow(bloques(veinte, dia(60), dia(60), antes_max = x)$antes) == 15L, logical(1))))
com <- fila(30, 31, tipo = "publicado", vence = dia(120))
b <- bloques(dplyr::bind_rows(com, fila(31, 29, tipo = "publicado", vence = dia(120))), dia(60), dia(60))
ok("D5 un comunicado de 31 días con vence largo ya no está en Antes; el de 29 sí",
   !"v30" %in% b$antes$id && "v31" %in% b$antes$id)

cat("== E. ajustes del cliente y el módulo ==\n")
aj <- g0("panorama_ajustes", function(cfg) NULL)
ok("E1 sin configuración: 30 días y 15", identical(aj(NULL), list(recordar_dias = 30L, antes_max = 15L)))
ok("E2 los del cliente", identical(aj(list(req_recordar_dias = 7L, panorama_antes_max = 8L)), list(recordar_dias = 7L, antes_max = 8L)))
ok("E3 NA o fuera de rango: la omisión", identical(aj(list(req_recordar_dias = NA_integer_, panorama_antes_max = 500L)),
                                                   list(recordar_dias = 30L, antes_max = 15L)))
src <- paste(readLines("R/panorama_module.R", encoding = "UTF-8"), collapse = "\n")
ok("E4 el módulo pasa los días y las aprobaciones a los recordatorios",
   grepl("requisiciones_pendientes_avisos(pend, aprob = ap$aprob,\\s+dias = ajustes_pan()$recordar_dias)", src, perl = TRUE) ||
     grepl("requisiciones_pendientes_avisos(pend, aprob = ap$aprob,", src, fixed = TRUE) &&
     grepl("dias = ajustes_pan()$recordar_dias", src, fixed = TRUE))
ok("E5 el módulo pasa el tope de Antes", grepl("antes_max = ajustes_pan()$antes_max", src, fixed = TRUE))
ok("E6 Antes ya no esconde filas tras «ver N más»: un vínculo al Historial",
   grepl('tope <- if (clave == "antes") 60L else 30L', src, fixed = TRUE) &&
     grepl('tr_n("panorama.bloques.antes_en_historial", antes_fuera)', src, fixed = TRUE) &&
     grepl('ns("abrir_historial")),\n            tr_n("panorama.bloques.antes_en_historial"', src, fixed = TRUE))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
cl_txt <- c("panorama.bloques.antes_en_historial.uno", "panorama.bloques.antes_en_historial.otros",
            "panorama.req_recordar.cuerpo.uno", "panorama.req_recordar.cuerpo.otros",
            "panorama.req_recordar.cuerpo_sin_empresa.uno", "panorama.req_recordar.cuerpo_sin_empresa.otros",
            "panorama.ajustes.titulo", "panorama.ajustes.recordar", "panorama.ajustes.recordar_ayuda",
            "panorama.ajustes.antes", "panorama.ajustes.antes_ayuda", "panorama.ajustes.invalido")
ok("E7 los textos nuevos en los dos idiomas", all(cl_txt %in% names(es)) && all(cl_txt %in% names(en)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
