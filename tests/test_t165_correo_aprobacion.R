# =============================================================================
# tests/test_t165_correo_aprobacion.R
# T165 §2, the job's side (with the job's own files, notif_cargar()): the
# approval rows of the Notificaciones queue --
#   por_aprobar: to whoever may approve, with Notificaciones on, NEVER its
#                creator; sent only if it still waits in that same round;
#   decision:    to its requester, with the comment; sent only if that
#                decision is still the last one;
# and the email (subject, line and comment by type). Rows written before
# T165 (tipo NA) keep the tag path, untouched.
# Run from project root:  Rscript tests/test_t165_correo_aprobacion.R
# =============================================================================
cat("=== test_t165_correo_aprobacion ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("scripts/notificaciones_job.R")
suppressMessages(suppressWarnings(notif_cargar()))
T0 <- as.POSIXct("2026-12-10 15:00:00", tz = "UTC")

cat("== A. queue ==\n")
c1 <- notif_cola_agregar_aprob(NULL, "r1", "por_aprobar", "alta", "compras1", T0)
ok("A.1 an approval row: keyed tipo|requisition|ref, no tag", identical(c1$id, "por_aprobar|r1|alta") &&
     identical(c1$tipo, "por_aprobar") && is.na(c1$etiqueta))
ok("A.2 idempotent: the same round is not added again", nrow(notif_cola_agregar_aprob(c1, "r1", "por_aprobar", "alta", "x", T0 + 5)) == 1L)
ok("A.3 the same 30-minute wait as tags", nrow(notif_por_procesar(c1, .schema_notif_enviadas(), T0 + 29 * 60)) == 0L &&
     nrow(notif_por_procesar(c1, .schema_notif_enviadas(), T0 + 30 * 60)) == 1L)
ok("A.4 a row from before T165 (tipo NA) reads as a tag", identical(notif_tipo(c(NA, "", "decision")), c("etiqueta", "etiqueta", "decision")))
ok("A.5 a tag type is refused here (tags keep notif_cola_agregar)",
   inherits(tryCatch(notif_cola_agregar_aprob(NULL, "r1", "etiqueta", "x", "y", T0), error = function(e) e), "error"))

cat("== B. decision ==\n")
reqs <- tibble::tibble(id = "r1", folio = "REQ-2026-0001", titulo = "Cemento", empresa = "NCS", proveedor = "Cemex",
                       monto = 185000, moneda = "MXN", creado_por = "compras1", creado = T0, ligada_en = as.POSIXct(NA, tz = "UTC"),
                       provision_id = NA_character_, papelera_en = as.POSIXct(NA, tz = "UTC"))
cfg <- list(activo = TRUE, desde = T0 - 3600)
ap <- function(...) { d <- list(...); tibble::tibble(id = vapply(d, `[[`, "", 1), requisicion_id = "r1",
  decision = vapply(d, `[[`, "", 2), comentario = vapply(d, `[[`, "", 3), motivo = NA_character_, por = "jefe",
  en = T0 + seq_along(d) * 60) }
sin <- ap()[0, ]
fila_pa <- c1[1, ]
ok("B.1 por_aprobar still waiting (no decision): send", identical(notif_decidir(fila_pa, NULL, reqs, sin, cfg), "enviar"))
ok("B.2 approved before the wait ended: drop (etapa)",
   identical(notif_decidir(fila_pa, NULL, reqs, ap(c("a1", "aprobada", NA)), cfg), "etapa"))
ok("B.3 returned and sent again: the first round's row drops; the new round's row sends",
   identical(notif_decidir(fila_pa, NULL, reqs, ap(c("a1", "devuelta", "x"), c("a2", "reenviada", NA)), cfg), "etapa") &&
   identical(notif_decidir(notif_cola_agregar_aprob(NULL, "r1", "por_aprobar", "a2", "compras1", T0)[1, ], NULL, reqs,
                           ap(c("a1", "devuelta", "x"), c("a2", "reenviada", NA)), cfg), "enviar"))
fila_de <- notif_cola_agregar_aprob(NULL, "r1", "decision", "a1", "jefe", T0)[1, ]
ok("B.4 decision still the last one: send", identical(notif_decidir(fila_de, NULL, reqs, ap(c("a1", "devuelta", "falta")), cfg), "enviar"))
ok("B.5 decision overtaken by a newer one: drop (etapa)",
   identical(notif_decidir(fila_de, NULL, reqs, ap(c("a1", "devuelta", "falta"), c("a2", "reenviada", NA)), cfg), "etapa"))
reqs_p <- reqs; reqs_p$papelera_en <- T0
ok("B.6 in the trash: drop (requisicion)", identical(notif_decidir(fila_pa, NULL, reqs_p, sin, cfg), "requisicion"))
etq <- tibble::tibble(id = "f1", requisicion_id = "r1", etiqueta = "urgent", por = "jefe", en = T0)
vieja <- notif_cola_agregar(NULL, "r1", "f1", "urgent", "jefe", T0); vieja$tipo <- NA_character_
ok("B.7 a row from before T165 (tipo NA) goes the tag way, as today", identical(notif_decidir(vieja[1, ], etq, reqs), "enviar"))

cat("== C. recipients ==\n")
usuarios <- tibble::tibble(
  username = c("compras1", "jefe", "teso", "ana", "callado", "compras2"),
  tier     = c("compras", "admin", "finance", "admin", "admin", "compras"),
  email    = c("c1@x.mx", "jefe@x.mx", "teso@x.mx", "ana@x.mx", "callado@x.mx", "c2@x.mx"),
  permisos = c("{}", "{}", "{}", "{}", '{"can_receive_notifications":false}', '{"can_receive_notifications":true}'),
  activo = TRUE, deleted = FALSE)
pa <- notif_destinatarios(usuarios, NULL, NULL, solicitante = "compras1", autor = "compras1", aprobadores = TRUE)
ok("C.1 por_aprobar: only those who may approve and have Notificaciones on (not compras2, who sees Requisiciones)", setequal(pa$usuario, c("jefe", "ana")))
pa2 <- notif_destinatarios(usuarios, NULL, NULL, solicitante = "ana", autor = "ana", aprobadores = TRUE)
ok("C.2 por_aprobar: never its creator, even an approver", setequal(pa2$usuario, "jefe"))
pa3 <- notif_destinatarios(usuarios, NULL, NULL, solicitante = "ana", autor = "jefe", aprobadores = TRUE)
ok("C.3 por_aprobar sent again by someone else: still never its creator", !"ana" %in% pa3$usuario)
de <- notif_destinatarios(usuarios, NULL, NULL, solicitante = "compras1", autor = "jefe", solo_solicitante = TRUE)
ok("C.4 decision: only its requester", identical(de$usuario, "compras1"))
ok("C.5 the tag path is unchanged (defaults)", setequal(notif_destinatarios(usuarios, NULL, NULL, solicitante = "compras1", autor = "jefe")$usuario,
                                                       c("compras1", "ana", "compras2")))   # as on bbd3c908

cat("== D. email ==\n")
dest <- list(usuario = "jefe", idioma = "es")
d_pa <- notif_correo_datos(fila_pa, reqs[1, ])
h_pa <- notif_correo_html(d_pa, dest)
ok("D.1 por_aprobar: subject and line ask for the approval; no tag pill",
   identical(notif_correo_asunto(d_pa, "es"), "Por aprobar: REQ-2026-0001 · Cemento") &&
   grepl("compras1 pide tu aprobación", h_pa, fixed = TRUE) && !grepl(">Etiqueta<", h_pa, fixed = TRUE))
dec <- ap(c("a1", "devuelta", "Falta la cotización <firmada>"))
d_de <- notif_correo_datos(fila_de, reqs[1, ], decision = dec)
h_de <- notif_correo_html(d_de, list(usuario = "compras1", idioma = "es"))
ok("D.2 decision: subject, who decided, and the comment (escaped)",
   identical(notif_correo_asunto(d_de, "es"), "Te la devolvieron: REQ-2026-0001 · Cemento") &&
   grepl("jefe te la devolvió", h_de, fixed = TRUE) && grepl("Falta la cotización &lt;firmada&gt;", h_de, fixed = TRUE))
ok("D.3 in English too", identical(notif_correo_asunto(d_de, "en"), "Returned to you: REQ-2026-0001 · Cemento"))
d_tag <- notif_correo_datos(vieja[1, ], reqs[1, ])
ok("D.4 a tag email is as before", grepl("Etiqueta", notif_correo_asunto(d_tag, "es"), fixed = TRUE) &&
     grepl(">Etiqueta<", notif_correo_html(d_tag, dest), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
