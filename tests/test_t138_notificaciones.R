# =============================================================================
# tests/test_t138_notificaciones.R
# T138 F3 (R/notificaciones.R), loaded the way the job loads it
# (scripts/avisos_job.R's job_cargar() plus R/requisiciones_persistence.R
# and R/notificaciones.R, no shiny app):
#   A  the queue: one row per tag put, same key never twice; what is due
#      (>= NOTIF_ESPERA_MIN, not closed)
#   B  the decision at send time: same tag row -> send; changed, taken off,
#      trashed or gone -> drop
#   C  recipients: Notificaciones + Requisiciones, the requester unless
#      turned off on purpose, never the tag's author, all their addresses
#   D  the email: escaped, no var(), the pill in the theme's hex with AA
#      contrast, every theme
#   E  the vigía: only staff / TI, only more than NOTIF_VIGIA_HORAS late
# Counter-test: on e75420ec R/notificaciones.R does not exist.
# Run from project root:  Rscript --vanilla tests/test_t138_notificaciones.R
# =============================================================================
cat("=== test_t138_notificaciones ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("scripts/notificaciones_job.R")   # defines; runs nothing (sourced, not Rscript)
cargado <- tryCatch({ suppressMessages(suppressWarnings(notif_cargar())); TRUE },   # the job's own list (NOTIF_JOB_ARCHIVOS)
                    error = function(e) { message("  ERROR al cargar: ", conditionMessage(e)); FALSE })
ok("0 R/notificaciones.R and R/notificaciones_correo.R load with the job's files, without shiny",
   cargado && exists("notif_destinatarios") && exists("notif_vigia_avisos"))

T0 <- as.POSIXct("2026-12-03 15:00:00", tz = "UTC")
cat("== A. queue ==\n")
c1 <- notif_cola_agregar(NULL, c("r1", "r2"), c("f1", "f2"), "urgent", "jefe", T0)
ok("A.1 one row per requisition, keyed requisition|tag|when", nrow(c1) == 2L &&
     identical(c1$id[1], "r1|urgent|2026-12-03T15:00:00.000Z") && identical(c1$etiqueta_fila_id, c("f1", "f2")))
ok("A.2 the same tag at the same moment is not added again", nrow(notif_cola_agregar(c1, "r1", "f1", "urgent", "jefe", T0)) == 2L)
ok("A.3 the same requisition tagged again later is a new row", nrow(notif_cola_agregar(c1, "r1", "f9", "urgent", "jefe", T0 + 60)) == 3L)
env0 <- .schema_notif_enviadas()
ok("A.4 before 30 minutes nothing is due; at 30 it is",
   nrow(notif_por_procesar(c1, env0, T0 + 29 * 60)) == 0L && nrow(notif_por_procesar(c1, env0, T0 + 30 * 60)) == 2L)
cierre <- tibble::tibble(id = "x", clave = c1$id[1], usuario = NA_character_, estado = "procesada", motivo = NA_character_,
                         en = T0, resend_id = NA_character_)
envio <- tibble::tibble(id = "y", clave = c1$id[2], usuario = "ana", estado = "enviada", motivo = NA_character_,
                        en = T0, resend_id = "re_1")
ok("A.5 a closed row is no longer due; one only sent to someone still is (not closed)",
   identical(notif_por_procesar(c1, dplyr::bind_rows(env0, cierre, envio), T0 + 3600)$id, c1$id[2]))

cat("== B. decision ==\n")
reqs <- tibble::tibble(id = c("r1", "r2"), folio = c("REQ-2026-0001", "REQ-2026-0002"), titulo = c("Cemento", "Luz"),
                       empresa = "NCS", proveedor = "Cemex", monto = c(185000, 18450.5), moneda = "MXN",
                       creado_por = "compras1", papelera_en = as.POSIXct(c(NA, NA), tz = "UTC"))
etq <- tibble::tibble(id = c("f1", "f2"), requisicion_id = c("r1", "r2"), etiqueta = "urgent", por = "jefe", en = T0)
fila <- function(i) c1[i, ]
ok("B.1 the same tag row: send", identical(notif_decidir(fila(1), etq, reqs), "enviar"))
ok("B.2 changed to another tag: drop (etiqueta)",
   identical(notif_decidir(fila(1), dplyr::bind_rows(etq, tibble::tibble(id = "f3", requisicion_id = "r1", etiqueta = "both",
                                                                       por = "jefe", en = T0 + 60)), reqs), "etiqueta"))
ok("B.3 taken off: drop (etiqueta)",
   identical(notif_decidir(fila(1), dplyr::bind_rows(etq, tibble::tibble(id = "f3", requisicion_id = "r1", etiqueta = NA_character_,
                                                                       por = "jefe", en = T0 + 60)), reqs), "etiqueta"))
ok("B.4 taken off and put back (same letter, new row): this row drops -- the new row has its own",
   identical(notif_decidir(fila(1), dplyr::bind_rows(etq, tibble::tibble(id = c("f3", "f4"), requisicion_id = "r1",
     etiqueta = c(NA, "urgent"), por = "jefe", en = T0 + c(60, 120))), reqs), "etiqueta"))
r_pap <- reqs; r_pap$papelera_en[1] <- T0 + 60
ok("B.5 in the trash or gone: drop (requisicion)",
   identical(notif_decidir(fila(1), etq, r_pap), "requisicion") && identical(notif_decidir(fila(1), etq, reqs[2, ]), "requisicion"))

cat("== C. recipients ==\n")
T_REQ <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]
T_SIN <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && !isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]
cat("nivel con Notificaciones:", T_REQ, "· sin:", T_SIN, "\n")
usu <- function(nombre, tier, permisos = "{}", extra = NA_character_, deleted = FALSE)
  tibble::tibble(username = nombre, email = paste0(nombre, "@x.mx"), tier = tier, permisos = permisos,
                 emails_extra = extra, deleted = deleted, activo = TRUE)
U <- dplyr::bind_rows(usu("jefe", T_REQ), usu("ana", T_REQ, extra = '["ana.casa@y.mx"]'), usu("compras1", T_SIN),
                      usu("compras2", T_SIN), usu("baja", T_REQ, deleted = TRUE),
                      usu("callado", T_REQ, permisos = '{"can_receive_notifications": false}'))
d <- notif_destinatarios(U, NULL, NULL, solicitante = "compras1", autor = "jefe")
ok("C.1 Notificaciones holders and the requester; not the author, not a deleted one, not one who turned it off",
   setequal(d$usuario, c("ana", "compras1")))
ok("C.2 all of a user's addresses (T124), main first", identical(d$correos[[match("ana", d$usuario)]], c("ana@x.mx", "ana.casa@y.mx")))
ok("C.3 a requester who turned it off on purpose gets nothing",
   !"compras1" %in% notif_destinatarios(dplyr::bind_rows(U[U$username != "compras1", ],
     usu("compras1", T_SIN, '{"can_receive_notifications": false}')), NULL, NULL, "compras1", "jefe")$usuario)
ok("C.4 the author is left out even when they asked for it", !"compras1" %in% notif_destinatarios(U, NULL, NULL, "compras1", "compras1")$usuario)
ok("C.5 without can_view_requisiciones: nobody, the requester included",
   !nrow(notif_destinatarios(dplyr::bind_rows(usu("ana", T_REQ, '{"can_view_requisiciones": false}')), NULL, NULL, "ana", "jefe")))
ok("C.6 Reportes off for the tier (client config): Notificaciones follows, only the requester remains",
   identical(notif_destinatarios(U, setNames(list(list(can_receive_weekly_email = FALSE)), T_REQ), NULL, "compras1", "jefe")$usuario,
             "compras1"))
ok("C.7 the language from the user's preferences",
   identical(notif_destinatarios(U, NULL, tibble::tibble(usuario = "ana", datos = '{"idioma":"en"}'), NA, "jefe")$idioma[
     notif_destinatarios(U, NULL, tibble::tibble(usuario = "ana", datos = '{"idioma":"en"}'), NA, "jefe")$usuario == "ana"], "en"))

cat("== D. the email ==\n")
lum <- function(h) { v <- strtoi(c(substr(h, 2, 3), substr(h, 4, 5), substr(h, 6, 7)), 16L) / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4); sum(c(0.2126, 0.7152, 0.0722) * v) }
contraste <- function(a, b) { l <- sort(c(lum(a), lum(b)), decreasing = TRUE); (l[1] + 0.05) / (l[2] + 0.05) }
temas <- c("marca", "clasico")
ok("D.1 the pill's hex for every tag and theme, AA contrast (>= 4.5)",
   all(vapply(temas, function(tm) all(vapply(REQ_ETIQUETAS, function(e) {
     cc <- notif_pastilla_colores(e, tm); grepl("^#[0-9A-Fa-f]{6}$", cc$fondo) && contraste(cc$fondo, cc$tinta) >= 4.5 }, logical(1))),
     logical(1))))
req_malo <- reqs[1, ]; req_malo$titulo <- "<script>alert(1)</script> & co"
dd <- notif_correo_datos(fila(1), req_malo, tema = "marca", url = "https://app.hopdesk.app/?x=1&y=2")
h <- notif_correo_html(dd, list(idioma = "es"))
ok("D.2 HTML escaped: a title with markup never becomes markup", !grepl("<script>", h, fixed = TRUE) &&
     grepl("&lt;script&gt;", h, fixed = TRUE))
ok("D.3 no var() anywhere (an email has no CSS variables)", !grepl("var(", h, fixed = TRUE))
ok("D.4 folio, amount with its code, requester, the letter, the button with the escaped link",
   grepl("REQ-2026-0001", h, fixed = TRUE) && grepl(monto_moneda(185000, "MXN"), h, fixed = TRUE) &&
     grepl("compras1", h, fixed = TRUE) && grepl(">A</span>", h, fixed = TRUE) &&
     grepl("https://app.hopdesk.app/?x=1&amp;y=2", h, fixed = TRUE))
ok("D.5 the subject says the letter and the folio, in each language",
   identical(notif_correo_asunto(dd, "es"), paste0("Etiqueta A: REQ-2026-0001 · ", req_malo$titulo)) &&
     startsWith(notif_correo_asunto(dd, "en"), "Tag A: "))
ok("D.6 in English the texts are English", grepl("Open the requisition", notif_correo_html(dd, list(idioma = "en")), fixed = TRUE))
ok("D.7 the theme is restored after building (a later weekly email is not tinted)",
   { antes <- .cr_C; invisible(notif_correo_html(modifyList(dd, list(tema = "clasico")), list(idioma = "es"))); identical(.cr_C, antes) })

cat("== E. vigía ==\n")
.mem <- new.env()
LECTURAS <- 0L
leer_tabla_para_escribir <- function(key, client_id, schema) {
  LECTURAS <<- LECTURAS + 1L
  if (isTRUE(.mem$falla)) stop("S3 caído")
  get0(paste0(client_id, "/", key), envir = .mem, ifnotfound = schema())
}
assign(paste0("acme/", NOTIF_PENDIENTES_KEY), c1, envir = .mem)
ti <- list(user = "dev1", tier = nivel_ti()); staff <- list(user = "luis", tier = niveles_staff()[1])
otro <- list(user = "ana", tier = setdiff(niveles_cliente(), nivel_ti())[1])
tarde <- T0 + (NOTIF_ESPERA_MIN * 60 + NOTIF_VIGIA_HORAS * 3600) + 60
ok("E.1 TI and staff see it once a row is more than 2 h late; it counts the rows",
   nrow(notif_vigia_avisos("acme", ti, tarde)) == 1L && nrow(notif_vigia_avisos("acme", staff, tarde)) == 1L &&
     notif_vigia_avisos("acme", ti, tarde)$contador == 2L)
ok("E.2 not yet 2 h late: nothing", !nrow(notif_vigia_avisos("acme", ti, tarde - 120)))
ok("E.3 any other tier: nothing, and it does not even read S3",
   { LECTURAS <<- 0L; r <- nrow(notif_vigia_avisos("acme", otro, tarde)) == 0L; r && LECTURAS == 0L })
ok("E.4 a failed read shows nothing", { .mem$falla <- TRUE; r <- !nrow(notif_vigia_avisos("acme", ti, tarde)); .mem$falla <- FALSE; r })
assign(paste0("acme/", NOTIF_ENVIADAS_KEY), dplyr::bind_rows(env0, cierre, transform(cierre, clave = c1$id[2], id = "z")), envir = .mem)
ok("E.5 every row closed: nothing", !nrow(notif_vigia_avisos("acme", ti, tarde)))
ok("E.6 its niveles are TI + staff (avisos_visibles filters by them too)",
   { rm(list = paste0("acme/", NOTIF_ENVIADAS_KEY), envir = .mem)
     setequal(jsonlite::fromJSON(notif_vigia_avisos("acme", ti, tarde)$niveles), c(nivel_ti(), niveles_staff())) })

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
