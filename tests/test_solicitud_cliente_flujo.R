# =============================================================================
# tests/test_solicitud_cliente_flujo.R
# «Solicitud de nuevo cliente» end to end, on the REAL tiersServer (testServer,
# S3 in memory) -- Luis, 2026-12-18 (grupo-colibri in prod: «hay que arreglar
# el botón de agregar»). Every step must leave its trace:
#   1  a request: its row (pending), one solicitud_nuevo_cliente line with
#      the client, name, contact and limit; its write is a staff-only
#      "/parte" (never sin_evento); one e-mail to each staff account with
#      can_manage_invites, and one aviso_staff_correo line;
#   2  Aprobar: the folder (carpeta_cliente_creada), the registry, the request
#      approved; aprobacion_cliente with its metadata; the staff e-mail;
#      no sin_evento anywhere; a [CLIENTS] line on entry;
#   3  Aprobar again on the same request: stopped with a notice, an
#      aprobacion_cliente_fallido line, nothing written (it used to be a
#      silent req() or a second pass);
#   4  Aprobar with no request open in the window: notice + fallido line
#      (the silent req() that hid «pulsé y no pasó nada»);
#   5  Rechazar with a reason: rejected, the reason in the row and in the
#      line's metadata; without permission: notice + fallido, nothing saved;
#   6  a new account (avisar_cuenta_nueva, both ways in): the staff e-mail;
#   7  every text of the flow is in the dictionary (es and en), and the
#      band's title inherits the band's colour.
# Run from project root:  Rscript tests/test_solicitud_cliente_flujo.R
# =============================================================================
cat("=== test_solicitud_cliente_flujo ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
IS_ADMIN_DEPLOYMENT <- TRUE
Sys.setenv(HOPDESK_APP_URL = "https://hopdesk.ejemplo.test/app/")   # the e-mails' link
# [CAMBIA NAVIDAD] Not a test of the season: a day outside every theme window,
# so a client born in Marca resolves to Marca any day of the year (in the
# window it is Navidad: tests/test_tema_navidad.R; tema_hoy(), R/tema_registro.R).
Sys.setenv(HD_TEMA_HOY = "2026-07-01")

# What leaves: log rows, e-mails, notices, server-log lines.
logs <- list(); correos <- list(); avisos <- character(); consola <- character()
log_action <- function(...) { logs[[length(logs) + 1L]] <<- list(...); invisible(NULL) }
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  correos[[length(correos) + 1L]] <<- list(to = to, subject = subject, html = html); TRUE }
showNotification <- function(ui, ...) { avisos <<- c(avisos, paste(ui, collapse = "")); invisible("id") }
showModal <- function(ui) invisible(NULL); removeModal <- function(...) invisible(NULL)
acciones <- function() vapply(logs, function(l) as.character(l$action %||% ""), "")
fila_de  <- function(a) { i <- which(acciones() == a); if (length(i)) logs[[i[length(i)]]] else NULL }
limpiar_salidas <- function() { logs <<- list(); correos <<- list(); avisos <<- character(); consola <<- character() }

TOP <- nivel_tope()
cuenta <- function(name, tier, email = NA_character_, permisos = "{}")
  data.frame(id = paste0("id_", name), account_code = paste0("U_", name), username = name, password_hash = "x",
             display_name = toupper(name), tier = tier, client_id = "hd-admin", permisos = permisos,
             group_ids = "[]", allowed_clients = "[]", email = email, requires_password_change = FALSE,
             activo = TRUE, created_at = "", last_login = NA_character_, deleted = FALSE,
             deleted_at = NA_character_, stringsAsFactors = FALSE)
STAFF <- rbind(cuenta("luis", TOP, "luis@ejemplo.com"),
               # staff without can_manage_invites: no mail for him
               cuenta("paco", TOP, "paco@ejemplo.com", permisos = '{"can_manage_invites": false}'))

compartido <- function(user, tier) list(
  current_user_info   = reactiveVal(list(user = user, tier = tier, is_staff = TRUE, client_id = "hd-admin")),
  usuario             = reactiveVal(list(user = user, tier = tier, permisos = permisos_resueltos(tier))),
  effective_client_id = function() "hd-admin", home_client_id = function() "hd-admin",
  current_user = function() user, jump_client_id = function() NULL, permisos_version = reactiveVal(0L),
  hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))

s3_memoria_reset()
assign("hd-admin/usuarios.rds", STAFF, envir = .mem)
CID <- "grupo-prueba"
leer <- function(k) if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL
solicitudes <- function() leer("hd-admin/client_requests.rds")

.al_final <- FALSE
res <- tryCatch(withCallingHandlers(testServer(tiersServer, args = list(shared = compartido("luis", TOP)), {
  session$flushReact()

  # ── 1. The request ────────────────────────────────────────────────────────
  limpiar_salidas()
  session$setInputs(req_client_id = CID, req_display_name = "Grupo Prueba S.A. de C.V.",
                    req_contact_email = "contacto@ejemplo.com", req_max_users = 5, req_notes = "")
  session$setInputs(btn_submit_client_req = 1); session$flushReact()
  r <- solicitudes()
  ok("1 la solicitud queda pendiente", is.data.frame(r) && nrow(r) == 1L && identical(r$status, "pending") &&
       identical(r$client_id_proposed, CID))
  f <- fila_de("solicitud_nuevo_cliente")
  ok("1 una línea solicitud_nuevo_cliente con cliente, nombre, contacto y límite, en hd-admin",
     !is.null(f) && identical(f$client_id, "hd-admin") && identical(f$metadata$cliente, CID) &&
       identical(f$metadata$contacto, "contacto@ejemplo.com") && identical(as.integer(f$metadata$limite), 5L))
  ok("1 su escritura es un /parte de staff, nunca sin_evento",
     "solicitud_nuevo_cliente/parte" %in% acciones() && !"sin_evento" %in% acciones())
  # Luis 2026-12-21: plus the celebratory mail to the client's contact (test_correos_alta.R).
  ok("1 un correo al staff con can_manage_invites (luis), no a quien no lo tiene (paco); y uno al contacto",
     length(correos) == 2L && identical(correos[[1]]$to, "luis@ejemplo.com") &&
       identical(correos[[2]]$to, "contacto@ejemplo.com") &&
       grepl(CID, correos[[1]]$html, fixed = TRUE) && grepl("Grupo Prueba", correos[[1]]$subject, fixed = TRUE))
  f <- fila_de("aviso_staff_correo")
  ok("1 el correo lleva el botón directo a Solicitudes (?ir=solicitudes)",
     grepl("https://hopdesk.ejemplo.test/app/?ir=solicitudes", correos[[1]]$html, fixed = TRUE) &&
       grepl(tr("niveles.correo.staff_alta.boton"), correos[[1]]$html, fixed = TRUE))
  ok("1 ... y una línea aviso_staff_correo: 1 enviado, 0 fallidos",
     !is.null(f) && identical(f$metadata$tipo, "solicitud") && identical(f$metadata$enviados, 1L) &&
       identical(f$metadata$fallidos, 0L))

  # ── 2. Aprobar ────────────────────────────────────────────────────────────
  rid <- r$id
  session$setInputs(`solic-tabla-accion` = list(accion = "detalle", ids = rid, nonce = 1)); session$flushReact()
  limpiar_salidas()
  session$setInputs(btn_approve_req = 1); session$flushReact()
  ok("2 la solicitud queda aprobada, por luis", identical(solicitudes()$status, "approved") &&
       identical(solicitudes()$reviewed_by, "luis"))
  reg <- leer("hd-admin/client_registry.rds")
  ok("2 el cliente entra al registro con su límite", is.data.frame(reg) && identical(reg$client_id, CID) &&
       identical(as.integer(reg$max_users), 5L))
  ok("2 su carpeta existe (empresas.rds)", !is.null(leer(paste0(CID, "/empresas.rds"))))
  cfg <- leer(paste0(CID, "/group_config.rds"))
  ok("2 el cliente nuevo nace con el tema Marca (y la sesión lo resuelve así)",
     identical(cfg$tema, "marca") && identical(tema_de_usuario(NULL, cfg), "marca") &&
       "aprobacion_cliente/parte" %in% acciones())
  ok("2 la línea carpeta_cliente_creada (hd-admin, el cliente)",
     !is.null(f <- fila_de("carpeta_cliente_creada")) && identical(f$client_id, "hd-admin") && identical(f$target_id, CID))
  f <- fila_de("aprobacion_cliente")
  ok("2 la línea aprobacion_cliente con nombre, límite, contacto y quién la pidió",
     !is.null(f) && identical(f$client_id, CID) && identical(f$metadata$cliente, CID) &&
       identical(f$metadata$solicitado_por, "luis") && isTRUE(f$metadata$estado_guardado))
  ok("2 sus escrituras son /parte (registro, solicitud, tema e invitación Dev); ninguna sin_evento",
     sum(acciones() == "aprobacion_cliente/parte") == 4L && !"sin_evento" %in% acciones())
  # Luis 2026-12-21: plus the Dev invitation to the contact (test_dev_por_cliente.R).
  ok("2 el correo de cliente aprobado al staff, la bienvenida al contacto y la invitación Dev",
     length(correos) == 3L && grepl("aprobado", correos[[1]]$subject, ignore.case = TRUE) &&
       identical(correos[[2]]$to, "contacto@ejemplo.com") && identical(correos[[3]]$to, "contacto@ejemplo.com") &&
       identical(fila_de("aviso_staff_correo")$metadata$tipo, "aprobado"))
  ok("2 una línea [CLIENTS] al entrar y otra al terminar",
     any(grepl("[CLIENTS] aprobacion_cliente: luis", consola, fixed = TRUE)) &&
       any(grepl(sprintf("[CLIENTS] Cliente '%s' aprobado por luis", CID), consola, fixed = TRUE)))

  # ── 3. Aprobar again (the window kept open, a double press) ───────────────
  session$userData$reviewing_req_id <- rid
  limpiar_salidas(); antes <- .mem_escrituras
  session$setInputs(btn_approve_req = 2); session$flushReact()
  ok("3 otra vez Aprobar sobre la misma: aviso «ya fue resuelta», nada escrito",
     identical(.mem_escrituras, antes) && any(grepl("ya fue resuelta", avisos, fixed = TRUE)))
  f <- fila_de("aprobacion_cliente_fallido")
  ok("3 ... y su línea aprobacion_cliente_fallido con el motivo", !is.null(f) && identical(f$metadata$cliente, CID) &&
       grepl("approved", f$metadata$motivo, fixed = TRUE) && !length(correos))

  # ── 4. Aprobar with no request open ───────────────────────────────────────
  session$userData$reviewing_req_id <- NULL
  limpiar_salidas(); antes <- .mem_escrituras
  session$setInputs(btn_approve_req = 3); session$flushReact()
  ok("4 sin solicitud abierta: aviso, línea fallido, consola, nada escrito",
     identical(.mem_escrituras, antes) && length(avisos) == 1L &&
       identical(fila_de("aprobacion_cliente_fallido")$metadata$motivo, "ninguna solicitud abierta en la ventana") &&
       any(grepl("aprobacion_cliente detenido", consola, fixed = TRUE)))

  # ── 5. Rechazar, with a reason ────────────────────────────────────────────
  session$setInputs(req_client_id = "otro-grupo", req_display_name = "Otro Grupo", req_contact_email = "",
                    req_max_users = 3)
  session$setInputs(btn_submit_client_req = 2); session$flushReact()
  r2 <- solicitudes(); rid2 <- r2$id[r2$client_id_proposed == "otro-grupo"]
  session$setInputs(`solic-tabla-accion` = list(accion = "detalle", ids = rid2, nonce = 2)); session$flushReact()
  limpiar_salidas()
  session$setInputs(review_rejection_reason = "  duplicado de grupo-prueba "); session$setInputs(btn_reject_req = 1)
  session$flushReact()
  r2 <- solicitudes(); i <- which(r2$id == rid2)
  ok("5 rechazada, con el motivo en la fila", identical(r2$status[i], "rejected") &&
       identical(r2$rejection_reason[i], "duplicado de grupo-prueba"))
  f <- fila_de("rechazo_cliente")
  ok("5 la línea rechazo_cliente (hd-admin) con el motivo en metadata y en el texto",
     !is.null(f) && identical(f$client_id, "hd-admin") && identical(f$metadata$motivo, "duplicado de grupo-prueba") &&
       grepl("duplicado", f$description, fixed = TRUE) && !"sin_evento" %in% acciones())
  ok("5 ningún cliente nuevo ni carpeta por rechazar", !"otro-grupo" %in% leer("hd-admin/client_registry.rds")$client_id &&
       is.null(leer("otro-grupo/empresas.rds")))
  .al_final <<- TRUE
}), message = function(m) { consola <<- c(consola, conditionMessage(m)); invokeRestart("muffleMessage") }),
error = function(e) { message("  ERROR testServer: ", conditionMessage(e)); FALSE })
ok("el módulo corrió hasta el final", isTRUE(.al_final))

# 5b. Without can_approve_clients (a Hopdesk account): stopped, said, logged.
HD <- names(Filter(function(n) isTRUE(n$interno) && !identical(n$rango, TIER_REGISTRY[[TOP]]$rango), TIER_REGISTRY))[1]
modificar_client_requests(function(r) .hd_admin_agregar(r, data.frame(id = "r-hd", requested_by = "x",
  client_id_proposed = "sin-permiso", display_name = "Sin Permiso", contact_email = "", max_users = 2L, notes = "",
  status = "pending", requested_at = "", reviewed_by = NA_character_, reviewed_at = NA_character_,
  rejection_reason = NA_character_, stringsAsFactors = FALSE)))
assign("hd-admin/usuarios.rds", rbind(STAFF, cuenta("hdk", HD)), envir = .mem)
limpiar_salidas()
res <- tryCatch(suppressMessages(testServer(tiersServer, args = list(shared = compartido("hdk", HD)), {
  session$flushReact()
  session$userData$reviewing_req_id <- "r-hd"
  antes <- .mem_escrituras
  session$setInputs(btn_reject_req = 1); session$flushReact()
  ok(sprintf("5b sin can_approve_clients (%s): aviso y línea fallido, nada escrito", HD),
     identical(.mem_escrituras, antes) && length(avisos) == 1L &&
       identical(fila_de("rechazo_cliente_fallido")$metadata$motivo, "la cuenta no tiene can_approve_clients") &&
       identical(solicitudes()$status[solicitudes()$id == "r-hd"], "pending"))
})), error = function(e) { message("  ERROR testServer 5b: ", conditionMessage(e)); FALSE })

# ── 6. A new account, both ways in ──────────────────────────────────────────
limpiar_salidas()
nueva <- data.frame(username = "pia", display_name = "Pía", tier = "admin", activo = TRUE, puesto = "",
                    account_code = "U9", stringsAsFactors = FALSE)
avisos_agregar <- function(...) invisible(TRUE)
cuentas_alguien_recibe_aviso <- function(...) TRUE
suppressMessages(avisar_cuenta_nueva(CID, nueva, por = "luis", via = "alta"))
suppressMessages(avisar_cuenta_nueva(CID, transform(nueva, username = "leo", account_code = "U10"), via = "invitacion"))
ok("6 cuenta nueva por «Nueva cuenta» y por invitación: un correo al staff cada una, con el cliente y el usuario",
   length(correos) == 2L && all(vapply(correos, function(x) identical(x$to, "luis@ejemplo.com"), TRUE)) &&
     grepl("pia", correos[[1]]$html, fixed = TRUE) && grepl("Grupo Prueba", correos[[1]]$subject, fixed = TRUE) &&
     grepl(tr("niveles.correo.staff_alta.via.invitacion"), correos[[2]]$html, fixed = TRUE))
ok("6 una cuenta inactiva no avisa", {
  limpiar_salidas(); suppressMessages(avisar_cuenta_nueva(CID, transform(nueva, activo = FALSE), via = "alta"))
  !length(correos) })

# ── 6b. The link's destino ───────────────────────────────────────────────────
ok("6b ?ir=solicitudes abre Clientes; cualquier otro destino, nada",
   identical(tiers_ir_a("?token=%22x%22&ir=solicitudes&language=%22es%22"), "solicitudes") &&
     is.null(tiers_ir_a("?ir=otra")) && is.null(tiers_ir_a("")) && is.null(tiers_ir_a(NULL)))
ok("6b la barra de Usuarios se arma con selected = Clientes solo para quien revisa",
   grepl('list(id = ns("main_tab"), selected = seleccion)', paste(readLines("R/tiers_module.R", warn = FALSE), collapse = "\n"), fixed = TRUE))
ok("6b un correo de cuenta nueva no lleva el botón", {
  !grepl("?ir=solicitudes", email_staff_alta_html("cuenta", list(cliente = "X", usuario = "u")), fixed = TRUE) })

# ── 7. Dictionary and the band's title ──────────────────────────────────────
src <- paste(readLines("R/tiers_module.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
mail <- paste(readLines("R/email_service.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
literales <- function(txt, patron) unlist(regmatches(txt, gregexpr(patron, txt, useBytes = TRUE)))
claves <- unique(c(literales(src, '"niveles[.](solicitudes|encabezado)[.][a-z_.]+"'),
                   literales(mail, '"niveles[.]correo[.]staff_alta[.][a-z_.]+"')))
claves <- gsub('"', "", claves)
claves <- c(claves[!grepl("\\.$", claves)],
            as.vector(outer(c("solicitud", "aprobado", "cuenta"), c("asunto", "titulo", "texto"),
                            function(a, b) paste0("niveles.correo.staff_alta.", a, ".", b))),
            paste0("niveles.correo.staff_alta.campo.", STAFF_ALTA_CAMPOS),
            paste0("niveles.solicitudes.estado.", c("approved", "rejected")))
for (idioma in c("es", "en")) {
  d <- jsonlite::fromJSON(sprintf("www/i18n/%s.json", idioma))
  falta <- setdiff(claves, names(d))
  ok(sprintf("7 %s: las %d claves del flujo existen (%s)", idioma, length(claves),
             if (length(falta)) paste(falta, collapse = ", ") else "todas"), !length(falta))
}
ok("7 los modales del flujo ya no tienen textos fijos",
   !grepl('"Revisar solicitud"|"Enviar solicitud"|"Motivo de rechazo|Gesti\\\\u00f3n de Usuarios', src))
css <- paste(readLines("R/ui_components.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
ok("7 el título de la banda .tiers-header hereda el color de la banda",
   grepl(".tiers-header :is(h1, h2, h3, h4, h5, h6) { color: inherit; }", css, fixed = TRUE))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
