# =============================================================================
# tests/test_dev_por_cliente.R
# Luis 2026-12-21: every client has a Dev (the client's IT tier, the only one
# that opens every client function).
#   A  pure: dev_vivo(), invitacion_dev_pendiente(), clientes_sin_dev()
#   B  invitar_dev_cliente(): only the top tier, only a valid e-mail; the
#      invitation is the IT tier for that client; a failed mail keeps it
#   C  the real tiersServer: Aprobar invites the Dev (the row, the mail, the
#      log line); without a contact e-mail it says so and nothing is invited
#   D  the notices: Usuarios of a client without Dev (and without a pending
#      Dev invitation) and Clientes for the staff; none once there is a Dev
# Counter-test: on 4c302845 none of these functions nor outputs exist.
# Run from project root:  Rscript --vanilla tests/test_dev_por_cliente.R
# =============================================================================
cat("=== test_dev_por_cliente ===\n\n")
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
Sys.setenv(HOPDESK_APP_URL = "https://hopdesk.ejemplo.test/app/")
Sys.setenv(HD_TEMA_HOY = "2026-07-01")
logs <- list(); correos <- list(); avisos <- character()
log_action <- function(...) { logs[[length(logs) + 1L]] <<- list(...); invisible(NULL) }
CORREO_OK <- TRUE
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  correos[[length(correos) + 1L]] <<- list(to = to, subject = subject, html = html); CORREO_OK }
showNotification <- function(ui, ...) { avisos <<- c(avisos, paste(ui, collapse = "")); invisible("id") }
showModal <- function(ui) invisible(NULL); removeModal <- function(...) invisible(NULL)
acciones <- function() vapply(logs, function(l) as.character(l$action %||% ""), "")
fila_de  <- function(a) { i <- which(acciones() == a); if (length(i)) logs[[i[length(i)]]] else NULL }
limpiar  <- function() { logs <<- list(); correos <<- list(); avisos <<- character() }

TOP <- nivel_tope(); TI <- nivel_ti(); STAFF2 <- setdiff(niveles_staff(), TOP)[1]
CLI <- niveles_invitables()[1]
cuenta <- function(name, tier, cid = "hd-admin", email = NA_character_, activo = TRUE, deleted = FALSE)
  data.frame(id = paste0("id_", name), account_code = paste0("U_", name), username = name, password_hash = "x",
             display_name = toupper(name), tier = tier, client_id = cid, permisos = "{}",
             group_ids = "[]", allowed_clients = "[]", email = email, requires_password_change = FALSE,
             activo = activo, created_at = "", last_login = NA_character_, deleted = deleted,
             deleted_at = NA_character_, stringsAsFactors = FALSE)
inv <- function(cid, tier, status = "pending", horas = 48)
  data.frame(token = paste0("t", cid, tier, status), email = "x@y.mx", display_name = "X", client_id = cid, tier = tier,
             invited_by = "luis", created_at = "", status = status, accepted_at = NA_character_,
             expires_at = format(Sys.time() + horas * 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), stringsAsFactors = FALSE)

cat("== A. pure ==\n")
ok("A.1 dev_vivo: a live Dev yes; deactivated, deleted, other tiers or no table: no",
   dev_vivo(rbind(cuenta("a", CLI, "c"), cuenta("d", TI, "c"))) &&
     !dev_vivo(cuenta("d", TI, "c", activo = FALSE)) && !dev_vivo(cuenta("d", TI, "c", deleted = TRUE)) &&
     !dev_vivo(cuenta("a", CLI, "c")) && !dev_vivo(NULL))
ok("A.2 invitacion_dev_pendiente: pending + IT tier + that client + not expired",
   invitacion_dev_pendiente(inv("c", TI), "c") && !invitacion_dev_pendiente(inv("c", TI, "accepted"), "c") &&
     !invitacion_dev_pendiente(inv("c", TI, horas = -1), "c") && !invitacion_dev_pendiente(inv("c", CLI), "c") &&
     !invitacion_dev_pendiente(inv("otro", TI), "c") && !invitacion_dev_pendiente(NULL, "c"))
tablas <- list(con = cuenta("d", TI, "con"), sin = cuenta("a", CLI, "sin"), inv = cuenta("a", CLI, "inv"))
r <- clientes_sin_dev(c("con", "sin", "inv", "roto", "hd-admin"),
                      leer_usuarios = function(cid) if (cid == "roto") stop("403") else tablas[[cid]],
                      invites = inv("inv", TI))
ok("A.3 clientes_sin_dev: only the one with neither; an unreadable folder apart; never hd-admin",
   identical(r$sin_dev, "sin") && identical(r$no_leidos, "roto"))

cat("== B. invitar_dev_cliente ==\n")
s3_memoria_reset(); assign("hd-admin/pending_invites.rds", .schema_pending_invites(), envir = .mem)
pend <- function() get("hd-admin/pending_invites.rds", envir = .mem)
limpiar()
ok("B.1 not the top tier, or a bad e-mail: NULL, nothing written, no mail",
   is.null(invitar_dev_cliente("c", "C", "dev@c.mx", por = "x", por_nivel = STAFF2)) &&
     is.null(invitar_dev_cliente("c", "C", "", por = "x", por_nivel = TOP)) &&
     is.null(invitar_dev_cliente("c", "C", NA, por = "x", por_nivel = TOP)) &&
     is.null(invitar_dev_cliente("c", "C", "no-es-correo", por = "x", por_nivel = TOP)) &&
     !nrow(pend()) && !length(correos))
d <- invitar_dev_cliente("c", "Grupo C", " Dev@C.mx ", por = "luis", por_nivel = TOP)
ok("B.2 the top: one IT-tier invitation for that client, its mail with the link",
   is.list(d) && isTRUE(d$enviado) && nrow(pend()) == 1L && identical(pend()$tier, TI) &&
     identical(pend()$client_id, "c") && identical(pend()$email, "dev@c.mx") &&
     length(correos) == 1L && identical(correos[[1]]$to, "dev@c.mx") &&
     grepl("Grupo C", correos[[1]]$subject, fixed = TRUE) && grepl(d$token, correos[[1]]$html, fixed = TRUE))
CORREO_OK <- FALSE
d2 <- invitar_dev_cliente("c2", "C2", "dev@c2.mx", por = "luis", por_nivel = TOP)
CORREO_OK <- TRUE
ok("B.3 the mail fails: enviado FALSE, the invitation stays", identical(d2$enviado, FALSE) && nrow(pend()) == 2L)

cat("== C/D. the real tiersServer ==\n")
compartido <- function(user, tier, cid = "hd-admin") list(
  current_user_info   = reactiveVal(list(user = user, tier = tier, is_staff = is_staff_tier(tier), client_id = "hd-admin")),
  usuario             = reactiveVal(list(user = user, tier = tier, permisos = permisos_resueltos(tier))),
  effective_client_id = function() cid, home_client_id = function() "hd-admin",
  current_user = function() user, jump_client_id = function(...) if (cid == "hd-admin") NULL else cid,
  permisos_version = reactiveVal(0L), hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
s3_memoria_reset()
assign("hd-admin/usuarios.rds", cuenta("luis", TOP, email = "luis@ejemplo.com"), envir = .mem)
assign("hd-admin/pending_invites.rds", .schema_pending_invites(), envir = .mem)
CID <- "grupo-dev"; CID2 <- "grupo-sin-correo"
leer <- function(k) if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL
html <- function(x) paste(as.character(x$html %||% ""), collapse = "")
aprobar <- function(session, cid, correo, n) {
  session$setInputs(req_client_id = cid, req_display_name = paste("Nombre", cid),
                    req_contact_email = correo, req_max_users = 5, req_notes = "")
  session$setInputs(btn_submit_client_req = n); session$flushReact()
  r <- leer("hd-admin/client_requests.rds"); rid <- r$id[r$client_id_proposed == cid]
  session$setInputs(`solic-tabla-accion` = list(accion = "detalle", ids = rid, nonce = n)); session$flushReact()
  limpiar()
  session$setInputs(btn_approve_req = n); session$flushReact()
}
fin <- FALSE; aviso_clientes <- ""
tryCatch(suppressMessages(testServer(tiersServer, args = list(shared = compartido("luis", TOP)), {
  session$flushReact()
  aprobar(session, CID, "dev@grupo-dev.mx", 1)
  p <- leer("hd-admin/pending_invites.rds")
  ok("C.1 Aprobar invites the Dev: one IT-tier invitation for the client, to the contact",
     identical(leer("hd-admin/client_registry.rds")$client_id, CID) &&
       sum(p$client_id == CID & p$tier == TI & p$status == "pending") == 1L &&
       identical(p$email[p$client_id == CID], "dev@grupo-dev.mx"))
  ok("C.2 ... its mail to the contact, its log line, and a notice saying so",
     any(vapply(correos, function(x) identical(x$to, "dev@grupo-dev.mx"), NA)) &&
       !is.null(f <- fila_de("invitacion_dev_cliente")) && identical(f$client_id, CID) && isTRUE(f$metadata$correo_enviado) &&
       any(grepl("dev@grupo-dev.mx", avisos, fixed = TRUE)))
  aprobar(session, CID2, "", 2)
  ok("C.3 without a contact e-mail: approved, no invitation, a warning",
     CID2 %in% leer("hd-admin/client_registry.rds")$client_id &&
       !any(leer("hd-admin/pending_invites.rds")$client_id == CID2) &&
       any(avisos == tr("niveles.dev.no_invitado")) && is.null(fila_de("invitacion_dev_cliente")))
  session$setInputs(main_tab = "clients"); session$flushReact()
  aviso_clientes <<- html(output$clientes_sin_dev_ui)
  fin <<- TRUE
})), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
ok("D.1 Clientes (staff): the client without Dev nor invitation is listed; the invited one is not",
   fin && grepl(paste("Nombre", CID2), aviso_clientes, fixed = TRUE) && !grepl(paste("Nombre", CID), aviso_clientes, fixed = TRUE))

usuarios_ui <- function(cid, tier, user = "luis") {
  out <- NA
  tryCatch(suppressMessages(testServer(tiersServer, args = list(shared = compartido(user, tier, cid)), {
    session$flushReact()
    out <<- tryCatch(html(output$sin_dev_ui), error = function(e) "")
  })), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
  out
}
t1 <- tr("niveles.dev.sin_dev_titulo", nivel = nivel_nombre(TI))
a_inv <- usuarios_ui(CID, TOP)
a_sin <- usuarios_ui(CID2, TOP)
ok("D.2 Usuarios of a client: nothing while its Dev invitation is pending; the notice when there is none (top: «invítalo»)",
   identical(a_inv, "") && grepl(t1, a_sin, fixed = TRUE) &&
     grepl(tr("niveles.dev.sin_dev_tope", nivel = nivel_nombre(TI)), a_sin, fixed = TRUE))
assign(paste0(CID2, "/usuarios.rds"), cuenta("adm", CLI, CID2), envir = .mem)
a_cli <- usuarios_ui(CID2, TI, user = "adm")
assign(paste0(CID2, "/usuarios.rds"), rbind(cuenta("adm", CLI, CID2), cuenta("dev", TI, CID2)), envir = .mem)
a_dev <- usuarios_ui(CID2, TOP)
ok("D.3 a client-side viewer gets «pide a HopDesk»; once a live Dev exists, no notice",
   grepl(tr("niveles.dev.sin_dev_cliente", nivel = nivel_nombre(TI)), a_cli, fixed = TRUE) && identical(a_dev, ""))

cat("== E. the included Dev takes no seat (Luis: «viene incluido») ==\n")
cinco <- rbind(cuenta("a", CLI, "c"), cuenta("b", CLI, "c"), cuenta("e", CLI, "c"), cuenta("f", CLI, "c"))
ok("E.1 one live Dev is included; a second takes a seat; a deleted one is not included",
   identical(cuentas_con_lugar(cinco), 4L) && identical(cuentas_con_lugar(rbind(cinco, cuenta("d", TI, "c"))), 4L) &&
     identical(cuentas_con_lugar(rbind(cinco, cuenta("d", TI, "c"), cuenta("d2", TI, "c"))), 5L) &&
     is.na(cuenta_dev_incluida(cuenta("d", TI, "c", deleted = TRUE))) &&
     identical(cuenta_dev_incluida(rbind(cinco, cuenta("d", TI, "c"))), "U_d") &&
     identical(cuenta_dev_incluida(rbind(cuenta("d", TI, "c"), cinco, cuenta("d2", TI, "c"))), "U_d"))
s3_memoria_reset()
assign("hd-admin/client_registry.rds", .hd_admin_agregar(.schema_client_registry()[0, , drop = FALSE],
       data.frame(client_id = "c", display_name = "Grupo C", status = "active", max_users = 5L, current_users = 9L,
                  stringsAsFactors = FALSE)), envir = .mem)
assign("c/usuarios.rds", rbind(cinco, cuenta("d", TI, "c")), envir = .mem)
update_client_user_count("c")
ok("E.2 update_client_user_count: 4 accounts + the Dev = 4 used",
   identical(as.integer(get("hd-admin/client_registry.rds", envir = .mem)$current_users), 4L))
assign("hd-admin/usuarios.rds", cuenta("luis", TOP, email = "luis@ejemplo.com"), envir = .mem)
cupo <- ""
tryCatch(suppressMessages(testServer(tiersServer, args = list(shared = compartido("luis", TOP, "c")), {
  session$flushReact(); cupo <<- html(output$cupo_ui)
})), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
ok("E.3 Usuarios of the client (the seats strip): 4 used of 5 with the Dev not added, and the Dev line apart",
   grepl('aria-valuenow="4"', cupo, fixed = TRUE) && grepl('aria-valuemax="5"', cupo, fixed = TRUE) &&
     grepl(tr("niveles.cupo.dev_incluida"), cupo, fixed = TRUE) &&
     identical(cupo_cliente(rbind(cinco, cuenta("d", TI, "c")), get("hd-admin/client_registry.rds", envir = .mem), "c")$usadas, 4L))
limpiar(); assign("hd-admin/pending_invites.rds", .schema_pending_invites(), envir = .mem)
invitar_dev_cliente("c", "Grupo C", "dev@c.mx", por = "luis", por_nivel = TOP)
ok("E.4 the Dev invitation says it comes included; another invitation does not",
   grepl(tr("niveles.correo.invitacion.dev_incluida"), correos[[1]]$html, fixed = TRUE) &&
     !grepl(tr("niveles.correo.invitacion.dev_incluida"), email_invite_html("X", "C", "https://x/?invite=1"), fixed = TRUE))
ok("E.5 the capacity mails (warning and full) carry the included Dev line",
   grepl(tr("niveles.correo.limite.dev_incluida"), email_user_limit_warning_html("C", 4L, 5L), fixed = TRUE) &&
     grepl(tr("niveles.correo.limite.dev_incluida"), email_user_limit_reached_html("C", 5L, 5L), fixed = TRUE))

# A FULL client (5 of 5 without Dev): the included Dev is still invited and
# activated; a second Dev invitation, or a client-tier one, is refused.
lleno <- rbind(cinco, cuenta("g", CLI, "c"))
s3_memoria_reset()
assign("hd-admin/client_registry.rds", .hd_admin_agregar(.schema_client_registry()[0, , drop = FALSE],
       data.frame(client_id = "c", display_name = "Grupo C", status = "active", max_users = 5L, current_users = 5L,
                  stringsAsFactors = FALSE)), envir = .mem)
assign("c/usuarios.rds", lleno, envir = .mem)
assign("hd-admin/pending_invites.rds", .schema_pending_invites(), envir = .mem)
assign("hd-admin/username_index.rds", data.frame(username = lleno$username, home_folder = "c", account_code = lleno$account_code,
       created_at = "", active = TRUE, stringsAsFactors = FALSE), envir = .mem)
lleno_err <- function(expr) tryCatch({ expr; FALSE }, cupo_lleno = function(e) TRUE)
t_dev <- tryCatch(create_invite("dev@c.mx", "Dev", "c", TI, "luis", usuarios = lleno), cupo_lleno = function(e) NULL)
ok("E.6 full client: the included Dev's invitation passes; a second Dev or a client-tier invitation is refused",
   is.character(t_dev) && lleno_err(create_invite("dev2@c.mx", "Dev2", "c", TI, "luis", usuarios = lleno)) &&
     lleno_err(create_invite("x@c.mx", "X", "c", CLI, "luis", usuarios = lleno)))
fila_dev <- cuenta("devnuevo", TI, "c"); fila_cli <- cuenta("clinuevo", CLI, "c")
ok("E.7 full client: the included Dev's account is saved; a client-tier one is refused",
   !lleno_err(guardar_cuenta_nueva(lleno, fila_dev, "c")) && "devnuevo" %in% get("c/usuarios.rds", envir = .mem)$username &&
     lleno_err(guardar_cuenta_nueva(get("c/usuarios.rds", envir = .mem), fila_cli, "c")))

# One seat left (5 of 6) and the included Dev's invitation pending: that
# invitation takes no seat, so one client-tier invitation still fits; a second does not.
s3_memoria_reset()
assign("hd-admin/client_registry.rds", .hd_admin_agregar(.schema_client_registry()[0, , drop = FALSE],
       data.frame(client_id = "c", display_name = "Grupo C", status = "active", max_users = 6L, current_users = 5L,
                  stringsAsFactors = FALSE)), envir = .mem)
assign("c/usuarios.rds", lleno, envir = .mem)
assign("hd-admin/pending_invites.rds", .schema_pending_invites(), envir = .mem)
t_dev8 <- tryCatch(create_invite("dev@c.mx", "Dev", "c", TI, "luis", usuarios = lleno), cupo_lleno = function(e) NULL)
t_cli8 <- tryCatch(create_invite("y@c.mx", "Y", "c", CLI, "luis", usuarios = lleno), cupo_lleno = function(e) NULL)
ok("E.8 the pending Dev invitation takes no seat: the last seat goes to a client-tier invitation, then full",
   is.character(t_dev8) && is.character(t_cli8) && lleno_err(create_invite("z@c.mx", "Z", "c", CLI, "luis", usuarios = lleno)))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
