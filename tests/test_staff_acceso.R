# =============================================================================
# tests/test_staff_acceso.R
# Luis 2026-12-21: no member of the HopDesk staff may give staff access by
# accident. Giving a staff tier (creating an account at one, or moving one to
# it) needs: the folder is hd-admin, the giver is the top tier, the giver holds
# can_grant_staff_access, and a confirmation where the giver TYPES the target
# user name. Its log row is "otorgar_acceso_staff". An invitation never ends
# in a staff tier nor in hd-admin.
#   A  pure: the key, nivel_staff_permitido(), usuarios_promovidos_a_staff()
#   B  the write itself (auth_save_usuarios): the last wall
#   C  activar_invitacion(): a stored staff/hd-admin invitation is refused
#   D  the real tiersServer: the other staff tier, the top in a jump, the top
#      at home (confirmation typed wrong, then right), the top without the key
# Counter-test: on c5bf5ea3 the other staff tier creates a staff account at
# home, the write takes any staff tier, and an invitation row for a staff
# tier is activated.
# Run from project root:  Rscript --vanilla tests/test_staff_acceso.R
# =============================================================================
cat("=== test_staff_acceso ===\n\n")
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
auth_get_credentials <- function() data.frame(user = character(), stringsAsFactors = FALSE)
auth_invalidate_credentials <- function(client_id = NULL) invisible(NULL)
.migrate_legacy_passwords <- function(raw, cid) raw
update_client_user_count <- function(...) invisible(NULL)
notify_user_limit <- function(...) invisible(NULL)
avisar_cuenta_nueva <- function(...) invisible(NULL)
avisos_agregar <- function(...) "id"
LOGS <- list()
log_action <- function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }
showNotification <- function(ui, ...) invisible("id")
MODALES <- 0L
showModal <- function(ui) { MODALES <<- MODALES + 1L; invisible(NULL) }
removeModal <- function(...) invisible(NULL)

K <- "can_grant_staff_access"
TOPE <- nivel_tope(); TI <- nivel_ti()
STAFF2 <- setdiff(niveles_staff(), TOPE)[1]
CLI <- niveles_invitables()[length(niveles_invitables())]   # the lowest client tier
cat("tope:", TOPE, "· staff:", STAFF2, "· cliente:", CLI, "\n")
ov <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE))
yo <- function(tier, permisos = "{}") puede(list(permisos = permisos_resueltos(tier, permisos)), K)

cat("== A. pure ==\n")
ok("A.1 the key exists, internal, with a name in es and en; the top holds it, the other staff tier not",
   K %in% permisos_claves() && permiso_interno(K) && nzchar(permiso_nombre(K)) && !identical(permiso_nombre(K), K) &&
     isTRUE(permisos_resueltos(TOPE)[[K]]) && !isTRUE(permisos_resueltos(STAFF2)[[K]]))
ok("A.2 nivel_staff_permitido: a client tier always; a staff tier only top + key + hd-admin",
   nivel_staff_permitido(CLI, "acme", CLI, yo(CLI)) &&
     nivel_staff_permitido(STAFF2, "hd-admin", TOPE, yo(TOPE)) &&
     !nivel_staff_permitido(STAFF2, "acme", TOPE, yo(TOPE)) &&
     !nivel_staff_permitido(STAFF2, "hd-admin", STAFF2, yo(STAFF2)) &&
     !nivel_staff_permitido(STAFF2, "hd-admin", STAFF2, yo(STAFF2, ov(can_grant_staff_access = TRUE))) &&
     !nivel_staff_permitido(STAFF2, "hd-admin", TOPE, yo(TOPE, ov(can_grant_staff_access = FALSE))) &&
     !nivel_staff_permitido(STAFF2, "hd-admin", TOPE, NA) &&
     !nivel_staff_permitido(STAFF2, NULL, TOPE, yo(TOPE)))
fila <- function(name, tier, cid = "hd-admin") data.frame(id = paste0("id_", name), account_code = paste0("U-", name),
  username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = cid,
  permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = paste0(name, "@x.mx"),
  requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
  deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
antes <- rbind(fila("luis", TOPE), fila("ops", STAFF2), fila("cli", CLI))
desp  <- antes; desp$tier[desp$username == "cli"] <- STAFF2
desp2 <- rbind(antes, fila("Nuevo", STAFF2))
ok("A.3 usuarios_promovidos_a_staff: a tier moved to staff, a new staff row; never one kept",
   identical(usuarios_promovidos_a_staff(antes, desp), "cli") &&
     identical(usuarios_promovidos_a_staff(antes, desp2), "nuevo") &&
     !length(usuarios_promovidos_a_staff(antes, antes)) &&
     identical(sort(usuarios_promovidos_a_staff(NULL, antes)), c("luis", "ops")))

cat("== B. the write itself ==\n")
K_HD <- "hd-admin/usuarios.rds"; K_AC <- "acme/usuarios.rds"
K_I <- "hd-admin/username_index.rds"; K_REG <- "hd-admin/client_registry.rds"
reiniciar <- function() {
  s3_memoria_reset(); LOGS <<- list(); MODALES <<- 0L
  assign(K_HD, antes, envir = .mem)
  assign(K_AC, rbind(fila("dev1", TI, "acme"), fila("ana", CLI, "acme")), envir = .mem)
  assign(K_I, data.frame(username = c("luis", "ops", "cli", "dev1", "ana"),
                         home_folder = c("hd-admin", "hd-admin", "hd-admin", "acme", "acme"),
                         account_code = c("U-luis", "U-ops", "U-cli", "U-dev1", "U-ana"),
                         created_at = "", active = TRUE, stringsAsFactors = FALSE), envir = .mem)
  reg <- .schema_client_registry()[0, , drop = FALSE]
  assign(K_REG, .hd_admin_agregar(reg, data.frame(client_id = "acme", display_name = "Acme", status = "active",
         max_users = 10L, current_users = 2L, stringsAsFactors = FALSE)), envir = .mem)
}
negado <- function(expr) tryCatch({ expr; FALSE }, acceso_staff_negado = function(e) TRUE)
tier_de <- function(key, u) { d <- get(key, envir = .mem); d$tier[tolower(d$username) == u] }
reiniciar()
ac <- get(K_AC, envir = .mem); ac$tier[ac$username == "ana"] <- STAFF2
ok("B.1 a client folder: a staff tier is refused even with acceso_staff = TRUE; nothing written",
   negado(auth_save_usuarios(ac, client_id = "acme", base = get(K_AC, envir = .mem), acceso_staff = TRUE)) &&
     identical(tier_de(K_AC, "ana"), CLI))
ok("B.2 hd-admin without acceso_staff: refused; nothing written",
   negado(auth_save_usuarios(desp, client_id = "hd-admin", base = antes)) && identical(tier_de(K_HD, "cli"), CLI))
ok("B.3 hd-admin with acceso_staff: written",
   !negado(auth_save_usuarios(desp, client_id = "hd-admin", base = antes, acceso_staff = TRUE)) &&
     identical(tier_de(K_HD, "cli"), STAFF2))
reiniciar()
cambio <- antes; cambio$display_name[cambio$username == "ops"] <- "OPS NUEVO"
ok("B.4 hd-admin: a save that keeps the staff tiers needs nothing",
   !negado(auth_save_usuarios(cambio, client_id = "hd-admin", base = antes)) &&
     identical(get(K_HD, envir = .mem)$display_name[2], "OPS NUEVO"))

cat("== C. activar_invitacion ==\n")
campos <- list(nombre = "Pepe Pérez", puesto = "Analista", usuario = "pepe_p", contrasena = "Abcdef123456!x",
               confirmar = "Abcdef123456!x")
# Real pending invitations (create_invite writes the row as it is; the send
# screen is what refuses a staff tier, so a row like these means a forged or
# old one). The good one first: the harness CAN activate.
K_INV <- "hd-admin/pending_invites.rds"
invitar <- function(cid, tier, correo) { reiniciar(); assign(K_INV, .schema_pending_invites(), envir = .mem)
  tok <- create_invite(correo, "Pepe", cid, tier, "luis")   # first: resolve_invite reads before forcing its argument
  resolve_invite(tok) }
activar <- function(inv, usuario) tryCatch(activar_invitacion(inv, utils::modifyList(campos, list(usuario = usuario))),
                                           error = function(e) list(ok = NA, e = conditionMessage(e)))
cuentas <- function() c(get(K_AC, envir = .mem)$username, get(K_HD, envir = .mem)$username)
inv0 <- invitar("acme", CLI, "p0@x.mx"); r0 <- activar(inv0, "pepe_ok"); c0 <- cuentas()
ok("C.0 control: a client-tier invitation to acme activates (the harness can activate)",
   isTRUE(r0$ok) && "pepe_ok" %in% c0)
res <- list()
for (cs in list(list("acme", STAFF2), list("hd-admin", CLI), list("hd-admin", STAFF2), list("acme", "inventado"))) {
  inv <- invitar(cs[[1]], cs[[2]], "p1@x.mx")
  r <- activar(inv, "pepe_p")
  res[[length(res) + 1L]] <- !is.null(inv) && identical(r$ok, FALSE) && identical(r$errores$invitacion, "cuentas.activacion.enlace_ya_no") &&
    !"pepe_p" %in% cuentas() && identical(get(K_INV, envir = .mem)$status, "pending")
}
ok("C.1 a staff tier, hd-admin, or an unknown tier: refused as a dead link; no account; the invitation untouched",
   all(unlist(res)))

cat("== D. the real tiersServer ==\n")
shared_de <- function(tier, casa = TRUE) {
  home <- "hd-admin"; efectivo <- if (casa) "hd-admin" else "acme"
  list(current_user_info   = reactiveVal(list(user = "yo", tier = tier, is_staff = TRUE)),
       usuario             = reactiveVal(list(user = "yo", tier = tier, is_staff = TRUE,
                                              permisos = permisos_resueltos(tier, "{}"))),
       effective_client_id = function() efectivo, home_client_id = function() home,
       current_user = function() "yo", jump_client_id = function(...) efectivo, permisos_version = reactiveVal(0L),
       hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
}
# The viewer's own row in hd-admin (its permissions are read from there).
con_viewer <- function(tier, permisos = "{}") {
  d <- get(K_HD, envir = .mem); v <- fila("yo", tier); v$permisos <- permisos
  assign(K_HD, rbind(d, v), envir = .mem)
  i <- get(K_I, envir = .mem)
  assign(K_I, rbind(i, data.frame(username = "yo", home_folder = "hd-admin", account_code = "U-yo",
                                  created_at = "", active = TRUE, stringsAsFactors = FALSE)), envir = .mem)
}
correr <- function(shared, cuerpo) {
  fin <- FALSE
  suppressMessages(tryCatch(testServer(tiersServer, args = list(shared = shared), {
    session$flushReact(); cuerpo(environment()); fin <<- TRUE
  }), error = function(e) message("  ERROR testServer: ", conditionMessage(e))))
  fin
}
alta <- function(env, usuario, tier, n = 1) {
  session <- get("session", envir = env)
  session$setInputs(new_display_name = "Nueva Persona", new_username = usuario, new_puesto = "Operación",
                    new_password = "Abcdef123456!x", new_password2 = "Abcdef123456!x", new_tier = tier, new_activo = TRUE)
  session$setInputs(btn_save_new_user = n); session$flushReact()
}
opciones_alta <- function(env) paste(as.character(get("output", envir = env)$new_tier_ui$html %||% ""), collapse = "")
existe <- function(u, key = K_HD) u %in% tolower(get(key, envir = .mem)$username)
acciones <- function() vapply(LOGS, function(l) as.character(l$action %||% l$accion %||% "?"), "")

reiniciar(); con_viewer(STAFF2); html <- ""
corrio <- correr(shared_de(STAFF2), function(env) { html <<- opciones_alta(env); alta(env, "nuevo_staff", STAFF2) })
ok("D.1 the other staff tier at home: no staff tier offered; a forged one refused and logged; nothing written",
   corrio && !grepl(sprintf('value="%s"', STAFF2), html, fixed = TRUE) && !existe("nuevo_staff") &&
     "intento_acceso_staff" %in% acciones() && MODALES == 0L)

reiniciar(); con_viewer(STAFF2)
corrio <- correr(shared_de(STAFF2), function(env) {
  session <- get("session", envir = env)
  session$setInputs(edit_tier = STAFF2)
  session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = "cli", nonce = 1)); session$flushReact()
  session$setInputs(edit_tier = STAFF2, edit_activo = TRUE, edit_password = "", edit_password2 = "", btn_save_perms = 1); session$flushReact()
})
ok("D.2 the other staff tier at home: moving a client-tier account to staff is refused",
   corrio && identical(tier_de(K_HD, "cli"), CLI) && "intento_acceso_staff" %in% acciones())

reiniciar(); con_viewer(TOPE); html <- ""
corrio <- correr(shared_de(TOPE, casa = FALSE), function(env) { html <<- opciones_alta(env); alta(env, "nuevo_staff", STAFF2) })
sin_staff <- function(h) !any(vapply(niveles_staff(), function(t) grepl(sprintf('value="%s"', t), h, fixed = TRUE), NA))
ok("D.3 the top in a jump (acme): NO staff tier offered (none of them); a forged one refused; nothing written",
   corrio && sin_staff(html) && grepl(sprintf('value="%s"', CLI), html, fixed = TRUE) &&
     !existe("nuevo_staff", K_AC) && !existe("nuevo_staff") && "intento_acceso_staff" %in% acciones())

reiniciar(); con_viewer(TOPE); html <- ""; paso <- list()
corrio <- correr(shared_de(TOPE), function(env) {
  session <- get("session", envir = env)
  html <<- opciones_alta(env)
  alta(env, "nuevo_staff", STAFF2)
  paso$tras_clic <<- c(modal = MODALES, existe = existe("nuevo_staff"))
  session$setInputs(staff_conf_usuario = "nuevo_staf"); session$setInputs(btn_staff_confirmar = 1); session$flushReact()
  paso$tras_mal <<- existe("nuevo_staff")
  session$setInputs(staff_conf_usuario = " Nuevo_Staff "); session$setInputs(btn_staff_confirmar = 2); session$flushReact()
})
ot <- Filter(function(l) identical(l$action, "otorgar_acceso_staff"), LOGS)
ok("D.4 the top at home: offered; the first click only asks (modal, nothing written)",
   corrio && grepl(sprintf('value="%s"', STAFF2), html, fixed = TRUE) &&
     paso$tras_clic[["modal"]] == 1 && paso$tras_clic[["existe"]] == 0)
ok("D.5 typed wrong: nothing written; typed right: written at the staff tier",
   identical(paso$tras_mal, FALSE) && identical(tier_de(K_HD, "nuevo_staff"), STAFF2))
ok("D.6 its log row: otorgar_acceso_staff, once, with the tier and the typed confirmation",
   length(ot) == 1L && identical(ot[[1]]$metadata$tier, STAFF2) &&
     identical(ot[[1]]$metadata$confirmado, "usuario_escrito") && !"crear_usuario" %in% acciones())

reiniciar(); con_viewer(TOPE); m <- NA
corrio <- correr(shared_de(TOPE), function(env) {
  session <- get("session", envir = env)
  session$setInputs(edit_tier = CLI)
  session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = "cli", nonce = 1)); session$flushReact()
  session$setInputs(edit_tier = STAFF2, edit_activo = TRUE, edit_password = "", edit_password2 = "", btn_save_perms = 1); session$flushReact()
  m <<- MODALES
  session$setInputs(staff_conf_usuario = "cli"); session$setInputs(btn_staff_confirmar = 1); session$flushReact()
})
ok("D.7 the top at home moves an account to staff: asks first, written after typing; logged",
   corrio && identical(m, 1L) && identical(tier_de(K_HD, "cli"), STAFF2) && "otorgar_acceso_staff" %in% acciones())

reiniciar(); con_viewer(TOPE); m <- NA
corrio <- correr(shared_de(TOPE), function(env) {
  session <- get("session", envir = env)
  alta(env, "nuevo_staff", STAFF2)
  # the form changes under the open modal: another user name
  session$setInputs(new_username = "otro_staff")
  session$setInputs(staff_conf_usuario = "nuevo_staff"); session$setInputs(btn_staff_confirmar = 1); session$flushReact()
  m <<- MODALES
})
ok("D.8 the confirmation is for one user name: the form changed under it -> asks again, nothing written",
   corrio && identical(m, 2L) && !existe("nuevo_staff") && !existe("otro_staff"))

reiniciar(); con_viewer(TOPE, ov(can_grant_staff_access = FALSE))
corrio <- correr(shared_de(TOPE), function(env) alta(env, "nuevo_staff", STAFF2))
ok("D.9 the top without the key (per user): refused, nothing written",
   corrio && !existe("nuevo_staff") && "intento_acceso_staff" %in% acciones() && MODALES == 0L)

reiniciar(); con_viewer(TOPE)
corrio <- correr(shared_de(TOPE, casa = FALSE), function(env) alta(env, "nueva_cli", CLI))
ok("D.10 a client tier in a jump: no confirmation, written as always",
   corrio && existe("nueva_cli", K_AC) && MODALES == 0L && !"otorgar_acceso_staff" %in% acciones())

# Luis 2026-12-21 (his capture: a jump into a client, Nueva cuenta listed
# Principal and HopDesk): in a CLIENT folder no list ever offers a staff
# tier, whoever looks -- the top, the other staff tier, the client's own IT.
cat("== E. a client folder never offers a staff tier ==\n")
for (v in list(list(TOPE, FALSE), list(STAFF2, FALSE))) {
  reiniciar(); con_viewer(v[[1]]); alta_h <- ""; edit_h <- ""; antes_ac <- get(K_AC, envir = .mem)
  corrio <- correr(shared_de(v[[1]], casa = v[[2]]), function(env) {
    session <- get("session", envir = env); output <- get("output", envir = env)
    alta_h <<- opciones_alta(env)
    session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = "ana", nonce = 1)); session$flushReact()
    edit_h <<- paste(as.character(output$perm_editor_ui$html %||% ""), collapse = "")
    for (t in niveles_staff()) {
      session$setInputs(edit_tier = t, edit_activo = TRUE, edit_password = "", edit_password2 = "",
                        btn_save_perms = stats::runif(1)); session$flushReact()
    }
  })
  ok(sprintf("E.%s %s in a jump: Nueva cuenta and Editar nivel list no staff tier; forged edits to each refused, nothing written",
             v[[1]], v[[1]]),
     corrio && sin_staff(alta_h) && nzchar(edit_h) && sin_staff(edit_h) &&
       grepl(sprintf('value="%s"', CLI), edit_h, fixed = TRUE) && identical(get(K_AC, envir = .mem)$tier, antes_ac$tier) &&
       sum(acciones() == "intento_acceso_staff") == length(niveles_staff()) - !nivel_al_menos(v[[1]], TOPE))
}

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
