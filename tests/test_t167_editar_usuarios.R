# =============================================================================
# tests/test_t167_editar_usuarios.R
# T167: who EDITS Usuarios. can_edit_accounts («Editar usuarios y niveles»),
# deduced from can_view_tiers («Acceso al panel Usuarios») while nobody set
# it, gates the four saves of tiersServer (create, edit, delete an account;
# the tier configuration) and the «Editar configuración» button, at home and
# in a jump. A refused save: the warning every time and one "intento
# rechazado" per (action, target) and session, capped (intento_tope()).
#   A  pure: the deduction and the registry; intento_tope()
#   B  the real tiersServer, per tier, at home and in a jump: the button and
#      the tier-config save
#   C  "view only" (can_view_tiers on, can_edit_accounts off): the four
#      forged saves are refused, warned, logged; nothing written
#   D  staff in a jump: the tier cards carry no internal key
#   E  the cap: 25 distinct refused saves -> 20 lines + 1 cap line, 25 warnings
# Counter-test: on bbd3c908 can_edit_accounts does not exist (A fails), the
# principal gets no button (B) and "view only" saves the tier config (C).
# Run from project root:  Rscript --vanilla tests/test_t167_editar_usuarios.R
# =============================================================================
cat("=== test_t167_editar_usuarios ===\n\n")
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
auth_invalidate_credentials <- function(client_id = NULL) invisible(NULL)   # T166b: the app passes the folder
.migrate_legacy_passwords <- function(raw, cid) raw
update_client_user_count <- function(...) invisible(NULL)
notify_user_limit <- function(...) invisible(NULL)
avisar_cuenta_nueva <- function(...) invisible(NULL)
avisos_agregar <- function(...) "id"
LOGS <- list()
log_action <- function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }
showNotification <- function(ui, ...) invisible("id")
showModal <- function(ui) invisible(NULL)
removeModal <- function(...) invisible(NULL)

M <- "can_edit_accounts"; V <- "can_view_tiers"
TOPE <- nivel_tope(); TI <- nivel_ti()
STAFF2 <- setdiff(niveles_staff(), TOPE)[1]
# A client tier without the panel by default (Admin today), from the registry.
SIN <- niveles_cliente()[vapply(niveles_cliente(), function(t) !isTRUE(permisos_resueltos(t)[[V]]), logical(1))][1]
cat("tope:", TOPE, "· staff:", STAFF2, "· ti:", TI, "· cliente sin panel:", SIN, "\n")
ov <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE))

cat("== A. pure ==\n")
ok("A.1 the key exists, in grupo, deduced from can_view_tiers, with a name in es and en",
   M %in% permisos_claves() && identical(PERMISOS[[M]]$grupo, "grupo") && identical(PERMISOS_DEDUCIDOS[[M]], V) &&
     nzchar(permiso_nombre(M)) && !identical(permiso_nombre(M), M))
ok("A.2 the top and the other staff tier, and the IT tier (locked), hold it",
   isTRUE(permisos_resueltos(TOPE)[[M]]) && isTRUE(permisos_resueltos(STAFF2)[[M]]) &&
     isTRUE(permisos_resueltos(TI)[[M]]) && M %in% permisos_bloqueados(TI) &&
     isTRUE(permisos_resueltos(TI, ov(can_edit_accounts = FALSE))[[M]]))
ok("A.3 a tier without the panel: no; given the panel per user: yes (deduced, nothing to migrate)",
   identical(permisos_resueltos(SIN)[[M]], FALSE) && isTRUE(permisos_resueltos(SIN, ov(can_view_tiers = TRUE))[[M]]))
ok("A.4 view only: the panel on and the key off by hand",
   identical(permisos_resueltos(SIN, ov(can_view_tiers = TRUE, can_edit_accounts = FALSE))[[M]], FALSE) &&
     isTRUE(permisos_resueltos(SIN, ov(can_view_tiers = TRUE, can_edit_accounts = FALSE))[[V]]))
ok("A.5 the client's tier config gives the panel to a whole tier: the key follows",
   isTRUE(permisos_resueltos(SIN, "{}", setNames(list(setNames(list(TRUE), V)), SIN))[[M]]))
ok("A.6 a client tier never holds it as internal: the client sees the key",
   M %in% perm_visible_keys(FALSE) && !permiso_interno(M))
e <- new.env(); e$vistos <- character(); e$tope_escrito <- FALSE
ok("A.7 intento_tope(): escribir, repetido, tope, omitir",
   identical(intento_tope(e, c("a", "x"), 2L), "escribir") && identical(intento_tope(e, c("a", "x"), 2L), "repetido") &&
     identical(intento_tope(e, c("b", "x"), 2L), "escribir") && identical(intento_tope(e, c("c", "x"), 2L), "tope") &&
     identical(intento_tope(e, c("d", "x"), 2L), "omitir") && identical(e$vistos, c("a|x", "b|x")))

# ── the server ───────────────────────────────────────────────────────────────
KEY <- "acme/usuarios.rds"; K_I <- "hd-admin/username_index.rds"; K_REG <- "hd-admin/client_registry.rds"
u <- function(name, tier) data.frame(id = paste0("id_", name), account_code = paste0("U000", match(name, c("dev1", "ana", "beto"))),
  username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = "acme",
  permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = paste0(name, "@x.mx"),
  requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
  deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
reiniciar <- function() {
  s3_memoria_reset(); LOGS <<- list()
  assign(KEY, rbind(u("dev1", TI), u("ana", SIN), u("beto", SIN)), envir = .mem)
  assign(K_I, data.frame(username = c("dev1", "ana", "beto"), home_folder = "acme", account_code = c("U0001", "U0002", "U0003"),
                         created_at = "", active = TRUE, stringsAsFactors = FALSE), envir = .mem)
  reg <- .schema_client_registry()[0, , drop = FALSE]
  assign(K_REG, .hd_admin_agregar(reg, data.frame(client_id = "acme", display_name = "Acme", status = "active",
         max_users = 10L, current_users = 3L, stringsAsFactors = FALSE)), envir = .mem)
}
# `casa`: TRUE = the session's own client (staff: hd-admin; a client: acme).
shared_de <- function(tier, permisos = "{}", casa = FALSE) {
  staff <- is_staff_tier(tier)
  home <- if (staff) "hd-admin" else "acme"
  efectivo <- if (staff && casa) "hd-admin" else "acme"
  list(current_user_info   = reactiveVal(list(user = "x", tier = tier, is_staff = staff)),
       usuario             = reactiveVal(list(user = "x", tier = tier, is_staff = staff,
                                              permisos = permisos_resueltos(tier, permisos))),
       effective_client_id = function() efectivo, home_client_id = function() home,
       current_user = function() "x", jump_client_id = function(...) efectivo, permisos_version = reactiveVal(0L),
       hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
}
AVISOS <- 0L
correr <- function(shared, cuerpo) {
  fin <- FALSE; AVISOS <<- 0L
  withCallingHandlers(
    tryCatch(testServer(tiersServer, args = list(shared = shared), {
      session$flushReact()
      cuerpo(environment())
      fin <<- TRUE
    }), error = function(e) message("  ERROR testServer: ", conditionMessage(e))),
    message = function(m) {
      if (grepl("[permisos] denegado", conditionMessage(m), fixed = TRUE)) AVISOS <<- AVISOS + 1L
      invokeRestart("muffleMessage")
    })
  fin
}
html <- function(x) paste(as.character(x$html %||% ""), collapse = "")
boton_de <- function(env) {
  session <- get("session", envir = env); output <- get("output", envir = env)
  session$setInputs(main_tab = "tier_config"); session$flushReact()
  grepl("btn_toggle_lock", html(output$cfg_lock_btn), fixed = TRUE)
}
# Sesión persistente (2026-12-18): the tier config saves only unlocked, and
# unlocking asks for the password (sesion_reautenticar, faked here).
sesion_reautenticar <- function(usuario, password) identical(password, "clave-de-prueba")
desbloquear_cfg <- function(session) {
  bloqueado <- tryCatch(get("tier_config_locked", envir = session$env), error = function(e) NULL)
  if (is.function(bloqueado) && !isTRUE(shiny::isolate(bloqueado()))) return(invisible(NULL))
  session$setInputs(btn_toggle_lock = stats::runif(1)); session$flushReact()
  session$setInputs(cfg_reauth_pwd = "clave-de-prueba", btn_cfg_reauth_ok = stats::runif(1)); session$flushReact()
}
guardar_niveles <- function(env, tk = TI) {
  session <- get("session", envir = env)
  cajas <- as.list(permisos_resueltos(tk, "{}", NULL))[perm_visible_keys(FALSE)]
  cajas[["can_manage_bancos"]] <- !isTRUE(cajas[["can_manage_bancos"]])
  do.call(session$setInputs, stats::setNames(lapply(cajas, isTRUE), paste0("cfg_", tk, "_", names(cajas))))
  desbloquear_cfg(session)
  session$setInputs(btn_save_tier_config = stats::runif(1)); session$flushReact()
}
cfg_en <- function(cid) get0(paste0(cid, "/tiers_config.rds"), envir = .mem)
acciones <- function() vapply(LOGS, function(l) as.character(l$action %||% "?"), "")
rechazos <- function() Filter(function(l) identical(l$action, "intento_rechazado_usuarios"), LOGS)

cat("== B. per tier, at home and in a jump: the button and the tier-config save ==\n")
casos <- list(
  list("B.1 the top (staff) in a jump",           TOPE,   "{}", FALSE, "acme",     TRUE),
  list("B.2 the top (staff) at home",             TOPE,   "{}", TRUE,  "hd-admin", TRUE),
  list("B.3 the other staff tier in a jump",      STAFF2, "{}", FALSE, "acme",     TRUE),
  list("B.4 the IT tier (client, at home)",       TI,     "{}", FALSE, "acme",     TRUE),
  list("B.5 a tier given the panel per user",     SIN,    ov(can_view_tiers = TRUE), FALSE, "acme", TRUE),
  list("B.6 a tier without the panel",            SIN,    "{}", FALSE, "acme",     FALSE),
  list("B.7 view only (panel on, editing off)",   SIN,    ov(can_view_tiers = TRUE, can_edit_accounts = FALSE), FALSE, "acme", FALSE))
for (cs in casos) {
  reiniciar(); boton <- NA
  corrio <- correr(shared_de(cs[[2]], cs[[3]], cs[[4]]), function(env) { boton <<- boton_de(env); guardar_niveles(env) })
  guardo <- !is.null(cfg_en(cs[[5]]))
  ok(sprintf("%s: button %s, saves %s%s", cs[[1]], cs[[6]], cs[[6]], if (!cs[[6]]) ", refused with a warning and logged" else ""),
     corrio && identical(boton, cs[[6]]) && identical(guardo, cs[[6]]) &&
       (if (cs[[6]]) "guardar_tier_config" %in% acciones() && !length(rechazos())
        else AVISOS == 1L && length(rechazos()) == 1L && identical(rechazos()[[1]]$metadata$accion, "guardar_niveles") &&
          identical(rechazos()[[1]]$client_id, "acme") && identical(rechazos()[[1]]$viewer_home_client_id, "acme") &&
          identical(rechazos()[[1]]$metadata$permiso, M)))
}

cat("== C. view only: the four forged saves ==\n")
SOLO_VER <- ov(can_view_tiers = TRUE, can_edit_accounts = FALSE)
usuarios_en <- function() get(KEY, envir = .mem)
reiniciar(); antes <- usuarios_en()
editor <- NA; alta_btn <- NA
corrio <- correr(shared_de(SIN, SOLO_VER), function(env) {
  session <- get("session", envir = env); output <- get("output", envir = env)
  # create
  session$setInputs(new_display_name = "Intruso Uno", new_username = "intruso", new_puesto = "X",
                    new_email = "i@x.mx", new_password = "Abcdef123456!x", new_password2 = "Abcdef123456!x",
                    new_tier = SIN, new_activo = TRUE)
  session$setInputs(btn_save_new_user = 1); session$flushReact()
  alta_btn <<- grepl("btn_new_user", html(output$new_user_btn_ui), fixed = TRUE)
  # edit
  session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = "beto", nonce = stats::runif(1)))
  session$flushReact()
  editor <<- html(output$perm_editor_ui)
  session$setInputs(edit_tier = SIN, edit_activo = TRUE, edit_password = "", edit_password2 = "",
                    edit_email = "beto@x.mx", edit_display_name = "BETO", perm_can_manage_bancos = TRUE)
  session$setInputs(btn_save_perms = 1); session$flushReact()
  # delete
  session$setInputs(`usuarios-tabla-accion` = list(accion = "eliminar", ids = "beto", nonce = stats::runif(1)))
  session$flushReact()
  session$setInputs(btn_confirm_delete = 1); session$flushReact()
  # tier config
  guardar_niveles(env)
})
ok("C.1 the server ran", corrio)
ok("C.2 nothing written: the accounts are the same, no tier config",
   identical(usuarios_en(), antes) && is.null(cfg_en("acme")))
ok("C.3 four refused attempts, one per save, each with its action and target",
   identical(vapply(rechazos(), function(l) l$metadata$accion, ""),
             c("crear_usuario", "editar_usuario", "borrar_usuario", "guardar_niveles")) &&
     identical(vapply(rechazos(), function(l) as.character(l$target_id), ""), c("intruso", "beto", "beto", TI)))
ok("C.4 the warning each time (4)", AVISOS == 4L)
ok("C.5 no save of any kind reached the log",
   !any(c("crear_usuario", "editar_usuario", "eliminar_usuario", "guardar_tier_config") %in% acciones()))
ok("C.6 no «Nueva cuenta» and no «Guardar cambios» for who may only look",
   identical(alta_btn, FALSE) && nzchar(editor) && !grepl("btn_save_perms", editor, fixed = TRUE))
ok("C.7 the description says what was attempted (i18n)",
   grepl(tr("niveles.log.accion.guardar_niveles"), rechazos()[[4]]$description, fixed = TRUE))

cat("== D. staff in a jump: the tier cards ==\n")
reiniciar(); tarjetas <- ""
corrio <- correr(shared_de(TOPE), function(env) {
  session <- get("session", envir = env); output <- get("output", envir = env)
  session$setInputs(main_tab = "tier_config"); session$flushReact()
  tarjetas <<- html(output$tier_config_section)
})
internas <- vapply(permisos_internos(), permiso_nombre, "")
ok("D.1 the cards show the client keys and no internal one",
   corrio && grepl(permiso_nombre("can_manage_bancos"), tarjetas, fixed = TRUE) &&
     !any(vapply(internas, function(n) grepl(n, tarjetas, fixed = TRUE), logical(1))))

cat("== E. the cap ==\n")
reiniciar()
corrio <- correr(shared_de(SIN, SOLO_VER), function(env) {
  session <- get("session", envir = env)
  for (k in 1:25) {
    session$setInputs(new_display_name = "Intruso", new_username = paste0("intruso", k), new_puesto = "X",
                      new_email = "i@x.mx", new_password = "Abcdef123456!x", new_password2 = "Abcdef123456!x",
                      new_tier = SIN, new_activo = TRUE)
    session$setInputs(btn_save_new_user = k); session$flushReact()
  }
  for (k in 1:5) { session$setInputs(btn_save_new_user = 100 + k); session$flushReact() }   # the 25th again
})
tope <- Filter(function(l) identical(l$action, "intentos_tope_usuarios"), LOGS)
ok("E.1 25 distinct refused saves: 20 lines and one cap line at the 21st; nothing after",
   corrio && length(rechazos()) == 20L && length(tope) == 1L && identical(LOGS[[21]]$action, "intentos_tope_usuarios") &&
     length(LOGS) == 21L && identical(tope[[1]]$metadata$tope, 20L) && identical(tope[[1]]$client_id, "acme"))
ok("E.2 the warning every time (30)", AVISOS == 30L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
