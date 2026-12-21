# =============================================================================
# tests/test_t138_notif_permiso.R
# T138 F3: can_receive_notifications (the Notificaciones email) is deduced
# from can_receive_weekly_email while nobody set it (PERMISOS_DEDUCIDOS,
# R/permisos.R), and neither editor of R/tiers_module.R freezes it:
#   A  permisos_resueltos(): the deduction, an explicit value wins, null/NA
#      are "not set"; permiso_deducido_guardar() (pure)
#   B  the real tiersServer, user editor: a save that did not touch the
#      Notificaciones box stores nothing for it (it keeps following Reportes);
#      changing only Reportes drags it; changing it stores it
#   C  the real tiersServer, tier config: the same for a tier's card
# Counter-test: on e75420ec the key does not exist (A fails) and both
# editors store every box as shown.
# Run from project root:  Rscript --vanilla tests/test_t138_notif_permiso.R
# =============================================================================
cat("=== test_t138_notif_permiso ===\n\n")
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
log_action <- function(...) invisible(NULL)
showNotification <- function(ui, ...) invisible("id")
showModal <- function(ui) invisible(NULL)
removeModal <- function(...) invisible(NULL)

N <- "can_receive_notifications"; W <- "can_receive_weekly_email"
res <- function(tier, ov = "{}", cfg = NULL) permisos_resueltos(tier, ov, cfg)

cat("== A. pure ==\n")
ok("A.0 the key exists, in Panorama, and is deduced from Reportes",
   N %in% permisos_claves() && identical(PERMISOS[[N]]$grupo, "panorama") && identical(PERMISOS_DEDUCIDOS[[N]], W))
ok("A.1 no tier lists it", !any(vapply(niveles_todos(), function(t) N %in% (.nivel(t)$permisos %||% character()), logical(1))))
T_SI <- niveles_cliente()[vapply(niveles_cliente(), function(t) isTRUE(res(t)[[W]]), logical(1))][1]
T_NO <- niveles_cliente()[vapply(niveles_cliente(), function(t) !isTRUE(res(t)[[W]]), logical(1))][1]
cat("nivel con Reportes:", T_SI, "· sin Reportes:", T_NO, "\n")
ok("A.2 not set: the same as Reportes (on and off)", isTRUE(res(T_SI)[[N]]) && identical(res(T_NO)[[N]], FALSE))
ok("A.3 the user turned Reportes on: Notificaciones follows", isTRUE(res(T_NO, sprintf('{"%s": true}', W))[[N]]))
ok("A.4 the user turned Notificaciones off: off, Reportes stays on",
   identical(res(T_SI, sprintf('{"%s": false}', N))[[N]], FALSE) && isTRUE(res(T_SI, sprintf('{"%s": false}', N))[[W]]))
ok("A.5 the client's tier config sets Reportes off: Notificaciones follows",
   identical(res(T_SI, cfg = setNames(list(setNames(list(FALSE), W)), T_SI))[[N]], FALSE))
ok("A.6 the tier config sets Notificaciones on with Reportes off: on (explicit wins)",
   isTRUE(res(T_NO, cfg = setNames(list(setNames(list(TRUE, FALSE), c(N, W))), T_NO))[[N]]))
ok("A.7 null / NA is not set (deduced), never FALSE",
   isTRUE(res(T_SI, sprintf('{"%s": null}', N))[[N]]) && isTRUE(res(T_SI, setNames(list(NA), N))[[N]]) &&
     isTRUE(res(T_SI, cfg = setNames(list(setNames(list(NA), N)), T_SI))[[N]]))
ok("A.8 the user's explicit value beats the tier config's",
   isTRUE(res(T_NO, sprintf('{"%s": true}', N), setNames(list(setNames(list(FALSE), N)), T_NO))[[N]]))
ok("A.9 the other keys resolve exactly as before (Reportes, a treasury key)",
   identical(res(T_SI)[setdiff(permisos_claves(), N)], permisos_resueltos(T_SI)[setdiff(permisos_claves(), N)]))
ok("A.10 permiso_deducido_guardar: untouched keeps what was stored (NULL = follows)",
   is.null(permiso_deducido_guardar(TRUE, TRUE, FALSE, NULL)) && identical(permiso_deducido_guardar(FALSE, FALSE, TRUE, FALSE), FALSE))
ok("A.11 changed to the source's value: follows again (NULL); to anything else: stored",
   is.null(permiso_deducido_guardar(FALSE, TRUE, FALSE, NULL)) && identical(permiso_deducido_guardar(FALSE, TRUE, TRUE, NULL), FALSE) &&
     identical(permiso_deducido_guardar(TRUE, FALSE, FALSE, NULL), TRUE))

cat("== B. the real tiersServer: the user editor ==\n")
u <- function(name, tier = T_SI, permisos = "{}")
  data.frame(id = paste0("id_", name), account_code = paste0("U000", match(name, c("dev1", "ana", "carla", "beto"))),
             username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = "acme",
             permisos = permisos, group_ids = "[]", allowed_clients = "[]", email = paste0(name, "@x.mx"),
             requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
             deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
DEV <- niveles_unico_vivo()[1]
KEY <- "acme/usuarios.rds"; K_I <- "hd-admin/username_index.rds"; K_REG <- "hd-admin/client_registry.rds"
K_CFG <- "acme/tiers_config.rds"
reiniciar <- function(carla_permisos = "{}", carla_tier = T_SI) {
  s3_memoria_reset()
  assign(KEY, rbind(u("dev1", DEV), u("ana"), u("carla", carla_tier, permisos = carla_permisos), u("beto")), envir = .mem)
  assign(K_I, data.frame(username = c("dev1", "ana", "carla", "beto"), home_folder = "acme",
                         account_code = c("U0001", "U0002", "U0003", "U0004"), created_at = "", active = TRUE,
                         stringsAsFactors = FALSE), envir = .mem)
  reg <- .schema_client_registry()[0, , drop = FALSE]
  assign(K_REG, .hd_admin_agregar(reg, data.frame(client_id = "acme", display_name = "Acme", status = "active",
                                                  max_users = 5L, current_users = 4L, stringsAsFactors = FALSE)), envir = .mem)
}
guardado <- function() {
  t <- get(KEY, envir = .mem); p <- t$permisos[t$username == "carla"]
  jsonlite::fromJSON(if (is.na(p)) "{}" else p, simplifyVector = FALSE)
}
shared_de <- function(tier = nivel_tope()) list(
  current_user_info   = reactiveVal(list(user = "luis", tier = tier, is_staff = TRUE)),
  usuario             = reactiveVal(list(user = "luis", tier = tier, permisos = permisos_resueltos(tier))),
  effective_client_id = function() "acme", home_client_id = function() "hd-admin",
  current_user = function() "luis", jump_client_id = function(...) "acme", permisos_version = reactiveVal(0L),
  hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
correr <- function(cuerpo) {
  fin <- FALSE
  tryCatch(testServer(tiersServer, args = list(shared = shared_de()), {
    session$flushReact()
    cuerpo(environment())
    fin <<- TRUE
  }), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
  fin
}
# Every visible box as the editor drew it for carla, then `cambios` on top.
guardar_carla <- function(env, cambios = list(), permisos_carla = "{}", tier = T_SI) {
  session <- get("session", envir = env)
  session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = "carla", nonce = stats::runif(1)))
  session$flushReact()
  dibujado <- as.list(permisos_resueltos(tier, permisos_carla, NULL))
  cajas <- dibujado[perm_visible_keys(TRUE)]
  cajas[names(cambios)] <- cambios
  do.call(session$setInputs, stats::setNames(lapply(cajas, isTRUE), paste0("perm_", names(cajas))))
  session$setInputs(edit_tier = tier, edit_activo = TRUE, edit_password = "", edit_password2 = "",
                    edit_email = "carla@x.mx", edit_display_name = "CARLA")
  session$setInputs(btn_save_perms = stats::runif(1)); session$flushReact()
}

reiniciar()
corrio <- correr(function(env) guardar_carla(env))
ok("B.1 saved without touching anything: nothing stored for Notificaciones (it follows Reportes)",
   corrio && !N %in% names(guardado()) && isTRUE(permisos_resueltos(T_SI, jsonlite::toJSON(guardado(), auto_unbox = TRUE))[[N]]))
reiniciar()
corrio <- correr(function(env) guardar_carla(env, setNames(list(FALSE), W)))
ok("B.2 only Reportes turned off: Notificaciones is not stored and goes off with it",
   corrio && identical(guardado()[[W]], FALSE) && !N %in% names(guardado()) &&
     identical(permisos_resueltos(T_SI, jsonlite::toJSON(guardado(), auto_unbox = TRUE))[[N]], FALSE))
reiniciar()
corrio <- correr(function(env) guardar_carla(env, setNames(list(FALSE), N)))
ok("B.3 only Notificaciones turned off: stored FALSE, Reportes untouched",
   corrio && identical(guardado()[[N]], FALSE) && !W %in% names(guardado()))
p_off <- sprintf('{"%s": false}', N)
reiniciar(p_off)
corrio <- correr(function(env) guardar_carla(env, permisos_carla = p_off))
ok("B.4 an explicit FALSE saved again untouched stays FALSE (not dropped to Reportes)",
   corrio && identical(guardado()[[N]], FALSE))

# The risk the paso 0 found: Reportes turned on by hand on a tier without
# it. The box shows Notificaciones on (deduced); the tier's default is off.
p_w <- sprintf('{"%s": true}', W)
reiniciar(p_w, T_NO)
corrio <- correr(function(env) guardar_carla(env, permisos_carla = p_w, tier = T_NO))
ok("B.5 Reportes on by hand, saved untouched: Notificaciones not stored (stays deduced)",
   corrio && isTRUE(guardado()[[W]]) && !N %in% names(guardado()))
reiniciar(p_w, T_NO)
corrio <- correr(function(env) guardar_carla(env, setNames(list(FALSE), W), permisos_carla = p_w, tier = T_NO))
ok("B.6 ... and then Reportes off: Notificaciones goes off with it",
   corrio && !N %in% names(guardado()) &&
     identical(permisos_resueltos(T_NO, jsonlite::toJSON(guardado(), auto_unbox = TRUE))[[N]], FALSE))

cat("== C. the real tiersServer: the tier config ==\n")
TK <- nivel_ti()
cfg_guardada <- function() get0(K_CFG, envir = .mem)[[TK]]
# Sesión persistente (2026-12-18): the tier config saves only unlocked, and
# unlocking asks for the password (sesion_reautenticar, faked here).
sesion_reautenticar <- function(usuario, password) identical(password, "clave-de-prueba")
desbloquear_cfg <- function(session) {
  bloqueado <- tryCatch(get("tier_config_locked", envir = session$env), error = function(e) NULL)
  if (is.function(bloqueado) && !isTRUE(shiny::isolate(bloqueado()))) return(invisible(NULL))
  session$setInputs(btn_toggle_lock = stats::runif(1)); session$flushReact()
  session$setInputs(cfg_reauth_pwd = "clave-de-prueba", btn_cfg_reauth_ok = stats::runif(1)); session$flushReact()
}
guardar_tier <- function(env, cambios = list()) {
  session <- get("session", envir = env)
  session$flushReact()
  dibujado <- as.list(permisos_resueltos(TK, "{}", NULL))
  cajas <- dibujado[perm_visible_keys(FALSE)]
  cajas[names(cambios)] <- cambios
  do.call(session$setInputs, stats::setNames(lapply(cajas, isTRUE), paste0("cfg_", TK, "_", names(cajas))))
  desbloquear_cfg(session)
  session$setInputs(btn_save_tier_config = stats::runif(1)); session$flushReact()
}
reiniciar()
corrio <- correr(function(env) guardar_tier(env))
ok("C.1 the tier's card saved untouched: every key stored but Notificaciones",
   corrio && is.list(cfg_guardada()) && W %in% names(cfg_guardada()) && !N %in% names(cfg_guardada()))
reiniciar()
corrio <- correr(function(env) guardar_tier(env, setNames(list(FALSE), W)))
ok("C.2 only Reportes off for the tier: Notificaciones follows (off), not stored",
   corrio && !N %in% names(cfg_guardada()) &&
     identical(permisos_resueltos(TK, "{}", setNames(list(cfg_guardada()), TK))[[N]], FALSE))
reiniciar()
corrio <- correr(function(env) guardar_tier(env, setNames(list(FALSE), N)))
ok("C.3 only Notificaciones off for the tier: stored FALSE",
   corrio && identical(cfg_guardada()[[N]], FALSE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
