# =============================================================================
# tests/test_sesion_pase_permisos.R
# Sesión persistente (Luis, 2026-12-18): «Editar configuración» in Niveles
# asks for the password again before it unlocks; locking again never asks.
#   A  sesion_reautenticar() (R/sesion_pase.R) on a fake check
#   B  the real tiersServer (the T167 harness): the button opens the modal and
#      does NOT unlock; a wrong password keeps it locked and says so; the
#      right one unlocks; the password box is emptied; locking needs nothing
#   and a save sent while locked (inputs by hand) writes nothing, one audit line
# Counter-test: on 4c04646f the button unlocks at once and a locked save
# writes (B.0b, B.1 fail).
# Run from project root:  Rscript --vanilla tests/test_sesion_pase_permisos.R
# =============================================================================
cat("=== test_sesion_pase_permisos ===\n\n")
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
MODALES <- 0L; showModal <- function(ui) { MODALES <<- MODALES + 1L; invisible(NULL) }
CERRADOS <- 0L; removeModal <- function(...) { CERRADOS <<- CERRADOS + 1L; invisible(NULL) }

M <- "can_edit_accounts"; V <- "can_view_tiers"
TOPE <- nivel_tope(); TI <- nivel_ti()
STAFF2 <- setdiff(niveles_staff(), TOPE)[1]
# A client tier without the panel by default (Admin today), from the registry.
SIN <- niveles_cliente()[vapply(niveles_cliente(), function(t) !isTRUE(permisos_resueltos(t)[[V]]), logical(1))][1]
cat("tope:", TOPE, "· staff:", STAFF2, "· ti:", TI, "· cliente sin panel:", SIN, "\n")
ov <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE))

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
CLAVE <- "la-buena"; VISTOS <- list()
# The real function, on a fake check (the sign-in's own is auth_check_credentials()).
source("R/sesion_pase.R")
sesion_reautenticar_real <- sesion_reautenticar
verificar_falso <- function(u, p) { VISTOS[[length(VISTOS) + 1L]] <<- u
  if (identical(p, CLAVE)) list(result = TRUE, user_info = list(user = tolower(u))) else list(result = FALSE, user_info = NULL) }
sesion_reautenticar <- function(usuario, password) sesion_reautenticar_real(usuario, password, verificar_falso)

cat("== A. sesion_reautenticar() ==\n")
ok("A.1 la contraseña buena: TRUE", isTRUE(sesion_reautenticar_real("X", CLAVE, verificar_falso)))
ok("A.2 la mala: FALSE", identical(sesion_reautenticar_real("x", "otra", verificar_falso), FALSE))
ok("A.3 el chequeo devuelve OTRO usuario: FALSE",
   identical(sesion_reautenticar_real("x", CLAVE, function(u, p) list(result = TRUE, user_info = list(user = "otro"))), FALSE))
ok("A.4 el chequeo truena: FALSE", identical(sesion_reautenticar_real("x", CLAVE, function(u, p) stop("s3")), FALSE))
ok("A.5 usuario vacío o NULL: FALSE sin llamar al chequeo", { n <- length(VISTOS)
  identical(sesion_reautenticar_real("", CLAVE, verificar_falso), FALSE) && identical(sesion_reautenticar_real(NULL, CLAVE, verificar_falso), FALSE) && length(VISTOS) == n })

cat("== B. el candado en tiersServer ==\n")
reiniciar()
fin <- correr(shared_de(TOPE, "{}", FALSE), function(env) {
  session <- get("session", envir = env); output <- get("output", envir = env)
  bloqueado <- function() isTRUE(get("tier_config_locked", envir = session$env)())
  session$setInputs(main_tab = "tier_config"); session$flushReact()
  ok("B.0 el botón está y empieza bloqueado", grepl("btn_toggle_lock", html(output$cfg_lock_btn), fixed = TRUE) && bloqueado())
  guardar <- function() {
    cajas <- as.list(permisos_resueltos(TI, "{}", NULL))[perm_visible_keys(FALSE)]
    cajas[["can_manage_bancos"]] <- !isTRUE(cajas[["can_manage_bancos"]])
    do.call(session$setInputs, stats::setNames(lapply(cajas, isTRUE), paste0("cfg_", TI, "_", names(cajas))))
    session$setInputs(btn_save_tier_config = stats::runif(1)); session$flushReact()
  }
  guardar()
  ok("B.0b guardar con la configuración BLOQUEADA (inputs a mano): no escribe nada",
     is.null(get0("acme/tiers_config.rds", envir = .mem)) && is.null(get0("hd-admin/tiers_config.rds", envir = .mem)))
  ok("B.0c y deja una línea de auditoría «intento_guardar_bloqueado», una sola aunque se repita", {
    guardar(); sum(vapply(LOGS, function(l) identical(l$action, "intento_guardar_bloqueado"), logical(1))) == 1L })
  m0 <- MODALES
  session$setInputs(btn_toggle_lock = 1); session$flushReact()
  ok("B.1 «Editar configuración» abre la ventana de contraseña y NO desbloquea", MODALES == m0 + 1L && bloqueado())
  session$setInputs(cfg_reauth_pwd = "mala", btn_cfg_reauth_ok = 1); session$flushReact()
  ok("B.2 contraseña mala: sigue bloqueado y lo dice", bloqueado() && grepl("text-danger", html(output$cfg_reauth_error), fixed = TRUE))
  ok("B.3 se preguntó por el usuario de la sesión", identical(VISTOS[[length(VISTOS)]], "x"))
  c0 <- CERRADOS
  session$setInputs(cfg_reauth_pwd = CLAVE, btn_cfg_reauth_ok = 2); session$flushReact()
  ok("B.4 contraseña buena: desbloquea y cierra la ventana", !bloqueado() && CERRADOS == c0 + 1L)
  ok("B.5 el aviso de error se apaga", !grepl("text-danger", html(output$cfg_reauth_error), fixed = TRUE))
  guardar()
  ok("B.5b ya desbloqueada, el guardado escribe y vuelve a bloquear",
     (!is.null(get0("acme/tiers_config.rds", envir = .mem)) || !is.null(get0("hd-admin/tiers_config.rds", envir = .mem))) && bloqueado())
  session$setInputs(btn_toggle_lock = 9); session$flushReact()
  session$setInputs(cfg_reauth_pwd = CLAVE, btn_cfg_reauth_ok = 9); session$flushReact()
  m1 <- MODALES
  session$setInputs(btn_toggle_lock = 2); session$flushReact()
  ok("B.6 volver a bloquear no pide nada", bloqueado() && MODALES == m1)
  session$setInputs(btn_toggle_lock = 3); session$flushReact()
  ok("B.7 al abrir otra vez, el aviso de error empieza apagado", MODALES == m1 + 1L && !grepl("text-danger", html(output$cfg_reauth_error), fixed = TRUE))
})
ok("B.8 el testServer terminó", isTRUE(fin))
src <- paste(readLines("R/tiers_module.R", warn = FALSE), collapse = "\n")
ok("B.9 la ventana usa passwordInput (no textInput) y vacía la caja después", grepl('passwordInput(ns("cfg_reauth_pwd")', src, fixed = TRUE) &&
     grepl('updateTextInput(session, "cfg_reauth_pwd", value = "")', src, fixed = TRUE))
ok("B.10 el texto de la ventana existe en es y en en", all(vapply(c("es", "en"), function(l) {
  j <- jsonlite::fromJSON(sprintf("www/i18n/%s.json", l)); all(paste0("niveles.config.reauth.", c("titulo", "texto", "campo", "confirmar", "cancelar", "incorrecta")) %in% names(j)) }, logical(1))))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
