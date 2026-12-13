# =============================================================================
# tests/test_t124_correos.R
# T124: several e-mails per user. usuarios.rds$email stays the main one; the
# additive emails_extra (JSON list, up to CORREOS_EXTRA_MAX) holds the rest.
#   A  correos_validar() / usuario_correos() (pure): format, no repeats
#      inside the user, the cap, no others without a main one; empty fields
#      ignored; an old row (no column, NA) has none.
#   B  the real tiersServer (in-memory S3): the editor saves the list
#      normalised; an invalid list writes NOTHING; a list for another user
#      is ignored; editar_usuario says before/after only when e-mails
#      changed; a session without the Usuarios permission writes nothing;
#      an old usuarios.rds without the column reads and saves fine.
#   C  the weekly email: correo_destinatarios() brings all the user's
#      addresses; send_email() with several is ONE message (one POST, one
#      result), invalid ones dropped, one address exactly as before.
#   D  password recovery: an other e-mail finds no account (main only).
# Run from project root:  Rscript --vanilla tests/test_t124_correos.R
# =============================================================================
cat("=== test_t124_correos ===\n\n")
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
log_action <- function(user, module, action, description = "", target_id = NA, s3_key = NA, metadata = NULL,
                       client_id = NULL, viewer_home_client_id = NULL)
  { LOGS[[length(LOGS) + 1L]] <<- list(action = action, description = description, metadata = metadata); invisible(NULL) }
filas <- function(accion) Filter(function(x) identical(x$action, accion), LOGS)
avisos <- character(0)
showNotification <- function(ui, ...) { avisos <<- c(avisos, paste(ui, collapse = "")); invisible("id") }
showModal <- function(ui) invisible(NULL)
removeModal <- function(...) invisible(NULL)

cat("== A. pure ==\n")
v <- correos_validar("Ana@X.mx", c(" Otra@Y.mx ", "", "tercera@z.com"))
ok("A.1 a valid list: normalised (lower-case, trimmed), empty fields ignored",
   is.null(v$error) && identical(v$extras, c("otra@y.mx", "tercera@z.com")))
ok("A.2 a bad format says which one",
   identical(correos_validar("ana@x.mx", c("bien@y.mx", "mal@")), list(error = "cuentas.error.correo_formato_cual", correo = "mal@", extras = character())))
ok("A.3 the same as the main one: repeated", identical(correos_validar("ana@x.mx", "ANA@x.mx")$error, "cuentas.error.correo_repetido"))
ok("A.4 two equal others: repeated", identical(correos_validar("ana@x.mx", c("b@y.mx", "b@y.mx"))$error, "cuentas.error.correo_repetido"))
ok("A.5 more than the cap: refused", identical(correos_validar("ana@x.mx", paste0("c", seq_len(CORREOS_EXTRA_MAX + 1L), "@y.mx"))$error,
                                              "cuentas.error.correos_max"))
ok("A.6 exactly the cap: fine", is.null(correos_validar("ana@x.mx", paste0("c", seq_len(CORREOS_EXTRA_MAX), "@y.mx"))$error))
ok("A.7 others without a main one: refused", identical(correos_validar("", "b@y.mx")$error, "cuentas.error.correo_sin_principal"))
ok("A.8 nothing at all: fine (both may stay empty)", is.null(correos_validar("", character())$error))
ok("A.9 usuario_correos: main first, then the others; an old row (no column) only the main one",
   identical(usuario_correos(list(email = "Ana@x.mx", emails_extra = '["b@y.mx","mal"]')), c("ana@x.mx", "b@y.mx")) &&
     identical(usuario_correos(list(email = "ana@x.mx")), "ana@x.mx") &&
     identical(usuario_correos(list(email = "ana@x.mx", emails_extra = '["b@y.mx"]'), extra = FALSE), "ana@x.mx") &&
     identical(usuario_correos(list(email = NA, emails_extra = '["b@y.mx"]')), character()))

cat("== B. the real tiersServer ==\n")
DEV <- niveles_unico_vivo()[1]
u <- function(name, tier = "admin")
  data.frame(id = paste0("id_", name), account_code = paste0("U000", match(name, c("dev1", "ana", "carla", "beto"))),
             username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = "acme",
             permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = paste0(name, "@x.mx"),
             requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
             deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
TABLA <- rbind(u("dev1", DEV), u("ana"), u("carla"), u("beto"))   # an old file: no emails_extra column
KEY <- "acme/usuarios.rds"; K_I <- "hd-admin/username_index.rds"; K_REG <- "hd-admin/client_registry.rds"
s3 <- function() get(KEY, envir = .mem)
ESCRITURAS_USU <- 0L
reiniciar <- function() {
  s3_memoria_reset(); assign(KEY, TABLA, envir = .mem)
  assign(K_I, data.frame(username = c("dev1", "ana", "carla", "beto"), home_folder = "acme",
                         account_code = c("U0001", "U0002", "U0003", "U0004"), created_at = "", active = TRUE,
                         stringsAsFactors = FALSE), envir = .mem)
  reg <- .schema_client_registry()[0, , drop = FALSE]
  assign(K_REG, .hd_admin_agregar(reg, data.frame(client_id = "acme", display_name = "Acme", status = "active",
                                                  max_users = 5L, current_users = 4L, stringsAsFactors = FALSE)), envir = .mem)
  LOGS <<- list(); avisos <<- character(0)
}
firma <- function() digest::digest(s3())
shared_de <- function(staff = TRUE, tier = nivel_tope(), permisos = permisos_resueltos(tier)) list(
  current_user_info   = reactiveVal(list(user = "luis", tier = tier, is_staff = staff)),
  usuario             = reactiveVal(list(user = "luis", tier = tier, permisos = permisos)),
  effective_client_id = function() "acme", home_client_id = function() if (staff) "hd-admin" else "acme",
  current_user = function() "luis", jump_client_id = function(...) "acme", permisos_version = reactiveVal(0L),
  hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
correr <- function(cuerpo, shared = shared_de()) {
  fin <- FALSE
  tryCatch(testServer(tiersServer, args = list(shared = shared), {
    session$flushReact()
    editar <- function(quien, n) { session$setInputs(`usuarios-tabla-accion` = list(accion = "editar", ids = quien, nonce = n)); session$flushReact() }
    guardar <- function(n, ...) {
      session$setInputs(edit_tier = "admin", edit_activo = TRUE, edit_password = "", edit_password2 = "", ...)
      session$setInputs(btn_save_perms = n); session$flushReact() }
    cuerpo(environment())
    fin <<- TRUE
  }), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
  fin
}
lista <- function(quien, v) as.character(jsonlite::toJSON(list(u = quien, v = v), auto_unbox = TRUE))

reiniciar()
corrio <- correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_emails_extra = lista("carla", c(" Carla.Casa@Y.mx ", "")))
}))
fila_c <- function() s3()[s3()$username == "carla", , drop = FALSE]
ok("B.1 an old file (no column) is edited: carla's others saved normalised, her main one untouched",
   corrio && identical(fila_c()$emails_extra, '["carla.casa@y.mx"]') && identical(fila_c()$email, "carla@x.mx"))
e <- filas("editar_usuario")
ok("B.2 the log says the e-mails changed, with before and after",
   length(e) == 1L && identical(e[[1]]$description, tr("cuentas.log.correos", usuario = "carla")) &&
     identical(e[[1]]$metadata$correos$antes, "carla@x.mx") &&
     identical(e[[1]]$metadata$correos$despues, c("carla@x.mx", "carla.casa@y.mx")))
ok("B.3 the other rows keep their data (rebase over a file without the column)",
   identical(s3()$email[s3()$username == "ana"], "ana@x.mx") && nrow(s3()) == 4L)

reiniciar(); antes <- firma()
correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_emails_extra = lista("carla", c("bien@y.mx", "mal@")))
}))
ok("B.4 one bad address: NOTHING written, no log row, and the notice says which",
   identical(firma(), antes) && !length(filas("editar_usuario")) &&
     any(grepl(tr("cuentas.error.correo_formato_cual", correo = "mal@"), avisos, fixed = TRUE)))
reiniciar(); antes <- firma()
correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_emails_extra = lista("carla", "CARLA@x.mx"))
}))
ok("B.5 the same as the main one: NOTHING written", identical(firma(), antes) && !length(filas("editar_usuario")))

reiniciar()
correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_display_name = "Carla Ruiz", edit_emails_extra = lista("ana", "de.ana@y.mx"))
}))
ok("B.6 a list left from editing ANOTHER user is ignored (the rest saves)",
   identical(fila_c()$display_name, "Carla Ruiz") && !length(correos_extra_leer(fila_c()$emails_extra)))
e <- filas("editar_usuario")
ok("B.7 no e-mail change: the log row of always, without correos",
   length(e) == 1L && identical(e[[1]]$description, "Permisos/tier de 'carla' actualizados") && is.null(e[[1]]$metadata$correos))

T_SIN <- niveles_cliente()[!vapply(niveles_cliente(), function(t)
  isTRUE(puede(list(user = "x", tier = t, permisos = permisos_resueltos(t)), "can_view_tiers")), logical(1))][1]
cat("nivel sin can_view_tiers:", T_SIN, "\n")
mano <- function(env) with(env, {
  editar("carla", 1)
  session$setInputs(edit_tier = "admin", edit_activo = TRUE, edit_password = "", edit_password2 = "", edit_email = "carla@x.mx",
                    edit_emails_extra = lista("carla", "intruso@y.mx"))
  session$setInputs(btn_save_perms = 1); session$flushReact()
})
# Control: the same client session WITH can_view_tiers does write -- so B.8's
# "nothing" comes from the permission, not from a module that never ran.
reiniciar()
corrio_ctl <- correr(mano, shared = shared_de(staff = FALSE, tier = T_SIN,
                                            permisos = permisos_resueltos(T_SIN, '{"can_view_tiers": true}')))
ok("B.8c control: with can_view_tiers the same hand-sent list IS saved",
   corrio_ctl && identical(correos_extra_leer(fila_c()$emails_extra), "intruso@y.mx"))
reiniciar(); antes <- firma()
corrio_sin <- correr(mano, shared = shared_de(staff = FALSE, tier = T_SIN))
ok("B.8 a client without the Usuarios permission sends it by hand: NOTHING written, no log",
   corrio_sin && identical(firma(), antes) && !length(filas("editar_usuario")))

# B.8b: a session that SAVED once with the permission keeps the users in
# memory (.usuarios_local), and that copy is not re-checked against the
# permission. Taken away in the same session, a second save must write
# nothing: the guard at the top of the save is what stops it. (Without the
# permission from the start the users never reach the session: B.8 alone
# cannot tell.)
reiniciar()
sh <- shared_de(staff = FALSE, tier = T_SIN, permisos = permisos_resueltos(T_SIN, '{"can_view_tiers": true}'))
antes <- NULL
corrio_rev <- correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_display_name = "Carla Uno", edit_emails_extra = lista("carla", character()))
  antes <<- firma(); LOGS <<- list()
  editar("carla", 2)                                                                         # reopened while still allowed
  sh$usuario(list(user = "luis", tier = T_SIN, permisos = permisos_resueltos(T_SIN)))   # taken away
  session$flushReact()
  session$flushReact()
  session$setInputs(edit_tier = "admin", edit_activo = TRUE, edit_password = "", edit_password2 = "", edit_email = "carla@x.mx",
                    edit_emails_extra = lista("carla", "intruso@y.mx"))
  session$setInputs(btn_save_perms = 2); session$flushReact()
}), shared = sh)
ok("B.8b saved once WITH the permission, then it is taken away: the second save writes NOTHING",
   corrio_rev && !is.null(antes) && identical(fila_c()$display_name, "Carla Uno") && identical(firma(), antes) &&
     !length(filas("editar_usuario")))

# B.9: usuarios.rds as a TIBBLE (dev holds one), with tibble loaded as in
# the app: [idx, "username"] was a 1x1 table, full_idx came out empty and
# the save said "Cambios guardados" writing NOTHING (seen in Chrome).
suppressPackageStartupMessages(library(tibble))
reiniciar(); assign(KEY, tibble::as_tibble(TABLA), envir = .mem)
corrio_tb <- correr(function(env) with(env, {
  editar("carla", 1)
  guardar(1, edit_email = "carla@x.mx", edit_display_name = "Carla Tibble", edit_emails_extra = lista("carla", "carla.casa@y.mx"))
}))
ok("B.9 a tibble usuarios.rds: the edit IS saved (name and others) and logged",
   corrio_tb && identical(fila_c()$display_name, "Carla Tibble") &&
     identical(correos_extra_leer(fila_c()$emails_extra), "carla.casa@y.mx") && length(filas("editar_usuario")) == 1L)

# B.10: «Eliminar usuario» over a tibble usuarios.rds (hd-admin's is one in
# prod): [idx, "username"] made row_idx empty and nothing was deleted.
reiniciar(); assign(KEY, tibble::as_tibble(TABLA), envir = .mem)
corrio_del <- correr(function(env) with(env, {
  session$setInputs(`usuarios-tabla-accion` = list(accion = "eliminar", ids = "beto", nonce = 101)); session$flushReact()
  session$setInputs(btn_confirm_delete = 1); session$flushReact()
}))
ok("B.10 a tibble usuarios.rds: «Eliminar» marks the account deleted (and logs it)",
   corrio_del && isTRUE(s3()$deleted[s3()$username == "beto"]) && length(filas("eliminar_usuario")) == 1L)

cat("== C. the weekly email ==\n")
suppressMessages(source("R/avisos_correos.R", encoding = "UTF-8"))
us <- data.frame(username = c("ana", "beto"), tier = "admin", email = c("ana@x.mx", "beto@x.mx"),
                 emails_extra = c('["ana.casa@y.mx","mal"]', NA), permisos = "{}", activo = TRUE, deleted = FALSE,
                 stringsAsFactors = FALSE)
d <- correo_destinatarios(us)
ok("C.1 correo_destinatarios: all the user's valid addresses (main first); an old row only the main one",
   identical(d$correos[[which(d$usuario == "ana")]], c("ana@x.mx", "ana.casa@y.mx")) &&
     identical(d$correos[[which(d$usuario == "beto")]], "beto@x.mx") && identical(d$email[d$usuario == "ana"], "ana@x.mx"))
ok("C.2 the job sends dest$correos (static)", any(grepl("send_email(para,", readLines("scripts/avisos_job.R"), fixed = TRUE)) &&
     any(grepl("dest$correos[[1]]", readLines("scripts/avisos_job.R"), fixed = TRUE)))
# send_email for real (the copy in R/email_service.R; the harness's stand-ins aside).
ENV_SE <- new.env()
sys.source("R/email_service.R", envir = ENV_SE, keep.source = FALSE)
ENV_SE$email_service_status <- function() list(mode = "live", from_header = "HopDesk <x@hopdesk.app>", detail = "")
COLA <- list(); ENV_SE$.enqueue_email <- function(to, subject, html, error = NA) { COLA[[length(COLA) + 1L]] <<- to; invisible(TRUE) }
POSTS <- list()
Sys.setenv(RESEND_API_KEY = "re_prueba")
enviar <- function(to, codigo = 200L) testthat::with_mocked_bindings(
  POST = function(url, ..., body) { POSTS[[length(POSTS) + 1L]] <<- jsonlite::fromJSON(body); structure(list(), class = "response") },
  status_code = function(r) codigo,
  content = function(r, ...) if (codigo == 200L) '{"id":"re_1"}' else "fallo",
  .package = "httr", ENV_SE$send_email(to, "Asunto", "<p>hola</p>"))
POSTS <- list(); r1 <- enviar("ana@x.mx")
ok("C.3 one address: exactly as before (one POST, to = [that one], TRUE with its id)",
   isTRUE(r1) && length(POSTS) == 1L && identical(POSTS[[1]]$to, "ana@x.mx") && identical(attr(r1, "resend_id"), "re_1"))
POSTS <- list(); r2 <- enviar(c("ana@x.mx", "Ana.Casa@y.mx", "mal", "ana@x.mx"))
ok("C.4 several: ONE POST with all the valid ones in To (no repeats, invalid dropped), ONE result",
   isTRUE(r2) && length(POSTS) == 1L && identical(POSTS[[1]]$to, c("ana@x.mx", "ana.casa@y.mx")))
POSTS <- list(); COLA <- list(); r3 <- enviar(c("ana@x.mx", "b@y.mx"), codigo = 500L)
ok("C.5 a failure: ONE FALSE, ONE queued row with both (comma-joined)",
   isFALSE(as.vector(r3)) && length(POSTS) == 1L && length(COLA) == 1L && identical(COLA[[1]], "ana@x.mx,b@y.mx"))
POSTS <- list(); r4 <- enviar("ana@x.mx,b@y.mx")
ok("C.6 a queued row read back (comma-joined): the same ONE message to both",
   isTRUE(r4) && identical(POSTS[[1]]$to, c("ana@x.mx", "b@y.mx")))
POSTS <- list(); r5 <- enviar("mal")
ok("C.7 nothing valid: refused as before (no POST, its error names it)",
   isFALSE(as.vector(r5)) && !length(POSTS) && grepl("mal", email_error_of(r5), fixed = TRUE))
Sys.unsetenv("RESEND_API_KEY")

cat("== D. password recovery ==\n")
reiniciar()
t <- s3(); t$emails_extra <- c(NA, NA, '["carla.casa@y.mx"]', NA); assign(KEY, t, envir = .mem)
ok("D.1 recovery by an OTHER e-mail finds no account; by the main one it does",
   !nrow(reset_cuentas_por_correo("carla.casa@y.mx")) && identical(reset_cuentas_por_correo("carla@x.mx")$username, "carla"))

cat("== E. usuarios.rds always read as a plain data.frame ==\n")
# hd-admin/usuarios.rds is a tibble in prod: every reader of auth.R hands a
# plain data.frame on, so no other path trips on x[i, "col"] again.
reiniciar(); assign(KEY, tibble::as_tibble(TABLA), envir = .mem)
ok("E.1 auth_load_usuarios() of a tibble file: a plain data.frame, the same rows",
   identical(class(auth_load_usuarios("acme")), "data.frame") && nrow(auth_load_usuarios("acme")) == 4L &&
     identical(auth_load_usuarios("acme")[2, "username"], "ana"))
ok("E.2 .usuarios_leer_estricto() too (the save's re-read and password recovery use it)",
   identical(class(.usuarios_leer_estricto(KEY)), "data.frame"))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
