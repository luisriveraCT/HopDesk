# =============================================================================
# tests/test_t187_niveles_guardado.R
# T187: saving a tier in «Configuración de niveles» (tiersServer). The file
# holds every tier of the client and this save is its only writer; it used
# to write the session's sign-in copy, unconditionally:
#   - a sign-in read that failed left that copy NULL, and saving one tier
#     left the file with that tier only (the others back to the registry);
#   - two sessions saving overwrote each other (the second wrote its old copy).
# Now: the strict read inside .s3_con_reintento() with If-Match, only the
# saved tier changes on what was just read; a failed read saves nothing and
# says so (niveles.config.aviso.no_leida); a sign-in read that failed makes
# the cards say so and refuses the save.
#   A  no race: the other tiers stay, the tier is what the screen had, logged
#   B  the sign-in read failed: the cards warn, the save is refused, nothing
#      written                                   (fails on 8a41d25d: wipes)
#   C  another session saved another tier after this one signed in: kept
#                                                (fails on 8a41d25d: lost)
#   D  another session writes between the save's read and its write: the
#      If-Match conflict, read again, both kept  (fails on 8a41d25d: lost)
#   E  no file yet: created with the one tier
#   F  the save's own read fails: nothing written, the notice
#   G  a conflict 3 times in a row: gives up with comun.guardado_conflicto
# The real tiersServer (testServer) on the in-memory S3 (s3_memoria), with
# the T167 harness. T187_TIERS_R=<file> runs it on another tiers_module.R
# (the base, a mutant).
# Run from project root:  Rscript --vanilla tests/test_t187_niveles_guardado.R
# =============================================================================
cat("=== test_t187_niveles_guardado ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/server_usuarios_archivos.R")
otro <- Sys.getenv("T187_TIERS_R")
cargar_server_usuarios(reemplazos = if (nzchar(otro)) c("R/tiers_module.R" = otro) else character())
if (nzchar(otro)) cat("tiers_module.R:", otro, "\n")
IS_ADMIN_DEPLOYMENT <- TRUE
auth_get_credentials <- function() data.frame(user = character(), stringsAsFactors = FALSE)
auth_invalidate_credentials <- function(client_id = NULL) invisible(NULL)
.migrate_legacy_passwords <- function(raw, cid) raw
update_client_user_count <- function(...) invisible(NULL)
notify_user_limit <- function(...) invisible(NULL)
avisar_cuenta_nueva <- function(...) invisible(NULL)
avisos_agregar <- function(...) "id"
LOGS <- list(); NOTAS <- character()
log_action <- function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }
showNotification <- function(ui, ...) { NOTAS <<- c(NOTAS, paste(as.character(ui), collapse = "")); invisible("id") }
showModal <- function(ui) invisible(NULL)
removeModal <- function(...) invisible(NULL)

TI <- nivel_ti()
# Another client tier, whose saved config must survive a save of TI.
OTRO <- setdiff(niveles_cliente(), TI)[1]
CLAVE <- "can_manage_bancos"
cat("guarda:", TI, "· el otro nivel:", OTRO, "\n")

KEY <- "acme/usuarios.rds"; K_I <- "hd-admin/username_index.rds"; K_REG <- "hd-admin/client_registry.rds"
CFG <- "acme/tiers_config.rds"
u <- function(name, tier) data.frame(id = paste0("id_", name), account_code = paste0("U000", match(name, c("dev1", "ana"))),
  username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = "acme",
  permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = paste0(name, "@x.mx"),
  requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
  deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
# The client's saved config: OTRO with a key set by hand, TI with one too.
SEMILLA <- stats::setNames(list(list(can_manage_bancos = TRUE, can_view_tiers = TRUE), list(can_export_excel = FALSE)), c(OTRO, TI))
reiniciar <- function(cfg = SEMILLA) {
  s3_memoria_reset(); LOGS <<- list(); NOTAS <<- character()
  assign(KEY, rbind(u("dev1", TI), u("ana", OTRO)), envir = .mem)
  assign(K_I, data.frame(username = c("dev1", "ana"), home_folder = "acme", account_code = c("U0001", "U0002"),
                         created_at = "", active = TRUE, stringsAsFactors = FALSE), envir = .mem)
  reg <- .schema_client_registry()[0, , drop = FALSE]
  assign(K_REG, .hd_admin_agregar(reg, data.frame(client_id = "acme", display_name = "Acme", status = "active",
         max_users = 10L, current_users = 2L, stringsAsFactors = FALSE)), envir = .mem)
  if (!is.null(cfg)) s3_memoria_escribir_otro(CFG, cfg)
}
# The client's IT tier at home: it may edit the tiers (T167 B.4).
shared_ti <- function() list(
  current_user_info   = reactiveVal(list(user = "dev1", tier = TI, is_staff = FALSE)),
  usuario             = reactiveVal(list(user = "dev1", tier = TI, is_staff = FALSE, permisos = permisos_resueltos(TI, "{}"))),
  effective_client_id = function() "acme", home_client_id = function() "acme",
  current_user = function() "dev1", jump_client_id = function(...) "acme", permisos_version = reactiveVal(0L),
  hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
correr <- function(cuerpo, antes = NULL) {
  fin <- FALSE
  suppressMessages(tryCatch(testServer(tiersServer, args = list(shared = shared_ti()), {
    session$flushReact()
    cuerpo(environment())
    fin <<- TRUE
  }), error = function(e) message("  ERROR testServer: ", conditionMessage(e))))
  fin
}
html <- function(x) paste(as.character(x$html %||% ""), collapse = "")
# The screen: the cards as the registry gives TI, with CLAVE flipped; saved.
CAJAS <- local({ c <- as.list(permisos_resueltos(TI, "{}", NULL))[perm_visible_keys(FALSE)]; c[[CLAVE]] <- !isTRUE(c[[CLAVE]]); c })
# Sesión persistente (2026-12-18): the tier config saves only unlocked, and
# unlocking asks for the password (sesion_reautenticar, faked here).
sesion_reautenticar <- function(usuario, password) identical(password, "clave-de-prueba")
desbloquear_cfg <- function(session) {
  bloqueado <- tryCatch(get("tier_config_locked", envir = session$env), error = function(e) NULL)
  if (is.function(bloqueado) && !isTRUE(shiny::isolate(bloqueado()))) return(invisible(NULL))
  session$setInputs(btn_toggle_lock = stats::runif(1)); session$flushReact()
  session$setInputs(cfg_reauth_pwd = "clave-de-prueba", btn_cfg_reauth_ok = stats::runif(1)); session$flushReact()
}
guardar_ti <- function(env) {
  session <- get("session", envir = env)
  do.call(session$setInputs, stats::setNames(lapply(CAJAS, isTRUE), paste0("cfg_", TI, "_", names(CAJAS))))
  desbloquear_cfg(session)
  session$setInputs(btn_save_tier_config = stats::runif(1)); session$flushReact()
}
cfg_en <- function() get0(CFG, envir = .mem)
# The saved TI resolves to what the screen had (the visible keys).
ti_como_pantalla <- function(cfg) {
  r <- as.list(permisos_resueltos(TI, "{}", cfg))[names(CAJAS)]
  identical(vapply(r, isTRUE, logical(1)), vapply(CAJAS, isTRUE, logical(1)))
}
# The module's own log lines (the write layer adds "sin_evento" for every
# save without evento=, T72: not the module's).
acciones <- function() setdiff(vapply(LOGS, function(l) as.character(l$action %||% "?"), ""), "sin_evento")
del_modulo <- function() Filter(function(l) identical(l$action, "guardar_tier_config"), LOGS)
nota <- function(clave) any(grepl(tr(clave), NOTAS, fixed = TRUE))

cat("== A. no race ==\n")
reiniciar()
corrio <- correr(function(env) guardar_ti(env))
g <- cfg_en()
ok("A.1 the other tier stays as the client saved it", corrio && identical(g[[OTRO]], SEMILLA[[OTRO]]))
ok("A.2 TI is what the screen had (CLAVE flipped)", ti_como_pantalla(g) && !identical(g[[TI]], SEMILLA[[TI]]))
ok("A.3 «guardada», and logged once",
   any(grepl(tr("niveles.config.aviso.guardada", nivel = nivel_nombre(TI)), NOTAS, fixed = TRUE)) &&
     identical(acciones(), "guardar_tier_config"))
ok("A.3b the log's before/after", length(del_modulo()) == 1L && identical(del_modulo()[[1]]$metadata$before, SEMILLA[[TI]]) &&
     identical(del_modulo()[[1]]$metadata$after, g[[TI]]))

cat("== B. the sign-in read failed ==\n")
reiniciar(); .mem_falla <- CFG; tarjetas <- ""
corrio <- correr(function(env) {
  session <- get("session", envir = env); output <- get("output", envir = env)
  .mem_falla <<- character()   # S3 answers again: the save must not start from the failed copy
  session$setInputs(main_tab = "tier_config"); session$flushReact()
  tarjetas <<- html(output$tier_config_section)
  guardar_ti(env)
})
ok("B.1 nothing written: the file is the client's, every tier", corrio && identical(cfg_en(), SEMILLA))
ok("B.2 the save says the config could not be read, and nothing is logged as saved",
   nota("niveles.config.aviso.no_leida") && !"guardar_tier_config" %in% acciones())
ok("B.3 the cards say so too, instead of the registry's defaults", grepl(tr("niveles.config.aviso.no_leida"), tarjetas, fixed = TRUE))

cat("== C. another session saved another tier after this one signed in ==\n")
reiniciar()
DE_B <- SEMILLA; DE_B[[OTRO]] <- list(can_manage_bancos = FALSE, can_view_tiers = TRUE, can_export_excel = TRUE)
corrio <- correr(function(env) {
  s3_memoria_escribir_otro(CFG, DE_B)   # B's save, after A read its copy
  guardar_ti(env)
})
g <- cfg_en()
ok("C.1 B's tier is kept", corrio && identical(g[[OTRO]], DE_B[[OTRO]]))
ok("C.2 A's tier is saved", ti_como_pantalla(g))

cat("== D. another session writes between the save's read and its write ==\n")
reiniciar()
DE_D <- SEMILLA; DE_D[[OTRO]] <- list(can_manage_bancos = FALSE)
veces <- 0L
.mem_antes_de_escribir <- function(object) {
  if (identical(object, CFG) && veces == 0L) { veces <<- veces + 1L; s3_memoria_escribir_otro(CFG, DE_D) }
}
corrio <- correr(function(env) guardar_ti(env))
.mem_antes_de_escribir <- NULL
g <- cfg_en()
ok("D.1 the other session's tier is kept (If-Match: read again)", corrio && veces == 1L && identical(g[[OTRO]], DE_D[[OTRO]]))
ok("D.2 this session's tier is saved, once, and «guardada»", ti_como_pantalla(g) && identical(acciones(), "guardar_tier_config"))

cat("== E. no file yet ==\n")
reiniciar(cfg = NULL)
corrio <- correr(function(env) guardar_ti(env))
g <- cfg_en()
ok("E.1 created with TI only", corrio && is.list(g) && identical(names(g), TI) && ti_como_pantalla(g))

cat("== F. the save's own read fails ==\n")
reiniciar()
corrio <- correr(function(env) { .mem_falla <<- CFG; guardar_ti(env); .mem_falla <<- character() })
ok("F.1 nothing written", corrio && identical(cfg_en(), SEMILLA))
ok("F.2 the notice, and no «guardar_tier_config»", nota("niveles.config.aviso.no_leida") && !"guardar_tier_config" %in% acciones())

cat("== G. a conflict 3 times in a row ==\n")
reiniciar()
n_otro <- 0L
.mem_antes_de_escribir <- function(object) {
  if (identical(object, CFG)) { n_otro <<- n_otro + 1L; x <- SEMILLA; x[[OTRO]] <- list(vuelta = n_otro); s3_memoria_escribir_otro(CFG, x) }
}
corrio <- correr(function(env) guardar_ti(env))
.mem_antes_de_escribir <- NULL
g <- cfg_en()
ok("G.1 gives up after 3 tries: the other session's last write stands, TI not written",
   corrio && n_otro == 3L && identical(g[[OTRO]], list(vuelta = 3L)) && identical(g[[TI]], SEMILLA[[TI]]))
ok("G.2 comun.guardado_conflicto, and nothing logged as saved",
   nota("comun.guardado_conflicto") && !"guardar_tier_config" %in% acciones())

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
