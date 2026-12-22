# =============================================================================
# tests/test_cupo_usuarios.R
# «Cupo de usuarios visible» (PENDIENTES:289, Luis 2026-12-18): whoever may
# create accounts in Usuarios sees how many accounts the client has, its limit
# and how many are left -- on the REAL tiersServer (testServer, S3 in memory).
#   1  cupo_cliente(): deleted accounts free their seat, inactive ones keep it
#      (the rule update_client_user_count() writes); no limit to show for
#      hd-admin, a client without a registry row, or max_users NA/0;
#   2  a client dev (can_edit_accounts) sees the strip with the live numbers;
#      the "Nueva cuenta" button agrees with it (warning at <=2 left,
#      «Solicitar usuarios» at 0) even when the registry's current_users is
#      stale;
#   3  a viewer who may not create accounts sees neither strip nor button;
#   4  every text is in the dictionary (es and en); no fixed Spanish left in
#      the button.
# Run from project root:  Rscript tests/test_cupo_usuarios.R
# =============================================================================
cat("=== test_cupo_usuarios ===\n\n")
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
log_action <- function(...) invisible(NULL)
showNotification <- function(...) invisible("id")
IS_ADMIN_DEPLOYMENT <- FALSE   # a client deployment

CID <- "grupo-cupo"
DEV <- nivel_ti()
BASE <- niveles_cliente()[length(niveles_cliente())]
cuenta <- function(name, tier, activo = TRUE, deleted = FALSE)
  data.frame(id = paste0("id_", name), account_code = paste0("U_", name), username = name, password_hash = "x",
             display_name = toupper(name), tier = tier, client_id = CID, permisos = "{}",
             group_ids = "[]", allowed_clients = "[]", email = NA_character_, requires_password_change = FALSE,
             activo = activo, created_at = "", last_login = NA_character_, deleted = deleted,
             deleted_at = NA_character_, stringsAsFactors = FALSE)
registro <- function(max_users, current_users)
  data.frame(client_id = CID, display_name = "Cupo", max_users = as.integer(max_users),
             current_users = as.integer(current_users), contact_email = "", status = "active",
             created_at = "", created_by = "", stringsAsFactors = FALSE)

# ── 1. cupo_cliente() ─────────────────────────────────────────────────────────
# ana is the client's included Dev (Luis, 2026-12-21): she takes no seat, so ema
# fills the second one.
U <- rbind(cuenta("ana", DEV), cuenta("beto", BASE, activo = FALSE), cuenta("caro", BASE, deleted = TRUE),
           cuenta("ema", BASE))
c1 <- cupo_cliente(U, registro(5, 9), CID)
ok("1a deleted frees its seat, inactive keeps it: 2 used of 5, 3 left",
   identical(c1, list(usadas = 2L, tope = 5L, quedan = 3L)))
ok("1b over the limit: 0 left, never negative",
   identical(cupo_cliente(U, registro(1, 0), CID)$quedan, 0L))
ok("1c nothing to show: hd-admin, no registry row, limit NA or 0",
   is.null(cupo_cliente(U, registro(5, 0), "hd-admin")) &&
   is.null(cupo_cliente(U, registro(5, 0), "otro")) &&
   is.null(cupo_cliente(U, registro(NA, 0), CID)) &&
   is.null(cupo_cliente(U, registro(0, 0), CID)) &&
   is.null(cupo_cliente(U, NULL, CID)))
ok("1d the included Dev takes no seat: without ema, 1 used",
   identical(cupo_cliente(U[U$username != "ema", ], registro(5, 0), CID)$usadas, 1L))

# ── 2-3. The real server ────────────────────────────────────────────────────
compartido <- function(user, tier, permisos) list(
  current_user_info   = reactiveVal(list(user = user, tier = tier, is_staff = FALSE, client_id = CID)),
  usuario             = reactiveVal(list(user = user, tier = tier, permisos = permisos)),
  effective_client_id = function() CID, home_client_id = function() CID,
  current_user = function() user, jump_client_id = function() NULL, permisos_version = reactiveVal(0L),
  hop_grants_db = reactiveVal(NULL), grupos_db = reactiveVal(NULL))
html_de <- function(x) paste(as.character(x$html %||% x), collapse = "")

correr <- function(usuarios, reg, permisos, cuerpo) {
  s3_memoria_reset()
  assign(paste0(CID, "/usuarios.rds"), usuarios, envir = .mem)
  assign("hd-admin/client_registry.rds", reg, envir = .mem)
  testServer(tiersServer, args = list(shared = compartido("ana", DEV, permisos)), {
    session$flushReact()
    cuerpo(output)
  })
}
PERM_DEV <- modifyList(as.list(permisos_resueltos(DEV)), list(can_view_tiers = TRUE, can_edit_accounts = TRUE))

# 2 used of 10, registry stale at 9: the strip and the button say 8 left.
correr(U, registro(10, 9), PERM_DEV, function(output) {
  h <- html_de(output$cupo_ui)
  ok("2a the strip: used 2, limit 10, left 8",
     grepl(">2</strong>", h, fixed = TRUE) && grepl(">10</strong>", h, fixed = TRUE) &&
     grepl(">8</strong>", h, fixed = TRUE) && grepl(tr("niveles.correo.limite.disponibles"), h, fixed = TRUE))
  ok("2b bar at 20 % in the primary colour, its accessible label",
     grepl("width:20%", h, fixed = TRUE) && grepl("bg-primary", h, fixed = TRUE) &&
     grepl(tr("niveles.cupo.barra", usadas = 2L, tope = 10L), h, fixed = TRUE))
  b <- html_de(output$new_user_btn_ui)
  ok("2c the button follows the live seats (registry's 9 would have warned)",
     grepl("btn-outline-primary", b, fixed = TRUE) && !grepl("badge", b, fixed = TRUE) &&
     grepl(tr("niveles.cupo.boton.nueva"), b, fixed = TRUE))
})
# 2 used of 4: 2 left -> warning, badge 2.
correr(U, registro(4, 0), PERM_DEV, function(output) {
  h <- html_de(output$cupo_ui); b <- html_de(output$new_user_btn_ui)
  ok("2d 2 left: warning bar and badge", grepl("bg-warning", h, fixed = TRUE) &&
     grepl("btn-outline-warning", b, fixed = TRUE) && grepl("badge", b, fixed = TRUE))
})
# 2 used of 2, registry stale at 0: full.
correr(U, registro(2, 0), PERM_DEV, function(output) {
  h <- html_de(output$cupo_ui); b <- html_de(output$new_user_btn_ui)
  ok("2e full: danger bar, the «no seats» text, «Solicitar usuarios»",
     grepl("bg-danger", h, fixed = TRUE) && grepl(tr("niveles.cupo.lleno"), h, fixed = TRUE) &&
     grepl("btn_solicitar_usuarios", b, fixed = TRUE) && grepl(tr("niveles.cupo.boton.solicitar"), b, fixed = TRUE))
})
# 3. may view but not create accounts
correr(U, registro(10, 2), modifyList(PERM_DEV, list(can_edit_accounts = FALSE)), function(output) {
  ok("3 without can_edit_accounts: no strip, no button",
     !nzchar(html_de(output$cupo_ui)) && !nzchar(html_de(output$new_user_btn_ui)))
})

# ── 5. Enforced on the server (Coordinador, 2026-12-21) ─────────────────────
logs <- list()
log_action <- function(...) { logs[[length(logs) + 1L]] <<- list(...); invisible(NULL) }
fallidos <- function(a) Filter(function(l) identical(l$action, a), logs)
leer <- function(k) if (exists(k, envir = .mem, inherits = FALSE)) get(k, envir = .mem) else NULL
preparar <- function(usuarios, reg, invites = NULL) {
  s3_memoria_reset(); logs <<- list()
  assign(paste0(CID, "/usuarios.rds"), usuarios, envir = .mem)
  assign("hd-admin/client_registry.rds", reg, envir = .mem)
  if (!is.null(invites)) assign("hd-admin/pending_invites.rds", invites, envir = .mem)
}
nueva <- function(name) cuenta(name, BASE)
ev <- list(accion = "crear_usuario", modulo = "usuarios", usuario = "ana", home = CID)
invit <- function(token, estado = "pending", vence = Sys.time() + 3600)
  data.frame(token = token, email = paste0(token, "@x.mx"), display_name = token, client_id = CID,
             tier = BASE, invited_by = "ana", created_at = "", accepted_at = NA_character_,
             expires_at = format(vence, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), status = estado,
             stringsAsFactors = FALSE)

# 5a full (2 of 2): no account, nothing reserved, one fallido line with the numbers.
preparar(U, registro(2, 2))
r <- tryCatch(guardar_cuenta_nueva(U, nueva("dani"), CID, evento = ev), error = function(e) e)
ok("5a full: stop() of class cupo_lleno, the table unchanged, the name not reserved",
   inherits(r, "cupo_lleno") && nrow(leer(paste0(CID, "/usuarios.rds"))) == 4L &&
   !"dani" %in% (leer("hd-admin/username_index.rds")$username %||% character()))
f <- fallidos("crear_usuario_fallido")
ok("5b its audit line: crear_usuario_fallido, motivo cupo_lleno, 2 of 2",
   length(f) == 1L && identical(f[[1]]$metadata$motivo, "cupo_lleno") &&
   f[[1]]$metadata$usadas == 2L && f[[1]]$metadata$tope == 2L && identical(f[[1]]$client_id, CID))
# 5c a seat left: saved.
preparar(U, registro(3, 2))
r <- tryCatch(guardar_cuenta_nueva(U, nueva("dani"), CID, evento = ev), error = function(e) e)
ok("5c one seat left: the account is saved, no fallido line",
   !inherits(r, "error") && "dani" %in% leer(paste0(CID, "/usuarios.rds"))$username &&
   !length(fallidos("crear_usuario_fallido")))
# 5d the registry cannot be read: refused (never "no limit").
preparar(U, registro(3, 2)); .mem_falla <- "hd-admin/client_registry.rds"
r <- tryCatch(guardar_cuenta_nueva(U, nueva("dani"), CID, evento = ev), error = function(e) e)
.mem_falla <- character()
ok("5d registry unreadable: an error, nothing saved",
   inherits(r, "error") && !inherits(r, "cupo_lleno") && nrow(leer(paste0(CID, "/usuarios.rds"))) == 4L)

# 5e invitations take seats: 2 accounts + 1 pending of 3 -> no room; an
# expired or accepted one does not count.
preparar(U, registro(3, 2), rbind(invit("p1")))
r <- tryCatch(create_invite("eva@x.mx", "Eva", CID, BASE, "ana", usuarios = U), error = function(e) e)
ok("5e 2 accounts + 1 pending invitation of 3: create_invite refused, nothing written",
   inherits(r, "cupo_lleno") && r$cupo$apartados == 1L && nrow(leer("hd-admin/pending_invites.rds")) == 1L)
preparar(U, registro(3, 2), rbind(invit("p1", vence = Sys.time() - 3600), invit("p2", estado = "accepted")))
r <- tryCatch(create_invite("eva@x.mx", "Eva", CID, BASE, "ana", usuarios = U), error = function(e) e)
ok("5f expired and accepted invitations free their seat: the invitation is created",
   is.character(r) && nrow(leer("hd-admin/pending_invites.rds")) == 3L)

# 5g activation when full: refused, the invitation back to pending.
preparar(U, registro(2, 2), rbind(invit("tk1")))
res <- activar_invitacion(list(token = "tk1", client_id = CID, tier = BASE, email = "tk1@x.mx"),
                          list(nombre = "Eva Ruiz", puesto = "Analista", usuario = "evaruiz",
                               contrasena = "Clave-Segura-2026!", confirmar = "Clave-Segura-2026!"))
inv <- leer("hd-admin/pending_invites.rds")
ok("5g activation of a full client: ok FALSE with cupo_lleno, the invitation still pending",
   isFALSE(res$ok) && identical(res$errores$invitacion, "cuentas.activacion.cupo_lleno") &&
   identical(inv$status[inv$token == "tk1"], "pending") && nrow(leer(paste0(CID, "/usuarios.rds"))) == 4L &&
   length(fallidos("activacion_usuario_fallido")) == 1L)

# 5h the real screen: «Enviar» with no seat says so under the form and logs it.
preparar(U, registro(2, 2))
testServer(tiersServer, args = list(shared = compartido("ana", DEV, PERM_DEV)), {
  session$flushReact()
  session$setInputs(inv_email = "eva@x.mx", inv_display_name = "Eva", inv_tier = BASE)
  session$setInputs(btn_send_invite = 1)
  h <- html_de(output$inv_send_error)
  ok("5h Enviar on a full client: the notice under the form, an enviar_invitacion_fallido line, no invitation",
     grepl(tr("niveles.cupo.invitacion_lleno", usadas = 2L, apartados = 0L, tope = 2L), h, fixed = TRUE) &&
     length(fallidos("enviar_invitacion_fallido")) == 1L &&
     !nrow(leer("hd-admin/pending_invites.rds") %||% data.frame()))
})

# ── 4. Dictionary ───────────────────────────────────────────────────────────
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
claves <- c("niveles.cupo.log.lleno", "niveles.cupo.invitacion_lleno", "cuentas.activacion.cupo_lleno",
            "niveles.cupo.barra", "niveles.cupo.lleno", "niveles.cupo.boton.nueva",
            "niveles.cupo.boton.enviada", "niveles.cupo.boton.solicitar",
            "niveles.correo.limite.activos", "niveles.correo.limite.disponibles", "niveles.correo.limite.limite")
ok("4a every key in es and en", all(claves %in% names(es)) && all(claves %in% names(en)))
src <- paste(readLines("R/tiers_module.R", encoding = "UTF-8"), collapse = "\n")
ok("4b no fixed Spanish in the button or the form title",
   !grepl('" Nueva cuenta"|" Solicitar usuarios"|" Solicitud enviada"', src))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
