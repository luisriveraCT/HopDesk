# =============================================================================
# tests/test_t166b_indice_misma_operacion.R
# T166b (tareas/T166b_paso0.md §4, approved 2026-12-13): the shared sign-in
# is routed by hd-admin/username_index.rds, so every live account must be in
# it. The rule lives in the writer, auth_save_usuarios(), on the table rebased
# against S3:
#   A  an alta (a live name that was not) must already be ACTIVE in the index
#      for this folder, or nothing is written; guardar_cuenta_nueva() reserves
#      first, so it passes; an unreadable index stops the save too;
#   B  a baja (a live name deleted or gone) is given back in the index in the
#      same call, only its row for this folder; if that write fails the
#      account stays deleted and the result says so (attr indice_pendiente);
#   R  a name change (same id, another username) is refused;
#   D  a deactivated account, or an edit, leaves the index alone (an edit
#      does not even read it);
#   L  a limit change deletes the accounts over the limit but keeps their
#      names (desactivada_por_limite); its rollback passes the alta rule
#      without writing the index; Usuarios' delete of such an account frees
#      it; bringing back one whose name was freed is refused;
#   V  the new column: an old table without it reads FALSE with no write to
#      S3; read, save, read keeps it; a save from a table without it, or with
#      NA on the row, does not lose S3's TRUE;
#   W  the direct writers of usuarios.rds in the app (password migration, the
#      account_code and client_id backfills, a new client's folder) keep
#      exactly the same names;
#   P  the callers: Usuarios' baja shows T74's warning from the attr and no
#      longer frees the name itself; the emergency scripts register the name
#      right after their write.
#
# Real R/auth.R, R/usuarios_cuentas.R and R/persistence.R on
# tests/helpers/s3_memoria.R (aws.s3 is only touched by the helper).
#
# Run from project root:  Rscript --vanilla tests/test_t166b_indice_misma_operacion.R
# T166B_AUTH = another copy of R/auth.R (mutants).
# =============================================================================
cat("=== test_t166b_indice_misma_operacion ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/s3_memoria.R")
lecturas <- character()
.mem_leer_helper <- .mem_leer
.mem_leer <- function(object) { lecturas <<- c(lecturas, object); .mem_leer_helper(object) }
source("R/tier_registry.R")
sys.source(Sys.getenv("T166B_AUTH", "R/auth.R"), envir = globalenv())
sys.source("R/usuarios_cuentas.R", envir = globalenv())
Sys.setenv(CLIENT_ID = "hd-admin")
tr <- function(k, ...) k

STAFF <- niveles_staff()[1]; CLIENTE <- niveles_cliente()[1]
H <- hash_password("clave-1!")
cuentas <- function(users, tier, cid) data.frame(
  id = paste0(cid, "-", users), account_code = sprintf("U%04d", seq_along(users)), username = users,
  password_hash = H, display_name = users, tier = tier, client_id = cid, permisos = "{}",
  activo = TRUE, deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
indice <- function(u, casa, activo = TRUE) data.frame(
  username = u, home_folder = casa, account_code = "U0001", created_at = "2026-12-13", active = activo,
  stringsAsFactors = FALSE)
poner <- function(key, valor) assign(key, valor, envir = .mem)
leer  <- function(key) get(key, envir = .mem)
callado <- function(expr) suppressMessages(expr)
falla <- function(expr) inherits(tryCatch({ callado(expr); NULL }, error = function(e) e), "error")
plantar <- function() {
  s3_memoria_reset(); auth_invalidate_credentials(); lecturas <<- character()
  poner("hd-admin/usuarios.rds", cuentas("mouse", STAFF, "hd-admin"))
  poner("hd-admin/username_index.rds",
        indice(c("mouse", "ana", "eva", "beto", "ana2"), c("hd-admin", "alfa", "alfa", "beta", "beta")))
  poner("alfa/usuarios.rds", cuentas(c("ana", "eva"), CLIENTE, "alfa"))
  poner("beta/usuarios.rds", cuentas(c("beto", "ana2"), CLIENTE, "beta"))
}
activa_en <- function(u, casa) {
  idx <- leer("hd-admin/username_index.rds")
  any(idx$username == u & idx$home_folder == casa & idx$active %in% TRUE)
}
nueva <- function(u, cid = "alfa") { f <- cuentas(u, CLIENTE, cid); f$id <- paste0(cid, "-", u, "-nueva"); f }

# ── A. Alta ──────────────────────────────────────────────────────────────────
plantar()
callado(guardar_cuenta_nueva(callado(auth_load_usuarios("alfa")), nueva("nuevo"), "alfa"))
ok("A1 una alta por guardar_cuenta_nueva(): la cuenta guardada y el nombre activo en el índice con su carpeta",
   "nuevo" %in% leer("alfa/usuarios.rds")$username && activa_en("nuevo", "alfa"))

plantar(); antes <- leer("alfa/usuarios.rds"); n0 <- .mem_escrituras
u <- callado(auth_load_usuarios("alfa"))
ok("A2 una alta por auth_save_usuarios() sin reserva se rechaza...",
   falla(auth_save_usuarios(.hd_admin_agregar(u, nueva("sinreserva")), client_id = "alfa", base = u)))
ok("A2b ...y no se escribe nada", identical(leer("alfa/usuarios.rds"), antes) && .mem_escrituras == n0)

plantar(); n0 <- .mem_escrituras
poner("hd-admin/username_index.rds", rbind(leer("hd-admin/username_index.rds"), indice("otro", "beta")))
u <- callado(auth_load_usuarios("alfa"))
ok("A3 un nombre reservado para OTRA carpeta no sirve de reserva",
   falla(auth_save_usuarios(.hd_admin_agregar(u, nueva("otro")), client_id = "alfa", base = u)) && .mem_escrituras == n0)

plantar(); u <- callado(auth_load_usuarios("alfa"))
poner("hd-admin/username_index.rds", rbind(leer("hd-admin/username_index.rds"), indice("nuevo", "alfa")))
.mem_falla <- "hd-admin/username_index.rds"; n0 <- .mem_escrituras
ok("A4 índice ilegible durante una alta: se detiene sin escribir (nunca «libre»)",
   falla(auth_save_usuarios(.hd_admin_agregar(u, nueva("nuevo")), client_id = "alfa", base = u)) && .mem_escrituras == n0)
.mem_falla <- character()

plantar(); u <- callado(auth_load_usuarios("alfa"))
poner("hd-admin/username_index.rds", rbind(leer("hd-admin/username_index.rds"), indice("viva", "alfa")))
borrada <- nueva("viva"); borrada$deleted <- TRUE
callado(auth_save_usuarios(.hd_admin_agregar(u, borrada), client_id = "alfa", base = u))
u <- callado(auth_load_usuarios("alfa")); u$deleted[u$username == "viva"] <- FALSE
poner("hd-admin/username_index.rds", leer("hd-admin/username_index.rds")[leer("hd-admin/username_index.rds")$username != "viva", ])
ok("A5 revivir una cuenta borrada es una alta: sin reserva, se rechaza",
   falla(auth_save_usuarios(u, client_id = "alfa", base = callado(auth_load_usuarios("alfa")))))

plantar(); u <- callado(auth_load_usuarios("alfa"))
ok("A6 guardar_cuenta_nueva() con un nombre que tiene otra carpeta: usuario_ocupado, nada escrito",
   inherits(tryCatch(callado(guardar_cuenta_nueva(u, nueva("beto"), "alfa")), error = function(e) e), "usuario_ocupado") &&
     identical(leer("alfa/usuarios.rds")$username, c("ana", "eva")))

plantar(); .mem_falla_escritura <- "alfa/usuarios.rds"
r <- tryCatch(callado(guardar_cuenta_nueva(callado(auth_load_usuarios("alfa")), nueva("nuevo"), "alfa")), error = function(e) e)
.mem_falla_escritura <- character()
ok("A7 si el guardado falla, el nombre se devuelve, solo su fila de esta carpeta",
   inherits(r, "error") && !activa_en("nuevo", "alfa") && activa_en("beto", "beta"))

# ── B. Baja ──────────────────────────────────────────────────────────────────
plantar()
poner("hd-admin/username_index.rds", rbind(leer("hd-admin/username_index.rds"), indice("eva", "beta")))   # a stray row elsewhere
u <- callado(auth_load_usuarios("alfa")); u$deleted[u$username == "eva"] <- TRUE; u$activo[u$username == "eva"] <- FALSE
res <- callado(auth_save_usuarios(u, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
ok("B1 una baja deja el nombre inactivo en el índice en la misma llamada", !activa_en("eva", "alfa"))
ok("B2 ...solo su fila de esta carpeta (la de otra carpeta no se toca)", activa_en("eva", "beta"))
ok("B3 ...y el resultado no trae pendientes", isTRUE(res) && is.null(attr(res, "indice_pendiente")))

plantar()
u <- callado(auth_load_usuarios("alfa")); u$deleted[u$username == "eva"] <- TRUE
.mem_falla_escritura <- "hd-admin/username_index.rds"
res <- callado(auth_save_usuarios(u, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
.mem_falla_escritura <- character()
ok("B4 el índice no se puede escribir: la cuenta queda borrada y el resultado lo dice (indice_pendiente)",
   isTRUE(leer("alfa/usuarios.rds")$deleted[leer("alfa/usuarios.rds")$username == "eva"]) &&
     identical(attr(res, "indice_pendiente"), "eva") && activa_en("eva", "alfa"))

plantar()
u <- callado(auth_load_usuarios("alfa"))
callado(auth_save_usuarios(u[u$username != "eva", ], client_id = "alfa"))
ok("B5 una fila que desaparece también es baja", !activa_en("eva", "alfa"))

# ── R. Name change ───────────────────────────────────────────────────────────
plantar(); antes <- leer("alfa/usuarios.rds"); n0 <- .mem_escrituras
u <- callado(auth_load_usuarios("alfa")); u$username[u$username == "eva"] <- "eva2"
poner("hd-admin/username_index.rds", rbind(leer("hd-admin/username_index.rds"), indice("eva2", "alfa")))
ok("R1 un cambio de nombre (misma id, otro usuario) se rechaza aunque el nombre nuevo esté reservado",
   falla(auth_save_usuarios(u, client_id = "alfa")) && identical(leer("alfa/usuarios.rds"), antes) && .mem_escrituras == n0)

# ── D. Deactivation and edits ────────────────────────────────────────────────
plantar(); idx0 <- leer("hd-admin/username_index.rds")
u <- callado(auth_load_usuarios("alfa")); u$activo[u$username == "eva"] <- FALSE
callado(auth_save_usuarios(u, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
ok("D1 desactivar no toca el índice (el nombre sigue siendo suyo)", identical(leer("hd-admin/username_index.rds"), idx0))
plantar(); lecturas <- character()
u <- callado(auth_load_usuarios("alfa")); u$display_name[1] <- "Ana A."; lecturas <- character()
callado(auth_save_usuarios(u, client_id = "alfa", base = u))
ok("D2 una edición ni siquiera lee el índice", !"hd-admin/username_index.rds" %in% lecturas)

# ── W. Direct writers keep the same names ────────────────────────────────────
nombres <- function(cid) sort(leer(paste0(cid, "/usuarios.rds"))$username)
plantar()
crudo <- leer("alfa/usuarios.rds"); crudo$password_hash[2] <- "plano"; poner("alfa/usuarios.rds", crudo)
antes <- nombres("alfa"); callado(.migrate_legacy_passwords(crudo, "alfa"))
ok("W1 la migración de contraseñas no agrega, quita ni cambia nombres",
   identical(nombres("alfa"), antes) && grepl("^c2NyeXB0", leer("alfa/usuarios.rds")$password_hash[2]))
plantar()
crudo <- leer("alfa/usuarios.rds"); crudo$account_code <- NA_character_; crudo$client_id <- NA_character_
poner("alfa/usuarios.rds", crudo); antes <- nombres("alfa")
callado(auth_load_usuarios("alfa"))
ok("W2 los rellenos de account_code y client_id no cambian nombres",
   identical(nombres("alfa"), antes) && !anyNA(leer("alfa/usuarios.rds")$account_code) &&
     all(leer("alfa/usuarios.rds")$client_id == "alfa"))
plantar()
# [CAMBIA] 2026-12-18: ya no se siembra un usuarios.rds vacío (el lector
# estricto lo tomaba por lectura fallida y el cliente no podía tener su
# primera cuenta); sin archivo = sin nombres.
ok("W3 la carpeta de un cliente nuevo nace sin nombres (sin usuarios.rds)", {
  callado(initialize_client_folder("delta"))
  d <- tryCatch(leer("delta/usuarios.rds"), error = function(e) NULL)
  is.null(d) || (is.data.frame(d) && !nrow(d))
})

# ── L. A limit change keeps the name (desactivada_por_limite) ────────────────
# Lowering a client's user limit deletes the accounts over it, but the screen
# promises they keep their data and the limit's rollback brings them back:
# their names stay reserved. Only Usuarios' delete, or a row gone, frees one.
por_limite <- function(u, quien) {
  u$deleted[u$username == quien] <- TRUE; u$activo[u$username == quien] <- FALSE
  u$desactivada_por_limite[u$username == quien] <- TRUE; u
}
plantar(); idx0 <- leer("hd-admin/username_index.rds")
u0 <- callado(auth_load_usuarios("alfa")); u1 <- por_limite(u0, "eva")
res <- callado(auth_save_usuarios(u1, client_id = "alfa", base = u0))
ok("L1 bajar el límite borra la cuenta pero NO libera su nombre (el índice no cambia)",
   isTRUE(res) && isTRUE(leer("alfa/usuarios.rds")$deleted[leer("alfa/usuarios.rds")$username == "eva"]) &&
     identical(leer("hd-admin/username_index.rds"), idx0))
n0 <- .mem_escrituras
res <- tryCatch(callado(auth_save_usuarios(u0, client_id = "alfa", base = u1)), error = function(e) e)
# T179: the account comes back as an alta, so its e-mail fingerprint goes in
# (one more write); its reservation is not written again.
sin_huella <- function(x) x[, setdiff(names(x), "correo_huella"), drop = FALSE]
ok("L2 la reversión del límite devuelve la cuenta: pasa la regla de altas sin reservar de nuevo; el índice solo gana la huella (T179)",
   isTRUE(res) && !isTRUE(leer("alfa/usuarios.rds")$deleted[leer("alfa/usuarios.rds")$username == "eva"]) &&
     identical(sin_huella(leer("hd-admin/username_index.rds")), idx0) && .mem_escrituras == n0 + 2L)
plantar(); u0 <- callado(auth_load_usuarios("alfa")); u1 <- por_limite(u0, "eva")
callado(auth_save_usuarios(u1, client_id = "alfa", base = u0))
u2 <- callado(auth_load_usuarios("alfa")); u2$desactivada_por_limite[u2$username == "eva"] <- FALSE
callado(auth_save_usuarios(u2, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
ok("L3 el borrado de Usuarios sobre una cuenta borrada por límite SÍ libera el nombre", !activa_en("eva", "alfa"))
plantar(); u0 <- callado(auth_load_usuarios("alfa")); u1 <- por_limite(u0, "eva")
callado(auth_save_usuarios(u1, client_id = "alfa", base = u0))
idx <- leer("hd-admin/username_index.rds"); idx$active[idx$username == "eva"] <- FALSE
poner("hd-admin/username_index.rds", idx); n0 <- .mem_escrituras
ok("L4 desborrar una cuenta cuyo nombre ya no está reservado se rechaza (la regla de altas)",
   falla(auth_save_usuarios(u0, client_id = "alfa", base = u1)) && .mem_escrituras == n0)

# ── V. The new column, read and saved (round trip) ───────────────────────────
plantar(); n0 <- .mem_escrituras
u <- callado(auth_load_usuarios("alfa"))
ok("V1 una tabla vieja SIN la columna se lee con desactivada_por_limite = FALSE en cada fila...",
   "desactivada_por_limite" %in% names(u) && identical(u$desactivada_por_limite, c(FALSE, FALSE)))
ok("V1b ...sin reescribir S3", .mem_escrituras == n0 && !"desactivada_por_limite" %in% names(leer("alfa/usuarios.rds")))
callado(auth_save_usuarios(por_limite(u, "eva"), client_id = "alfa", base = u))
v <- callado(auth_load_usuarios("alfa"))
ok("V2 ida y vuelta (leer, guardar, leer): eva TRUE, ana FALSE",
   identical(v$desactivada_por_limite[match(c("ana", "eva"), v$username)], c(FALSE, TRUE)))
crudo <- leer("alfa/usuarios.rds"); crudo$desactivada_por_limite <- NULL; crudo$display_name[crudo$username == "ana"] <- "Ana B."
idx0 <- leer("hd-admin/username_index.rds")
callado(auth_save_usuarios(crudo, client_id = "alfa"))
v <- callado(auth_load_usuarios("alfa"))
ok("V3 un guardado con una tabla SIN la columna no pierde la marca de eva, ni libera su nombre",
   isTRUE(v$desactivada_por_limite[v$username == "eva"]) && identical(v$display_name[v$username == "ana"], "Ana B.") &&
     identical(leer("hd-admin/username_index.rds"), idx0))
b <- callado(auth_load_usuarios("alfa")); s <- b
s$desactivada_por_limite[s$username == "eva"] <- NA; s$display_name[s$username == "eva"] <- "Eva C."
callado(auth_save_usuarios(s, client_id = "alfa", base = b))
v <- callado(auth_load_usuarios("alfa"))
ok("V4 una fila de eva cambiada por quien no conoce la marca (NA) la conserva",
   isTRUE(v$desactivada_por_limite[v$username == "eva"]) && identical(v$display_name[v$username == "eva"], "Eva C.") &&
     activa_en("eva", "alfa"))
ok("V5 la carpeta nueva y la tabla vacía traen la columna",
   "desactivada_por_limite" %in% names(.schema_usuarios_init()) &&
     { s3_memoria_reset(); "desactivada_por_limite" %in% names(callado(auth_load_usuarios("nadie"))) })

# ── P. Callers ───────────────────────────────────────────────────────────────
tm <- readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8")
ok("P5 bajar el límite marca desactivada_por_limite = TRUE; el borrado de Usuarios la pone FALSE",
   any(grepl("usuarios_new$desactivada_por_limite[to_deact_idx] <- TRUE", tm, fixed = TRUE)) &&
     any(grepl('all_u[row_idx, "desactivada_por_limite"] <- FALSE', tm, fixed = TRUE)))
ok("P1 Usuarios ▸ baja ya no llama a unregister_username() aparte",
   !any(grepl("unregister_username(target_user)", tm, fixed = TRUE)))
i_attr <- grep('if (length(attr(saved, "indice_pendiente")))', tm, fixed = TRUE)
ok("P2 ...y el aviso de la T74 sale de la marca indice_pendiente",
   length(i_attr) == 1L && grepl('showNotification(tr("comun.error_guardar"), type = "warning"', tm[i_attr + 1L], fixed = TRUE))
script_registra <- function(path, nombre) {
  s <- readLines(path, warn = FALSE, encoding = "UTF-8")
  w <- which(startsWith(s, 's3_write_as("hd-admin"'))
  r <- which(startsWith(s, sprintf('register_username("%s", "hd-admin"', nombre)))
  length(w) == 1L && length(r) == 1L && r > w
}
ok("P3 add_bunny.R registra el nombre después de escribir", script_registra("scripts/add_bunny.R", "bunny"))
ok("P4 recover_mouse.R registra el nombre después de escribir", script_registra("scripts/recover_mouse.R", "mouse"))

s3_memoria_restaurar()
cat(sprintf("\nT166b índice en la misma operación: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
