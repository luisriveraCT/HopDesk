# =============================================================================
# tests/test_auth_lectura_estricta.R
# auth_load_usuarios() returned an EMPTY table whenever reading
# <cid>/usuarios.rds failed. Callers took that for "this client has no users"
# and saved it plus their change: accepting an invitation left the client
# with the invitee as its only account; creating a user or lowering the user
# limit did the same (found 2026-11-01, CM07/CM08).
#   - auth_load_usuarios(): retries, then stop()s on a failed read or an
#     empty read of an object that exists; an empty table only for a client
#     with no file yet.
#   - auth_save_usuarios(): refuses an empty table, or one keeping fewer than
#     half of the accounts active in S3, unless alta_inicial = TRUE.
#   - the three write paths (invitation, create user, user limit) stop and
#     warn when the read fails.
#
# S3 is an in-memory store: aws.s3's s3readRDS / s3saveRDS / object_exists
# are swapped for this test only and ALWAYS restored (on.exit).
#
# Run from project root:  Rscript tests/test_auth_lectura_estricta.R
# =============================================================================
cat("=== test_auth_lectura_estricta ===\n\n")
`%||%` <- function(a, b) if (is.null(a)) b else a

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── In-memory S3, swapped in and always restored ──────────────────────────────
store <- new.env(); writes <- 0L; failing <- FALSE
fake_read   <- function(object, bucket, ...) {
  if (failing) stop("simulated S3 timeout")
  if (!exists(object, envir = store, inherits = FALSE)) stop("NoSuchKey")
  get(object, envir = store)
}
fake_save   <- function(x, object, bucket, ...) { writes <<- writes + 1L; assign(object, x, envir = store); invisible(TRUE) }
fake_exists <- function(object, bucket, ...) {   # as aws.s3's HEAD: the status in a message
  if (exists(object, envir = store, inherits = FALSE)) return(TRUE)
  message("Client error: (404) Not Found"); FALSE
}
ns <- asNamespace("aws.s3")
orig <- list(s3readRDS = get("s3readRDS", ns), s3saveRDS = get("s3saveRDS", ns),
             object_exists = get("object_exists", ns))
restore <- function() for (nm in names(orig)) utils::assignInNamespace(nm, orig[[nm]], "aws.s3")
on.exit(restore(), add = TRUE)
utils::assignInNamespace("s3readRDS", fake_read, "aws.s3")
utils::assignInNamespace("s3saveRDS", fake_save, "aws.s3")
utils::assignInNamespace("object_exists", fake_exists, "aws.s3")

# ── The real functions (no app) ───────────────────────────────────────────────
source("R/tier_registry.R")   # niveles_unico_vivo(), for the last-live-account lock
for (e in parse("R/persistence.R", keep.source = FALSE))   # .usuarios_existe() asks it
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "s3_objeto_existe"))
    eval(e, globalenv())
env <- new.env()
for (e in parse("R/auth.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("auth_load_usuarios", "auth_save_usuarios",
                                  ".usuarios_leer_estricto", ".usuarios_existe",
                                  "usuarios_vivos_nivel", "usuarios_niveles_perdidos", "usuarios_promovidos_a_staff",
                                  # T166b: the save's index rule (alta reserved, baja given back, no rename)
                                  "usuarios_cambios_nombre", "usuarios_altas_en_indice",
                                  "usuarios_conservar_limite", ".usuarios_vacio_legitimo"))
    eval(e, env)
env$`%||%` <- `%||%`
env$.s3_bucket <- function() "fake-bucket"
env$auth_invalidate_credentials <- function(client_id = NULL) invisible(NULL)   # T166b: the app passes the folder
# T166b: a deleted account's name is given back in hd-admin's index in the same
# call; the index is not this test's subject (test_t166b_indice_misma_operacion.R),
# so the stand-in records the call and writes nothing (writes stays the table's).
bajas_indice <- character()
env$unregister_username <- function(username, home_folder = NULL) { bajas_indice <<- c(bajas_indice, username); invisible(TRUE) }
env$.migrate_legacy_passwords <- function(raw, cid) raw   # password hashing is not under test
# The hd-admin index: acme's live accounts are active there (the T166b rule).
# idx_extra: names a case reserves; failing_idx: a failed index read.
idx_extra <- data.frame(username = character(), home_folder = character(), active = logical())
failing_idx <- FALSE
env$modificar_indice_huellas <- function(...) invisible(TRUE)   # T179 fingerprints: not under test
env$.read_username_index <- function() {
  if (failing_idx) stop("simulated index read failure")
  rbind(data.frame(username = c("ana", "beto", "caro"), home_folder = "acme", active = TRUE,
                   stringsAsFactors = FALSE), idx_extra)
}

usuarios <- data.frame(
  id = paste0("u", 1:4), account_code = sprintf("U%04d", 1:4),
  username = c("ana", "beto", "caro", "dani"), password_hash = "x", display_name = "",
  tier = "admin", client_id = "acme", permisos = "{}", group_ids = "[]", allowed_clients = "[]",
  email = NA_character_, requires_password_change = FALSE, activo = c(TRUE, TRUE, TRUE, FALSE),
  created_at = "", last_login = NA_character_, deleted = FALSE, deleted_at = NA_character_,
  stringsAsFactors = FALSE)
reset <- function() { rm(list = ls(store), envir = store); assign("acme/usuarios.rds", usuarios, envir = store)
                      writes <<- 0L; failing <<- FALSE }

# 1. Reading
reset(); failing <- TRUE
r <- tryCatch(env$auth_load_usuarios("acme"), error = function(e) e)
ok("a failed read stop()s instead of returning an empty table", inherits(r, "error"))

reset()
ok("a good read returns the 4 accounts", nrow(env$auth_load_usuarios("acme")) == 4L)
ok("a client with no file yet gets an empty table (not an error)",
   is.data.frame(r2 <- env$auth_load_usuarios("nuevo")) && nrow(r2) == 0L)

reset(); assign("acme/usuarios.rds", usuarios[0, ], envir = store)
ok("an EMPTY read of a file that exists stop()s (acme's accounts are in the index)",
   inherits(tryCatch(env$auth_load_usuarios("acme"), error = function(e) e), "error"))
ok("... and saving on it, with only a new account, is refused: nothing written",
   inherits(tryCatch(env$auth_save_usuarios(transform(usuarios[1, ], username = "zoe"), "acme"),
                     error = function(e) e), "error") && writes == 0L)
# 2026-12-18: initialize_client_folder() seeded an EMPTY usuarios.rds, so a
# new client (no account in the index) could never get its first user.
reset(); assign("nuevo/usuarios.rds", usuarios[0, ], envir = store)
ok("an EMPTY seed of a client with no indexed account reads as no users",
   is.data.frame(r3 <- env$auth_load_usuarios("nuevo")) && nrow(r3) == 0L)
idx_extra <- data.frame(username = "zoe", home_folder = "nuevo", active = TRUE, stringsAsFactors = FALSE)
primera <- transform(usuarios[1, ], username = "zoe", client_id = "nuevo")
ok("... and its first account (reserved in the index) saves over the seed",
   isTRUE(env$auth_save_usuarios(primera, "nuevo")) && writes == 1L &&
     identical(get("nuevo/usuarios.rds", envir = store)$username, "zoe"))
idx_extra <- idx_extra[0, ]
assign("nuevo/usuarios.rds", usuarios[0, ], envir = store); failing_idx <- TRUE
ok("an EMPTY seed whose index cannot be read stop()s (fail closed)",
   inherits(tryCatch(env$auth_load_usuarios("nuevo"), error = function(e) e), "error"))
failing_idx <- FALSE

# 2. The invitation's shape: read, then save the table plus the new account
invitacion <- function() {
  u <- tryCatch(env$auth_load_usuarios("acme"), error = function(e) NULL)
  if (is.null(u)) return("aviso")
  nuevo <- u[1, ]; nuevo$username <- "invitado"; nuevo$id <- "u9"
  env$auth_save_usuarios(rbind(u, nuevo), client_id = "acme"); "guardado"
}
reset(); failing <- TRUE
res <- tryCatch(invitacion(), error = function(e) "error")
failing <- FALSE
ok("invitation with a failed read: nothing is written", writes == 0L)
ok("... and the 4 accounts are still there", nrow(get("acme/usuarios.rds", envir = store)) == 4L)

# 3. The save's safety net
reset()
ok("saving an empty table is refused",
   inherits(tryCatch(env$auth_save_usuarios(usuarios[0, ], "acme"), error = function(e) e), "error") && writes == 0L)
reset()
ok("saving a table that keeps 1 of 3 active accounts is refused",
   inherits(tryCatch(env$auth_save_usuarios(usuarios[c(1, 4), ], "acme"), error = function(e) e), "error") && writes == 0L)
reset(); desact <- usuarios; desact$activo[2:3] <- FALSE; desact$deleted[2:3] <- TRUE
ok("deactivating accounts (rows kept) is allowed", isTRUE(env$auth_save_usuarios(desact, "acme")) && writes == 1L)
reset()
ok("adding one account is allowed", isTRUE(env$auth_save_usuarios(rbind(usuarios, usuarios[1, ]), "acme")) && writes == 1L)
reset()
ok("alta_inicial = TRUE lets an empty table through on purpose",
   isTRUE(tryCatch(env$auth_save_usuarios(usuarios[0, ], "acme", alta_inicial = TRUE), error = function(e) FALSE)))

# 4. The three write paths in the app
app   <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
tiers <- paste(readLines("R/tiers_module.R", warn = FALSE), collapse = "\n")
# T31: activar_invitacion() reads strictly before saving (a failed read
# stop()s; tests/test_t31_activacion.R checks nothing is written) and the
# page catches that error with its generic message.
cuentas <- paste(readLines("R/usuarios_cuentas.R", warn = FALSE), collapse = "\n")
ok("invitation: the read is caught and returns before saving",
   grepl("usuarios <- auth_load_usuarios(client_id = cid)", cuentas, fixed = TRUE) &&
     grepl("}, error = invite_reintentar)", app, fixed = TRUE) &&
     grepl("res <- activar_invitacion(invite,", app, fixed = TRUE))
ok("invitation: the invitee only sees the generic message, no internal detail",
   !grepl('paste("Error:", e$message)', app, fixed = TRUE) && grepl('tr("comun.reintentar")', app, fixed = TRUE))
ok("create user: all_usuarios_rv() cancels its consumers when the read fails",
   grepl("req(!is.null(u))", tiers, fixed = TRUE))
ok("user limit: the read is caught and stops with a notice",
   grepl("auth_load_usuarios(client_id = cid), error = function(e) NULL)", tiers, fixed = TRUE) &&
     # avisos-integrador: the notice's text lives in the dictionary, under this key
     grepl('tr("niveles.clientes.aviso.error_leer_usuarios")', tiers, fixed = TRUE))

restore()
ok("aws.s3 is restored", identical(get("s3readRDS", ns), orig$s3readRDS) &&
     identical(get("s3saveRDS", ns), orig$s3saveRDS))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
