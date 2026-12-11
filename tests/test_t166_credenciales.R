# =============================================================================
# tests/test_t166_credenciales.R
# T166a (Coordinador, 2026-12-11).
#   A. Rule 16 in the user-name net. The credential load tells "failed" from
#      "absent": a folder whose read fails, or a registry that cannot be read,
#      marks the table attr "completa" = FALSE. Only a 404 S3 confirms is
#      "absent" (and a table with 0 rows -- a client created but not yet
#      activated -- is complete); a 403, a network error or a 5xx is a failure. Then
#      .usuarios_en_credenciales() stop()s with class usuario_no_comprobado
#      and nothing is reserved or saved: "could not check the name, try
#      again" on the activation page and in Usuarios.
#   C. The emergency scripts (add_bunny.R, recover_mouse.R) stop before they
#      write when another folder holds the name in the index.
#
# S3 is an in-memory store: aws.s3's s3readRDS is swapped for this test only
# and ALWAYS restored (on.exit).
#
# Run from project root:  Rscript --vanilla tests/test_t166_credenciales.R
# =============================================================================
cat("=== test_t166_credenciales ===\n\n")
`%||%` <- function(a, b) if (is.null(a)) b else a

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── In-memory S3, swapped in and always restored ──────────────────────────────
store <- new.env(); falla <- list()   # key -> the error S3 answers for it
fake_read <- function(object, bucket, ...) {
  if (object %in% names(falla)) stop(falla[[object]])
  if (!exists(object, envir = store, inherits = FALSE)) stop("NoSuchKey: ", object)
  get(object, envir = store)
}
ns <- asNamespace("aws.s3")
orig <- list(s3readRDS = get("s3readRDS", ns))
restore <- function() for (nm in names(orig)) utils::assignInNamespace(nm, orig[[nm]], "aws.s3")
on.exit(restore(), add = TRUE)
utils::assignInNamespace("s3readRDS", fake_read, "aws.s3")
cid_antes <- Sys.getenv("CLIENT_ID")
on.exit(Sys.setenv(CLIENT_ID = cid_antes), add = TRUE)
Sys.setenv(CLIENT_ID = "hd-admin")

# ── The real functions (no app) ───────────────────────────────────────────────
source("R/tier_registry.R")
env <- new.env()
for (e in parse("R/auth.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c(".cred_leer", ".load_or_init_credentials", ".normalize_credentials",
                                  "auth_get_credentials", "auth_invalidate_credentials",
                                  ".auth_credentials", ".auth_credentials_at", ".AUTH_CREDENTIALS_TTL",
                                  "nombre_libre_para_hd_admin"))
    eval(e, env)
sys.source("R/usuarios_cuentas.R", envir = env)
env$`%||%` <- `%||%`
env$.s3_bucket <- function() "fake-bucket"
env$S3_KEYS <- list(usuarios = "usuarios.rds")
env$.migrate_legacy_passwords <- function(raw, cid) raw   # password hashing is not under test
env$tr <- function(k, ...) k
escrituras <- character()
env$modificar_hd_admin <- function(key, ...) { escrituras <<- c(escrituras, key); invisible(NULL) }
env$auth_save_usuarios <- function(df, client_id = NULL, ...) {
  escrituras <<- c(escrituras, paste0(client_id, "/usuarios.rds")); invisible(TRUE) }
env$unregister_username <- function(u) invisible(TRUE)

STAFF <- niveles_staff()[1]; CLIENTE <- niveles_cliente()[1]
cuentas <- function(users, tier, cid) data.frame(
  username = users, password_hash = "x", display_name = users, tier = tier, client_id = cid,
  deleted = FALSE, stringsAsFactors = FALSE)
plantar <- function() {
  rm(list = ls(store), envir = store); falla <<- list(); escrituras <<- character()
  assign("hd-admin/usuarios.rds", cuentas("mouse", STAFF, "hd-admin"), envir = store)
  assign("hd-admin/client_registry.rds",
         data.frame(client_id = c("alfa", "beta", "nuevo", "sinarchivo", "viejo"),
                    status = c("active", "active", "active", "active", "archived"),
                    stringsAsFactors = FALSE), envir = store)
  assign("alfa/usuarios.rds", cuentas(c("ana", "dev"), CLIENTE, "alfa"), envir = store)
  assign("beta/usuarios.rds", cuentas("beto", CLIENTE, "beta"), envir = store)
  assign("nuevo/usuarios.rds", cuentas("x", CLIENTE, "nuevo")[0, ], envir = store)  # created, not activated: 0 rows
  env$auth_invalidate_credentials()
}
cargar <- function() suppressMessages(env$.load_or_init_credentials())
no_comprobado <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "usuario_no_comprobado")

# ── A. The load tells "failed" from "absent" ─────────────────────────────────
plantar()
cr <- cargar()
ok("A1 todo leído: completa, con las cuentas de hd-admin y de cada cliente activo; un cliente con 0 filas o sin archivo no la vuelve incompleta",
   identical(attr(cr, "completa"), TRUE) && setequal(cr$user, c("mouse", "ana", "dev", "beto")))

plantar(); falla <- list("beta/usuarios.rds" = "Forbidden (HTTP 403).")
cr <- cargar()
ok("A2 un 403 en una carpeta: incompleta, y las demás siguen entrando",
   identical(attr(cr, "completa"), FALSE) && setequal(cr$user, c("mouse", "ana", "dev")))
plantar(); falla <- list("beta/usuarios.rds" = "Timeout was reached: [s3.amazonaws.com] Connection timed out")
ok("A2c un error de red en una carpeta: incompleta", identical(attr(cargar(), "completa"), FALSE))
plantar(); falla <- list("beta/usuarios.rds" = "Service Unavailable (HTTP 503).")
ok("A2d un 5xx en una carpeta: incompleta", identical(attr(cargar(), "completa"), FALSE))
plantar(); falla <- list("beta/usuarios.rds" = "Not Found (HTTP 404).")
cr <- cargar()
ok("A2e un 404 que S3 confirma: completa, esa carpeta sin cuentas",
   identical(attr(cr, "completa"), TRUE) && setequal(cr$user, c("mouse", "ana", "dev")))
plantar(); falla <- list("beta/usuarios.rds" = "Timeout was reached")
c1 <- suppressMessages(env$auth_get_credentials()); c2 <- suppressMessages(env$auth_get_credentials())
ok("A2b la marca viaja por la caché de 60 s", identical(attr(c1, "completa"), FALSE) && identical(attr(c2, "completa"), FALSE))

plantar(); falla <- list("hd-admin/client_registry.rds" = "Timeout was reached")
cr <- cargar()
ok("A3 no se puede leer el registro: incompleta (no es «sin clientes»)",
   identical(attr(cr, "completa"), FALSE) && setequal(cr$user, "mouse"))

plantar()
ok("A4 la red con la carga completa da los nombres cargados",
   setequal(suppressMessages(env$.usuarios_en_credenciales()), c("mouse", "ana", "dev", "beto")))
plantar(); falla <- list("beta/usuarios.rds" = "Forbidden (HTTP 403).")
ok("A4b la red con la carga incompleta se niega con usuario_no_comprobado",
   no_comprobado(suppressMessages(env$.usuarios_en_credenciales())))

plantar(); falla <- list("beta/usuarios.rds" = "Forbidden (HTTP 403).")
fila <- data.frame(username = "beto", account_code = "U0009", stringsAsFactors = FALSE)
r <- tryCatch(suppressMessages(env$guardar_cuenta_nueva(cuentas("ana", CLIENTE, "alfa"), fila, "alfa",
                                                        ocupados = env$.usuarios_en_credenciales())),
              error = function(e) e)
ok("A5 reservar con la red incompleta: usuario_no_comprobado, sin tocar el índice ni la tabla",
   inherits(r, "usuario_no_comprobado") && !length(escrituras))

plantar(); falla <- list("beta/usuarios.rds" = "Forbidden (HTTP 403).")
devueltas <- 0L
env$.tomar_invitacion   <- function(token) TRUE
env$.devolver_invitacion <- function(token) { devueltas <<- devueltas + 1L; invisible(NULL) }
env$auth_load_usuarios  <- function(client_id = NULL) cuentas("ana", CLIENTE, "alfa")
env$.next_account_code  <- function(u) "U0009"
env$hash_password       <- function(p) "h"
invite <- list(client_id = "alfa", tier = CLIENTE, email = "x@y.mx", token = "t1")
campos <- list(nombre = "Beto B", puesto = "Analista", usuario = "beto", contrasena = "clave-123!", confirmar = "clave-123!")
r <- tryCatch(suppressMessages(env$activar_invitacion(invite, campos)), error = function(e) e)
ok("A6 la activación con la red incompleta: «no se pudo comprobar», invitación devuelta, nada guardado",
   is.list(r) && isFALSE(r$ok) && identical(r$errores$usuario, "cuentas.error.usuario_no_comprobado") &&
     devueltas == 1L && !length(escrituras))

tm <- readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8")
i_h <- grep('usuario_no_comprobado = function(e) "no_comprobado"', tm, fixed = TRUE)
i_n <- grep('showNotification(tr("cuentas.error.usuario_no_comprobado")', tm, fixed = TRUE)
ok("A7 Usuarios («Nueva cuenta») avisa «no se pudo comprobar» y no guarda",
   length(i_h) == 1L && length(i_n) == 1L && i_n > i_h && i_n - i_h < 12L)

# ── C. The emergency scripts never take a name another folder holds ──────────
indice <- function(...) data.frame(..., stringsAsFactors = FALSE)
ok("C1 nombre_libre_para_hd_admin: otra carpeta lo tiene -> se detiene; su fila de hd-admin o una inactiva -> sigue; índice ilegible -> se detiene",
   inherits(tryCatch(env$nombre_libre_para_hd_admin("Bunny", function() indice(username = "bunny", home_folder = "alfa", active = TRUE)),
                     error = function(e) e), "error") &&
     isTRUE(env$nombre_libre_para_hd_admin("mouse", function() indice(username = "mouse", home_folder = "hd-admin", active = TRUE))) &&
     isTRUE(env$nombre_libre_para_hd_admin("bunny", function() indice(username = "bunny", home_folder = "alfa", active = FALSE))) &&
     inherits(tryCatch(env$nombre_libre_para_hd_admin("bunny", function() stop("timeout")), error = function(e) e), "error"))

script_revisa <- function(path, nombre) {
  s <- readLines(path, warn = FALSE, encoding = "UTF-8")
  i <- which(startsWith(s, sprintf('nombre_libre_para_hd_admin("%s")', nombre)))
  w <- which(startsWith(s, 's3_write_as("hd-admin"'))
  length(i) == 1L && length(w) == 1L && i < w
}
ok("C2 add_bunny.R revisa el índice antes de escribir", script_revisa("scripts/add_bunny.R", "bunny"))
ok("C3 recover_mouse.R revisa el índice antes de escribir", script_revisa("scripts/recover_mouse.R", "mouse"))

cat(sprintf("\nT166 credenciales: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
