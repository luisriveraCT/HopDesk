# =============================================================================
# tests/test_iso_huellas_reset.R
# The e-mail fingerprint in password_resets.rds (correo_hash) only serves
# .reset_limite()'s last hour. reset_solicitar() clears it on every row more
# than an hour old (or without creado), so the plain sha256 rows written
# before T133 go away with the next request, and new ones are not kept.
#   A  an old plain-sha256 row is NA after a new request; no row is removed
#   B  a row 30 min old keeps its fingerprint; the new rows carry correo_huella()
#   C  the per-e-mail limit (3 per hour) is unchanged
#   D  a row without creado is cleared too; the token rows keep token_hash
#   E  the row exactly at now - 3600 s keeps it, one second older does not;
#      the "limitada" path (early return) clears too
# S3 is tests/helpers/s3_memoria.R (no network).
# Run from project root:  Rscript tests/test_iso_huellas_reset.R
# =============================================================================
cat("=== test_iso_huellas_reset ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages(library(shinymanager))

source("tests/helpers/s3_memoria.R")
suppressMessages(source("R/i18n.R"))
source("R/tier_registry.R")
sys.source("R/auth.R", envir = globalenv())
sys.source("R/usuarios_cuentas.R", envir = globalenv())
source("R/tema_registro.R")
suppressMessages(source("R/email_service.R"))
source("R/auth_reset.R")
suppressMessages(source("R/secrets_encryption.R"))
# A test key of this process only (never a real one).
Sys.setenv(HOPDESK_SECRETS_KEY = openssl::base64_encode(openssl::rand_bytes(32)), CLIENT_ID = "hd-admin")
.migrate_legacy_passwords <- function(raw, cid) raw
log_action <- function(...) invisible(NULL)
avisos_agregar <- function(client_id, aviso, por = "sistema") "id"
send_email <- function(to, subject, html, queue_on_fail = TRUE) TRUE

CLI <- niveles_cliente()[1]
H <- hash_password("Vieja#2026")
BASE <- "https://hopdesk.app"
T0 <- as.POSIXct("2026-12-18 10:00:00", tz = "UTC")
K_R <- "hd-admin/password_resets.rds"
poner <- function(key, valor) assign(key, valor, envir = .mem)
leer  <- function(key) get(key, envir = .mem)
sha_plano <- function(x) as.character(openssl::sha256(enc2utf8(x)))
fila <- function(id, tipo, correo_hash, creado, token_hash = NA_character_) data.frame(
  id = id, tipo = tipo, token_hash = token_hash, cuenta_id = NA_character_, client_id = NA_character_,
  username = NA_character_, correo_hash = correo_hash, creado = creado, expira = NA_character_,
  usado = NA_character_, estado = if (tipo == "token") "usado" else "registrada", stringsAsFactors = FALSE)

plantar <- function(resets) {
  s3_memoria_reset()
  .emergency_lock_cache$data <- NULL; .emergency_lock_cache$ts <- NULL
  .reset_invalidos$t <- NULL
  poner("hd-admin/client_registry.rds",
        .hd_admin_agregar(.schema_client_registry()[0, , drop = FALSE],
                          data.frame(client_id = "c0001", display_name = "c0001", status = "active", stringsAsFactors = FALSE)))
  poner("c0001/usuarios.rds", data.frame(
    id = "id_u1", account_code = "U0001", username = "u1", password_hash = H, display_name = "u1",
    tier = CLI, client_id = "c0001", permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = "u1@x.mx",
    requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
    deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE))
  poner("hd-admin/usuarios.rds", .schema_password_resets()[0, 0])
  poner("hd-admin/emergency_lock.rds", data.frame(username = character(), stringsAsFactors = FALSE))
  poner(K_R, resets)
  poner("hd-admin/username_index.rds", data.frame(
    username = "u1", home_folder = "c0001", account_code = "U0001", created_at = "2026-12-13", active = TRUE,
    correo_huella = indice_huella_correo("u1@x.mx"), stringsAsFactors = FALSE))
}
pedir <- function(correo, ahora = T0)
  suppressMessages(reset_solicitar(correo, ahora = ahora, base_url = BASE))

# ── A/B/D ─────────────────────────────────────────────────────────────────────
viejas <- rbind(
  fila("v1", "solicitud", sha_plano("nadie@x.mx"), "2026-11-20T15:00:00Z"),
  fila("v2", "token", sha_plano("u1@x.mx"), "2026-11-20T15:00:00Z", token_hash = strrep("a", 64)),
  fila("r1", "solicitud", correo_huella("otro@x.mx"), .reset_iso(T0 - 1800)),
  fila("x1", "solicitud", correo_huella("sin@x.mx"), NA_character_))
plantar(viejas)
r <- pedir("u1@x.mx")
df <- leer(K_R)
ok("A0 la solicitud se manda", identical(r$motivo, "enviado"))
ok("A1 la fila vieja con sha256 sin sal queda en NA", is.na(df$correo_hash[df$id == "v1"]))
ok("A2 la fila vieja de token también queda en NA", is.na(df$correo_hash[df$id == "v2"]))
ok("A3 no se quita ninguna fila (4 viejas + solicitud + token)",
   all(c("v1", "v2", "r1", "x1") %in% df$id) && nrow(df) == 6L)
ok("A4 ninguna huella sha256 sin sal queda en la tabla",
   !any(df$correo_hash %in% c(sha_plano("nadie@x.mx"), sha_plano("u1@x.mx"))))
ok("B1 la fila de hace 30 min conserva su huella",
   identical(df$correo_hash[df$id == "r1"], correo_huella("otro@x.mx")))
nuevas <- df[!df$id %in% viejas$id, , drop = FALSE]
ok("B2 las filas nuevas llevan correo_huella() (HMAC)",
   nrow(nuevas) == 2L && all(nuevas$correo_hash == correo_huella("u1@x.mx")))
ok("D1 una fila sin creado también queda en NA", is.na(df$correo_hash[df$id == "x1"]))
ok("D2 la fila de token conserva su token_hash y su estado",
   identical(df$token_hash[df$id == "v2"], strrep("a", 64)) && identical(df$estado[df$id == "v2"], "usado"))

# ── C. The per-e-mail limit, unchanged ────────────────────────────────────────
plantar(.schema_password_resets())
m <- vapply(0:3, function(i) pedir("nadie@x.mx", ahora = T0 + i * 600)$motivo, character(1))
ok("C1 la 4.ª solicitud del mismo correo en 1 h se limita", identical(m, c(rep("sin_cuenta", 3), "limite_correo")))
df <- leer(K_R)
ok("C2 las 4 solicitudes de la última hora conservan su huella", sum(!is.na(df$correo_hash)) == 4L)

# ── E. The boundary, and the "limitada" path ─────────────────────────────────
plantar(rbind(
  fila("f0", "solicitud", correo_huella("frontera@x.mx"), .reset_iso(T0 - 3600)),
  fila("f1", "solicitud", correo_huella("frontera@x.mx"), .reset_iso(T0 - 3601)),
  fila("v1", "solicitud", sha_plano("nadie@x.mx"), "2026-11-20T15:00:00Z"),
  fila("l1", "solicitud", correo_huella("lim@x.mx"), .reset_iso(T0 - 600)),
  fila("l2", "solicitud", correo_huella("lim@x.mx"), .reset_iso(T0 - 300)),
  fila("l3", "solicitud", correo_huella("lim@x.mx"), .reset_iso(T0 - 60))))
r <- pedir("lim@x.mx")
df <- leer(K_R)
ok("E1 3 solicitudes recientes del mismo correo: la 4.ª se limita", identical(r$motivo, "limite_correo"))
ok("E2 la fila justo en la frontera (ahora − 3600 s) conserva su huella",
   identical(df$correo_hash[df$id == "f0"], correo_huella("frontera@x.mx")))
ok("E3 la fila de 1 s más allá de la frontera queda en NA", is.na(df$correo_hash[df$id == "f1"]))
ok("E4 en el camino «limitada» también se vacía la fila vieja", is.na(df$correo_hash[df$id == "v1"]))
ok("E5 la solicitud limitada queda registrada con su huella",
   sum(df$estado %in% "limitada" & df$correo_hash %in% correo_huella("lim@x.mx")) == 1L && nrow(df) == 7L)

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
