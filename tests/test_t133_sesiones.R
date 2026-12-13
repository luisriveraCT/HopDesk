# =============================================================================
# tests/test_t133_sesiones.R
# T133: account security.
#   A  sesion_vieja() (pure): a session is old only when the password changed
#      strictly after its login, both in ISO UTC; NA or a tie never.
#   B  sesion_debe_cerrarse(): the account's row in the credentials cache
#      (user + its own folder), with password_changed_at.
#   C  .normalize_credentials() carries password_changed_at; the login puts
#      login_at in user_info (auth_check_credentials()).
#   D  shinymanager's real token registry (.tok, R6): its private fields are
#      the ones .tok_renovar_login() reaches (pinned to the installed
#      version); two sessions of one account: the one that changed its own
#      password renews and stays, the other is old and closes.
#   E  the e-mail fingerprint: HMAC with a third subkey of
#      HOPDESK_SECRETS_KEY -- not the plain sha256, different with another
#      key; without the key reset_solicitar() sends nothing ("sin_secreto");
#      the token keeps sha256.
#   F  app.R's observer and the two renewals are wired (text): the logout
#      path of "Salir", the flag (never once + req), the log with both client
#      ids, the renewal only after the save.
# Run from project root:  Rscript --vanilla tests/test_t133_sesiones.R
# =============================================================================
cat("=== test_t133_sesiones ===\n\n")
suppressPackageStartupMessages({ library(shinymanager) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
suppressMessages(source("R/i18n.R"))
source("R/tier_registry.R")
for (e in parse("R/auth.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("sesion_vieja", "sesion_debe_cerrarse", ".tok_renovar_login", ".normalize_credentials",
                                  "auth_check_credentials", "hash_password", "verify_password"))
    eval(e, globalenv())
suppressMessages(source("R/secrets_encryption.R"))

cat("== A. sesion_vieja ==\n")
ok("A1 cambio después del login: vieja", sesion_vieja("2026-12-02T10:00:00Z", "2026-12-02T10:00:01Z"))
ok("A2 cambio antes del login: no", !sesion_vieja("2026-12-02T10:00:01Z", "2026-12-02T10:00:00Z"))
ok("A3 empate (la sesión que cambió y renovó): no", !sesion_vieja("2026-12-02T10:00:00Z", "2026-12-02T10:00:00Z"))
ok("A4 NA, vacío, NULL o ilegible en cualquiera de los dos: no",
   !sesion_vieja(NA, "2026-12-02T10:00:00Z") && !sesion_vieja("2026-12-02T10:00:00Z", NA) &&
     !sesion_vieja(NULL, "2026-12-02T10:00:00Z") && !sesion_vieja("", "2026-12-02T10:00:00Z") &&
     !sesion_vieja("ayer", "2026-12-02T10:00:00Z"))
ok("A5 siempre en UTC (un TZ local no mueve nada)", {
  viejo <- Sys.getenv("TZ"); Sys.setenv(TZ = "Asia/Tokyo"); on.exit(Sys.setenv(TZ = viejo))
  sesion_vieja("2026-12-02T23:30:00Z", "2026-12-03T00:10:00Z") && !sesion_vieja("2026-12-03T00:10:00Z", "2026-12-02T23:30:00Z")
})

cat("== B. sesion_debe_cerrarse ==\n")
CREDS <- data.frame(user = c("ana", "ana", "beto"), client_id = c("acme", "beta", "acme"),
                    password_changed_at = c("2026-12-02T10:05:00Z", NA, NA), stringsAsFactors = FALSE)
ok("B1 su fila (usuario + su carpeta) con cambio posterior: cerrar", sesion_debe_cerrarse("Ana", "acme", "2026-12-02T10:00:00Z", CREDS))
ok("B2 la misma persona en otra carpeta (sin cambio): no", !sesion_debe_cerrarse("ana", "beta", "2026-12-02T10:00:00Z", CREDS))
ok("B3 sin fila, sin columna, sin credenciales o sin usuario: no",
   !sesion_debe_cerrarse("caro", "acme", "2026-12-02T10:00:00Z", CREDS) &&
     !sesion_debe_cerrarse("ana", "acme", "2026-12-02T10:00:00Z", CREDS[, c("user", "client_id")]) &&
     !sesion_debe_cerrarse("ana", "acme", "2026-12-02T10:00:00Z", NULL) &&
     !sesion_debe_cerrarse(NULL, "acme", "2026-12-02T10:00:00Z", CREDS))
ok("B4 dos filas iguales (dato raro): no se adivina", !sesion_debe_cerrarse("ana", "acme", "2026-12-02T10:00:00Z", rbind(CREDS[1, ], CREDS[1, ])))

cat("== C. credenciales y login ==\n")
raw <- data.frame(username = c("Ana", "beto"), password_hash = c(hash_password("Clave#2026x"), hash_password("Otra#2026xx")),
                  display_name = c("Ana", "Beto"), tier = nivel_ti(), client_id = "acme",
                  password_changed_at = c("2026-12-01T09:00:00Z", NA), stringsAsFactors = FALSE)
cr <- .normalize_credentials(raw, "acme")
ok("C1 el caché de credenciales trae password_changed_at", identical(cr$password_changed_at, c("2026-12-01T09:00:00Z", NA)))
ok("C2 ...y una cuenta vieja sin la columna da NA, no truena",
   all(is.na(.normalize_credentials(raw[, setdiff(names(raw), "password_changed_at")], "acme")$password_changed_at)))
auth_get_credentials <- function() cr
read_emergency_lock <- function() data.frame(username = character())
antes <- format(Sys.time() - 1, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
r <- auth_check_credentials()("ana", "Clave#2026x")
ok("C3 al entrar, user_info lleva login_at (ISO UTC, ahora)", isTRUE(r$result) && grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$", r$user_info$login_at) &&
     r$user_info$login_at >= antes)
r2 <- auth_check_credentials()("ana", "mal")
ok("C4 una contraseña equivocada no lleva login_at", !isTRUE(r2$result) && is.null(r2$user_info$login_at))

cat("== D. el registro real de tokens (shinymanager ", as.character(packageVersion("shinymanager")), ") ==\n", sep = "")
tok <- shinymanager:::.tok
priv <- tok$.__enclos_env__$private
ok("D0 los campos privados que usa .tok_renovar_login() existen en esta versión (tokens, tokens_user)",
   is.environment(tok$.__enclos_env__) && "tokens" %in% names(priv) && "tokens_user" %in% names(priv))
L0 <- "2026-12-02T10:00:00Z"
tok$add("tok-vieja", list(user = "ana", client_id = "acme", login_at = L0))
tok$add("tok-propia", list(user = "ana", client_id = "acme", login_at = L0))
cambio <- "2026-12-02T10:05:00Z"
ren <- .tok_renovar_login("tok-propia", cambio)
CR2 <- data.frame(user = "ana", client_id = "acme", password_changed_at = cambio, stringsAsFactors = FALSE)
ok("D1 la sesión que cambió su contraseña renueva SU token (y solo el suyo)",
   isTRUE(ren) && identical(tok$get("tok-propia")$login_at, cambio) && identical(tok$get("tok-vieja")$login_at, L0))
ok("D2 dos sesiones de la misma cuenta: la propia se queda, la vieja se cierra",
   !sesion_debe_cerrarse("ana", "acme", tok$get("tok-propia")$login_at, CR2) &&
     sesion_debe_cerrarse("ana", "acme", tok$get("tok-vieja")$login_at, CR2))
ok("D3 un admin cambia la contraseña de OTRA cuenta: no renueva nada; todas las de esa cuenta son viejas",
   sesion_debe_cerrarse("ana", "acme", L0, CR2))
ok("D4 un token que no existe, vacío o NA: FALSE, nada cambia",
   !.tok_renovar_login("no-existe", cambio) && !.tok_renovar_login("", cambio) && !.tok_renovar_login(NA_character_, cambio))
ok("D5 el resto del token queda igual (user, client_id) y sigue válido",
   identical(tok$get("tok-propia")$user, "ana") && isTRUE(tok$is_valid_server("tok-propia")))
tok$remove("tok-vieja"); tok$remove("tok-propia")

cat("== E. la huella del correo ==\n")
LLAVE1 <- openssl::base64_encode(openssl::rand_bytes(32)); LLAVE2 <- openssl::base64_encode(openssl::rand_bytes(32))
for (e in parse("R/auth_reset.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("correo_huella", "reset_hash"))
    eval(e, globalenv())
Sys.setenv(HOPDESK_SECRETS_KEY = LLAVE1); h1 <- correo_huella("ana@acme.mx"); h1b <- correo_huella("ana@acme.mx")
Sys.setenv(HOPDESK_SECRETS_KEY = LLAVE2); h2 <- correo_huella("ana@acme.mx")
ok("E1 HMAC: estable con la misma llave, distinta con otra, y nunca el sha256 simple",
   identical(h1, h1b) && !identical(h1, h2) && !identical(h1, reset_hash("ana@acme.mx")) && nchar(h1) == 64L)
ok("E2 es exactamente HMAC-SHA256 con la tercera subllave (0x03) del secreto maestro", {
  Sys.setenv(HOPDESK_SECRETS_KEY = LLAVE1)
  k <- openssl::sha256(c(as.raw(0x03), openssl::base64_decode(LLAVE1)))
  identical(h1, as.character(openssl::sha256(enc2utf8("ana@acme.mx"), key = k)))
})
ok("E3 la subllave 0x03 no es ninguna de las otras dos (0x01 cifra, 0x02 MAC)", {
  m <- openssl::base64_decode(LLAVE1)
  k <- c(as.character(.secrets_enc_key(m)), as.character(.secrets_mac_key(m)), as.character(.secrets_correo_key(m)))
  !anyDuplicated(k)
})
ok("E4 sin llave, correo_huella truena (y reset_solicitar falla cerrado)", {
  Sys.unsetenv("HOPDESK_SECRETS_KEY"); inherits(tryCatch(correo_huella("ana@acme.mx"), error = function(e) e), "error")
})
ok("E5 el token sigue con sha256 (32 bytes al azar, sin llave)",
   any(grepl("token_hash = reset_hash(tokens[i])", readLines("R/auth_reset.R", encoding = "UTF-8"), fixed = TRUE)))

cat("== F. el cableado en app.R y tiers_module.R ==\n")
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
blq <- regmatches(app, regexpr("T133: sessions opened before[\\s\\S]*?\\n  \\}\\)\\n", app, perl = TRUE))
# T166b: the cache is the session's folder (hd-admin's and its own), never the full table.
ok("F1 el observer usa sesion_debe_cerrarse con el caché de su carpeta y sale por el camino de «Salir»",
   length(blq) == 1L && grepl("sesion_debe_cerrarse(info$user, info$client_id, login_at, auth_credenciales_de(info$client_id))", blq, fixed = TRUE) &&
     !grepl("auth_get_credentials()", blq, fixed = TRUE) &&
     grepl("'.shinymanager_logout'", blq, fixed = TRUE))
ok("F2 bandera manual (nunca once/req), en tryCatch, con la señal T83 y el respaldo de 5 min",
   length(blq) == 1L && grepl("sesion_vieja_cerrada", blq) && !grepl("once *= *TRUE|req\\(", blq) &&
     grepl("tryCatch(", blq, fixed = TRUE) && grepl("shared$usuarios_db()", blq, fixed = TRUE) && grepl("invalidateLater(5 * 60 * 1000)", blq, fixed = TRUE))
ok("F3 el registro lleva client_id y viewer_home_client_id",
   length(blq) == 1L && grepl("client_id = info$client_id, viewer_home_client_id = info$client_id", blq, fixed = TRUE))
ok("F4 el cambio obligatorio renueva DESPUÉS de guardar, con el mismo valor escrito",
   grepl("usuarios$password_changed_at[idx]      <- cambio_en", app, fixed = TRUE) &&
     regexpr("auth_save_usuarios(usuarios, client_id = info$client_id", app, fixed = TRUE) <
       regexpr(".t133_renovar_login(cambio_en)", app, fixed = TRUE))
tm <- paste(readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("F5 Usuarios renueva solo en el autocambio y después de guardar bien",
   regexpr("if (!saved) {", tm, fixed = TRUE) < regexpr("shared$sesion_renovar_login(cambio_en)", tm, fixed = TRUE) &&
     grepl("identical(tolower(target_user), tolower(shared$current_user()", tm, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
