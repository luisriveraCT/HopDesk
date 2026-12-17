# =============================================================================
# tests/test_t179_reset_indice.R
# T179 (tareas/T179_reset_por_correo.md, approved 2026-12-15): "¿Olvidaste tu
# contraseña?" reads only the folders whose accounts may hold the e-mail,
# through the index's correo_huella column (NA = unknown: read that folder).
#   A  cost with 1,000 clients and the index filled: one folder per account
#      found, the filler folder for an unknown e-mail, never every folder
#   B  NA rows: an index without the column reads every folder and answers
#      as before; that request fills the fingerprints; the next one routes
#   C  saves: an e-mail change puts NA before the write and the fingerprint
#      after; a failed NA write stops the save (usuarios.rds untouched); a
#      failed fingerprint write leaves NA and the reset still finds the
#      account; an edit without an e-mail change does not read the index; an
#      alta gets its fingerprint; a reclaimed reservation gets NA
#   D  rule 16: an unreadable index or chosen folder -> "lectura", nothing
#      sent; an index without active rows -> every folder
#   E  the fill only writes rows still NA, never one a save wrote
#   F  an account without e-mail gets "" and is never read for an e-mail
#   G  the limits come before the lookup: a request over a limit reads no
#      client folder, and still counts
#   H  T193: an unreadable folder read only for an unknown (NA) row or as
#      the filler is skipped, logged and alerted, and the answer goes on
#      (the fill too); the folder that surely holds the e-mail still fails
#      closed (D3)
#   L  the log line names no e-mail, user or client
# S3 is tests/helpers/s3_memoria.R (no network); every read is counted.
# Run from project root:  Rscript tests/test_t179_reset_indice.R
# =============================================================================
cat("=== test_t179_reset_indice ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages(library(shinymanager))

# ── In-memory S3, with every read counted ────────────────────────────────────
source("tests/helpers/s3_memoria.R")
lecturas <- character()
.mem_leer_helper <- .mem_leer
.mem_leer <- function(object) { lecturas <<- c(lecturas, object); .mem_leer_helper(object) }

suppressMessages(source("R/i18n.R"))
source("R/tier_registry.R")
sys.source("R/auth.R", envir = globalenv())
sys.source("R/usuarios_cuentas.R", envir = globalenv())
source("R/tema_registro.R")
suppressMessages(source("R/email_service.R"))
source("R/auth_reset.R")
# The e-mail fingerprint is an HMAC with a subkey of HOPDESK_SECRETS_KEY: a
# test key of this process only (never a real one).
suppressMessages(source("R/secrets_encryption.R"))
Sys.setenv(HOPDESK_SECRETS_KEY = openssl::base64_encode(openssl::rand_bytes(32)), CLIENT_ID = "hd-admin")
.migrate_legacy_passwords <- function(raw, cid) raw

registro <- list(); correos <- list(); mensajes <- character(); alertas <- character()
log_action <- function(user, module, action, description, target_id = NA, s3_key = NA, metadata = NULL,
                       client_id = NULL, viewer_home_client_id = NULL) {
  registro[[length(registro) + 1L]] <<- list(user = user, action = action, client_id = client_id, metadata = metadata)
  invisible(NULL)
}
avisos_agregar <- function(client_id, aviso, por = "sistema") { alertas <<- c(alertas, aviso$clave); "id" }
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  correos[[length(correos) + 1L]] <<- list(to = to); TRUE }

STAFF <- niveles_staff()[1]; CLI <- niveles_cliente()[1]
H <- hash_password("Vieja#2026")
cuenta <- function(name, email, cid, tier = CLI) data.frame(
  id = paste0("id_", name), account_code = "U0001", username = name, password_hash = H, display_name = name,
  tier = tier, client_id = cid, permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = email,
  requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
  deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
BASE <- "https://hopdesk.app"
T0 <- as.POSIXct("2026-12-15 10:00:00", tz = "UTC")
K_I <- "hd-admin/username_index.rds"
poner <- function(key, valor) assign(key, valor, envir = .mem)
leer  <- function(key) get(key, envir = .mem)
correo_de <- function(cid) paste0("u_", cid, "@x.mx")

# n active clients c0001..; each folder holds u_<cid> with correo_de(cid);
# hd-admin holds staff1. columna = FALSE: an index from before T179;
# huellas = FALSE: the column there, every row NA. emails: replaces some
# e-mails (named by client).
plantar <- function(n, columna = TRUE, huellas = TRUE, emails = NULL) {
  s3_memoria_reset()
  .emergency_lock_cache$data <- NULL; .emergency_lock_cache$ts <- NULL
  .reset_invalidos$t <- NULL
  cids <- sprintf("c%04d", seq_len(n))
  em <- stats::setNames(correo_de(cids), cids)
  for (k in names(emails)) em[[k]] <- emails[[k]]
  poner("hd-admin/client_registry.rds",
        .hd_admin_agregar(.schema_client_registry()[0, , drop = FALSE],
                          data.frame(client_id = cids, display_name = cids, status = "active", stringsAsFactors = FALSE)))
  for (cid in cids) poner(paste0(cid, "/usuarios.rds"), cuenta(paste0("u_", cid), unname(em[[cid]]), cid))
  poner("hd-admin/usuarios.rds", cuenta("staff1", "staff@x.mx", "hd-admin", STAFF))
  poner("hd-admin/emergency_lock.rds", data.frame(username = character(), stringsAsFactors = FALSE))
  poner("hd-admin/password_resets.rds", .schema_password_resets())
  idx <- data.frame(username = c("staff1", paste0("u_", cids)), home_folder = c("hd-admin", cids),
                    account_code = "U0001", created_at = "2026-12-13", active = TRUE, stringsAsFactors = FALSE)
  if (columna) idx$correo_huella <- if (huellas) indice_huella_correo(c("staff@x.mx", unname(em))) else NA_character_
  poner(K_I, idx)
  lecturas <<- character(); correos <<- list(); registro <<- list(); mensajes <<- character(); alertas <<- character()
  invisible(cids)
}
pedir <- function(correo, ahora = T0) withCallingHandlers(
  reset_solicitar(correo, ahora = ahora, base_url = BASE),
  message = function(m) { mensajes <<- c(mensajes, conditionMessage(m)); invokeRestart("muffleMessage") })
callado <- function(expr) suppressMessages(expr)
carpetas <- function() unique(sub("/usuarios\\.rds$", "", grep("/usuarios\\.rds$", lecturas, value = TRUE)))
huella_de <- function(u) { i <- leer(K_I); i$correo_huella[i$username == u] }

# ── A. Cost with 1,000 clients, the index filled ─────────────────────────────
cids <- plantar(1000L, emails = list(c0500 = "  U_C0500@X.MX ", c0002 = correo_de("c0001")))
r <- pedir("u_c0500@x.mx")
ok("A1 un correo con una cuenta: lee solo su carpeta, de 1,001 (aunque esté guardado con mayúsculas y espacios)",
   identical(r$motivo, "enviado") && identical(carpetas(), "c0500") && length(lecturas) < 10L)
lecturas <- character(); r <- pedir("nadie@x.mx")
ok("A2 un correo sin cuenta: lee una sola carpeta (la de relleno), nunca cero ni todas",
   identical(r$motivo, "sin_cuenta") && length(carpetas()) == 1L)
lecturas <- character(); r <- pedir(correo_de("c0001"))
ok("A3 un correo con cuentas en dos clientes: lee esas dos carpetas y envía los dos enlaces",
   identical(sort(carpetas()), c("c0001", "c0002")) && r$enviados == 2L)
lecturas <- character(); r <- pedir("staff@x.mx")
ok("A4 una cuenta de staff: solo la carpeta de hd-admin", identical(carpetas(), "hd-admin") && identical(r$motivo, "enviado"))

# ── B. Rows with no fingerprint (NA) ─────────────────────────────────────────
cids <- plantar(50L, columna = FALSE)
r <- pedir(correo_de("c0010"))
ok("B1 un índice sin la columna (antes de la T179): lee todas las carpetas y responde como antes",
   identical(r$motivo, "enviado") && length(carpetas()) == 51L)
i <- leer(K_I)
ok("B2 esa solicitud llena la huella de todas las filas, con la del correo de cada cuenta",
   "correo_huella" %in% names(i) && !anyNA(i$correo_huella) &&
     identical(i$correo_huella, indice_huella_correo(c("staff@x.mx", correo_de(cids)))))
llenado <- Filter(function(x) identical(x$action, "reset_indice_huellas"), registro)
ok("B2b el llenado queda en el registro de hd-admin como «sistema:auth» (T72-B), una sola vez y sin correos",
   length(llenado) == 1L && identical(llenado[[1]]$user, "sistema:auth") &&
     identical(llenado[[1]]$client_id, "hd-admin") && !grepl("@", paste(unlist(llenado), collapse = " ")))
lecturas <- character(); r <- pedir(correo_de("c0020"))
ok("B3 la siguiente solicitud ya va directo a su carpeta", identical(carpetas(), "c0020") && identical(r$motivo, "enviado"))
plantar(5L, huellas = FALSE); r <- pedir(correo_de("c0003"))
ok("B4 la columna con todas las filas en NA: también lee todas y encuentra la cuenta",
   identical(r$motivo, "enviado") && length(carpetas()) == 6L)

# ── C. Saves ─────────────────────────────────────────────────────────────────
nuevo_correo <- function(cid, correo) {
  u0 <- callado(auth_load_usuarios(cid)); u1 <- u0; u1$email <- correo
  callado(auth_save_usuarios(u1, client_id = cid, base = u0))
}
plantar(3L)
nuevo_correo("c0001", "nueva@x.mx")
ok("C1 cambiar el correo deja en el índice la huella del correo nuevo",
   identical(huella_de("u_c0001"), indice_huella_correo("nueva@x.mx")))
lecturas <- character(); r <- pedir("nueva@x.mx")
ok("C1b el restablecimiento con el correo nuevo encuentra la cuenta leyendo solo su carpeta",
   identical(r$motivo, "enviado") && identical(carpetas(), "c0001"))
plantar(3L); .mem_falla_escritura <- K_I
res <- tryCatch(nuevo_correo("c0001", "nueva@x.mx"), error = function(e) e); .mem_falla_escritura <- character()
ok("C2 si no se puede poner el NA previo, el guardado se detiene y usuarios.rds no cambia",
   inherits(res, "error") && identical(leer("c0001/usuarios.rds")$email, correo_de("c0001")) &&
     identical(huella_de("u_c0001"), indice_huella_correo(correo_de("c0001"))))
plantar(3L); escrituras_indice <- 0L
.mem_antes_de_escribir <- function(object) if (identical(object, K_I)) {
  escrituras_indice <<- escrituras_indice + 1L
  if (escrituras_indice >= 2L) stop("simulated S3 write failure (the fingerprint after the save)")
}
res <- tryCatch(nuevo_correo("c0001", "nueva@x.mx"), error = function(e) e); .mem_antes_de_escribir <- NULL
ok("C3 si falla la huella después de guardar: el correo se guarda y la fila queda en NA",
   !inherits(res, "error") && identical(leer("c0001/usuarios.rds")$email, "nueva@x.mx") && is.na(huella_de("u_c0001")))
lecturas <- character(); r <- pedir("nueva@x.mx")
ok("C3b ... y el restablecimiento igual encuentra la cuenta (lee la carpeta en NA)",
   identical(r$motivo, "enviado") && "c0001" %in% carpetas())
plantar(3L); u0 <- callado(auth_load_usuarios("c0001")); u1 <- u0; u1$display_name <- "Otro nombre"
callado(auth_save_usuarios(u1, client_id = "c0001", base = u0))
ok("C4 una edición sin cambio de correo no lee ni escribe el índice", !K_I %in% lecturas)
plantar(3L); u0 <- callado(auth_load_usuarios("c0002"))
callado(guardar_cuenta_nueva(u0, cuenta("pepe", "Pepe@X.mx", "c0002"), "c0002"))
ok("C5 una alta deja la huella de su correo en su fila", identical(huella_de("pepe"), indice_huella_correo("pepe@x.mx")))
plantar(3L); i <- leer(K_I)
poner(K_I, rbind(i, data.frame(username = c("viejo", "viejo2"), home_folder = "c0001", account_code = "U0009",
                               created_at = "2026-01-01", active = FALSE, correo_huella = "huella-vieja",
                               stringsAsFactors = FALSE)))
callado(reservar_usuario("viejo", "c0003", "U0010")); callado(register_username("viejo2", "c0003", "U0011"))
ok("C6 reactivar una reserva vieja (reservar_usuario y register_username) la deja en NA, sin la huella anterior",
   is.na(huella_de("viejo")) && is.na(huella_de("viejo2")))

# ── D. Rule 16: a failed read is never "no account" ──────────────────────────
plantar(3L); .mem_falla <- K_I; r <- pedir(correo_de("c0001")); .mem_falla <- character()
ok("D1 el índice ilegible: motivo «lectura», nada enviado y ninguna carpeta leída",
   identical(r$motivo, "lectura") && !length(correos) && !length(carpetas()))
plantar(3L); i <- leer(K_I); i$active <- FALSE; poner(K_I, i); r <- pedir(correo_de("c0002"))
ok("D2 un índice sin filas activas: lee todas las carpetas, como antes, y encuentra la cuenta",
   identical(r$motivo, "enviado") && length(carpetas()) == 4L)
plantar(3L); .mem_falla <- "c0002/usuarios.rds"; r <- pedir(correo_de("c0002")); .mem_falla <- character()
ok("D3 la carpeta elegida ilegible: motivo «lectura» y nada enviado", identical(r$motivo, "lectura") && !length(correos))

# ── H. T193: one unreadable client never blocks everyone's "olvidé" ──────────
salto_registrado <- function(n = 1L) {
  f <- Filter(function(x) identical(x$action, "reset_lectura_fallida"), registro)
  length(f) == 1L && identical(f[[1]]$metadata$paso, "carpeta") && identical(f[[1]]$metadata$saltadas, n) &&
    "t31:lectura:todo" %in% alertas &&
    any(grepl(sprintf(", %d skipped, [0-9]+ ms", n), grep("^\\[RESET\\] lookup: ", mensajes, value = TRUE)))
}
plantar(3L); i <- leer(K_I); i$correo_huella[i$home_folder == "c0003"] <- NA_character_; poner(K_I, i)
.mem_falla <- "c0003/usuarios.rds"; r <- pedir(correo_de("c0002")); .mem_falla <- character()
ok("H1 una carpeta ilegible leída solo por una fila NA se salta: la cuenta de otro cliente sí recibe su correo",
   identical(r$motivo, "enviado") && length(correos) == 1L && identical(sort(carpetas()), c("c0002", "c0003")))
ok("H1 ... y el salto queda en el registro (paso «carpeta»), en la alerta t31:lectura y en la línea («1 skipped»)",
   salto_registrado(1L))
plantar(3L); i <- leer(K_I); i$correo_huella[i$home_folder == "c0003"] <- NA_character_; poner(K_I, i)
.mem_falla <- c("c0002/usuarios.rds", "c0003/usuarios.rds"); r <- pedir(correo_de("c0002")); .mem_falla <- character()
ok("H2 la carpeta con la huella de este correo sigue fallando cerrado, aunque otra ilegible se salte: «lectura», nada enviado",
   identical(r$motivo, "lectura") && !length(correos))
plantar(3L); relleno <- .auth_carpeta_relleno("nadie@x.mx", c("c0001", "c0002", "c0003"))
.mem_falla <- paste0(relleno, "/usuarios.rds"); r <- pedir("nadie@x.mx"); .mem_falla <- character()
ok(sprintf("H3 la carpeta de relleno (%s) ilegible, para un correo sin cuenta: «sin_cuenta», no «lectura», y se avisa", relleno),
   identical(r$motivo, "sin_cuenta") && identical(carpetas(), relleno) && salto_registrado(1L))
plantar(3L, huellas = FALSE)
.mem_falla <- "c0003/usuarios.rds"; r <- pedir(correo_de("c0001")); .mem_falla <- character()
ok("H4 con todo en NA y c0003 ilegible: se encuentra la cuenta, y las demás carpetas leídas sí reciben su huella",
   identical(r$motivo, "enviado") && salto_registrado(1L) &&
     identical(huella_de("u_c0001"), indice_huella_correo(correo_de("c0001"))) &&
     identical(huella_de("u_c0002"), indice_huella_correo(correo_de("c0002"))) &&
     identical(huella_de("staff1"), indice_huella_correo("staff@x.mx")) && is.na(huella_de("u_c0003")))

# ── E. The fill never overwrites ─────────────────────────────────────────────
plantar(3L, huellas = FALSE); i <- leer(K_I); i$correo_huella[i$username == "u_c0001"] <- "huella-de-un-guardado"; poner(K_I, i)
r <- pedir(correo_de("c0002"))
ok("E1 el llenado escribe solo las filas en NA: la huella que dejó un guardado no se toca",
   identical(huella_de("u_c0001"), "huella-de-un-guardado") &&
     identical(huella_de("u_c0002"), indice_huella_correo(correo_de("c0002"))))
# The race solo_na is for: the row is NA when the reset reads the index, and
# a save writes its fingerprint (another process) while the reset reads the
# folder, before the fill. The fill must leave the save's value.
plantar(3L, huellas = FALSE)
.mem_leer_e2 <- .mem_leer
.mem_leer <- function(object) {
  if (identical(object, "c0002/usuarios.rds")) {
    i <- .mem_leer_helper(K_I); i$correo_huella[i$username == "u_c0002"] <- "huella-del-guardado"
    s3_memoria_escribir_otro(K_I, i)
  }
  .mem_leer_e2(object)
}
r <- pedir(correo_de("c0002")); .mem_leer <- .mem_leer_e2
ok("E2 un guardado que escribe la huella mientras se lee la carpeta gana: el llenado no la sobrescribe",
   identical(r$motivo, "enviado") && identical(huella_de("u_c0002"), "huella-del-guardado") &&
     identical(huella_de("u_c0003"), indice_huella_correo(correo_de("c0003"))))

# ── F. An account without e-mail ─────────────────────────────────────────────
plantar(3L, huellas = FALSE, emails = list(c0003 = NA_character_))
invisible(pedir(correo_de("c0001")))
ok("F1 una cuenta sin correo queda con huella vacía (\"\"), no NA", identical(huella_de("u_c0003"), ""))
lecturas <- character(); invisible(pedir(correo_de("c0002")))
ok("F2 ... y su carpeta ya no se lee para otro correo", identical(carpetas(), "c0002"))

# ── G. The limits before the lookup ──────────────────────────────────────────
plantar(3L); for (k in 0:2) pedir(correo_de("c0001"), T0 + k * 60)
lecturas <- character(); r <- pedir(correo_de("c0001"), T0 + 180)
ok("G1 la 4ª solicitud de un correo en una hora: motivo limite_correo y ninguna carpeta leída",
   identical(r$motivo, "limite_correo") && !length(carpetas()))
t <- leer("hd-admin/password_resets.rds")
ok("G2 ... y queda registrada como «limitada» (cuenta para los límites)",
   sum(t$tipo %in% "solicitud" & t$estado %in% "limitada") == 1L)
plantar(3L); for (k in 1:30) pedir(sprintf("p%02d@x.mx", k), T0 + k)
lecturas <- character(); r <- pedir(correo_de("c0002"), T0 + 40)
ok("G3 la solicitud 31 en 15 minutos (todo HopDesk): motivo limite_global y ninguna carpeta leída",
   identical(r$motivo, "limite_global") && !length(carpetas()) && !length(correos))

# ── L. The log line ──────────────────────────────────────────────────────────
plantar(3L, huellas = FALSE); invisible(pedir(correo_de("c0001"))); invisible(pedir("nadie@x.mx"))
linea <- grep("^\\[RESET\\] lookup: ", mensajes, value = TRUE)
ok("L1 una línea por búsqueda: carpetas leídas, desconocidas, llenado y milisegundos",
   length(linea) == 2L && grepl("^\\[RESET\\] lookup: 4 of 4 folders, 4 unknown, fill 4, [0-9]+ ms \\(T179\\)", linea[1]) &&
     grepl("^\\[RESET\\] lookup: 1 of 4 folders, 0 unknown, fill 0, [0-9]+ ms \\(T179\\)", linea[2]))
ok("L2 la línea no nombra correos, usuarios ni clientes",
   !any(grepl("@|u_c000|c000[0-9]|staff1", linea)))

s3_memoria_restaurar()
cat(sprintf("\nT179 restablecer por índice: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
