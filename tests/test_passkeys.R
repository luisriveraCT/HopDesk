# =============================================================================
# tests/test_passkeys.R
# Passkeys (R/passkeys.R): the signed challenge, the checks of a registration
# and of a signature, the one-use rule across processes, the credential of
# the userHandle's own row, the account read again, the counter, and nothing
# sensitive in the output. Pure: a simulated authenticator in R (openssl EC
# P-256 and RSA 2048 keys; authenticatorData built byte by byte), fake tables
# in memory instead of S3, fake account readers, a fake shinymanager registry
# and a FAKE pass key (never a real secret).
# Run from project root:  Rscript tests/test_passkeys.R
# =============================================================================
cat("=== test_passkeys ===\n\n")
suppressPackageStartupMessages({ library(shiny) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

# Every message R/passkeys.R and R/sesion_pase.R write (stderr), kept for the
# leak sweep at the end (condition 3).
MENSAJES <- character()
.atrapar <- function(expr) withCallingHandlers(expr, message = function(m) {
  MENSAJES <<- c(MENSAJES, conditionMessage(m)); invokeRestart("muffleMessage") })

# The pieces the two files lean on, as the app has them (or fakes).
.HD_ADMIN_CID <- "hd-admin"
sesion_vieja <- function(login_at, changed_at) {
  leer <- function(x) { x <- as.character(x %||% NA_character_)[1]
    if (is.na(x) || !nzchar(x)) return(as.POSIXct(NA)); as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") }
  l <- leer(login_at); c <- leer(changed_at); !is.na(l) && !is.na(c) && c > l
}
tr <- function(clave, ...) clave   # the dictionary is not loaded here: the key stands for its text
LOG <- list()
log_action <- function(...) { LOG[[length(LOG) + 1L]] <<- list(...); invisible(TRUE) }
source("R/sesion_pase.R")
source("R/passkeys.R")

Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas",
           HOPDESK_PASSKEY_RP = "localhost", HOPDESK_PASSKEY_ORIGEN = "http://localhost:7796")
CFG <- .pk_cfg()
T0 <- as.POSIXct("2026-12-23 18:00:00", tz = "UTC")

# ── Fake passkeys table, with a conditional write like S3's ──
# mod_f() reads, runs cambio(), and writes only if nobody wrote in between
# (MEM$ver); otherwise it reads again (the 412 path), like
# .tabla_admin_modificar(). MEM$antes: a function run ONCE between cambio()
# and the write -- another process's request landing right there.
MEM <- new.env()
reiniciar <- function() { MEM$t <- .pk_completar(NULL); MEM$ver <- 0L; MEM$antes <- NULL
  MEM$falla_leer <- FALSE; MEM$falla_escribir <- FALSE; MEM$escrituras <- 0L }
leer_f <- function() if (MEM$falla_leer) NULL else .pk_completar(MEM$t)
mod_f <- function(cambio) {
  if (MEM$falla_escribir) return(FALSE)
  for (i in 1:6) {
    base <- .pk_completar(MEM$t); ver <- MEM$ver
    nueva <- cambio(base)
    if (is.null(nueva)) return(FALSE)
    if (!is.null(MEM$antes)) { f <- MEM$antes; MEM$antes <- NULL; f() }
    if (MEM$ver != ver) next
    if (!identical(nueva, base)) { MEM$t <- nueva; MEM$ver <- MEM$ver + 1L; MEM$escrituras <- MEM$escrituras + 1L }
    return(TRUE)
  }
  FALSE
}
# ── Fake pass table ──
PASE <- new.env(); PASE$t <- .pase_tabla_schema(); PASE$falla <- FALSE
mod_pase_f <- function(cambio) { if (PASE$falla) return(FALSE); PASE$t <- cambio(.pase_completar(PASE$t)); TRUE }
# «Quitar» revokes the user's passes too (passkey_quitar(revocar =)): on the
# fake pass table, never S3's.
sesion_pase_revocar <- local({ real <- sesion_pase_revocar; function(usuario) real(usuario, modificar = mod_pase_f) })

# ── Fake accounts ──
fila_de <- function(u, ...) {
  f <- data.frame(user = u, password = "HASH-NO-DEBE-SALIR", is_hashed_password = TRUE, admin = FALSE,
                  name = u, tier = "finance", client_id = "networks", allowed_clients = "[]",
                  password_changed_at = NA_character_, stringsAsFactors = FALSE)
  m <- list(...); for (k in names(m)) f[[k]] <- m[[k]]; f
}
CUENTA <- new.env()
cuenta_normal <- function() { CUENTA$filas <- list(ana = fila_de("ana"), beto = fila_de("beto"))
  CUENTA$estado <- "ok"; CUENTA$lock <- data.frame(username = character()) }
entrada_f <- function(u) if (identical(CUENTA$estado, "ok") && !is.null(CUENTA$filas[[u]]))
  list(estado = "ok", filas = CUENTA$filas[[u]]) else list(estado = CUENTA$estado %||% "no")
PZ <- list(leer = leer_f, modificar = mod_f, modificar_pase = mod_pase_f,
           entrada = entrada_f, lock = function() CUENTA$lock)

Registro <- function() { e <- new.env(); e$tokens <- list()
  e$generate <- function(user) paste0("tok-prueba-", length(e$tokens) + 1L)
  e$add <- function(token, info) { e$tokens[[token]] <- info; invisible(e) }; e }

# ── The simulated authenticator ──
u32 <- function(n) as.raw(c(n %/% 16777216, (n %/% 65536) %% 256, (n %/% 256) %% 256, n %% 256))
auth_data <- function(rp = "localhost", up = TRUE, uv = TRUE, contador = 0, cred_id = NULL) {
  fl <- (if (up) 1L else 0L) + (if (uv) 4L else 0L) + (if (!is.null(cred_id)) 64L else 0L)
  ad <- c(.pk_sha256(charToRaw(rp)), as.raw(fl), u32(contador))
  if (!is.null(cred_id)) ad <- c(ad, as.raw(rep(0, 16)), as.raw(c(length(cred_id) %/% 256, length(cred_id) %% 256)), cred_id)
  ad
}
client_data <- function(tipo, challenge, origen = "http://localhost:7796", extra = list())
  charToRaw(as.character(jsonlite::toJSON(c(list(type = tipo, challenge = challenge, origin = origen, crossOrigin = FALSE), extra), auto_unbox = TRUE)))
# A credential: the device's key pair, its id and its user.
credencial <- function(usuario, tipo = "ec") {
  k <- if (tipo == "ec") openssl::ec_keygen("P-256") else openssl::rsa_keygen(2048)
  list(k = k, usuario = usuario, id = openssl::rand_bytes(16), alg = if (tipo == "ec") -7L else -257L,
       spki = openssl::write_der(k$pubkey), contador = 0)
}
# The registration answer, as www/passkeys.js would send it (a list of b64u).
crear <- function(cr, opts, rp = "localhost", origen = "http://localhost:7796", tipo = "webauthn.create",
                  up = TRUE, uv = TRUE, id_en_ad = cr$id, alg = cr$alg, spki = cr$spki) {
  list(id = .pk_b64u(cr$id), cdj = .pk_b64u(client_data(tipo, opts$challenge, origen)),
       ad = .pk_b64u(auth_data(rp, up, uv, cr$contador, id_en_ad)),
       spki = .pk_b64u(spki), alg = alg, dispositivo = "Laptop de prueba")
}
# The signing answer; `alterar` breaks one piece AFTER signing.
firmar <- function(cr, opts, rp = "localhost", origen = "http://localhost:7796", tipo = "webauthn.get",
                   up = TRUE, uv = TRUE, contador = NULL, uh = cr$usuario, llave = cr$k, alterar = "") {
  n <- contador %||% cr$contador
  ad <- auth_data(rp, up, uv, n)
  cd <- client_data(tipo, opts$challenge, origen)
  firma <- openssl::signature_create(c(ad, .pk_sha256(cd)), openssl::sha256, key = llave)
  if (alterar == "firma") firma[length(firma)] <- as.raw(bitwXor(as.integer(firma[length(firma)]), 1L))
  if (alterar == "ad") ad[37] <- as.raw(bitwXor(as.integer(ad[37]), 1L))
  if (alterar == "cd") cd <- client_data(tipo, opts$challenge, origen, list(otro = "x"))
  list(id = .pk_b64u(cr$id), cdj = .pk_b64u(cd), ad = .pk_b64u(ad), firma = .pk_b64u(firma),
       uh = .pk_b64u(charToRaw(uh)))
}
como_query <- function(resp) paste0("passkey=", .pk_b64u(charToRaw(as.character(jsonlite::toJSON(resp, auto_unbox = TRUE)))))
peticion <- function(resp) list(QUERY_STRING = como_query(resp), HTTP_COOKIE = "")
# Register `cr` for its user (the whole path, at `ahora`).
registrar <- function(cr, ahora = T0) {
  op <- passkey_opciones_registro(cr$usuario, CFG, .pk_completar(MEM$t), ahora)
  .atrapar(passkey_registrar(cr$usuario, crear(cr, op), CFG, ahora, mod_f))
}
# Each call starts with the attempt limit clean (section 19 tests the limit).
entrar <- function(resp, ahora = T0 + 60, reg = Registro()) {
  .pk_intentos_reiniciar()
  r <- .atrapar(passkey_entrar(peticion(resp), ahora, PZ, reg, CFG))
  list(r = r, reg = reg, dentro = identical(r$status, 302L) && grepl("token=", r$headers$Location))
}
op_entrar <- function(ahora = T0 + 60) passkey_opciones_firma("entrar", NULL, CFG, NULL, ahora)
motivo <- function(resp, proposito = "entrar", usuario = NULL, ahora = T0 + 60)
  passkey_verificar_firma(.pk_respuesta(resp), .pk_completar(MEM$t), CFG, proposito, usuario, ahora)$motivo %||% "ok"

reiniciar(); cuenta_normal()
ANA <- credencial("ana"); BETO <- credencial("beto"); ANA_RSA <- credencial("ana", "rsa")

cat("-- 1. registro bueno --\n")
ok("1a registro ES256: guardado", registrar(ANA))
ok("1b la fila: su RP, su huella, el id, alg -7, contador 0, sin nombre en texto", {
  f <- MEM$t$llaves; nrow(f) == 1L && f$rp == "localhost" && f$huella == .pk_huella("ana", CFG$llave) &&
    f$id_credencial == .pk_b64u(ANA$id) && f$alg == -7L && f$contador == 0 && !any(grepl("ana", unlist(f), fixed = TRUE)) })
ok("1c registro RS256: guardado", registrar(ANA_RSA))
ok("1d el reto del registro queda gastado", nrow(MEM$t$usados) == 2L)
ok("1e la misma credencial dos veces: no", {
  op <- passkey_opciones_registro("ana", CFG, .pk_completar(MEM$t), T0)
  !.atrapar(passkey_registrar("ana", crear(ANA, op), CFG, T0, mod_f)) })
ok("1f opciones: excludeCredentials lleva las 2 de ana; residentKey y UV requeridos", {
  op <- passkey_opciones_registro("ana", CFG, .pk_completar(MEM$t), T0)
  length(op$excludeCredentials) == 2L && op$authenticatorSelection$residentKey == "required" &&
    op$authenticatorSelection$userVerification == "required" && op$rp$id == "localhost" })
ok("1g registrar a beto", registrar(BETO))

cat("-- 2. entrada buena --\n")
e <- entrar(firmar(ANA, op_entrar()))
ok("2a 302 a ?token=", e$dentro)
ok("2b con un pase nuevo en la cookie (HttpOnly) y su fila en la tabla del pase", {
  ck <- e$r$headers$`Set-Cookie`; grepl("^hd_pase=", ck) && grepl("HttpOnly", ck) && nrow(PASE$t) == 1L &&
    PASE$t$huella == .pase_huella("ana", CFG$llave) })
ok("2c el pase verifica: usuario ana, casa networks, pwd_at = ahora", {
  txt <- sub(";.*$", "", sub("^hd_pase=", "", e$r$headers$`Set-Cookie`))
  p <- pase_verificar(txt, CFG$llave, T0 + 61); identical(p$u, "ana") && identical(p$casa, "networks") && p$pwd_at == .pk_utc(T0 + 60) })
ok("2d el token: hd_via_pase, login_at = ahora, sin contraseña", {
  i <- e$reg$tokens[[1]]; isTRUE(i$hd_via_pase) && i$login_at == .pk_utc(T0 + 60) && is.null(i[["password"]]) && i$user == "ana" })
ok("2e log_action entrar_con_huella", identical(LOG[[length(LOG)]]$action, "entrar_con_huella"))
ok("2f ultimo_uso anotado", !is.na(MEM$t$llaves$ultimo_uso[MEM$t$llaves$id_credencial == .pk_b64u(ANA$id)]))
ok("2g entrada con RS256", entrar(firmar(ANA_RSA, op_entrar()))$dentro)
# Luis, 2026-12-25 (reportes/VEL_sesion_telefono_paso0.md): the pass born of a
# passkey is "h" -- 7 days unused, 30 days since the passkey.
txt2 <- sub(";.*$", "", sub("^hd_pase=", "", e$r$headers$`Set-Cookie`))
ok("2h el pase nace con origen huella (sexto campo firmado «h»)", {
  p <- pase_verificar(txt2, CFG$llave, T0 + 61)
  v <- strsplit(.pase_unb64(strsplit(txt2, ".", fixed = TRUE)[[1]][1]), "|", fixed = TRUE)[[1]]
  identical(p$org, "h") && length(v) == 6L && identical(v[6], "h") })
ok("2i Max-Age = 30 días (lo que queda del tope de la huella)",
   grepl(sprintf("Max-Age=%d;?", as.integer(PASE_HUELLA_ABSOLUTO_S)), e$r$headers$`Set-Cookie`) ||
     grepl(sprintf("Max-Age=%d$", as.integer(PASE_HUELLA_ABSOLUTO_S)), e$r$headers$`Set-Cookie`))
ok("2j vive 6 días 23 h sin uso y no 7 días 1 h; nunca pasa de 30 días", {
  !is.null(pase_verificar(txt2, CFG$llave, T0 + 60 + PASE_HUELLA_DESLIZANTE_S - 3600)) &&
    is.null(pase_verificar(txt2, CFG$llave, T0 + 60 + PASE_HUELLA_DESLIZANTE_S + 3600)) })

cat("-- 3. retos --\n")
ok("3a reto vencido (121 s): no", motivo(firmar(ANA, op_entrar(T0)), ahora = T0 + 121) == "reto")
ok("3b reto de 119 s: vale", motivo(firmar(ANA, op_entrar(T0)), ahora = T0 + 119) == "ok")
ok("3c reto de entrar usado para permisos: no", motivo(firmar(ANA, op_entrar()), "permisos", "ana") == "reto")
ok("3d reto de permisos usado para entrar: no", {
  op <- passkey_opciones_firma("permisos", "ana", CFG, .pk_completar(MEM$t), T0 + 60); motivo(firmar(ANA, op)) == "reto" })
ok("3e reto de permisos de beto usado por ana: no", {
  op <- passkey_opciones_firma("permisos", "beto", CFG, .pk_completar(MEM$t), T0 + 60); motivo(firmar(ANA, op), "permisos", "ana") == "reto" })
ok("3f reto con el HMAC alterado: no", {
  op <- op_entrar(); t <- .pk_texto(.pk_unb64u(op$challenge)); t <- paste0(substr(t, 1, nchar(t) - 1), if (endsWith(t, "a")) "b" else "a")
  op$challenge <- .pk_b64u(charToRaw(t)); motivo(firmar(ANA, op)) == "reto" })
ok("3g reto de otra llave del pase: no", {
  otra <- CFG; otra$llave <- "otra-llave-falsa"; op <- passkey_opciones_firma("entrar", NULL, otra, NULL, T0 + 60)
  motivo(firmar(ANA, op)) == "reto" })
r1 <- firmar(ANA, op_entrar())
ok("3h la misma respuesta dos veces: la primera entra", entrar(r1)$dentro)
ok("3i ... la segunda no (reto gastado)", !entrar(r1)$dentro && motivo(r1) == "reto_usado")

cat("-- 3b. un solo uso entre procesos (condición 1) --\n")
r2 <- firmar(ANA, op_entrar()); reg_a <- Registro(); reg_b <- Registro(); dentro_b <- NULL
MEM$antes <- function() { dentro_b <<- entrar(r2, reg = reg_b)$dentro }
dentro_a <- entrar(r2, reg = reg_a)$dentro
ok("3j dos entradas simultáneas con la misma respuesta: solo una pasa", isTRUE(dentro_b) && !isTRUE(dentro_a))
ok("3k ... y solo se acuñó un token", length(reg_a$tokens) + length(reg_b$tokens) == 1L)
ok("3l escritura que falla: no entra y no se acuña token", {
  MEM$falla_escribir <- TRUE; reg <- Registro(); x <- entrar(firmar(ANA, op_entrar()), reg = reg)
  MEM$falla_escribir <- FALSE; !x$dentro && length(reg$tokens) == 0L })
ok("3m tabla ilegible: no", { MEM$falla_leer <- TRUE; x <- entrar(firmar(ANA, op_entrar())); MEM$falla_leer <- FALSE; !x$dentro })
ok("3n el pase no se pudo escribir: no entra", { PASE$falla <- TRUE; x <- entrar(firmar(ANA, op_entrar())); PASE$falla <- FALSE; !x$dentro })

cat("-- 4. clientDataJSON --\n")
ok("4a type create en una firma: no", motivo(firmar(ANA, op_entrar(), tipo = "webauthn.create")) == "client_data")
ok("4b origin ajeno: no", motivo(firmar(ANA, op_entrar(), origen = "https://evil.example")) == "client_data")
ok("4c challenge distinto (otro reto bueno pero no el firmado): no", {
  r <- firmar(ANA, op_entrar()); r$cdj <- .pk_b64u(client_data("webauthn.get", op_entrar()$challenge)); motivo(r) == "firma" })
ok("4d JSON roto: no", { r <- firmar(ANA, op_entrar()); r$cdj <- .pk_b64u(charToRaw("{no es json")); motivo(r) == "client_data" })
ok("4e crossOrigin TRUE: no", { r <- firmar(ANA, op_entrar())
  r$cdj <- .pk_b64u(charToRaw(sub('"crossOrigin":false', '"crossOrigin":true', .pk_texto(.pk_unb64u(r$cdj)), fixed = TRUE)))
  motivo(r) == "client_data" })

cat("-- 5. authenticatorData --\n")
ok("5a rpIdHash de otro RP: no", motivo(firmar(ANA, op_entrar(), rp = "evil.example")) == "rp")
ok("5b UP apagada: no", motivo(firmar(ANA, op_entrar(), up = FALSE)) == "banderas")
ok("5c UV apagada: no", motivo(firmar(ANA, op_entrar(), uv = FALSE)) == "banderas")
ok("5d authData truncado: no", { r <- firmar(ANA, op_entrar()); r$ad <- .pk_b64u(.pk_unb64u(r$ad)[1:30]); motivo(r) == "auth_data" })
ok("5e registro con otro RP: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, rp = "evil.example")), "ana", CFG, T0)$motivo == "rp" })
ok("5f registro con UV apagada: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, uv = FALSE)), "ana", CFG, T0)$motivo == "banderas" })
ok("5g registro con el credId del authData distinto del id: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, id_en_ad = openssl::rand_bytes(16))), "ana", CFG, T0)$motivo == "credencial" })
ok("5h registro con origin ajeno: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, origen = "https://evil.example")), "ana", CFG, T0)$motivo == "client_data" })
ok("5i registro con un reto de beto para ana: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("beto", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op)), "ana", CFG, T0)$motivo == "reto" })
ok("5j registro con alg -7 y una llave RSA: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, spki = ANA_RSA$spki)), "ana", CFG, T0)$motivo == "llave" })
ok("5k registro con alg desconocido: no", {
  cr <- credencial("ana"); op <- passkey_opciones_registro("ana", CFG, NULL, T0)
  passkey_verificar_registro(.pk_respuesta(crear(cr, op, alg = -8L)), "ana", CFG, T0)$motivo == "alg" })

cat("-- 6. firma --\n")
ok("6a firma alterada: no", motivo(firmar(ANA, op_entrar(), alterar = "firma")) == "firma")
ok("6b authData alterado después de firmar: no", motivo(firmar(ANA, op_entrar(), alterar = "ad")) == "firma")
ok("6c clientData alterado después de firmar: no", motivo(firmar(ANA, op_entrar(), alterar = "cd")) == "firma")
ok("6d firmada con otra llave: no", motivo(firmar(ANA, op_entrar(), llave = openssl::ec_keygen("P-256"))) == "firma")
ok("6e una firma alterada no entra por passkey_entrar", !entrar(firmar(ANA, op_entrar(), alterar = "firma"))$dentro)

cat("-- 7. contador --\n")
C7 <- credencial("ana"); registrar(C7)
ok("7a contador 0 siempre (sincronizada): entra dos veces", entrar(firmar(C7, op_entrar()))$dentro && entrar(firmar(C7, op_entrar()))$dentro)
C8 <- credencial("ana"); C8$contador <- 5; registrar(C8)
ok("7b contador que sube (6): entra", entrar(firmar(C8, op_entrar(), contador = 6))$dentro)
ok("7c contador igual (6): no", motivo(firmar(C8, op_entrar(), contador = 6)) == "contador")
ok("7d contador que baja (3): no", motivo(firmar(C8, op_entrar(), contador = 3)) == "contador")
ok("7e contador 0 después de 6 (no sincronizada): no", motivo(firmar(C8, op_entrar(), contador = 0)) == "contador")

cat("-- 8. credencial y persona (condición 2) --\n")
ok("8a credencial desconocida: no", motivo(firmar(credencial("ana"), op_entrar())) == "credencial")
ok("8b la credencial válida de beto con userHandle de ana: no", motivo(firmar(BETO, op_entrar(), uh = "ana")) == "otra_persona")
ok("8c ... y no entra como ana", { reg <- Registro(); !entrar(firmar(BETO, op_entrar(), uh = "ana"), reg = reg)$dentro && !length(reg$tokens) })
ok("8d permisos de ana firmados con la credencial de beto (userHandle beto): no", {
  op <- passkey_opciones_firma("permisos", "ana", CFG, .pk_completar(MEM$t), T0 + 60)
  motivo(firmar(BETO, op), "permisos", "ana") == "otra_persona" })
ok("8e userHandle vacío: no", motivo(firmar(ANA, op_entrar(), uh = "")) == "user_handle")
ok("8f fila con otro RP: no", {
  C9 <- credencial("ana"); registrar(C9); MEM$t$llaves$rp[MEM$t$llaves$id_credencial == .pk_b64u(C9$id)] <- "viejo.example"
  motivo(firmar(C9, op_entrar())) == "rp_fila" })
ok("8g la siguiente escritura borra las filas del RP viejo (mudanza)", {
  registrar(credencial("beto")); !any(MEM$t$llaves$rp == "viejo.example") })

cat("-- 9. la cuenta, leída en cada uso --\n")
ok("9a cuenta inactiva: no", { CUENTA$filas$ana <- NULL; x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); !x$dentro })
ok("9b cliente archivado (auth_entrada no ok): no", { CUENTA$estado <- "cliente_archivado"; x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); !x$dentro })
ok("9c candado de emergencia: no", { CUENTA$lock <- data.frame(username = "Ana"); x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); !x$dentro })
ok("9d candado ilegible: no", { CUENTA$lock <- NULL; x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); !x$dentro })
ok("9e contraseña cambiada DESPUÉS del alta: no", {
  CUENTA$filas$ana <- fila_de("ana", password_changed_at = .pk_utc(T0 + 30)); x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); !x$dentro })
ok("9f contraseña cambiada ANTES del alta: entra", {
  CUENTA$filas$ana <- fila_de("ana", password_changed_at = .pk_utc(T0 - 30)); x <- entrar(firmar(ANA, op_entrar())); cuenta_normal(); x$dentro })
ok("9g una cuenta negada no gasta el reto (puede reintentar)", {
  r <- firmar(ANA, op_entrar()); CUENTA$lock <- data.frame(username = "ana"); entrar(r); cuenta_normal(); entrar(r)$dentro })

cat("-- 10. apagado --\n")
con_env <- function(vars, expr) { viejo <- stats::setNames(Sys.getenv(names(vars), unset = NA), names(vars)); do.call(Sys.setenv, as.list(vars))
  on.exit(for (k in names(viejo)) if (is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(viejo[[k]]), k))); expr }
ok("10a sin la llave del pase: apagado", con_env(c(HOPDESK_PASE_KEY = ""), !passkeys_activo() && is.null(.pk_cfg())))
ok("10b sin HOPDESK_PASSKEY_RP: apagado", con_env(c(HOPDESK_PASSKEY_RP = ""), !passkeys_activo()))
ok("10c con una IP como RP: apagado", con_env(c(HOPDESK_PASSKEY_RP = "127.0.0.1"), !passkeys_activo()))
ok("10d apagado: ?passkey_reto= responde 204", passkey_reto_respuesta(list(), cfg = NULL)$status == 204L)
ok("10e apagado: ?passkey= no entra", !identical(.atrapar(passkey_entrar(peticion(firmar(ANA, op_entrar())), T0 + 60, PZ, Registro(), NULL))$status, 200L) &&
   !grepl("token", .atrapar(passkey_entrar(peticion(firmar(ANA, op_entrar())), T0 + 60, PZ, Registro(), NULL))$headers$Location))
ok("10f prendido: ?passkey_reto= da 200 con un challenge y el rpId", {
  r <- passkey_reto_respuesta(list(), CFG, T0); j <- jsonlite::fromJSON(r$content); r$status == 200L && j$rpId == "localhost" && nzchar(j$challenge) })

cat("-- 11. tamaño y basura --\n")
ok("11a ?passkey= de más de 4 KB: no", is.null(.pk_respuesta(strrep("A", PASSKEY_MAX_CHARS + 1L))))
ok("11b ?passkey= que no es base64url: no", is.null(.pk_respuesta("no es base64!")) && !entrar(list())$dentro)
ok("11c ?passkey= sin firma: no", { r <- firmar(ANA, op_entrar()); r$firma <- NULL; motivo(r) == "respuesta" })

cat("-- 12. registro desde la app --\n")
ok("12a un usuario de más de 64 bytes: no se ofrece", is.null(passkey_opciones_registro(strrep("x", 65), CFG)))
ok("12b apagado: no hay opciones", is.null(passkey_opciones_registro("ana", NULL)) && is.null(passkey_opciones_firma("entrar", NULL, NULL)))
ok("12c permisos sin usuario: no hay opciones", is.null(passkey_opciones_firma("permisos", NULL, CFG)))
ok("12d permisos lista solo las credenciales de ana en este RP", {
  op <- passkey_opciones_firma("permisos", "ana", CFG, .pk_completar(MEM$t), T0 + 60)
  ids <- vapply(op$allowCredentials, `[[`, "", "id")
  length(ids) >= 2L && all(ids %in% MEM$t$llaves$id_credencial[MEM$t$llaves$huella == .pk_huella("ana", CFG$llave)]) })
ok("12e Permisos con la huella de ana: TRUE, y gasta el reto", {
  op <- passkey_opciones_firma("permisos", "ana", CFG, .pk_completar(MEM$t), T0 + 60); r <- firmar(ANA, op)
  a <- .atrapar(passkey_confirmar("ana", r, CFG, T0 + 60, PZ)); b <- .atrapar(passkey_confirmar("ana", r, CFG, T0 + 60, PZ)); a && !b })
ok("12f Permisos de ana con un reto de entrar: FALSE", !.atrapar(passkey_confirmar("ana", firmar(ANA, op_entrar()), CFG, T0 + 60, PZ)))

cat("-- 13. listar y quitar --\n")
ok("13a ana ve solo las suyas", { l <- passkey_listar("ana", .pk_completar(MEM$t), CFG)
  nrow(l) >= 2L && all(l$id_credencial %in% MEM$t$llaves$id_credencial[MEM$t$llaves$huella == .pk_huella("ana", CFG$llave)]) })
ok("13b ana quita una de beto por su id: no la toca", {
  antes <- sum(MEM$t$llaves$huella == .pk_huella("beto", CFG$llave))
  .atrapar(passkey_quitar("ana", .pk_b64u(BETO$id), CFG, mod_f, T0 + 60))
  sum(MEM$t$llaves$huella == .pk_huella("beto", CFG$llave)) == antes })
ok("13c ana quita su ES256: ya no entra con ella", {
  .atrapar(passkey_quitar("ana", .pk_b64u(ANA$id), CFG, mod_f, T0 + 60)); motivo(firmar(ANA, op_entrar())) == "credencial" })
ok("13d quitar todas las de beto (Usuarios): beto ya no entra", {
  .atrapar(passkey_quitar("beto", NULL, CFG, mod_f, T0 + 60)); !any(MEM$t$llaves$huella == .pk_huella("beto", CFG$llave)) &&
    !entrar(firmar(BETO, op_entrar()))$dentro })
ok("13e quitar con la escritura fallida: FALSE", { MEM$falla_escribir <- TRUE; x <- .atrapar(passkey_quitar("ana", NULL, CFG, mod_f)); MEM$falla_escribir <- FALSE; !x })
# Luis, 2026-12-25: removing a passkey shuts out every device holding a pass.
fila_pase <- function(u, jti) .pase_fila(.pase_huella(u, CFG$llave), jti, .pase_utc(T0))
ok("13f quitar una passkey revoca TODOS los pases de esa persona, y solo los suyos", {
  PASE$t <- rbind(.pase_tabla_schema(), fila_pase("ana", "a1"), fila_pase("ana", "a2"), fila_pase("beto", "b1"))
  x <- .atrapar(passkey_quitar("ana", NULL, CFG, mod_f, T0 + 60))
  isTRUE(x) && !any(PASE$t$huella == .pase_huella("ana", CFG$llave)) && sum(PASE$t$huella == .pase_huella("beto", CFG$llave)) == 1L })
ok("13g la revocación falla: FALSE (intentar de nuevo la termina)", {
  PASE$t <- rbind(.pase_tabla_schema(), fila_pase("ana", "a3")); PASE$falla <- TRUE
  x <- .atrapar(passkey_quitar("ana", NULL, CFG, mod_f, T0 + 60)); PASE$falla <- FALSE
  y <- .atrapar(passkey_quitar("ana", NULL, CFG, mod_f, T0 + 60))
  !isTRUE(x) && isTRUE(y) && !any(PASE$t$huella == .pase_huella("ana", CFG$llave)) })
ok("13h la passkey no se revoca si su propia escritura falló (no se toca el pase)", {
  PASE$t <- rbind(.pase_tabla_schema(), fila_pase("ana", "a4")); MEM$falla_escribir <- TRUE
  x <- .atrapar(passkey_quitar("ana", NULL, CFG, mod_f, T0 + 60)); MEM$falla_escribir <- FALSE
  !isTRUE(x) && nrow(PASE$t) == 1L })
PASE$t <- .pase_tabla_schema()

cat("-- 15. el módulo de ☰ (R/passkeys_modulo.R) --\n")
source("R/passkeys_modulo.R")
.pk_tabla_leer <- leer_f; .pk_tabla_modificar <- mod_f       # the module's defaults: the fake table
REAUT <- new.env(); REAUT$n <- 0L
sesion_reautenticar <- function(u, p) { REAUT$n <- REAUT$n + 1L; identical(p, "buena") }
RELOJ <- new.env(); RELOJ$t <- T0
ARGS <- function(usuario = list(user = "ana", client_id = "networks"), visitando = FALSE)
  list(usuario = shiny::reactive(usuario), visitando = function() visitando, ahora = function() RELOJ$t)
aviso_de <- function(output) paste(as.character(output$aviso$html %||% ""), collapse = "")
n_ana <- function() sum(MEM$t$llaves$huella == .pk_huella("ana", CFG$llave))
op_reg <- function() passkey_opciones_registro("ana", CFG, NULL, RELOJ$t)
.atrapar(shiny::testServer(passkeys_server, args = ARGS(), {
  session$setInputs(abrir = 1)
  session$setInputs(pwd = "mala", registrar = 1)
  ok("15a contraseña equivocada: aviso y nada más", grepl("cuentas.passkey.contrasena_mal", aviso_de(output), fixed = TRUE))
  antes <- n_ana(); C15 <- credencial("ana")
  session$setInputs(creada = crear(C15, op_reg()))
  ok("15b una respuesta sin la contraseña antes: no se guarda", n_ana() == antes &&
     grepl("cuentas.passkey.no_registrada", aviso_de(output), fixed = TRUE))
  session$setInputs(pwd = "buena", registrar = 2)
  session$setInputs(creada = crear(C15, op_reg()))
  ok("15c con la contraseña y dentro de la ventana: se guarda y se anota registrar_huella",
     n_ana() == antes + 1L && identical(LOG[[length(LOG)]]$action, "registrar_huella") &&
       grepl("cuentas.passkey.registrada", aviso_de(output), fixed = TRUE))
  session$setInputs(pwd = "buena", registrar = 3); RELOJ$t <- RELOJ$t + PASSKEY_AUTORIZA_S + 1
  session$setInputs(creada = crear(credencial("ana"), op_reg()))
  ok("15d la respuesta llega 181 s después de la contraseña: no se guarda", n_ana() == antes + 1L)
  RELOJ$t <- T0
  session$setInputs(pwd = "buena", registrar = 4)
  session$setInputs(creada = list(error = "InvalidStateError"))
  ok("15e el dispositivo ya estaba registrado: su aviso", grepl("cuentas.passkey.ya_registrado", aviso_de(output), fixed = TRUE))
  session$setInputs(quitar = "no es un id!")
  ok("15f quitar con un id que no es base64url: se ignora", n_ana() == antes + 1L)
  session$setInputs(quitar = .pk_b64u(C15$id))
  ok("15g quitar uno propio: se quita y se anota quitar_huella", n_ana() == antes &&
     identical(LOG[[length(LOG)]]$action, "quitar_huella"))
}))
# Visiting a client: the app hands the module current_user_info(), the
# signed-in person (16k: it never reads the visit), so the passkey is theirs.
# Here the staff member «Beto» (home hd-admin) is visiting «cliente9».
n_beto <- function() sum(MEM$t$llaves$huella == .pk_huella("beto", CFG$llave))
VISITA <- list(user = "Beto", client_id = "hd-admin", visitando = "cliente9")
op_beto <- function() passkey_opciones_registro("beto", CFG, NULL, RELOJ$t)
abrio <- NA; VENTANA <- ""
showModal <- function(ui, ...) VENTANA <<- paste(as.character(ui), collapse = "")   # the dialog, as drawn
tr_clave <- tr; tr <- function(clave, ...) paste(c(clave, unlist(list(...))), collapse = " ")   # the key and its values
.atrapar(shiny::testServer(passkeys_server, args = ARGS(VISITA, visitando = TRUE), {
  abrio <<- isTRUE(session$returned$abrir())
  antes <- n_beto(); n_log <- length(LOG)
  session$setInputs(pwd = "buena", registrar = 1)
  session$setInputs(creada = crear(credencial("beto"), op_beto()))
  ok("15h visitando: la huella se guarda para la persona (su huella de usuario) y el log lleva su client_id de casa, no el del cliente",
     n_beto() == antes + 1L && length(LOG) == n_log + 1L && identical(LOG[[length(LOG)]]$action, "registrar_huella") &&
       identical(LOG[[length(LOG)]]$user, "beto") && identical(LOG[[length(LOG)]]$client_id, "hd-admin") &&
       identical(LOG[[length(LOG)]]$viewer_home_client_id, "hd-admin") &&
       !any(grepl("cliente9", unlist(LOG[[length(LOG)]]), fixed = TRUE)) &&
       !any(grepl("cliente9", unlist(MEM$t), fixed = TRUE)))
}))
ok("15i abrir() (la línea de Ajustes) abre la misma ventana, también visitando", isTRUE(abrio))
ok("15k visitando, la ventana dice que la huella es para su cuenta, con su usuario",
   grepl('id="proxy1-visita"', VENTANA, fixed = TRUE) &&
     grepl("cuentas.passkey.visita Beto", VENTANA, fixed = TRUE))
VENTANA <- ""
.atrapar(shiny::testServer(passkeys_server, args = ARGS(), { session$returned$abrir() }))
ok("15l en casa la ventana no trae esa línea", grepl("cuentas.passkey.texto", VENTANA, fixed = TRUE) &&
     !grepl("visita", VENTANA, fixed = TRUE))
rm(showModal); tr <- tr_clave
apagado <- NA
con_env(c(HOPDESK_PASSKEY_RP = ""), .atrapar(shiny::testServer(passkeys_server, args = ARGS(), {
  apagado <<- session$returned$abrir()
})))
ok("15j con la función apagada abrir() no abre nada", isFALSE(apagado))

cat("-- 16. app.R y www/passkeys.js --\n")
APP <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
JS  <- paste(readLines("www/passkeys.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
pos <- function(x) regexpr(x, APP, fixed = TRUE)[1]
ok("16a ui(): ?passkey_reto= y ?passkey= antes de la entrada por pase y de secured_ui",
   pos('query[["passkey_reto"]]') > 0 && pos('query[["passkey"]]') > 0 &&
     pos('query[["passkey"]]') < pos("tok_sesion_vigente(gsub(") && pos('query[["passkey_reto"]]') < pos("tok_sesion_vigente(gsub("))
ok("16b el botón de entrada y su «?» solo se dibujan con passkeys_activo()",
   grepl('if (isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) tagList(\n      passkeys_fila_entrada(tags$button(id = "hd-passkey-entrar"', APP, fixed = TRUE) &&
     lengths(regmatches(APP, gregexpr("passkeys_fila_entrada(", APP, fixed = TRUE))) == 1L)
# The «?»: the first-time steps, in es and en, shown and hidden in the browser.
# (the file fakes tr(); the real dictionary lives apart, in I18N)
I18N <- new.env(); sys.source("R/i18n.R", envir = I18N)
fila <- function(idioma) {
  f <- passkeys_fila_entrada; e <- new.env(parent = environment(f))
  e$tr <- function(clave, ...) I18N$tr(clave, ..., idioma = idioma)
  environment(f) <- e
  as.character(f(tags$button(id = "hd-passkey-entrar", "x")))
}
F_ES <- fila("es"); F_EN <- fila("en")
claves_ayuda <- paste0("cuentas.passkey.ayuda.", c("abrir", "titulo", "paso1", "paso2", "paso3", "paso4", "dispositivo"))
ok("16g el «?» va junto al botón: la misma fila, el botón primero, y abre los pasos sin ventana",
   grepl('class="hd-passkey-fila"', F_ES, fixed = TRUE) &&
     regexpr('id="hd-passkey-entrar"', F_ES, fixed = TRUE) < regexpr('id="hd-passkey-ayuda-boton"', F_ES, fixed = TRUE) &&
     grepl('aria-controls="hd-passkey-ayuda"', F_ES, fixed = TRUE) && grepl('aria-expanded="false"', F_ES, fixed = TRUE) &&
     grepl('<div id="hd-passkey-ayuda" hidden>', F_ES, fixed = TRUE) && !grepl("modal|data-hd-espera", sub('id="hd-passkey-entrar".*?</button>', "", F_ES)))
ok("16h los cuatro pasos y la línea de cada dispositivo, en es",
   lengths(regmatches(F_ES, gregexpr("<li>", F_ES, fixed = TRUE))) == 4L &&
     grepl("Entra con tu contraseña.", F_ES, fixed = TRUE) &&
     grepl("Abre ☰ y elige «Huella o Face ID».", F_ES, fixed = TRUE) &&
     grepl("usa «Entrar con huella o Face ID» en este dispositivo", F_ES, fixed = TRUE) &&
     grepl("se registra en cada dispositivo", F_ES, fixed = TRUE))
ok("16i las mismas claves existen en es y en, y la fila en inglés no trae texto en español",
   all(claves_ayuda %in% names(I18N$i18n_dict("es"))) && all(claves_ayuda %in% names(I18N$i18n_dict("en"))) &&
     grepl("Sign in with your password.", F_EN, fixed = TRUE) && grepl("“Fingerprint or Face ID”", F_EN, fixed = TRUE) &&
     !grepl("contraseña|dispositivo|huella", F_EN))
ok("16j la fila solo se muestra donde passkeys.js marca la página (html.hd-passkey-si), igual que el botón",
   grepl(".hd-passkey-fila{display:none;", F_ES, fixed = TRUE) && grepl("html.hd-passkey-si .hd-passkey-fila{display:flex}", F_ES, fixed = TRUE) &&
     grepl("classList.add('hd-passkey-si')", JS, fixed = TRUE))
ok("16c passkeys.js se carga en la página de entrada y en la app", lengths(regmatches(APP, gregexpr('passkeys.js?v=', APP, fixed = TRUE))) == 2L)
ok("16d passkeys.js no escribe en la consola", !grepl("console\\.", JS))
ok("16e passkeys.js registra hdPasskeyCrear y hdPasskeyFirmar", grepl("'hdPasskeyCrear'", JS, fixed = TRUE) && grepl("'hdPasskeyFirmar'", JS, fixed = TRUE))
ok("16f el botón de ☰ se ofrece también al visitar un cliente",
   grepl('\n      passkeys_boton(NS("pk"))', APP, fixed = TRUE) && !grepl("in_jump) passkeys_boton", APP, fixed = TRUE))
# Whose account: current_user_info() is built from the sign-in (res_auth) and
# never from the visit; the module gets exactly that, and nothing about the visit.
MOD <- paste(grep("^\\s*#", readLines("R/passkeys_modulo.R", warn = FALSE, encoding = "UTF-8"), value = TRUE, invert = TRUE), collapse = "\n")   # code, no comments
cui <- regmatches(APP, regexpr("current_user_info <- reactive\\(\\{.*?\n  \\}\\)", APP))
ok("16k el módulo recibe current_user_info(), que sale de la entrada y nunca de la visita",
   length(cui) == 1L && grepl("res_auth$client_id", cui, fixed = TRUE) &&
     !grepl("jump_client_id|effective_client_id|home_client_id", cui) &&
     grepl('passkeys <- passkeys_server("pk", usuario = current_user_info,\n', APP, fixed = TRUE) &&
     # visitando() only draws the dialog's line: used once, there
     lengths(regmatches(MOD, gregexpr("visitando()", MOD, fixed = TRUE))) == 1L &&
     grepl('if (isTRUE(tryCatch(visitando(), error = function(e) FALSE)))\n          tags$p(class = "alert alert-info py-2 small", id = ns("visita"),', MOD, fixed = TRUE))
# The line's text, with the user, in es and en
I18N_V <- new.env(); sys.source("R/i18n.R", envir = I18N_V)
ok("16m «para tu cuenta (usuario X)» en es y en, con el usuario",
   grepl("para tu cuenta (usuario Beto)", I18N_V$tr("cuentas.passkey.visita", usuario = "Beto", idioma = "es"), fixed = TRUE) &&
     grepl("for your account (user Beto)", I18N_V$tr("cuentas.passkey.visita", usuario = "Beto", idioma = "en"), fixed = TRUE))
ok("16l Ajustes abre el mismo diálogo: shared$passkeys_abrir = lo que devuelve el módulo",
   grepl("passkeys_abrir    = passkeys$abrir,", APP, fixed = TRUE))

cat("-- 14. nada sensible en las salidas (condición 3) --\n")
sensibles <- c(CFG$llave, r1$firma, r1$cdj, r1$ad, .pk_b64u(ANA$spki), como_query(r1), "tok-prueba-", "HASH-NO-DEBE-SALIR",
               .pk_huella("ana", CFG$llave))
log_txt <- paste(capture.output(str(LOG)), collapse = "\n")
ok("14a stderr: ningún mensaje lleva la llave, una respuesta, una llave pública, un token o una huella",
   length(MENSAJES) > 10L && !any(vapply(sensibles, function(s) any(grepl(s, MENSAJES, fixed = TRUE)), logical(1))))
ok("14b log_action: tampoco", !any(vapply(sensibles, function(s) grepl(s, log_txt, fixed = TRUE), logical(1))))
ok("14c los mensajes dicen [PASSKEY] y el motivo, sin usuario", all(grepl("^\\[(PASSKEY|PASE|AWS1)\\]", MENSAJES)) &&
   !any(grepl("\\b(ana|beto)\\b", MENSAJES)))

cat("-- 17. Permisos y Usuarios (R/tiers_module.R; revisión del INTEGRADOR) --\n")
source("R/i18n.R"); source("R/tier_registry.R"); source("R/permisos.R")
local({
  ex <- parse("R/tiers_module.R", keep.source = FALSE)
  es <- vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                 is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")), logical(1))
  for (e in ex[es]) eval(e, globalenv())
})
if (!exists(".tier_color")) .tier_color <- function(t) nivel_color(t)
fila_ed <- data.frame(username = "ana", tier = niveles_cliente()[1], permisos = "{}", allowed_clients = NA_character_,
                      stringsAsFactors = FALSE)
editor <- function(...) as.character(.tiers_perm_editor_ui(shiny::NS("t"), fila_ed, viewer_tier = nivel_tope(), registry = NULL, ...))
ok("17a editor con 2 huellas y permiso de guardar: la cuenta y «Quitar huellas»",
   grepl('id="t-quitar_huellas"', editor(huellas = 2L), fixed = TRUE) && grepl(tr("niveles.usuarios.editor.huellas", n = "2"), editor(huellas = 2L), fixed = TRUE))
ok("17b apagado o tabla ilegible (NA): nada", !grepl("quitar_huellas", editor(huellas = NA_integer_), fixed = TRUE))
ok("17c sin huellas (0): nada", !grepl("quitar_huellas", editor(huellas = 0L), fixed = TRUE))
ok("17d quien no puede guardar: nada", !grepl("quitar_huellas", editor(huellas = 2L, puede_guardar = FALSE), fixed = TRUE))
TIERS <- paste(readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
cuerpo <- function(evento) { i <- regexpr(paste0("observeEvent(input$", evento, ","), TIERS, fixed = TRUE)[1]
  if (i < 0) "" else substr(TIERS, i, i + 1500L) }
q <- cuerpo("quitar_huellas"); f <- cuerpo("cfg_reauth_firma"); h <- cuerpo("btn_cfg_reauth_huella")
ok("17e Quitar huellas: edicion_negada() antes de passkey_quitar(), y quita la cuenta editada (no un input)",
   regexpr('edicion_negada("quitar_huellas"', q, fixed = TRUE) > 0 &&
     regexpr('edicion_negada("quitar_huellas"', q, fixed = TRUE) < regexpr("passkey_quitar(objetivo, NULL)", q, fixed = TRUE) &&
     grepl('objetivo <- usuarios[["username"]][idx]', q, fixed = TRUE))
ok("17f Permisos con huella: puede_editar() antes de passkey_confirmar(), con el usuario de la sesión",
   regexpr("isTRUE(puede_editar())", f, fixed = TRUE) > 0 &&
     regexpr("isTRUE(puede_editar())", f, fixed = TRUE) < regexpr("passkey_confirmar(cfg_usuario(), r)", f, fixed = TRUE) &&
     grepl("tier_config_locked(FALSE)", f, fixed = TRUE) && grepl("isTRUE(puede_editar())", h, fixed = TRUE) &&
     grepl('passkey_opciones_firma("permisos", cfg_usuario()', h, fixed = TRUE))
ok("17g la clave de la bitácora de edicion_negada existe", nzchar(tr("niveles.log.accion.quitar_huellas")) &&
   !identical(tr("niveles.log.accion.quitar_huellas"), "niveles.log.accion.quitar_huellas"))

cat("-- 18. la escritura condicional común (.tabla_admin_modificar, R/sesion_pase.R) --\n")
# A fake S3 with ETags: the read remembers the ETag it saw; the write carries
# it as If-Match and gets a 412 when someone wrote in between.
ST <- new.env()
st_reiniciar <- function(obj) { ST$obj <- obj; ST$etag <- 1L; ST$leida <- NA; ST$escrituras <- 0L; ST$antes <- NULL; ST$conflictos <- 0L; ST$falla <- FALSE }
.s3_key <- function(key, client_id) paste0(client_id, "/", key)
.s3_bucket <- function() "bucket-de-prueba"
s3_op_abrir <- function() function() invisible(NULL)
.s3_leer_para_escribir <- function(key, client_id) { ST$leida <- ST$etag; ST$obj }
s3_condicion_cabeceras <- function(full_key) list(`If-Match` = ST$leida)
s3_es_412 <- function(e, cab = NULL) inherits(e, "c412")
guardar_f <- function(objeto, full_key, cab) {
  if (!is.null(ST$antes)) { f <- ST$antes; ST$antes <- NULL; f() }       # another process, right here
  if (ST$conflictos > 0L) { ST$conflictos <- ST$conflictos - 1L; ST$etag <- ST$etag + 1L }
  if (ST$falla) stop("S3 no responde")
  if (!identical(cab$`If-Match`, ST$etag)) stop(structure(class = c("c412", "error", "condition"), list(message = "412")))
  ST$obj <- objeto; ST$etag <- ST$etag + 1L; ST$escrituras <- ST$escrituras + 1L; invisible(TRUE)
}
mod_real <- function(cambio) .tabla_admin_modificar(PASSKEY_TABLA_KEY, .pk_completar, cambio, guardar = guardar_f)
agrega <- function(t) { t$usados <- rbind(t$usados, data.frame(reto = "r1", hora = .pk_utc(T0), stringsAsFactors = FALSE)); t }
st_reiniciar(.pk_completar(NULL))
ok("18a escribe una vez: TRUE", isTRUE(.atrapar(mod_real(agrega))) && ST$escrituras == 1L && "r1" %in% ST$obj$usados$reto)
ok("18b sin cambios: TRUE y no escribe", isTRUE(.atrapar(mod_real(function(t) t))) && ST$escrituras == 1L)
ok("18c cambio() devuelve NULL: FALSE y no escribe", identical(.atrapar(mod_real(function(t) NULL)), FALSE) && ST$escrituras == 1L)
st_reiniciar(.pk_completar(NULL)); ST$conflictos <- 1L
ok("18d un 412: relee, vuelve a correr cambio() y escribe", isTRUE(.atrapar(mod_real(agrega))) && ST$escrituras == 1L)
st_reiniciar(.pk_completar(NULL)); ST$conflictos <- PASE_INTENTOS
ok("18e 412 en todos los intentos: FALSE", identical(.atrapar(mod_real(agrega)), FALSE) && ST$escrituras == 0L)
st_reiniciar(.pk_completar(NULL)); ST$falla <- TRUE
ok("18f S3 falla (no es 412): FALSE", identical(.atrapar(mod_real(agrega)), FALSE))
# Condition 1 on the real writer: two processes spend the same answer.
st_reiniciar(.pk_completar(MEM$t))
C18 <- credencial("ana"); MEM$t <- .pk_completar(ST$obj); registrar(C18); ST$obj <- .pk_completar(MEM$t)
r18 <- firmar(C18, op_entrar())
v18 <- passkey_verificar_firma(.pk_respuesta(r18), .pk_completar(ST$obj), CFG, "entrar", NULL, T0 + 60)
base18 <- ST$obj
ST$antes <- function() { ST$obj <- agrega(ST$obj); ST$obj$usados$reto[nrow(ST$obj$usados)] <- v18$reto; ST$etag <- ST$etag + 1L }
ok("18g otro proceso gasta el reto entre la lectura y la escritura: el 412 relee, lo ve gastado y no entra",
   isTRUE(v18$ok) && identical(.atrapar(.pk_gastar(v18, CFG, T0 + 60, mod_real)), FALSE))
st_reiniciar(base18)
ok("18h sin el otro proceso, el mismo gasto pasa una vez y la segunda no",
   isTRUE(.atrapar(.pk_gastar(v18, CFG, T0 + 60, mod_real))) && identical(.atrapar(.pk_gastar(v18, CFG, T0 + 60, mod_real)), FALSE))
ok("18i el pase usa la misma escritura (.pase_tabla_modificar)", grepl(".tabla_admin_modificar(PASE_TABLA_KEY", paste(deparse(.pase_tabla_modificar), collapse = ""), fixed = TRUE))

cat("-- 19. tope de intentos de ?passkey= sin sesión --\n")
reiniciar(); cuenta_normal(); .pk_intentos_reiniciar()
TB <- T0 + 86400
A19 <- credencial("ana"); registrar(A19, TB)
LEIDAS <- 0L
PZ19 <- PZ; PZ19$leer <- function() { LEIDAS <<- LEIDAS + 1L; leer_f() }
IP_X <- "203.0.113.7"; IP_Y <- "198.51.100.9"
de <- function(resp, ip, ahora) {
  r <- .atrapar(passkey_entrar(list(QUERY_STRING = como_query(resp), HTTP_COOKIE = "", HTTP_X_FORWARDED_FOR = ip,
                                    REMOTE_ADDR = "10.0.0.1"), ahora, PZ19, Registro(), CFG))
  identical(r$status, 302L) && grepl("token=", r$headers$Location)
}
mala <- function(ahora) firmar(A19, op_entrar(ahora), alterar = "firma")
buena <- function(ahora) firmar(A19, op_entrar(ahora))
ok("19a basura sin un reto nuestro vigente: no lee la tabla ni cuenta", {
  LEIDAS <- 0L
  r <- mala(TB); r$cdj <- .pk_b64u(client_data("webauthn.get", .pk_b64u(charToRaw("x.y"))))
  for (i in 1:8) de(r, IP_X, TB)
  vieja <- mala(TB - 600)
  for (i in 1:8) de(vieja, IP_X, TB)
  LEIDAS == 0L && !length(.pk_intentos$filas) && .pk_intentos$en_minuto == 0L })
ok("19b 5 firmas malas de un origen: las 5 leen la tabla y cuentan", {
  LEIDAS <- 0L; for (i in 1:5) de(mala(TB), IP_X, TB)
  LEIDAS == 5L && .pk_espera(.pk_origen(list(HTTP_X_FORWARDED_FOR = IP_X, REMOTE_ADDR = "10.0.0.1")), TB) == 30 })
ok("19c en la espera: ni una firma buena entra, sin leer la tabla y sin alargar la espera", {
  LEIDAS <- 0L; o <- .pk_origen(list(HTTP_X_FORWARDED_FOR = IP_X, REMOTE_ADDR = "10.0.0.1"))
  !de(buena(TB + 10), IP_X, TB + 10) && !de(mala(TB + 20), IP_X, TB + 20) && LEIDAS == 0L &&
    .pk_espera(o, TB + 20) == 10 && any(grepl("entry refused: espera", MENSAJES, fixed = TRUE)) })
ok("19d otro origen no espera", de(buena(TB + 10), IP_Y, TB + 10))
ok("19e al terminar la espera, una falla sube la escalera a 2 min", {
  de(mala(TB + 31), IP_X, TB + 31)
  o <- .pk_origen(list(HTTP_X_FORWARDED_FOR = IP_X, REMOTE_ADDR = "10.0.0.1"))
  .pk_espera(o, TB + 31) == 120 && !de(buena(TB + 100), IP_X, TB + 100) })
ok("19f ... luego 10 min y 30 min, y se queda en 30 min", {
  o <- .pk_origen(list(HTTP_X_FORWARDED_FOR = IP_X, REMOTE_ADDR = "10.0.0.1"))
  de(mala(TB + 200), IP_X, TB + 200); e1 <- .pk_espera(o, TB + 200)
  de(mala(TB + 900), IP_X, TB + 900); e2 <- .pk_espera(o, TB + 900)
  de(mala(TB + 2800), IP_X, TB + 2800); e3 <- .pk_espera(o, TB + 2800)
  e1 == 600 && e2 == 1800 && e3 == 1800 })
ok("19g una firma buena después de la espera entra y limpia el origen", {
  t <- TB + 2800 + 1801; o <- .pk_origen(list(HTTP_X_FORWARDED_FOR = IP_X, REMOTE_ADDR = "10.0.0.1"))
  de(buena(t), IP_X, t) && is.null(.pk_intentos$filas[[o]]) })
ok("19h la tabla ilegible no cuenta como falla", {
  .pk_intentos_reiniciar(); MEM$falla_leer <- TRUE
  for (i in 1:8) de(buena(TB), IP_X, TB)
  MEM$falla_leer <- FALSE
  !length(.pk_intentos$filas) && de(buena(TB), IP_X, TB) })
ok("19i el tope del proceso: 30 fallas en un minuto, de 30 orígenes, y el siguiente espera aunque sea nuevo", {
  .pk_intentos_reiniciar()
  for (i in 1:30) de(mala(TB), paste0("192.0.2.", i), TB)
  LEIDAS <- 0L
  dentro <- de(buena(TB + 30), "192.0.2.200", TB + 30)
  !dentro && LEIDAS == 0L && de(buena(TB + 61), "192.0.2.200", TB + 61) })
ok("19j un origen se olvida a las 24 h y hay a lo más PASSKEY_MAX_ORIGENES", {
  .pk_intentos_reiniciar()
  .pk_fallo("viejo", TB); .pk_fallo("nuevo", TB + 86401)
  olvido <- is.null(.pk_intentos$filas[["viejo"]]) && !is.null(.pk_intentos$filas[["nuevo"]])
  tope <- PASSKEY_MAX_ORIGENES; PASSKEY_MAX_ORIGENES <<- 3L; .pk_intentos_reiniciar()
  for (i in 1:5) .pk_fallo(paste0("o", i), TB + i * 100)
  quedan <- names(.pk_intentos$filas); PASSKEY_MAX_ORIGENES <<- tope
  olvido && identical(sort(quedan), c("o3", "o4", "o5")) })
ok("19k la memoria y los mensajes no llevan la dirección", {
  .pk_intentos_reiniciar(); for (i in 1:6) de(mala(TB), IP_X, TB)
  txt <- paste(c(capture.output(str(as.list(.pk_intentos))), MENSAJES), collapse = "\n")
  !grepl(IP_X, txt, fixed = TRUE) && !grepl("10.0.0.1", txt, fixed = TRUE) && !grepl(IP_Y, txt, fixed = TRUE) })
ok("19l entrar sin cabeceras de dirección también tiene su origen", nchar(.pk_origen(list())) == 16L)
.pk_intentos_reiniciar()

cat("-- 20. el conteo de huellas del editor de Usuarios (nota del INTEGRADOR) --\n")
LEC20 <- 0L; ACT20 <- TRUE; RELOJ20 <- TB; FALLA20 <- FALSE
conteo <- .pk_conteo_memo(leer = function() { LEC20 <<- LEC20 + 1L; if (FALLA20) NULL else leer_f() },
                          activo = function() ACT20, reloj = function() RELOJ20)
ok("20a la misma cuenta, la misma versión, dentro del minuto: una sola lectura", {
  a <- conteo("ana", 0L); b <- conteo("Ana ", 0L); c <- conteo("ana", 0L)
  a == 1L && b == 1L && c == 1L && LEC20 == 1L })
ok("20b otra cuenta: lee otra vez", { conteo("beto", 0L) == 0L && LEC20 == 2L })
ok("20c otra versión (Quitar huellas): lee otra vez", { conteo("beto", 0L); n <- LEC20; conteo("beto", 1L); LEC20 == n + 1L })
ok("20d pasado el minuto: lee otra vez", { n <- LEC20; RELOJ20 <- TB + 61; conteo("beto", 1L); LEC20 == n + 1L })
ok("20e una lectura fallida da NA y no se guarda", {
  FALLA20 <- TRUE; RELOJ20 <- TB + 200; x <- conteo("ana", 1L); FALLA20 <- FALSE; n <- LEC20
  y <- conteo("ana", 1L); is.na(x) && y == 1L && LEC20 == n + 1L })
ok("20f apagado: NA sin leer", { ACT20 <- FALSE; n <- LEC20; x <- conteo("ana", 1L); ACT20 <- TRUE; is.na(x) && LEC20 == n })
ok("20g el editor de Usuarios cuenta con .pk_conteo_memo() y la versión, sin leer passkeys.rds él mismo",
   grepl("huellas_conteo <- .pk_conteo_memo()", TIERS, fixed = TRUE) &&
     grepl("huellas_de <- function(usuario) huellas_conteo(usuario, huellas_version())", TIERS, fixed = TRUE) &&
     length(gregexpr("huellas_de <- ", TIERS, fixed = TRUE)[[1]]) == 1L)

cat("-- 21. multifirma: firmar un contexto exacto --\n")
reiniciar(); cuenta_normal(); MENSAJES <- character()
ANA_MF <- credencial("ana"); BETO_MF <- credencial("beto")
invisible(registrar(ANA_MF)); invisible(registrar(BETO_MF))
CTX_A <- as.character(openssl::sha256("solicitud A")); CTX_B <- as.character(openssl::sha256("solicitud B"))
op_mf <- function(u = "ana", ctx = CTX_A, ahora = T0 + 60)
  passkey_opciones_firma("multifirma", u, contexto = ctx, CFG, .pk_completar(MEM$t), ahora)
op_perm <- function(u = "ana", ahora = T0 + 60) passkey_opciones_firma("permisos", u, CFG, .pk_completar(MEM$t), ahora)
campos <- function(op) { t <- rawToChar(.pk_unb64u(op$challenge))
  list(texto = t, v = strsplit(rawToChar(.pk_unb64u(strsplit(t, ".", fixed = TRUE)[[1]][1])), "|", fixed = TRUE)[[1]]) }
conf_mf <- function(resp, ctx = CTX_A, u = "ana", ahora = T0 + 60, pz = PZ)
  .atrapar(passkey_confirmar_multifirma(u, resp, ctx, CFG, ahora, pz))
ok("21a el reto va ligado a ana y al contexto, lista solo sus credenciales y cabe en 512", {
  op <- op_mf(); c <- campos(op); ids <- vapply(op$allowCredentials, `[[`, "", "id")
  identical(c$v[3], paste0("multifirma:", CTX_A)) && identical(c$v[4], .pk_huella("ana", CFG$llave)) &&
    nchar(c$texto) <= 512L && identical(ids, .pk_b64u(ANA_MF$id)) && identical(op$userVerification, "required") })
ok("21b firma con el contexto A, confirmar con A: TRUE", conf_mf(firmar(ANA_MF, op_mf())))
ok("21c (d) el mismo reto dos veces: la segunda FALSE", {
  r <- firmar(ANA_MF, op_mf()); a <- conf_mf(r); b <- conf_mf(r); a && !b })
ok("21d (a) firmado para A, confirmado con B: FALSE y el reto sigue sin gastar", {
  r <- firmar(ANA_MF, op_mf(ctx = CTX_A)); n <- nrow(MEM$t$usados)
  no <- !conf_mf(r, ctx = CTX_B); no && nrow(MEM$t$usados) == n && conf_mf(r, ctx = CTX_A) })
ok("21e (a) firmado para B, confirmado con A: FALSE", !conf_mf(firmar(ANA_MF, op_mf(ctx = CTX_B)), ctx = CTX_A))
ok("21f (b) un reto de permisos no pasa como multifirma", !conf_mf(firmar(ANA_MF, op_perm())))
ok("21g (b) un reto de multifirma no pasa como permisos", {
  r <- firmar(ANA_MF, op_mf()); !.atrapar(passkey_confirmar("ana", r, CFG, T0 + 60, PZ)) && conf_mf(r) })
ok("21h (b) un reto de entrar no pasa como multifirma", !conf_mf(firmar(ANA_MF, op_entrar())))
ok("21i (c) el reto de beto, firmado por ana y confirmado como ana: FALSE", !conf_mf(firmar(ANA_MF, op_mf("beto"))))
ok("21j (c) el reto de ana, confirmado como beto (con la firma de ana o la de beto): FALSE", {
  op <- op_mf("ana"); !conf_mf(firmar(ANA_MF, op), u = "beto") && !conf_mf(firmar(BETO_MF, op), u = "beto") })
ok("21k (c) el reto de ana firmado con la credencial de beto: FALSE (otra_persona)", {
  op <- op_mf("ana")
  identical(passkey_verificar_firma(.pk_respuesta(firmar(BETO_MF, op)), .pk_completar(MEM$t), CFG,
                                    paste0("multifirma:", CTX_A), "ana", T0 + 60)$motivo, "otra_persona") &&
    !conf_mf(firmar(BETO_MF, op)) })
ok("21l (e) sin contexto o con uno malformado: opciones NULL", {
  malos <- list(NULL, "", NA_character_, toupper(CTX_A), substr(CTX_A, 1, 63), paste0(CTX_A, "0"),
                paste0(substr(CTX_A, 1, 63), "g"), c(CTX_A, CTX_B), 123, paste0(substr(CTX_A, 1, 62), "|x"))
  all(vapply(malos, function(x) is.null(passkey_opciones_firma("multifirma", "ana", CFG, .pk_completar(MEM$t), T0 + 60, x)),
             logical(1))) })
ok("21m (e) sin usuario: opciones NULL, y passkey_reto tampoco lo firma",
   is.null(op_mf(NULL)) && is.null(passkey_reto("multifirma", NULL, CFG, T0, CTX_A)) &&
     is.null(passkey_reto("multifirma", "ana", CFG, T0)))
ok("21n entrar y permisos no aceptan contexto", {
  is.null(passkey_opciones_firma("entrar", NULL, CFG, NULL, T0 + 60, CTX_A)) &&
    is.null(passkey_opciones_firma("permisos", "ana", CFG, NULL, T0 + 60, CTX_A)) &&
    is.null(passkey_reto("registro", "ana", CFG, T0, CTX_A)) })
ok("21o entrar, registro y permisos firman como antes", {
  e <- campos(op_entrar()); p <- campos(op_perm())
  rg <- campos(passkey_opciones_registro("ana", CFG, .pk_completar(MEM$t), T0 + 60))
  identical(e$v[3:4], c("entrar", "-")) && identical(p$v[3:4], c("permisos", .pk_huella("ana", CFG$llave))) &&
    identical(rg$v[3:4], c("registro", .pk_huella("ana", CFG$llave))) })
ok("21p confirmar con un contexto malformado: FALSE sin leer la tabla", {
  leidas <- 0L; pz <- PZ; pz$leer <- function() { leidas <<- leidas + 1L; leer_f() }
  r <- firmar(ANA_MF, op_mf())
  !conf_mf(r, ctx = toupper(CTX_A), pz = pz) && !conf_mf(r, ctx = NULL, pz = pz) && !conf_mf(r, ctx = NA, pz = pz) &&
    !conf_mf(r, u = NULL, pz = pz) && !conf_mf(r, u = "  ", pz = pz) && leidas == 0L && conf_mf(r) })
ok("21q reto vencido (121 s): FALSE", !conf_mf(firmar(ANA_MF, op_mf(ahora = T0)), ahora = T0 + 121))
ok("21r la cuenta bloqueada: FALSE y el reto no se gasta", {
  r <- firmar(ANA_MF, op_mf()); n <- nrow(MEM$t$usados)
  CUENTA$lock <- data.frame(username = "ana"); no <- !conf_mf(r); cuenta_normal()
  no && nrow(MEM$t$usados) == n })
ok("21s la tabla ilegible o la escritura fallida: FALSE", {
  MEM$falla_leer <- TRUE; a <- conf_mf(firmar(ANA_MF, op_mf())); MEM$falla_leer <- FALSE
  MEM$falla_escribir <- TRUE; b <- conf_mf(firmar(ANA_MF, op_mf())); MEM$falla_escribir <- FALSE
  !a && !b })
ok("21t firma alterada: FALSE", !conf_mf(firmar(ANA_MF, op_mf(), alterar = "firma")))
ok("21u apagado: FALSE", !.atrapar(passkey_confirmar_multifirma("ana", firmar(ANA_MF, op_mf()), CTX_A, NULL, T0 + 60, PZ)))
ok("21v los rechazos dicen Multifirma y el motivo, sin el contexto ni el usuario", {
  mf <- grep("Multifirma refused", MENSAJES, value = TRUE)
  length(mf) >= 8L && all(grepl("^\\[(PASSKEY|PASE|AWS1)\\]", MENSAJES)) &&
    !any(grepl(CTX_A, MENSAJES, fixed = TRUE)) && !any(grepl(CTX_B, MENSAJES, fixed = TRUE)) &&
    !any(grepl("\\b(ana|beto)\\b", MENSAJES)) })

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
