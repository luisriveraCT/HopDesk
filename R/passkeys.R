# =============================================================================
# R/passkeys.R
# Entrar con huella o Face ID: passkeys (WebAuthn) on top of the session pass.
#
# Why: the session pass (R/sesion_pase.R) already spares the password during
# the day; what is left is typing it once a day and again to unlock Permisos.
# A passkey turns that into a touch of the fingerprint or a look of Face ID:
# the phone or laptop keeps a private key behind its biometric, the server
# keeps only the public key (reportes/VEL_passkeys_paso0.md, paso1.md).
#
# Rules (paso 1, approved by the Coordinador 2026-12-23):
#   - OFF unless BOTH the pass key (HOPDESK_PASE_KEY) and the relying party
#     (HOPDESK_PASSKEY_RP, the domain the app is served on; not a secret) are
#     set. The RP is configuration, never read from the request. The expected
#     origin is https://<RP>; HOPDESK_PASSKEY_ORIGEN overrides it (dev:
#     http://localhost:<port> -- an IP is never a valid RP ID);
#   - no CBOR: the browser hands over the public key as SPKI DER
#     (getPublicKey()) and its algorithm (-7 ES256, -257 RS256); openssl
#     verifies the signature over authenticatorData || SHA-256(clientDataJSON).
#     A bad signature makes openssl::signature_verify() THROW: any error is
#     "no";
#   - the challenge is signed text (HMAC with the pass key): random|time|
#     purpose|fingerprint, valid PASSKEY_RETO_S, ONE use: marked used in the
#     table with a conditional PUT BEFORE anything is granted; a conflict
#     reads again and, if it is already used there, the answer is no; a write
#     that fails is a no (Coordinador, condition 1);
#   - who signs in: the userHandle carries the user name (UTF-8, at most
#     PASSKEY_USUARIO_MAX bytes); its HMAC fingerprint must be the one of the
#     credential's row, so another person's valid credential is refused
#     (condition 2). The table never stores names as text;
#   - each use reads the account again (auth_entrada(), the emergency lock)
#     and a passkey registered before the account's password_changed_at is
#     refused: changing the password drops every passkey (paso 1, decision 2);
#   - the signature counter must go up, except when the device always sends
#     0 (synced passkeys of Apple and Google);
#   - nothing sensitive leaves: never the answer, the key or a token in
#     stderr, log_action or test output (condition 3). Messages say
#     "[PASSKEY]" and the reason only.
#
# Storage: hd-admin/passkeys.rds = list(llaves = one row per passkey,
# usados = the challenges already spent, kept PASSKEY_USADOS_S). Conditional
# PUTs of its own (.tabla_admin_modificar, R/sesion_pase.R), never .s3_write().
# =============================================================================

PASSKEY_RP_ENV      <- "HOPDESK_PASSKEY_RP"
PASSKEY_ORIGEN_ENV  <- "HOPDESK_PASSKEY_ORIGEN"
PASSKEY_TABLA_KEY   <- "passkeys.rds"
PASSKEY_RETO_S      <- 120
PASSKEY_USADOS_S    <- 2 * 3600
PASSKEY_MAX_CHARS   <- 4096L   # a ?passkey= longer than this is refused unread
PASSKEY_USUARIO_MAX <- 64L     # WebAuthn's user.id limit, in bytes
PASSKEY_ALGS        <- c(-7L, -257L)
PASSKEY_PROPOSITOS  <- c("entrar", "registro", "permisos", "multifirma")
# "multifirma" signs one exact thing: its context, the sha256 (64 lowercase
# hex) of what is being approved, travels inside the challenge.
PASSKEY_CONTEXTO_RE <- "^[0-9a-f]{64}$"
# The attempt limit for ?passkey= (see «The attempt limit» below).
PASSKEY_FALLOS_N      <- 5L
PASSKEY_ESPERAS_S     <- c(30, 120, 600, 1800)
PASSKEY_FALLOS_MINUTO <- 30L
PASSKEY_OLVIDO_S      <- 24 * 3600
PASSKEY_MAX_ORIGENES  <- 5000L
PASSKEY_CONTEO_S      <- 60   # the Usuarios editor's count of passkeys

# ── Configuration ────────────────────────────────────────────────────────────
.pk_rp <- function() {
  r <- tolower(trimws(Sys.getenv(PASSKEY_RP_ENV, "")))
  if (!nzchar(r) || !grepl("^[a-z0-9]([a-z0-9.-]*[a-z0-9])?$", r) || grepl("^[0-9.]+$", r)) return(NULL)
  r
}
# list(llave, rp, origen), or NULL when the feature is off. Never printed.
.pk_cfg <- function() {
  llave <- tryCatch(.pase_llave(), error = function(e) NULL)
  rp <- .pk_rp()
  if (is.null(llave) || is.null(rp)) return(NULL)
  o <- trimws(Sys.getenv(PASSKEY_ORIGEN_ENV, ""))
  list(llave = llave, rp = rp, origen = if (nzchar(o)) o else paste0("https://", rp))
}
passkeys_activo <- function() !is.null(.pk_cfg())

# ── Sign-in page: the button and its «?» ────────────────────────────────────
# The first time there is no passkey yet, so «Entrar con huella o Face ID»
# answers "no matching passkeys". The «?» next to it shows the steps to
# register one (password first, then ☰ › «Huella o Face ID»). It shows and
# hides them in the browser: no dialog, nothing on the server. The row is
# shown only where www/passkeys.js marks the page (html.hd-passkey-si), the
# same moment it shows the button; app.R draws it only when passkeys_activo().
passkeys_fila_entrada <- function(boton) {
  abrir <- tr("cuentas.passkey.ayuda.abrir")
  tags$div(class = "hd-passkey-fila",
    tags$style(HTML(paste0(
      ".hd-passkey-fila{display:none;flex-wrap:wrap;align-items:center;gap:6px;margin-top:10px}",
      "html.hd-passkey-si .hd-passkey-fila{display:flex}",
      ".hd-passkey-fila #hd-passkey-entrar{flex:1 1 0;min-width:0}",
      # Used once in a lifetime: small and quiet, next to the button (24 px,
      # the smallest target WCAG 2.2 asks for), brighter on hover or focus.
      "#hd-passkey-ayuda-boton{flex:0 0 auto;width:24px;height:24px;min-height:0;padding:0;border-radius:50%;",
      "background:transparent;border:1px solid var(--hd-acceso-texto-2);color:var(--hd-acceso-texto-2);",
      "font-size:0.72rem;font-weight:400;line-height:1;opacity:0.55}",
      "#hd-passkey-ayuda-boton:hover,#hd-passkey-ayuda-boton:focus-visible,#hd-passkey-ayuda-boton[aria-expanded=true]{opacity:1}",
      "#hd-passkey-ayuda{flex:1 0 100%;font-size:0.8rem;line-height:1.45;color:var(--hd-acceso-texto-2);",
      "border-left:2px solid var(--hd-acceso-oro);padding:4px 0 4px 10px;scroll-margin-bottom:16px}",
      "#hd-passkey-ayuda p{margin:0 0 4px}#hd-passkey-ayuda ol{margin:0 0 4px;padding-left:1.2em}"))),
    boton,
    tags$button(id = "hd-passkey-ayuda-boton", type = "button", class = "btn",
      title = abrir, `aria-label` = abrir,
      `aria-expanded` = "false", `aria-controls` = "hd-passkey-ayuda",
      onclick = paste0("var a=document.getElementById('hd-passkey-ayuda');a.hidden=!a.hidden;",
                       "this.setAttribute('aria-expanded',a.hidden?'false':'true');",
                       "if(!a.hidden)a.scrollIntoView({block:'nearest'});"),   # a short screen: the steps fall below the fold
      "?"),
    tags$div(id = "hd-passkey-ayuda", hidden = NA,
      tags$p(tags$strong(tr("cuentas.passkey.ayuda.titulo"))),
      tags$ol(
        tags$li(tr("cuentas.passkey.ayuda.paso1")),
        tags$li(tr("cuentas.passkey.ayuda.paso2", boton = tr("cuentas.passkey.boton"))),
        tags$li(tr("cuentas.passkey.ayuda.paso3")),
        tags$li(tr("cuentas.passkey.ayuda.paso4", entrar = tr("cuentas.passkey.entrar")))),
      tags$p(tr("cuentas.passkey.ayuda.dispositivo"))))
}

# ── Bytes ────────────────────────────────────────────────────────────────────
.pk_b64u <- function(raw) gsub("=+$", "", chartr("+/", "-_", openssl::base64_encode(raw)))
# raw, or NULL when `s` is not base64url text
.pk_unb64u <- function(s) tryCatch({
  if (!is.character(s) || length(s) != 1L || is.na(s) || !grepl("^[A-Za-z0-9_-]*$", s)) return(NULL)
  s <- chartr("-_", "+/", s)
  s <- paste0(s, strrep("=", (4L - nchar(s) %% 4L) %% 4L))
  r <- openssl::base64_decode(s)
  if (is.raw(r)) r else NULL
}, error = function(e) NULL)
.pk_texto <- function(r) tryCatch(if (is.raw(r)) rawToChar(r) else NULL, error = function(e) NULL)
.pk_sha256 <- function(x) as.raw(unclass(openssl::sha256(x)))
.pk_hmac <- function(texto, llave) as.character(openssl::sha256(enc2utf8(paste0("passkey|", texto)), key = llave))
.pk_igual_hex <- function(a, b) {
  a <- utf8ToInt(a); b <- utf8ToInt(b)
  length(a) == length(b) && sum(bitwXor(a, b)) == 0L
}
.pk_utc <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
.pk_leer_utc <- function(x) {
  x <- as.character(x %||% NA_character_)[1]
  if (is.na(x) || !nzchar(x)) return(as.POSIXct(NA, tz = "UTC"))
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
.pk_huella <- function(usuario, llave) .pase_huella(usuario, llave)

# ── The challenge ────────────────────────────────────────────────────────────
# Text: b64u(random|epoch|purpose|fingerprint or "-") "." hmac. The browser
# signs its UTF-8 bytes; clientDataJSON carries them base64url. For
# "multifirma" the purpose field is "multifirma:<context>", compared whole,
# and the challenge is always bound to a person.
.pk_contexto_ok <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && grepl(PASSKEY_CONTEXTO_RE, x)
.pk_proposito_firmado <- function(proposito, contexto = NULL)
  if (identical(proposito, "multifirma")) paste0("multifirma:", contexto) else proposito
passkey_reto <- function(proposito, usuario = NULL, cfg = .pk_cfg(), ahora = Sys.time(), contexto = NULL) {
  if (is.null(cfg) || !proposito %in% PASSKEY_PROPOSITOS) return(NULL)
  if (identical(proposito, "multifirma")) {
    if (is.null(usuario) || !.pk_contexto_ok(contexto)) return(NULL)
  } else if (!is.null(contexto)) return(NULL)
  h <- if (is.null(usuario)) "-" else .pk_huella(usuario, cfg$llave)
  azar <- paste(as.character(openssl::rand_bytes(16)), collapse = "")
  datos <- .pk_b64u(charToRaw(paste(azar, as.integer(as.numeric(ahora)), .pk_proposito_firmado(proposito, contexto),
                                    h, sep = "|")))
  paste0(datos, ".", .pk_hmac(datos, cfg$llave))
}

# The challenge's id (what the table marks used) when `texto` is a challenge
# of ours, for `proposito`, bound to `huella` (or to nobody: "-"), younger
# than PASSKEY_RETO_S; NULL otherwise.
.pk_reto_verificar <- function(texto, cfg, proposito, huella = "-", ahora = Sys.time()) tryCatch({
  if (!is.character(texto) || length(texto) != 1L || is.na(texto) || nchar(texto) > 512L) return(NULL)
  partes <- strsplit(texto, ".", fixed = TRUE)[[1]]
  if (length(partes) != 2L || !.pk_igual_hex(.pk_hmac(partes[1], cfg$llave), partes[2])) return(NULL)
  v <- strsplit(rawToChar(.pk_unb64u(partes[1])), "|", fixed = TRUE)[[1]]
  if (length(v) != 4L || !identical(v[3], proposito) || !identical(v[4], huella)) return(NULL)
  edad <- as.numeric(ahora) - as.numeric(v[2])
  if (is.na(edad) || edad < -30 || edad > PASSKEY_RETO_S) return(NULL)
  as.character(openssl::sha256(texto))
}, error = function(e) NULL)

# ── clientDataJSON and authenticatorData ─────────────────────────────────────
# The parsed clientDataJSON when its type and origin are the expected ones and
# it is not cross-origin; NULL otherwise.
.pk_client_data <- function(cd, tipo, cfg) tryCatch({
  j <- jsonlite::fromJSON(rawToChar(cd), simplifyVector = FALSE)
  if (!identical(j$type, tipo) || !identical(j$origin, cfg$origen)) return(NULL)
  if (isTRUE(j$crossOrigin)) return(NULL)
  if (!is.character(j$challenge) || length(j$challenge) != 1L) return(NULL)
  j
}, error = function(e) NULL)

# authenticatorData: rpIdHash (32), flags (1), counter (4, big-endian), and
# when AT is set the attested credential data: aaguid (16), credId length (2),
# credId -- read without CBOR (the key itself comes as SPKI).
.pk_auth_data <- function(ad) {
  if (!is.raw(ad) || length(ad) < 37L) return(NULL)
  fl <- as.integer(ad[33])
  r <- list(rp_hash = ad[1:32], up = bitwAnd(fl, 1L) > 0L, uv = bitwAnd(fl, 4L) > 0L,
            at = bitwAnd(fl, 64L) > 0L,
            contador = sum(as.numeric(as.integer(ad[34:37])) * 256^(3:0)), cred_id = NULL)
  if (r$at) {
    if (length(ad) < 55L) return(NULL)
    n <- as.integer(ad[54]) * 256L + as.integer(ad[55])
    if (n < 1L || length(ad) < 55L + n) return(NULL)
    r$cred_id <- ad[56:(55 + n)]
  }
  r
}

# TRUE only when the signature holds; any error (a bad signature THROWS) is FALSE.
.pk_firma_ok <- function(ad, cd, firma, spki) tryCatch({
  llave <- openssl::read_pubkey(spki)
  isTRUE(openssl::signature_verify(c(ad, .pk_sha256(cd)), firma, hash = openssl::sha256, pubkey = llave))
}, error = function(e) FALSE)

# The answer a browser sends: a JSON object, base64url (?passkey=) or already
# a list (Shiny input). Fields b64u: id, cdj (clientDataJSON), ad
# (authenticatorData), and firma + uh (userHandle) to sign in, or spki + alg
# (+ dispositivo) to register. A list of raws, or NULL.
.pk_respuesta <- function(x) tryCatch({
  if (is.character(x)) {
    if (length(x) != 1L || is.na(x) || nchar(x) > PASSKEY_MAX_CHARS) return(NULL)
    x <- jsonlite::fromJSON(rawToChar(.pk_unb64u(x)), simplifyVector = FALSE)
  }
  if (!is.list(x)) return(NULL)
  r <- list()
  for (k in c("id", "cdj", "ad", "firma", "uh", "spki")) {
    v <- x[[k]]
    if (is.null(v)) next
    if (!is.character(v) || length(v) != 1L || nchar(v) > PASSKEY_MAX_CHARS) return(NULL)
    r[[k]] <- .pk_unb64u(v)
    if (is.null(r[[k]])) return(NULL)
  }
  r$id_txt <- .pk_b64u(r$id %||% raw())
  r$alg <- suppressWarnings(as.integer(x$alg %||% NA))
  d <- x$dispositivo
  r$dispositivo <- if (is.character(d) && length(d) == 1L && !is.na(d)) substr(trimws(d), 1L, 60L) else ""
  if (is.null(r$id) || !length(r$id) || is.null(r$cdj) || is.null(r$ad)) return(NULL)
  r
}, error = function(e) NULL)

# ── The table (hd-admin/passkeys.rds) ────────────────────────────────────────
.pk_llaves_schema <- function() data.frame(
  huella = character(), id_credencial = character(), llave_spki = character(),
  alg = integer(), rp = character(), contador = numeric(), dispositivo = character(),
  alta = character(), ultimo_uso = character(), stringsAsFactors = FALSE)
.pk_usados_schema <- function() data.frame(reto = character(), hora = character(), stringsAsFactors = FALSE)
.pk_completar <- function(raw) {
  ajustar <- function(df, s) {
    if (!is.data.frame(df) || !nrow(df)) return(s)
    for (cl in setdiff(names(s), names(df))) df[[cl]] <- NA
    df <- df[, names(s), drop = FALSE]
    for (cl in names(s)) df[[cl]] <- methods::as(df[[cl]], class(s[[cl]]))
    df
  }
  list(llaves = ajustar(if (is.list(raw)) raw$llaves, .pk_llaves_schema()),
       usados = ajustar(if (is.list(raw)) raw$usados, .pk_usados_schema()))
}
# Spent challenges older than PASSKEY_USADOS_S go; so do passkeys of another
# RP (the app moved domain: they can never sign in again, paso 1 §4).
.pk_limpiar <- function(t, cfg, ahora) {
  h <- as.POSIXct(t$usados$hora, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  t$usados <- t$usados[!is.na(h) & as.numeric(difftime(ahora, h, units = "secs")) <= PASSKEY_USADOS_S, , drop = FALSE]
  t$llaves <- t$llaves[t$llaves$rp %in% cfg$rp, , drop = FALSE]
  t
}

# The table as S3 has it now, or NULL when the read failed (fail closed).
.pk_tabla_leer <- function() {
  op <- get0(".s3_escritura_op", mode = "environment")
  if (!is.null(op)) { previo <- op$sin_previa; op$sin_previa <- TRUE; on.exit(op$sin_previa <- previo, add = TRUE) }
  raw <- tryCatch(suppressMessages(.s3_leer_para_escribir(PASSKEY_TABLA_KEY, .HD_ADMIN_CID)), error = function(e) e)
  if (inherits(raw, "error")) {
    message("[PASSKEY] table unreadable: refused (fail closed)")
    return(NULL)
  }
  .pk_completar(raw)
}

# The conditional write is .tabla_admin_modificar() (R/sesion_pase.R), shared with the pass.
.pk_tabla_modificar <- function(cambio) .tabla_admin_modificar(PASSKEY_TABLA_KEY, .pk_completar, cambio)

# ── The account, read again on every use ─────────────────────────────────────
# The account's row when `usuario` may still sign in and the passkey (its
# `alta`) is newer than the last password change; NULL otherwise -- also when
# any read failed.
.pk_cuenta <- function(usuario, alta, piezas = list()) tryCatch({
  entrada <- piezas$entrada %||% auth_entrada
  lock_f  <- piezas$lock %||% read_emergency_lock
  ruta <- entrada(usuario)
  if (!identical(ruta$estado, "ok")) return(NULL)
  filas <- ruta$filas
  if (!is.data.frame(filas) || nrow(filas) != 1L) return(NULL)
  lock <- lock_f()
  if (is.null(lock)) return(NULL)
  if (is.data.frame(lock) && nrow(lock) && any(tolower(lock$username) == tolower(usuario))) return(NULL)
  if (!"password_changed_at" %in% names(filas)) return(filas)
  if (isTRUE(sesion_vieja(alta, filas$password_changed_at))) return(NULL)
  filas
}, error = function(e) NULL)

# ── Registering (inside the app, after the password) ─────────────────────────
# The options for navigator.credentials.create(): a list ready for JSON.
# NULL when off or the user name does not fit in user.id.
passkey_opciones_registro <- function(usuario, cfg = .pk_cfg(), tabla = NULL, ahora = Sys.time()) {
  if (is.null(cfg) || !is.character(usuario) || length(usuario) != 1L) return(NULL)
  u <- tolower(trimws(usuario))
  if (!nzchar(u) || length(charToRaw(enc2utf8(u))) > PASSKEY_USUARIO_MAX) return(NULL)
  h <- .pk_huella(u, cfg$llave)
  ya <- if (is.list(tabla)) tabla$llaves$id_credencial[tabla$llaves$huella == h & tabla$llaves$rp == cfg$rp] else character()
  list(challenge = .pk_b64u(charToRaw(passkey_reto("registro", u, cfg, ahora))),
       rp = list(id = cfg$rp, name = "HopDesk"),
       user = list(id = .pk_b64u(charToRaw(enc2utf8(u))), name = u, displayName = u),
       pubKeyCredParams = lapply(PASSKEY_ALGS, function(a) list(type = "public-key", alg = a)),
       authenticatorSelection = list(residentKey = "required", requireResidentKey = TRUE, userVerification = "required"),
       attestation = "none", timeout = PASSKEY_RETO_S * 1000,
       excludeCredentials = lapply(ya, function(i) list(type = "public-key", id = i)))
}

# The checks of a registration answer (pure): list(ok = TRUE, fila, reto)
# or list(ok = FALSE, motivo).
passkey_verificar_registro <- function(resp, usuario, cfg, ahora = Sys.time()) {
  no <- function(m) list(ok = FALSE, motivo = m)
  if (is.null(cfg)) return(no("apagado"))
  if (is.null(resp) || is.null(resp$spki)) return(no("respuesta"))
  u <- tolower(trimws(usuario)); h <- .pk_huella(u, cfg$llave)
  cd <- .pk_client_data(resp$cdj, "webauthn.create", cfg)
  if (is.null(cd)) return(no("client_data"))
  reto <- .pk_reto_verificar(.pk_texto(.pk_unb64u(cd$challenge)), cfg, "registro", h, ahora)
  if (is.null(reto)) return(no("reto"))
  a <- .pk_auth_data(resp$ad)
  if (is.null(a)) return(no("auth_data"))
  if (!identical(a$rp_hash, .pk_sha256(charToRaw(cfg$rp)))) return(no("rp"))
  if (!isTRUE(a$up) || !isTRUE(a$uv)) return(no("banderas"))
  if (!isTRUE(a$at) || !identical(a$cred_id, resp$id)) return(no("credencial"))
  if (!isTRUE(resp$alg %in% PASSKEY_ALGS)) return(no("alg"))
  llave <- tryCatch(openssl::read_pubkey(resp$spki), error = function(e) NULL)
  curva <- tryCatch(as.list(llave)$data$curve, error = function(e) NULL)
  tipo_ok <- !is.null(llave) && ((resp$alg == -7L && inherits(llave, "ecdsa") && identical(curva, "P-256")) ||
                                 (resp$alg == -257L && inherits(llave, "rsa")))
  if (!tipo_ok) return(no("llave"))
  ahora_txt <- .pk_utc(ahora)
  fila <- data.frame(huella = h, id_credencial = resp$id_txt, llave_spki = .pk_b64u(resp$spki),
                     alg = resp$alg, rp = cfg$rp, contador = a$contador,
                     dispositivo = resp$dispositivo %||% "",   # "" = the screen says «Este dispositivo»
                     alta = ahora_txt, ultimo_uso = NA_character_, stringsAsFactors = FALSE)
  list(ok = TRUE, fila = fila, reto = reto)
}

# Register: verify, then ONE conditional write that spends the challenge and
# adds the row (refused when the challenge was spent or the credential is
# already there). TRUE / FALSE.
passkey_registrar <- function(usuario, respuesta, cfg = .pk_cfg(), ahora = Sys.time(),
                              modificar = .pk_tabla_modificar) {
  v <- passkey_verificar_registro(.pk_respuesta(respuesta), usuario, cfg, ahora)
  if (!isTRUE(v$ok)) { message("[PASSKEY] registration refused: ", v$motivo); return(FALSE) }
  ok <- modificar(function(t) {
    t <- .pk_limpiar(t, cfg, ahora)
    if (v$reto %in% t$usados$reto || v$fila$id_credencial %in% t$llaves$id_credencial) return(NULL)
    t$usados <- rbind(t$usados, data.frame(reto = v$reto, hora = .pk_utc(ahora), stringsAsFactors = FALSE))
    t$llaves <- rbind(t$llaves, v$fila)
    t
  })
  message("[PASSKEY] registration: ", if (isTRUE(ok)) "saved" else "NOT saved")
  isTRUE(ok)
}

# ── Signing (to enter, to unlock Permisos, to approve a multifirma) ──────────
# The options for navigator.credentials.get(). "entrar": no user known (the
# device offers its passkeys for this RP); "permisos": bound to the user,
# with their credentials listed; "multifirma": bound to the user AND to
# `contexto` (64 lowercase hex), NULL without either.
passkey_opciones_firma <- function(proposito, usuario = NULL, cfg = .pk_cfg(), tabla = NULL, ahora = Sys.time(),
                                   contexto = NULL) {
  if (is.null(cfg) || !proposito %in% c("entrar", "permisos", "multifirma")) return(NULL)
  if (proposito %in% c("permisos", "multifirma") && is.null(usuario)) return(NULL)
  if (identical(proposito, "multifirma") && !.pk_contexto_ok(contexto)) return(NULL)
  if (!identical(proposito, "multifirma") && !is.null(contexto)) return(NULL)
  u <- if (is.null(usuario)) NULL else tolower(trimws(usuario))
  ids <- if (!is.null(u) && is.list(tabla)) {
    h <- .pk_huella(u, cfg$llave); tabla$llaves$id_credencial[tabla$llaves$huella == h & tabla$llaves$rp == cfg$rp]
  } else character()
  list(challenge = .pk_b64u(charToRaw(passkey_reto(proposito, u, cfg, ahora, contexto))),
       rpId = cfg$rp, userVerification = "required", timeout = PASSKEY_RETO_S * 1000,
       allowCredentials = lapply(ids, function(i) list(type = "public-key", id = i)))
}

# The checks of a signing answer against the table (pure): list(ok = TRUE,
# usuario, fila, reto, contador) or list(ok = FALSE, motivo). `usuario` (for
# "permisos") binds the challenge and the credential to that person.
passkey_verificar_firma <- function(resp, tabla, cfg, proposito, usuario = NULL, ahora = Sys.time()) {
  no <- function(m) list(ok = FALSE, motivo = m)
  if (is.null(cfg)) return(no("apagado"))
  if (is.null(resp) || is.null(resp$firma) || is.null(resp$uh)) return(no("respuesta"))
  if (!is.list(tabla)) return(no("tabla"))
  ligada <- if (is.null(usuario)) "-" else .pk_huella(tolower(trimws(usuario)), cfg$llave)
  cd <- .pk_client_data(resp$cdj, "webauthn.get", cfg)
  if (is.null(cd)) return(no("client_data"))
  reto <- .pk_reto_verificar(.pk_texto(.pk_unb64u(cd$challenge)), cfg, proposito, ligada, ahora)
  if (is.null(reto)) return(no("reto"))
  if (reto %in% tabla$usados$reto) return(no("reto_usado"))
  a <- .pk_auth_data(resp$ad)
  if (is.null(a)) return(no("auth_data"))
  if (!identical(a$rp_hash, .pk_sha256(charToRaw(cfg$rp)))) return(no("rp"))
  if (!isTRUE(a$up) || !isTRUE(a$uv)) return(no("banderas"))
  fila <- tabla$llaves[tabla$llaves$id_credencial == resp$id_txt, , drop = FALSE]
  if (nrow(fila) != 1L) return(no("credencial"))
  if (!identical(fila$rp, cfg$rp)) return(no("rp_fila"))
  u <- .pk_texto(resp$uh) %||% ""
  if (!nzchar(u) || length(resp$uh) > PASSKEY_USUARIO_MAX) return(no("user_handle"))
  # Condition 2: the credential must be the userHandle's own row -- and, for
  # Permisos, the signed-in person's.
  if (!.pk_igual_hex(.pk_huella(u, cfg$llave), fila$huella)) return(no("otra_persona"))
  if (!identical(ligada, "-") && !.pk_igual_hex(ligada, fila$huella)) return(no("otra_persona"))
  spki <- .pk_unb64u(fila$llave_spki)
  if (is.null(spki) || !.pk_firma_ok(resp$ad, resp$cdj, resp$firma, spki)) return(no("firma"))
  viejo <- as.numeric(fila$contador %||% 0); if (is.na(viejo)) viejo <- 0
  if ((a$contador > 0 || viejo > 0) && a$contador <= viejo) return(no("contador"))
  list(ok = TRUE, usuario = tolower(trimws(u)), fila = fila, reto = reto, contador = a$contador)
}

# The write that spends the challenge and records the use, BEFORE anything is
# granted. On a fresh read (also after a 412): the challenge still unspent and
# the passkey still there with a lower counter, or nothing is written and the
# answer is FALSE.
.pk_gastar <- function(v, cfg, ahora, modificar) {
  modificar(function(t) {
    t <- .pk_limpiar(t, cfg, ahora)
    if (v$reto %in% t$usados$reto) return(NULL)
    k <- which(t$llaves$id_credencial == v$fila$id_credencial & t$llaves$huella == v$fila$huella)
    if (length(k) != 1L) return(NULL)
    viejo <- as.numeric(t$llaves$contador[k]); if (is.na(viejo)) viejo <- 0
    if ((v$contador > 0 || viejo > 0) && v$contador <= viejo) return(NULL)
    t$usados <- rbind(t$usados, data.frame(reto = v$reto, hora = .pk_utc(ahora), stringsAsFactors = FALSE))
    t$llaves$contador[k] <- v$contador
    t$llaves$ultimo_uso[k] <- .pk_utc(ahora)
    t
  })
}

# A signature bound to the signed-in person, for the purpose field `firmado`:
# verify, read the account again, SPEND the challenge. TRUE / FALSE; a
# refusal goes to `rechazo(motivo)`, never with the user or the context.
.pk_confirmar_ligada <- function(usuario, respuesta, cfg, ahora, piezas, firmado, rechazo) {
  leer <- piezas$leer %||% .pk_tabla_leer
  modificar <- piezas$modificar %||% .pk_tabla_modificar
  if (is.null(cfg)) return(FALSE)
  tabla <- tryCatch(leer(), error = function(e) NULL)
  v <- passkey_verificar_firma(.pk_respuesta(respuesta), tabla, cfg, firmado, usuario, ahora)
  if (!isTRUE(v$ok)) { rechazo(v$motivo); return(FALSE) }
  if (is.null(.pk_cuenta(v$usuario, v$fila$alta, piezas))) { rechazo("cuenta"); return(FALSE) }
  if (!isTRUE(.pk_gastar(v, cfg, ahora, modificar))) { rechazo("reto"); return(FALSE) }
  TRUE
}

# Unlocking Permisos with the passkey: TRUE / FALSE.
passkey_confirmar <- function(usuario, respuesta, cfg = .pk_cfg(), ahora = Sys.time(), piezas = list())
  .pk_confirmar_ligada(usuario, respuesta, cfg, ahora, piezas, "permisos",
                       function(m) message("[PASSKEY] Permisos refused: ", m))

# Approving one multifirma with the passkey: TRUE only for a challenge made for
# this person and this exact `contexto`, still unspent (it is spent here). No
# fresh-password window applies: the signature itself is the proof.
passkey_confirmar_multifirma <- function(usuario, respuesta, contexto, cfg = .pk_cfg(), ahora = Sys.time(),
                                         piezas = list()) {
  if (!is.character(usuario) || length(usuario) != 1L || is.na(usuario) || !nzchar(trimws(usuario))) {
    message("[PASSKEY] Multifirma refused: usuario"); return(FALSE) }
  if (!.pk_contexto_ok(contexto)) { message("[PASSKEY] Multifirma refused: contexto"); return(FALSE) }
  .pk_confirmar_ligada(usuario, respuesta, cfg, ahora, piezas, .pk_proposito_firmado("multifirma", contexto),
                       function(m) message("[PASSKEY] Multifirma refused: ", m))
}

# ── Entering (ui(): ?passkey_reto=entrar, then ?passkey=<answer>) ────────────
.pk_json <- function(x, estado = 200L) shiny::httpResponse(estado, content_type = "application/json",
  content = as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), headers = list(`Cache-Control` = "no-store"))

# ?passkey_reto=entrar: 200 with the get() options; 204 when off.
passkey_reto_respuesta <- function(request, cfg = .pk_cfg(), ahora = Sys.time()) {
  if (is.null(cfg)) return(shiny::httpResponse(204L, content_type = "text/plain", content = "",
                                               headers = list(`Cache-Control` = "no-store")))
  .pk_json(passkey_opciones_firma("entrar", NULL, cfg, NULL, ahora))
}

# ── The attempt limit for ?passkey= (no session yet) ─────────────────────────
# An answer that passes the checks needing no table (.pk_previa: its shape,
# its clientDataJSON, a challenge of ours still fresh) reads passkeys.rds from
# S3. A challenge costs nothing (?passkey_reto=entrar), so the answers that
# fail after that read are limited here, in this process's memory (a counter
# kept in S3 would cost the very read it saves):
#   - per origin, a short fingerprint of X-Forwarded-For and REMOTE_ADDR
#     (never the address itself): PASSKEY_FALLOS_N failures in a row, then a
#     wait; each failure after a wait ends climbs PASSKEY_ESPERAS_S, like the
#     password (R/login_intentos.R). A good signature clears the origin;
#   - for the whole process, at most PASSKEY_FALLOS_MINUTO failures a minute
#     (an origin can be made up); past that, every ?passkey= waits for the
#     minute to end. Signing in with the password never goes through here;
#   - during a wait the answer is refused unread and unchecked, is not
#     counted and does not make the wait longer. An unreadable table is not a
#     failure. An origin is forgotten PASSKEY_OLVIDO_S after its last failure;
#     at most PASSKEY_MAX_ORIGENES are kept (the oldest go).
.pk_intentos <- new.env(parent = emptyenv())
.pk_intentos_reiniciar <- function() {
  .pk_intentos$filas <- list(); .pk_intentos$minuto <- NA_real_; .pk_intentos$en_minuto <- 0L
  invisible(NULL)
}
.pk_intentos_reiniciar()

.pk_origen <- function(request) {
  x <- paste(as.character(request$HTTP_X_FORWARDED_FOR %||% "")[1], as.character(request$REMOTE_ADDR %||% "")[1], sep = "|")
  substr(as.character(openssl::sha256(enc2utf8(x))), 1L, 16L)
}

# Seconds `origen` must still wait at `ahora`; 0: it may try.
.pk_espera <- function(origen, ahora) {
  t <- as.numeric(ahora)
  m <- .pk_intentos$minuto
  if (!is.na(m) && t - m < 60 && .pk_intentos$en_minuto >= PASSKEY_FALLOS_MINUTO) return(60 - (t - m))
  f <- .pk_intentos$filas[[origen]]
  if (is.null(f) || is.na(f$hasta) || f$hasta <= t) return(0)
  f$hasta - t
}

.pk_fallo <- function(origen, ahora) {
  t <- as.numeric(ahora)
  if (is.na(.pk_intentos$minuto) || t - .pk_intentos$minuto >= 60) { .pk_intentos$minuto <- t; .pk_intentos$en_minuto <- 0L }
  .pk_intentos$en_minuto <- .pk_intentos$en_minuto + 1L
  filas <- .pk_intentos$filas
  if (length(filas)) filas <- filas[vapply(filas, function(f) t - f$ultimo <= PASSKEY_OLVIDO_S, logical(1))]
  f <- filas[[origen]] %||% list(fallos = 0L, nivel = 0L, hasta = NA_real_, ultimo = t)
  f$fallos <- f$fallos + 1L
  f$ultimo <- t
  if (f$fallos >= PASSKEY_FALLOS_N) {   # after a wait the count is still >= N: each failure climbs
    f$nivel <- min(f$nivel + 1L, length(PASSKEY_ESPERAS_S))
    f$hasta <- t + PASSKEY_ESPERAS_S[f$nivel]
  }
  filas[[origen]] <- f
  sobran <- length(filas) - PASSKEY_MAX_ORIGENES
  if (sobran > 0L) filas <- filas[-order(vapply(filas, function(f) f$ultimo, numeric(1)))[seq_len(sobran)]]
  .pk_intentos$filas <- filas
  invisible(NULL)
}

.pk_acierto <- function(origen) {
  .pk_intentos$filas[[origen]] <- NULL
  invisible(NULL)
}

# The checks of a signing answer that need no table, in the order
# passkey_verificar_firma() makes them: NULL when they pass, else the reason.
.pk_previa <- function(resp, cfg, proposito, ahora) {
  if (is.null(resp) || is.null(resp$firma) || is.null(resp$uh)) return("respuesta")
  cd <- .pk_client_data(resp$cdj, "webauthn.get", cfg)
  if (is.null(cd)) return("client_data")
  if (is.null(.pk_reto_verificar(.pk_texto(.pk_unb64u(cd$challenge)), cfg, proposito, "-", ahora))) return("reto")
  NULL
}

# ?passkey=<answer>: 302 to ?token=... with a NEW pass (the passkey counts as
# typing the password: login_at = now; the pass is born "h", 7 d / 30 d,
# R/sesion_pase.R), or 302 to ./?passkey_no=1. Order:
# the checks needing no table, the attempt limit, read the table, verify
# (signature, credential of the userHandle's own row), the account,
# SPEND the challenge (conditional write), then the pass's row, then the
# token. `piezas`: leer, modificar (passkeys table), modificar_pase,
# entrada, lock (tests); `registro`: shinymanager's .tok.
passkey_entrar <- function(request, ahora = Sys.time(), piezas = list(), registro = NULL, cfg = .pk_cfg()) {
  no <- function(m) { message("[PASSKEY] entry refused: ", m)
    shiny::httpResponse(302L, content_type = "text/plain", content = "",
                        headers = list(Location = "./?passkey_no=1", `Cache-Control` = "no-store")) }
  if (is.null(cfg)) return(no("apagado"))
  ruta <- pase_ruta(request)
  if (is.null(ruta)) return(no("ruta"))
  q <- tryCatch(shiny::parseQueryString(request$QUERY_STRING %||% ""), error = function(e) list())
  resp <- .pk_respuesta(q[["passkey"]] %||% "")
  previa <- .pk_previa(resp, cfg, "entrar", ahora)
  if (!is.null(previa)) return(no(previa))
  origen <- .pk_origen(request)
  if (.pk_espera(origen, ahora) > 0) return(no("espera"))
  leer <- piezas$leer %||% .pk_tabla_leer
  modificar <- piezas$modificar %||% .pk_tabla_modificar
  tabla <- tryCatch(leer(), error = function(e) NULL)
  if (!is.list(tabla)) return(no("tabla"))
  v <- passkey_verificar_firma(resp, tabla, cfg, "entrar", NULL, ahora)
  if (!isTRUE(v$ok)) { .pk_fallo(origen, ahora); return(no(v$motivo)) }
  .pk_acierto(origen)
  filas <- .pk_cuenta(v$usuario, v$fila$alta, piezas)
  if (is.null(filas)) return(no("cuenta"))
  if (!isTRUE(.pk_gastar(v, cfg, ahora, modificar))) return(no("reto"))
  # The pass, as ?emitir= issues it after a sign-in with the password.
  ahora_txt <- .pk_utc(ahora)
  campos <- list(u = v$usuario, casa = tolower(trimws(as.character(filas$client_id[1]))),
                 jti = .pase_jti(), pwd_at = ahora_txt, emitido = ahora_txt, org = "h")
  mod_pase <- piezas$modificar_pase %||% .pase_tabla_modificar
  okp <- mod_pase(function(t) rbind(.pase_limpiar(t, ahora), .pase_fila(.pase_huella(campos$u, cfg$llave), campos$jti, campos$emitido)))
  if (!isTRUE(okp)) return(no("pase"))
  if (is.null(registro)) registro <- shinymanager:::.tok
  info <- as.list(filas[1, setdiff(names(filas), "password"), drop = FALSE])
  info$user <- v$usuario
  info$login_at <- ahora_txt
  info$hd_via_pase <- TRUE   # the pass is already issued: no ?emitir=
  token <- registro$generate(info$user)
  registro$add(token, info)
  tryCatch(log_action(user = info$user, module = "acceso", action = "entrar_con_huella",
                 description = tr("cuentas.passkey.log.entrar"),
                 client_id = info$client_id, viewer_home_client_id = info$client_id),
           error = function(e) message("[PASSKEY] log_action failed"))
  message("[PASSKEY] entered with a passkey")
  .pase_respuesta(pase_destino("", token), pase_cookie_valor(pase_firmar(campos, cfg$llave), .pase_restante(campos, ahora), ruta))
}

# ── Listing and removing ─────────────────────────────────────────────────────
# The user's passkeys on this RP: id, dispositivo, alta, ultimo_uso.
passkey_listar <- function(usuario, tabla, cfg = .pk_cfg()) {
  if (is.null(cfg) || !is.list(tabla)) return(.pk_llaves_schema()[, c("id_credencial", "dispositivo", "alta", "ultimo_uso")])
  h <- .pk_huella(tolower(trimws(usuario)), cfg$llave)
  tabla$llaves[tabla$llaves$huella == h & tabla$llaves$rp == cfg$rp, c("id_credencial", "dispositivo", "alta", "ultimo_uso"), drop = FALSE]
}

# How many passkeys `usuario` has, for the Usuarios editor: one function per
# session. The editor is drawn again often (the list refreshing, the tier
# settings) and each drawing read passkeys.rds; the count of the account
# last asked is kept PASSKEY_CONTEO_S, or until `version` changes (Quitar
# huellas). NA when off or unreadable, and a failed read is not kept.
.pk_conteo_memo <- function(leer = function() .pk_tabla_leer(), activo = function() passkeys_activo(),
                            reloj = Sys.time) {
  m <- new.env(parent = emptyenv())
  function(usuario, version = 0L) {
    if (!isTRUE(tryCatch(activo(), error = function(e) FALSE))) return(NA_integer_)
    clave <- paste(version, tolower(trimws(as.character(usuario %||% "")[1])), sep = "|")
    ahora <- as.numeric(reloj())
    if (identical(m$clave, clave) && ahora - m$hora < PASSKEY_CONTEO_S) return(m$n)
    t <- tryCatch(leer(), error = function(e) NULL)
    if (!is.list(t)) return(NA_integer_)
    n <- nrow(passkey_listar(usuario, t))
    m$clave <- clave; m$hora <- ahora; m$n <- n
    n
  }
}

# Remove one passkey of `usuario` (id) or all of them (id = NULL). Only ever
# that user's rows. Then every session pass of the user goes too (Luis,
# 2026-12-25): a lost phone is shut out by removing its passkey from another
# device. TRUE when both were written (or there was nothing to remove); a
# revocation that failed is FALSE, so trying again finishes it.
passkey_quitar <- function(usuario, id = NULL, cfg = .pk_cfg(), modificar = .pk_tabla_modificar, ahora = Sys.time(),
                           revocar = sesion_pase_revocar) {
  if (is.null(cfg) || !is.character(usuario) || length(usuario) != 1L || !nzchar(trimws(usuario))) return(FALSE)
  h <- .pk_huella(tolower(trimws(usuario)), cfg$llave)
  ok <- modificar(function(t) {
    t <- .pk_limpiar(t, cfg, ahora)
    quitar <- t$llaves$huella == h & (if (is.null(id)) TRUE else t$llaves$id_credencial == id)
    t$llaves <- t$llaves[!quitar, , drop = FALSE]
    t
  })
  message("[PASSKEY] removed: ", if (isTRUE(ok)) "ok" else "WRITE FAILED")
  if (!isTRUE(ok)) return(FALSE)
  isTRUE(tryCatch(revocar(tolower(trimws(usuario))), error = function(e) FALSE))
}
