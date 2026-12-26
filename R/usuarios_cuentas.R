# =============================================================================
# R/usuarios_cuentas.R
# T31: what a person types to get or recover an account -- user name, name,
# job title, e-mail, password -- checked on the server, one rule each, the
# same on every screen (invitation, Usuarios, "olvidé", reset).
#
# Every value arrives from a form, so it is untrusted:
#   - .campo() accepts exactly one valid UTF-8 string, cut by BYTES before
#     anything else touches it (a 5 MB field never reaches a regex, scrypt
#     or S3);
#   - the user name and the e-mail are matched against an allow-list
#     pattern; the user's value is never itself used as a pattern (lookups
#     compare with ==);
#   - name and job title refuse control characters, < > (they are printed
#     in pages and mails) and { } (tr() fills {placeholders} one after the
#     other, so a "{cliente}" inside a name would be filled by the next one).
# Each check returns NULL when the value is fine, or the dictionary key of
# the message to show.
#
# reservar_usuario(): a user name is unique in ALL of HopDesk, not only in
# its client -- production runs as hd-admin and shinymanager logs in by user
# name alone over every client's accounts (T31 paso 0, Luis 2026-11-12).
# =============================================================================

USUARIO_MIN    <- 3L
USUARIO_MAX    <- 30L
NOMBRE_MAX     <- 80L
PUESTO_MAX     <- 80L
CORREO_MAX     <- 254L
CONTRASENA_MIN <- 8L
CONTRASENA_MAX <- 128L

# One string or NA: NULL, a vector, a list, NA, invalid UTF-8 or more than
# max_chars * 4 bytes (the most a character can take) are all NA.
.campo <- function(x, max_chars) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) return(NA_character_)
  if (nchar(x, type = "bytes") > max_chars * 4L) return(NA_character_)
  if (!validUTF8(x)) return(NA_character_)
  x
}

.tiene_control <- function(x) grepl("[[:cntrl:]]", x, perl = TRUE)

# ── User name ────────────────────────────────────────────────────────────────
usuario_normalizar <- function(x) {
  x <- .campo(x, USUARIO_MAX + 10L)
  if (is.na(x)) return(NA_character_)
  tolower(trimws(x))
}

usuario_error <- function(x) {
  u <- usuario_normalizar(x)
  if (is.na(u) || !nzchar(u)) return("cuentas.error.usuario_obligatorio")
  if (grepl("@", u, fixed = TRUE)) return("cuentas.error.usuario_correo")
  if (!grepl(sprintf("^[a-z0-9_]{%d,%d}$", USUARIO_MIN, USUARIO_MAX), u))
    return("cuentas.error.usuario_formato")
  NULL
}

# What the "olvidé" mail shows instead of the user name (Luis): the first
# and the last letter -- "l…s" for luis --, only the first for short ones.
usuario_ocultar <- function(x) {
  u <- usuario_normalizar(x)
  if (is.na(u) || !nzchar(u)) return("…")
  n <- nchar(u)
  if (n <= 3L) paste0(substr(u, 1, 1), "…")
  else paste0(substr(u, 1, 1), "…", substr(u, n, n))
}

# ── Name and job title ───────────────────────────────────────────────────────
.texto_error <- function(x, max, obligatorio, largo) {
  v <- .campo(x, max)
  if (is.na(v)) return(if (is.character(x) && length(x) == 1L && !is.na(x)) largo else obligatorio)
  v <- trimws(v)
  if (!nzchar(v)) return(obligatorio)
  if (nchar(v) > max) return(largo)
  if (.tiene_control(v) || grepl("[<>{}]", v)) return("cuentas.error.caracteres")
  NULL
}
nombre_error <- function(x) .texto_error(x, NOMBRE_MAX, "cuentas.error.nombre_obligatorio",
                                         "cuentas.error.nombre_largo")
puesto_error <- function(x) .texto_error(x, PUESTO_MAX, "cuentas.error.puesto_obligatorio",
                                         "cuentas.error.puesto_largo")
texto_limpio <- function(x) trimws(.campo(x, NOMBRE_MAX))

# ── E-mail ───────────────────────────────────────────────────────────────────
correo_normalizar <- function(x) {
  x <- .campo(x, CORREO_MAX)
  if (is.na(x)) return(NA_character_)
  tolower(trimws(x))
}

correo_error <- function(x) {
  c0 <- correo_normalizar(x)
  if (is.na(c0) || !nzchar(c0)) return("cuentas.error.correo_formato")
  if (nchar(c0) > CORREO_MAX) return("cuentas.error.correo_formato")
  if (!grepl("^[a-z0-9._%+-]{1,64}@[a-z0-9-]+(\\.[a-z0-9-]+)*\\.[a-z]{2,}$", c0, perl = TRUE))
    return("cuentas.error.correo_formato")
  NULL
}

# ── T124: other e-mails of a user ────────────────────────────────────────────
# usuarios.rds$email stays the main one (password recovery, staff alerts and
# the welcome go only there); emails_extra is a JSON list of up to
# CORREOS_EXTRA_MAX more, which the weekly email also reaches. A row from
# before the column (NA) has none.
CORREOS_EXTRA_MAX <- 4L

correos_extra_leer <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) return(character())
  v <- tryCatch(as.character(unlist(jsonlite::fromJSON(x))), error = function(e) character())
  v <- tolower(trimws(v))
  unique(v[!is.na(v) & nzchar(v)])
}

correos_extra_json <- function(v) as.character(jsonlite::toJSON(as.character(v %||% character())))

# The addresses of one user row (a list or a one-row data frame): the main
# one first, then (extra = TRUE) the others -- normalised, valid, no repeats.
usuario_correos <- function(fila, extra = TRUE) {
  principal <- correo_normalizar(fila[["email"]] %||% NA_character_)
  if (is.na(principal) || !nzchar(principal) || !is.null(correo_error(principal))) return(character())
  otros <- if (isTRUE(extra)) correos_extra_leer(fila[["emails_extra"]] %||% NA_character_) else character()
  otros <- otros[vapply(otros, function(c0) is.null(correo_error(c0)), logical(1))]
  unique(c(principal, otros))
}

# Checks what the editor sends: the main address (may be empty) and the
# others (empty fields ignored). Returns list(error = <key> or NULL, correo =
# the address it is about, extras = the normalised list to store).
correos_validar <- function(principal, extras) {
  p <- correo_normalizar(principal %||% "")
  p <- if (is.na(p)) "" else p
  ex <- vapply(as.character(unlist(extras %||% character())), function(x) {
    v <- correo_normalizar(x); if (is.na(v)) "" else v }, character(1), USE.NAMES = FALSE)
  ex <- ex[nzchar(ex)]
  mal <- function(clave, correo = "") list(error = clave, correo = correo, extras = character())
  if (length(ex) > CORREOS_EXTRA_MAX) return(mal("cuentas.error.correos_max"))
  if (length(ex) && !nzchar(p)) return(mal("cuentas.error.correo_sin_principal"))
  for (c0 in ex) if (!is.null(correo_error(c0))) return(mal("cuentas.error.correo_formato_cual", c0))
  todos <- c(if (nzchar(p)) p, ex)
  rep <- todos[duplicated(todos)]
  if (length(rep)) return(mal("cuentas.error.correo_repetido", rep[1]))
  list(error = NULL, correo = "", extras = ex)
}

# ── Password ─────────────────────────────────────────────────────────────────
# One rule for every screen (Luis, 2026-11-12): 8 to 128 characters, at
# least one digit and one symbol. Existing passwords are not touched: this
# only runs when a password is set.
contrasena_error <- function(x) {
  p <- .campo(x, CONTRASENA_MAX)
  if (is.na(p)) return(if (is.character(x) && length(x) == 1L && !is.na(x))
    "cuentas.error.contrasena_larga" else "cuentas.error.contrasena_regla")
  if (nchar(p) > CONTRASENA_MAX) return("cuentas.error.contrasena_larga")
  if (.tiene_control(p)) return("cuentas.error.caracteres")
  if (nchar(p) < CONTRASENA_MIN || !grepl("[0-9]", p) || !grepl("[^A-Za-z0-9]", p))
    return("cuentas.error.contrasena_regla")
  NULL
}

# ── Unique user name ─────────────────────────────────────────────────────────
.usuario_ocupado <- function(u)
  structure(class = c("usuario_ocupado", "error", "condition"),
            list(message = paste0("[UINDEX] user name taken: ", u), call = NULL))

# T166 (A): the name could not be checked -- the loaded logins are incomplete
# (rule 16). The screen says "could not check the name, try again".
.usuario_no_comprobado <- function()
  structure(class = c("usuario_no_comprobado", "error", "condition"),
            list(message = "[UINDEX] the loaded logins are incomplete: the user name could not be checked",
                 call = NULL))

# Claims `username` in hd-admin/username_index.rds, or stop()s:
#   - class "usuario_ocupado" when an account already has it -- in the index
#     (read strictly, inside the same change that claims it) or in `ocupados`
#     (the logins loaded now and the client's own table: accounts older than
#     the index may never have been registered in it);
#   - any other error when the index cannot be read or written (never taken
#     for "free": a failed read is not an empty index, A2).
# The caller saves the account after this and, if that save fails, gives the
# name back with unregister_username().
reservar_usuario <- function(username, client_id, account_code, ocupados = character()) {
  u <- usuario_normalizar(username)
  if (!is.null(usuario_error(u))) stop("[UINDEX] invalid user name", call. = FALSE)
  if (u %in% tolower(trimws(as.character(ocupados)))) stop(.usuario_ocupado(u))
  modificar_hd_admin("username_index.rds", .schema_username_index, function(idx) {
    mismo <- tolower(idx$username) == u
    if (any(mismo & idx$active %in% TRUE)) stop(.usuario_ocupado(u))
    if (any(mismo)) {
      i <- which(mismo)[1]
      idx$active[i] <- TRUE; idx$home_folder[i] <- client_id; idx$account_code[i] <- account_code
      idx$correo_huella[i] <- NA_character_   # T179: not the old account's e-mail
      return(idx)
    }
    .hd_admin_agregar(idx, data.frame(username = u, home_folder = client_id, account_code = account_code,
                                      created_at = as.character(Sys.time()), active = TRUE,
                                      stringsAsFactors = FALSE))
  })
  invisible(u)
}

# Adds the account `fila` (one row) to the client's table `usuarios` (read
# strictly by the caller): reserve its user name, save, and give the name
# back if the save fails -- one path for the activation and for Usuarios'
# "Nueva cuenta". `ocupados`: see reservar_usuario(); the client's own user
# names are added here. Errors as reservar_usuario() and auth_save_usuarios().
# evento (T72-G): the account's log row, passed to auth_save_usuarios().
guardar_cuenta_nueva <- function(usuarios, fila, client_id, ocupados = character(), evento = NULL,
                                 acceso_staff = FALSE) {
  # The seat first (PENDIENTES:289): a full client gets no account, by any
  # path; nothing is reserved. Its audit line here, once for both paths.
  # The included Dev (the client's first live IT-tier account, Luis 2026-12-21)
  # takes no seat, so it is never refused for one.
  dev_incluido <- identical(fila$tier, nivel_ti()) && isTRUE(is.na(cuenta_dev_incluida(usuarios)))
  if (!dev_incluido) tryCatch(cupo_comprobar(usuarios, client_id), cupo_lleno = function(e) {
    cupo_lleno_registrar(evento$accion %||% "crear_usuario", evento$modulo %||% "usuarios",
                         evento$usuario, client_id, evento$home, e$cupo, target_id = fila$account_code)
    stop(e)
  })
  u <- reservar_usuario(fila$username, client_id, fila$account_code,
                        ocupados = c(as.character(usuarios$username), ocupados))
  tryCatch(auth_save_usuarios(.hd_admin_agregar(usuarios, fila), client_id = client_id, base = usuarios,
                              evento = evento, acceso_staff = acceso_staff),
           error = function(e) {
             tryCatch(unregister_username(u, home_folder = client_id), error = function(e2)   # T166b: only this folder's row
               message("[UINDEX] could not give back '", u, "': ", conditionMessage(e2)))
             stop(e)
           })
  invisible(u)
}

# The logins loaded now, as a safety net for reservar_usuario(); never the
# authority. T166 (A, rule 16): accounts older than the index are only in this
# net, so a load that failed, or that came back without some folder (attr
# "completa" FALSE, .load_or_init_credentials()), is not "nothing more to
# add": it stop()s with class usuario_no_comprobado and nothing is reserved.
# A table with no "completa" attribute (a test's stand-in) counts as complete.
# T166b (§2.7): on the shared deployment the net is hd-admin's accounts only
# (the caller adds the client's own table); the index is the authority and,
# since the 2026-12-13 backfill, holds every live account. Never a read of
# every client folder.
.usuarios_en_credenciales <- function() {
  leer  <- if (isTRUE(tryCatch(auth_compartido(), error = function(e) FALSE)))
             function() auth_credenciales_carpeta("hd-admin") else auth_get_credentials
  creds <- tryCatch(leer(), error = function(e) e)
  if (!is.data.frame(creds) || identical(attr(creds, "completa"), FALSE)) {
    message("[UINDEX] the loaded logins are incomplete; the user name is not reserved (T166)")
    stop(.usuario_no_comprobado())
  }
  as.character(creds$user)
}

# ── Activation (?invite=) ────────────────────────────────────────────────────
# campos: list(nombre, puesto, usuario, contrasena, confirmar) as typed.
# Returns list(ok = FALSE, errores = list(<campo> = <key>)) when a field is
# wrong or the user name is taken, or list(ok = TRUE, username, nombre,
# account_code) once the account is saved and the invitation used. A failed
# read or write stop()s: the page says "try again", nothing half-saved.
activar_invitacion <- function(invite, campos) {
  errores <- list()
  for (campo in c("nombre", "puesto", "usuario", "contrasena")) {
    e <- switch(campo, nombre = nombre_error(campos$nombre), puesto = puesto_error(campos$puesto),
                usuario = usuario_error(campos$usuario), contrasena = contrasena_error(campos$contrasena))
    if (!is.null(e)) errores[[campo]] <- e
  }
  if (is.null(errores$contrasena) && !identical(campos$contrasena, campos$confirmar))
    errores$confirmar <- "cuentas.error.contrasenas_distintas"
  if (length(errores)) return(list(ok = FALSE, errores = errores))

  cid <- invite$client_id
  # Luis 2026-12-21: an invitation never ends in a staff tier nor in hd-admin,
  # whatever its stored row says (the send refuses both; this is the second
  # wall, for a row written by hand or by an older version). Said as a link
  # that no longer works: nothing about the reason reaches the visitor.
  if (is_staff_tier(invite$tier) || !es_nivel(invite$tier) ||
      identical(tolower(trimws(cid %||% "")), "hd-admin")) {
    message("[INVITE] refused: an invitation for a staff tier or for hd-admin")
    return(list(ok = FALSE, errores = list(invitacion = "cuentas.activacion.enlace_ya_no")))
  }
  # Multifirma: an account that needs the signatures is made from a link only
  # when the invitation itself was signed (R/multifirma.R; a failed read stop()s).
  bloqueada <- get0("multifirma_invitacion_bloqueada", mode = "function")
  if (!invitacion_firmada(invite) && is.function(bloqueada) && isTRUE(bloqueada(cid, invite$tier)))
    return(list(ok = FALSE, errores = list(invitacion = "tablas.ajustes.multifirma.invitacion.activar")))
  usuarios <- auth_load_usuarios(client_id = cid)   # stop()s on a failed read
  ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  fila <- data.frame(
    id = uuid::UUIDgenerate(), account_code = .next_account_code(usuarios),
    username = usuario_normalizar(campos$usuario), password_hash = hash_password(campos$contrasena),
    display_name = texto_limpio(campos$nombre), tier = invite$tier, client_id = cid,
    permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = invite$email,
    requires_password_change = FALSE, puesto = texto_limpio(campos$puesto),
    password_changed_at = ahora, activo = TRUE, created_at = ahora, last_login = NA_character_,
    deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
  # The invitation is taken FIRST, only if it is still pending, inside one
  # change of pending_invites (the integrator's review): two tabs, or a
  # retry after a failure, can no longer make two accounts from one
  # invitation. It is given back if the account is not saved.
  if (!.tomar_invitacion(invite$token))
    return(list(ok = FALSE, errores = list(invitacion = "cuentas.activacion.enlace_ya_no")))
  # T72-G: the activation's row (it was app.R's log_action, same words)
  # rides with the account's save: written once the account is saved.
  ev_alta <- list(accion = "activacion_usuario", modulo = "auth", usuario = fila$username, home = cid,
                  descripcion = tr("cuentas.activacion.log", usuario = fila$username),
                  target_id = fila$account_code)
  r <- tryCatch(guardar_cuenta_nueva(usuarios, fila, cid, ocupados = .usuarios_en_credenciales(), evento = ev_alta),
                usuario_ocupado = function(e) e,
                usuario_no_comprobado = function(e) e,
                cupo_lleno = function(e) e,
                error = function(e) { .devolver_invitacion(invite$token); stop(e) })
  if (inherits(r, "cupo_lleno")) {   # no seat: the invitation stays, for when one frees up
    .devolver_invitacion(invite$token)
    return(list(ok = FALSE, errores = list(invitacion = "cuentas.activacion.cupo_lleno")))
  }
  if (inherits(r, "usuario_ocupado")) {
    .devolver_invitacion(invite$token)
    return(list(ok = FALSE, errores = list(usuario = "cuentas.error.usuario_ocupado")))
  }
  if (inherits(r, "usuario_no_comprobado")) {   # T166 (A): nothing saved, the invitation goes back
    .devolver_invitacion(invite$token)
    return(list(ok = FALSE, errores = list(usuario = "cuentas.error.usuario_no_comprobado")))
  }
  list(ok = TRUE, username = fila$username, nombre = fila$display_name, account_code = fila$account_code,
       # T82: what avisar_cuenta_nueva() says (never the hash).
       cuenta = fila[, c("username", "display_name", "tier", "puesto", "account_code", "activo")])
}

# pending -> accepted on S3's current table; FALSE if it was not pending.
.tomar_invitacion <- function(token) {
  tomada <- FALSE
  modificar_pending_invites(function(inv) {
    i <- which(inv$token == token & inv$status %in% "pending")
    if (!length(i)) return(inv)
    inv$status[i[1]] <- "accepted"
    inv$accepted_at[i[1]] <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    tomada <<- TRUE
    inv
  })
  tomada
}
.devolver_invitacion <- function(token)
  tryCatch(modificar_pending_invites(function(inv) {
    i <- which(inv$token == token & inv$status %in% "accepted")
    if (length(i)) { inv$status[i[1]] <- "pending"; inv$accepted_at[i[1]] <- NA_character_ }
    inv
  }), error = function(e) message("[INVITE] could not give the invitation back: ", conditionMessage(e)))

# A dictionary sentence with some values in bold, every piece escaped:
# tr_negritas("cuentas.activacion.saludo", nombre = x, cliente = y) gives
# "Hola <strong>x</strong>. ...". The values go in after the template is
# escaped, each escaped itself, so nothing typed by anyone becomes markup.
tr_negritas <- function(clave, ...) {
  vals <- list(...)
  marcas <- stats::setNames(as.list(sprintf("\u0001%d\u0001", seq_along(vals))), names(vals))
  txt <- htmltools::htmlEscape(do.call(tr, c(list(clave), marcas)))
  for (i in seq_along(vals)) {
    pieza <- paste0("<strong>", htmltools::htmlEscape(as.character(vals[[i]])), "</strong>")
    # gsub reads "\\" in a replacement even with fixed = TRUE: doubled, a
    # backslash someone typed stays one backslash.
    txt <- gsub(marcas[[i]], gsub("\\", "\\\\", pieza, fixed = TRUE), txt, fixed = TRUE)
  }
  htmltools::HTML(txt)
}

# ── T82: someone joined the client ──────────────────────────────────────────
# One automatic aviso in Panorama, for whoever holds
# can_receive_account_notices (dev and admin by default; per user for anyone
# else), after the account is saved: Usuarios' "Nueva cuenta" (via = "alta",
# `por` = who created it) or an invitation accepted (via = "invitacion",
# `por` = the invitee). clave cuenta|<account_code>, repetir = FALSE: the same
# account never tells anyone twice. An account created inactive has not
# joined yet: nothing. It never throws: the account already exists, and an
# aviso that fails must not look like a failed account.
avisar_cuenta_nueva <- function(client_id, fila, por = "", via = c("alta", "invitacion")) {
  via <- match.arg(via)
  tryCatch({
    if (isFALSE(as.logical(fila$activo[1]))) return(invisible(NULL))
    nuevo <- tolower(trimws(as.character(fila$username[1])))
    # 2026-12-18: HopDesk's staff hear of every new account by e-mail
    # (avisar_staff_alta, R/email_service.R); it never stops what follows.
    tryCatch({
    cliente_nombre <- tryCatch({
      reg <- read_client_registry(); i <- which(reg$client_id == client_id)
      if (length(i)) reg$display_name[i[1]] else client_id
    }, error = function(e) client_id)
    avisar_staff_alta("cuenta", list(cliente = cliente_nombre, id = client_id, usuario = nuevo,
                                     nombre = as.character(fila$display_name[1] %||% ""),
                                     nivel = nivel_nombre(fila$tier[1]),
                                     por = if (identical(via, "invitacion")) nuevo else (por %||% ""),
                                     via = tr(paste0("niveles.correo.staff_alta.via.", if (identical(via, "invitacion")) "invitacion" else "nueva"))),
                      quien = if (nzchar(por %||% "")) por else nuevo)
    }, error = function(e) message("[CUENTAS] staff e-mail of the new account failed: ", conditionMessage(e)))
    if (!cuentas_alguien_recibe_aviso(client_id, nuevo)) return(invisible(NULL))
    nombre <- as.character(fila$display_name[1] %||% "")
    if (is.na(nombre) || !nzchar(nombre)) nombre <- nuevo
    puesto <- as.character(fila$puesto[1] %||% "")
    if (is.na(puesto)) puesto <- ""
    quien  <- if (identical(via, "invitacion")) tr("avisos.cuenta.via_invitacion")
              else tr("avisos.cuenta.via_alta", por = por %||% "")
    invisible(avisos_agregar(client_id, list(
      tipo      = "automatico",
      titulo    = tr("avisos.cuenta.nueva", nombre = nombre, nivel = nivel_nombre(fila$tier[1])),
      cuerpo    = paste(c(if (nzchar(puesto)) puesto, quien), collapse = " · "),
      severidad = "info",
      permiso   = "can_receive_account_notices",
      clave     = paste0("cuenta|", fila$account_code[1]),
      repetir   = FALSE),
      por = if (nzchar(por %||% "")) por else nuevo))
  }, error = function(e) {
    message("[CUENTAS] T82: the new account's aviso failed: ", conditionMessage(e))
    invisible(NULL)
  })
}

# Does any live user of the client, other than the new one, hold
# can_receive_account_notices (their tier as the client configured it, plus
# their own overrides)? A failed read answers TRUE: the aviso goes out all
# the same and the delivery filters by permission (as alertas_preparar).
cuentas_alguien_recibe_aviso <- function(client_id, nuevo = "") {
  tryCatch({
    usuarios <- .s3_leer_para_escribir(S3_KEYS$usuarios, client_id)
    config   <- .s3_leer_para_escribir(S3_KEYS$tiers_config, client_id)
    lectores <- avisos_de_lectores(usuarios, if (is.list(config)) config else NULL)
    any(vapply(lectores, function(u)
      !identical(u$user, nuevo) && puede(u, "can_receive_account_notices"), logical(1)))
  }, error = function(e) {
    message("[CUENTAS] T82: users unreadable, the aviso goes out anyway: ", conditionMessage(e))
    TRUE
  })
}

# ── Every client has a Dev (Luis, 2026-12-21) ────────────────────────────────
# The client's IT tier (nivel_ti(), "Dev") is the only one that opens every
# client function. A client without a live Dev and without a pending Dev
# invitation gets a notice (Usuarios of the client, Clientes for the staff),
# and approving a client invites its Dev at once (invitar_dev_cliente()).

# Has `usuarios` (a client's usuarios.rds) a live account of the IT tier?
dev_vivo <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios) || !"tier" %in% names(usuarios)) return(FALSE)
  vivo <- !(usuarios[["deleted"]] %in% TRUE) & !(usuarios[["activo"]] %in% FALSE)
  if (!length(vivo)) vivo <- rep(TRUE, nrow(usuarios))
  any(usuarios[["tier"]] %in% nivel_ti() & vivo)
}

# Is there a pending, unexpired IT-tier invitation for `cid` in `invites`?
invitacion_dev_pendiente <- function(invites, cid, ahora = Sys.time()) {
  if (!is.data.frame(invites) || !nrow(invites)) return(FALSE)
  m <- invites[["client_id"]] %in% cid & invites[["tier"]] %in% nivel_ti() & invites[["status"]] %in% "pending"
  if (!any(m)) return(FALSE)
  any(invitacion_vencida(invites[["expires_at"]][m], ahora) %in% FALSE)
}

# Of `cids`, the ones without a live Dev nor a pending Dev invitation.
# A folder that cannot be read is never said to have no Dev: it goes to
# no_leidos (a failed read is not an empty table).
clientes_sin_dev <- function(cids, leer_usuarios = function(cid) auth_load_usuarios(client_id = cid),
                             invites = read_pending_invites(), ahora = Sys.time()) {
  sin <- character(); no_leidos <- character()
  for (cid in setdiff(unique(as.character(cids)), c(NA, "", "hd-admin"))) {
    u <- tryCatch(leer_usuarios(cid), error = function(e) e)
    if (inherits(u, "error")) { no_leidos <- c(no_leidos, cid); next }
    if (!dev_vivo(u) && !invitacion_dev_pendiente(invites, cid, ahora)) sin <- c(sin, cid)
  }
  list(sin_dev = sin, no_leidos = no_leidos)
}

# Invite the Dev of a newly approved client: an IT-tier invitation to the
# request's contact e-mail, and its mail. Only who may send an IT-tier
# invitation (niveles_invitables_por(), the top tier) -- otherwise NULL and
# nothing is written. Returns list(token, url, enviado) or NULL; a failed
# mail keeps the invitation (send_email queues it), as Enviar does.
invitar_dev_cliente <- function(cliente, nombre_cliente, correo, por, por_nivel,
                                invitador_nombre = "", session = NULL, evento = NULL) {
  correo <- tolower(trimws(as.character(correo %||% "")))
  if (is.na(correo) || !grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", correo)) return(NULL)
  if (!nivel_ti() %in% niveles_invitables_por(por_nivel)) return(NULL)
  nombre <- tr("niveles.dev.invitado")
  token <- create_invite(email = correo, display_name = nombre, client_id = cliente,
                         tier = nivel_ti(), invited_by = por, evento = evento)
  url <- invite_activation_url(token, session)
  enviado <- tryCatch(send_email(
    to = correo, subject = tr("niveles.dev.asunto", cliente = nombre_cliente),
    html = email_invite_html(nombre, nombre_cliente, url, inviter_name = invitador_nombre,
                             tema = tryCatch(correo_tema(cliente), error = function(e) NULL),
                             nota = "invitacion.dev_incluida")),
    error = function(e) { message("[CLIENTS] Dev invitation mail failed: ", conditionMessage(e)); FALSE })
  list(token = token, url = url, enviado = isTRUE(enviado))
}

# The invitation's mail -- one path for Usuarios' «Enviar» and a signed
# multifirma proposal. The URL is never this session's address bar (see
# invite_activation_url()). -> list(url, enviado = send_email()'s result).
invitacion_correo_enviar <- function(token, email, display_name, client_id, tier, inviter_name = "", session = NULL) {
  url <- invite_activation_url(token, session)
  registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
  idx <- which(registry$client_id == client_id)
  cliente <- if (length(idx)) registry$display_name[idx[1]] else client_id
  # TEMA stage 5: the invited client's theme (its default until it chooses).
  html <- email_invite_html(display_name, cliente, url, inviter_name = inviter_name,
                            # Luis 2026-12-21: the Dev comes included with the plan
                            nota = if (identical(tier, nivel_ti())) "invitacion.dev_incluida",
                            tema = correo_tema(client_id))   # TEMA 6-9: one rule for every mail
  list(url = url, enviado = send_email(to = email, subject = tr("niveles.invitaciones.asunto", cliente = cliente), html = html))
}

# An invitation sent by a signed multifirma proposal (create_invite(multifirma = "firmada")).
invitacion_firmada <- function(invite) {
  m <- invite[["multifirma"]]
  length(m) == 1L && !is.na(m) && identical(as.character(m), "firmada")
}

# ── Multifirma: accounts ("usuarios") and unlocking ("desbloqueo") ──────────
# What multifirma protects in an account, for its fingerprint: tier,
# permissions, live or not. Other fields (name, e-mails) do not expire a
# proposal, and its apply never touches them.
.mf_usuario_huella <- function(u, usuario) {
  usuario <- .mf_usuario(usuario)
  i <- if (is.data.frame(u) && nrow(u)) match(usuario, .mf_usuario(u$username)) else NA
  if (is.na(i)) return(list(nueva = usuario))
  g <- function(k) if (k %in% names(u)) u[[k]][[i]] else NA
  list(usuario = usuario, tier = as.character(g("tier")), permisos = as.character(g("permisos")),
       activo = isTRUE(as.logical(g("activo"))), deleted = isTRUE(as.logical(g("deleted"))))
}

# cambio$tipo: "crear" (fila: the new account), "editar" (tier, permisos,
# activo), "borrar", "nivel" (a client tier's settings: nivel, permisos) or
# "invitar" (email, display_name, tier, invited_by, inviter_name).
# objetivo: the user name, "nivel:<tier>" or "invitacion:<email>".
multifirma_aplicador_usuarios <- function() list(
  objetivo_sha256 = function(cid, objetivo) {
    if (startsWith(objetivo, "nivel:")) {
      tk <- sub("^nivel:", "", objetivo)
      cfg <- .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)
      return(multifirma_sha256(list(nivel = tk, antes = if (is.list(cfg)) cfg[[tk]] %||% list() else list())))
    }
    # An invitation has nothing to compare: signing it twice sends it twice.
    if (startsWith(objetivo, "invitacion:")) return(multifirma_sha256(list(invitacion = objetivo)))
    multifirma_sha256(.mf_usuario_huella(auth_load_usuarios(client_id = cid), objetivo))
  },
  aplicar = function(cid, cambio, evento = NULL) usuarios_aplicar_firmado(cid, cambio, evento = evento))

usuarios_aplicar_firmado <- function(cid, cambio, evento = NULL) {
  tipo <- as.character(cambio$tipo %||% "")
  if (identical(tipo, "nivel")) {
    tk <- as.character(cambio$nivel %||% "")
    if (!tk %in% niveles_cliente()) stop("[multifirma] nivel desconocido", call. = FALSE)
    nuevo <- lapply(cambio$permisos %||% list(), function(x) isTRUE(as.logical(x)))
    .tiers_config_guardar(cid, tk, function(antes) nuevo)
    return(invisible(TRUE))
  }
  if (identical(tipo, "invitar")) {
    tier <- as.character(cambio$tier %||% "")
    if (!tier %in% niveles_cliente()) stop("[multifirma] nivel no permitido", call. = FALSE)
    token <- create_invite(email = as.character(cambio$email), display_name = as.character(cambio$display_name),
                           client_id = cid, tier = tier, invited_by = as.character(cambio$invited_by %||% ""),
                           evento = evento, multifirma = "firmada")
    # The invitation exists: a mail that fails stays in the queue and the
    # link shows in Invitaciones; the proposal is applied either way.
    tryCatch(invitacion_correo_enviar(token, as.character(cambio$email), as.character(cambio$display_name), cid, tier,
                                      inviter_name = as.character(cambio$inviter_name %||% ""),
                                      session = shiny::getDefaultReactiveDomain()),
             error = function(e) message("[multifirma] invitation mail: ", conditionMessage(e)))
    return(invisible(TRUE))
  }
  u <- auth_load_usuarios(client_id = cid)
  if (identical(tipo, "crear")) {
    f <- cambio$fila
    v <- function(k, def = NA_character_) { x <- f[[k]]; if (is.null(x) || !length(x)) def else x[[1]] }
    tier <- as.character(v("tier"))
    if (!tier %in% niveles_cliente()) stop("[multifirma] nivel no permitido", call. = FALSE)
    fila <- data.frame(id = as.character(v("id")), account_code = .next_account_code(u),
                       username = .mf_usuario(v("username")), password_hash = as.character(v("password_hash")),
                       display_name = as.character(v("display_name")), tier = tier, client_id = cid,
                       permisos = as.character(v("permisos", "{}")), activo = isTRUE(as.logical(v("activo", FALSE))),
                       created_at = as.character(Sys.time()), last_login = NA_character_, deleted = FALSE,
                       deleted_at = NA_character_, stringsAsFactors = FALSE)
    fila$puesto <- as.character(v("puesto")); fila$email <- as.character(v("email"))
    fila$password_changed_at <- as.character(v("password_changed_at"))
    guardar_cuenta_nueva(u, fila, cid, ocupados = .usuarios_en_credenciales(), evento = evento)
    tryCatch(update_client_user_count(cid), error = function(e) message("[multifirma] user count: ", conditionMessage(e)))
    return(invisible(TRUE))
  }
  i <- match(.mf_usuario(cambio$usuario), .mf_usuario(u$username))
  if (is.na(i)) stop("[multifirma] la cuenta ya no existe", call. = FALSE)
  nuevo <- u
  if (identical(tipo, "editar")) {
    tier <- as.character(cambio$tier)
    if (!tier %in% niveles_cliente()) stop("[multifirma] nivel no permitido", call. = FALSE)
    nuevo[["tier"]][i] <- tier
    nuevo[["permisos"]][i] <- as.character(cambio$permisos %||% "{}")
    nuevo[["activo"]][i] <- isTRUE(as.logical(cambio$activo))
  } else if (identical(tipo, "borrar")) {
    nuevo[["deleted"]][i] <- TRUE
    nuevo[["deleted_at"]][i] <- as.character(Sys.time())
    nuevo[["activo"]][i] <- FALSE
    if (!"desactivada_por_limite" %in% names(nuevo)) nuevo$desactivada_por_limite <- FALSE
    nuevo[["desactivada_por_limite"]][i] <- FALSE
  } else stop("[multifirma] cambio de cuenta desconocido", call. = FALSE)
  auth_save_usuarios(nuevo, client_id = cid, base = u, evento = evento)
  if (identical(tipo, "borrar"))
    tryCatch(update_client_user_count(cid), error = function(e) message("[multifirma] user count: ", conditionMessage(e)))
  invisible(TRUE)
}

multifirma_resumen_usuarios <- function(cambio, objetivo) {
  criticos <- as.character(unlist(cambio$criticos %||% character()))
  perm <- if (length(criticos)) paste(vapply(criticos, function(k) tr(paste0("permisos.", k)), character(1)), collapse = ", ")
          else tr("tablas.ajustes.multifirma.resumen.sin_permisos")
  switch(as.character(cambio$tipo %||% ""),
    crear  = tr("tablas.ajustes.multifirma.resumen.usuario_crear", usuario = cambio$fila$username %||% objetivo,
                nivel = nivel_nombre(cambio$fila$tier %||% ""), permisos = perm),
    editar = tr("tablas.ajustes.multifirma.resumen.usuario_editar", usuario = objetivo, nivel = nivel_nombre(cambio$tier %||% ""),
                estado = tr(if (isTRUE(as.logical(cambio$activo))) "tablas.ajustes.multifirma.resumen.activa" else "tablas.ajustes.multifirma.resumen.inactiva"),
                permisos = perm),
    borrar = tr("tablas.ajustes.multifirma.resumen.usuario_borrar", usuario = objetivo),
    invitar = tr("tablas.ajustes.multifirma.resumen.usuario_invitar", correo = cambio$email %||% "",
                 nivel = nivel_nombre(cambio$tier %||% ""), permisos = perm),
    nivel  = tr("tablas.ajustes.multifirma.resumen.usuario_nivel", nivel = nivel_nombre(cambio$nivel %||% ""), permisos = perm),
    NULL)
}

# The unlock: the lock list is HopDesk's (hd-admin), the signatures are the
# client's of that account. Fingerprint: the account's lock as it is.
multifirma_aplicador_desbloqueo <- function() list(
  objetivo_sha256 = function(cid, objetivo) {
    l <- .hd_admin_completar(.s3_leer_para_escribir("emergency_lock.rds", .HD_ADMIN_CID), .schema_emergency_lock)
    u <- .mf_usuario(objetivo)
    i <- match(u, .mf_usuario(l$username))
    multifirma_sha256(if (is.na(i)) list(sin_bloqueo = u)
                      else list(usuario = u, en = format(l$locked_at[i], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                                por = as.character(l$locked_by[i])))
  },
  aplicar = function(cid, cambio, evento = NULL) {
    u <- .mf_usuario(cambio$usuario)
    if (is.na(u) || !nzchar(u)) stop("[multifirma] cuenta vacía", call. = FALSE)
    modificar_emergency_lock(function(l) l[tolower(l$username) != u, , drop = FALSE])
    invisible(TRUE)
  })

multifirma_resumen_desbloqueo <- function(cambio, objetivo) tr("tablas.ajustes.multifirma.resumen.desbloqueo", usuario = objetivo)

# The client whose signers sign an account's unlock: its live row in the
# user-name index. NULL: a HopDesk account, or not found. A failed read stops.
multifirma_cliente_de_cuenta <- function(usuario) {
  idx <- .read_username_index()
  i <- which(.mf_usuario(idx$username) == .mf_usuario(usuario) & idx$active %in% TRUE)
  if (!length(i)) return(NULL)
  cid <- tolower(trimws(as.character(idx$home_folder[i[1]])))
  if (is.na(cid) || !nzchar(cid) || identical(cid, .HD_ADMIN_CID)) NULL else cid
}
