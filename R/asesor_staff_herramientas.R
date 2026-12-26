# =============================================================================
# R/asesor_staff_herramientas.R -- the staff advisor's own tools
# (reportes/VEL_asesor_staff_paso0.md §3)
#
# Five fixed tools about HopDesk, its clients and its users, for HopDesk staff
# only. Like the client advisor's tools they return SMALL summaries: counts,
# dates, percentages and at most ASESOR_TOP_N detail rows. Clients go out as
# K001 and people as U001 (R/asesor_codigos.R); tiers, module and action ids
# are code words and go as they are. Names, emails, display names, notes,
# request texts, descriptions and advisor conversations never.
#
# Each tool is offered by an internal permission the staff member already
# has (ASESOR_STAFF_HERRAMIENTAS$permisos: any one of them), and only to a
# staff session. A visit permission (hop_grants) never offers one, and
# nothing here opens a jump: this file reads nothing itself and writes
# nothing at all. Every figure comes through `ctx`:
#
#   ahora                 POSIXct, the moment of the question
#   usuario               the staff member asking (for «unread» notices)
#   registro()            hd-admin client_registry
#   usuarios()            hd-admin usuarios (every client)
#   invitaciones()        hd-admin pending_invites
#   huellas()             hd-admin passkeys (a `username` column)
#   bloqueos()            hd-admin login_intentos (by fingerprint, no names)
#   actividad(cid)        the client's LIVE audit chunk (<cid>/app_audit.rds)
#   solicitudes_cliente(), solicitudes_salto(), accesos()
#                         hd-admin client_requests, hop_requests, hop_grants
#   correos(), emergencia(), avisos()
#                         hd-admin email_queue, emergency_lock, notifications
#   consumo_clientes(), consumo_staff()
#                         the two advisors' spending tables
#
# A source that returns NULL or fails is «no_disponible», never 0 or empty.
# =============================================================================

ASESOR_STAFF_TOPE_USD    <- 50
ASESOR_STAFF_APAGADO_USD <- 45
ASESOR_STAFF_DIAS_ACTIVIDAD <- 30L

ASESOR_STAFF_HERRAMIENTAS <- list(
  staff_clientes          = c("can_approve_clients", "can_jump_clients"),
  staff_actividad_cliente = "can_view_client_audit_logs",
  staff_usuarios          = c("can_manage_hopdesk_perms", "can_view_client_audit_logs"),
  staff_pendientes        = character(),            # any staff member
  staff_consumo_asesores  = "can_manage_hopdesk_perms")

# Fields a staff summary may carry, at any depth. Anything else fails the
# guardian test.
ASESOR_STAFF_CAMPOS_PERMITIDOS <- c(
  "herramienta", "estado", "motivo", "n", "fecha", "desde", "hasta", "dias", "mes",
  "cliente", "clientes", "totales", "activos", "archivados", "sin_actividad_7", "sin_actividad_30",
  "usuarios", "max_usuarios", "alta", "dias_sin_actividad",
  "personas_activas", "personas", "persona", "ultimo_acceso", "acciones", "fallidas", "modulos", "modulo",
  "por_nivel", "nivel", "sin_entrar_30", "nunca_entraron", "con_huella", "cuentas_bloqueadas",
  "invitaciones_pendientes", "invitaciones_vencidas", "por_cliente",
  "solicitudes_cliente", "solicitudes_salto", "accesos_vigentes", "accesos_vencen_24h",
  "correos_fallidos", "correos_pendientes", "bloqueos_emergencia", "avisos_sin_leer",
  "asesor_clientes", "asesor_staff", "usd", "tope", "preguntas")

# The staff tools `u` may be offered, in the registry's order: a staff
# session, and any one of the tool's permissions (none listed: any staff).
asesor_staff_herramientas_ofrecidas <- function(u) {
  if (is.null(u) || !isTRUE(u$is_staff)) return(character())
  ok <- vapply(ASESOR_STAFF_HERRAMIENTAS, function(perms)
    !length(perms) || any(vapply(perms, function(p) isTRUE(puede(u, p)), logical(1))), logical(1))
  names(ASESOR_STAFF_HERRAMIENTAS)[ok]
}

# ── Definitions (strict, as in R/asesor_herramientas.R) ─────────────────────

.asesor_staff_prop_cliente <- function(vacio) list(type = "string", description = paste0(
  "Codigo de un cliente de HopDesk (K001), tal como lo devolvio staff_clientes",
  if (vacio) "; cadena vacia para todos." else "."))

asesor_staff_definiciones <- function(ids) {
  d <- list(
    staff_clientes = list(
      description = paste("Clientes de HopDesk: estado, usuarios contra su maximo, mes de alta y dias sin actividad,",
                          "mas los totales (activos, archivados, sin actividad en 7 y en 30 dias). Lista primero los",
                          "que llevan mas tiempo sin actividad. Usala para preguntas sobre que clientes usan HopDesk",
                          "y cuales lo dejaron de usar."),
      input_schema = .asesor_esquema(list(estado = list(type = "string", enum = I(c("activos", "todos")),
        description = "activos para solo los clientes activos; todos para incluir los archivados.")))),
    staff_actividad_cliente = list(
      description = paste("Actividad de un cliente en los ultimos 30 dias: cuantas personas entraron (como U001), su",
                          "ultimo acceso, acciones y acciones fallidas por modulo. Solo conteos. Usala para preguntas",
                          "sobre como usa HopDesk un cliente o si algo le esta fallando."),
      input_schema = .asesor_esquema(list(cliente = .asesor_staff_prop_cliente(FALSE)))),
    staff_usuarios = list(
      description = paste("Personas usuarias: cuantas por nivel, cuantas no entran desde hace 30 dias, cuantas nunca",
                          "entraron, cuantas tienen huella, invitaciones pendientes y vencidas; sin cliente, tambien",
                          "por cliente. Las cuentas bloqueadas por intentos se cuentan para todo HopDesk. Usala para",
                          "preguntas sobre usuarios, accesos e invitaciones."),
      input_schema = .asesor_esquema(list(cliente = .asesor_staff_prop_cliente(TRUE)))),
    staff_pendientes = list(
      description = paste("Lo pendiente en la administracion de HopDesk, en conteos: solicitudes de clientes nuevos,",
                          "solicitudes de acceso a clientes, accesos de staff vigentes y por vencer en 24 horas,",
                          "correos fallidos y pendientes, cuentas con bloqueo de emergencia y avisos sin leer. Usala",
                          "para preguntas sobre que falta atender."),
      input_schema = .asesor_esquema()),
    staff_consumo_asesores = list(
      description = paste("Gasto del mes de los dos asesores (el de los clientes y este de staff) contra su tope, en",
                          "USD, con preguntas del mes y los clientes que mas preguntan. Usala para preguntas sobre el",
                          "costo de los asesores."),
      input_schema = .asesor_esquema()))
  lapply(ids, function(id) c(list(name = id), d[[id]], list(strict = TRUE)))
}

# NULL when the input is fine, else the reason.
asesor_staff_validar_entrada <- function(id, entrada) {
  if (!is.list(entrada)) return("entrada")
  esperadas <- names(asesor_staff_definiciones(id)[[1]]$input_schema$properties)
  if (!setequal(names(entrada) %||% character(), esperadas)) return("campos")
  if (identical(id, "staff_clientes")) {
    e <- entrada$estado
    if (!is.character(e) || length(e) != 1L || !e %in% c("activos", "todos")) return("estado")
  }
  if (id %in% c("staff_actividad_cliente", "staff_usuarios")) {
    k <- entrada$cliente
    if (!is.character(k) || length(k) != 1L || is.na(k)) return("cliente")
    vacio_ok <- identical(id, "staff_usuarios")
    if (!(vacio_ok && !nzchar(k)) && !grepl("^K[0-9]{3}$", k)) return("cliente")
  }
  NULL
}

# ── Pieces ───────────────────────────────────────────────────────────────────

# A source's table, or NULL when it fails or is not a data.frame.
.ast_leer <- function(f, ...) {
  r <- tryCatch(if (is.function(f)) f(...) else NULL, error = function(e) NULL)
  if (is.data.frame(r)) r else NULL
}
.ast_col <- function(df, col) if (col %in% names(df)) df[[col]] else rep(NA, nrow(df))
.ast_texto <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) }
.ast_si <- function(x) !is.na(x) & as.logical(x)
.ast_momento <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  x <- .ast_texto(x)
  out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01", tz = "UTC")
  for (f in c("%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %T", "%Y-%m-%d")) {
    falta <- is.na(out) & nzchar(x)
    if (!any(falta)) break
    out[falta] <- suppressWarnings(as.POSIXct(x[falta], format = f, tz = "UTC"))
  }
  out
}
.ast_dias <- function(desde, ahora) floor(as.numeric(difftime(ahora, desde, units = "days")))
.ast_fecha <- function(x) ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d", tz = "UTC"))
.ast_no_disponible <- function(id, motivo = "no_disponible") list(herramienta = id, estado = "no_disponible", motivo = motivo)

# The client_id behind a K code of this conversation, or NULL.
.ast_cliente_de <- function(tabla, k) {
  cid <- asesor_valor(tabla, k, "orig")
  if (is.null(cid) || !nzchar(cid)) NULL else tolower(cid)
}
# The client behind a K, only when the person asking may see it: the
# client_id, NULL (a K this conversation does not know, or a client this
# person may not see) or NA (who may see it could not be read).
.ast_cliente_visible <- function(ctx, tabla, k) {
  cid <- .ast_cliente_de(tabla, k)
  if (is.null(cid)) return(NULL)
  v <- tryCatch(isTRUE(ctx$visible(cid)), error = function(e) NA)
  if (is.na(v)) return(NA)
  if (v) cid else NULL
}
.ast_k <- function(tabla, cid, registro) {
  ver <- registro$display_name[match(cid, tolower(.ast_texto(registro$client_id)))]
  asesor_codigo(tabla, "K", cid, ver)
}
.ast_u <- function(tabla, user) asesor_codigo(tabla, "U", user)

# Days since the client's last audit row; NA when its chunk can't be read.
.ast_ultima_actividad <- function(ctx, cid) {
  a <- .ast_leer(ctx$actividad, cid)
  if (is.null(a)) return(NA_real_)
  ts <- .ast_momento(.ast_col(a, "ts"))
  if (!length(ts) || all(is.na(ts))) return(Inf)
  .ast_dias(max(ts, na.rm = TRUE), ctx$ahora)
}

# ── The five tools ───────────────────────────────────────────────────────────

.ast_staff_clientes <- function(ctx, tabla, entrada) {
  id <- "staff_clientes"
  reg <- .ast_leer(ctx$registro)
  if (is.null(reg)) return(.ast_no_disponible(id))
  cid <- tolower(.ast_texto(reg$client_id))
  est <- .ast_texto(.ast_col(reg, "status"))
  archivado <- est %in% "archived"
  sel <- if (identical(entrada$estado, "todos")) rep(TRUE, nrow(reg)) else !archivado
  sel <- sel & nzchar(cid)
  dias <- vapply(cid, function(c) if (nzchar(c)) .ast_ultima_actividad(ctx, c) else NA_real_, numeric(1))
  act <- !archivado & nzchar(cid)
  filas <- which(sel)
  orden <- filas[order(-ifelse(is.na(dias[filas]), -1, dias[filas]))]
  orden <- utils::head(orden, ASESOR_TOP_N)
  lista <- lapply(orden, function(i) list(
    cliente = .ast_k(tabla, cid[i], reg),
    estado = if (archivado[i]) "archivado" else "activo",
    usuarios = suppressWarnings(as.integer(.ast_col(reg, "current_users")[i])),
    max_usuarios = suppressWarnings(as.integer(.ast_col(reg, "max_users")[i])),
    alta = substr(.ast_texto(.ast_col(reg, "created_at")[i]), 1L, 7L),
    dias_sin_actividad = if (is.na(dias[i])) "no_disponible" else if (is.infinite(dias[i])) "sin_registro" else as.integer(dias[i])))
  list(herramienta = id, estado = "ok",
       totales = list(activos = sum(act), archivados = sum(archivado & nzchar(cid)),
                      sin_actividad_7 = sum(act & !is.na(dias) & dias >= 7),
                      sin_actividad_30 = sum(act & !is.na(dias) & dias >= 30)),
       n = length(filas), clientes = lista)
}

.ast_staff_actividad_cliente <- function(ctx, tabla, entrada) {
  id <- "staff_actividad_cliente"
  cid <- .ast_cliente_visible(ctx, tabla, entrada$cliente)
  if (identical(cid, NA)) return(.ast_no_disponible(id))
  if (is.null(cid)) return(list(herramienta = id, estado = "error", motivo = "cliente_desconocido"))
  a <- .ast_leer(ctx$actividad, cid)
  if (is.null(a)) return(.ast_no_disponible(id))
  hasta <- ctx$ahora; desde <- hasta - ASESOR_STAFF_DIAS_ACTIVIDAD * 86400
  ts <- .ast_momento(.ast_col(a, "ts"))
  a <- a[!is.na(ts) & ts >= desde & ts <= hasta, , drop = FALSE]; ts <- ts[!is.na(ts) & ts >= desde & ts <= hasta]
  user <- tolower(.ast_texto(.ast_col(a, "user"))); mod <- .ast_texto(.ast_col(a, "module")); acc <- .ast_texto(.ast_col(a, "action"))
  fallo <- grepl("_fallid[oa]$|fallo|error", acc)
  per <- unique(user[nzchar(user)])
  pers <- lapply(per, function(p) {
    k <- user == p
    list(persona = .ast_u(tabla, p), ultimo_acceso = .ast_fecha(max(ts[k])), acciones = sum(k))
  })
  pers <- pers[order(-vapply(pers, `[[`, 0L, "acciones"))]
  mods <- unique(mod[nzchar(mod)])
  ml <- lapply(mods, function(m) list(modulo = m, acciones = sum(mod == m), fallidas = sum(mod == m & fallo)))
  ml <- ml[order(-vapply(ml, `[[`, 0L, "acciones"))]
  list(herramienta = id, estado = "ok", cliente = entrada$cliente,
       desde = .ast_fecha(desde), hasta = .ast_fecha(hasta),
       personas_activas = length(per), personas = utils::head(pers, ASESOR_TOP_N),
       acciones = nrow(a), fallidas = sum(fallo), modulos = utils::head(ml, ASESOR_TOP_N))
}

.ast_staff_usuarios <- function(ctx, tabla, entrada) {
  id <- "staff_usuarios"
  us <- .ast_leer(ctx$usuarios)
  if (is.null(us)) return(.ast_no_disponible(id))
  cid_sel <- if (nzchar(entrada$cliente)) .ast_cliente_visible(ctx, tabla, entrada$cliente) else NULL
  if (identical(cid_sel, NA)) return(.ast_no_disponible(id))
  if (nzchar(entrada$cliente) && is.null(cid_sel)) return(list(herramienta = id, estado = "error", motivo = "cliente_desconocido"))
  vivo <- !.ast_si(.ast_col(us, "deleted")) & !(.ast_col(us, "activo") %in% FALSE)
  us <- us[vivo, , drop = FALSE]
  ucid <- tolower(.ast_texto(.ast_col(us, "client_id")))
  if (!is.null(cid_sel)) { us <- us[ucid == cid_sel, , drop = FALSE]; ucid <- ucid[ucid == cid_sel] }
  ult <- .ast_momento(.ast_col(us, "last_login"))
  dias <- .ast_dias(ult, ctx$ahora)
  nivel <- .ast_texto(.ast_col(us, "tier"))
  pn <- lapply(sort(unique(nivel[nzchar(nivel)])), function(t) list(nivel = t, n = sum(nivel == t)))
  hue <- .ast_leer(ctx$huellas)
  con_huella <- if (is.null(hue)) "no_disponible" else
    sum(tolower(.ast_texto(us$username)) %in% tolower(.ast_texto(.ast_col(hue, "username"))))
  inv <- .ast_leer(ctx$invitaciones)
  inv_p <- inv_v <- "no_disponible"
  if (!is.null(inv)) {
    icid <- tolower(.ast_texto(.ast_col(inv, "client_id")))
    if (!is.null(cid_sel)) inv <- inv[icid == cid_sel, , drop = FALSE]
    pend <- .ast_texto(.ast_col(inv, "status")) == "pending"
    vence <- .ast_momento(.ast_col(inv, "expires_at"))
    inv_v <- sum(pend & !is.na(vence) & vence < ctx$ahora)
    inv_p <- sum(pend) - inv_v
  }
  blq <- .ast_leer(ctx$bloqueos)
  bloq <- if (is.null(blq)) "no_disponible" else {
    h <- .ast_momento(.ast_col(blq, "bloqueado_hasta")); sum(!is.na(h) & h > ctx$ahora)
  }
  out <- list(herramienta = id, estado = "ok", usuarios = nrow(us), por_nivel = pn,
              sin_entrar_30 = sum(!is.na(dias) & dias >= 30), nunca_entraron = sum(is.na(ult)),
              con_huella = con_huella, invitaciones_pendientes = inv_p, invitaciones_vencidas = inv_v,
              cuentas_bloqueadas = bloq)
  if (!is.null(cid_sel)) out$cliente <- entrada$cliente
  else {
    reg <- .ast_leer(ctx$registro) %||% data.frame(client_id = character(), display_name = character())
    cs <- unique(ucid[nzchar(ucid)])
    pc <- lapply(cs, function(c) list(cliente = .ast_k(tabla, c, reg), usuarios = sum(ucid == c),
                                      sin_entrar_30 = sum(ucid == c & !is.na(dias) & dias >= 30)))
    pc <- pc[order(-vapply(pc, `[[`, 0L, "usuarios"))]
    out$por_cliente <- utils::head(pc, ASESOR_TOP_N)
  }
  out
}

.ast_staff_pendientes <- function(ctx, tabla, entrada) {
  id <- "staff_pendientes"
  cuenta <- function(f, regla) { df <- .ast_leer(f); if (is.null(df)) "no_disponible" else as.integer(sum(regla(df))) }
  ahora <- ctx$ahora
  vig <- function(df) {
    vence <- .ast_momento(.ast_col(df, "expires_at"))
    !.ast_si(.ast_col(df, "revoked")) & (is.na(vence) | vence > ahora)
  }
  list(herramienta = id, estado = "ok",
       solicitudes_cliente = cuenta(ctx$solicitudes_cliente, function(d) .ast_texto(.ast_col(d, "status")) == "pending"),
       solicitudes_salto   = cuenta(ctx$solicitudes_salto, function(d) .ast_texto(.ast_col(d, "status")) == "pending"),
       accesos_vigentes    = cuenta(ctx$accesos, vig),
       accesos_vencen_24h  = cuenta(ctx$accesos, function(d) {
         vence <- .ast_momento(.ast_col(d, "expires_at")); vig(d) & !is.na(vence) & vence <= ahora + 86400 }),
       correos_fallidos    = cuenta(ctx$correos, function(d) .ast_texto(.ast_col(d, "status")) == "failed"),
       correos_pendientes  = cuenta(ctx$correos, function(d) .ast_texto(.ast_col(d, "status")) == "pending"),
       bloqueos_emergencia = cuenta(ctx$emergencia, function(d) nzchar(.ast_texto(.ast_col(d, "username")))),
       avisos_sin_leer     = cuenta(ctx$avisos, function(d) {
         leido <- .ast_texto(.ast_col(d, "read_by"))
         yo <- tolower(.ast_texto(ctx$usuario %||% ""))
         !vapply(leido, function(j) {
           v <- tryCatch(tolower(as.character(unlist(jsonlite::fromJSON(j)))), error = function(e) character())
           nzchar(yo) && yo %in% v
         }, logical(1))
       }))
}

.ast_staff_consumo_asesores <- function(ctx, tabla, entrada) {
  id <- "staff_consumo_asesores"
  mes <- format(ctx$ahora, "%Y-%m", tz = "UTC")
  uno <- function(f, tope) {
    df <- .ast_leer(f)
    if (is.null(df)) return("no_disponible")
    m <- df[.ast_texto(.ast_col(df, "mes")) == mes, , drop = FALSE]
    list(usd = round(sum(.ase_num(.ast_col(m, "usd"))), 2), tope = tope,
         preguntas = as.integer(sum(.ase_num(.ast_col(m, "preguntas")))))
  }
  cli <- .ast_leer(ctx$consumo_clientes)
  pc <- list()
  if (!is.null(cli)) {
    m <- cli[.ast_texto(.ast_col(cli, "mes")) == mes, , drop = FALSE]
    c <- tolower(.ast_texto(.ast_col(m, "client_id")))
    reg <- .ast_leer(ctx$registro) %||% data.frame(client_id = character(), display_name = character())
    pc <- lapply(unique(c[nzchar(c)]), function(x) list(
      cliente = .ast_k(tabla, x, reg), preguntas = as.integer(sum(.ase_num(m$preguntas[c == x]))),
      usd = round(sum(.ase_num(m$usd[c == x])), 2)))
    pc <- utils::head(pc[order(-vapply(pc, `[[`, 0, "usd"))], ASESOR_TOP_N)
  }
  list(herramienta = id, estado = "ok", mes = mes,
       asesor_clientes = uno(ctx$consumo_clientes, ASESOR_TOPE_USD),
       asesor_staff = uno(ctx$consumo_staff, ASESOR_STAFF_TOPE_USD),
       por_cliente = pc)
}

ASESOR_STAFF_FUNCIONES <- list(
  staff_clientes          = .ast_staff_clientes,
  staff_actividad_cliente = .ast_staff_actividad_cliente,
  staff_usuarios          = .ast_staff_usuarios,
  staff_pendientes        = .ast_staff_pendientes,
  staff_consumo_asesores  = .ast_staff_consumo_asesores)

# Runs one staff tool call, as asesor_correr_herramienta() does: offered when
# the conversation opened, still allowed to `u` NOW, valid input.
asesor_staff_correr_herramienta <- function(id, entrada, ofrecidas, u, ctx, tabla) {
  err <- function(m) list(ok = FALSE, contenido = as.character(jsonlite::toJSON(list(estado = "error", motivo = m), auto_unbox = TRUE)))
  if (!is.character(id) || length(id) != 1L || !id %in% ofrecidas || !id %in% names(ASESOR_STAFF_FUNCIONES))
    return(err("herramienta_no_disponible"))
  if (!id %in% asesor_staff_herramientas_ofrecidas(u)) return(err("herramienta_no_disponible"))
  m <- asesor_staff_validar_entrada(id, entrada)
  if (!is.null(m)) return(err(paste0("entrada_invalida:", m)))
  r <- tryCatch(ASESOR_STAFF_FUNCIONES[[id]](ctx, tabla, entrada), error = function(e) {
    message("[asesor_staff] herramienta ", id, " fallo: ", conditionMessage(e))
    .ast_no_disponible(id, "error_interno")
  })
  if (identical(r$estado, "error")) return(err(r$motivo %||% "error"))
  list(ok = TRUE, contenido = as.character(jsonlite::toJSON(r, auto_unbox = TRUE, null = "null", na = "null", digits = NA)))
}
