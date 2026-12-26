# =============================================================================
# tests/test_asesor_staff_contexto.R -- what the staff advisor's tools read
# (R/asesor_staff_contexto.R), on the in-memory S3:
#   1  each source reads its key and keeps only the columns a tool uses (no
#      password hashes, tokens, emails, people's names, notes, texts)
#   2  a missing object is an empty table; a failed read stop()s (the tool
#      says «no_disponible»), and a failure is never memoized
#   3  the memo: one S3 read per source in ASESOR_STAFF_MEMO_S; after it,
#      read again
#   4  client users come from each ACTIVE client's folder; one unreadable
#      folder makes the source unreadable
#   5  passkeys by fingerprint: which users have one
#   6  the activity chunk without description, target or metadata
#   7  nothing is written
#   8  the five tools on this ctx: figures, and no real data in any output
#   9  asesor_staff_activo(): staff session, dev bucket, the STAFF key (the
#      client advisor's key never stands in), can_use_asesor_staff (only the
#      top tier by default)
#  10  who asks bounds what is read: the top tier every client; any other
#      staff member only their allowed_clients and live grants -- the other
#      clients' usuarios.rds are never read, their invitations, consumption
#      and activity never reach the ctx; without a person, nothing is read
# Run from project root:  Rscript tests/test_asesor_staff_contexto.R
# =============================================================================
cat("=== test_asesor_staff_contexto ===\n\n")
source("tests/helpers/asesor_base.R")
J <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas",
           HOPDESK_PASSKEY_RP = "localhost", HOPDESK_PASSKEY_ORIGEN = "http://localhost:7796")
AHORA <- as.POSIXct("2026-12-23 18:00:00", tz = "UTC")
HD <- function(k) paste0("hd-admin/", k)
poner <- function(k, v) assign(k, v, envir = .mem)

sembrar <- function() {
  s3_memoria_reset()
  poner(HD("client_registry.rds"), data.frame(
    client_id = c("norteficticio", "puertoinventado", "viejoejemplo"),
    display_name = c("Transportes Norte Ficticio", "Puerto Inventado Logistica", "Viejo Ejemplo SA"),
    max_users = c(10L, 5L, 3L), current_users = c(2L, 1L, 1L),
    contact_email = c("dueno@norte-ficticio.mx", "admin@puerto-inventado.mx", "x@viejo-ejemplo.mx"),
    status = c("active", "active", "archived"), created_at = c("2026-03-02", "2026-06-15", "2025-12-01"),
    created_by = "mouse", stringsAsFactors = FALSE))
  us <- function(cid, u, nombre, correo, tier, login) data.frame(
    id = paste0("id-", u), account_code = "X", username = u, password_hash = "$2y$10$hashfalsohashfalsohashfalso",
    display_name = nombre, tier = tier, client_id = cid, permisos = "{}", group_ids = "", allowed_clients = "",
    email = correo, requires_password_change = FALSE, puesto = "Tesoreria", password_changed_at = "",
    activo = TRUE, created_at = "2026-01-01", last_login = login, deleted = FALSE, deleted_at = "",
    desactivada_por_limite = FALSE, stringsAsFactors = FALSE)
  poner("norteficticio/usuarios.rds", rbind(us("norteficticio", "ana.ficticia", "Ana Ficticia Lopez", "ana@norte-ficticio.mx", "admin", "2026-12-22 10:00:00"),
                                            us("norteficticio", "beto.inventado", "Beto Inventado Ruiz", "beto@norte-ficticio.mx", "finance", NA)))
  poner("puertoinventado/usuarios.rds", us("puertoinventado", "carla.ejemplo", "Carla Ejemplo Diaz", "carla@puerto-inventado.mx", "admin", "2026-10-01 09:00:00"))
  # the archived client's folder must never be read (it exists, and its read fails)
  poner("viejoejemplo/usuarios.rds", us("viejoejemplo", "x.vieja", "X Vieja", "x@viejo-ejemplo.mx", "admin", NA))
  assign(".mem_falla", c(.mem_falla, "viejoejemplo/usuarios.rds"), envir = globalenv())
  poner(HD("pending_invites.rds"), data.frame(token = "tok-ficticio-1", email = "nueva@norte-ficticio.mx",
    display_name = "Nueva Persona Ficticia", client_id = "norteficticio", tier = "finance", invited_by = "ana.ficticia",
    created_at = "2026-12-01", expires_at = "2026-12-30T00:00:00", accepted_at = NA, status = "pending", stringsAsFactors = FALSE))
  cfg <- .pk_cfg()
  poner(HD(PASSKEY_TABLA_KEY), list(llaves = data.frame(huella = .pk_huella("ana.ficticia", cfg$llave), id_credencial = "cred",
    llave_spki = "spki", alg = -7L, rp = cfg$rp, contador = 0, dispositivo = "Telefono de Ana Ficticia", alta = "", ultimo_uso = "",
    stringsAsFactors = FALSE), usados = .pk_usados_schema()))
  poner(HD(LOGIN_INTENTOS_KEY), data.frame(huella = c("h1", "h2"), fallos = c(5L, 6L), ultimo_fallo = AHORA,
                                            bloqueado_hasta = c(AHORA + 600, AHORA - 600)))
  poner(HD("client_requests.rds"), data.frame(id = "r1", requested_by = "luis", client_id_proposed = "nuevoficticio",
    display_name = "Nuevo Ficticio SA", contact_email = "a@nuevo-ficticio.mx", max_users = 3L,
    notes = "Referido por Transportes Norte Ficticio", status = "pending", requested_at = "", reviewed_by = "",
    reviewed_at = "", rejection_reason = "", stringsAsFactors = FALSE))
  poner(HD("hop_grants.rds"), data.frame(id = "g1", request_id = "r", grantee = "luis", client_id = "norteficticio",
    granted_by = "mouse", granted_at = AHORA - 60, expires_at = AHORA + 3600, revoked = FALSE, stringsAsFactors = FALSE))
  poner(HD("email_queue.rds"), data.frame(id = "e1", to = "ana@norte-ficticio.mx", subject = "Hola Ana Ficticia",
    html = "<p>Ana Ficticia Lopez</p>", queued_at = "", last_tried = "", attempts = 3L, last_error = "x", status = "failed",
    stringsAsFactors = FALSE))
  poner(HD("notifications.rds"), data.frame(id = "n1", type = "user_limit_warning", client_id = "norteficticio",
    message = "Transportes Norte Ficticio llego a su limite", created_at = "", read_by = "[]", metadata = "{}", stringsAsFactors = FALSE))
  poner(HD(ASESOR_CONSUMO_LLAVE), data.frame(mes = "2026-12", dia = "2026-12-20", client_id = "norteficticio", user = "ana.ficticia",
    preguntas = 4L, llamadas = 8L, tokens_entrada = 0, tokens_cache_escritura = 0, tokens_cache_lectura = 0, tokens_salida = 0,
    usd = 0.5, actualizado = "", stringsAsFactors = FALSE))
  poner("norteficticio/app_audit.rds", tibble::tibble(id = "a1", ts = AHORA - 3600, user = "ana.ficticia", module = "bancos",
    action = "importar", description = "Pago a Aceros Ficticios del Bajio SA de CV", target_id = "1f0e2d3c-4b5a-6978-8a9b-0c1d2e3f4a5b",
    s3_key = "norteficticio/x.rds", client_id = "norteficticio", metadata = "{\"correo\":\"pagos@ficticio-ejemplo.mx\"}"))
}
REALES <- unique(c(REALES, "norteficticio", "puertoinventado", "viejoejemplo", "Transportes Norte Ficticio", "Puerto Inventado",
                   "ana.ficticia", "beto.inventado", "carla.ejemplo", "Ana Ficticia", "Beto Inventado", "Carla Ejemplo",
                   "norte-ficticio.mx", "puerto-inventado.mx", "tok-ficticio-1", "Nuevo Ficticio", "llego a su limite",
                   "Telefono de Ana", "hashfalso"))
assign("REALES", REALES, envir = globalenv())

# Who asks: the top tier (every client).
PRINC_P <- list(usuario = "mouse", principal = TRUE, permitidos = character())
sembrar()
escrituras0 <- .mem_escrituras
memo <- new.env(parent = emptyenv())
ctx <- asesor_staff_contexto(PRINC_P, memo = memo, ahora = AHORA)

cat("== 1. Fuentes y columnas ==\n")
reg <- ctx$registro()
ok("1.1 registro: solo las columnas que usa staff_clientes (sin correo de contacto)",
   identical(names(reg), c("client_id", "display_name", "max_users", "current_users", "status", "created_at")) && nrow(reg) == 3L)
us <- tryCatch(ctx$usuarios(), error = function(e) data.frame(client_id = character()))
ok("1.2 usuarios: sin hash, correo, nombre, permisos ni puesto",
   identical(names(us), c("username", "tier", "client_id", "last_login", "activo", "deleted")))
inv <- ctx$invitaciones()
ok("1.3 invitaciones: sin token, correo ni nombre", identical(names(inv), c("client_id", "status", "expires_at")))
ok("1.4 solicitudes de cliente: solo status (sin notas ni nombre)", identical(names(ctx$solicitudes_cliente()), "status"))
ok("1.5 correos: solo status (sin destinatario, asunto ni HTML)", identical(names(ctx$correos()), "status"))
ok("1.6 avisos: solo read_by (sin mensaje)", identical(names(ctx$avisos()), "read_by"))
ok("1.7 accesos: a quien, de que cliente, vencimiento y revocado (para saber que ve cada quien)", identical(names(ctx$accesos()), c("grantee", "client_id", "expires_at", "revoked")))
ok("1.8 consumo de clientes: mes, cliente, preguntas y usd", identical(names(ctx$consumo_clientes()), c("mes", "client_id", "preguntas", "usd")))
todo <- paste(capture.output(str(list(reg[, -2], us, inv, ctx$solicitudes_cliente(), ctx$correos(), ctx$avisos(), ctx$huellas(),
                                      ctx$actividad("norteficticio")))), collapse = "\n")
ok("1.9 nada de hash, correos, nombres de personas, notas ni textos en el ctx",
   !grepl("hashfalso|@|Ana Ficticia|Beto Inventado|Referido|llego a su|Aceros|Telefono|tok-ficticio", todo))

cat("\n== 2. Faltante y lectura fallida ==\n")
ok("2.1 un objeto que no existe es una tabla vacia: emergencia y consumo de staff",
   nrow(ctx$emergencia()) == 0L && nrow(ctx$consumo_staff()) == 0L)
ok("2.2 solicitudes de salto inexistentes: tabla vacia con status", identical(names(ctx$solicitudes_salto()), "status"))
assign(".mem_falla", c(.mem_falla, HD("hop_grants.rds")), envir = globalenv())
ctx2 <- asesor_staff_contexto(PRINC_P, ahora = AHORA)
ok("2.3 una lectura fallida se detiene (nunca una tabla vacia)", inherits(tryCatch(ctx2$accesos(), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, HD("hop_grants.rds")), envir = globalenv())
ok("2.4 la falla no se guardo: al volver S3, la misma sesion lee", nrow(ctx2$accesos()) == 1L)
r_nd <- J(asesor_staff_correr_herramienta("staff_pendientes", list(), "staff_pendientes",
                                          usuario_de("finance", user = "mouse", is_staff = TRUE),
                                          { m <- asesor_staff_contexto(PRINC_P, ahora = AHORA)
                                            assign(".mem_falla", c(.mem_falla, HD("email_queue.rds")), envir = globalenv()); m },
                                          asesor_tabla_nueva())$contenido)
assign(".mem_falla", setdiff(.mem_falla, HD("email_queue.rds")), envir = globalenv())
ok("2.5 en la herramienta: correos «no_disponible», no 0", identical(r_nd$correos_fallidos, "no_disponible") && identical(r_nd$accesos_vigentes, 1L))

cat("\n== 3. Memo ==\n")
invisible(ctx$registro())
assign(".mem_falla", c(.mem_falla, HD("client_registry.rds")), envir = globalenv())
ok("3.1 dentro de los 10 minutos no vuelve a S3 (S3 caido y aun responde)", nrow(ctx$registro()) == 3L)
ctx_tarde <- asesor_staff_contexto(PRINC_P, memo = memo, ahora = AHORA + ASESOR_STAFF_MEMO_S + 1)
ok("3.2 pasado el tiempo vuelve a leer (y S3 caido lo dice)", inherits(tryCatch(ctx_tarde$registro(), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, HD("client_registry.rds")), envir = globalenv())
ctx_antes <- asesor_staff_contexto(PRINC_P, memo = memo, ahora = AHORA - 5)
assign(".mem_falla", c(.mem_falla, HD("client_registry.rds")), envir = globalenv())
ok("3.3 un reloj que va hacia atras no usa el memo", inherits(tryCatch(ctx_antes$registro(), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, HD("client_registry.rds")), envir = globalenv())
ok("3.4 la actividad se guarda por cliente", {
  ctx$actividad("norteficticio"); assign(".mem_falla", c(.mem_falla, "norteficticio/app_audit.rds"), envir = globalenv())
  r <- nrow(ctx$actividad("NorteFicticio")) == 1L
  assign(".mem_falla", setdiff(.mem_falla, "norteficticio/app_audit.rds"), envir = globalenv()); r })

cat("\n== 4. Usuarios por carpeta de cliente ==\n")
ok("4.1 solo de los clientes activos (la carpeta del archivado, que falla, no se lee)",
   nrow(us) == 3L && setequal(us$client_id, c("norteficticio", "puertoinventado")))
assign(".mem_falla", c(.mem_falla, "puertoinventado/usuarios.rds"), envir = globalenv())
ctx4 <- asesor_staff_contexto(PRINC_P, ahora = AHORA)
ok("4.2 una carpeta que no se lee deja toda la fuente sin leer", inherits(tryCatch(ctx4$usuarios(), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, "puertoinventado/usuarios.rds"), envir = globalenv())
rm("puertoinventado/usuarios.rds", envir = .mem)
ok("4.3 un cliente activo sin archivo de usuarios: cero filas suyas, sin error",
   setequal(asesor_staff_contexto(PRINC_P, ahora = AHORA)$usuarios()$client_id, "norteficticio"))
sembrar()

cat("\n== 5. Huellas ==\n")
ctx5 <- asesor_staff_contexto(PRINC_P, ahora = AHORA)
ok("5.1 Ana tiene huella; Beto y Carla no", identical(ctx5$huellas()$username, "ana.ficticia"))
viejo <- Sys.getenv("HOPDESK_PASSKEY_RP"); Sys.unsetenv("HOPDESK_PASSKEY_RP")
ok("5.2 sin passkeys configuradas: la fuente no se lee (nunca «nadie tiene huella»)",
   inherits(tryCatch(asesor_staff_contexto(PRINC_P, ahora = AHORA)$huellas(), error = function(e) e), "error"))
Sys.setenv(HOPDESK_PASSKEY_RP = viejo)

cat("\n== 6. Actividad ==\n")
a <- ctx5$actividad("norteficticio")
ok("6.1 solo ts, usuario, modulo y accion", identical(names(a), c("ts", "user", "module", "action")) && nrow(a) == 1L)
ok("6.2 un cliente sin bloque vivo: tabla vacia", nrow(ctx5$actividad("puertoinventado")) == 0L)
assign(".mem_falla", c(.mem_falla, "norteficticio/app_audit.rds"), envir = globalenv())
ok("6.3 un bloque que no se lee se detiene", inherits(tryCatch(asesor_staff_contexto(PRINC_P, ahora = AHORA)$actividad("norteficticio"),
                                                              error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, "norteficticio/app_audit.rds"), envir = globalenv())

cat("\n== 7. Nada se escribe ==\n")
ok("7.1 ninguna escritura a S3 en toda la prueba", .mem_escrituras == 0L)

cat("\n== 8. Las herramientas sobre este ctx ==\n")
STAFF <- usuario_de("finance", extra = c("can_approve_clients", "can_view_client_audit_logs", "can_manage_hopdesk_perms"),
                    user = "mouse", is_staff = TRUE)
tb <- asesor_tabla_nueva(); ctx8 <- asesor_staff_contexto(PRINC_P, ahora = AHORA)
ofr <- asesor_staff_herramientas_ofrecidas(STAFF)
corre <- function(id, e = stats::setNames(list(), character())) asesor_staff_correr_herramienta(id, e, ofr, STAFF, ctx8, tb)
c1 <- corre("staff_clientes", list(estado = "todos"))
k <- asesor_codigo(tb, "K", "norteficticio")
salidas <- c(c1$contenido, corre("staff_actividad_cliente", list(cliente = k))$contenido,
             corre("staff_usuarios", list(cliente = ""))$contenido, corre("staff_pendientes")$contenido,
             corre("staff_consumo_asesores")$contenido)
r8 <- lapply(salidas, J)
ok("8.1 todas corren con estado ok", all(vapply(r8, function(x) identical(x$estado, "ok"), logical(1))))
ok("8.2 clientes: 2 activos, 1 archivado", identical(r8[[1]]$totales$activos, 2L) && identical(r8[[1]]$totales$archivados, 1L))
ok("8.3 usuarios: 3, 1 con huella, 1 bloqueada, 1 invitacion pendiente, 1 nunca entro",
   identical(r8[[3]]$usuarios, 3L) && identical(r8[[3]]$con_huella, 1L) && identical(r8[[3]]$cuentas_bloqueadas, 1L) &&
     identical(r8[[3]]$invitaciones_pendientes, 1L) && identical(r8[[3]]$nunca_entraron, 1L))
ok("8.4 pendientes: 1 solicitud, 1 acceso vigente, 1 correo fallido, 1 aviso sin leer",
   identical(r8[[4]]$solicitudes_cliente, 1L) && identical(r8[[4]]$accesos_vigentes, 1L) && identical(r8[[4]]$correos_fallidos, 1L) &&
     identical(r8[[4]]$avisos_sin_leer, 1L) && identical(r8[[4]]$solicitudes_salto, 0L))
ok("8.5 actividad: 1 persona, 1 accion en bancos", identical(r8[[2]]$personas_activas, 1L) && identical(r8[[2]]$modulos[[1]]$modulo, "bancos"))
ok("8.6 solo campos de la lista blanca", all(unique(unlist(lapply(r8, asesor_campos))) %in% ASESOR_STAFF_CAMPOS_PERMITIDOS))
ok("8.7 ninguna salida trae datos reales", !length(datos_reales_en(salidas)), paste(datos_reales_en(salidas), collapse = ", "))
ok("8.8 y nada se escribio", .mem_escrituras == 0L)

cat("\n== 9. Cuando esta activo ==\n")
PRINC <- usuario_de(nivel_tope(), user = "mouse", is_staff = TRUE)
DEV <- "antiguedad-rds-dev"
ok("9.1 el nivel principal, en dev, con la llave de staff: activo", isTRUE(asesor_staff_activo(PRINC, DEV, con_llave = TRUE)))
ok("9.2 sin la llave de staff: no", !asesor_staff_activo(PRINC, DEV, con_llave = FALSE))
ok("9.3 con la llave del cliente puesta y sin la de staff: no (nunca la usa en su lugar)",
   nzchar(Sys.getenv("ANTHROPIC_API_KEY")) && !nzchar(Sys.getenv(ASESOR_STAFF_VAR_LLAVE)) && !asesor_staff_activo(PRINC, DEV))
ok("9.4 la variable es la de staff, distinta de la del cliente", identical(ASESOR_STAFF_VAR_LLAVE, "ANTHROPIC_API_KEY_STAFF"))
ok("9.5 en el bucket de prod: no (piloto solo en dev)", !asesor_staff_activo(PRINC, "antiguedad-rds", con_llave = TRUE))
ok("9.6 una sesion de cliente con el permiso: no", !asesor_staff_activo(modifyList(PRINC, list(is_staff = FALSE)), DEV, con_llave = TRUE))
ok("9.7 por omision solo el nivel principal tiene el permiso",
   identical(Filter(function(t) isTRUE(puede(usuario_de(t), "can_use_asesor_staff")), niveles_todos()), nivel_tope()))
ok("9.8 staff de nivel hopdesk sin el permiso: no; con el permiso suelto: si",
   !asesor_staff_activo(usuario_de("hopdesk", is_staff = TRUE), DEV, con_llave = TRUE) &&
     isTRUE(asesor_staff_activo(usuario_de("hopdesk", extra = "can_use_asesor_staff", is_staff = TRUE), DEV, con_llave = TRUE)))
ok("9.9 NULL: no", !asesor_staff_activo(NULL, DEV, con_llave = TRUE))
ok("9.10 el permiso es interno", isTRUE(PERMISOS$can_use_asesor_staff$interno))

cat("\n== 10. Quien pregunta acota lo que se lee ==\n")
info_de <- function(tier, user = "luis", permitidos = "[]", is_staff = TRUE)
  list(user = user, tier = tier, is_staff = is_staff, allowed_clients = permitidos)
ok("10.1 la persona: el nivel principal ve todo; otro staff con sus allowed_clients; un cliente o sin usuario: NULL",
   isTRUE(asesor_staff_persona(info_de(nivel_tope(), "Mouse"))$principal) &&
     identical(asesor_staff_persona(info_de(nivel_tope(), "Mouse"))$usuario, "mouse") &&
     identical(asesor_staff_persona(info_de("hopdesk", permitidos = "[\"PuertoInventado\"]"))$permitidos, "puertoinventado") &&
     isFALSE(asesor_staff_persona(info_de("hopdesk"))$principal) &&
     is.null(asesor_staff_persona(info_de(nivel_tope(), is_staff = FALSE))) && is.null(asesor_staff_persona(info_de("hopdesk", user = ""))) &&
     is.null(asesor_staff_persona(NULL)) && identical(asesor_staff_persona(info_de("hopdesk", permitidos = "no es json"))$permitidos, character()))
sembrar()
# luis (hopdesk): puertoinventado by allowed_clients; norteficticio by a live grant.
LUIS <- asesor_staff_persona(info_de("hopdesk", permitidos = "[\"puertoinventado\"]"))
cl <- asesor_staff_contexto(LUIS, ahora = AHORA)
ok("10.2 con su permiso y su acceso vigente ve los dos clientes activos", setequal(cl$registro()$client_id, c("norteficticio", "puertoinventado")))
SOLO <- asesor_staff_persona(info_de("hopdesk", user = "otra", permitidos = "[\"puertoinventado\"]"))
cs <- asesor_staff_contexto(SOLO, ahora = AHORA)
ok("10.3 sin acceso vigente, solo su cliente permitido", identical(cs$registro()$client_id, "puertoinventado"))
# norteficticio's folder must not be read for «otra»: make its read fail.
assign(".mem_falla", c(.mem_falla, "norteficticio/usuarios.rds"), envir = globalenv())
u3 <- tryCatch(cs$usuarios(), error = function(e) e)
ok("10.4 usuarios(): solo la carpeta de su cliente (la de otro, que falla, ni se lee)",
   is.data.frame(u3) && setequal(u3$client_id, "puertoinventado") && identical(u3$username, "carla.ejemplo"))
ok("10.5 el nivel principal sí lee todas: la carpeta que falla lo detiene",
   inherits(tryCatch(asesor_staff_contexto(PRINC_P, ahora = AHORA)$usuarios(), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, "norteficticio/usuarios.rds"), envir = globalenv())
ok("10.6 invitaciones y consumo: solo de sus clientes", nrow(cs$invitaciones()) == 0L && nrow(cs$consumo_clientes()) == 0L &&
     nrow(cl$invitaciones()) == 1L && nrow(cl$consumo_clientes()) == 1L)
ok("10.7 la actividad de un cliente que no ve se detiene sin leerse; visible() lo dice",
   inherits(tryCatch(cs$actividad("norteficticio"), error = function(e) e), "error") && !cs$visible("norteficticio") &&
     isTRUE(cs$visible("PuertoInventado")) && isTRUE(cl$visible("norteficticio")))
ok("10.8 un acceso vencido o revocado no cuenta", {
  sembrar()
  poner(HD("hop_grants.rds"), data.frame(id = c("g1", "g2"), request_id = "r", grantee = "otra", client_id = c("norteficticio", "viejoejemplo"),
    granted_by = "mouse", granted_at = AHORA - 60, expires_at = c(AHORA - 1, AHORA + 3600), revoked = c(FALSE, TRUE), stringsAsFactors = FALSE))
  identical(asesor_staff_contexto(SOLO, ahora = AHORA)$registro()$client_id, "puertoinventado") })
ok("10.9 los nombres para codificar son los de todo el registro (solo client_id y nombre)", {
  n <- cs$nombres_clientes(); setequal(n$client_id, c("norteficticio", "puertoinventado", "viejoejemplo")) &&
    identical(names(n), c("client_id", "display_name")) })
ok("10.10 sin persona no hay ctx", inherits(tryCatch(asesor_staff_contexto(NULL), error = function(e) e), "error") &&
     inherits(tryCatch(asesor_staff_contexto("mouse"), error = function(e) e), "error"))
ok("10.11 nada se escribio", .mem_escrituras == 0L)
sembrar(); m12 <- new.env(parent = emptyenv())
v0 <- asesor_staff_contexto(LUIS, memo = m12, ahora = AHORA)$visible("norteficticio")
g <- get(HD("hop_grants.rds"), envir = .mem); g$revoked <- TRUE; poner(HD("hop_grants.rds"), g)
v30 <- asesor_staff_contexto(LUIS, memo = m12, ahora = AHORA + 30)$visible("norteficticio")
c61 <- asesor_staff_contexto(LUIS, memo = m12, ahora = AHORA + ASESOR_STAFF_ACCESOS_S + 1)
ok("10.12 un acceso revocado deja de abrir su cliente en ASESOR_STAFF_ACCESOS_S (60 s), no en los 10 min del memo",
   isTRUE(v0) && isTRUE(v30) && !c61$visible("norteficticio") && identical(c61$registro()$client_id, "puertoinventado") &&
     ASESOR_STAFF_ACCESOS_S == 60 && ASESOR_STAFF_ACCESOS_S < ASESOR_STAFF_MEMO_S)

terminar_prueba("test_asesor_staff_contexto")
