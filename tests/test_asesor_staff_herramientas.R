# =============================================================================
# tests/test_asesor_staff_herramientas.R -- the staff advisor's five tools
# (R/asesor_staff_herramientas.R, reportes/VEL_asesor_staff_paso0.md §3)
#   1  who is offered what: staff only; each tool by any one of its internal
#      permissions; a visit grant offers nothing
#   2  the definitions: strict, additionalProperties false, every property
#      required, plain ASCII, no numeric/string constraints
#   3  input validation
#   4  each tool's figures on synthetic data
#   5  the whitelist of fields and no real data (client ids, display names,
#      user names, emails, texts) in any output; mutant: a tool that adds a
#      display name fails both checks
#   6  a source that fails is «no_disponible», never 0
#   7  asesor_staff_correr_herramienta(): not offered, permission lost since,
#      invalid input, unknown K, a tool that throws
#   8  guardian: the file reads and writes nothing itself (no S3, no
#      persistence, no jump, no visit grants, no <<-)
#   9  the K and U codes: format, pattern, translation back
# Run from project root:  Rscript tests/test_asesor_staff_herramientas.R
# =============================================================================
cat("=== test_asesor_staff_herramientas ===\n\n")
source("tests/helpers/asesor_base.R")
J <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
TODAS <- names(ASESOR_STAFF_HERRAMIENTAS)
AHORA <- as.POSIXct("2026-12-23 18:00:00", tz = "UTC")

# ── Synthetic hd-admin ──────────────────────────────────────────────────────
REGISTRO <- data.frame(
  client_id = c("norteficticio", "puertoinventado", "deltaimaginario", "viejoejemplo"),
  display_name = c("Transportes Norte Ficticio", "Puerto Inventado Logistica", "Grupo Delta Imaginario", "Viejo Ejemplo SA"),
  max_users = c(10L, 5L, 8L, 3L), current_users = c(4L, 2L, 3L, 1L),
  contact_email = c("dueno@norte-ficticio.mx", "admin@puerto-inventado.mx", "conta@delta-imaginario.mx", "x@viejo-ejemplo.mx"),
  status = c("active", "active", "active", "archived"),
  created_at = c("2026-03-02", "2026-06-15", "2026-11-20", "2025-12-01"), created_by = "mouse",
  stringsAsFactors = FALSE)
USUARIOS <- data.frame(
  username = c("ana.ficticia", "beto.inventado", "carla.ejemplo", "dario.prueba", "eva.sintetica", "fer.borrada"),
  display_name = c("Ana Ficticia Lopez", "Beto Inventado Ruiz", "Carla Ejemplo Diaz", "Dario Prueba Mena", "Eva Sintetica Sol", "Fer Borrada"),
  email = c("ana@norte-ficticio.mx", "beto@norte-ficticio.mx", "carla@puerto-inventado.mx", "dario@delta-imaginario.mx",
            "eva@delta-imaginario.mx", "fer@norte-ficticio.mx"),
  tier = c("admin", "finance", "admin", "finance", "compras", "finance"),
  client_id = c("norteficticio", "norteficticio", "puertoinventado", "deltaimaginario", "deltaimaginario", "norteficticio"),
  last_login = c("2026-12-22 10:00:00", "2026-10-01 09:00:00", "2026-12-20 12:00:00", NA, "2026-12-23 08:00:00", "2026-12-01 08:00:00"),
  activo = TRUE, deleted = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
  stringsAsFactors = FALSE)
INVITACIONES <- data.frame(token = c("tok-ficticio-1", "tok-ficticio-2", "tok-ficticio-3"),
  email = c("nueva@norte-ficticio.mx", "otra@puerto-inventado.mx", "vieja@norte-ficticio.mx"),
  display_name = c("Nueva Persona Ficticia", "Otra Persona", "Vieja Invitada"),
  client_id = c("norteficticio", "puertoinventado", "norteficticio"), tier = "finance", invited_by = "ana.ficticia",
  created_at = "2026-12-01", expires_at = c("2026-12-30T00:00:00", "2026-12-31T00:00:00", "2026-12-10T00:00:00"),
  accepted_at = NA, status = c("pending", "pending", "pending"), stringsAsFactors = FALSE)
HUELLAS <- data.frame(username = c("ana.ficticia", "ana.ficticia", "eva.sintetica"), stringsAsFactors = FALSE)
BLOQUEOS <- data.frame(huella = c("h1", "h2"), fallos = c(5L, 6L),
                       ultimo_fallo = AHORA - 60, bloqueado_hasta = c(AHORA + 600, AHORA - 600), stringsAsFactors = FALSE)
actividad_de <- function(cid) {
  r <- function(user, module, action, horas, desc = "Pago a Aceros Ficticios del Bajio SA de CV")
    tibble::tibble(id = "x", ts = AHORA - horas * 3600, user = user, module = module, action = action,
                   description = desc, target_id = "1f0e2d3c-4b5a-6978-8a9b-0c1d2e3f4a5b", s3_key = NA_character_,
                   client_id = cid, metadata = "{\"correo\":\"pagos@ficticio-ejemplo.mx\"}")
  switch(cid,
    norteficticio = dplyr::bind_rows(r("ana.ficticia", "auth", "login", 30), r("ana.ficticia", "bancos", "importar", 29),
                                     r("ana.ficticia", "bancos", "datos_fallido", 28), r("beto.inventado", "pagar_hoy", "confirmar", 50),
                                     r("beto.inventado", "pagar_hoy", "confirmar", 24 * 45)),   # 45 days ago: out
    puertoinventado = r("carla.ejemplo", "auth", "login", 24 * 12),
    deltaimaginario = .APP_AUDIT_SCHEMA(),
    viejoejemplo = r("x", "auth", "login", 24 * 300),
    NULL)
}
ESTADO <- list(falla = character(), ocultos = character())
fuente <- function(nombre, valor) function(...) if (nombre %in% ESTADO$falla) stop("fuente caida") else valor
CONSUMO_CLI <- data.frame(mes = c("2026-12", "2026-12", "2026-11"), dia = "2026-12-20",
                          client_id = c("norteficticio", "puertoinventado", "norteficticio"), user = "ana.ficticia",
                          preguntas = c(12L, 3L, 50L), llamadas = 20L, tokens_entrada = 0, tokens_cache_escritura = 0,
                          tokens_cache_lectura = 0, tokens_salida = 0, usd = c(1.234, 0.4, 9), actualizado = "",
                          stringsAsFactors = FALSE)
CONSUMO_STAFF <- CONSUMO_CLI[1, ]; CONSUMO_STAFF$client_id <- "hd-admin"; CONSUMO_STAFF$usd <- 2.5; CONSUMO_STAFF$preguntas <- 30L
ctx_staff <- function() list(
  ahora = AHORA, usuario = "mouse",
  registro = fuente("registro", REGISTRO), usuarios = fuente("usuarios", USUARIOS),
  invitaciones = fuente("invitaciones", INVITACIONES), huellas = fuente("huellas", HUELLAS),
  bloqueos = fuente("bloqueos", BLOQUEOS),
  visible = function(cid) if ("visible" %in% ESTADO$falla) stop("caida") else !(tolower(cid) %in% ESTADO$ocultos),
  actividad = function(cid) if ("actividad" %in% ESTADO$falla || paste0("actividad_", cid) %in% ESTADO$falla) stop("caida") else actividad_de(cid),
  solicitudes_cliente = fuente("solicitudes_cliente", data.frame(status = c("pending", "approved", "pending"),
                                notes = "Cliente referido por Transportes Norte Ficticio", stringsAsFactors = FALSE)),
  solicitudes_salto = fuente("solicitudes_salto", data.frame(status = c("pending", "resolved"), message = "hola", stringsAsFactors = FALSE)),
  accesos = fuente("accesos", data.frame(grantee = "luis", client_id = "norteficticio",
                                         expires_at = c(AHORA + 3600, AHORA + 86400 * 3, AHORA - 10, NA),
                                         revoked = c(FALSE, FALSE, FALSE, FALSE), stringsAsFactors = FALSE)),
  correos = fuente("correos", data.frame(to = "x@norte-ficticio.mx", status = c("failed", "sent", "pending", "failed"), stringsAsFactors = FALSE)),
  emergencia = fuente("emergencia", data.frame(username = c("beto.inventado"), stringsAsFactors = FALSE)),
  avisos = fuente("avisos", data.frame(message = "Viejo Ejemplo SA llego a su limite", read_by = c("[\"mouse\"]", "[]", "[\"luis\"]"),
                                       stringsAsFactors = FALSE)),
  consumo_clientes = fuente("consumo_clientes", CONSUMO_CLI), consumo_staff = fuente("consumo_staff", CONSUMO_STAFF))

REALES <- unique(c(REALES, REGISTRO$client_id, REGISTRO$display_name, REGISTRO$contact_email, USUARIOS$username,
                   USUARIOS$display_name, USUARIOS$email, INVITACIONES$email, INVITACIONES$display_name, INVITACIONES$token,
                   "Norte Ficticio", "Puerto Inventado", "Delta Imaginario", "Viejo Ejemplo", "llego a su limite", "referido"))
assign("REALES", REALES, envir = globalenv())

staff_con <- function(perms = character(), tier = "finance") {
  base <- c("can_approve_clients", "can_jump_clients", "can_view_client_audit_logs", "can_manage_hopdesk_perms")
  usuario_de(tier, extra = perms, quita = setdiff(base, perms), user = "mouse", is_staff = TRUE)
}
STAFF_TODO <- staff_con(c("can_approve_clients", "can_jump_clients", "can_view_client_audit_logs", "can_manage_hopdesk_perms"))
correr <- function(id, entrada = stats::setNames(list(), character()), u = STAFF_TODO, tabla = asesor_tabla_nueva(), ctx = ctx_staff())
  asesor_staff_correr_herramienta(id, entrada, TODAS, u, ctx, tabla)

cat("== 1. Quien recibe que ==\n")
ok("1.1 un cliente (no staff) con todos los permisos: ninguna",
   !length(asesor_staff_herramientas_ofrecidas(usuario_de("admin", extra = c("can_approve_clients", "can_view_client_audit_logs",
     "can_manage_hopdesk_perms", "can_jump_clients")))))
ok("1.2 staff sin permisos internos: solo staff_pendientes", identical(asesor_staff_herramientas_ofrecidas(staff_con()), "staff_pendientes"))
ok("1.3 staff con todos: las cinco en orden", identical(asesor_staff_herramientas_ofrecidas(STAFF_TODO), TODAS))
ok("1.4 can_jump_clients sola: clientes y pendientes",
   identical(asesor_staff_herramientas_ofrecidas(staff_con("can_jump_clients")), c("staff_clientes", "staff_pendientes")))
ok("1.5 can_view_client_audit_logs sola: actividad, usuarios y pendientes",
   identical(asesor_staff_herramientas_ofrecidas(staff_con("can_view_client_audit_logs")),
             c("staff_actividad_cliente", "staff_usuarios", "staff_pendientes")))
ok("1.6 can_manage_hopdesk_perms sola: usuarios, pendientes y consumo",
   identical(asesor_staff_herramientas_ofrecidas(staff_con("can_manage_hopdesk_perms")),
             c("staff_usuarios", "staff_pendientes", "staff_consumo_asesores")))
ok("1.7 NULL: ninguna", !length(asesor_staff_herramientas_ofrecidas(NULL)))
ok("1.8 cada permiso del registro existe", all(unlist(ASESOR_STAFF_HERRAMIENTAS) %in% permisos_claves()))
ok("1.9 todos los permisos del registro son internos",
   all(vapply(unique(unlist(ASESOR_STAFF_HERRAMIENTAS)), function(p) isTRUE(PERMISOS[[p]]$interno), logical(1))))

cat("\n== 2. Definiciones ==\n")
defs <- asesor_staff_definiciones(TODAS)
ok("2.1 una por herramienta, con su nombre", identical(vapply(defs, `[[`, "", "name"), TODAS))
ok("2.2 strict y additionalProperties false", all(vapply(defs, function(d) isTRUE(d$strict) && identical(d$input_schema$additionalProperties, FALSE), logical(1))))
ok("2.3 required = todas las propiedades", all(vapply(defs, function(d) setequal(unlist(d$input_schema$required), names(d$input_schema$properties)), logical(1))))
js <- asesor_json(defs)
ok("2.4 sin restricciones numericas ni de texto", !grepl("minLength|maxLength|minimum|maximum|pattern|format", js))
ok("2.5 descripciones en ASCII y sin datos", !grepl("[^ -~]", js) && !length(datos_reales_en(js)))
ok("2.6 {} cuando no hay propiedades", grepl('"properties":\\{\\}', asesor_json(asesor_staff_definiciones("staff_pendientes"))))
ok("2.7 nombres sin chocar con los del asesor del cliente", !length(intersect(TODAS, ASESOR_HERRAMIENTAS$id)))

cat("\n== 3. Validacion de entrada ==\n")
v <- asesor_staff_validar_entrada
ok("3.1 estado valido", is.null(v("staff_clientes", list(estado = "todos"))))
ok("3.2 estado fuera de la lista", identical(v("staff_clientes", list(estado = "borrados")), "estado"))
ok("3.3 campo de mas", identical(v("staff_clientes", list(estado = "todos", x = 1)), "campos"))
ok("3.4 actividad con K bien formado", is.null(v("staff_actividad_cliente", list(cliente = "K001"))))
ok("3.5 actividad sin cliente: no", identical(v("staff_actividad_cliente", list(cliente = "")), "cliente"))
ok("3.6 usuarios sin cliente: si", is.null(v("staff_usuarios", list(cliente = ""))))
ok("3.7 un client_id crudo no pasa", identical(v("staff_usuarios", list(cliente = "norteficticio")), "cliente"))
ok("3.8 un C de contraparte no pasa", identical(v("staff_actividad_cliente", list(cliente = "C0001")), "cliente"))
ok("3.9 entrada que no es lista", identical(v("staff_pendientes", "x"), "entrada"))

cat("\n== 4. Cifras ==\n")
tb <- asesor_tabla_nueva()
r1 <- J(correr("staff_clientes", list(estado = "activos"), tabla = tb)$contenido)
ok("4.1 activos 3, archivados 1", identical(r1$totales$activos, 3L) && identical(r1$totales$archivados, 1L))
ok("4.2 sin actividad 7 d: Puerto (12 d) y Delta (sin registro) = 2; 30 d: Delta = 1",
   identical(r1$totales$sin_actividad_7, 2L) && identical(r1$totales$sin_actividad_30, 1L))
ok("4.3 activos: 3 filas, primero el que nunca tuvo actividad", r1$n == 3L && length(r1$clientes) == 3L &&
     identical(r1$clientes[[1]]$dias_sin_actividad, "sin_registro"))
k_norte <- asesor_codigo(tb, "K", "norteficticio")
ok("4.4 los clientes salen como K y el K se traduce al nombre", grepl("^K[0-9]{3}$", k_norte) &&
     identical(asesor_traducir(k_norte, tb), "Transportes Norte Ficticio"))
fila_norte <- Filter(function(x) identical(x$cliente, k_norte), r1$clientes)[[1]]
ok("4.5 Norte: 4 de 10 usuarios, alta 2026-03, 1 dia sin actividad",
   identical(fila_norte$usuarios, 4L) && identical(fila_norte$max_usuarios, 10L) && identical(fila_norte$alta, "2026-03") &&
     identical(fila_norte$dias_sin_actividad, 1L))
r1t <- J(correr("staff_clientes", list(estado = "todos"))$contenido)
ok("4.6 todos: 4 filas", r1t$n == 4L)

r2 <- J(correr("staff_actividad_cliente", list(cliente = k_norte), tabla = tb)$contenido)
ok("4.7 Norte, 30 dias: 2 personas, 4 acciones (la de hace 45 d fuera), 1 fallida",
   identical(r2$personas_activas, 2L) && identical(r2$acciones, 4L) && identical(r2$fallidas, 1L))
ok("4.8 personas como U, la de mas acciones primero", grepl("^U[0-9]{3}$", r2$personas[[1]]$persona) &&
     identical(r2$personas[[1]]$acciones, 3L) && identical(asesor_traducir(r2$personas[[1]]$persona, tb), "ana.ficticia"))
mb <- Filter(function(m) identical(m$modulo, "bancos"), r2$modulos)[[1]]
ok("4.9 bancos: 2 acciones, 1 fallida", identical(mb$acciones, 2L) && identical(mb$fallidas, 1L))
ok("4.10 el periodo va de 2026-11-23 a 2026-12-23", identical(r2$desde, "2026-11-23") && identical(r2$hasta, "2026-12-23"))

r3 <- J(correr("staff_usuarios", list(cliente = ""), tabla = tb)$contenido)
ok("4.11 todos: 5 vivos (la borrada fuera), 1 nunca entro, 1 sin entrar en 30 d",
   identical(r3$usuarios, 5L) && identical(r3$nunca_entraron, 1L) && identical(r3$sin_entrar_30, 1L))
ok("4.12 con huella 2 (Ana cuenta una vez), 1 bloqueada vigente", identical(r3$con_huella, 2L) && identical(r3$cuentas_bloqueadas, 1L))
ok("4.13 invitaciones: 2 pendientes, 1 vencida", identical(r3$invitaciones_pendientes, 2L) && identical(r3$invitaciones_vencidas, 1L))
ok("4.14 por nivel: admin 2, compras 1, finance 2",
   identical(vapply(r3$por_nivel, function(x) paste0(x$nivel, x$n), ""), c("admin2", "compras1", "finance2")))
ok("4.15 por cliente con K", length(r3$por_cliente) == 3L && all(grepl("^K[0-9]{3}$", vapply(r3$por_cliente, `[[`, "", "cliente"))))
r3n <- J(correr("staff_usuarios", list(cliente = k_norte), tabla = tb)$contenido)
ok("4.16 solo Norte: 2 usuarios, 1 pendiente y 1 vencida, sin por_cliente",
   identical(r3n$usuarios, 2L) && identical(r3n$invitaciones_pendientes, 1L) && identical(r3n$invitaciones_vencidas, 1L) &&
     is.null(r3n$por_cliente) && identical(r3n$cliente, k_norte))

r4 <- J(correr("staff_pendientes")$contenido)
ok("4.17 pendientes: 2 solicitudes de cliente, 1 de salto", identical(r4$solicitudes_cliente, 2L) && identical(r4$solicitudes_salto, 1L))
ok("4.18 accesos: 3 vigentes (uno sin vencimiento), 1 vence en 24 h", identical(r4$accesos_vigentes, 3L) && identical(r4$accesos_vencen_24h, 1L))
ok("4.19 correos 2 fallidos y 1 pendiente; 1 bloqueo; 2 avisos sin leer para mouse",
   identical(r4$correos_fallidos, 2L) && identical(r4$correos_pendientes, 1L) && identical(r4$bloqueos_emergencia, 1L) &&
     identical(r4$avisos_sin_leer, 2L))

r5 <- J(correr("staff_consumo_asesores", tabla = tb)$contenido)
ok("4.20 consumo del mes: clientes 1.63 de 150, staff 2.5 de 50",
   identical(r5$mes, "2026-12") && isTRUE(all.equal(r5$asesor_clientes$usd, 1.63)) && identical(r5$asesor_clientes$preguntas, 15L) &&
     isTRUE(r5$asesor_clientes$tope == ASESOR_TOPE_USD) && isTRUE(all.equal(r5$asesor_staff$usd, 2.5)) &&
     isTRUE(r5$asesor_staff$tope == 50))
ok("4.21 por cliente: el que mas gasta primero, con K", identical(r5$por_cliente[[1]]$cliente, k_norte) && length(r5$por_cliente) == 2L)

cat("\n== 5. Lista blanca y datos reales ==\n")
ESTADO$falla <- character()
salidas <- list(r1, r1t, r2, r3, r3n, r4, r5)
campos <- unique(unlist(lapply(salidas, asesor_campos)))
ok("5.1 solo campos de la lista blanca", all(campos %in% ASESOR_STAFF_CAMPOS_PERMITIDOS),
   paste(setdiff(campos, ASESOR_STAFF_CAMPOS_PERMITIDOS), collapse = ","))
crudos <- c(correr("staff_clientes", list(estado = "todos"), tabla = tb)$contenido,
            correr("staff_actividad_cliente", list(cliente = k_norte), tabla = tb)$contenido,
            correr("staff_usuarios", list(cliente = ""), tabla = tb)$contenido,
            correr("staff_usuarios", list(cliente = k_norte), tabla = tb)$contenido,
            correr("staff_pendientes", tabla = tb)$contenido,
            correr("staff_consumo_asesores", tabla = tb)$contenido)
ok("5.2 ninguna salida trae client_id, nombres, usuarios, correos ni textos", !length(datos_reales_en(crudos)),
   paste(datos_reales_en(crudos), collapse = ", "))
mutante <- ASESOR_STAFF_FUNCIONES$staff_clientes
ASESOR_STAFF_FUNCIONES$staff_clientes <- function(ctx, tabla, entrada) { r <- mutante(ctx, tabla, entrada); r$nombre <- REGISTRO$display_name[1]; r }
mut <- correr("staff_clientes", list(estado = "todos"))
ok("5.3 mutante: una salida con un nombre falla las dos revisiones",
   !all(asesor_campos(J(mut$contenido)) %in% ASESOR_STAFF_CAMPOS_PERMITIDOS) && length(datos_reales_en(mut$contenido)) > 0L)
ASESOR_STAFF_FUNCIONES$staff_clientes <- mutante

cat("\n== 6. Fuentes caidas ==\n")
ESTADO$falla <- "registro"
ok("6.1 registro caido: staff_clientes no_disponible", identical(J(correr("staff_clientes", list(estado = "todos"))$contenido)$estado, "no_disponible"))
ESTADO$falla <- "actividad_puertoinventado"
r6 <- J(correr("staff_clientes", list(estado = "activos"), tabla = tb)$contenido)
p6 <- Filter(function(x) identical(x$cliente, asesor_codigo(tb, "K", "puertoinventado")), r6$clientes)[[1]]
ok("6.2 la actividad de un cliente caida: «no_disponible» en su fila y no cuenta como inactivo",
   identical(p6$dias_sin_actividad, "no_disponible") && identical(r6$totales$sin_actividad_7, 1L))
ESTADO$falla <- "actividad"
ok("6.3 actividad caida: staff_actividad_cliente no_disponible",
   identical(J(correr("staff_actividad_cliente", list(cliente = k_norte), tabla = tb)$contenido)$estado, "no_disponible"))
ESTADO$falla <- "usuarios"
ok("6.4 usuarios caidos: no_disponible", identical(J(correr("staff_usuarios", list(cliente = ""))$contenido)$estado, "no_disponible"))
ESTADO$falla <- c("huellas", "invitaciones", "bloqueos")
r64 <- J(correr("staff_usuarios", list(cliente = ""))$contenido)
ok("6.5 huellas, invitaciones y bloqueos caidos: cada uno «no_disponible», no 0",
   identical(r64$con_huella, "no_disponible") && identical(r64$invitaciones_pendientes, "no_disponible") &&
     identical(r64$cuentas_bloqueadas, "no_disponible") && identical(r64$usuarios, 5L))
ESTADO$falla <- c("correos", "accesos")
r65 <- J(correr("staff_pendientes")$contenido)
ok("6.6 pendientes con fuentes caidas: «no_disponible» en esas, el resto con cifra",
   identical(r65$correos_fallidos, "no_disponible") && identical(r65$accesos_vigentes, "no_disponible") && identical(r65$solicitudes_cliente, 2L))
ESTADO$falla <- "consumo_staff"
ok("6.7 consumo de staff caido: no_disponible, el de clientes con cifra",
   { r <- J(correr("staff_consumo_asesores")$contenido); identical(r$asesor_staff, "no_disponible") && is.list(r$asesor_clientes) })
ESTADO$falla <- character()

cat("\n== 7. Correr una herramienta ==\n")
e <- function(x) J(x$contenido)$motivo
ok("7.1 no ofrecida al abrir", identical(e(asesor_staff_correr_herramienta("staff_pendientes", list(), "staff_clientes", STAFF_TODO, ctx_staff(), asesor_tabla_nueva())),
                                         "herramienta_no_disponible"))
ok("7.2 permiso perdido desde que se abrio", identical(e(correr("staff_consumo_asesores", u = staff_con())), "herramienta_no_disponible"))
ok("7.3 ya no es staff", identical(e(correr("staff_pendientes", u = modifyList(STAFF_TODO, list(is_staff = FALSE)))), "herramienta_no_disponible"))
ok("7.4 herramienta del cliente: no corre aqui", identical(e(correr("saldos_bancos")), "herramienta_no_disponible"))
ok("7.5 entrada invalida", identical(e(correr("staff_clientes", list(estado = "x"))), "entrada_invalida:estado"))
ok("7.6 un K que esta conversacion no conoce", identical(e(correr("staff_actividad_cliente", list(cliente = "K042"))), "cliente_desconocido"))
orig <- ASESOR_STAFF_FUNCIONES$staff_pendientes
ASESOR_STAFF_FUNCIONES$staff_pendientes <- function(...) stop("boom")
r7 <- q(correr("staff_pendientes"))
ok("7.7 una herramienta que truena: no_disponible con error_interno, ok", isTRUE(r7$ok) && identical(J(r7$contenido)$motivo, "error_interno"))
ASESOR_STAFF_FUNCIONES$staff_pendientes <- orig
tb7 <- asesor_tabla_nueva(); k7 <- asesor_codigo(tb7, "K", "norteficticio")
ESTADO$ocultos <- "norteficticio"
ok("7.8 un K que si conoce pero de un cliente que este staff no ve: cliente_desconocido en actividad y en usuarios",
   identical(e(correr("staff_actividad_cliente", list(cliente = k7), tabla = tb7)), "cliente_desconocido") &&
     identical(e(correr("staff_usuarios", list(cliente = k7), tabla = tb7)), "cliente_desconocido"))
ESTADO$ocultos <- character(); ESTADO$falla <- "visible"
ok("7.9 si no se puede saber si lo ve: no_disponible (ni datos ni «desconocido»)",
   identical(J(correr("staff_actividad_cliente", list(cliente = k7), tabla = tb7)$contenido)$estado, "no_disponible") &&
     identical(J(correr("staff_usuarios", list(cliente = k7), tabla = tb7)$contenido)$estado, "no_disponible"))
ESTADO$falla <- character()
ok("7.10 y si lo ve, responde", identical(J(correr("staff_actividad_cliente", list(cliente = k7), tabla = tb7)$contenido)$estado %||% "ok", "ok"))

cat("\n== 8. Guardian: el archivo no lee ni escribe por su cuenta ==\n")
llamadas <- local({
  ex <- parse("R/asesor_staff_herramientas.R", encoding = "UTF-8")
  out <- character(); asign <- character()
  visitar <- function(e) {
    if (is.call(e)) {
      f <- e[[1]]
      if (is.name(f)) out <<- c(out, as.character(f))
      if (is.call(f) && identical(f[[1]], as.name("::"))) out <<- c(out, paste0(as.character(f[[2]]), "::", as.character(f[[3]])))
      if (identical(f, as.name("<<-"))) asign <<- c(asign, deparse(e[[2]]))
      for (a in as.list(e)[-1]) if (!missing(a)) visitar(a)
    }
  }
  for (e in ex) visitar(e)
  list(f = unique(out), asign = asign)
})
prohibidas <- grep("s3|aws|^leer_|^read_|^load_|^save_|write|^modificar_|put_|jump|hop_|log_action|append_|readRDS|saveRDS|httr|callr|Sys.getenv",
                   llamadas$f, value = TRUE, ignore.case = TRUE)
ok("8.1 ninguna llamada a S3, persistencia, saltos, visitas, registro ni red", !length(prohibidas), paste(prohibidas, collapse = ","))
ok("8.2 sin <<-", !length(llamadas$asign), paste(llamadas$asign, collapse = ","))
ok("8.3 el texto del archivo no nombra hop_grants ni jump_client_id fuera de comentarios",
   { l <- readLines("R/asesor_staff_herramientas.R", encoding = "UTF-8"); l <- sub("#.*$", "", l)
     !any(grepl("hop_grants|jump_client_id|hop_requests", l)) })

cat("\n== 9. Codigos K y U ==\n")
t9 <- asesor_tabla_nueva()
ok("9.1 formatos K001 y U001", identical(asesor_codigo(t9, "K", "norteficticio", "Transportes Norte Ficticio"), "K001") &&
     identical(asesor_codigo(t9, "U", "ana.ficticia"), "U001"))
ok("9.2 misma llave sin importar mayusculas ni espacios", identical(asesor_codigo(t9, "K", " NorteFicticio "), "K001") &&
     identical(asesor_codigo(t9, "U", "ANA.FICTICIA"), "U001"))
ok("9.3 el patron reconoce K y U", grepl(ASESOR_CODIGO_PATRON, "K001 y U001", perl = TRUE))
ok("9.4 traducir regresa el nombre que ve la persona", identical(asesor_traducir("K001 y U001", t9), "Transportes Norte Ficticio y ana.ficticia"))
ok("9.5 asesor_valor(orig) da la llave original", identical(asesor_valor(t9, "K001", "orig"), "norteficticio"))
ok("9.6 un K desconocido se queda como esta", identical(asesor_traducir("K009", t9), "K009"))
ok("9.7 los C, R y P siguen igual", identical(asesor_codigo(t9, "C", "Aceros Ficticios del Bajio SA de CV"), "C0001") &&
     identical(asesor_codigo(t9, "P", "L1"), "P001"))

terminar_prueba("test_asesor_staff_herramientas")
