# =============================================================================
# tests/test_multifirma_ganchos.R
# The multifirma hooks (branch 4): what each protected action does when the
# client turned the multifirma on, over the core (R/multifirma.R), the card's
# hook (R/settings/settings_multifirma.R) and each module's applier, with S3
# in memory (tests/helpers/s3_memoria.R, restored at the end).
#   1  the rules: which account / bank-account / tier change needs signatures
#   2  the hook: free, proposal, or refused (staff, a visit, a failed read)
#   3  bank accounts: propose -> sign -> applied; or expired if it moved
#   4  accounts and tiers: the applier of each kind of change
#   5  the unlock: proposed by the principal tier, signed by the client
#   6  guardian: every protected action has its applier and its hook
# Mutants at the end: each must make at least one case fail.
# From the repo root: Rscript --vanilla tests/test_multifirma_ganchos.R
# =============================================================================
cat("=== test_multifirma_ganchos ===\n\n")
.pass <- 0L; .fail <- 0L; .callado <- FALSE
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { if (!.callado) cat("  ERROR:", conditionMessage(e), "\n"); FALSE })
  if (r) { .pass <<- .pass + 1L; if (!.callado) cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; if (!.callado) cat(" FAIL:", label, "\n") }
}
suppressPackageStartupMessages(library(shiny))
source("tests/helpers/s3_memoria.R")
ARCHIVOS <- c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/ui_components.R", "R/hd_registro.R", "R/hd_piezas.R",
              "R/monedas.R", "R/zona.R", "R/hd_columnas.R", "R/hd_table.R", "R/app_audit.R", "R/tema_registro.R",
              "R/email_service.R", "R/multifirma.R", "R/settings/settings_multifirma.R", "R/settings/settings_helpers.R",
              "R/settings/settings_cuentas.R", "R/usuarios_cuentas.R", "R/asesor_autorizados.R")
for (f in ARCHIVOS) suppressMessages(sys.source(f, envir = globalenv()))
for (e in parse("R/tiers_module.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c(".next_account_code", ".tiers_config_guardar"))
    eval(e, globalenv())
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))

CID <- "cli_mf"
CLI <- niveles_cliente()                       # highest first: IT, then the rest
TI <- CLI[1]
FIRMAS <- CLI[vapply(CLI, nivel_pide_firmas, logical(1))]
SIN <- CLI[length(CLI)]                        # the lowest client tier: no critical permission
CON <- CLI[vapply(CLI, function(t) !nivel_pide_firmas(t) && any(permisos_resueltos(t)[intersect(MULTIFIRMA_PERMISOS_CRITICOS, permisos_claves())]), logical(1))][1]
GESTOR <- FIRMAS[length(FIRMAS)]               # a "firmas" tier below IT
cuenta <- function(u, tier = SIN, permisos = "{}", activo = TRUE, deleted = FALSE)
  data.frame(username = u, tier = tier, permisos = permisos, activo = activo, deleted = deleted, stringsAsFactors = FALSE)

# Stand-ins: the account table, e-mail, notices, the sync bus, initials.
USUARIOS <- data.frame(
  username = c("ana", "beto", "caro", "dani", "eli"), display_name = c("Ana", "Beto", "Caro", "Dani", "Eli"),
  tier = c(SIN, SIN, SIN, GESTOR, SIN), permisos = "{}", email = paste0(c("ana", "beto", "caro", "dani", "eli"), "@x.test"),
  password_changed_at = "2026-01-01T00:00:00Z", activo = TRUE, deleted = FALSE, deleted_at = NA_character_,
  account_code = sprintf("U%04d", 1:5), stringsAsFactors = FALSE)
.db <- USUARIOS
auth_load_usuarios <- function(client_id = NULL) .db
.guardados <- list()
auth_save_usuarios <- function(df, client_id = NULL, base = NULL, evento = NULL, ...) {
  .guardados[[length(.guardados) + 1L]] <<- list(cid = client_id, evento = evento); .db <<- df; invisible(df) }
# usuarios_cuentas.R's own two, put back after each mutant re-sources it.
dobles <- function() {
  guardar_cuenta_nueva <<- function(usuarios, fila, client_id, ocupados = character(), evento = NULL, acceso_staff = FALSE) {
    .guardados[[length(.guardados) + 1L]] <<- list(cid = client_id, evento = evento, fila = fila)
    .db <<- .hd_admin_agregar(usuarios, fila); invisible(fila$username) }
  .usuarios_en_credenciales <<- function() character()
}
dobles()
update_client_user_count <- function(client_id) invisible(NULL)
.correos <- list()
send_email <- function(to, subject, html, queue_on_fail = TRUE) { .correos[[length(.correos) + 1L]] <<- list(to = to, asunto = subject, html = html); TRUE }
read_client_registry <- function() data.frame(client_id = CID, display_name = "Cliente MF", stringsAsFactors = FALSE)
.avisos <- character()
showNotification <- function(ui, ...) { .avisos <<- c(.avisos, paste(as.character(ui), collapse = "")); invisible("id") }
.bumps <- character()
bump_sync_version <- function(name, client_id = NULL) { .bumps <<- c(.bumps, paste(name, client_id)); invisible(1L) }
iniciales_vigentes <- function(df, tabla, client_id, mapa = NULL) df
.read_username_index <- function() data.frame(username = c("eli", "staffy"), home_folder = c(CID, "hd-admin"),
                                              active = TRUE, stringsAsFactors = FALSE)

.invites <- list()
create_invite <- function(...) { .invites[[length(.invites) + 1L]] <<- list(...); paste0("tok", length(.invites)) }
invite_activation_url <- function(token, session = NULL) paste0("https://hd.test/?invite=", token)
email_invite_html <- function(display_name, cliente, url, ...) paste("<p>", display_name, cliente, url, "</p>")
correo_tema <- function(...) NULL

shared_de <- function(nombre, staff = FALSE, visita = NULL, casa = CID)
  list(current_user = function() nombre,
       current_user_info = function() list(user = nombre, tier = if (staff) niveles_staff()[1] else SIN, is_staff = staff),
       home_client_id = function() casa, jump_client_id = function() visita, effective_client_id = function() CID)
sesion <- function() { s <- list(userData = new.env()); s$userData$firmados <- list()
  s$userData$multifirma_firmar <- function(id, resumen, contexto)
    s$userData$firmados[[length(s$userData$firmados) + 1L]] <- list(id = id, contexto = contexto); s }

encender <- function(acciones = MULTIFIRMA_ACCIONES) {
  c0 <- multifirma_config_apagada()
  c0$estado <- "encendida"; c0$m <- 2L; c0$acciones <- acciones; c0$quien_cambia <- "firmantes"
  c0$firmantes <- data.frame(usuario = c("ana", "beto", "caro"), obligatorio = FALSE, acepto_en = "2026-01-02T00:00:00Z",
                             suspendido_en = NA_character_, stringsAsFactors = FALSE)
  q(modificar_multifirma_config(CID, function(cfg, df) .mf_config_a_fila(c0)))
}
reiniciar <- function() {
  s3_memoria_reset(); .db <<- USUARIOS; .guardados <<- list(); .correos <<- list(); .avisos <<- character(); .bumps <<- character()
}
props <- function() multifirma_propuestas_leer(CID)
firmar_y_aplicar <- function(id, quienes = c("ana", "beto")) {
  if (length(id) != 1L) return(list(ok = FALSE, motivo = "sin_propuesta"))
  for (u in quienes) q(modificar_multifirma_firmar(CID, id, u, "contrasena", "2026-01-01T00:00:00Z"))
  p <- props(); p <- p[p$id == id, , drop = FALSE]
  q(modificar_multifirma_aplicar_lista(CID, id, p$accion, p$objetivo,
      evento = list(usuario = "beto", modulo = "multifirma", accion = "multifirma_aplicar", descripcion = "x")))
}
fila_cta <- function(id, cuenta = "12345678901", clabe = "012345678901234567", banco = "b1", default = FALSE, activa = TRUE,
                     alias = "Op", empresa = "AAA", moneda = "MXN")
  tibble::tibble(id = id, banco_id = banco, Empresa = empresa, razon_social = "", rfc = "", Moneda = moneda, alias = alias,
                 cuenta = cuenta, clabe_interbancaria = clabe, is_ppl_default = default, saldo_inicial = 0, activa = activa)
poner_cuentas <- function(df) q(modificar_tabla_completa(S3_KEYS$ctas_cuentas, CID, .schema_ctas_cuentas, function(t) df))
cuentas_s3 <- function() .cuentas_leer_frescas(CID)

casos <- function() {
  # ── 1 the rules ──
  ok("1.1 cuenta bancaria nueva pide firmas", cuenta_requiere_firmas(fila_cta("c1")[0, ], fila_cta("c1")))
  previa <- fila_cta("c1")
  ok("1.2 solo alias, saldo o PPL: no pide", !cuenta_requiere_firmas(previa, fila_cta("c1", alias = "Otro", default = TRUE)))
  ok("1.3 otro número, CLABE o banco: pide", cuenta_requiere_firmas(previa, fila_cta("c1", cuenta = "999")) &&
       cuenta_requiere_firmas(previa, fila_cta("c1", clabe = "999")) && cuenta_requiere_firmas(previa, fila_cta("c1", banco = "b2")))
  ok("1.4 reactivar una cuenta desactivada: pide", cuenta_requiere_firmas(fila_cta("c1", activa = FALSE), fila_cta("c1")))
  f <- c("ana", "beto", "caro")
  ok("1.5 crear: un nivel «firmas» pide; el nivel más bajo no", multifirma_usuario_requiere(NULL, cuenta("x", GESTOR), f) &&
       multifirma_usuario_requiere(NULL, cuenta("x", TI), f) && !multifirma_usuario_requiere(NULL, cuenta("x", SIN), f))
  ok("1.6 crear con un permiso crítico (por su nivel o a mano): pide", multifirma_usuario_requiere(NULL, cuenta("x", CON), f) &&
       multifirma_usuario_requiere(NULL, cuenta("x", SIN, '{"can_confirm_payments":true}'), f))
  ok("1.7 crear inactiva no pide; reactivarla sí", !multifirma_usuario_requiere(NULL, cuenta("x", GESTOR, activo = FALSE), f) &&
       multifirma_usuario_requiere(cuenta("x", SIN, activo = FALSE), cuenta("x", SIN), f) &&
       multifirma_usuario_requiere(cuenta("x", SIN, deleted = TRUE), cuenta("x", SIN), f))
  ok("1.8 subir a un nivel «firmas» o dar un permiso crítico: pide",
     multifirma_usuario_requiere(cuenta("eli"), cuenta("eli", GESTOR), f) &&
     multifirma_usuario_requiere(cuenta("eli"), cuenta("eli", SIN, '{"can_manage_bancos":true}'), f))
  ok("1.9 quitar permisos, bajar o desactivar a quien no firma: no pide",
     !multifirma_usuario_requiere(cuenta("dani", GESTOR), cuenta("dani", SIN), f) &&
     !multifirma_usuario_requiere(cuenta("eli"), cuenta("eli", activo = FALSE), f) &&
     !multifirma_usuario_requiere(cuenta("eli"), NULL, f) &&
     !multifirma_usuario_requiere(cuenta("eli", CON), cuenta("eli", CON, '{"can_confirm_payments":false}'), f))
  ok("1.10 desactivar, borrar o bajar a un firmante: pide",
     multifirma_usuario_requiere(cuenta("ana"), cuenta("ana", activo = FALSE), f) &&
     multifirma_usuario_requiere(cuenta("ana"), NULL, f) &&
     multifirma_usuario_requiere(cuenta("ana", GESTOR), cuenta("ana", SIN), f))
  ok("1.11 la configuración del cliente cuenta: un nivel sin sus permisos críticos no pide",
     !multifirma_usuario_requiere(NULL, cuenta("x", CON), f,
       config = stats::setNames(list(as.list(stats::setNames(rep(FALSE, length(MULTIFIRMA_PERMISOS_CRITICOS)), MULTIFIRMA_PERMISOS_CRITICOS))), CON)))
  ok("1.12 un nivel que gana un permiso crítico pide; uno que lo pierde no",
     multifirma_nivel_requiere(SIN, NULL, list(can_confirm_payments = TRUE)) &&
     !multifirma_nivel_requiere(CON, NULL, list(can_confirm_payments = FALSE, can_manage_bancos = FALSE)))

  # ── 2 the hook ──
  reiniciar()
  nueva <- list(nueva = TRUE, fila = as.list(fila_cta("c9")))
  g <- q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c9", nueva, session = sesion()))
  ok("2.1 apagada: libre, sin propuesta", identical(g, "libre") && !nrow(props()))
  encender()
  ses <- sesion()
  g <- q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c9", nueva, session = ses))
  p <- props()
  ok("2.2 encendida: propuesta pendiente de esa cuenta", identical(g, "propuesta") && nrow(p) == 1L &&
       identical(p$accion, "cuentas_bancarias") && identical(p$objetivo, "c9") && identical(p$estado, "pendiente"))
  ok("2.3 su huella es la del objeto hoy (cuenta que no existe)",
     identical(p$objetivo_sha256, multifirma_aplicador_cuentas_bancarias()$objetivo_sha256(CID, "c9")))
  asunto <- multifirma_correo_html("por_firmar", "Cliente MF", multifirma_resumen(p))$asunto
  ok("2.4 correo «por firmar» a los tres firmantes", setequal(vapply(.correos, `[[`, "", "to"), paste0(c("ana", "beto", "caro"), "@x.test")) &&
       all(vapply(.correos, function(m) identical(m$asunto, asunto), logical(1))))
  ok("2.5 el resumen solo muestra los 4 últimos dígitos", !any(grepl("12345678901", c(vapply(.correos, `[[`, "", "html"), .avisos))) &&
       grepl("8901", .correos[[1]]$html))
  ok("2.6 quien propone y no firma: no se le abre la firma", !length(ses$userData$firmados))
  ses <- sesion()
  g <- q(multifirma_gancho(shared_de("ana"), "cuentas_bancarias", "c8", list(nueva = TRUE, fila = as.list(fila_cta("c8"))), session = ses))
  p <- props(); p8 <- p[p$objetivo == "c8", ]
  ok("2.7 quien propone y firma: se le abre la firma de esa propuesta, atada a su cambio",
     identical(g, "propuesta") && length(ses$userData$firmados) == 1L && identical(ses$userData$firmados[[1]]$id, p8$id) &&
       identical(ses$userData$firmados[[1]]$contexto, p8$cambio_sha256))
  n <- nrow(props()); .avisos <<- character()
  g1 <- q(multifirma_gancho(shared_de("hd1", staff = TRUE), "cuentas_bancarias", "c7", nueva, session = sesion()))
  g2 <- q(multifirma_gancho(shared_de("dani", visita = "otro"), "cuentas_bancarias", "c7", nueva, session = sesion()))
  ok("2.8 Staff o una visita: se niega, sin propuesta", identical(g1, "error") && identical(g2, "error") && nrow(props()) == n &&
       all(.avisos == tr("tablas.ajustes.multifirma.motivo.solo_cliente")))
  .mem_falla <<- c(.mem_falla, .s3_key(MULTIFIRMA_KEY, client_id = CID)); .avisos <<- character()
  g <- q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c7", nueva, session = sesion()))
  .mem_falla <<- character()
  ok("2.9 la multifirma no se lee: se niega y lo dice", identical(g, "error") && nrow(props()) == n &&
       identical(.avisos, tr("tablas.ajustes.multifirma.lectura_fallida")))
  ok("2.10 acción no protegida por el cliente: libre", { encender(setdiff(MULTIFIRMA_ACCIONES, "cuentas_bancarias"))
     identical(q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c6", nueva, session = sesion())), "libre") })

  # ── 3 bank accounts end to end ──
  reiniciar(); encender()
  poner_cuentas(dplyr::bind_rows(fila_cta("c1", default = TRUE), fila_cta("c2", cuenta = "22222222222", empresa = "BBB")))
  q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c3",
                      list(nueva = TRUE, fila = as.list(fila_cta("c3", cuenta = "33333333333", default = TRUE))), session = sesion()))
  id <- props()$id[1]
  ok("3.1 sin firmas no se aplica", { r <- q(modificar_multifirma_aplicar_lista(CID, id, "cuentas_bancarias", "c3"))
     identical(r$motivo, "faltan_firmas") && !"c3" %in% cuentas_s3()$id })
  r <- firmar_y_aplicar(id)
  ct <- cuentas_s3()
  ok("3.2 con las firmas: la cuenta queda dada de alta y activa", isTRUE(r$ok) && "c3" %in% ct$id &&
       isTRUE(ct$activa[ct$id == "c3"]) && identical(ct$cuenta[ct$id == "c3"], "33333333333"))
  ok("3.3 y la cuenta PPL de la misma empresa y moneda deja de serlo", !isTRUE(ct$is_ppl_default[ct$id == "c1"]) &&
       isTRUE(ct$is_ppl_default[ct$id == "c3"]))
  ok("3.4 avisa al bus de las demás sesiones; la propuesta queda aplicada",
     any(.bumps == paste("ctas_cuentas", CID)) && identical(props()$estado[props()$id == id], "aplicada"))
  q(multifirma_gancho(shared_de("dani"), "cuentas_bancarias", "c2",
                      list(nueva = FALSE, fila = as.list(fila_cta("c2", cuenta = "44444444444", empresa = "BBB"))), session = sesion()))
  id2 <- props()$id[props()$objetivo == "c2"]
  q(modificar_cuenta_guardar(fila_cta("c2", cuenta = "22222222222", empresa = "BBB", alias = "Cambio"), CID))
  r <- firmar_y_aplicar(id2)
  ok("3.5 la cuenta cambió mientras se firmaba: caduca y no se pisa", identical(r$motivo, "caducada") &&
       identical(cuentas_s3()$cuenta[cuentas_s3()$id == "c2"], "22222222222") &&
       identical(props()$estado[props()$id == id2], "caducada"))

  # ── 4 accounts and tiers ──
  reiniciar(); encender()
  .guardados <<- list()
  q(multifirma_gancho_usuario(shared_de("dani"), CID, .db[.db$username == "eli", ], within(.db[.db$username == "eli", ], tier <- GESTOR),
                              list(tipo = "editar", usuario = "eli", tier = GESTOR, permisos = "{}", activo = TRUE, criticos = "can_edit_accounts")))
  p <- props()
  ok("4.1 subir de nivel: propuesta de «usuarios» sobre esa cuenta", nrow(p) == 1L && identical(p$accion, "usuarios") && identical(p$objetivo, "eli"))
  ok("4.2 el resumen dice la cuenta, el nivel y los permisos críticos",
     grepl("eli", multifirma_resumen(p)) && grepl(nivel_nombre(GESTOR), multifirma_resumen(p), fixed = TRUE) &&
       grepl(tr("permisos.can_edit_accounts"), multifirma_resumen(p), fixed = TRUE))
  r <- firmar_y_aplicar(p$id)
  ok("4.3 aplicada: la cuenta sube, con el evento /parte de la acción", isTRUE(r$ok) && identical(.db$tier[.db$username == "eli"], GESTOR) &&
       identical(.guardados[[1]]$evento$.parte_de, "multifirma_aplicar"))
  r0 <- q(multifirma_gancho_usuario(shared_de("dani"), CID, .db[.db$username == "dani", ], within(.db[.db$username == "dani", ], display_name <- "D"),
                                    list(tipo = "editar"), NULL))
  ok("4.4 cambiar solo el nombre: libre", identical(r0, "libre") && nrow(props()) == 1L)
  q(multifirma_gancho_usuario(shared_de("dani"), CID, .db[.db$username == "caro", ], NULL, list(tipo = "borrar", usuario = "caro")))
  p <- props(); idb <- p$id[p$objetivo == "caro"]
  ok("4.5 borrar a un firmante: propuesta; ella misma no la puede firmar",
     length(idb) == 1L && identical(q(modificar_multifirma_firmar(CID, idb, "caro", "contrasena", "2026-01-01T00:00:00Z"))$motivo, "es_objetivo"))
  r <- firmar_y_aplicar(idb)
  ok("4.6 aplicada: borrada e inactiva", isTRUE(r$ok) && isTRUE(.db$deleted[.db$username == "caro"]) && isFALSE(.db$activo[.db$username == "caro"]))
  nueva_u <- data.frame(id = "u-new", account_code = "U0006", username = "fer", password_hash = "h", display_name = "Fer",
                        tier = GESTOR, client_id = CID, permisos = "{}", activo = TRUE, created_at = "x", last_login = NA_character_,
                        deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
  nueva_u$puesto <- "P"; nueva_u$email <- "fer@x.test"; nueva_u$password_changed_at <- "2026-01-03T00:00:00Z"
  q(multifirma_gancho_usuario(shared_de("dani"), CID, NULL, nueva_u, list(tipo = "crear", usuario = "fer", fila = as.list(nueva_u), criticos = character())))
  p <- props(); idc <- p$id[p$objetivo == "fer"]
  .db <<- rbind(.db, transform(.db[1, ], username = "zzz", account_code = "U0009"))
  r <- firmar_y_aplicar(idc)
  ok("4.7 crear: aplicada con el siguiente código de cuenta de ese momento", isTRUE(r$ok) && "fer" %in% .db$username &&
       identical(.db$account_code[.db$username == "fer"], "U0010") && identical(.db$tier[.db$username == "fer"], GESTOR))
  ok("4.10 una invitación de un nivel que pide firmas va por propuesta; la del más bajo no",
     isTRUE(multifirma_invitacion_bloqueada(CID, GESTOR)) && isFALSE(multifirma_invitacion_bloqueada(CID, SIN)))
  .invites <<- list(); .correos <<- list()
  q(multifirma_gancho(shared_de("dani"), "usuarios", "invitacion:gil@x.test",
                      list(tipo = "invitar", email = "gil@x.test", display_name = "Gil", tier = GESTOR, invited_by = "dani",
                           inviter_name = "Dani", criticos = "can_edit_accounts"), session = sesion()))
  p <- props(); idi <- p$id[p$objetivo == "invitacion:gil@x.test"]
  ok("4.11 la propuesta de invitación dice el correo y el nivel; todavía no hay invitación",
     length(idi) == 1L && grepl("gil@x.test", multifirma_resumen(p[p$id == idi, ]), fixed = TRUE) && !length(.invites))
  .correos <<- list()
  r <- firmar_y_aplicar(idi)
  ok("4.12 con las firmas sale la invitación, marcada como firmada, y su correo al invitado",
     isTRUE(r$ok) && length(.invites) == 1L && identical(.invites[[1]]$multifirma, "firmada") &&
       identical(.invites[[1]]$tier, GESTOR) && identical(.invites[[1]]$client_id, CID) &&
       any(vapply(.correos, function(m) identical(m$to, "gil@x.test") && grepl("invite=tok1", m$html, fixed = TRUE), logical(1))))
  ok("4.13 la activación deja pasar solo la invitación firmada", invitacion_firmada(list(multifirma = "firmada")) &&
       !invitacion_firmada(list(multifirma = NA_character_)) && !invitacion_firmada(list(token = "x")))
  q(multifirma_gancho(shared_de("dani"), "usuarios", paste0("nivel:", SIN),
                      list(tipo = "nivel", nivel = SIN, permisos = list(can_confirm_payments = TRUE), criticos = "can_confirm_payments"),
                      session = sesion()))
  p <- props(); idn <- p$id[p$objetivo == paste0("nivel:", SIN)]
  r <- firmar_y_aplicar(idn)
  tc <- .s3_leer_para_escribir(S3_KEYS$tiers_config, CID)
  ok("4.8 los permisos de un nivel: aplicados en la configuración del cliente", isTRUE(r$ok) && isTRUE(tc[[SIN]]$can_confirm_payments))
  ok("4.9 un nivel de Staff nunca se aplica por aquí", {
     e <- tryCatch({ usuarios_aplicar_firmado(CID, list(tipo = "editar", usuario = "eli", tier = niveles_staff()[1], permisos = "{}", activo = TRUE)); FALSE },
                   error = function(e) TRUE)
     e && !identical(.db$tier[.db$username == "eli"], niveles_staff()[1]) })

  # ── 5 the unlock ──
  reiniciar(); encender()
  q(modificar_emergency_lock(function(l) rbind(l, data.frame(username = c("eli", "otro"), locked_at = as.POSIXct("2026-01-05", tz = "UTC"),
                                                         locked_by = "hd1", reason = "x", stringsAsFactors = FALSE))))
  ok("5.1 la cuenta es de este cliente (índice); una de HopDesk no", identical(multifirma_cliente_de_cuenta("eli"), CID) &&
       is.null(multifirma_cliente_de_cuenta("staffy")))
  g <- q(multifirma_gancho(shared_de("hd1", staff = TRUE), "desbloqueo", "eli", list(usuario = "eli"), cid = CID, staff = TRUE, session = sesion()))
  p <- props()
  ok("5.2 el nivel principal propone en el cliente; los firmantes reciben el correo", identical(g, "propuesta") &&
       identical(p$accion, "desbloqueo") && length(.correos) == 3L)
  r <- firmar_y_aplicar(p$id)
  ok("5.3 aplicada: el bloqueo se quita (solo el de esa cuenta)", isTRUE(r$ok) && !"eli" %in% read_emergency_lock()$username &&
       "otro" %in% read_emergency_lock()$username)
  q(modificar_emergency_lock(function(l) rbind(l, data.frame(username = "eli", locked_at = as.POSIXct("2026-01-06", tz = "UTC"),
                                                         locked_by = "hd1", reason = "x", stringsAsFactors = FALSE))))
  q(multifirma_gancho(shared_de("hd1", staff = TRUE), "desbloqueo", "eli", list(usuario = "eli"), cid = CID, staff = TRUE, session = sesion()))
  idd <- props()$id[props()$estado == "pendiente"]
  q(modificar_emergency_lock(function(l) { l$locked_at[l$username == "eli"] <- as.POSIXct("2026-01-07", tz = "UTC"); l }))
  r <- firmar_y_aplicar(idd)
  ok("5.4 la cuenta se volvió a bloquear mientras se firmaba: caduca", identical(r$motivo, "caducada") && "eli" %in% read_emergency_lock()$username)

  # ── 6 guardian ──
  PENDIENTES <- character()
  for (a in setdiff(MULTIFIRMA_ACCIONES, c("multifirma", names(PENDIENTES)))) {
    ap <- get0(paste0("multifirma_aplicador_", a), mode = "function")
    ok(sprintf("6.1 [%s] tiene aplicador con objetivo_sha256(cid, objetivo) y aplicar(cid, cambio, evento)", a),
       is.function(ap) && identical(names(formals(ap()$objetivo_sha256)), c("cid", "objetivo")) &&
         identical(names(formals(ap()$aplicar)), c("cid", "cambio", "evento")))
    ok(sprintf("6.2 [%s] tiene su resumen", a), is.function(get0(paste0("multifirma_resumen_", a), mode = "function")))
  }
  fuente <- function(archivo) paste(readLines(archivo, encoding = "UTF-8"), collapse = "\n")
  trozo <- function(txt, desde, hasta) { i <- regexpr(desde, txt, fixed = TRUE); if (i < 0) return("")
    r <- substr(txt, i, nchar(txt)); j <- regexpr(hasta, r, fixed = TRUE); if (j < 0) r else substr(r, 1, j) }
  tm <- fuente("R/tiers_module.R"); sc <- fuente("R/settings/settings_cuentas.R"); uc <- fuente("R/usuarios_cuentas.R")
  sa <- fuente("R/settings/settings_asesor_contexto.R")
  GANCHOS <- list(
    "guardar cuenta bancaria"     = c(trozo(sc, "observeEvent(input$cuenta_save", "modificar_cuenta_guardar(new_row"), 'multifirma_gancho(shared, "cuentas_bancarias"'),
    "crear cuenta"                = c(trozo(tm, "alta_guardar <- function", "guardar_cuenta_nueva(all_u"), "multifirma_gancho_usuario("),
    "editar cuenta"               = c(trozo(tm, "edicion_guardar <- function", "auth_save_usuarios(all_u"), "multifirma_gancho_usuario("),
    "borrar cuenta"               = c(trozo(tm, "observeEvent(input$btn_confirm_delete", "auth_save_usuarios(all_u"), "multifirma_gancho_usuario("),
    "permisos de un nivel"        = c(trozo(tm, "observeEvent(input$btn_save_tier_config", ".tiers_config_guardar(cid, tk, nivel_de)"), 'multifirma_gancho(shared, "usuarios"'),
    "quitar bloqueo"              = c(trozo(tm, "tiers_bloqueadas_server <- function", "modificar_emergency_lock(function(l)"), 'multifirma_gancho(shared, "desbloqueo"'),
    "enviar invitación"           = c(trozo(tm, "tier_in <- trimws(input$inv_tier", "create_invite("), 'paste0("invitacion:", email_in)'),
    "activar invitación"          = c(trozo(uc, "activar_invitacion <- function", ".tomar_invitacion(invite$token)"), "!invitacion_firmada(invite) && is.function(bloqueada)"),
    "persona autorizada"          = c(trozo(sa, "observeEvent(input$aut_guardar", "asesor_autorizado_agregar(cid()"), 'multifirma_gancho(shared, "asesor_autorizado"'))
  for (nm in names(GANCHOS))
    ok(sprintf("6.3 [%s] llama al gancho antes de escribir", nm), nzchar(GANCHOS[[nm]][1]) && grepl(GANCHOS[[nm]][2], GANCHOS[[nm]][1], fixed = TRUE))
  ok("6.4 cada pendiente sigue sin código en R/ (al llegar, sale de la lista y entra a 6.1-6.3)",
     !any(vapply(names(PENDIENTES), function(a) any(grepl(paste0("multifirma_aplicador_", a), unlist(lapply(
       list.files("R", "[.]R$", recursive = TRUE, full.names = TRUE), readLines, warn = FALSE)), fixed = TRUE)), logical(1))))
  for (id in c("es", "en"))
    ok(sprintf("6.5 [%s] los textos de los ganchos existen", id), all(vapply(c(
      "tablas.ajustes.multifirma.resumen.cuenta_nueva", "tablas.ajustes.multifirma.resumen.cuenta_cambio", "tablas.ajustes.multifirma.resumen.usuario_crear",
      "tablas.ajustes.multifirma.resumen.usuario_editar", "tablas.ajustes.multifirma.resumen.usuario_borrar", "tablas.ajustes.multifirma.resumen.usuario_nivel",
      "tablas.ajustes.multifirma.resumen.desbloqueo", "tablas.ajustes.multifirma.motivo.solo_cliente", "tablas.ajustes.multifirma.aviso.propuesta_faltan",
      "tablas.ajustes.multifirma.resumen.usuario_invitar", "tablas.ajustes.multifirma.invitacion.activar",
      "tablas.ajustes.multifirma.resumen.asesor_autorizado"), function(cl) !identical(tr(cl, idioma = id), cl), logical(1))))
}
suppressMessages(casos())

# ── Mutants ──────────────────────────────────────────────────────────────────
MUTANTES <- list(
  "Staff propone"                 = c("R/settings/settings_multifirma.R", "if (!isTRUE(staff) && !.mfc_sesion_propia(shared))", "if (FALSE)"),
  "lectura fallida = libre"       = c("R/settings/settings_multifirma.R", 'if (!identical(est, "protegida")) return(nota(tr("tablas.ajustes.multifirma.lectura_fallida")))',
                                      'if (!identical(est, "protegida")) return("libre")'),
  "CLABE sin revisar"             = c("R/settings/settings_cuentas.R", 'campos <- c("banco_id", "cuenta", "clabe_interbancaria")', 'campos <- c("banco_id", "cuenta")'),
  "número completo en el resumen" = c("R/settings/settings_cuentas.R", 'cuenta = if (nchar(num) > 4)', 'cuenta = if (FALSE)'),
  "firmante sin protección"       = c("R/multifirma.R", "if (!is.null(a) && a$viva && a$usuario %in% .mf_usuario(firmantes)) {", "if (FALSE) {"),
  "reactivar sin firmas"          = c("R/multifirma.R", "  if (!a$viva) return(TRUE)\n", "  if (!a$viva) return(FALSE)\n"),
  "permiso crítico sin firmas"    = c("R/multifirma.R", "|| length(setdiff(d$criticos, a$criticos)) > 0L", ""),
  "desbloqueo quita a todos"      = c("R/usuarios_cuentas.R", "modificar_emergency_lock(function(l) l[tolower(l$username) != u, , drop = FALSE])",
                                      "modificar_emergency_lock(function(l) l[0, , drop = FALSE])"),
  "huella de cuenta sin la fila"  = c("R/settings/settings_cuentas.R", "multifirma_sha256(if (is.na(i)) list(nueva = as.character(objetivo))",
                                      "multifirma_sha256(if (TRUE) list(nueva = as.character(objetivo))"),
  "invitación firmada sin marca"  = c("R/usuarios_cuentas.R", 'evento = evento, multifirma = "firmada")', "evento = evento)"),
  "proponente firmante sin firma" = c("R/settings/settings_multifirma.R", "if (login %in% firmantes && is.function(firmar))", "if (FALSE)")
)
cat("\n--- mutantes ---\n")
for (nm in names(MUTANTES)) {
  par <- MUTANTES[[nm]]
  original <- paste(readLines(par[1], encoding = "UTF-8"), collapse = "\n")
  if (!grepl(par[2], original, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  eval(parse(text = sub(par[2], par[3], original, fixed = TRUE), encoding = "UTF-8"), globalenv()); dobles()
  antes <- .fail; p0 <- .pass; .callado <- TRUE
  revento <- tryCatch({ invisible(capture.output(suppressMessages(casos()))); FALSE }, error = function(e) TRUE)
  .callado <- FALSE
  atrapado <- .fail > antes || revento
  .fail <- antes; .pass <- p0
  suppressMessages(sys.source(par[1], envir = globalenv())); dobles()
  ok(paste("mutante atrapado:", nm), atrapado)
}

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
