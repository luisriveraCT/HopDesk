# =============================================================================
# tests/test_multifirma_tarjeta.R
# The «Multifirma» card in Ajustes (R/settings/settings_multifirma.R) over the
# core (R/multifirma.R), on the real observers (testServer) and S3 in memory
# (tests/helpers/s3_memoria.R, restored at the end).
#   1  who sees it: own session, permission or signer; never staff or a visit
#   2  the hub button
#   3  arm -> accept by signing (password typed now) -> on
#   4  propose a change, sign it, apply it at the last signature
#   5  reject, suspend, and every refusal writes nothing
#   6  texts: every code has its sentence, both languages
#   7  the HopDesk intervention in the card: a signer asks (case A) under
#      "nadie"; M signatures make it the request; the list; objecting
# Mutants at the end: each must make at least one case fail. A mutant runs
# only the sections named next to it, and stops at its first failing case.
# From the repo root: Rscript --vanilla tests/test_multifirma_tarjeta.R
# =============================================================================
cat("=== test_multifirma_tarjeta ===\n\n")
.pass <- 0L; .fail <- 0L; .callado <- FALSE; .mutante <- FALSE
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { if (!.callado) cat("  ERROR:", conditionMessage(e), "\n"); FALSE })
  if (r) { .pass <<- .pass + 1L; if (!.callado) cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; if (!.callado) cat(" FAIL:", label, "\n")
           # A mutant is caught at its first failing case: stop there. Not an
           # "error", so no tryCatch(error = ) in the cases swallows it.
           if (.mutante) stop(structure(class = c("mf_atrapado", "condition"), list(message = label, call = NULL))) }
}
suppressPackageStartupMessages(library(shiny))
source("tests/helpers/s3_memoria.R")
for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/ui_components.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/monedas.R", "R/zona.R", "R/hd_columnas.R", "R/hd_table.R", "R/app_audit.R", "R/tema_registro.R", "R/email_service.R",
            "R/multifirma.R", "R/multifirma_intervencion.R", "R/settings/settings_multifirma.R", "R/settings/settings_hub.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
# 5.6 and 7.16 make a read fail on purpose; the read retries 3 times, 0.5 s
# apart (R/persistence.R). The retries are not what this test is about.
formals(.s3_read_raw_with_retry)$retry_delay <- 0

CID <- "cli_mf"
STAFF <- niveles_staff()[1]
CLI <- niveles_cliente()                 # highest first: IT, then the rest
GESTOR <- CLI[2]                         # a client tier with can_manage_multifirma by default
SIN    <- CLI[length(CLI)]               # a client tier without it
USUARIOS <- data.frame(
  username = c("ana", "beto", "caro", "dani", "eli"), display_name = c("Ana", "Beto", "Caro", "Dani", "Eli"),
  tier = c(SIN, SIN, SIN, GESTOR, SIN), email = paste0(c("ana", "beto", "caro", "dani", "eli"), "@x.test"),
  password_changed_at = "2026-01-01T00:00:00Z", activo = TRUE, deleted = FALSE, stringsAsFactors = FALSE)
auth_load_usuarios <- function(client_id = NULL) { if (isTRUE(.falla_usuarios)) stop("S3 caído"); USUARIOS }
.falla_usuarios <- FALSE
sesion_reautenticar <- function(usuario, password, verificar = NULL) identical(password, paste0("clave-", usuario))
.correos <- list()
send_email <- function(to, subject, html, queue_on_fail = TRUE) { .correos[[length(.correos) + 1L]] <<- list(to = to, asunto = subject, html = html); TRUE }
.notifs <- list()
append_hd_notification <- function(type, client_id, message_text, metadata = list()) {
  .notifs[[length(.notifs) + 1L]] <<- list(type = type, client_id = client_id, metadata = metadata); invisible(TRUE) }
read_client_registry <- function() data.frame(client_id = CID, display_name = "Cliente MF", stringsAsFactors = FALSE)
.avisos <- character()
showNotification <- function(ui, ...) { .avisos <<- c(.avisos, paste(as.character(ui), collapse = "")); invisible("id") }
.modal <- NULL
showModal <- function(ui, ...) { .modal <<- ui; invisible() }
removeModal <- function(...) { .modal <<- NULL; invisible() }

# Passkeys: a fake table and checks; the real ones are tests/test_passkeys.R's.
passkeys_activo <- function() TRUE
.pk_tabla_leer <- function() list(llaves = data.frame())
passkey_listar <- function(usuario, tabla) data.frame(x = seq_len(as.integer(usuario %in% c("ana", "beto", "caro"))))
.huella_ctx <- character(); .huella_ok <- TRUE
passkey_opciones_firma <- function(proposito, usuario = NULL, cfg = NULL, tabla = NULL, ahora = Sys.time(), contexto = NULL)
  list(challenge = paste(proposito, usuario, contexto))
passkey_confirmar_multifirma <- function(usuario, respuesta, contexto, ...) {
  .huella_ctx <<- c(.huella_ctx, contexto); isTRUE(.huella_ok) && identical(respuesta$challenge, paste("multifirma", usuario, contexto)) }
huella_con <- function(nombre, id, respuesta = NULL) correr(nombre, function(session, output) {
  session$setInputs(`mfc_propuestas_t-sel` = id); session$setInputs(stg_btn_multifirma = 1)
  session$setInputs(mfc_firmar = 1); session$setInputs(mfc_huella = 1)
  p <- multifirma_propuestas_leer(CID); ctx <- p$cambio_sha256[p$id == id]
  session$setInputs(mfc_huella_firma = respuesta %||% list(challenge = paste("multifirma", nombre, ctx)))
})

usuario_de <- function(nombre) {
  t <- if (nombre %in% USUARIOS$username) USUARIOS$tier[USUARIOS$username == nombre] else STAFF
  list(user = nombre, tier = t, is_staff = is_staff_tier(t), permisos = permisos_resueltos(t))
}
shared_de <- function(nombre, staff = FALSE, visita = NULL, casa = CID) {
  u <- usuario_de(nombre)
  if (staff) u$is_staff <- TRUE
  list(usuario = reactiveVal(u), current_user = function() nombre,
       current_user_info = function() list(user = nombre, tier = u$tier, is_staff = isTRUE(u$is_staff)),
       home_client_id = function() casa, jump_client_id = function() visita,
       effective_client_id = function() CID)
}
correr <- function(nombre, pasos, ...) {
  sh <- shared_de(nombre, ...)
  q(testServer(function(input, output, session) settings_multifirma_observer(input, output, session, sh),
               { session$flushReact(); pasos(session, output) }))
}
cfg <- function() multifirma_leer(CID)
props <- function() multifirma_propuestas_leer(CID)
firmar_con <- function(nombre, clave = paste0("clave-", nombre), id = NULL) correr(nombre, function(session, output) {
  if (!is.null(id)) session$setInputs(`mfc_propuestas_t-sel` = id)
  session$setInputs(stg_btn_multifirma = 1)
  if (is.null(id)) session$setInputs(mfc_aceptar = 1) else session$setInputs(mfc_firmar = 1)
  session$setInputs(mfc_pwd = clave); session$setInputs(mfc_firma_ok = 1)
})
armar <- function(quien = "dani") correr(quien, function(session, output) {
  session$setInputs(stg_btn_multifirma = 1)
  session$setInputs(mfc_firmantes = c("ana", "beto", "caro"), mfc_m = 2, mfc_obligatorio = "",
                    mfc_acciones = setdiff(MULTIFIRMA_ACCIONES, "multifirma"))
  session$setInputs(mfc_armar = 1)
})
encender <- function() { armar(); for (n in c("ana", "beto", "caro")) firmar_con(n) }
proponer_nadie <- function(quien = "dani") correr(quien, function(session, output) {
  session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_proponer = 1)
  session$setInputs(mfc_firmantes = c("ana", "beto", "caro"), mfc_m = 2, mfc_obligatorio = "",
                    mfc_acciones = setdiff(MULTIFIRMA_ACCIONES, "multifirma"), mfc_quien = "nadie", mfc_apagar = FALSE)
  session$setInputs(mfc_proponer_ok = 1)
})

pedir_intervencion <- function(quien = "ana", m = 2) correr(quien, function(session, output) {
  session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_intervencion = 1)
  session$setInputs(mfc_firmantes = c("ana", "beto", "caro"), mfc_m = m, mfc_obligatorio = "",
                    mfc_acciones = setdiff(MULTIFIRMA_ACCIONES, "multifirma"), mfc_quien = "firmantes", mfc_apagar = FALSE)
  session$setInputs(mfc_intervencion_ok = 1)
})
estado_html <- function(quien) { h <- ""; correr(quien, function(session, output) {
  session$setInputs(stg_btn_multifirma = 1); h <<- paste(output$mfc_estado$html, collapse = "") }); h }
int_html <- function(quien) { h <- ""; correr(quien, function(session, output) {
  session$setInputs(stg_btn_multifirma = 1); h <<- paste(output$mfc_intervenciones_bloque$html, collapse = "") }); h }
intervenciones <- function() multifirma_intervenciones_de(CID)
# Under "nadie": on, then the signers sign «nadie».
con_nadie <- function() {
  s3_memoria_reset(); encender(); proponer_nadie(); p <- props()
  firmar_con("ana", id = p$id); firmar_con("beto", id = p$id)
}
objetar_con <- function(quien, id) correr(quien, function(session, output) {
  session$setInputs(`mfc_intervenciones_t-sel` = id); session$setInputs(stg_btn_multifirma = 1)
  session$setInputs(mfc_objetar = 1); session$setInputs(mfc_objetar_ok = 1)
})

# Each section sets up its own state (s3_memoria_reset(), encender(), con_nadie()),
# so a mutant runs only the sections that catch it (MUTANTES' third element).
SECCIONES <- list(
  "1" = function() {
    ok("1.1 ve: sesión propia y (permiso o firmante)", multifirma_ve_tarjeta(TRUE, TRUE, FALSE) && multifirma_ve_tarjeta(TRUE, FALSE, TRUE) &&
         !multifirma_ve_tarjeta(TRUE, FALSE, FALSE) && !multifirma_ve_tarjeta(FALSE, TRUE, TRUE))
    ok("1.2 sesión propia: cliente en su casa", isTRUE(.mfc_sesion_propia(shared_de("dani"))))
    ok("1.3 staff nunca", !.mfc_sesion_propia(shared_de("hop", staff = TRUE)))
    ok("1.4 una visita a otro cliente nunca", !.mfc_sesion_propia(shared_de("dani", visita = CID)))
    ok("1.5 casa distinta del cliente efectivo nunca", !.mfc_sesion_propia(shared_de("dani", casa = "otro")))
    ok("1.6 sin datos de sesión: no", !.mfc_sesion_propia(list(usuario = function() NULL)))
    ok("1.7 el permiso existe, es de grupo y lo tiene el nivel gestor", "can_manage_multifirma" %in% permisos_claves() &&
         !permiso_interno("can_manage_multifirma") && puede(usuario_de("dani"), "can_manage_multifirma") &&
         !puede(usuario_de("ana"), "can_manage_multifirma"))
  },
  "2" = function() {
    s3_memoria_reset()
    ok("2.1 botón para quien gestiona", !is.null(isolate(multifirma_boton_hub(shared_de("dani")))))
    ok("2.2 sin permiso y sin ser firmante: sin botón", is.null(isolate(multifirma_boton_hub(shared_de("ana")))))
    ok("2.3 staff: sin botón", is.null(isolate(multifirma_boton_hub(shared_de("hop", staff = TRUE)))))
    ok("2.4 un shared incompleto no rompe la ventana", is.null(multifirma_boton_hub(list(usuario = function() usuario_de("dani")))))
  },
  "3" = function() {
    s3_memoria_reset(); .correos <<- list()
    armar("ana")
    ok("3.1 sin permiso, armar no escribe", identical(cfg()$estado, "apagada"))
    armar()
    ok("3.2 armar: queda armando y cada firmante recibe su correo", identical(cfg()$estado, "armando") &&
         setequal(vapply(.correos, `[[`, character(1), "to"), c("ana@x.test", "beto@x.test", "caro@x.test")) &&
         grepl("Cliente MF", .correos[[1]]$asunto, fixed = TRUE))
    ok("3.3 un firmante sin permiso ya ve el botón", !is.null(isolate(multifirma_boton_hub(shared_de("ana")))))
    firmar_con("ana", clave = "mala")
    ok("3.4 contraseña mala: no acepta", is.na(cfg()$firmantes$acepto_en[1]))
    correr("hop", function(session, output) { session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_aceptar = 1)
      session$setInputs(mfc_pwd = "clave-hop"); session$setInputs(mfc_firma_ok = 1) }, staff = TRUE)
    ok("3.5 staff no acepta por nadie", all(is.na(cfg()$firmantes$acepto_en)))
    firmar_con("ana")
    ok("3.6 ana acepta con su contraseña", !is.na(cfg()$firmantes$acepto_en[1]) && identical(cfg()$estado, "armando"))
    .correos <<- list()
    firmar_con("beto"); firmar_con("caro")
    ok("3.7 al aceptar todos queda encendida, con correo de encendida", identical(cfg()$estado, "encendida") &&
         length(.correos) == 3L)
    ok("3.8 la contraseña recién cambiada no acepta", {
      s3_memoria_reset(); armar()
      USUARIOS$password_changed_at[1] <<- format(Sys.time() - 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      firmar_con("ana"); r <- is.na(cfg()$firmantes$acepto_en[1])
      USUARIOS$password_changed_at[1] <<- "2026-01-01T00:00:00Z"; r
    })
  },
  "4" = function() {
    s3_memoria_reset(); encender(); .correos <<- list()
    proponer_nadie("ana")
    ok("4.1 un firmante sin permiso no propone cambios de configuración", nrow(props()) == 0L)
    proponer_nadie()
    p <- props()
    ok("4.2 propuesta creada, correo a los firmantes", nrow(p) == 1L && identical(p$estado, "pendiente") && length(.correos) == 3L)
    ok("4.3 la fila dice qué cambia", grepl(tr("tablas.ajustes.multifirma.quien.nadie"), multifirma_filas(p, cfg())$resumen, fixed = TRUE))
    correr("dani", function(session, output) { session$setInputs(`mfc_propuestas_t-sel` = p$id); session$setInputs(stg_btn_multifirma = 1)
      session$setInputs(mfc_firmar = 1); session$setInputs(mfc_pwd = "clave-dani"); session$setInputs(mfc_firma_ok = 1) })
    ok("4.4 quien no es firmante no firma", identical(props()$firmas, .mf_a_json(.mf_firmas_vacias())))
    firmar_con("ana", id = p$id)
    ok("4.5 una firma: sigue pendiente", identical(props()$estado, "pendiente") && identical(cfg()$quien_cambia, "firmantes"))
    firmar_con("ana", id = p$id)
    ok("4.6 firmar dos veces no suma", nrow(.mf_de_json_filas(props()$firmas, .mf_firmas_vacias())) == 1L)
    .correos <<- list()
    firmar_con("beto", id = p$id)
    ok("4.7 la segunda firma aplica: quien_cambia = nadie y correo de aplicada", identical(props()$estado, "aplicada") &&
         identical(cfg()$quien_cambia, "nadie") && length(.correos) >= 3L)
    proponer_nadie()
    ok("4.8 con «nadie» ya no se proponen cambios", nrow(props()) == 1L)
    s3_memoria_reset(); encender(); proponer_nadie(); p <- props()
    USUARIOS$password_changed_at[1] <<- format(Sys.time() - 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    .huella_ctx <<- character()
    huella_con("ana", p$id)
    f <- .mf_de_json_filas(props()$firmas, .mf_firmas_vacias())
    ok("4.9 la huella firma, atada al sha del cambio (aunque la contraseña sea reciente)",
       identical(f$metodo, "huella") && identical(.huella_ctx, p$cambio_sha256))
    USUARIOS$password_changed_at[1] <<- "2026-01-01T00:00:00Z"
    huella_con("beto", p$id, respuesta = list(challenge = "multifirma beto otro-cambio"))
    ok("4.10 una huella de otro cambio no firma", nrow(.mf_de_json_filas(props()$firmas, .mf_firmas_vacias())) == 1L)
    huella_con("beto", p$id, respuesta = list(error = "NotAllowedError"))
    ok("4.11 cancelar la huella no firma", nrow(.mf_de_json_filas(props()$firmas, .mf_firmas_vacias())) == 1L)
    huella_con("beto", p$id)
    ok("4.12 la huella correcta completa y aplica", identical(props()$estado, "aplicada"))
  },
  "5" = function() {
    s3_memoria_reset(); encender(); proponer_nadie(); p <- props()
    correr("caro", function(session, output) { session$setInputs(`mfc_propuestas_t-sel` = p$id); session$setInputs(stg_btn_multifirma = 1)
      session$setInputs(mfc_rechazar = 1); session$setInputs(mfc_motivo = "no"); session$setInputs(mfc_rechazo_ok = 1) })
    ok("5.1 un firmante rechaza: la propuesta muere", identical(props()$estado, "rechazada") && identical(props()$rechazada_por, "caro"))
    correr("caro", function(session, output) { session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_suspender = 1)
      session$setInputs(mfc_suspender_ok = 1) })
    ok("5.2 suspender la propia firma: inmediato", !is.na(cfg()$firmantes$suspendido_en[3]))
    .mem_vaciar_auditoria(); n0 <- .mem_escrituras
    correr("hop", function(session, output) { session$setInputs(mfc_suspender_ok = 1); session$setInputs(mfc_armar = 1)
      session$setInputs(mfc_proponer_ok = 1); session$setInputs(mfc_rechazo_ok = 1); session$setInputs(mfc_firma_ok = 1) }, staff = TRUE)
    ok("5.3 staff mandando entradas a mano: cero escrituras", .mem_escrituras == n0)
    correr("dani", function(session, output) { session$setInputs(mfc_suspender_ok = 1); session$setInputs(mfc_rechazo_ok = 1)
      session$setInputs(mfc_firma_ok = 1) }, visita = "otro")
    ok("5.4 una visita mandando entradas a mano: cero escrituras", .mem_escrituras == n0)
    .falla_usuarios <<- TRUE
    s3_memoria_reset(); encender()
    ok("5.5 si los usuarios no se leen, no se arma ni se firma", identical(cfg()$estado, "apagada"))
    .falla_usuarios <<- FALSE
    s3_memoria_reset()
    assign(paste0(CID, "/", MULTIFIRMA_KEY), .mf_config_a_fila(multifirma_config_apagada()), envir = .mem)   # a file that exists, whose read fails
    .mem_falla <<- paste0(CID, "/", MULTIFIRMA_KEY)
    ok("5.6 lectura fallida: el gestor ve el aviso, no el formulario", {
      h <- ""; correr("dani", function(session, output) { session$setInputs(stg_btn_multifirma = 1); h <<- paste(output$mfc_estado$html) })
      grepl(tr("tablas.ajustes.multifirma.lectura_fallida"), h, fixed = TRUE) && !grepl("mfc_armar", h, fixed = TRUE)
    })
    .mem_falla <<- character()
  },
  "7" = function() {
    con_nadie()
    ok("7.0 la multifirma quedó en «nadie»", identical(cfg()$quien_cambia, "nadie"))
    ok("7.1 un firmante ve «Pedir intervención»; quien gestiona sin firmar no, y lee quién la pide",
       grepl("mfc_intervencion", estado_html("ana"), fixed = TRUE) && !grepl("mfc_intervencion", estado_html("dani"), fixed = TRUE) &&
         grepl(tr("tablas.ajustes.multifirma.intervencion.quien_pide"), estado_html("dani"), fixed = TRUE))
    ok("7.1b la ayuda del firmante trae el número de firmas, sin huecos sin llenar",
       grepl(tr("tablas.ajustes.multifirma.intervencion.ayuda_a", m = cfg()$m), estado_html("ana"), fixed = TRUE) &&
         !grepl("\\{[a-z_]+\\}", estado_html("ana")) && !grepl("\\{[a-z_]+\\}", estado_html("dani")))
    n0 <- nrow(props())
    pedir_intervencion("dani")
    ok("7.2 quien no firma no pide la intervención (entrada a mano)", nrow(props()) == n0)
    .avisos <<- character()
    pedir_intervencion("ana")
    p <- props(); pi <- p[p$accion == "intervencion", , drop = FALSE]
    ok("7.3 un firmante la pide: propuesta «intervencion» pendiente, con el cambio completo",
       nrow(pi) == 1L && identical(pi$estado, "pendiente") && identical(.mf_config_de_cambio(jsonlite::fromJSON(pi$cambio))$quien_cambia, "firmantes"))
    firmar_con("ana", id = pi$id); .avisos <<- character(); .notifs <<- list()
    firmar_con("beto", id = pi$id)
    iv <- intervenciones()
    ok("7.4 con M firmas se vuelve la solicitud (pedida, caso A) y la multifirma espera",
       identical(props()$estado[props()$id == pi$id], "aplicada") && nrow(iv) == 1L && identical(iv$estado, "pedida") &&
         identical(iv$caso, "A") && identical(cfg()$quien_cambia, "nadie"))
    ok("7.4b la solicitud aparece en el centro de avisos de hd-admin, con su folio",
       length(.notifs) == 1L && identical(.notifs[[1]]$client_id, "hd-admin") && identical(.notifs[[1]]$metadata$folio, iv$folio))
    ok("7.5 el aviso dice que se mandó a HopDesk, no que se aplicó",
       any(grepl(tr("tablas.ajustes.multifirma.intervencion.aviso.pedida"), .avisos, fixed = TRUE)) &&
         !any(grepl(tr("tablas.ajustes.multifirma.aviso.aplicada"), .avisos, fixed = TRUE)))
    f <- multifirma_intervencion_filas(iv)
    ok("7.6 la lista: folio, resumen y caso", identical(f$folio, iv$folio) && grepl(tr("tablas.ajustes.multifirma.quien.firmantes"), f$resumen, fixed = TRUE) &&
         identical(f$caso_txt, tr("tablas.ajustes.multifirma.intervencion.caso.a")))
    ok("7.6b llevan nombres: la tabla no exporta a Excel ni copia celdas",
       !any(c("excel", "copiar_celda") %in% hd_piezas_de("multifirma_intervenciones")) &&
         inherits(tryCatch(hd_piezas_de("multifirma_intervenciones", "excel"), error = function(e) e), "error"))
    ok("7.7 la ven el firmante y quien gestiona; Objetar solo el firmante",
       grepl("mfc_intervenciones_t", int_html("dani"), fixed = TRUE) && !grepl("mfc_objetar", int_html("dani"), fixed = TRUE) &&
         grepl("mfc_objetar", int_html("ana"), fixed = TRUE))
    n0 <- nrow(props()); .avisos <<- character()
    pedir_intervencion("caro")
    ok("7.8 con una abierta no se pide otra", nrow(props()) == n0 &&
         any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.ya_hay_una"), .avisos, fixed = TRUE)))
    .avisos <<- character()
    objetar_con("caro", iv$id)
    ok("7.9 objetar una pedida (sin autorizar): nada cambia", identical(intervenciones()$estado, "pedida") &&
         any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.fuera_de_aviso"), .avisos, fixed = TRUE)))
    a <- tryCatch(modificar_multifirma_intervencion_autorizar(iv$id, por = "mouse", grantee = "hop", staff = "hop", metodo = "contrasena"),
                  error = function(e) list(ok = FALSE))
    ok("7.10 (el nivel principal la autoriza)", isTRUE(a$ok) && identical(intervenciones()$estado, "autorizada"))
    objetar_con("dani", iv$id)
    ok("7.11 quien no firma no objeta", identical(intervenciones()$estado, "autorizada"))
    correr("caro", function(session, output) { session$setInputs(mfc_objetar_ok = 1) })
    ok("7.12 objetar sin abrir el paso (entrada a mano) no escribe", identical(intervenciones()$estado, "autorizada"))
    objetar_con("caro", iv$id)
    ok("7.13 un firmante objeta en el aviso: el caso A se cancela", identical(intervenciones()$estado, "cancelada") &&
         identical(intervenciones()$objetada_por, "caro"))
    s3_memoria_reset(); encender()
    ok("7.14 con «los firmantes» no hay botón de intervención ni lista",
       !grepl("mfc_intervencion", estado_html("ana"), fixed = TRUE) && !nzchar(int_html("ana")))
    con_nadie()
    correr("beto", function(session, output) { session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_suspender = 1)
      session$setInputs(mfc_suspender_ok = 1) })
    correr("caro", function(session, output) { session$setInputs(stg_btn_multifirma = 1); session$setInputs(mfc_suspender = 1)
      session$setInputs(mfc_suspender_ok = 1) })
    ok("7.15 sin M firmas posibles: sin botón, la tarjeta dice que lo pide el representante legal",
       !grepl("mfc_intervencion", estado_html("ana"), fixed = TRUE) &&
         grepl(tr("tablas.ajustes.multifirma.intervencion.solo_b"), estado_html("ana"), fixed = TRUE))
    con_nadie()
    k <- paste0("hd-admin/", MULTIFIRMA_INTERVENCION_KEY)
    assign(k, .schema_multifirma_intervenciones(), envir = .mem)
    .mem_falla <<- k
    ok("7.16 si las intervenciones no se leen, la tarjeta lo dice", grepl(tr("tablas.ajustes.multifirma.intervencion.lectura_fallida"),
                                                                           int_html("ana"), fixed = TRUE))
    .mem_falla <<- character()
  }
)
casos <- function(secciones = names(SECCIONES)) for (s in secciones) SECCIONES[[s]]()

suppressMessages(casos())

# ── 6: texts ──
codigos <- c("no_apagada", "config_invalida", "no_armando", "armado_vencido", "metodo", "no_firmante", "ya_firmo",
             "contrasena_reciente", "no_encendida", "no_protegida", "nadie", "sin_objetivo", "no_existe", "vencida",
             "no_pendiente", "suspendido", "es_objetivo", "faltan_firmas", "cambio_alterado", "caducada", "error_aplicar",
             "quien_cambia", "estado", "accion_desconocida", "firmantes_pocos", "firmantes_muchos", "firmante_repetido",
             "obligatorio_varios", "m_invalido", "firmante_no_elegible", "error_guardar", "error_leer", "sin_aplicador",
             "sin_acceso", "sin_seleccion", "contrasena_incorrecta", "no_nadie")
# The intervention's codes (R/multifirma_intervencion.R and the card's own).
codigos_int <- c("cambio_alterado", "config_cambio", "config_invalida", "en_aviso", "error_aplicar", "error_guardar", "fuera_de_aviso",
                 "llave_no_vigente", "metodo", "contrasena_reciente", "misma_persona", "no_encendida", "no_existe", "no_firmante",
                 "no_pendiente", "sin_folio", "sin_llave", "sin_motivo", "sin_pdf", "staff_no_valido", "ya_hay_una")
nucleo_int <- unique(regmatches(paste(readLines("R/multifirma_intervencion.R", encoding = "UTF-8"), collapse = "\n"),
                                gregexpr('(?<=\\.mfi_res\\(FALSE, ")[a-z_]+', paste(readLines("R/multifirma_intervencion.R", encoding = "UTF-8"),
                                                                                    collapse = "\n"), perl = TRUE))[[1]])
ok("6.5 cada código de la intervención está en la lista de esta prueba", length(nucleo_int) > 0L && !length(setdiff(nucleo_int, codigos_int)))
nucleo <- unique(regmatches(paste(readLines("R/multifirma.R", encoding = "UTF-8"), collapse = "\n"),
                            gregexpr('(?<=\\.mf_res\\(FALSE, ")[a-z_]+|(?<=return\\(")[a-z_]+(?="\\))|(?<=out <- c\\(out, ")[a-z_]+',
                                     paste(readLines("R/multifirma.R", encoding = "UTF-8"), collapse = "\n"), perl = TRUE))[[1]])
nucleo <- setdiff(nucleo, c("ok", "error", "libre", "protegida"))
ok("6.1 cada código del núcleo está en la lista de esta prueba", length(setdiff(nucleo, codigos)) == 0L)
for (id in c("es", "en")) {
  falta <- codigos[vapply(codigos, function(k) { cl <- paste0("tablas.ajustes.multifirma.motivo.", k); identical(tr(cl, idioma = id), cl) }, logical(1))]
  ok(sprintf("6.2 [%s] cada código tiene su frase", id), !length(falta))
  falta_int <- codigos_int[vapply(codigos_int, function(k) { cl <- paste0("tablas.ajustes.multifirma.intervencion.motivo.", k); identical(tr(cl, idioma = id), cl) }, logical(1))]
  ok(sprintf("6.6 [%s] cada código de la intervención tiene su frase", id), !length(falta_int))
  ok(sprintf("6.3 [%s] acciones y «quién» con nombre", id), all(vapply(c(paste0("tablas.ajustes.multifirma.accion.", MULTIFIRMA_ACCIONES),
     paste0("tablas.ajustes.multifirma.quien.", MULTIFIRMA_QUIEN_CAMBIA)), function(cl) !identical(tr(cl, idioma = id), cl), logical(1))))
  ok(sprintf("6.4 [%s] los seis correos con asunto, título y texto", id), all(vapply(
    as.vector(outer(c("aceptar", "encendida", "por_firmar", "aplicada", "rechazada", "suspendida"), c("asunto", "titulo", "texto"),
                    function(a, b) paste0("tablas.ajustes.multifirma.correo.", a, ".", b))), function(cl) !identical(tr(cl, idioma = id), cl), logical(1))))
}

# ── Mutants ──────────────────────────────────────────────────────────────────
ORIGINAL <- paste(readLines("R/settings/settings_multifirma.R", encoding = "UTF-8"), collapse = "\n")
MUTANTES <- list(
  "staff cuenta como sesión propia"  = c("if (is.null(info) || isTRUE(info$is_staff)) return(FALSE)", "if (is.null(info)) return(FALSE)", secciones = "1"),
  "una visita cuenta como propia"    = c("if (!is.null(tryCatch(shared$jump_client_id(), error = function(e) NULL))) return(FALSE)", "", secciones = "1"),
  "armar sin permiso"                = c('if (!permitido("gestiona")) return()\n    cid <- cid_de()\n    usuarios <- usuarios_de()   # the signers',
                                         'cid <- cid_de()\n    usuarios <- usuarios_de()   # the signers', secciones = "3"),
  "armar sin poder leer usuarios"    = c('if (is.null(usuarios)) { avisar(.mf_res(FALSE, "error_leer")); return() }\n    r <- tryCatch(modificar_multifirma_armar(',
                                         'r <- tryCatch(modificar_multifirma_armar(', secciones = "5"),
  "firmar sin contraseña"            = c("if (!isTRUE(tryCatch(sesion_reautenticar(login, pwd), error = function(e) FALSE))) {",
                                         "if (FALSE) {", secciones = "3"),
  "fecha de cambio de contraseña ignorada" = c('r <- tryCatch(modificar_multifirma_aceptar(cid, login, metodo, cambiada,',
                                         'r <- tryCatch(modificar_multifirma_aceptar(cid, login, metodo, NA,', secciones = "3"),
  "no aplica en la última firma"     = c("if (isTRUE(r$lista)) {", "if (FALSE) {", secciones = "4"),
  "ve la tarjeta sin rol"            = c("isTRUE(propia) && (isTRUE(gestiona) || isTRUE(firmante))", "isTRUE(propia)", secciones = "1"),
  "huella sin revisar"               = c("if (!isTRUE(tryCatch(passkey_confirmar_multifirma(login_de(), r, pd$contexto), error = function(e) FALSE))) {",
                                         "if (FALSE) {", secciones = "4"),
  "huella atada a otra cosa"         = c("p$cambio_sha256)\n", "multifirma_config_sha256(vista()$cfg))\n", secciones = "4"),
  "pide la intervención sin firmar"  = c('if (!permitido("firmante")) return()\n    proponer_config("intervencion")', 'proponer_config("intervencion")', secciones = "7"),
  "botón de intervención sin firmar" = c('identical(cfg$quien_cambia, "nadie") && v$firmante && multifirma_alcanzable(cfg))',
                                         'identical(cfg$quien_cambia, "nadie") && multifirma_alcanzable(cfg))', secciones = "7"),
  "M firmas avisan «aplicada»"       = c("if (es_int) {", "if (FALSE) {", secciones = "7"),
  "otra solicitud con una abierta"   = c('if (identical(accion, "intervencion") && abierta()) {', "if (FALSE) {", secciones = "7"),
  "lectura fallida = lista vacía"    = c("error = function(e) list(df = NULL, error = TRUE))", "error = function(e) list(df = NULL, error = FALSE))", secciones = "7"),
  "objetar sin el paso"              = c('if (is.null(pd) || !identical(pd$tipo, "objetar") || !permitido("firmante")) return()',
                                         'pd <- list(tipo = "objetar", id = intervenciones()$df$id[1], folio = "x")', secciones = "7"),
  "Objetar para quien no firma"      = c('if (v$firmante) div(class = "d-flex gap-2 mt-2",\n        actionButton("mfc_objetar"',
                                         'div(class = "d-flex gap-2 mt-2",\n        actionButton("mfc_objetar"', secciones = "7")
)
cat("\n--- mutantes ---\n")
# What a case changes and restores on the way: a mutant stopped halfway must
# not leave it changed for the next one.
reiniciar_estado <- function() {
  USUARIOS$password_changed_at <<- "2026-01-01T00:00:00Z"
  .falla_usuarios <<- FALSE; .mem_falla <<- character(); .huella_ok <<- TRUE; .huella_ctx <<- character()
  .correos <<- list(); .avisos <<- character(); .notifs <<- list(); .modal <<- NULL
}
secciones_de <- function(m) strsplit(unname(m["secciones"]), ",\\s*")[[1]]   # "3" or "3, 7"
ok("cada mutante nombra secciones que existen", all(vapply(MUTANTES, function(m) !is.na(m["secciones"]) &&
                                                             all(secciones_de(m) %in% names(SECCIONES)), logical(1))))
for (nm in names(MUTANTES)) {
  par <- unname(MUTANTES[[nm]][1:2]); secs <- secciones_de(MUTANTES[[nm]])
  if (!grepl(par[1], ORIGINAL, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  eval(parse(text = sub(par[1], par[2], ORIGINAL, fixed = TRUE), encoding = "UTF-8"), globalenv())
  reiniciar_estado()
  antes <- .fail; p0 <- .pass; .callado <- TRUE; .mutante <- TRUE
  atrapado <- tryCatch({ invisible(capture.output(suppressMessages(casos(secs)))); FALSE }, mf_atrapado = function(e) TRUE)
  .callado <- FALSE; .mutante <- FALSE
  .fail <- antes; .pass <- p0
  ok(sprintf("mutante atrapado: %s (sección %s)", nm, paste(secs, collapse = ", ")), atrapado)
}
reiniciar_estado()
suppressMessages(sys.source("R/settings/settings_multifirma.R", envir = globalenv()))

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
