# =============================================================================
# tests/test_multifirma_intervencion_staff.R
# «Intervenciones de multifirma» in Niveles › Solicitudes
# (R/multifirma_intervencion_staff.R), on the real module (testServer) and
# S3 in memory (tests/helpers/s3_memoria.R, restored at the end).
#   S1  who sees what: nobody without a role; the top tier authorizes,
#       denies, revokes, resumes; staff with the permission applies and
#       uploads case B
#   S2  authorize: the staff list (live staff with the permission, never the
#       top tier, never whoever asked), a fresh signature bound to the
#       change (password typed now, or the passkey with its context)
#   S3  apply: only the key's holder, only after the notice, a recent
#       password does not sign; it changes the configuration once
#   S4  deny with a reason, revoke, resume an objected case B with a reason
#   S5  case B: a real PDF, kept before the request (its key is its SHA-256)
#   S6  a read that fails says so
#   S7  who hears of each step (e-mail, the notice in hd-admin) and the log
#       line in both classes: hd-admin and the client
# Mutants at the end: each must make at least one case fail.
# From the repo root: Rscript --vanilla tests/test_multifirma_intervencion_staff.R
# =============================================================================
cat("=== test_multifirma_intervencion_staff ===\n\n")
.pass <- 0L; .fail <- 0L; .callado <- FALSE
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { if (!.callado) cat("  ERROR:", conditionMessage(e), "\n"); FALSE })
  if (r) { .pass <<- .pass + 1L; if (!.callado) cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; if (!.callado) cat(" FAIL:", label, "\n") }
}
suppressPackageStartupMessages(library(shiny))
source("tests/helpers/s3_memoria.R")
for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/ui_components.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/monedas.R", "R/zona.R", "R/hd_columnas.R", "R/hd_table.R", "R/app_audit.R", "R/tema_registro.R", "R/email_service.R",
            "R/adjuntos_almacen.R", "R/adjuntos_s3.R", "R/adjuntos_documentos.R",
            "R/multifirma.R", "R/multifirma_intervencion.R", "R/settings/settings_multifirma.R", "R/multifirma_intervencion_staff.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))

CID <- "cli_mf"
TOPE <- niveles_staff()[1]; HD <- niveles_staff()[2]
CLI <- niveles_cliente()
VIEJA <- "2026-01-01T00:00:00Z"
STAFF_USU <- data.frame(username = c("mouse", "hop", "hop2", "lili"), display_name = c("Mouse", "Hop", "Hop Dos", "Lili"),
  tier = c(TOPE, HD, HD, HD), email = paste0(c("mouse", "hop", "hop2", "lili"), "@hd.test"),
  permisos = c("{}", "{}", "{}", '{"can_apply_multifirma_intervencion": false}'),
  password_changed_at = VIEJA, activo = TRUE, deleted = FALSE, stringsAsFactors = FALSE)
CLI_USU <- data.frame(username = c("ana", "beto", "caro", "dani"), display_name = c("Ana", "Beto", "Caro", "Dani"),
  tier = c(rep(CLI[length(CLI)], 3), CLI[2]), email = paste0(c("ana", "beto", "caro", "dani"), "@x.test"), permisos = "{}",
  password_changed_at = VIEJA, activo = TRUE, deleted = FALSE, stringsAsFactors = FALSE)
auth_load_usuarios <- function(client_id = NULL) if (identical(client_id, .HD_ADMIN_CID)) STAFF_USU else CLI_USU
sesion_reautenticar <- function(usuario, password, verificar = NULL) identical(password, paste0("clave-", usuario))
.correos <- list(); .notifs <- list(); .logs <- list()
send_email <- function(to, subject, html, queue_on_fail = TRUE) { .correos[[length(.correos) + 1L]] <<- list(to = to, asunto = subject); TRUE }
.avisos <- character()
showNotification <- function(ui, ...) { .avisos <<- c(.avisos, paste(as.character(ui), collapse = "")); invisible("id") }
.modal <- NULL
showModal <- function(ui, ...) { .modal <<- paste(as.character(ui), collapse = ""); invisible() }
removeModal <- function(...) { .modal <<- NULL; invisible() }
append_hd_notification <- function(type, client_id, message_text, metadata = list()) {
  .notifs[[length(.notifs) + 1L]] <<- list(type = type, client_id = client_id, message = message_text, metadata = metadata); invisible(TRUE) }
log_action <- function(user, module, action, description, target_id = NA_character_, s3_key = NA_character_, metadata = NULL,
                       client_id = NULL, viewer_home_client_id = NULL) {
  .logs[[length(.logs) + 1L]] <<- list(user = user, action = action, description = description, metadata = metadata,
                                       client_id = client_id, viewer_home_client_id = viewer_home_client_id); invisible(TRUE) }
passkeys_activo <- function() TRUE
.pk_tabla_leer <- function() list(llaves = data.frame())
passkey_listar <- function(usuario, tabla) data.frame(x = seq_len(as.integer(usuario %in% c("mouse", "hop"))))
passkey_opciones_firma <- function(proposito, usuario = NULL, cfg = NULL, tabla = NULL, ahora = Sys.time(), contexto = NULL)
  list(challenge = paste(proposito, usuario, contexto))
passkey_confirmar_multifirma <- function(usuario, respuesta, contexto, ...)
  identical(respuesta$challenge, paste("multifirma", usuario, contexto))

cfg_de <- function(quien = "nadie", suspendidos = character()) {
  c0 <- multifirma_config_apagada()
  c0$estado <- "encendida"; c0$m <- 2L; c0$acciones <- "cuentas_bancarias"; c0$quien_cambia <- quien
  f <- c("ana", "beto", "caro")
  c0$firmantes <- data.frame(usuario = f, obligatorio = FALSE, acepto_en = "2026-12-01T00:00:00Z",
                             suspendido_en = ifelse(f %in% suspendidos, "2026-12-20T00:00:00Z", NA_character_), stringsAsFactors = FALSE)
  c0
}
poner_cfg <- function(cfg) assign(paste0(CID, "/", MULTIFIRMA_KEY), .mf_config_a_fila(cfg), envir = .mem)
volver <- function() list(config = cfg_de("firmantes"))
inter <- function() multifirma_intervenciones_leer()
una <- function(id) { d <- inter(); d[d$id %in% id, , drop = FALSE] }
# Case A, made by the core: ana proposes, ana and beto sign.
pedir_a <- function(ahora = Sys.time()) {
  p <- modificar_multifirma_proponer(CID, "intervencion", NA, volver(), por = "ana", ahora = ahora)
  modificar_multifirma_firmar(CID, p$id, "ana", "contrasena", ahora = ahora)
  modificar_multifirma_firmar(CID, p$id, "beto", "contrasena", ahora = ahora)
  modificar_multifirma_aplicar(CID, p$id, ahora = ahora)
  d <- inter(); d$id[d$client_id == CID][1]
}
inicio <- function() { s3_memoria_reset(); poner_cfg(cfg_de()); .avisos <<- character(); .modal <<- NULL; limpiar() }
limpiar <- function() { .correos <<- list(); .notifs <<- list(); .logs <<- list() }
a_quien <- function() sort(unique(vapply(.correos, `[[`, character(1), "to")))
logs_de <- function(accion) Filter(function(l) identical(l$action, accion), .logs)
read_client_registry <- function() data.frame(client_id = CID, display_name = "Cliente MF", stringsAsFactors = FALSE)

ROLES <- list(mouse = c(TRUE, TRUE), hop = c(FALSE, TRUE), hop2 = c(FALSE, TRUE), lili = c(FALSE, FALSE), nadie = c(FALSE, FALSE))
correr <- function(quien, pasos) {
  r <- ROLES[[quien]]
  q(testServer(multifirma_intervencion_staff_server, args = list(
    quien = reactive(quien), es_principal = reactive(r[1]), puede_aplicar = reactive(r[2]),
    clientes = reactive(c(`Cliente MF` = CID)),
    evento = function(accion, descripcion, metadata = list())
      list(usuario = quien, modulo = "multifirma", accion = accion, descripcion = descripcion, metadata = metadata, home = .HD_ADMIN_CID)),
    { session$flushReact(); pasos(session, output) }))
}
cuerpo <- function(quien) { h <- ""; correr(quien, function(session, output) h <<- paste(output$cuerpo$html, collapse = "")); h }
autorizar_con <- function(quien, id, grantee = "hop", clave = paste0("clave-", quien)) correr(quien, function(session, output) {
  session$setInputs(`tabla-sel` = id); session$setInputs(autorizar = 1)
  session$setInputs(grantee = grantee); session$setInputs(autorizar_seguir = 1)
  session$setInputs(pwd = clave); session$setInputs(firma_ok = 1)
})
aplicar_con <- function(quien, id, clave = paste0("clave-", quien)) correr(quien, function(session, output) {
  session$setInputs(`tabla-sel` = id); session$setInputs(aplicar = 1)
  session$setInputs(pwd = clave); session$setInputs(firma_ok = 1)
})
motivo_con <- function(quien, id, tipo, motivo) correr(quien, function(session, output) {
  session$setInputs(`tabla-sel` = id); do.call(session$setInputs, stats::setNames(list(1), tipo))
  session$setInputs(motivo = motivo); session$setInputs(motivo_ok = 1)
})
PDF <- tempfile(fileext = ".pdf"); writeBin(charToRaw("%PDF-1.4\n% prueba de formato firmado\n%%EOF\n"), PDF)
NO_PDF <- tempfile(fileext = ".pdf"); writeBin(charToRaw("no soy un pdf"), NO_PDF)
subir_b_con <- function(quien, ruta = PDF, folio = "RL-0042") correr(quien, function(session, output) {
  session$setInputs(subir_b = 1); session$setInputs(b_cliente = CID)
  session$setInputs(b_pdf = list(datapath = ruta, name = "formato.pdf", size = file.size(ruta), type = "application/pdf"))
  session$setInputs(b_folio = folio, mfc_firmantes = c("ana", "beto", "caro"), mfc_m = 2, mfc_obligatorio = "",
                    mfc_acciones = "cuentas_bancarias", mfc_quien = "firmantes", mfc_apagar = FALSE)
  session$setInputs(subir_b_ok = 1)
})

casos <- function() {
  # ── S1 ──
  inicio(); id <- pedir_a()
  ok("S1.1 sin rol no ve nada", !nzchar(cuerpo("nadie")) && !nzchar(cuerpo("lili")))
  h <- cuerpo("mouse")
  ok("S1.2 el nivel principal: autorizar, negar, revocar, reanudar", all(vapply(c("autorizar", "negar", "revocar", "reanudar"),
       function(b) grepl(sprintf('%s"', b), h, fixed = TRUE), logical(1))))
  h <- cuerpo("hop")
  ok("S1.3 el staff con el permiso: aplicar y subir el caso B, no autorizar",
     grepl('aplicar"', h, fixed = TRUE) && grepl('subir_b"', h, fixed = TRUE) && !grepl('autorizar"', h, fixed = TRUE))
  f <- multifirma_intervencion_staff_filas(inter(), c(cli_mf = "Cliente MF"))
  ok("S1.4 la lista: folio, cliente por su nombre y quién la pidió", identical(f$cliente, "Cliente MF") &&
       identical(f$pedida_por, "ana") && grepl("^MF-cli_mf-", f$folio))

  ok("S1.5 llevan nombres: la tabla no exporta a Excel ni copia celdas",
     !any(c("excel", "copiar_celda") %in% hd_piezas_de("multifirma_intervenciones_staff")) &&
       inherits(tryCatch(hd_piezas_de("multifirma_intervenciones_staff", "excel"), error = function(e) e), "error"))

  # ── S2 ──
  el <- multifirma_intervencion_staff_elegibles(STAFF_USU)
  ok("S2.1 reciben la llave: staff vivo con el permiso, nunca el tope", setequal(el, c("hop", "hop2")))
  autorizar_con("hop", id)
  ok("S2.2 quien no es el nivel principal no autoriza", identical(una(id)$estado, "pedida"))
  autorizar_con("mouse", id, clave = "mala")
  ok("S2.3 contraseña mala: no autoriza", identical(una(id)$estado, "pedida"))
  .avisos <<- character()
  autorizar_con("mouse", id, grantee = "lili")
  ok("S2.4 alguien sin el permiso no recibe la llave (entrada a mano)", identical(una(id)$estado, "pedida") &&
       any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.staff_no_valido"), .avisos, fixed = TRUE)))
  autorizar_con("mouse", id, grantee = "mouse")
  ok("S2.5 el nivel principal no se da la llave a sí mismo", identical(una(id)$estado, "pedida"))
  correr("mouse", function(session, output) { session$setInputs(grantee = "hop"); session$setInputs(pwd = "clave-mouse")
    session$setInputs(autorizar_seguir = 1); session$setInputs(firma_ok = 1) })
  ok("S2.6 firmar sin abrir el paso (entrada a mano) no autoriza", identical(una(id)$estado, "pedida"))
  ctx <- una(id)$cambio_sha256
  correr("mouse", function(session, output) {
    session$setInputs(`tabla-sel` = id); session$setInputs(autorizar = 1); session$setInputs(grantee = "hop")
    session$setInputs(autorizar_seguir = 1); session$setInputs(huella = 1)
    session$setInputs(huella_firma = list(challenge = "multifirma mouse otro-cambio")) })
  ok("S2.7 una huella de otro cambio no autoriza", identical(una(id)$estado, "pedida"))
  correr("mouse", function(session, output) {
    session$setInputs(`tabla-sel` = id); session$setInputs(autorizar = 1); session$setInputs(grantee = "hop")
    session$setInputs(autorizar_seguir = 1); session$setInputs(huella = 1)
    session$setInputs(huella_firma = list(challenge = paste("multifirma mouse", ctx))) })
  i <- una(id)
  ok("S2.8 la huella atada al cambio autoriza: llave para hop, 72 h de aviso", identical(i$estado, "autorizada") &&
       identical(i$grantee, "hop") && identical(i$decidida_por, "mouse") &&
       abs(as.numeric(difftime(i$aviso_hasta, Sys.time(), units = "hours")) - 72) < 0.1)

  # ── S3 ──
  .avisos <<- character()
  aplicar_con("hop", id)
  ok("S3.1 antes de que termine el aviso no se aplica", identical(una(id)$estado, "autorizada") && is.na(una(id)$usada_at) &&
       any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.en_aviso"), .avisos, fixed = TRUE)))
  inicio(); id <- pedir_a(Sys.time() - 80 * 3600)
  modificar_multifirma_intervencion_autorizar(id, "mouse", "hop", c("hop", "hop2"), "contrasena", ahora = Sys.time() - 73 * 3600)
  .avisos <<- character()
  aplicar_con("hop2", id)
  ok("S3.2 quien no tiene la llave no aplica", is.na(una(id)$usada_at) &&
       any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.sin_llave"), .avisos, fixed = TRUE)))
  STAFF_USU$password_changed_at[2] <<- format(Sys.time() - 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  aplicar_con("hop", id)
  ok("S3.3 una contraseña restablecida hace menos de 48 h no aplica", is.na(una(id)$usada_at) &&
       identical(multifirma_leer(CID)$quien_cambia, "nadie"))
  STAFF_USU$password_changed_at[2] <<- VIEJA
  aplicar_con("hop", id, clave = "mala")
  ok("S3.4 contraseña mala: no aplica", is.na(una(id)$usada_at))
  aplicar_con("hop", id)
  ok("S3.5 quien tiene la llave aplica al terminar el aviso: la multifirma cambia y la llave se usa",
     identical(una(id)$estado, "aplicada") && !is.na(una(id)$usada_at) && identical(multifirma_leer(CID)$quien_cambia, "firmantes"))
  .avisos <<- character()
  aplicar_con("hop", id)
  ok("S3.6 la llave es de un solo uso", identical(una(id)$estado, "aplicada") &&
       any(grepl(tr("tablas.ajustes.multifirma.intervencion.motivo.llave_no_vigente"), .avisos, fixed = TRUE)))

  # ── S4 ──
  inicio(); id <- pedir_a()
  motivo_con("mouse", id, "negar", "")
  ok("S4.1 negar sin motivo no escribe", identical(una(id)$estado, "pedida"))
  motivo_con("hop", id, "negar", "no")
  ok("S4.2 quien no es el nivel principal no niega", identical(una(id)$estado, "pedida"))
  motivo_con("mouse", id, "negar", "no hay acuerdo")
  ok("S4.3 negar con motivo: negada, con su motivo", identical(una(id)$estado, "negada") && identical(una(id)$motivo, "no hay acuerdo"))
  inicio(); id <- pedir_a()
  modificar_multifirma_intervencion_autorizar(id, "mouse", "hop", c("hop", "hop2"), "contrasena")
  correr("mouse", function(session, output) { session$setInputs(`tabla-sel` = id); session$setInputs(revocar = 1); session$setInputs(revocar_ok = 1) })
  ok("S4.4 revocar la llave: revocada", identical(una(id)$estado, "revocada"))

  # ── S5 ──
  inicio(); poner_cfg(cfg_de(suspendidos = c("beto", "caro")))
  subir_b_con("hop2", ruta = NO_PDF)
  ok("S5.1 un archivo que no es PDF no se sube", !nrow(inter()))
  subir_b_con("lili")
  ok("S5.2 sin el permiso no se sube", !nrow(inter()))
  k_pdf <- .mfis_pdf_llave(adjdoc_sha256(readBin(PDF, "raw", file.size(PDF))))
  .mem_falla_escritura <<- k_pdf
  subir_b_con("hop2")
  ok("S5.3 si el PDF no se guarda, no hay solicitud", !nrow(inter()))
  .mem_falla_escritura <<- character()
  subir_b_con("hop2", folio = "")
  ok("S5.4 sin folio no hay solicitud", !nrow(inter()))
  subir_b_con("hop2")
  i <- inter(); r <- jsonlite::fromJSON(i$respaldo)
  ok("S5.5 caso B: pedida, con el folio y la huella del PDF, que quedó guardado",
     nrow(i) == 1L && identical(i$caso, "B") && identical(i$estado, "pedida") && identical(i$pedida_por, "hop2") &&
       identical(r$pdf_folio, "RL-0042") && identical(.mfis_pdf_llave(r$pdf_sha256), k_pdf) &&
       exists(k_pdf, envir = .mem))
  autorizar_con("mouse", i$id, grantee = "hop2")
  ok("S5.6 quien subió el PDF no recibe la llave", identical(una(i$id)$estado, "pedida"))
  autorizar_con("mouse", i$id, grantee = "hop")
  modificar_multifirma_intervencion_objetar(CID, i$id, "caro")
  ok("S5.7 (un firmante objeta: queda en pausa)", identical(una(i$id)$estado, "objetada"))
  motivo_con("mouse", i$id, "reanudar", "")
  ok("S5.8 reanudar sin motivo no escribe", identical(una(i$id)$estado, "objetada"))
  motivo_con("mouse", i$id, "reanudar", "el representante legal lo confirmó")
  ok("S5.9 reanudar con motivo: autorizada otra vez, el motivo queda", identical(una(i$id)$estado, "autorizada") &&
       identical(una(i$id)$motivo, "el representante legal lo confirmó"))

  # ── S6 ──
  inicio(); pedir_a()
  .mem_falla <<- paste0(.HD_ADMIN_CID, "/", MULTIFIRMA_INTERVENCION_KEY)
  ok("S6.1 si las intervenciones no se leen, la pantalla lo dice",
     grepl(tr("tablas.ajustes.multifirma.intervencion.lectura_fallida"), cuerpo("mouse"), fixed = TRUE))
  .mem_falla <<- character()

  # ── S7 ──
  inicio(); id <- pedir_a(); limpiar()
  autorizar_con("mouse", id)
  ok("S7.1 autorizar avisa a todos los firmantes y a quien gestiona la multifirma",
     identical(a_quien(), c("ana@x.test", "beto@x.test", "caro@x.test", "dani@x.test")) &&
       any(grepl(una(id)$folio, vapply(.correos, `[[`, character(1), "asunto"), fixed = TRUE)))
  l <- logs_de("multifirma_intervencion_autorizar")
  ok("S7.2 la línea va en las dos clases: hd-admin y el cliente (con la casa del Staff)",
     any(vapply(l, function(x) identical(x$client_id, .HD_ADMIN_CID), logical(1))) &&
       any(vapply(l, function(x) identical(x$client_id, CID) && identical(x$viewer_home_client_id, .HD_ADMIN_CID), logical(1))))
  limpiar()
  ok("S7.3 una objeción avisa al nivel principal y a quien tiene la llave", {
    multifirma_intervencion_avisar(una(id), "int_objetada"); identical(a_quien(), c("hop@hd.test", "mouse@hd.test")) })
  inicio(); id <- pedir_a(); limpiar()
  motivo_con("mouse", id, "negar", "no hay acuerdo")
  ok("S7.4 negar avisa a quien la pidió", identical(a_quien(), "ana@x.test") &&
       length(Filter(function(x) identical(x$client_id, CID), logs_de("multifirma_intervencion_negar"))) == 1L)
  inicio(); poner_cfg(cfg_de(suspendidos = c("beto", "caro"))); limpiar()
  subir_b_con("hop2")
  ok("S7.5 el caso B avisa al nivel principal: correo y aviso en hd-admin", identical(a_quien(), "mouse@hd.test") &&
       length(.notifs) == 1L && identical(.notifs[[1]]$type, "multifirma_intervencion") && identical(.notifs[[1]]$metadata$folio, inter()$folio))
  ok("S7.6 ninguna línea guarda el PDF ni la contraseña", !any(grepl("%PDF|clave-", vapply(.logs, function(x)
       paste(unlist(x), collapse = " "), character(1)))))
  inicio(); id <- pedir_a(Sys.time() - 80 * 3600)
  modificar_multifirma_intervencion_autorizar(id, "mouse", "hop", c("hop", "hop2"), "contrasena", ahora = Sys.time() - 73 * 3600)
  limpiar()
  aplicar_con("hop", id)
  ok("S7.7 aplicar avisa a los mismos que el aviso y deja la línea en el cliente",
     identical(a_quien(), c("ana@x.test", "beto@x.test", "caro@x.test", "dani@x.test")) &&
       length(Filter(function(x) identical(x$client_id, CID), logs_de("multifirma_intervencion_aplicar"))) == 1L)
}

suppressMessages(casos())

# ── Mutants ──────────────────────────────────────────────────────────────────
ORIGINAL <- paste(readLines("R/multifirma_intervencion_staff.R", encoding = "UTF-8"), collapse = "\n")
MUTANTES <- list(
  "contraseña sin revisar"       = c("if (!isTRUE(tryCatch(sesion_reautenticar(yo(), pwd), error = function(e) FALSE))) {", "if (FALSE) {"),
  "huella sin revisar"           = c("if (!isTRUE(tryCatch(passkey_confirmar_multifirma(yo(), r, pd$contexto), error = function(e) FALSE))) {",
                                     "if (FALSE) {"),
  "lista de staff sin filtrar"   = c("multifirma_intervencion_staff_elegibles(usuarios), metodo, cambiada_de(usuarios),",
                                     "usuarios$username, metodo, cambiada_de(usuarios),"),
  "el tope recibe la llave"      = c(" || nivel_es_tope(c_$tier)) return(FALSE)", ") return(FALSE)"),
  "contraseña reciente ignorada" = c("modificar_multifirma_intervencion_aplicar(pd$id, yo(), metodo, cambiada_de(usuarios),",
                                     "modificar_multifirma_intervencion_aplicar(pd$id, yo(), metodo, NA,"),
  "cualquier archivo es PDF"     = c('!identical(rawToChar(b[1:5]), "%PDF-")', "FALSE"),
  "solicitud sin PDF guardado"   = c('if (!guardado) { aviso("error_guardar"); return() }', ""),
  "lectura fallida = lista vacía" = c("error = function(e) list(df = NULL, error = TRUE))", "error = function(e) list(df = NULL, error = FALSE))"),
  "autorizar no avisa"           = c('if (isTRUE(r$ok)) despues(pd$id, "int_autorizada", ev)', ""),
  "sin la línea en el cliente"   = c("multifirma_intervencion_registro_cliente(fila$client_id, ev)", "invisible()")
)
cat("\n--- mutantes ---\n")
for (nm in names(MUTANTES)) {
  par <- MUTANTES[[nm]]
  if (!grepl(par[1], ORIGINAL, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  eval(parse(text = sub(par[1], par[2], ORIGINAL, fixed = TRUE), encoding = "UTF-8"), globalenv())
  antes <- .fail; p0 <- .pass; .callado <- TRUE
  invisible(capture.output(suppressMessages(casos())))
  .callado <- FALSE
  atrapado <- .fail > antes
  .fail <- antes; .pass <- p0
  ok(paste("mutante atrapado:", nm), atrapado)
}
suppressMessages(sys.source("R/multifirma_intervencion_staff.R", envir = globalenv()))

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
