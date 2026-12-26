# =============================================================================
# tests/helpers/server_usuarios_archivos.R
# T100. ONE list of what the real tiersServer (Usuarios, and Archivos de pago:
# pagosAuditViewerServer, which tiersServer starts) needs, for every test that
# runs it in shiny::testServer. Each test used to carry its own copy (12 to 18
# files); T93 added R/bancos_respuesta.R to what the server uses and 3 of the
# 4 copies never heard of it: their respuesta_banco table failed on
# BTR_ESTADOS and they still passed (TANDA64 stopped on the 4th).
#
# How a test loads the server:
#   source("tests/helpers/s3_memoria.R")            # S3 in memory, never a bucket
#   source("tests/helpers/server_usuarios_archivos.R")
#   cargar_server_usuarios()
#   ...then its own stand-ins (log_action, IS_ADMIN_DEPLOYMENT, ...), AFTER.
#
# cargar_server_usuarios():
#   1. every FUNCTION definition in R/ (no top-level side effects);
#   2. the files of ARCHIVOS_SERVER_USUARIOS in full, in order: their
#      constants and registries (BTR_ESTADOS, PERMISOS, TIER_REGISTRY, ...),
#      which step 1 does not define.
#
# tests/test_t100_server_usuarios_guardiana.R keeps this list honest: every
# R/ file whose top-level constants the server reaches (transitively) must be
# in ARCHIVOS_SERVER_USUARIOS or in NO_CARGADOS_A_PROPOSITO with its reason.
# A file new to the server fails there, by name, saying where to add it.
# =============================================================================

# Loaded in full, in this order.
ARCHIVOS_SERVER_USUARIOS <- c(
  "R/tier_registry.R", "R/permisos.R", "R/i18n.R", "R/auth.R", "R/tiers_tab_config.R",
  "R/audit_log_viewer_module.R", "R/pagos_audit_viewer_module.R", "R/hd_registro.R",
  "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R", "R/usuarios_cuentas.R",
  "R/tiers_module.R", "R/tema_registro.R", "R/email_service.R", "R/auth_reset.R",
  "R/bancos_respuesta.R",          # T93: Archivos de pago's respuesta_banco table (BTR_ESTADOS)
  # T100: the rest of what the server reaches; only definitions at top level.
  "R/app_audit.R", "R/audit_sticky_ui.R", "R/avisos.R", "R/avisos_alertas_module.R",
  "R/erp_connector_registry.R", "R/offline_queue.R", "R/requisiciones_persistence.R",
  "R/notificaciones.R",            # T138 F3: NOTIF_PENDIENTES_KEY / NOTIF_ENVIADAS_KEY (.S3_SOLO_CRECEN, the tag's queue)
  "R/sync_bus.R", "R/ui_components.R",
  "R/login_intentos.R",            # T162: Cuentas bloqueadas shows the sign-in waits (.login_mem, LOGIN_INTENTOS_KEY)
  "R/sesion_pase.R",               # passkeys: .tabla_admin_modificar / PASE_INTENTOS, the pass's fingerprint (.pase_huella)
  "R/passkeys.R",                  # passkeys: Permisos con huella and «Quitar huellas» (PASSKEY_TABLA_KEY, PASSKEY_* limits)
  "R/zona.R",                      # T162: the wait's "until" hour in the browser's zone (ZONA_OMISION)
  "R/correos_pendientes.R",        # Correo del usuario (2): the editor delivers the account's queue (CORREOS_PENDIENTES_KEY)
  "R/actualizador.R",              # actualizador local: Usuarios' download card (ACTUALIZADOR_DIR, _PLANTILLA, _PS1, _CODIGO_HORAS)
  "R/multifirma.R",                # multifirma: Usuarios' hooks (MULTIFIRMA_ACCIONES, MULTIFIRMA_PERMISOS_CRITICOS, MULTIFIRMA_REGLAS)
  "R/asesor_bitacora.R",           # «Bitácora del asesor» in Usuarios reads the advisor's log (ASESOR_BITACORA_CARPETA)
  "R/asesor_accesos.R",            # Accesos lists, grants and revokes temporary access to that log (ASESOR_ACCESOS_LLAVE, _HORAS)
  "R/multifirma_intervencion.R",   # Accesos de Salto lists the HopDesk interventions (MULTIFIRMA_INTERVENCION_KEY, _REGLAS, _ABIERTAS)
  "R/multifirma_intervencion_staff.R", # ... and case B keeps the representative's PDF (MFI_PDF_PREFIJO, MFI_PDF_MAX)
  "R/adjuntos_almacen.R",          # ... in the attachments store (ADJ_ALMACENES, ADJ_ALMACEN_ACTUAL)
  "R/adjuntos_s3.R",               # the document viewer's file types (ADJ_TIPOS), for «Exportaciones del asesor»
  "R/visor_documentos.R",          # the signed PDF shown to the top tier in «Exportaciones del asesor» (VISOR_*)
  "R/asesor_contexto.R"            # the context notes that sending an export puts in its package (ASESOR_CONTEXTO_LLAVE)
)

# Reached by the server, NOT loaded here, and why.
NO_CARGADOS_A_PROPOSITO <- c(
  "R/persistence.R" = "tests/helpers/s3_memoria.R loads it (with S3_KEYS) over the in-memory store; every server test sources s3_memoria.R first",
  "R/global.R"      = "never in full: it opens AWS, the instance lock and .Renviron; S3_KEYS comes from s3_memoria.R and each test sets IS_ADMIN_DEPLOYMENT itself"
)

# reemplazos: c("R/tiers_module.R" = "<other path>") loads another copy of a
# file in its place (test_usuarios_cambio_cliente.R's TM_ARCHIVO mutant hook).
cargar_server_usuarios <- function(reemplazos = character()) {
  suppressMessages(for (f in list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE)) {
    ex <- tryCatch(parse(f, keep.source = FALSE), error = function(e) expression())
    for (e in ex)
      if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
          is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function")))
        tryCatch(eval(e, envir = globalenv()), error = function(err) NULL)
  })
  archivos <- ARCHIVOS_SERVER_USUARIOS
  cambia <- archivos %in% names(reemplazos)
  archivos[cambia] <- unname(reemplazos[archivos[cambia]])
  falta <- archivos[!file.exists(archivos)]
  if (length(falta)) stop("cargar_server_usuarios(): missing ", paste(falta, collapse = ", "), call. = FALSE)
  suppressMessages(for (f in archivos) source(f, local = FALSE))
  # The fresh credential (R/sesion_pase.R) is not what these tests are about:
  # their sessions count as freshly verified (tests/test_sesion_pase.R §10 tests it).
  source("tests/helpers/credencial_fresca_prueba.R", local = FALSE)
  invisible(archivos)
}
