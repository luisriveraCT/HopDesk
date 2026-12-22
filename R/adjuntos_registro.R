# =============================================================================
# R/adjuntos_registro.R -- T106: what can have documents, and which kinds
#
# The attachments layer (R/adjuntos_documentos.R) is not Pasivos' nor
# Requisiciones': any entity links to N documents. Each entity is one entry
# here -- adding one (a payment order, a bank movement, an invoice) is an
# entry, not new code in the layer. Functions by NAME (as the other
# registries), so this file loads before the ones that define them.
#   existe(client_id, id)   TRUE when the entity exists: a document is only
#                           linked to something real. A failed read stop()s.
#   reactivo_ver            the session reactive whose tier gate (T69b/M6)
#                           decides who may SEE the entity's documents
#   permiso_editar          R/permisos.R key to add, trash or restore
#   max_vivos / max_tablas  live documents (files / tables) per entity
#   tipos_doc               document kinds the entity takes (ADJ_TIPOS_DOC)
# Phase 1 (T106): pasivo. Next: CFDI by its fiscal UUID (refs), requisicion
# (migrating requisiciones_evidencia.rds), orden de pago, movimiento.
# =============================================================================

# Document kinds: code -> its dictionary key (comun.adjuntos.tipo_doc.<code>).
ADJ_TIPOS_DOC <- c("contrato", "estado_cuenta", "cfdi", "comprobante_pago", "cotizacion",
                   "orden_compra", "tabla_amortizacion", "otro")

ADJ_ENTIDADES <- list(
  pasivo = list(
    etiqueta       = "comun.adjuntos.entidad.pasivo",
    existe         = ".adj_pasivo_existe",
    reactivo_ver   = "pasivos_liabilities_db",
    permiso_editar = "can_manage_pasivos",
    max_vivos      = 20L,
    max_tablas     = 10L,
    tipos_doc      = c("contrato", "estado_cuenta", "cfdi", "comprobante_pago",
                       "tabla_amortizacion", "otro")
  ),
  # T155: the evidence of a Panorama Observación. Only scripts/revision_agregar.R
  # adds it (escritura = "script"): the app shows it and never changes it --
  # not even a user with can_moderate_panorama, who may close the note but not
  # touch HopDesk's evidence. Who sees it is the panel's own gate (the active
  # client's note, checked on the server), so reactivo_ver names no treasury
  # reactive.
  observacion = list(
    etiqueta       = "comun.adjuntos.entidad.observacion",
    existe         = ".adj_observacion_existe",
    reactivo_ver   = "panorama_observaciones",
    permiso_editar = "can_moderate_panorama",
    escritura      = "script",
    rechaza_ext    = "xml",   # the panel neither shows nor downloads it: a CFDI goes as its PDF
    max_vivos      = 10L,
    max_tablas     = 5L,
    tipos_doc      = c("estado_cuenta", "cfdi", "comprobante_pago", "otro")
  ),
  # Panorama › Publicar (Luis 2026-12-22): images and tables in a publication.
  # Its id is the aviso's own, or a solicitud's group (the uuid of its
  # "sol:<uuid>" clave: every recipient sees the same documents). Who sees
  # them is who sees the aviso -- the server serves a publication's documents
  # only for avisos avisos_visibles() gives that session; reactivo_ver names
  # no treasury reactive. Writing needs can_publish_panorama (the author
  # editing their own publication too, T91b: Panorama checks authorship).
  publicacion = list(
    etiqueta       = "comun.adjuntos.entidad.publicacion",
    existe         = ".adj_publicacion_existe",
    reactivo_ver   = "panorama_publicaciones",
    permiso_editar = "can_publish_panorama",
    rechaza_ext    = c("xml", "docx"),   # an announcement: images, tables, PDF, Excel
    max_vivos      = 6L,
    max_tablas     = 3L,
    tipos_doc      = c("otro")
  )
)

# A publication's id in the attachments layer: a solicitud's group uuid
# ("sol:<uuid>|<user>" or "sol:<uuid>"), otherwise the aviso's own id.
# Vectorised; NA where there is no usable id.
adj_publicacion_id <- function(id, clave) {
  clave <- as.character(clave); id <- as.character(id)
  sol <- !is.na(clave) & grepl("^sol:[A-Za-z0-9-]{8,64}([|]|$)", clave)
  out <- ifelse(sol, sub("^sol:([A-Za-z0-9-]{8,64}).*$", "\\1", clave), id)
  out[is.na(out) | !grepl(.ADJDOC_ID_OK, out)] <- NA_character_
  out
}

# A publication of this client with this id: an aviso's id, or a solicitud's
# group (strict read: a failed read stop()s).
.adj_publicacion_existe <- function(client_id, id) {
  df <- .avisos_leer_para_escribir(client_id)
  if (is.null(df) || !nrow(df)) return(FALSE)
  isTRUE(id %in% adj_publicacion_id(df$id, df$clave))
}

# An Observación of this client with this id (strict read: a failed read stop()s).
.adj_observacion_existe <- function(client_id, id) {
  df <- leer_tabla_para_escribir(S3_KEYS$revisiones, client_id, .schema_revisiones)
  isTRUE(id %in% df$id)
}

# May this entity's documents be changed from here? An entity with
# escritura = "script" only when the script says so (it sets the option; the
# app never does -- tests/test_t155_revisiones.R checks no file under R/ or
# app.R sets it).
adj_escritura_permitida <- function(entidad) {
  e <- adj_entidad(entidad)
  !identical(e$escritura, "script") || isTRUE(getOption("hopdesk.adjuntos_escritura_script"))
}

# A liability of this client with this id (load_pasivos_liabilities() reads
# S3 strictly through .pasivos_load_with_list_cols).
.adj_pasivo_existe <- function(client_id, id) {
  df <- load_pasivos_liabilities(client_id = client_id)
  isTRUE(id %in% df$id)
}

adj_entidad <- function(entidad) {
  e <- if (is.character(entidad) && length(entidad) == 1L) ADJ_ENTIDADES[[entidad]] else NULL
  if (is.null(e)) stop("[adjuntos] entidad desconocida", call. = FALSE)
  e
}

# Who may see / change an entity's documents. `usuario`: usuario_sesion()'s
# list (tier, permisos). Both fail closed: an unknown tier sees nothing.
adj_puede_ver <- function(usuario, entidad) {
  e <- adj_entidad(entidad)
  isTRUE(tryCatch(nivel_reactivo_permitido(usuario$tier, e$reactivo_ver), error = function(x) FALSE))
}
adj_puede_editar <- function(usuario, entidad) {
  !identical(adj_entidad(entidad)$escritura, "script") &&   # T155: never from the app
    adj_puede_ver(usuario, entidad) && isTRUE(puede(usuario, adj_entidad(entidad)$permiso_editar))
}
