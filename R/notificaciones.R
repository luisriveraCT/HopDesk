# =============================================================================
# R/notificaciones.R -- T138 F3: the Notificaciones email
#
# Putting an A/B/C tag on a requisition (requisiciones_etiquetar(), R/
# requisiciones_persistence.R) adds one row per requisition to a queue,
# <cliente>/avisos/notificaciones_pendientes.rds. A job (scripts/
# notificaciones_job.R, every 15 minutes) emails each row once it is at
# least NOTIF_ESPERA_MIN old -- only if, at that moment, the requisition
# still carries THAT tag (the same tag row) and is not in the trash;
# otherwise the row is dropped without an email. So a tag put by mistake
# and fixed within the half hour never reaches anyone.
#
# One writer per file: the app only appends to the queue (.s3_modificar,
# rebase); the job never writes it and keeps its own record,
# <cliente>/avisos/notificaciones_enviadas.rds (both only grow): one row per
# recipient sent to, and one closing row per queue row (usuario NA) once it
# is done -- descartada, procesada or vencida. A re-run sends nothing twice.
#
# Who gets it (notif_destinatarios): live client users who may see
# Requisiciones and hold can_receive_notifications (deduced from the weekly
# email's permission while nobody set it, R/permisos.R), plus whoever asked
# for the requisition unless they turned it off on purpose; never who put
# the tag (nobody is told of their own action).
#
# Staff and the TI tier see a Panorama aviso while a queue row is more than
# NOTIF_VIGIA_HORAS overdue (notif_vigia_avisos): a stopped job is noticed.
#
# Pure but for notif_vigia_avisos() (a strict read). The job loads this file
# with AVISOS_JOB_ARCHIVOS (no shiny, no bslib); nothing runs at load.
# Never prints: the job's log is public.
# =============================================================================

NOTIF_PENDIENTES_KEY <- "avisos/notificaciones_pendientes.rds"
NOTIF_ENVIADAS_KEY   <- "avisos/notificaciones_enviadas.rds"
NOTIF_ESPERA_MIN     <- 30    # minutes a tag waits before its email
NOTIF_VENCE_HORAS    <- 24    # a row still not fully sent by then is closed (vencida)
NOTIF_VIGIA_HORAS    <- 2     # Panorama tells staff / TI once a row is this late
NOTIF_ESTADOS_CIERRE <- c("descartada", "procesada", "vencida")

.notif_t0 <- function() as.POSIXct(character(), tz = "UTC")
.schema_notif_pendientes <- function() tibble::tibble(
  id               = character(),   # notif_clave(): requisition | tag | when it was put
  requisicion_id   = character(),
  etiqueta         = character(),   # REQ_ETIQUETAS
  etiqueta_fila_id = character(),   # the tag's row in requisiciones_etiquetas.rds
  por              = character(),
  en               = .notif_t0())
.schema_notif_enviadas <- function() tibble::tibble(
  id        = character(),
  clave     = character(),          # the queue row's id
  usuario   = character(),          # NA on the row's closing
  estado    = character(),          # enviada | descartada | procesada | vencida
  motivo    = character(),
  en        = .notif_t0(),
  resend_id = character())

# The idempotence key: requisition + tag + the moment it was put.
notif_clave <- function(requisicion_id, etiqueta, en)
  paste(requisicion_id, etiqueta, format(as.POSIXct(en, tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"), sep = "|")

# The queue with the tags just put (one row per requisition); a row already
# there (same key) is not added again. Pure: the caller writes it.
notif_cola_agregar <- function(cola, requisicion_ids, filas, etiqueta, por, en) {
  cola <- if (is.data.frame(cola)) cola else .schema_notif_pendientes()
  if (!length(requisicion_ids)) return(cola)
  en <- as.POSIXct(en, tz = "UTC")
  nuevas <- tibble::tibble(id = notif_clave(requisicion_ids, etiqueta, en), requisicion_id = as.character(requisicion_ids),
                           etiqueta = etiqueta, etiqueta_fila_id = as.character(filas), por = por %||% NA_character_, en = en)
  nuevas <- nuevas[!nuevas$id %in% cola$id, , drop = FALSE]
  if (!nrow(nuevas)) return(cola)
  dplyr::bind_rows(cola, nuevas)
}

# The queue rows whose wait is over and that no closing row ended. Pure.
notif_por_procesar <- function(cola, enviadas, ahora = Sys.time()) {
  if (!is.data.frame(cola) || !nrow(cola)) return(.schema_notif_pendientes())
  cerradas <- if (is.data.frame(enviadas) && nrow(enviadas))
    enviadas$clave[is.na(enviadas$usuario) & enviadas$estado %in% NOTIF_ESTADOS_CIERRE] else character()
  listo <- !is.na(cola$en) & cola$en <= as.POSIXct(ahora, tz = "UTC") - NOTIF_ESPERA_MIN * 60
  cola[listo & !cola$id %in% cerradas, , drop = FALSE]
}

# What to do with one due row, from what S3 holds NOW: "enviar", or why it
# is dropped -- "requisicion" (gone or in the trash) or "etiqueta" (changed
# or taken off: the current tag row is not this row's). Pure.
notif_decidir <- function(fila, etiquetas, reqs) {
  r <- if (is.data.frame(reqs)) reqs[reqs$id %in% fila$requisicion_id, , drop = FALSE] else reqs[0, ]
  if (!NROW(r) || !is.na(r$papelera_en[1])) return("requisicion")
  i <- .req_etiqueta_vigente_i(etiquetas, fila$requisicion_id)
  if (is.na(i) || !identical(etiquetas$id[i], fila$etiqueta_fila_id) || !identical(etiquetas$etiqueta[i], fila$etiqueta))
    return("etiqueta")
  "enviar"
}

# Who gets the email of one tag (T138 P-F3b/c). `usuarios`: usuarios.rds;
# `config`: tiers_config.rds (or NULL); `prefs`: preferencias.rds (language).
# Live client users with a valid email who may see Requisiciones and hold
# can_receive_notifications; plus `solicitante` (who asked for it) unless
# they or their tier turned it off on purpose; never `autor` (who put the
# tag). One row each: usuario, email, idioma, correos (all their addresses,
# T124). Pure.
notif_destinatarios <- function(usuarios, config = NULL, prefs = NULL, solicitante = NA_character_, autor = NA_character_) {
  vacio <- tibble::tibble(usuario = character(), email = character(), idioma = character(), correos = list())
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(vacio)
  col <- function(n, def) if (n %in% names(usuarios)) usuarios[[n]] else rep(def, nrow(usuarios))
  vivo  <- !(col("deleted", FALSE) %in% TRUE) & !(col("activo", TRUE) %in% FALSE)
  tier  <- as.character(col("tier", NA_character_))
  email <- tolower(trimws(as.character(col("email", NA_character_))))
  user  <- tolower(trimws(as.character(col("username", NA_character_))))
  perm  <- as.character(col("permisos", "{}"))
  extra <- as.character(col("emails_extra", NA_character_))
  sol   <- tolower(trimws(solicitante %||% NA_character_))[1]
  aut   <- tolower(trimws(autor %||% NA_character_))[1]
  N <- "can_receive_notifications"
  filas <- lapply(which(vivo & tier %in% niveles_cliente() & !is.na(email) & grepl(.CORREO_EMAIL_RE, email) &
                          !is.na(user) & nzchar(user)), function(i) {
    if (!is.na(aut) && identical(user[i], aut)) return(NULL)
    ov <- .json_a_lista(if (is.na(perm[i])) "{}" else perm[i])
    u <- list(user = user[i], tier = tier[i], permisos = permisos_resueltos(tier[i], ov, config))
    if (!puede(u, "can_view_requisiciones")) return(NULL)
    if (!puede(u, "can_receive_notifications")) {
      apagado_a_mano <- .permiso_fijado(ov, N) || .permiso_fijado(if (is.list(config)) config[[tier[i]]] else NULL, N)
      if (!(identical(user[i], sol) && !apagado_a_mano)) return(NULL)
    }
    idioma <- .correo_prefs(prefs, user[i])$idioma %||% "es"
    correos_i <- .correo_todos(email[i], extra[i])   # before tibble(): a name there is the column just made
    tibble::tibble(usuario = user[i], email = email[i], idioma = if (idioma %in% i18n_idiomas()) idioma else "es",
                   correos = list(correos_i))
  })
  out <- dplyr::bind_rows(vacio, filas)
  out[!duplicated(out$usuario), , drop = FALSE]
}

# ── The email ────────────────────────────────────────────────────────────────
# The weekly email's frame and helpers (R/avisos_correos.R): inline styles
# and tables, the client's theme (.correo_con_tema), every text from the
# dictionary (avisos.notif.*) in the recipient's language, every dynamic
# value escaped. The tag's pill takes the theme's resolved hex (an email has
# no var()).

# The letter's position (a / b / c) of a tag: REQ_ETIQUETAS is in
# HD_ETIQUETAS's order (tests/test_t138_etiquetas.R keeps them equal).
.notif_letra <- function(etiqueta) c("a", "b", "c")[match(etiqueta, REQ_ETIQUETAS)]

notif_pastilla_colores <- function(etiqueta, tema = CORREO_TEMA) {
  l <- .notif_letra(etiqueta)
  if (is.na(l)) return(NULL)
  if (!isTRUE(tema_valido(tema))) tema <- CORREO_TEMA
  list(fondo = tema_color(paste0("etq-", l, "-pastilla"), tema), tinta = tema_color(paste0("etq-", l, "-texto"), tema))
}

# Everything the email says about one queue row. `req`: its requisition.
notif_correo_datos <- function(fila, req, tema = CORREO_TEMA, url = "") list(
  folio = req$folio %||% "", titulo = req$titulo %||% "", empresa = req$empresa %||% NA_character_,
  proveedor = req$proveedor %||% NA_character_, monto = req$monto %||% NA_real_, moneda = req$moneda %||% NA_character_,
  solicitante = req$creado_por %||% NA_character_, por = fila$por %||% NA_character_, etiqueta = fila$etiqueta,
  fecha = as.Date(format(as.POSIXct(fila$en, tz = "UTC"), "%Y-%m-%d", tz = ZONA_OMISION)), tema = tema, url = url)

notif_correo_asunto <- function(d, idioma)
  tr("avisos.notif.asunto", idioma = idioma, letra = tr(paste0("tablas.etiquetas.", .notif_letra(d$etiqueta)), idioma = idioma),
     folio = d$folio, titulo = d$titulo)

notif_correo_html <- function(d, dest) .correo_con_tema(d$tema, function() {
  idioma <- dest$idioma %||% "es"
  col <- notif_pastilla_colores(d$etiqueta, d$tema)
  letra <- tr(paste0("tablas.etiquetas.", .notif_letra(d$etiqueta)), idioma = idioma)
  pastilla <- paste0('<span style="display:inline-block;padding:3px 12px;border-radius:999px;font-weight:900;font-size:13px;background:',
                     col$fondo, ';color:', col$tinta, '">', .cr_e(letra), '</span>')
  vacio <- function(x) is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(as.character(x[1])))
  renglon <- function(clave, valor) paste0(
    '<tr><td style="padding:7px 0;font-size:13px;color:', .cr_C$gris, ';width:40%;vertical-align:top">', .cr_t(clave, idioma),
    '</td><td style="padding:7px 0;font-size:14px;color:', .cr_C$tinta, '">', valor, '</td></tr>')
  filas <- paste0(
    renglon("avisos.notif.campo.etiqueta", pastilla),
    if (!vacio(d$monto) && !vacio(d$moneda)) renglon("avisos.notif.campo.monto", .cr_m(as.numeric(d$monto), d$moneda)),
    if (!vacio(d$empresa)) renglon("avisos.notif.campo.empresa", .cr_e(d$empresa)),
    if (!vacio(d$proveedor)) renglon("avisos.notif.campo.proveedor", .cr_e(d$proveedor)),
    if (!vacio(d$solicitante)) renglon("avisos.notif.campo.solicitante", .cr_e(d$solicitante)))
  asunto <- notif_correo_asunto(d, idioma)
  cuerpo <- paste0(
    .cr_encabezado(.cr_e(correo_fecha(d$fecha, idioma)), .cr_t("avisos.notif.eyebrow", idioma),
                   .cr_t("avisos.notif.meta", idioma, usuario = if (vacio(d$por)) "—" else d$por, letra = letra),
                   paste0(.cr_e(d$folio), " &middot; ", .cr_e(d$titulo)), "", idioma),
    .cr_fila(.cr_tabla(filas), "20px 28px 4px"),
    '<tr><td align="center" style="padding:20px 28px 26px">',
    '<a href="', .cr_e(d$url %||% ""), '" style="display:inline-block;padding:14px 30px;border-radius:999px;background:', .cr_C$marino,
    ';color:', .cr_C$papel, ';font-weight:900;font-size:15px;text-decoration:none">', .cr_t("avisos.notif.boton", idioma),
    ' <span style="color:', .cr_C$dorado, '">&rarr;</span></a></td></tr>',
    '<tr><td style="background:', .cr_C$pie, ';border-top:1px solid ', .cr_C$linea,
    ';padding:16px 28px;font-size:12px;line-height:1.5;color:', .cr_C$gris, '">', .cr_t("avisos.notif.pie", idioma), '</td></tr>')
  .cr_documento(asunto, cuerpo)
})

# ── Vigía (Panorama) ─────────────────────────────────────────────────────────

# How many queue rows are more than NOTIF_VIGIA_HORAS past their send time
# and still open. Pure.
notif_atrasadas <- function(cola, enviadas, ahora = Sys.time()) {
  pend <- notif_por_procesar(cola, enviadas, ahora)
  if (!nrow(pend)) return(0L)
  limite <- as.POSIXct(ahora, tz = "UTC") - (NOTIF_ESPERA_MIN * 60 + NOTIF_VIGIA_HORAS * 3600)
  sum(pend$en < limite)
}

# The aviso, as an avisos row for avisos_visibles(client_id, usuario, df =),
# only for HopDesk staff and the TI tier (P-F3d); nobody else reads S3 for
# it. Computed when read, never stored: it goes away once the job catches
# up. A failed read shows nothing (it cannot tell) and says so in the log.
notif_vigia_avisos <- function(client_id, usuario, ahora = Sys.time()) {
  vacio <- .schema_avisos()
  niveles <- c(nivel_ti(), niveles_staff())
  if (is.null(usuario) || !isTRUE(usuario$tier %in% niveles)) return(vacio)
  leer <- function(k, s) tryCatch(leer_tabla_para_escribir(k, client_id, s), error = function(e) NULL)
  cola <- leer(NOTIF_PENDIENTES_KEY, .schema_notif_pendientes)
  env  <- if (!is.null(cola) && nrow(cola)) leer(NOTIF_ENVIADAS_KEY, .schema_notif_enviadas) else .schema_notif_enviadas()
  if (is.null(cola) || is.null(env)) { message("[notificaciones] vigía: no se pudo leer la cola"); return(vacio) }
  n <- notif_atrasadas(cola, env, ahora)
  if (!n) return(vacio)
  ahora_utc <- as.POSIXct(ahora, tz = "UTC")
  dplyr::bind_rows(vacio, tibble::tibble(
    id = "notif_vigia", tipo = "automatico", clase = NA_character_,
    titulo = tr_n("avisos.notif.vigia.titulo", n),
    cuerpo = tr("avisos.notif.vigia.cuerpo", horas = NOTIF_VIGIA_HORAS),
    severidad = "atencion", niveles = .json(niveles), usuarios = NA_character_, permiso = NA_character_,
    clave = "notif_vigia", contador = as.integer(n), enlace = NA_character_, creado_por = "sistema",
    creado = ahora_utc, actualizado = ahora_utc, vence = ahora_utc + 86400,
    retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
    hechos = .json(character())))
}
