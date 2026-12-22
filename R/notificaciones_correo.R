# =============================================================================
# R/notificaciones_correo.R -- T138 F3: the Notificaciones job's side
#
# Only scripts/notificaciones_job.R loads this file (NOTIF_JOB_ARCHIVOS),
# after R/avisos_correos.R (job_cargar()) and R/notificaciones.R: it uses
# the weekly email's frame and helpers (.correo_con_tema, .cr_*,
# .correo_todos, .correo_prefs, correo_fecha), which only the job loads.
# The app never calls anything here (tests/test_app_sources_guardian.R keeps
# it so: it is one of its exceptions). What the app needs -- the queue's
# keys and schemas, notif_cola_agregar() and the vigía -- stays in
# R/notificaciones.R, which app.R sources.
#
# Pure; nothing runs at load. Never prints: the job's log is public.
# =============================================================================

# What to do with one due row, from what S3 holds NOW: "enviar", or why it
# is dropped -- "requisicion" (gone or in the trash) or "etiqueta" (changed
# or taken off: the current tag row is not this row's). Pure.
# T165 §2: an approval row -- "etapa" when the requisition no longer waits in
# that round (por_aprobar) or its last decision is another one (decision).
notif_decidir <- function(fila, etiquetas, reqs, aprob = NULL, cfg = NULL) {
  r <- if (is.data.frame(reqs)) reqs[reqs$id %in% fila$requisicion_id, , drop = FALSE] else reqs[0, ]
  if (!NROW(r) || !is.na(r$papelera_en[1])) return("requisicion")
  tipo <- notif_tipo(fila$tipo %||% NA_character_)[1]
  if (tipo != "etiqueta") {
    i <- .req_ultima_decision_i(aprob, fila$requisicion_id)
    ultima <- if (is.na(i)) "alta" else aprob$id[i]
    if (tipo == "por_aprobar") {
      ap <- requisiciones_aprobacion_en(r[1, , drop = FALSE], aprob, cfg)
      if (!identical(ap, "por_aprobar") || !identical(ultima, fila$ref_id)) return("etapa")
    } else if (!identical(ultima, fila$ref_id)) return("etapa")
    return("enviar")
  }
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
# T165 §2: `aprobadores` = only those who may approve, with Notificaciones on,
# never the requester; `solo_solicitante` = only the requester (unless they
# or their tier turned Notificaciones off on purpose).
# Correo del usuario (2): `sin_correo = TRUE` also brings, with the same
# checks, the users with no valid e-mail (email NA, correos empty), whose
# email the job keeps in their queue (R/correos_pendientes.R).
notif_destinatarios <- function(usuarios, config = NULL, prefs = NULL, solicitante = NA_character_, autor = NA_character_,
                                aprobadores = FALSE, solo_solicitante = FALSE, sin_correo = FALSE) {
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
  valido <- !is.na(email) & grepl(.CORREO_EMAIL_RE, email)
  filas <- lapply(which(vivo & tier %in% niveles_cliente() & (valido | isTRUE(sin_correo)) &
                          !is.na(user) & nzchar(user)), function(i) {
    if (!is.na(aut) && identical(user[i], aut)) return(NULL)
    if (isTRUE(solo_solicitante) && !identical(user[i], sol)) return(NULL)
    if (isTRUE(aprobadores) && identical(user[i], sol)) return(NULL)   # nobody approves their own
    ov <- .json_a_lista(if (is.na(perm[i])) "{}" else perm[i])
    u <- list(user = user[i], tier = tier[i], permisos = permisos_resueltos(tier[i], ov, config))
    if (!puede(u, "can_view_requisiciones")) return(NULL)
    if (isTRUE(aprobadores) && !(puede(u, "can_approve_requisiciones") && puede(u, N))) return(NULL)
    if (!puede(u, "can_receive_notifications")) {
      apagado_a_mano <- .permiso_fijado(ov, N) || .permiso_fijado(if (is.list(config)) config[[tier[i]]] else NULL, N)
      if (!(identical(user[i], sol) && !apagado_a_mano)) return(NULL)
    }
    idioma <- .correo_prefs(prefs, user[i])$idioma %||% "es"
    correos_i <- if (valido[i]) .correo_todos(email[i], extra[i]) else character()   # before tibble(): a name there is the column just made
    tibble::tibble(usuario = user[i], email = if (valido[i]) email[i] else NA_character_, idioma = if (idioma %in% i18n_idiomas()) idioma else "es",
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
# T165 §2: `decision` = the approval row (decision, comentario, por) of a decision email.
notif_correo_datos <- function(fila, req, tema = CORREO_TEMA, url = "", decision = NULL) list(
  tipo = notif_tipo(fila$tipo %||% NA_character_)[1],
  decision = if (is.null(decision)) NA_character_ else decision$decision[1] %||% NA_character_,
  comentario = if (is.null(decision)) NA_character_ else decision$comentario[1] %||% NA_character_,
  folio = req$folio %||% "", titulo = req$titulo %||% "", empresa = req$empresa %||% NA_character_,
  proveedor = req$proveedor %||% NA_character_, monto = req$monto %||% NA_real_, moneda = req$moneda %||% NA_character_,
  solicitante = req$creado_por %||% NA_character_, por = fila$por %||% NA_character_, etiqueta = fila$etiqueta,
  fecha = as.Date(format(as.POSIXct(fila$en, tz = "UTC"), "%Y-%m-%d", tz = ZONA_OMISION)), tema = tema, url = url)

notif_correo_asunto <- function(d, idioma) {
  tipo <- d$tipo %||% "etiqueta"
  if (tipo == "por_aprobar") return(tr("avisos.notif.aprob.asunto.por_aprobar", idioma = idioma, folio = d$folio, titulo = d$titulo))
  if (tipo == "decision") return(tr(paste0("avisos.notif.aprob.asunto.", d$decision), idioma = idioma, folio = d$folio, titulo = d$titulo))
  tr("avisos.notif.asunto", idioma = idioma, letra = tr(paste0("tablas.etiquetas.", .notif_letra(d$etiqueta)), idioma = idioma),
     folio = d$folio, titulo = d$titulo)
}

notif_correo_html <- function(d, dest) .correo_con_tema(d$tema, function() {
  idioma <- dest$idioma %||% "es"
  tipo <- d$tipo %||% "etiqueta"
  col <- notif_pastilla_colores(d$etiqueta, d$tema)
  letra <- if (tipo == "etiqueta") tr(paste0("tablas.etiquetas.", .notif_letra(d$etiqueta)), idioma = idioma) else ""
  pastilla <- paste0('<span style="display:inline-block;padding:3px 12px;border-radius:999px;font-weight:900;font-size:13px;background:',
                     col$fondo, ';color:', col$tinta, '">', .cr_e(letra), '</span>')
  vacio <- function(x) is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(as.character(x[1])))
  renglon <- function(clave, valor) paste0(
    '<tr><td style="padding:7px 0;font-size:13px;color:', .cr_C$gris, ';width:40%;vertical-align:top">', .cr_t(clave, idioma),
    '</td><td style="padding:7px 0;font-size:14px;color:', .cr_C$tinta, '">', valor, '</td></tr>')
  filas <- paste0(
    if (tipo == "etiqueta") renglon("avisos.notif.campo.etiqueta", pastilla),
    if (tipo == "decision" && !vacio(d$comentario)) renglon("avisos.notif.aprob.campo.comentario", .cr_e(d$comentario)),
    if (!vacio(d$monto) && !vacio(d$moneda)) renglon("avisos.notif.campo.monto", .cr_m(as.numeric(d$monto), d$moneda)),
    if (!vacio(d$empresa)) renglon("avisos.notif.campo.empresa", .cr_e(d$empresa)),
    if (!vacio(d$proveedor)) renglon("avisos.notif.campo.proveedor", .cr_e(d$proveedor)),
    if (!vacio(d$solicitante)) renglon("avisos.notif.campo.solicitante", .cr_e(d$solicitante)))
  asunto <- notif_correo_asunto(d, idioma)
  cuerpo <- paste0(
    .cr_encabezado(.cr_e(correo_fecha(d$fecha, idioma)), .cr_t("avisos.notif.eyebrow", idioma),
                   switch(tipo,
                     por_aprobar = .cr_t("avisos.notif.aprob.meta.por_aprobar", idioma, usuario = if (vacio(d$por)) "\u2014" else d$por),
                     decision = .cr_t(paste0("avisos.notif.aprob.meta.", d$decision), idioma, usuario = if (vacio(d$por)) "\u2014" else d$por),
                     .cr_t("avisos.notif.meta", idioma, usuario = if (vacio(d$por)) "\u2014" else d$por, letra = letra)),
                   paste0(.cr_e(d$folio), " &middot; ", .cr_e(d$titulo)), "", idioma),
    .cr_fila(.cr_tabla(filas), "20px 28px 4px"),
    '<tr><td align="center" style="padding:20px 28px 26px">',
    '<a href="', .cr_e(d$url %||% ""), '" style="display:inline-block;padding:14px 30px;border-radius:999px;background:', .cr_C$marino,
    ';color:', .cr_C$papel, ';font-weight:900;font-size:15px;text-decoration:none">', .cr_t("avisos.notif.boton", idioma),
    ' <span style="color:', .cr_C$dorado, '">&rarr;</span></a></td></tr>',
    '<tr><td style="background:', .cr_C$pie, ';border-top:1px solid ', .cr_C$linea,
    ';padding:16px 28px;font-size:12px;line-height:1.5;color:', .cr_C$gris, '">', .cr_t(switch(tipo, por_aprobar = "avisos.notif.aprob.pie.por_aprobar",
                       decision = "avisos.notif.aprob.pie.decision", "avisos.notif.pie"), idioma), '</td></tr>')
  .cr_documento(asunto, cuerpo)
})
