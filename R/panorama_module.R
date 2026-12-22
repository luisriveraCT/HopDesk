# =============================================================================
# R/panorama_module.R
# Panorama (front B1): the home screen. Saludo, SAP status, Clima de hoy,
# Destacados, Hoy (payments, collections, liabilities), Mis solicitudes,
# Lo que ha pasado (with the bell), Tu equipo hoy and La Cinta.
#
# Everything it shows comes from R/panorama_datos.R (pure) over data the
# session already holds, plus avisos_visibles() -- filtered on the server, so
# each user only ever receives the avisos meant for their tier, permissions
# and name. Styles: www/hd_marca.css (brand tokens, root class .hd-marca) and
# www/panorama.css (root class .hd-panorama); nothing leaks to other tabs.
#
# panoramaServer() arguments:
#   activa   reactive TRUE while the Panorama tab is open: S3 is read only then
#   ir_a     function(tab) that opens a navbar tab (app.R owns the navbar)
#   tz       reactive with the browser's time zone
# shared$fx_fix(): the Banxico FIX for La Cinta -- NULL until its connector
# exists (separate task), and then NULL whenever there is no figure: nothing
# is shown rather than a wrong number.
# =============================================================================

PANORAMA_REFRESCO_MS <- 60000L

panoramaUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "hd-marca hd-panorama", id = ns("raiz"),
    # Publicar (B2): its own view in the same tab; the server shows it only to
    # can_publish_panorama.
    shiny::div(id = ns("vista_publicar"), class = "pan-pagina", style = "display:none",
      panoramaPublicarUI(ns("pub"))),
    # T95c: "Todo el historial", drawn the first time it is opened (its file is
    # never needed by a fixture that does not open it).
    shiny::div(id = ns("vista_historial"), class = "pan-pagina", style = "display:none",
      shiny::uiOutput(ns("historial_ui"))),
    shiny::div(class = "pan-pagina", id = ns("vista_inicio"),
      shiny::uiOutput(ns("encabezado")),
      shiny::uiOutput(ns("sap_franja")),
      shiny::div(class = "pan-rejilla",
        shiny::div(class = "pan-col-a",
          shiny::uiOutput(ns("clima")),
          shiny::uiOutput(ns("mercado_tipos")),   # T116 F3 (R/mercado_datos.R)
          shiny::uiOutput(ns("mercado_tasas")),
          shiny::uiOutput(ns("destacados"))),
        shiny::div(class = "pan-col-b",
          shiny::uiOutput(ns("hoy")),
          shiny::uiOutput(ns("solicitudes")),
          shiny::uiOutput(ns("revisiones")))),   # T155: Observaciones -- the active client's, for everyone who sees the feed
      shiny::div(class = "pan-rejilla pan-rejilla--feed",
        shiny::div(class = "pan-col-a", id = ns("feed_ancla"), shiny::uiOutput(ns("feed"))),
        shiny::div(class = "pan-col-b", shiny::uiOutput(ns("equipo"))))),
    shiny::uiOutput(ns("cinta")))
}

# ── .pan_estable() (T101) ─────────────────────────────────────────────────────
# A copy of a reactive that moves ONLY when its value really changes.
#
# Why: Shiny invalidates everything downstream of a reactive that re-runs,
# even when it returns exactly the same value. Measured on sign-in (T101 paso
# 0, hopdesk_coord/tablas/reportes/T101_paso0.md): after the 100 % half of
# Panorama's redraw waves came from sources re-run with an identical value --
# the browser's time zone arriving late (client_tz, sent once on
# shiny:connected, the same zone as the fallback), and df_combined_AR/AP
# re-run with the same rows. Each wave redrew the cards for nothing.
#
# How: a reactiveVal ignores a value identical() to the one it holds, so an
# observer that copies r() into it is a boundary that only a real change
# crosses. The cards compute with exactly the value they would have had: only
# the repeats are gone (tests/test_t101_panorama_estable.R checks the drawn
# HTML is the same).
#
# Rules for whoever adds a source:
#   - wrap a source that can re-run with the same value (a timer, a late
#     input, a table rebuilt from the same rows); not one that is cheap to
#     recompute AND only moves when it changes (it gains nothing);
#   - the observer runs it eagerly, even with Panorama hidden: do not wrap
#     anything that reads S3 or is heavy (visibles() reads S3: not wrapped);
#   - an error in r() (also req()) travels as it did: the copy holds the
#     condition and the reactive re-raises it in whoever reads it.
.pan_estable <- function(r) {
  force(r)   # now: `x <- .pan_estable(x)` must wrap the old x, not read itself (lazy argument)
  v <- shiny::reactiveVal(NULL)
  shiny::observe(v(tryCatch(r(), error = function(e) e)), priority = 100)   # before the cards (priority 0)
  shiny::reactive({
    x <- v()
    if (inherits(x, "error")) stop(x)
    x
  })
}

# T91b: the "editado · <when>" mark of an edited publication (feed and
# Destacados; the T95b blocks reuse it). Shown only where panorama_editado()
# says so: a tier an edit added does not see it as edited.
.pan_marca_editado <- function(editado_en, tz)   # tz: the reader's zone (zona()), never a fixed one
  tr("panorama.editado", cuando = panorama_cuando(editado_en, tz = tz))

# ── T155: Observaciones (data file: revisiones.rds) ─────────────────────────────────────────────────────────
# Observation notes about a client's data -- a finding, its detail and its
# source -- written FOR THE CLIENT: one more Panorama feed publication (tipo
# "obs", ADENDA 2), seen by the client's whole team that sees the feed, the
# active client's only (staff inside a client sees that client's). No
# permission of its own. Today a Claude writes them with
# scripts/revision_agregar.R; one day an automatic module will.
# <cliente>/revisiones.rds (S3_KEYS$revisiones, only grows: .S3_SOLO_CRECEN):
# id, fecha, titulo, detalle, fuente, para, estado (abierta / resuelta),
# autor, resuelta_por, resuelta_en. Shown with the normal read (preload and
# caches; a failed read is never an empty list); written with
# modificar_tabla() (strict re-read) and its T72 log entry. Here, not in a
# file of its own: every test and fixture that loads the Panorama by pieces
# already sources this file.
REVISIONES_ESTADOS <- c("abierta", "resuelta")

.schema_revisiones <- function() tibble::tibble(
  id = character(), fecha = as.Date(character()), titulo = character(), detalle = character(),
  fuente = character(), para = character(), estado = character(), autor = character(),
  resuelta_por = character(), resuelta_en = as.POSIXct(character(), tz = "UTC"))

# Who sees them (ADENDA 2): an Observación is one more feed publication, seen
# by whoever sees the feed -- the active client's only. Marking it resolved
# follows the rule of any action on a publication (publicadas_retirables()):
# one's own always; someone else's only with can_moderate_panorama.
# Who is resolving: the session's user (blank counts as missing), then its
# username; "" when neither -- revisiones_resolver() refuses it.
.obs_quien <- function(usuario) {
  for (v in list(usuario$user, usuario$username)) {
    v <- trimws(as.character(v %||% ""))[1]
    if (!is.na(v) && nzchar(v)) return(v)
  }
  ""
}

# The evidence a script is about to add, checked BEFORE anything is written
# (the note included): kinds the panel can show (the entity's rechaza_ext) and
# its caps per class, counting the live ones the note already has.
# preparados: adjdoc_preparar() results; existentes: documentos_de() or NULL.
# Returns the problems (character(0) = go ahead).
obs_evidencias_problemas <- function(preparados, existentes = NULL) {
  e <- adj_entidad("observacion")
  if (!length(preparados)) return(character())
  clase <- vapply(preparados, function(p) if (identical(p$clase, "tabla")) "tabla" else "archivo", "")
  ext <- vapply(preparados, function(p) as.character(p$ext %||% ""), "")
  out <- character()
  malas <- unique(ext[ext %in% e$rechaza_ext])
  if (length(malas)) out <- c(out, paste0("tipo no aceptado en una observación: ", paste(malas, collapse = ", ")))
  prev <- if (is.data.frame(existentes)) existentes$clase else character()
  for (k in c("archivo", "tabla")) {
    nuevas <- sum(clase == k); total <- nuevas + sum(prev == k); tope <- .adjdoc_tope(e, k)
    if (nuevas && total > tope)
      out <- c(out, sprintf("%s: serían %d con las que ya tiene; el tope es %d", k, total, tope))
  }
  out
}

obs_puede_resolver <- function(usuario, fila) {
  propia <- nzchar(usuario$user %||% "") && identical(tolower(trimws(fila$autor %||% "")), tolower(trimws(usuario$user)))
  propia || isTRUE(tryCatch(puede(usuario, "can_moderate_panorama"), error = function(e) FALSE))
}

# list(ok = TRUE, tabla) or list(ok = FALSE, error): never an empty table for
# a read that failed. No file yet = ok with no rows.
# To SHOW (like avisos_leer()): the normal read, preload and caches included.
# NULL is "no file yet" only when S3 says so; otherwise the read failed and the
# card says so -- never an empty list.
load_revisiones <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) return(list(ok = FALSE, error = "sin client_id"))
  tryCatch({
    x <- .s3_read_with(S3_KEYS$revisiones, client_id = client_id)
    if (is.null(x) && !identical(.s3_existe(S3_KEYS$revisiones, client_id), FALSE))
      stop("[S3] could not read ", S3_KEYS$revisiones, call. = FALSE)
    list(ok = TRUE, tabla = .normalize(x, .schema_revisiones))
  }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
}

revisiones_agregar <- function(client_id, titulo, detalle, fuente, para, autor, fecha) {
  stopifnot(nzchar(titulo %||% ""), nzchar(fuente %||% ""))
  fila <- tibble::tibble(id = uuid::UUIDgenerate(), fecha = as.Date(fecha), titulo = titulo, detalle = detalle %||% "",
                         fuente = fuente, para = para %||% "", estado = "abierta", autor = autor %||% "")
  modificar_tabla(S3_KEYS$revisiones, client_id, .schema_revisiones,
                  function(fresco) dplyr::bind_rows(fresco, fila),
                  evento = evento_sistema("revisiones", "observacion_agregar", titulo))
  invisible(fila$id)
}

revisiones_resolver <- function(client_id, id, quien = "sistema", ahora = Sys.time()) {
  quien <- trimws(as.character(quien %||% ""))[1]
  if (is.na(quien) || !nzchar(quien)) stop("revisiones: sin usuario para resolver", call. = FALSE)   # never saved as ""
  modificar_tabla(S3_KEYS$revisiones, client_id, .schema_revisiones, function(fresco) {
    i <- which(fresco$id == id)
    if (!length(i)) stop("revisiones: no existe la revisión ", id, call. = FALSE)
    fresco$estado[i] <- "resuelta"
    fresco$resuelta_por[i] <- quien            # who closed it and when: shown in the panel
    fresco$resuelta_en[i] <- as.POSIXct(ahora, tz = "UTC")
    fresco
  }, evento = list(usuario = quien, modulo = "revisiones", accion = "observacion_resolver", descripcion = id))
  invisible(TRUE)
}

# The open ones as feed rows (tipo_feed "obs"): new since the last visit or not.
obs_feed_filas <- function(datos, ultima_visita = NULL) {
  if (is.null(datos) || !isTRUE(datos$ok)) return(NULL)
  d <- datos$tabla[datos$tabla$estado %in% "abierta", , drop = FALSE]
  if (!nrow(d)) return(NULL)
  cuando <- as.POSIXct(paste(format(d$fecha), "12:00:00"), tz = "UTC")
  uv <- suppressWarnings(as.POSIXct(ultima_visita %||% NA, tz = "UTC"))
  data.frame(id = paste0("obs:", d$id), tipo_feed = "obs", titulo = d$titulo,
             cuerpo = vapply(d$para, function(x) if (nzchar(x %||% "")) tr("panorama.observaciones.para", para = x) else "", ""),   # one per note
             cuando = cuando, nuevo = if (is.na(uv)) TRUE else cuando > uv, contador = 1L,
             stringsAsFactors = FALSE)
}

# The card in column B: a summary; each note opens the same panel as the feed.
obs_tarjeta <- function(datos, ns, fecha_txt = function(d) format(d, "%d/%m/%Y")) {
  tarjeta <- function(...) shiny::div(class = "pan-tarjeta pan-observaciones pan-tono-ambar", ...)
  if (is.null(datos)) return(NULL)
  if (!isTRUE(datos$ok))
    return(tarjeta(shiny::div(class = "pan-etiqueta", tr("panorama.observaciones.titulo")),
                   shiny::div(class = "pan-meta", tr("panorama.observaciones.error_lectura"))))
  d <- datos$tabla[order(datos$tabla$fecha, decreasing = TRUE), , drop = FALSE]
  abiertas <- d[d$estado %in% "abierta", , drop = FALSE]
  resueltas <- d[d$estado %in% "resuelta", , drop = FALSE]
  renglon <- function(a) shiny::div(class = "pan-solicitud pan-observacion",
    shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "pan-solicitud-titulo pan-enlace",
      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("obs_abrir"),
                        htmltools::htmlEscape(a$id, attribute = TRUE)), a$titulo),
    shiny::div(class = "pan-meta", paste(c(if (nzchar(a$para %||% "")) tr("panorama.observaciones.para", para = a$para),
                                           if (!is.na(a$fecha)) fecha_txt(a$fecha)), collapse = " \u00b7 ")))
  tarjeta(
    shiny::div(class = "pan-etiqueta", tr_n("panorama.observaciones.titulo_n", nrow(abiertas))),
    if (!nrow(abiertas)) shiny::div(class = "pan-meta", tr("panorama.observaciones.ninguna")),
    lapply(seq_len(nrow(abiertas)), function(i) renglon(abiertas[i, ])),
    if (nrow(resueltas)) shiny::tags$details(class = "pan-observaciones-resueltas",
      shiny::tags$summary(class = "pan-meta", tr("panorama.observaciones.resueltas", n = as.character(nrow(resueltas)))),
      lapply(seq_len(nrow(resueltas)), function(i) renglon(resueltas[i, ]))))
}

# The detail panel (from the feed or the card).
# docs: documentos_de(cid, "observacion", id) -- a data frame, "error" when the
# list could not be read, NULL when not read. Each card opens the viewer
# (input obs_doc); there is no remove button: the app never changes them.
obs_evidencias <- function(docs, ns) {
  if (identical(docs, "error")) return(shiny::div(class = "pan-meta", tr("comun.adjuntos.error_leer_lista")))
  if (!is.data.frame(docs) || !nrow(docs)) return(shiny::div(class = "pan-meta", tr("panorama.observaciones.sin_evidencias")))
  shiny::div(class = "hdreq-ev-galeria pan-observacion-evidencias",
    lapply(seq_len(nrow(docs)), function(i) {
      r <- docs[i, ]
      nombre <- if (identical(r$clase, "tabla")) (if (!is.na(r$titulo)) r$titulo else tr("comun.adjuntos.tabla.sin_titulo")) else r$nombre
      shiny::div(class = "hdreq-ev-item",
        shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "hdreq-doc", title = tr("comun.visor.ver"),
          onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns("obs_doc"),
                            jsonlite::toJSON(r$id, auto_unbox = TRUE)),
          shiny::tags$span(class = "hdreq-ev-tipo", if (identical(r$clase, "tabla")) tr("comun.adjuntos.tabla.tipo") else toupper(r$ext)),
          shiny::tags$span(class = "hdreq-ev-nombre", nombre),
          shiny::tags$span(class = "hdreq-ev-tam", tr(paste0("comun.adjuntos.tipo_doc.", r$tipo_doc)))))
    }))
}

obs_panel <- function(a, ns, puede_resolver, fecha_txt = function(d) format(d, "%d/%m/%Y"), docs = NULL) {
  dato <- function(k, v) if (nzchar(v %||% "")) shiny::div(class = "pan-meta", shiny::strong(tr(k)), " ", v)
  abierta <- identical(a$estado, "abierta")
  shiny::modalDialog(title = a$titulo, easyClose = TRUE, size = "m",
    shiny::div(class = "hd-marca hd-panorama pan-observacion-panel",
      shiny::div(class = "pan-observacion-detalle", style = "white-space:pre-line;", a$detalle),
      dato("panorama.observaciones.campo.fuente", a$fuente),
      dato("panorama.observaciones.campo.para", a$para),
      dato("panorama.observaciones.campo.autor", a$autor),
      dato("panorama.observaciones.campo.fecha", if (!is.na(a$fecha)) fecha_txt(a$fecha) else ""),
      dato("panorama.observaciones.campo.estado", tr(paste0("panorama.observaciones.estado.", a$estado))),
      if (!abierta && nzchar(a$resuelta_por %||% "") && !is.na(a$resuelta_por %||% NA))
        dato("panorama.observaciones.campo.resuelta",
             paste(c(a$resuelta_por, if (length(a$resuelta_en) && !is.na(a$resuelta_en)) fecha_txt(a$resuelta_en)),
                   collapse = " \u00b7 ")),
      shiny::div(class = "pan-etiqueta", tr("panorama.observaciones.evidencias")),
      obs_evidencias(docs, ns),
      visor_documento_ui(ns("obs_visor"))),   # T153's viewer, in the panel
    footer = shiny::tagList(
      if (abierta && isTRUE(puede_resolver)) shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-boton",
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("obs_resolver"),
                          htmltools::htmlEscape(a$id, attribute = TRUE)), tr("panorama.observaciones.resolver")),
      shiny::modalButton(tr("panorama.observaciones.cerrar"))))
}

# ── Publicaciones con imágenes y tablas (Luis 2026-12-22) ─────────────────────
# pd: the session's pub_datos() -- list(ok, docs, cid, url) or NULL. A read that
# failed shows nothing extra (the aviso itself still shows; the server logs it).
.pan_pub_docs_de <- function(a, pd) {
  if (is.null(pd) || !isTRUE(pd$ok) || !nrow(pd$docs)) return(NULL)
  pid <- adj_publicacion_id(a$id, if ("clave" %in% names(a)) a$clave else NA_character_)
  if (is.na(pid)) return(NULL)
  d <- pd$docs[pd$docs$entidad_id %in% pid, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  attr(d, "pid") <- pid
  d
}
.pan_pub_abrir_js <- function(ns, pid)
  sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns("pub_abrir"), jsonlite::toJSON(pid, auto_unbox = TRUE))

# In a Destacado: its first image (tapping it opens the detail) and, when there
# is more than that image, "Ver adjuntos (N)".
.pan_pub_destacado <- function(a, pd, ns) {
  d <- .pan_pub_docs_de(a, pd); if (is.null(d)) return(NULL)
  img <- d[panorama_pub_es_imagen(d), , drop = FALSE]
  abrir <- .pan_pub_abrir_js(ns, attr(d, "pid"))
  shiny::div(class = "pan-pub",
    if (nrow(img)) shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "pan-pub-imagen", onclick = abrir,
      shiny::tags$img(src = pd$url(img$id[1]), loading = "lazy", alt = tr("panorama.pub.imagen_alt", titulo = a$titulo))),
    if (nrow(d) > 1L || !nrow(img)) shiny::tags$button(`data-hd-espera` = "no", type = "button",
      class = "pan-enlace pan-pub-ver", onclick = abrir,
      hd_icono("paperclip"), " ", tr("panorama.pub.ver_adjuntos", n = as.character(nrow(d)))))
}

# In the feed: the clip and the count, opening the detail.
.pan_pub_feed_boton <- function(a, pd, ns) {
  d <- .pan_pub_docs_de(a, pd); if (is.null(d)) return(NULL)
  shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "pan-pub-clip",
    `aria-label` = tr("panorama.pub.adjuntos_n", n = as.character(nrow(d)), titulo = a$titulo),
    onclick = .pan_pub_abrir_js(ns, attr(d, "pid")),
    hd_icono("paperclip"), shiny::span(class = "pan-pub-clip-n", nrow(d)))
}

# The detail of a publication: its text, its images at full width, and its
# tables and files as cards that open the viewer (a table shows there with
# the table engine). The first table opens by itself when there is no image.
pub_panel <- function(a, docs, url, ns, autor_txt = "") {
  fallo <- identical(docs, "error")
  if (!is.data.frame(docs)) docs <- data.frame(clase = character(), ext = character(), id = character())
  img <- docs[panorama_pub_es_imagen(docs), , drop = FALSE]
  otros <- docs[!panorama_pub_es_imagen(docs), , drop = FALSE]
  vista <- panorama_clase_vista(a)
  shiny::modalDialog(title = a$titulo, easyClose = TRUE, size = "l",
    shiny::div(class = "hd-marca hd-panorama pan-pub-panel",
      if (!is.na(vista)) shiny::div(class = paste0("pan-pub-tag pan-tono-",
                                                   switch(vista, urgente = "urgente", recordatorio = "ambar",
                                                          reconocimiento = "lila", solicitud = "lila", "salvia")),
        shiny::span(class = "pan-tag", tr(paste0("panorama.clase.", vista)))),
      if (nzchar(a$cuerpo %||% "")) shiny::div(class = "pan-pub-cuerpo", a$cuerpo),
      if (nzchar(autor_txt)) shiny::div(class = "pan-meta", autor_txt),
      if (fallo) shiny::div(class = "pan-meta", tr("comun.adjuntos.error_leer_lista")),
      if (nrow(docs)) shiny::div(class = "pan-etiqueta", tr("panorama.pub.detalle.adjuntos")),
      if (nrow(img)) shiny::div(class = "pan-pub-imagenes",
        lapply(seq_len(nrow(img)), function(i) shiny::tags$img(class = "pan-pub-imagen-grande", src = url(img$id[i]),
          loading = "lazy", alt = tr("panorama.pub.imagen_alt", titulo = a$titulo)))),
      if (nrow(otros)) shiny::div(class = "hdreq-ev-galeria pan-pub-docs",
        lapply(seq_len(nrow(otros)), function(i) {
          r <- otros[i, ]
          tabla <- identical(r$clase, "tabla")
          nombre <- if (tabla) (if (!is.na(r$titulo)) r$titulo else tr("comun.adjuntos.tabla.sin_titulo")) else r$nombre
          shiny::div(class = "hdreq-ev-item",
            shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "hdreq-doc", title = tr("comun.visor.ver"),
              onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns("pub_doc"),
                                jsonlite::toJSON(r$id, auto_unbox = TRUE)),
              shiny::tags$span(class = "hdreq-ev-tipo", if (tabla) tr("comun.adjuntos.tabla.tipo") else toupper(r$ext)),
              shiny::tags$span(class = "hdreq-ev-nombre", nombre)))
        })),
      visor_documento_ui(ns("pub_visor")),
      shiny::div(style = "display:none;", shiny::downloadLink(ns("pub_descargar"), ""))),
    footer = shiny::modalButton(tr("panorama.pub.detalle.cerrar")))
}

panoramaServer <- function(id, shared, activa = shiny::reactive(TRUE), ir_a = function(tab) NULL,
                           tz = shiny::reactive("America/Mexico_City")) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # The client's base currency (T39): first in every total, and the one
    # whose amounts carry no code.
    base_cli <- shiny::reactive(tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
                                  MONEDA_BASE_OMISION)
    cid <- shiny::reactive(tryCatch(shared$effective_client_id(), error = function(e) NULL))
    usr <- shiny::reactive(tryCatch(shared$usuario(), error = function(e) NULL))
    # T101: zona and hoy are .pan_estable(): the browser's zone arrives late
    # with the same value, and the 60 s clock re-runs hoy() with the same day.
    zona <- .pan_estable(shiny::reactive(tz() %||% "America/Mexico_City"))
    hoy  <- .pan_estable(shiny::reactive({ reloj(); as.Date(Sys.time(), tz = zona()) }))
    # PERF-MEM: not reactiveTimer() -- shiny 1.11 leaves it scheduled after the
    # session closes, holding the whole session until it fires again.
    reloj <- shiny::reactive({ shiny::invalidateLater(PANORAMA_REFRESCO_MS); Sys.time() })
    version <- shiny::reactiveVal(0L)

    # ── T95b2: requisitions waiting for this user (Pendiente) ─────────────────
    # requisiciones.rds is read ONLY when Panorama opens and when this process
    # writes requisitions (shared$req_version), never on the 60 s clock; and
    # not at all for a user who cannot provision. Provisions, confirmations and
    # liabilities are the session's own (the sync bus keeps them current).
    req_tabla <- shiny::reactive({
      if (!isTRUE(activa())) return(NULL)
      tryCatch(shared$req_version(), error = function(e) NULL)
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return(NULL)
      # T138: whoever provisions, approves or created one may have something waiting.
      if (!.pan_req_le_toca(u)) return(NULL)
      tryCatch(leer_tabla_para_escribir(REQ_KEYS$requisiciones, c, .schema_requisiciones), error = function(e) {
        message("[panorama] requisiciones no leídas: ", conditionMessage(e)); NULL })
    })
    # T138: the approval decisions and the client's switch, read with the
    # requisitions (same moments). A failed read hides the Pendiente of
    # requisitions instead of showing a stage that may be wrong.
    req_aprob <- shiny::reactive({
      if (is.null(req_tabla())) return(NULL)
      c <- cid()
      tryCatch(list(aprob = leer_tabla_para_escribir(REQ_KEYS$aprobaciones, c, .schema_req_aprobaciones),
                    cfg = .req_config(c)), error = function(e) {
        message("[panorama] aprobaciones no leídas: ", conditionMessage(e)); "error" })
    })
    req_pendientes <- shiny::reactive({
      reqs <- req_tabla(); u <- usr(); c <- cid()
      if (is.null(reqs) || !nrow(reqs) || is.null(u)) return(NULL)
      ap <- req_aprob()
      if (identical(ap, "error")) return(NULL)
      tryCatch({
        pend <- requisiciones_pendientes_de(
          reqs, shared$pasivos_provisions_db(), shared$bancos_confirmados(), u,
          liabs = tryCatch(shared$pasivos_liabilities_db(), error = function(e) NULL),
          aprob = ap$aprob, cfg = ap$cfg)
        avisos_visibles(c, u, df = requisiciones_pendientes_avisos(pend, aprob = ap$aprob,
                                                                   dias = ajustes_pan()$recordar_dias))
      }, error = function(e) { message("[panorama] requisiciones pendientes: ", conditionMessage(e)); NULL })
    })

    # ── Avisos (S3 only while the tab is open) ────────────────────────────────
    visibles <- shiny::reactive({
      if (!isTRUE(activa())) return(NULL)
      reloj(); version()
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return(NULL)
      v <- tryCatch(avisos_visibles(c, u, propios = TRUE), error = function(e) {   # T91a: and what they published
        message("[panorama] avisos_visibles falló: ", conditionMessage(e)); NULL
      })
      # T80b: the weekly email not gone out, computed on read (R/avisos_correo_vigia.R).
      staff <- isTRUE(tryCatch(shared$current_user_info()$is_staff, error = function(e) FALSE))
      vig <- tryCatch(avisos_visibles(c, u, df = correo_vigia_avisos(c, u, staff = staff)), error = function(e) NULL)
      if (!is.null(v) && !is.null(vig) && nrow(vig)) v <- dplyr::bind_rows(vig, v)
      # T138 F3: the Notificaciones queue running late (staff and the TI tier
      # only; nobody else reads S3 for it), R/notificaciones.R.
      nv <- tryCatch(avisos_visibles(c, u, df = notif_vigia_avisos(c, u)), error = function(e) NULL)
      if (!is.null(v) && !is.null(nv) && nrow(nv)) v <- dplyr::bind_rows(nv, v)
      rp <- req_pendientes()   # T95b2: cached; the clock re-runs this without reading requisiciones.rds
      if (!is.null(v) && !is.null(rp) && nrow(rp)) v <- dplyr::bind_rows(rp, v)
      # Correo del usuario (3): «Registra tu correo» for this user only, at
      # home (never while visiting a client); the count of waiting e-mails is
      # read only while it shows.
      mc <- tryCatch(shared$mi_correo(), error = function(e) NULL)
      de_visita <- !is.null(tryCatch(shared$jump_client_id(), error = function(e) NULL))
      if (!is.null(v) && !de_visita && isTRUE(mc$leido) && is.na(mc$correo %||% NA)) {
        n <- tryCatch(correos_pendientes_cuantos(c, u$user), error = function(e) NA_integer_)
        ca <- tryCatch(avisos_visibles(c, u, df = panorama_correo_aviso(u, mc, n)), error = function(e) NULL)
        if (!is.null(ca) && nrow(ca)) v <- dplyr::bind_rows(ca, v)
      }
      v
    })

    # Last visit: read once per session, the first time the tab opens, and
    # moved to now at that point. "New" in this session = since that visit.
    # Staff inside a client never write into the client's preferences.
    visita <- shiny::reactiveVal(NULL)
    visita_leida <- FALSE
    shiny::observe({
      if (!isTRUE(activa()) || visita_leida) return()
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u) || !nzchar(u$user %||% "")) return()
      visita_leida <<- TRUE
      # The previous visit is read FIRST: it is what "new since your last
      # visit" means in this session. Only then is the new one written --
      # after the first screen is drawn (T88-3: the write is off the sign-in
      # path), with the time of this visit, taken now.
      p <- tryCatch(prefs_leer(c, u$user), error = function(e) NULL)
      visita(p$ultima_visita)
      info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
      if (!isTRUE(info$is_staff)) {
        ahora_visita <- format(Sys.time(), tz = "UTC", usetz = TRUE)
        escrita <- FALSE
        cancelar_respaldo <- NULL
        escribir <- function() {
          if (escrita) return(invisible(NULL))
          escrita <<- TRUE
          # PERF-MEM: the fallback timer goes as soon as the visit is written --
          # a pending later() holds this session (closed or not) until it fires.
          if (is.function(cancelar_respaldo)) cancelar_respaldo()
          tryCatch(prefs_guardar(c, u$user, list(ultima_visita = ahora_visita)),
                   error = function(e) message("[panorama] prefs_guardar falló: ", conditionMessage(e)))
        }
        # AWS1b: once the sign-in's data is in (Phase 2 at 100%, app.R's
        # carga_lista), off its path -- the write's HEAD + GET + PUT no longer
        # wait in line with the loading. A load that never finishes still gets
        # the visit, after a while; a session closed before that gets it at
        # its close (no timer outlives the session). What this session shows
        # does not move: visita() above already holds the previous visit.
        lista <- shared$carga_lista
        if (is.function(lista)) {
          shiny::observeEvent(if (isTRUE(lista())) TRUE else NULL,
                              later::later(escribir, 0), once = TRUE)
          cancelar_respaldo <- later::later(escribir, getOption("hopdesk.visita_respaldo_seg", 60))
          session$onSessionEnded(escribir)
        } else {
          session$onFlushed(escribir, once = TRUE)   # without the flag (fixtures): after the first screen, as T88-3
        }
      }
    })

    feed <- shiny::reactive({
      v <- visibles(); if (is.null(v)) return(panorama_feed(NULL))
      # T68: the activity this reader takes, by their preference (after the
      # permission avisos_visibles() already applied).
      fl <- ad_filtro()
      if (!is.null(fl)) v <- avisos_de_filtrar_feed(v, fl$pref, fl$cod)
      panorama_feed(v, visita(), usuario = usr()$user, nivel = usr()$tier)   # T91b: the tier, for an edit that added it
    })
    # T95b: "Lo que ha pasado" in three blocks. Staff inside a client never
    # write the client's view: their discards live only in this session.
    desc_sesion <- shiny::reactiveVal(character())
    soy_staff <- function() isTRUE(tryCatch(shared$current_user_info()$is_staff, error = function(e) FALSE))
    # The client's Panorama settings (Empresas › Configuración del grupo):
    # every how many days a requisition is recalled, and the size of «Antes».
    ajustes_pan <- shiny::reactive(panorama_ajustes(tryCatch(shared$group_config(), error = function(e) NULL)))
    bloques <- shiny::reactive({
      u <- usr()
      panorama_bloques(feed(), u$user %||% "", visita(), Sys.time(), desc_sesion(),
                       antes_max = ajustes_pan()$antes_max)
    })
    mis_sol <- shiny::reactive({
      v <- visibles(); u <- usr()
      if (is.null(v) || is.null(u)) return(NULL)
      panorama_mis_solicitudes(v, u$user)
    })
    pedidas <- shiny::reactive(panorama_solicitudes_pedidas(visibles()))   # T91a "Que pedí"

    # ── Publicaciones con imágenes y tablas (Luis 2026-12-22) ─────────────────
    # One read of the attachments table per refresh, and only when the
    # session sees a publication. Images go by this session's own URLs
    # (panorama_pub_imagenes(): the client and the visibility checked again
    # at every request, the path unguessable).
    pub_datos_r <- shiny::reactive({
      v <- visibles(); c <- cid()
      if (is.null(c) || !panorama_pub_hay(v)) return(NULL)
      r <- panorama_pub_docs_leer(c)
      if (!isTRUE(r$ok)) { message("[panorama] adjuntos de publicaciones no leídos: ", r$error); return(list(ok = FALSE)) }
      list(ok = TRUE, docs = panorama_pub_docs(r$tabla, v), cid = c)
    })
    pub_img <- panorama_pub_imagenes(
      registrar = function(nombre, datos, filtro) session$registerDataObj(nombre, datos, filtro),
      cliente_actual = function() shiny::isolate(cid()),
      permitidos = function() { p <- shiny::isolate(pub_datos_r()); if (isTRUE(p$ok)) p$docs$id else character() })
    pub_datos <- shiny::reactive({
      p <- pub_datos_r(); if (!isTRUE(p$ok)) return(p)
      c <- p$cid; p$url <- function(doc_id) pub_img$url(c, doc_id); p
    })
    pub_abierta <- shiny::reactiveVal(NULL)
    pub_descarga <- shiny::reactiveVal(NULL)
    pub_vis_srv <- NULL
    pub_vis <- function() {
      if (is.null(pub_vis_srv)) pub_vis_srv <<- visor_documento_server("pub_visor", descargar = function(b) {
        pub_descarga(b); session$sendCustomMessage("hdreq_descargar", list(id = ns("pub_descargar")))
      })
      pub_vis_srv
    }
    output$pub_descargar <- shiny::downloadHandler(
      filename = function() {
        b <- pub_descarga()
        n <- sub("\\.[A-Za-z0-9]+$", "", b$nombre %||% "documento")
        paste0(gsub("[^[:alnum:] ._-]", "_", n), ".", b$ext %||% "bin")
      },
      content = function(file) writeBin(pub_descarga()$bytes, file),
      contentType = NULL)
    shiny::outputOptions(output, "pub_descargar", suspendWhenHidden = FALSE)
    pub_abrir_doc <- function(doc_id) {
      p <- pub_datos(); pid <- pub_abierta()
      if (!isTRUE(p$ok) || is.null(pid)) return()
      fila <- p$docs[p$docs$id %in% doc_id & p$docs$entidad_id %in% pid, , drop = FALSE]   # the id comes from the browser
      if (!nrow(fila)) return()
      c <- p$cid
      if (identical(fila$clase[1], "tabla")) {
        pub_vis()$abrir(paste0("t_", doc_id), function() {
          b <- documento_bytes(c, doc_id)
          txt <- rawToChar(b$bytes); Encoding(txt) <- "UTF-8"
          b$clase <- "tabla"; b$celdas <- .adjdoc_csv_leer(txt); b$encabezado <- isTRUE(fila$encabezado[1])
          b
        })
      } else pub_vis()$abrir(doc_id, function() documento_bytes(c, doc_id))
    }
    shiny::observeEvent(input$pub_abrir, {
      pid <- as.character(input$pub_abrir %||% "")[1]
      v <- visibles(); p <- pub_datos()
      ids <- if (is.null(v) || !nrow(v)) character() else adj_publicacion_id(v$id, v$clave)
      if (is.na(pid) || !pid %in% ids) {   # checked on the server: only what this session sees
        shiny::showNotification(tr("panorama.pub.detalle.no_visible"), type = "warning", duration = 5)
        return()
      }
      a <- v[which(ids %in% pid)[1], , drop = FALSE]
      # The full text always opens; its documents when they could be read.
      docs <- if (isTRUE(p$ok)) p$docs[p$docs$entidad_id %in% pid, , drop = FALSE] else "error"
      pub_abierta(pid)
      autor <- tr("panorama.destacados.autor", autor = a$creado_por %||% "", cuando = panorama_cuando(a$creado, tz = zona()))
      shiny::showModal(pub_panel(a, docs, p$url, ns, autor_txt = autor))
      if (is.data.frame(docs)) {
        tablas <- docs[docs$clase %in% "tabla", , drop = FALSE]
        if (nrow(tablas) && !any(panorama_pub_es_imagen(docs))) pub_abrir_doc(tablas$id[1])
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$pub_doc, pub_abrir_doc(as.character(input$pub_doc)[1]), ignoreInit = TRUE)

    # ── Data already in the session ───────────────────────────────────────────
    pagos  <- shiny::reactive(panorama_pagos_hoy(tryCatch(shared$pagar_hoy_db(), error = function(e) NULL), hoy(),
                                                 base = base_cli()))
    pagos  <- .pan_estable(pagos)   # T101 (on its own line: test_t60_agenda_panorama reads the one above)
    tier_ef <- shiny::reactive(tryCatch(shared$tier_efectivo(), error = function(e) NULL))
    ver_cxc <- shiny::reactive(nivel_ve_libro(tier_ef(), "AR"))
    ver_cxp <- shiny::reactive(nivel_ve_libro(tier_ef(), "AP"))   # T89
    # T89: the ledger's rows as the Calendar counts them (IC and confirmed
    # out, panorama_filas_vigentes()); NULL when the ledger cannot be read.
    vigentes <- function(ledger) {
      f <- shared[[paste0("df_combined_", ledger)]]
      tryCatch(panorama_filas_vigentes(if (is.function(f)) f() else NULL, ledger, shared),
               error = function(e) { message("[panorama] filas ", ledger, ": ", conditionMessage(e)); NULL })
    }
    # T101: df_combined_AR/AP re-run with the same rows after the 100 %.
    filas_ar <- .pan_estable(shiny::reactive(if (ver_cxc()) vigentes("AR") else NULL))
    filas_ap <- .pan_estable(shiny::reactive(if (ver_cxp()) vigentes("AP") else NULL))
    cobros <- shiny::reactive({
      if (!ver_cxc()) return(NULL)
      panorama_cobros_hoy(filas_ar(), hoy(), base = base_cli())
    })
    cobros_atrasados <- shiny::reactive({
      if (!ver_cxc()) return(NULL)
      panorama_cobros_atrasados(filas_ar(), hoy(), base = base_cli())
    })
    # T89: "Por pagar hoy", the ERP's supplier invoices due today (the twin of
    # Por cobrar hoy; the Agenda's is "Programado para pagar hoy").
    por_pagar <- shiny::reactive({
      if (!ver_cxp()) return(NULL)
      panorama_cobros_hoy(filas_ap(), hoy(), base = base_cli())
    })
    por_pagar_atrasados <- shiny::reactive({
      if (!ver_cxp()) return(NULL)
      panorama_cobros_atrasados(filas_ap(), hoy(), base = base_cli())
    })
    pasivos <- .pan_estable(shiny::reactive(panorama_pasivos_pronto(
      tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL), hoy(), base = base_cli())))   # T101
    # T151b: only the ledgers this user sees count; one stale ledger is
    # named, the neblina needs all of them stale.
    sap <- .pan_estable(shiny::reactive({ reloj(); panorama_sap_estado(tryCatch(shared$sap_snapshot_info(), error = function(e) NULL),
                                                          tz = zona(), libros = c(if (ver_cxc()) "AR", if (ver_cxp()) "AP")) }))   # T101

    # ── Encabezado ────────────────────────────────────────────────────────────
    output$encabezado <- shiny::renderUI({
      u <- usr(); info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
      nombre <- strsplit(trimws(info$name %||% u$user %||% ""), "\\s+")[[1]][1] %||% ""
      ahora <- Sys.time(); reloj()
      s <- sap()
      # Always on screen, with or without neblina (T46).
      linea_sap <- panorama_sap_linea(s, zona())   # T151b: per ledger when they differ
      n_nuevos <- sum(feed()$nuevo)
      # T91b: for everyone -- "Publicar" with the permission, "Mis
      # publicaciones" without it (one's notes and earlier posts).
      boton_publicar <- shiny::tags$button(`data-hd-espera` = "auto",
        type = "button", class = "pan-boton",
        onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("abrir_publicar")),
        shiny::icon(if (puede_pub()) "pen-to-square" else "list"), " ",
        tr(if (puede_pub()) "panorama.publicar.abrir" else "panorama.publicar.publicadas"))
      shiny::div(class = "pan-encabezado",
        shiny::div(
          shiny::div(class = "pan-kicker", tr("panorama.kicker", fecha = panorama_fecha_larga(hoy()))),
          shiny::h1(class = "pan-saludo",
                    tr(panorama_saludo(format(ahora, "%H", tz = zona()))), shiny::tags$br(),
                    shiny::tags$em(nombre)),
          shiny::div(class = "pan-sap-linea",
            shiny::tags$span(class = paste("pan-punto", if (isTRUE(s$viejo) || length(s$viejos)) "pan-punto--viejo")),
            linea_sap)),
        shiny::div(class = "pan-encabezado-acciones",
          boton_publicar,
          shiny::tags$button(
            type = "button", class = "pan-campana", id = ns("campana"),
            `aria-label` = tr("panorama.campana.ayuda", n = as.character(n_nuevos)),
            onclick = sprintf("hdPanorama.irA('%s')", ns("feed_ancla")),
            shiny::icon("bell"),
            if (n_nuevos > 0) shiny::tags$span(class = "pan-campana-n", n_nuevos))))
    })

    # ── Publicar (B2) ─────────────────────────────────────────────────────────
    puede_pub <- shiny::reactive(isTRUE(tryCatch(puede(usr(), "can_publish_panorama"), error = function(e) FALSE)))
    modo <- shiny::reactiveVal("inicio")
    # T91b: open for everyone; only its "Nueva" needs can_publish_panorama
    # (panoramaPublicarServer hides it, and publishing checks it again).
    shiny::observeEvent(input$abrir_publicar, modo("publicar"), ignoreInit = TRUE)
    shiny::observe({
      m <- modo()
      shinyjs::toggle("vista_publicar", condition = identical(m, "publicar"))
      shinyjs::toggle("vista_historial", condition = identical(m, "historial"))
      shinyjs::toggle("vista_inicio", condition = identical(m, "inicio"))
    })
    # T95c: "Todo el historial", mounted lazily the first time it is opened.
    hist_montado <- FALSE
    shiny::observeEvent(input$abrir_historial, {
      if (!hist_montado) {
        hist_montado <<- TRUE
        output$historial_ui <- shiny::renderUI(panoramaHistorialUI(ns("hist")))
        panoramaHistorialServer("hist", shared,
          abierta     = shiny::reactive(isTRUE(activa()) && identical(modo(), "historial")),
          al_volver   = function() modo("inicio"),
          desc_sesion = desc_sesion, soy_staff = soy_staff, visita = visita,
          al_cambiar  = function() version(version() + 1L),
          tz          = zona)
      }
      modo("historial")
    }, ignoreInit = TRUE)
    panoramaPublicarServer("pub", shared,
      abierta     = shiny::reactive(isTRUE(activa()) && identical(modo(), "publicar")),
      al_volver   = function() modo("inicio"),
      al_publicar = function() version(version() + 1L),
      tz          = zona)

    output$sap_franja <- shiny::renderUI({
      s <- sap()
      if (!isTRUE(s$cargado)) return(NULL)
      # T151b: one stale ledger (not all) gets the strip too, by its name.
      libros_viejos <- panorama_sap_libros_viejos(s, zona())
      if (!isTRUE(s$viejo) && !length(libros_viejos)) return(NULL)
      texto <- if (isTRUE(s$viejo))
        list(shiny::tags$strong(tr("panorama.sap.viejo_titulo")), " ",
             tr("panorama.sap.viejo_texto", n = as.character(SAP_DIAS_VIEJO)))
      else list(shiny::tags$strong(paste(vapply(libros_viejos, function(r) do.call(tr, c(list(r$clave), r$params)),
                                                character(1)), collapse = " \u00b7 ")), " ",
                tr("panorama.sap.libro_viejo_texto", n = as.character(SAP_DIAS_VIEJO)))
      shiny::div(class = "pan-franja", role = "status",
        do.call(shiny::div, texto),
        shiny::tags$button(type = "button", class = "pan-boton pan-boton--claro",
                           onclick = "hdPanorama.refrescarSap()", tr("panorama.sap.refrescar")))
    })

    # ── Clima de hoy ──────────────────────────────────────────────────────────
    output$clima <- shiny::renderUI({
      b <- bloques(); f <- dplyr::bind_rows(b$pendiente, b$nuevo)   # T95b: what is seen does not count
      # ...except a live Urgente (Luis 2026-12-22): it clouds the Clima while it
      # lasts, seen or not, until it expires or the person takes it off their view
      # (descartados never reach «Antes»). Before, it went to «Antes» on the
      # first render and the Clima said «Despejado» with an Urgente on screen.
      # Only a PUBLISHED Urgente: an urgent solicitud stays a solicitud (T91a).
      urg_pub <- function(d) d$tipo %in% "publicado" & panorama_clase_vista(d) %in% "urgente"
      if (NROW(b$antes)) f <- dplyr::bind_rows(f, b$antes[urg_pub(b$antes), , drop = FALSE])
      ms <- mis_sol(); p <- pagos()
      # T91a: what the user published is shown, never counted as theirs to attend
      # -- except an Urgente (Luis 2026-12-22): it clouds its author's Clima too.
      if ("propia" %in% names(f)) f <- f[!(f$propia %in% TRUE) | urg_pub(f), , drop = FALSE]
      cl <- panorama_clima(f, n_solicitudes = if (is.null(ms)) 0L else nrow(ms),
                           n_pagos_hoy = sum(p$n), sap = sap(), tz = zona())
      icono <- switch(cl$clima, despejado = "sun", medio = "cloud-sun", nublado = "cloud", neblina = "smog")
      # Each thing by its name, never one "pendientes" adding payments and
      # solicitudes (T46b, E2).
      n_sol <- if (is.null(ms)) 0L else nrow(ms)
      # T138: the requisitions waiting for this user's approval, from the same Pendiente.
      rp <- req_pendientes()
      n_apr <- if (is.null(rp) || !nrow(rp)) 0L else sum(grepl("[|]por_aprobar$", rp$clave))
      partes <- c(if (sum(p$n) > 0) tr_n("panorama.clima.cuenta.pagos", sum(p$n)),
                  if (n_sol > 0) tr_n("panorama.clima.cuenta.solicitudes", n_sol),
                  if (n_apr > 0) tr_n("panorama.clima.cuenta.por_aprobar", n_apr))
      urgentes <- if (cl$urgentes > 0) tr_n("panorama.clima.cuenta.urgentes", cl$urgentes)
                  else tr("panorama.clima.cuenta.ninguno_urgente")
      cuenta <- if (cl$clima == "neblina") tr("panorama.clima.cuenta_sap") else
        if (!length(partes)) tr("panorama.clima.cuenta.nada", urgentes = urgentes) else
          tr("panorama.clima.cuenta.texto", urgentes = urgentes,
             que = paste(partes, collapse = paste0(" ", tr("panorama.y"), " ")))
      shiny::div(class = paste0("pan-tarjeta pan-clima pan-clima--", cl$clima),
        shiny::div(class = "pan-etiqueta", tr("panorama.clima.titulo")),
        shiny::div(class = "pan-explica pan-explica--clima", tr("panorama.clima.explica")),
        # T158: the row is the trigger of "why": hover, focus or a tap shows
        # the sentence (www/panorama.js); it is always in the page, hidden,
        # and aria-describedby reads it to a screen reader without opening it.
        shiny::tags$button(id = ns("clima_porque_btn"), type = "button", class = "pan-clima-fila pan-clima-porque",
          `aria-describedby` = ns("clima_porque"), `data-hd-espera` = "no",
          shiny::span(class = "pan-clima-icono", `aria-hidden` = "true", shiny::icon(icono)),
          shiny::span(class = "pan-clima-textos",
            shiny::span(class = "pan-clima-nombre",
              shiny::span(class = "pan-clima-nombre-texto", tr(paste0("panorama.clima.", cl$clima))),
              shiny::span(class = "pan-clima-info", `aria-hidden` = "true", shiny::icon("circle-info"))),
            shiny::span(class = "pan-clima-cuenta", cuenta))),
        shiny::div(id = ns("clima_porque"), class = "pan-clima-globo", role = "tooltip", hidden = NA,
          paste(panorama_clima_porque(cl), collapse = " ")),
        shiny::p(class = "pan-clima-linea", tr(paste0("panorama.clima.linea.", cl$clima))),
        # The reason that sets the clima goes first, marked (T158).
        shiny::tags$ul(class = "pan-clima-razones",
          lapply(cl$razones, function(r) shiny::tags$li(
            class = if (isTRUE(r$manda)) "pan-clima-razon--manda",
            if (isTRUE(r$manda)) shiny::span(class = "visually-hidden", paste0(tr("panorama.clima.porque.manda_sr"), " ")),
            do.call(tr, c(list(r$clave), r$params))))))
    })

    # ── Destacados ────────────────────────────────────────────────────────────
    output$destacados <- shiny::renderUI({
      v <- visibles(); d <- if (is.null(v)) NULL else panorama_destacados(v)
      pd <- pub_datos()
      if (is.null(d) || !nrow(d)) {
        return(shiny::div(class = "pan-tarjeta pan-destacado pan-tono-salvia pan-destacado--vacio",
          shiny::div(class = "pan-etiqueta", tr("panorama.destacados.titulo_vacio")),
          shiny::h2(class = "pan-destacado-titulo", tr("panorama.destacados.vacio_titulo")),
          shiny::p(tr("panorama.destacados.vacio_texto"))))
      }
      n <- nrow(d)
      shiny::div(class = "pan-carrusel", `data-total` = n,
        lapply(seq_len(n), function(i) {
          a <- d[i, ]
          editado <- isTRUE(panorama_editado(a, usr()$tier))   # T91b
          vista <- panorama_clase_vista(a)   # an Urgente looks urgent, to its author too
          tono <- switch(vista, urgente = "urgente", recordatorio = "ambar", reconocimiento = "lila", "salvia")
          shiny::tags$article(
            class = paste("pan-tarjeta pan-destacado", paste0("pan-tono-", tono), if (i == 1) "activa"),
            `aria-roledescription` = "slide",
            `aria-label` = tr("panorama.destacados.n_de", i = as.character(i), n = as.character(n)),
            shiny::div(class = "pan-destacado-cabeza",
              shiny::span(class = "pan-tag", tr(paste0("panorama.clase.", vista))),
              shiny::span(class = "pan-etiqueta", tr("panorama.destacados.contador", i = as.character(i), n = as.character(n)))),
            shiny::h2(class = "pan-destacado-titulo", a$titulo),
            if (nzchar(a$cuerpo %||% "")) shiny::p(class = "pan-destacado-cuerpo", a$cuerpo),
            .pan_pub_destacado(a, pd, ns),
            shiny::div(class = "pan-destacado-pie",
              shiny::span(class = "pan-autor",
                tr("panorama.destacados.autor", autor = a$creado_por %||% "",
                   cuando = panorama_cuando(a$creado, tz = zona())),
                if (editado) paste0(" · ", .pan_marca_editado(a$editado_en, zona()))),
              if (!is.na(a$enlace) && nzchar(a$enlace))
                shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-boton",
                  onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                                    ns("ir"), htmltools::htmlEscape(a$enlace, attribute = TRUE)),
                  tr("panorama.abrir"))))
        }),
        if (n > 1) shiny::div(class = "pan-puntos",
          lapply(seq_len(n), function(i) shiny::tags$button(
            type = "button", class = paste("pan-punto-nav", if (i == 1) "activo"), `data-i` = i - 1L,
            `aria-label` = tr("panorama.destacados.ver", i = as.character(i))))))
    })

    # ── Hoy ───────────────────────────────────────────────────────────────────
    output$hoy <- shiny::renderUI({
      # The weekly emails' words (semana.tarjeta.*, T45) where the measure is
      # the same; another measure, another word (T46b): the Agenda's payments
      # are "Programado para pagar hoy", not the ledger's "Por pagar".
      # T89 order: the ERP's pair (Por cobrar hoy, Por pagar hoy: "vencen
      # hoy"), then what the team already scheduled (the Agenda), then what
      # is coming (Pasivos). A tier that does not see a ledger does not get
      # its card (nivel_ve_libro()).
      pp <- pasivos()
      excluye <- function(atras) {
        if (is.null(atras) || !nrow(atras) || !any(atras$total > 0)) return(NULL)
        a <- atras[atras$total > 0, , drop = FALSE]
        paste(tr("semana.tarjeta.por_cobrar.excluye",
                 monto = paste(monto_moneda(a$total, a$moneda), collapse = " · ")),
              "·", tr("semana.tarjeta.por_cobrar.excluye_ver", destino = tr("panorama.destino.ven")))
      }
      tarjetas <- list(
        if (ver_cxc()) .pan_tarjeta_hoy(tr("panorama.hoy.por_cobrar"), cobros(),
          tr_n("semana.tarjeta.por_cobrar.n", sum(cobros()$n)), "CAL_AR", ns, base = base_cli(),
          explica = tr("semana.tarjeta.por_cobrar.explica", rango = tr("panorama.hoy.rango")),
          extra = excluye(cobros_atrasados())),
        if (ver_cxp()) .pan_tarjeta_hoy(tr("panorama.hoy.por_pagar"), por_pagar(),
          tr_n("semana.tarjeta.por_cobrar.n", sum(por_pagar()$n)), "CAL_AP", ns, base = base_cli(),
          explica = tr("panorama.hoy.por_pagar_explica", rango = tr("panorama.hoy.rango")),
          extra = excluye(por_pagar_atrasados())),
        .pan_tarjeta_hoy(tr("panorama.hoy.programado"), pagos(),
          tr_n("semana.tarjeta.por_pagar.n", sum(pagos()$n)), "PH", ns, base = base_cli(),
          explica = tr("panorama.hoy.programado_explica"),
          extra = .pan_desglose_texto(panorama_pagos_desglose(
            tryCatch(shared$pagar_hoy_db(), error = function(e) NULL), hoy(), base = base_cli()))),
        .pan_tarjeta_hoy(tr("panorama.hoy.pasivos_titulo", n = as.character(PANORAMA_DIAS_PASIVOS)), pp$totales,
          if (nrow(pp$totales))
            tr_n("panorama.hoy.pasivos_n", sum(pp$totales$n), fecha = .pan_fecha_corta(pp$primera, zona()))
          else tr("panorama.hoy.pasivos_ninguno"), "PSV", ns, base = base_cli(),
          explica = tr("panorama.hoy.pasivos_explica", fecha = .pan_fecha_corta(hoy() + PANORAMA_DIAS_PASIVOS, zona()))))
      shiny::div(class = "pan-hoy", Filter(Negate(is.null), tarjetas))
    })

    # ── Mis solicitudes ───────────────────────────────────────────────────────
    # T91a: two parts, "Para mí" (asked of me: with Hecho) and "Que pedí" (what
    # I asked others: who to, and how many already marked it done; no Hecho,
    # that is the recipient's). Each part only when it has something; the
    # card only when either has.
    # T155 (ADENDA 2): Observaciones -- one more feed publication, the active
    # client's only (cid()): staff inside a client sees that client's.
    rev_tick <- shiny::reactiveVal(0L)
    rev_datos <- shiny::reactive({
      rev_tick()
      c <- cid(); if (is.null(c) || !nzchar(c)) return(NULL)
      load_revisiones(c)
    })
    output$revisiones <- shiny::renderUI({
      obs_tarjeta(rev_datos(), ns = ns, fecha_txt = function(d) .pan_fecha_corta(d, zona()))
    })
    # The open panel: whose note, and its documents (read when it opens,
    # never at startup). The viewer opens only a document of THAT list, of a
    # note of the active client.
    # The viewer's server starts the first time a note is opened, not with
    # the Panorama: no cost at startup, and pieces-loaded fixtures that never
    # open one need no R/visor_documentos.R.
    obs_vis_srv <- NULL
    obs_vis <- function() { if (is.null(obs_vis_srv)) obs_vis_srv <<- visor_documento_server("obs_visor"); obs_vis_srv }
    obs_abierta <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$obs_abrir, {
      d <- rev_datos(); id <- sub("^obs:", "", input$obs_abrir %||% "")
      if (is.null(d) || !isTRUE(d$ok) || !id %in% d$tabla$id) return()   # the active client's only
      fila <- d$tabla[d$tabla$id == id, ][1, ]
      c <- cid()
      docs <- tryCatch(documentos_de(c, "observacion", id),
                       error = function(e) { message("[observaciones] evidencias ", c, ": ", conditionMessage(e)); "error" })
      obs_abierta(list(cid = c, id = id, docs = docs))
      obs_vis()$cerrar()
      shiny::showModal(obs_panel(fila, ns = ns, puede_resolver = obs_puede_resolver(usr(), fila),
                                 fecha_txt = function(x) .pan_fecha_corta(x, zona()), docs = docs))
    })
    shiny::observeEvent(input$obs_doc, {
      a <- obs_abierta(); c <- cid(); doc_id <- as.character(input$obs_doc)[1]
      if (is.null(a) || is.null(c) || !identical(a$cid, c) || !is.data.frame(a$docs)) return()
      d <- rev_datos(); if (is.null(d) || !isTRUE(d$ok) || !a$id %in% d$tabla$id) return()
      fila <- a$docs[a$docs$id %in% doc_id, , drop = FALSE]
      if (!nrow(fila)) return()                                   # only a document of the open note
      if (identical(fila$clase[1], "tabla")) {
        obs_vis()$abrir(paste0("t_", doc_id), function() {
          b <- documento_bytes(c, doc_id)
          txt <- rawToChar(b$bytes); Encoding(txt) <- "UTF-8"
          b$clase <- "tabla"; b$celdas <- .adjdoc_csv_leer(txt); b$encabezado <- isTRUE(fila$encabezado[1])
          b
        }, descargable = FALSE)
      } else obs_vis()$abrir(doc_id, function() documento_bytes(c, doc_id), descargable = FALSE)
    })
    shiny::observeEvent(input$obs_resolver, {
      c <- cid(); id <- input$obs_resolver; d <- rev_datos()
      if (is.null(c) || !is.character(id) || !nzchar(id) || is.null(d) || !isTRUE(d$ok) || !id %in% d$tabla$id) return()
      if (!obs_puede_resolver(usr(), d$tabla[d$tabla$id == id, ][1, ])) return()   # the server decides, never the page
      ok <- tryCatch({ revisiones_resolver(c, id, quien = .obs_quien(usr())); TRUE },
                     error = function(e) { message("[observaciones] resolver ", c, ": ", conditionMessage(e)); FALSE })
      shiny::removeModal()
      shiny::showNotification(tr(if (ok) "panorama.observaciones.resuelta_ok" else "panorama.observaciones.resuelta_error"),
                              type = if (ok) "message" else "error")
      rev_tick(rev_tick() + 1L)
    })

    output$solicitudes <- shiny::renderUI({
      s <- NULL; q <- pedidas()   # T95b: "Para mí" is the Pendiente block now (with its Hecho)
      hay_s <- !is.null(s) && nrow(s) > 0L; hay_q <- !is.null(q) && nrow(q) > 0L
      if (!hay_s && !hay_q) return(NULL)
      shiny::div(class = "pan-tarjeta pan-solicitudes pan-tono-lila",
        shiny::div(class = "pan-etiqueta", tr("panorama.solicitudes.titulo")),
        if (hay_s) shiny::div(class = "pan-solicitudes-parte", tr("panorama.solicitudes.para_mi")),
        if (hay_s) lapply(seq_len(min(nrow(s), 3L)), function(i) {
          a <- s[i, ]
          shiny::div(class = "pan-solicitud",
            shiny::div(
              shiny::div(class = "pan-solicitud-titulo", a$titulo),
              shiny::div(class = "pan-meta",
                if (!is.na(a$vence)) tr("panorama.solicitudes.de_vence", autor = a$creado_por %||% "",
                                        fecha = .pan_fecha_corta(a$vence, zona()))
                else tr("panorama.solicitudes.de", autor = a$creado_por %||% ""))),
            shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-boton",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                                ns("hecho"), htmltools::htmlEscape(a$id, attribute = TRUE)),
              tr("panorama.solicitudes.hecho")))
        }),
        if (hay_q) shiny::div(class = "pan-solicitudes-parte", tr("panorama.solicitudes.que_pedi")),
        if (hay_q) lapply(seq_len(min(nrow(q), 3L)), function(i) {
          a <- q[i, ]
          para <- paste(.de_json(a$usuarios), collapse = ", ")
          estado <- if (isTRUE(a$sol_atendidas >= a$sol_total)) tr("panorama.solicitudes.atendida",
                        n = as.character(a$sol_atendidas), total = as.character(a$sol_total))
                    else if (isTRUE(a$sol_atendidas > 0L)) tr("panorama.solicitudes.atendida",
                        n = as.character(a$sol_atendidas), total = as.character(a$sol_total))
                    else tr("panorama.solicitudes.pendiente")
          shiny::div(class = "pan-solicitud pan-solicitud--mia",
            shiny::div(
              shiny::div(class = "pan-solicitud-titulo", a$titulo),
              shiny::div(class = "pan-meta", paste(tr("panorama.solicitudes.para", para = para), estado, sep = " · "))))
        }))
    })

    shiny::observeEvent(input$hecho, {
      c <- cid(); u <- usr(); id <- input$hecho
      if (is.null(c) || is.null(u) || !is.character(id) || !nzchar(id)) return()
      # Only one of this user's own open solicitudes: the id comes from the
      # browser, so it is checked against what the server showed them.
      s <- mis_sol()
      if (is.null(s) || !id %in% s$id) return()
      ok <- tryCatch({ avisos_marcar_hecho(c, id, u$user); TRUE }, error = function(e) FALSE)
      if (ok) version(version() + 1L)
      else shiny::showNotification(tr("panorama.solicitudes.error"), type = "error")
    }, ignoreInit = TRUE)

    # A tab a Destacado or a feed item points to. Only tab values: anything
    # else is ignored.
    # T81: a public note's aviso (NOTA:<year>-<month>) goes to the Calendar
    # and opens the notes panel in that month (notes_handlers, input$abrir_notas).
    shiny::observeEvent(input$ir, {
      tab <- input$ir
      if (!panorama_enlace_ok(tab)) return()
      # Correo del usuario (5): one requisition (REQ:<id>) opens through the
      # Requisiciones bridge, which changes tab itself; without it, or if it
      # does not take the id, the tab.
      rid <- panorama_req_id(tab)
      if (!is.null(rid)) {
        abrir <- shared$req_abrir_detalle
        ok <- is.function(abrir) && isTRUE(tryCatch(abrir(rid), error = function(e) FALSE))
        if (!ok) ir_a("REQ")
        return(invisible())
      }
      mes <- notas_enlace_mes(tab)
      if (is.null(mes)) {
        # The exact place (PANORAMA_DESTINOS): the tab, then its view -- the
        # Calendar's ledger through its own pill input (app.R cal_ledger_toggle).
        d <- panorama_destino(tab)
        if (!is.na(d$tab %||% NA)) ir_a(d$tab)
        # Correo del usuario (3): a destino that opens a dialog (MI_CUENTA -> «Mi correo»).
        if (!is.null(d$abrir))
          shinyjs::runjs(sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'});", d$abrir))
        if (!is.null(d$ledger))
          shinyjs::runjs(sprintf("Shiny.setInputValue('cal_ledger_toggle', '%s', {priority: 'event'});", d$ledger))
        return(invisible())
      }
      ir_a("CAL")
      shinyjs::runjs(sprintf("Shiny.setInputValue('abrir_notas', '%s', {priority: 'event'});",
                             format(mes, "NOTA:%Y-%m")))
    }, ignoreInit = TRUE)

    # ── Lo que ha pasado ──────────────────────────────────────────────────────
    output$feed <- shiny::renderUI({
      b <- bloques(); pd <- pub_datos()
      antes_fuera <- attr(b$antes, "fuera") %||% 0L   # what «Antes» left to the history
      uv <- visita()
      obs <- obs_feed_filas(rev_datos(), uv)   # T155: the open Observaciones
      if (!is.null(obs)) {
        b$nuevo <- dplyr::bind_rows(obs[obs$nuevo, , drop = FALSE], b$nuevo)
        b$antes <- dplyr::bind_rows(obs[!obs$nuevo, , drop = FALSE], b$antes)
      }
      todos <- dplyr::bind_rows(b$pendiente, b$nuevo, b$antes)
      cuenta <- function(t) if (t == "todo") nrow(todos) else sum(todos$tipo_feed == t)
      chips <- c("todo", PANORAMA_TIPOS_FEED)
      item <- function(a, bloque, mas = FALSE) {
        icono <- switch(a$tipo_feed, ale = "triangle-exclamation", act = "user-check",
                        sol = "clipboard-check", req = "clipboard-list", obs = "magnifying-glass", "bullhorn")
        # A published recordatorio or reconocimiento says so (its chip is
        # still Comunicados).
        vista <- panorama_clase_vista(a)
        etiqueta <- if (a$tipo_feed == "com" && isTRUE(vista %in% c("recordatorio", "reconocimiento", "urgente")))
          paste0("panorama.clase.", vista) else paste0("panorama.feed.tipo.", a$tipo_feed)
        pid <- panorama_pub_id_persona(a)   # a person's publication: its detail has the full text
        # T91a: what the user published says so ("Tuya"); their own
        # solicitud, how it stands with its recipients.
        propia <- isTRUE(a$propia %in% TRUE)
        estado_sol <- if (propia && !is.na(a$sol_total %||% NA))
          (if (isTRUE(a$sol_atendidas >= a$sol_total)) tr("panorama.solicitudes.atendida",
               n = as.character(a$sol_atendidas), total = as.character(a$sol_total))
           else if (isTRUE(a$sol_atendidas > 0L)) tr("panorama.solicitudes.atendida",
               n = as.character(a$sol_atendidas), total = as.character(a$sol_total))
           else tr("panorama.solicitudes.pendiente"))
        vencida <- bloque == "pendiente" && !is.na(a$vence) && a$vence < Sys.time()
        meta <- c(if (propia) tr("panorama.feed.tuya"), tr(etiqueta), estado_sol,
                  if (vencida) tr("panorama.bloques.vencida"),
                  if (isTRUE(a$editado)) .pan_marca_editado(a$editado_en, zona()),   # T91b
                  if (nzchar(a$cuerpo %||% "")) a$cuerpo,
                  if ((a$contador %||% 1L) > 1L) tr("panorama.feed.veces", n = as.character(a$contador)))
        if (grepl("^nota\\|", a$clave %||% "")) icono <- "note-sticky"   # T81
        enlace <- if (panorama_enlace_ok(a$enlace)) a$enlace else NULL
        id_attr <- htmltools::htmlEscape(a$id, attribute = TRUE)
        hecho_btn <- bloque == "pendiente" && avisos_clase(a) %in% "solicitud"
        shiny::tags$li(class = paste("pan-item", if (isTRUE(a$nuevo) && bloque != "antes") "pan-item--nuevo",
                                     if (identical(vista, "urgente")) "pan-item--urgente",
                                     if (vencida) "pan-item--vencida", if (mas) "pan-item--mas"),
          hidden = if (mas) NA,
          `data-tipo` = a$tipo_feed, `data-id` = id_attr,
          `data-descartable` = if (isTRUE(a$descartable)) "1",
          shiny::span(class = "pan-item-nuevo", `aria-hidden` = "true"),
          shiny::span(class = paste0("pan-item-icono pan-icono-", a$tipo_feed), shiny::icon(icono)),
          shiny::div(class = "pan-item-texto",
            if (identical(a$tipo_feed, "obs")) shiny::tags$button(`data-hd-espera` = "no", type = "button",   # T155
              class = "pan-item-titulo pan-enlace",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("obs_abrir"), id_attr), a$titulo)
            else if (is.null(enlace) && !is.na(pid)) shiny::tags$button(`data-hd-espera` = "no", type = "button",
              class = "pan-item-titulo pan-enlace", onclick = .pan_pub_abrir_js(ns, pid), a$titulo)   # its detail
            else if (is.null(enlace)) shiny::div(class = "pan-item-titulo", a$titulo)
            else shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "pan-item-titulo pan-enlace",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("ir"), enlace),
              a$titulo),
            .pan_pub_feed_boton(a, pd, ns),
            shiny::div(class = "pan-meta", paste(meta, collapse = " \u00b7 ")),
            # Only when the browser cut the line (www/panorama.js marks the row
            # pan-item--cortado): the list stays as clean as before.
            if (!is.na(pid)) shiny::tags$button(`data-hd-espera` = "no", type = "button", class = "pan-pub-vermas",
              `aria-label` = tr("panorama.pub.ver_mas_de", titulo = a$titulo), onclick = .pan_pub_abrir_js(ns, pid),
              tr("panorama.pub.ver_mas"))),
          shiny::div(class = "pan-item-fin",   # T95b: the time, Hecho and the x in the grid's last column
          shiny::span(class = "pan-item-hora", panorama_cuando(a$cuando, tz = zona())),
          if (hecho_btn) shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-boton pan-item-hecho",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("hecho"), id_attr),
              tr("panorama.solicitudes.hecho")),
          if (isTRUE(a$descartable)) shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-item-x",
              `aria-label` = tr("panorama.descartar.x", titulo = a$titulo),
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("descartar"), id_attr),
              "\u00d7")),
          if (isTRUE(a$nuevo) && bloque != "antes") shiny::span(class = "visually-hidden", tr("panorama.feed.nuevo")))
      }
      bloque_ui <- function(clave, df, cabeza_extra = NULL, desde = NULL) {
        if (!nrow(df)) return(NULL)
        # «Antes» comes already cut (panorama_bloques()): what does not fit is
        # in the history, and a link opens it instead of «ver N más».
        n <- nrow(df); tope <- if (clave == "antes") 60L else 30L
        shiny::div(class = paste0("pan-bloque pan-bloque--", clave),
          shiny::div(class = "pan-bloque-cabeza",
            shiny::span(class = "pan-bloque-titulo",
              if (is.null(desde)) tr(paste0("panorama.bloques.", clave)) else desde),
            cabeza_extra),
          shiny::tags$ul(class = "pan-lista",
            lapply(seq_len(min(n, 60L)), function(k) item(df[k, ], clave, mas = k > tope))),
          # Sets no input (it only unhides rows here): no data-hd-espera, so
          # hd_botones.js never holds it (G7 covers buttons that set inputs).
          if (n > tope) shiny::tags$button(type = "button", class = "pan-ver-mas",
            onclick = "this.closest('.pan-bloque').querySelectorAll('.pan-item--mas').forEach(function(e){ e.hidden = false; }); this.remove();",
            tr("panorama.bloques.ver_mas", n = as.character(min(n, 60L) - tope))),
          if (clave == "antes" && isTRUE(antes_fuera > 0L)) shiny::tags$button(`data-hd-espera` = "auto",
            type = "button", class = "pan-ver-mas pan-antes-historial",
            onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("abrir_historial")),
            tr_n("panorama.bloques.antes_en_historial", antes_fuera)))
      }
      desde <- if (!is.null(uv) && !is.na(suppressWarnings(as.POSIXct(uv, tz = "UTC"))))
        tr("panorama.bloques.nuevo_desde", cuando = panorama_cuando(as.POSIXct(uv, tz = "UTC"), tz = zona()))
      else tr("panorama.bloques.nuevo")
      shiny::div(class = "pan-tarjeta pan-feed",
        shiny::div(class = "pan-feed-cabeza",
          shiny::h2(class = "pan-titulo-seccion", tr("panorama.feed.titulo")),
          # T68: "De quién recibo avisos", for whoever has at least one kind of notice.
          if (length(tryCatch(avisos_de_canales_de(usr()), error = function(e) character())))
            shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-feed-ajustes", title = tr("panorama.avisos_de.titulo"),
              onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'})", ns("req_avisos_abrir")),
              shiny::icon("gear"), " ", tr("panorama.avisos_de.boton")),
          shiny::div(class = "pan-meta",
            if (!is.null(uv) && !is.na(suppressWarnings(as.POSIXct(uv, tz = "UTC"))))
              tr("panorama.feed.desde", cuando = panorama_cuando(as.POSIXct(uv, tz = "UTC"), tz = zona()))
            else tr("panorama.feed.primera_vez"))),
        shiny::div(class = "pan-chips", role = "group", `aria-label` = tr("panorama.feed.filtro"),
          lapply(chips, function(t) shiny::tags$button(
            type = "button", class = "pan-chip", `data-tipo` = t,
            `aria-pressed` = if (t == "todo") "true" else "false",
            title = if (t == "ale") tr("panorama.feed.chip.ale_explica"),
            tr(paste0("panorama.feed.chip.", t)),
            shiny::span(class = "pan-chip-n", cuenta(t))))),
        if (!nrow(todos)) shiny::p(class = "pan-vacio", tr("panorama.feed.vacio"))
        else shiny::tagList(
          bloque_ui("pendiente", b$pendiente),
          bloque_ui("nuevo", b$nuevo, desde = desde,
            cabeza_extra = shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-accion",
              onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("marcar_visto")),
              tr("panorama.bloques.marcar_visto"))),
          bloque_ui("antes", b$antes,
            cabeza_extra = if (any(b$antes$descartable %in% TRUE)) shiny::tags$button(`data-hd-espera` = "auto",
              type = "button", class = "pan-accion",
              onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("limpiar")),
              tr("panorama.bloques.limpiar")))),
        # T95c: at the foot, the whole history (what expired or was discarded
        # too). No count here: it would cost a second read of avisos.rds every
        # minute; the table's own counter says how many.
        shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-ver-historial",
          onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("abrir_historial")),
          tr("panorama.historial.ver_todo")))
    })

    # ── T95b: descartar, Limpiar lo visto, Marcar todo como visto, Deshacer ──
    # The ids come from the browser: only what the server drew as discardable
    # for this user is taken (avisos_descartar() refuses the rest again).
    # Staff inside a client: only in this session (never the client's data).
    deshacer <- shiny::reactiveVal(NULL)   # list(ids, sesion) of the last discard
    # `n`: how many feed items that is (a grouped item is one, whatever its ids).
    .descartar <- function(ids, accion, n = length(ids)) {
      c <- cid(); u <- usr(); if (is.null(c) || is.null(u) || !length(ids)) return()
      if (soy_staff()) {
        desc_sesion(union(desc_sesion(), ids))
      } else {
        r <- tryCatch(avisos_descartar(c, ids, u$user, home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                                       accion = accion), error = function(e) e)
        if (inherits(r, "error")) {
          shiny::showNotification(tr("comun.error_guardar"), type = "error"); return()
        }
        ids <- r$descartados
        if (!length(ids)) return()
        version(version() + 1L)
      }
      deshacer(list(ids = ids, sesion = soy_staff()))
      shiny::showNotification(
        shiny::tagList(tr_n("panorama.descartar.hecho", min(n, length(ids))), " ",
          shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-accion",
            onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("deshacer")),
            tr("panorama.descartar.deshacer"))),
        type = "message", duration = 5)
    }
    shiny::observeEvent(input$descartar, {
      b <- bloques(); disp <- dplyr::bind_rows(b$nuevo, b$antes)
      id <- as.character(input$descartar)
      if (!length(id) || !id %in% disp$id[disp$descartable %in% TRUE]) return()
      .descartar(panorama_ids_de(disp, id), "descartar_aviso", n = 1L)   # a grouped item takes its whole group
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$limpiar, {
      a <- bloques()$antes
      ids <- panorama_ids_de(a, a$id[a$descartable %in% TRUE])
      if (!length(ids)) return()   # nothing to clear: nothing written
      .descartar(ids, "limpiar_avisos", n = sum(a$descartable %in% TRUE))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$deshacer, {
      d <- deshacer(); c <- cid(); u <- usr()
      if (is.null(d) || is.null(c) || is.null(u)) return()
      deshacer(NULL)
      if (isTRUE(d$sesion)) { desc_sesion(setdiff(desc_sesion(), d$ids)); return() }
      r <- tryCatch(avisos_restaurar(c, d$ids, u$user, home = tryCatch(shared$home_client_id(), error = function(e) NULL)),
                    error = function(e) e)
      if (inherits(r, "error")) shiny::showNotification(tr("comun.error_guardar"), type = "error")
      else version(version() + 1L)
    }, ignoreInit = TRUE)
    # "Marcar todo como visto": what is new becomes seen. A preference
    # (ultima_visita), as opening Panorama already writes it; staff inside a
    # client only in this session.
    shiny::observeEvent(input$marcar_visto, {
      c <- cid(); u <- usr(); if (is.null(c) || is.null(u)) return()
      ahora <- format(Sys.time(), tz = "UTC", usetz = TRUE)
      visita(ahora)
      # ultima_visita is in PREFS_SIN_LOG (opening Panorama moves it on its
      # own); this click is a decision, so it is logged here (T72), only after
      # the write went through. (`marca`: test_t88_3 anchors on the opening
      # visit's own prefs_guardar line, which must stay the only one.)
      if (!soy_staff())
        tryCatch({
          marca <- list(ultima_visita = ahora)
          prefs_guardar(c, u$user, marca)
          log_action(user = u$user, module = "panorama", action = "guardar_preferencias",
                     description = tr("panorama.log.marcar_visto"), target_id = u$user,
                     client_id = c,
                     viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL) %||% c)
        }, error = function(e) message("[panorama] marcar visto falló: ", conditionMessage(e)))
    }, ignoreInit = TRUE)

    # ── De quién recibo avisos (T68) ──────────────────────────────────────────
    # One panel, on the side of who receives (it replaces T62's "Mis avisos"
    # and the "Alertas del equipo" matrix): "Lo mío, siempre", and a grid of
    # people x kinds of notice (hd_table avisos_de, col_casilla) with search,
    # groups by tier or job title, Todos / Ninguno / Solo yo and "Ver: todas
    # / elegidas". Columns by permission of each ACTION (avisos_de_canales_de);
    # the server trims the channels again when saving. Saved whole with
    # prefs_reemplazar() as datos$avisos_de (base + exceptions). Staff inside
    # a client see it, never save it.
    ad <- shiny::reactiveValues(estado = NULL, canales = character(), ver = "todas", agrupar = "nivel", yo = NA_character_)
    ad_staff <- function() isTRUE(tryCatch(shared$current_user_info()$is_staff, error = function(e) FALSE))
    ad_datos <- shiny::reactive({
      e <- ad$estado
      shiny::req(is.data.frame(e))
      e$grupo <- switch(ad$agrupar, nivel = e$nivel, puesto = e$puesto, rep("", nrow(e)))
      if (identical(ad$ver, "elegidas") && length(ad$canales))
        e <- e[rowSums(as.matrix(e[, ad$canales, drop = FALSE])) > 0 | e$id %in% ad$yo, , drop = FALSE]
      e
    })
    ad_tabla <- hd_table_server("avisos_de", tabla = "avisos_de", datos = ad_datos, grupo = "grupo",
      textos = list(contador = "panorama.avisos_de.contador"),
      columnas = shiny::reactive(c(
        list(col_texto("nombre", "panorama.avisos_de.persona"), col_texto("puesto", "panorama.avisos_de.puesto")),
        lapply(ad$canales, function(c) col_casilla(c, paste0("panorama.avisos_de.canal.", c))))))
    # The grid as it stands: the data plus what was ticked (t$casillas()).
    ad_actual <- function() {
      e <- shiny::isolate(ad$estado)
      cs <- tryCatch(shiny::isolate(ad_tabla$casillas()), error = function(err) NULL)
      if (is.data.frame(e) && is.data.frame(cs) && nrow(cs)) {
        k <- match(cs$id, e$id)
        for (c in intersect(shiny::isolate(ad$canales), names(cs))) e[[c]][k[!is.na(k)]] <- cs[[c]][!is.na(k)]
      }
      e
    }
    ad_poner <- function(e) { ad$estado <- e; ad_tabla$limpiar_casillas() }

    shiny::observeEvent(input$req_avisos_abrir, {
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return()
      staff <- ad_staff()
      casa <- if (staff) tryCatch(shared$home_client_id(), error = function(e) NULL) else NULL
      if (staff && (is.null(casa) || !nzchar(casa))) return()
      canales <- avisos_de_canales_de(u)
      if (staff) canales <- setdiff(canales, "req")   # requisitions reach the client's own users
      if (!length(canales)) return()
      leido <- tryCatch({
        usuarios <- auth_load_usuarios(client_id = c)
        cod <- avisos_de_codigos(usuarios)
        pref <- if (staff) avisos_de_staff_de(prefs_leer(casa, u$user), c) else {
          matriz <- tryCatch(alertas_leer(c), error = function(e) NULL)   # only to work out a preference never saved
          avisos_de_de(prefs_leer(c, u$user), matriz, cod, codigos = req_avisos_personas(usuarios)$id)
        }
        yo <- unname(cod[tolower(u$user)])
        list(filas = avisos_de_filas(usuarios, pref, canales, yo_code = yo %||% NA_character_), pref = pref, yo = yo)
      }, error = function(e) NULL)
      if (is.null(leido)) { shiny::showNotification(tr("panorama.req_avisos.error_leer"), type = "error"); return() }
      ad$canales <- canales; ad$ver <- "todas"; ad$agrupar <- "nivel"; ad$yo <- leido$yo %||% NA_character_
      ad_poner(leido$filas)
      # hd_modal(): the window for a table (almost the whole window; the grid
      # in window mode grows to its bottom and never pushes the footer out).
      shiny::showModal(hd_modal(
        titulo = tr("panorama.avisos_de.titulo"),
        pie = shiny::tagList(shiny::modalButton(tr("comun.cancelar")),
          shiny::actionButton(ns("ad_guardar"), tr("comun.guardar"), class = "btn btn-primary")),
        shiny::div(class = "pan-avisos-de",
          if (!staff) shiny::checkboxInput(ns("ad_mio"), tr("panorama.avisos_de.mio"), value = isTRUE(leido$pref$mio), width = "100%"),
          shiny::p(class = "text-muted small mb-2", tr(if (staff) "panorama.avisos_de.staff_nota" else "panorama.avisos_de.mio_ayuda")),
          # Inline: the modal lives outside .hd-panorama, and panorama.css keeps
          # its rules inside it (test_t49_notas_cinta).
          shiny::div(class = "pan-avisos-de-barra",
            style = "display:flex; flex-wrap:wrap; align-items:center; gap:var(--hd-esp-2) var(--hd-esp-4); margin-bottom:var(--hd-esp-2);",
            shiny::div(class = "btn-group btn-group-sm", role = "group",
              shiny::actionButton(ns("ad_todos"), tr("panorama.avisos_de.todos"), class = "btn btn-outline-secondary"),
              shiny::actionButton(ns("ad_ninguno"), tr("panorama.avisos_de.ninguno"), class = "btn btn-outline-secondary"),
              shiny::actionButton(ns("ad_solo_yo"), tr("panorama.avisos_de.solo_yo"), class = "btn btn-outline-secondary")),
            shiny::radioButtons(ns("ad_ver"), NULL, inline = TRUE, selected = "todas",
              choiceValues = c("todas", "elegidas"),
              choiceNames = list(tr("panorama.avisos_de.ver_todas"), tr("panorama.avisos_de.ver_elegidas"))),
            shiny::radioButtons(ns("ad_agrupar"), NULL, inline = TRUE, selected = "nivel",
              choiceValues = c("nivel", "puesto", "ninguno"),
              choiceNames = list(tr("panorama.avisos_de.por_nivel"), tr("panorama.avisos_de.por_puesto"),
                                 tr("panorama.avisos_de.sin_agrupar")))),
          shiny::div(class = "pan-avisos-de-tabla", hd_table_ui(ns("avisos_de"), alto = "ventana")))))
    }, ignoreInit = TRUE)

    ad_todas <- function(valor) {
      e <- ad_actual(); if (!is.data.frame(e)) return()
      for (c in shiny::isolate(ad$canales)) e[[c]] <- rep(valor, nrow(e))
      ad_poner(e)
    }
    shiny::observeEvent(input$ad_todos,   ad_todas(TRUE),  ignoreInit = TRUE)
    shiny::observeEvent(input$ad_ninguno, ad_todas(FALSE), ignoreInit = TRUE)
    shiny::observeEvent(input$ad_solo_yo, {   # "Solo yo": nobody's, with "Lo mío" on
      ad_todas(FALSE)
      shiny::updateCheckboxInput(session, "ad_mio", value = TRUE)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$ad_ver, {
      if (identical(input$ad_ver, shiny::isolate(ad$ver))) return()
      e <- ad_actual(); ad$ver <- input$ad_ver; ad_poner(e)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$ad_agrupar, {
      if (identical(input$ad_agrupar, shiny::isolate(ad$agrupar))) return()
      e <- ad_actual(); ad$agrupar <- input$ad_agrupar; ad_poner(e)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$ad_guardar, {
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return()
      e <- ad_actual()
      if (!is.data.frame(e)) return()
      # Staff: in their home client, never in this one's folder.
      casa <- if (ad_staff()) tryCatch(shared$home_client_id(), error = function(e) NULL) else NULL
      if (ad_staff() && (is.null(casa) || !nzchar(casa))) return()
      ok <- tryCatch({ avisos_de_guardar(c, u, e, isTRUE(input$ad_mio), casa = casa); TRUE },
                     error = function(err) { message("[panorama] avisos_de no se guardó: ", conditionMessage(err)); FALSE })
      if (ok) {
        ad_version(ad_version() + 1L)
        shiny::removeModal()
        shiny::showNotification(tr("panorama.req_avisos.guardado"), type = "message")
      } else shiny::showNotification(tr("panorama.req_avisos.error_guardar"), type = "error")
    }, ignoreInit = TRUE)

    # The feed's activity by this reader's preference (after the permission,
    # never instead of it): read when the tab opens and after saving.
    ad_version <- shiny::reactiveVal(0L)
    ad_filtro <- shiny::reactive({
      if (!isTRUE(activa())) return(NULL)
      ad_version()
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return(NULL)
      tryCatch({
        usuarios <- auth_load_usuarios(client_id = c)
        cod <- avisos_de_codigos(usuarios)
        pref <- if (ad_staff()) avisos_de_staff_de(prefs_leer(shared$home_client_id(), u$user), c)
                else avisos_de_de(prefs_leer(c, u$user), tryCatch(alertas_leer(c), error = function(e) NULL), cod)
        list(pref = pref, cod = cod)
      }, error = function(e) { message("[panorama] avisos_de: no se pudo leer la preferencia; el feed no se filtra"); NULL })
    })

    # ── Pagada / pago anulado de requisiciones (T62) ──────────────────────────
    # Published by the session of whoever confirmed or annulled: the
    # confirmations this session's user made (confirmado_por) or annulled
    # (eliminado_por) since it started, of a provision, as they reach the
    # session. Nothing is read in any other session; repetir = FALSE (and
    # `hechas`) keep each event to one notice.
    # T135: a key goes into `hechas` only once req_publicar_pagos() worked. A
    # failed publication (a read that failed) is tried again on the next
    # cycle -- PANORAMA_REFRESCO_MS later, or sooner if the confirmations
    # change -- without a duplicate: each notice's clave is the event's own
    # id and repetir = FALSE.
    inicio_sesion <- Sys.time()
    hechas <- character()
    shiny::observe({
      cf <- tryCatch(if (is.function(shared$bancos_confirmados)) shared$bancos_confirmados() else NULL,
                     error = function(e) NULL)
      u <- shiny::isolate(usr()); c <- shiny::isolate(cid())
      if (!is.data.frame(cf) || !nrow(cf) || is.null(u) || is.null(c) || !nzchar(c)) return()
      col <- function(n) if (n %in% names(cf)) cf[[n]] else rep(NA, nrow(cf))
      yo  <- tolower(trimws(u$user %||% ""))
      con <- !is.na(col("provision_id")) & nzchar(as.character(col("provision_id")))
      pago <- con & tolower(trimws(as.character(col("confirmado_por")))) %in% yo &
        !is.na(col("confirmado_at")) & as.POSIXct(col("confirmado_at")) >= inicio_sesion
      anul <- con & col("eliminado") %in% TRUE & tolower(trimws(as.character(col("eliminado_por")))) %in% yo &
        !is.na(col("eliminado_at")) & as.POSIXct(col("eliminado_at")) >= inicio_sesion
      llaves <- c(paste0(col("confirmacion_id")[pago], "|pagada"), paste0(col("confirmacion_id")[anul], "|anulada"))
      nuevas <- setdiff(llaves, hechas)
      if (!length(nuevas)) return()
      if (isTRUE(req_publicar_pagos(c, unique(sub("\\|(pagada|anulada)$", "", nuevas)), u$user)))
        hechas <<- c(hechas, nuevas)
      else shiny::invalidateLater(PANORAMA_REFRESCO_MS)
    })

    # ── Tu equipo hoy ─────────────────────────────────────────────────────────
    output$equipo <- shiny::renderUI({
      v <- visibles(); e <- panorama_equipo_hoy(v, hoy(), zona())
      if (!length(e$personas)) {
        return(shiny::div(class = "pan-tarjeta pan-equipo",
          shiny::div(class = "pan-etiqueta", tr("panorama.equipo.titulo")),
          shiny::p(class = "pan-vacio", tr("panorama.equipo.vacio"))))
      }
      nombres <- e$personas
      shiny::div(class = "pan-tarjeta pan-equipo",
        shiny::div(class = "pan-etiqueta", tr("panorama.equipo.titulo")),
        shiny::div(class = "pan-avatares",
          lapply(utils::head(nombres, 4), function(n) shiny::span(class = "pan-avatar", title = n, .pan_iniciales(n)))),
        shiny::p(class = "pan-equipo-linea",
          tr_n("panorama.equipo.linea", e$acciones,
               personas = .pan_lista_nombres(nombres))))
    })

    # ── «Tipos» and «Tasas» (T116 F3) ─────────────────────────────────────────
    # Read from the global caches only (mercado_cache(), kept 10 minutes per
    # process): Panorama never asks a source. The figures, their dates and
    # sources, and «Sin dato reciente» come from R/mercado_datos.R.
    mercado <- .pan_estable(shiny::reactive({
      if (!isTRUE(activa())) return(NULL)
      reloj()
      if (!exists("mercado_cache", mode = "function")) return(NULL)
      cfg <- tryCatch(shared$group_config(), error = function(e) NULL)
      cache <- tryCatch(mercado_cache(), error = function(e) NULL)
      if (is.null(cfg) || is.null(cache)) return(NULL)
      list(tipos = mercado_tipos_cliente(cfg, cache), tasas = mercado_tasas_cliente(cfg, cache))
    }))
    output$mercado_tipos <- shiny::renderUI({ m <- mercado(); if (!is.null(m)) mercado_cuadro_ui(m$tipos, "panorama.mercado.tipos") })
    output$mercado_tasas <- shiny::renderUI({ m <- mercado(); if (!is.null(m)) mercado_cuadro_ui(m$tasas, "panorama.mercado.tasas") })

    # ── La Cinta ──────────────────────────────────────────────────────────────
    output$cinta <- shiny::renderUI({
      f <- feed()
      items <- list()
      add <- function(badge, texto, delta = NULL, tono = NULL)
        items[[length(items) + 1L]] <<- list(badge = badge, texto = texto, delta = delta, tono = tono)
      vista_f <- if (nrow(f)) panorama_clase_vista(f) else character()
      if (nrow(f)) {
        for (i in utils::head(which(vista_f %in% "urgente"), 1L))   # an Urgente first, in copper
          add(tr("panorama.clase.urgente"), f$titulo[i], tono = "fuerte")
        for (i in which(f$clase_ok %in% "recordatorio")[seq_len(min(1L, sum(f$clase_ok %in% "recordatorio")))])
          add(tr("panorama.clase.recordatorio"), f$titulo[i], tono = "fuerte")
        for (i in utils::head(which(f$tipo_feed == "ale"), 2L)) add(tr("panorama.cinta.alerta"), f$titulo[i])
      }
      p <- pagos(); cb <- cobros()
      if (nrow(p) || (!is.null(cb) && nrow(cb)))
        add(tr("panorama.cinta.hoy"), paste(c(
          if (nrow(p)) tr("panorama.cinta.pagos", monto = .pan_monto_corto(p)),
          if (!is.null(cb) && nrow(cb)) tr("panorama.cinta.cobros", monto = .pan_monto_corto(cb))),
          collapse = " · "))
      fx <- tryCatch(if (is.function(shared$fx_fix)) shared$fx_fix() else NULL, error = function(e) NULL)
      if (is.list(fx) && is.numeric(fx$valor) && length(fx$valor) == 1L && !is.na(fx$valor) && fx$valor > 0) {
        d <- suppressWarnings(as.numeric(fx$cambio_pct %||% NA))
        add(tr("panorama.cinta.banxico"), tr("panorama.cinta.fix", valor = formatC(fx$valor, format = "f", digits = 4)),
            delta = if (!is.na(d)) list(texto = sprintf("%s %s%%", if (d >= 0) "▲" else "▼",
                                                       formatC(abs(d), format = "f", digits = 2)),
                                        sube = d >= 0))
      }
      if (nrow(f)) {
        for (i in utils::head(which(f$tipo_feed == "act"), 2L)) add(tr("panorama.cinta.equipo"), f$titulo[i])
        for (i in utils::head(which(f$tipo_feed == "com" & f$clase_ok %in% "comunicado" & !(vista_f %in% "urgente")), 1L))
          add(tr("panorama.clase.comunicado"), f$titulo[i])
      }
      if (!length(items)) return(NULL)
      pieza <- function(it) shiny::span(class = "pan-cinta-item",
        shiny::span(class = paste("pan-cinta-badge", if (identical(it$tono, "fuerte")) "pan-cinta-badge--fuerte"), it$badge),
        shiny::span(it$texto),
        if (!is.null(it$delta)) shiny::span(class = paste("pan-cinta-delta", if (it$delta$sube) "sube" else "baja"),
                                            it$delta$texto))
      shiny::div(class = "pan-cinta", role = "marquee", `aria-label` = tr("panorama.cinta.titulo"),
        shiny::span(class = "pan-cinta-nombre", tr("panorama.cinta.titulo")),
        shiny::div(class = "pan-cinta-ventana",
          shiny::div(class = "pan-cinta-pista",
            shiny::div(class = "pan-cinta-tramo", lapply(items, pieza)),
            # A second copy, hidden from screen readers, makes the loop seamless.
            shiny::div(class = "pan-cinta-tramo", `aria-hidden` = "true", lapply(items, pieza)))))
    })

    invisible(list(refrescar = function() version(version() + 1L)))
  })
}

# ── Helpers (drawing only) ───────────────────────────────────────────────────

.pan_fecha_corta <- function(ts, tz) {
  d <- as.Date(ts, tz = tz)
  paste(tr(paste0("panorama.dia.", as.integer(format(d, "%u")))), as.integer(format(d, "%d")))
}

.pan_iniciales <- function(n) {
  p <- strsplit(trimws(n), "[[:space:]._-]+")[[1]]
  toupper(paste(substr(utils::head(p[nzchar(p)], 2), 1, 1), collapse = ""))
}

.pan_lista_nombres <- function(n) {
  n <- utils::head(n, 3)
  if (length(n) <= 1) return(n %||% "")
  paste(paste(n[-length(n)], collapse = ", "), tr("panorama.y"), n[length(n)])
}

# The Cinta: the first two currencies in full (the base first, as
# .pan_por_moneda() orders them), "y N más" from the third. Every figure
# carries its code (T46).
.pan_monto_corto <- function(t) {
  txt <- paste(monto_moneda(utils::head(t$total, 2L), utils::head(t$moneda, 2L)), collapse = ", ")
  if (nrow(t) > 2) paste(txt, tr("panorama.cinta.mas_monedas", n = as.character(nrow(t) - 2L))) else txt
}

# A Hoy card: the label, the first currency (the base when there is any)
# large, any other currency underneath (never added together), what the
# figure is (`explica`) with its count, an optional `extra` line, and the tab
# it opens on a line of its own (T46b: it read as part of the data). Every
# figure carries its code, the empty card the base's (T46).
# The line under "Programado para pagar hoy" (T60): "Incluye 2 vencidos
# (300.00 MXN) · 1 anticipado (2,000.00 MXN)", each part with its amounts by
# currency (monto_moneda(), never added up across currencies). NULL when the
# Agenda holds nothing overdue nor ahead.
.pan_desglose_texto <- function(d) {
  parte <- function(t, clave) if (!is.null(t) && nrow(t))
    tr_n(clave, sum(t$n), monto = paste(monto_moneda(t$total, t$moneda), collapse = " · "))
  partes <- c(parte(d$vencidos, "panorama.hoy.desglose.vencidos"), parte(d$anticipados, "panorama.hoy.desglose.anticipados"))
  if (!length(partes)) return(NULL)
  tr("panorama.hoy.desglose", partes = paste(partes, collapse = " · "))
}

.pan_tarjeta_hoy <- function(titulo, totales, linea, tab, ns, base = MONEDA_BASE_OMISION,
                             explica = NULL, extra = NULL) {
  vacio <- is.null(totales) || !nrow(totales)
  principal <- if (vacio) monto_moneda(0, base) else monto_moneda(totales$total[1], totales$moneda[1])
  shiny::tags$button(`data-hd-espera` = "no",
    type = "button", class = paste("pan-tarjeta pan-hoy-tarjeta", if (vacio) "pan-hoy-tarjeta--vacia"),
    onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("ir"), tab),
    shiny::div(class = "pan-etiqueta", titulo),
    shiny::div(class = "pan-cifra", principal),
    if (!vacio && nrow(totales) > 1) shiny::div(class = "pan-cifra-otras",
      lapply(2:nrow(totales), function(i)
        shiny::div(paste0("+ ", monto_moneda(totales$total[i], totales$moneda[i]))))),
    shiny::div(class = "pan-explica", paste(c(explica, linea), collapse = " · ")),
    if (length(extra) && nzchar(extra)) shiny::div(class = "pan-explica pan-explica--extra", extra),
    shiny::div(class = "pan-ver", tr("panorama.hoy.ver", destino = tr(paste0("panorama.destino.", tolower(tab))))))
}
