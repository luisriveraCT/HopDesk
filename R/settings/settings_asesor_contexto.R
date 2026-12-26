# =============================================================================
# R/settings/settings_asesor_contexto.R -- Ajustes › «Asesor: notas de
# contexto» (E2_asesor_contexto_bitacora_paso0.md §1.6, part 1b).
#
# The client's people write short notes for the advisor and another person
# approves them (R/asesor_contexto.R does the rules; this is the screen).
# The button and the panel exist only with can_edit_asesor_contexto (every
# tier that approves has it too); approving, rejecting and deleting also
# need can_approve_asesor_contexto. Every observer asks puede() again before
# writing (the rules in R/asesor_contexto.R ask it too): an input sent by
# hand does nothing. The table travels only with can_edit_asesor_contexto
# (HD_ARCHIVOS_PERMISO, R/tier_registry.R).
#
# No dialogs: Ajustes is itself a dialog (a second one would replace it), so
# the editor and the confirmations are lines under the table.
# Reads are strict: a failed read says so and shows no table (never empty).
#
# Second tab, «Persona autorizada» (E2_asesor_exportacion_paso0.md §1; export
# paso 1, part 1): who may ask in writing for a copy of the advisor's
# conversations and these notes (R/asesor_autorizados.R). Everyone with the
# card sees the list; registering and revoking need
# can_designate_asesor_receptor and the client's own session (never HopDesk
# staff, never a visit). Registering goes through multifirma_gancho(): when
# the client protects it, it waits for the signatures.
# =============================================================================

.actx_puede <- function(usuario, permiso) isTRUE(tryCatch(puede(usuario, permiso), error = function(e) FALSE))
.actx_alguno <- function(usuario) .actx_puede(usuario, "can_edit_asesor_contexto")

# The hub's button (NULL without the permission: not in the DOM at all).
asesor_contexto_boton_hub <- function(usuario) {
  if (!.actx_alguno(usuario)) return(NULL)
  actionButton("stg_btn_asesor_contexto",
    tagList(icon("note-sticky"), " ", tr("tablas.ajustes.asesor_contexto.boton")),
    class = "btn btn-sm btn-outline-secondary text-start w-100")
}

.actx_panel_ui <- function() {
  tagList(
    tags$h6(class = "fw-semibold mb-1", tr("tablas.ajustes.asesor_contexto.titulo")),
    bslib::navset_underline(id = "actx_pestana",
      bslib::nav_panel(tr("tablas.ajustes.asesor_autorizado.pestana_notas"), value = "notas",
        tags$div(class = "mt-2",
          tags$p(class = "small text-muted mb-1", tr("tablas.ajustes.asesor_contexto.ayuda")),
          tags$ul(class = "small text-muted mb-2 ps-3",
            tags$li(tr("tablas.ajustes.asesor_contexto.guia1")),
            tags$li(tr("tablas.ajustes.asesor_contexto.guia2")),
            tags$li(tr("tablas.ajustes.asesor_contexto.guia3"))),
          uiOutput("actx_estado"),
          hd_table_ui("asesor_contexto_t", alto = "30vh"),
          uiOutput("actx_acciones"),
          uiOutput("actx_confirmar"),
          uiOutput("actx_form"))),
      bslib::nav_panel(tr("tablas.ajustes.asesor_autorizado.pestana"), value = "autorizada",
        tags$div(class = "mt-2",
          tags$p(class = "small text-muted mb-2", tr("tablas.ajustes.asesor_autorizado.ayuda")),
          uiOutput("aut_estado"),
          hd_table_ui("asesor_autorizados_t", alto = "auto"),
          uiOutput("aut_acciones"),
          uiOutput("aut_confirmar"),
          uiOutput("aut_form"))))
  )
}

.aut_columnas <- function() list(
  col_texto("nombre", "tablas.ajustes.asesor_autorizado.col_nombre"),
  col_texto("cargo", "tablas.ajustes.asesor_autorizado.col_cargo"),
  col_texto("correo", "tablas.ajustes.asesor_autorizado.col_correo"),
  col_texto("telefono", "tablas.ajustes.asesor_autorizado.col_telefono"),
  col_texto("designada_por", "tablas.ajustes.asesor_autorizado.col_designada_por"),
  col_fecha_hora("designada_en", "tablas.ajustes.asesor_autorizado.col_designada_en"))

.actx_estados <- c("borrador", "aprobada", "vencida", "rechazada", "retirada", "borrada")
.actx_columnas <- function() list(
  col_insignia("tipo", "tablas.ajustes.asesor_contexto.col_tipo", mapa = list(
    general     = list(texto = "tablas.ajustes.asesor_contexto.tipo_general",     tono = "neutro"),
    contraparte = list(texto = "tablas.ajustes.asesor_contexto.tipo_contraparte", tono = "neutro"))),
  col_texto("contraparte_ver", "tablas.ajustes.asesor_contexto.col_contraparte"),
  col_texto("texto", "tablas.ajustes.asesor_contexto.col_texto"),
  col_insignia("estado_vista", "tablas.ajustes.asesor_contexto.col_estado", mapa = list(
    borrador  = list(texto = "tablas.ajustes.asesor_contexto.estado_borrador",  tono = "aviso"),
    aprobada  = list(texto = "tablas.ajustes.asesor_contexto.estado_aprobada",  tono = "exito"),
    vencida   = list(texto = "tablas.ajustes.asesor_contexto.estado_vencida",   tono = "aviso"),
    rechazada = list(texto = "tablas.ajustes.asesor_contexto.estado_rechazada", tono = "neutro"),
    retirada  = list(texto = "tablas.ajustes.asesor_contexto.estado_retirada",  tono = "neutro"),
    borrada   = list(texto = "tablas.ajustes.asesor_contexto.estado_borrada",   tono = "neutro"))),
  col_texto("autor", "tablas.ajustes.asesor_contexto.col_autor"),
  col_texto("aprobador", "tablas.ajustes.asesor_contexto.col_aprobador"),
  col_fecha("vigente_fecha", "tablas.ajustes.asesor_contexto.col_vigente")
)

# No rows (no permission, or a failed read: the screen says so). Built here,
# so a screen fixture that loads this file alone still draws.
.actx_vacia <- function() data.frame(id = character(), nota_id = character(), tipo = character(),
  contraparte_ver = character(), texto = character(), estado = character(), estado_vista = character(),
  autor = character(), aprobador = character(), vigente_fecha = as.Date(character()), stringsAsFactors = FALSE)

# The table's rows: every version except the ones replaced by a newer one
# (an approved note and its pending draft both show). An approved note past
# its 12 months reads «vencida».
asesor_contexto_filas <- function(df, ahora = Sys.time()) {
  f <- df[!df$estado %in% "reemplazada", , drop = FALSE]
  f$estado_vista <- ifelse(f$estado %in% "aprobada" & !is.na(f$vigente_hasta) & f$vigente_hasta <= as.POSIXct(ahora, tz = "UTC"),
                           "vencida", f$estado)
  f$vigente_fecha <- as.Date(f$vigente_hasta)
  f$contraparte_ver[is.na(f$contraparte_ver)] <- ""
  f[order(f$tipo != "general", f$contraparte_ver, -as.numeric(f$creada_en)), , drop = FALSE]
}

settings_asesor_contexto_observer <- function(input, output, session, shared) {
  version   <- reactiveVal(0L)
  editor    <- reactiveVal(NULL)    # list(tipo, contraparte, frecuencia, texto) while the editor is open
  confirmar <- reactiveVal(NULL)    # list(accion, id, nota_id) while a confirmation is open
  hallazgos <- reactiveVal("")      # what kept the last draft from saving
  usuario <- function() tryCatch(shared$usuario(), error = function(e) NULL)
  cid  <- function() tryCatch(shared$effective_client_id(), error = function(e) NULL)
  home <- function() tryCatch(shared$home_client_id(), error = function(e) NULL)

  datos <- reactive({
    version()
    if (!.actx_alguno(usuario())) return(NULL)
    tryCatch(asesor_contexto_leer(cid()), error = function(e) NULL)
  })
  filas <- reactive({
    d <- datos()
    if (is.null(d)) .actx_vacia() else asesor_contexto_filas(d)
  })
  t_ctx <- hd_table_server("asesor_contexto_t", tabla = "asesor_contexto", datos = filas,
                           columnas = .actx_columnas(), piezas = c("sel_fila", "buscar", "multilinea"),
                           vacio = "tablas.ajustes.asesor_contexto.vacio")
  sel <- reactive({
    f <- filas(); s <- t_ctx$seleccion()
    if (!length(s)) return(NULL)
    i <- which(f$id == s[1]); if (!length(i)) NULL else f[i[1], , drop = FALSE]
  })

  # The counterparties the advisor knows (its picker's list), one per key.
  contrapartes <- reactive({
    cat_ <- tryCatch(asesor_catalogo(asesor_contexto(shared, hoy_en())), error = function(e) NULL)
    n <- as.character(cat_$contrapartes$nombre %||% character())
    n <- n[!duplicated(asesor_llave_nombre(n))]
    sort(n)
  })

  observeEvent(input$stg_btn_asesor_contexto, {
    if (!.actx_alguno(usuario())) return()
    editor(NULL); confirmar(NULL); hallazgos("")
    version(version() + 1L)
    output$settings_panel <- renderUI({ if (.actx_alguno(usuario())) .actx_panel_ui() })
  }, ignoreInit = TRUE)

  output$actx_estado <- renderUI({
    version()
    if (!.actx_alguno(usuario()) || !is.null(datos())) return(NULL)
    tags$div(class = "alert alert-warning py-1 px-2 small mb-2", tr("tablas.ajustes.asesor_contexto.lectura_fallida"))
  })

  # The buttons for the selected row, each only with its permission.
  output$actx_acciones <- renderUI({
    u <- usuario(); s <- sel()
    if (is.null(datos())) return(NULL)
    ed <- .actx_puede(u, "can_edit_asesor_contexto"); ap <- .actx_puede(u, "can_approve_asesor_contexto")
    b <- function(id, ic, clave, clase = "btn-outline-secondary")
      actionButton(id, tagList(icon(ic), " ", tr(clave)), class = paste("btn btn-sm", clase))
    est <- if (is.null(s)) "" else s$estado
    div(class = "d-flex flex-wrap gap-2 mt-2",
      if (ed) b("actx_nueva", "plus", "tablas.ajustes.asesor_contexto.nueva", "btn-outline-primary"),
      if (ed && est %in% c("borrador", "aprobada", "rechazada", "retirada")) b("actx_editar", "pen", "tablas.ajustes.asesor_contexto.editar"),
      if (ap && identical(est, "borrador")) b("actx_aprobar", "check", "tablas.ajustes.asesor_contexto.aprobar", "btn-outline-success"),
      if (ap && identical(est, "borrador")) b("actx_rechazar", "xmark", "tablas.ajustes.asesor_contexto.rechazar"),
      if (ed && est %in% c("borrador", "aprobada")) b("actx_retirar", "box-archive", "tablas.ajustes.asesor_contexto.retirar"),
      if (ap && nzchar(est) && !identical(est, "borrada")) b("actx_borrar", "trash", "tablas.ajustes.asesor_contexto.borrar", "btn-outline-danger"))
  })

  # ── Editor ────────────────────────────────────────────────────────────────
  observeEvent(input$actx_nueva, {
    if (!.actx_puede(usuario(), "can_edit_asesor_contexto")) return()
    confirmar(NULL); hallazgos("")
    editor(list(tipo = "contraparte", contraparte = "", frecuencia = "", texto = ""))
  }, ignoreInit = TRUE)
  observeEvent(input$actx_editar, {
    s <- sel()
    if (!.actx_puede(usuario(), "can_edit_asesor_contexto") || is.null(s)) return()
    confirmar(NULL); hallazgos("")
    editor(list(tipo = s$tipo, contraparte = s$contraparte_ver %||% "", frecuencia = s$frecuencia %||% "", texto = s$texto %||% ""))
  }, ignoreInit = TRUE)

  output$actx_form <- renderUI({
    e <- editor()
    if (is.null(e) || !.actx_puede(usuario(), "can_edit_asesor_contexto")) return(NULL)
    frec <- c(stats::setNames("", tr("tablas.ajustes.asesor_contexto.frecuencia_ninguna")),
              stats::setNames(ASESOR_CONTEXTO_FRECUENCIAS,
                              vapply(ASESOR_CONTEXTO_FRECUENCIAS, function(f) tr(paste0("tablas.ajustes.asesor_contexto.frecuencia_", f)), "")))
    cps <- unique(c(if (nzchar(e$contraparte %||% "")) e$contraparte, contrapartes()))
    div(class = "border rounded p-2 mt-2",
      radioButtons("actx_tipo", NULL, inline = TRUE, selected = e$tipo,
        choices = stats::setNames(c("contraparte", "general"),
                                  c(tr("tablas.ajustes.asesor_contexto.tipo_contraparte"), tr("tablas.ajustes.asesor_contexto.tipo_general")))),
      conditionalPanel("input.actx_tipo == 'contraparte'",
        div(class = "d-flex flex-wrap gap-2",
          selectizeInput("actx_contraparte", tr("tablas.ajustes.asesor_contexto.col_contraparte"), choices = cps,
                         selected = e$contraparte, width = "340px",
                         options = list(placeholder = tr("tablas.ajustes.asesor_contexto.contraparte_elegir"))),
          selectInput("actx_frecuencia", tr("tablas.ajustes.asesor_contexto.frecuencia"), choices = frec,
                      selected = e$frecuencia, width = "200px"))),
      textAreaInput("actx_texto", tr("tablas.ajustes.asesor_contexto.col_texto"), value = e$texto, rows = 3, width = "100%"),
      uiOutput("actx_hallazgos"),
      div(class = "d-flex flex-wrap gap-2",
        actionButton("actx_guardar", tagList(icon("floppy-disk"), " ", tr("tablas.ajustes.asesor_contexto.guardar")),
                     class = "btn btn-sm btn-primary"),
        actionButton("actx_cancelar", tr("tablas.ajustes.asesor_contexto.cancelar"), class = "btn btn-sm btn-outline-secondary")),
      tags$p(class = "small text-muted mt-1 mb-0", tr("tablas.ajustes.asesor_contexto.al_guardar")))
  })
  output$actx_hallazgos <- renderUI({
    h <- hallazgos()
    if (!nzchar(h)) return(NULL)
    tags$div(class = "alert alert-warning py-1 px-2 small", h)
  })
  observeEvent(input$actx_cancelar, { editor(NULL); hallazgos("") }, ignoreInit = TRUE)

  # Every change: rules in the change itself, on S3's current table.
  aplicar <- function(accion, cambio, descripcion, target_id) {
    u <- usuario()
    ok <- tryCatch({
      asesor_contexto_guardar(cid(), u, accion, cambio, descripcion = descripcion, target_id = target_id, home = home())
      TRUE
    }, asesor_contexto_error = function(e) { hallazgos(conditionMessage(e)); showNotification(conditionMessage(e), type = "warning", duration = 8); FALSE },
       error = function(e) { showNotification(tr("tablas.ajustes.asesor_contexto.error_guardar"), type = "error", duration = 8); FALSE })
    version(version() + 1L)
    ok
  }

  observeEvent(input$actx_guardar, {
    u <- usuario()
    if (!.actx_puede(u, "can_edit_asesor_contexto") || is.null(editor())) return()
    tipo <- if (identical(input$actx_tipo, "general")) "general" else "contraparte"
    texto <- as.character(input$actx_texto %||% "")
    # First the check here, so the person sees what to change before any write.
    h <- asesor_contexto_revisar(texto)
    if (nrow(h)) { hallazgos(tr("comun.asesor.contexto.error.revisar", lista = asesor_contexto_revisar_texto(h))); return() }
    cp <- if (identical(tipo, "contraparte")) as.character(input$actx_contraparte %||% "") else NA_character_
    fr <- if (identical(tipo, "contraparte")) as.character(input$actx_frecuencia %||% "") else NA_character_
    if (aplicar("asesor_contexto_proponer",
                function(df) asesor_contexto_proponer(df, u, tipo, texto, contraparte = cp, frecuencia = fr),
                descripcion = if (identical(tipo, "general")) tr("tablas.ajustes.asesor_contexto.tipo_general", idioma = "es") else cp,
                target_id = NA_character_)) {
      editor(NULL); hallazgos("")
      showNotification(tr("tablas.ajustes.asesor_contexto.guardada"), type = "message", duration = 5)
    }
  }, ignoreInit = TRUE)

  # ── Approve, reject, withdraw, delete ─────────────────────────────────────
  observeEvent(input$actx_aprobar, {
    u <- usuario(); s <- sel()
    if (!.actx_puede(u, "can_approve_asesor_contexto") || is.null(s)) return()
    if (aplicar("asesor_contexto_aprobar", function(df) asesor_contexto_aprobar(df, s$id, u),
                descripcion = s$contraparte_ver, target_id = s$id))
      showNotification(tr("tablas.ajustes.asesor_contexto.aprobada"), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  pedir <- function(accion, permiso) {
    s <- sel()
    if (!.actx_puede(usuario(), permiso) || is.null(s)) return()
    editor(NULL); confirmar(list(accion = accion, id = s$id, nota_id = s$nota_id))
  }
  observeEvent(input$actx_rechazar, pedir("rechazar", "can_approve_asesor_contexto"), ignoreInit = TRUE)
  observeEvent(input$actx_retirar,  pedir("retirar",  "can_edit_asesor_contexto"),    ignoreInit = TRUE)
  observeEvent(input$actx_borrar,   pedir("borrar",   "can_approve_asesor_contexto"), ignoreInit = TRUE)

  output$actx_confirmar <- renderUI({
    c_ <- confirmar()
    if (is.null(c_)) return(NULL)
    div(class = "border rounded p-2 mt-2 small",
      tags$p(class = "mb-1", tr(paste0("tablas.ajustes.asesor_contexto.confirmar_", c_$accion))),
      if (c_$accion %in% c("rechazar", "retirar"))
        textInput("actx_motivo", tr("tablas.ajustes.asesor_contexto.motivo"), width = "100%"),
      div(class = "d-flex gap-2",
        actionButton("actx_confirmar_si", tr(paste0("tablas.ajustes.asesor_contexto.", c_$accion)),
                     class = paste("btn btn-sm", if (identical(c_$accion, "borrar")) "btn-danger" else "btn-primary")),
        actionButton("actx_confirmar_no", tr("tablas.ajustes.asesor_contexto.cancelar"), class = "btn btn-sm btn-outline-secondary")))
  })
  observeEvent(input$actx_confirmar_no, confirmar(NULL), ignoreInit = TRUE)
  observeEvent(input$actx_confirmar_si, {
    c_ <- confirmar(); u <- usuario()
    if (is.null(c_)) return()
    motivo <- trimws(as.character(input$actx_motivo %||% "")); if (!nzchar(motivo)) motivo <- NA_character_
    hecho <- switch(c_$accion,
      rechazar = .actx_puede(u, "can_approve_asesor_contexto") &&
        aplicar("asesor_contexto_rechazar", function(df) asesor_contexto_rechazar(df, c_$id, u, motivo), NULL, c_$id),
      retirar  = .actx_puede(u, "can_edit_asesor_contexto") &&
        aplicar("asesor_contexto_retirar", function(df) asesor_contexto_retirar(df, c_$nota_id, u, motivo), NULL, c_$nota_id),
      borrar   = .actx_puede(u, "can_approve_asesor_contexto") &&
        aplicar("asesor_contexto_borrar", function(df) asesor_contexto_borrar(df, c_$nota_id, u), NULL, c_$nota_id),
      FALSE)
    confirmar(NULL)
    if (isTRUE(hecho)) showNotification(tr(paste0("tablas.ajustes.asesor_contexto.hecho_", c_$accion)), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  # ── Persona autorizada (export paso 1, part 1) ──────────────────────────
  aut_version <- reactiveVal(0L)
  aut_form    <- reactiveVal(FALSE)
  aut_conf    <- reactiveVal(NULL)    # the id to revoke while its confirmation is open
  aut_error   <- reactiveVal("")
  designa <- function() .actx_puede(usuario(), "can_designate_asesor_receptor")
  aut_datos <- reactive({
    aut_version(); version()
    if (!.actx_alguno(usuario())) return(NULL)
    tryCatch(asesor_autorizados_vigentes(asesor_autorizados_leer(cid())), error = function(e) NULL)
  })
  aut_filas <- reactive({ d <- aut_datos(); if (is.null(d)) .schema_asesor_autorizados() else d })
  t_aut <- hd_table_server("asesor_autorizados_t", tabla = "asesor_autorizados", datos = aut_filas,
                           columnas = .aut_columnas(), piezas = c("sel_fila"), vacio = "tablas.ajustes.asesor_autorizado.vacio")
  aut_sel <- reactive({
    f <- aut_filas(); s <- t_aut$seleccion()
    if (!length(s)) return(NULL)
    i <- which(f$id == s[1]); if (!length(i)) NULL else f[i[1], , drop = FALSE]
  })
  output$aut_estado <- renderUI({
    if (!.actx_alguno(usuario()) || !is.null(aut_datos())) return(NULL)
    tags$div(class = "alert alert-warning py-1 px-2 small mb-2", tr("tablas.ajustes.asesor_autorizado.lectura_fallida"))
  })
  output$aut_acciones <- renderUI({
    d <- aut_datos(); s <- aut_sel()
    if (is.null(d) || !designa()) return(NULL)
    div(class = "d-flex flex-wrap gap-2 mt-2",
      if (nrow(d) < .asesor_autorizados_max())
        actionButton("aut_nueva", tagList(icon("user-plus"), " ", tr("tablas.ajustes.asesor_autorizado.registrar")),
                     class = "btn btn-sm btn-outline-primary"),
      if (!is.null(s))
        actionButton("aut_revocar", tagList(icon("user-slash"), " ", tr("tablas.ajustes.asesor_autorizado.revocar")),
                     class = "btn btn-sm btn-outline-danger"))
  })
  # Only the client's own people designate or revoke (never staff or a visit).
  aut_permitido <- function() {
    if (!designa()) return(FALSE)
    if (.mfc_sesion_propia(shared)) return(TRUE)
    showNotification(tr("tablas.ajustes.asesor_autorizado.error.solo_cliente"), type = "warning", duration = 7)
    FALSE
  }
  observeEvent(input$aut_nueva, {
    if (!aut_permitido()) return()
    aut_conf(NULL); aut_error(""); aut_form(TRUE)
  }, ignoreInit = TRUE)
  observeEvent(input$aut_cancelar, { aut_form(FALSE); aut_error("") }, ignoreInit = TRUE)
  output$aut_form <- renderUI({
    if (!isTRUE(aut_form()) || !designa()) return(NULL)
    campo <- function(id, clave)
      textInput(id, tr(clave), width = "260px")
    div(class = "border rounded p-2 mt-2",
      div(class = "d-flex flex-wrap gap-2",
        campo("aut_nombre", "tablas.ajustes.asesor_autorizado.col_nombre"), campo("aut_cargo", "tablas.ajustes.asesor_autorizado.col_cargo"),
        campo("aut_correo", "tablas.ajustes.asesor_autorizado.col_correo"), campo("aut_telefono", "tablas.ajustes.asesor_autorizado.col_telefono")),
      uiOutput("aut_error_txt"),
      div(class = "d-flex flex-wrap gap-2",
        actionButton("aut_guardar", tagList(icon("floppy-disk"), " ", tr("tablas.ajustes.asesor_autorizado.guardar")),
                     class = "btn btn-sm btn-primary"),
        actionButton("aut_cancelar", tr("tablas.ajustes.asesor_autorizado.cancelar"), class = "btn btn-sm btn-outline-secondary")),
      tags$p(class = "small text-muted mt-1 mb-0", tr("tablas.ajustes.asesor_autorizado.al_guardar")))
  })
  output$aut_error_txt <- renderUI({
    e <- aut_error()
    if (!nzchar(e)) return(NULL)
    tags$div(class = "alert alert-warning py-1 px-2 small", e)
  })
  aut_falla <- function(codigo) {
    t <- tr(paste0("tablas.ajustes.asesor_autorizado.error.", codigo))
    aut_error(t); showNotification(t, type = "warning", duration = 8)
  }
  observeEvent(input$aut_guardar, {
    u <- usuario()
    if (!isTRUE(aut_form()) || !aut_permitido()) return()
    # Who receives the advisor's exports is as sensitive as an invitation:
    # the fingerprint or the password again past 12 h (R/sesion_pase.R).
    if (!credencial_fresca(session, "designar_receptor_asesor", "aut_guardar")) return()
    r <- asesor_autorizado_fila(input$aut_nombre, input$aut_cargo, input$aut_correo, input$aut_telefono, por = u$user)
    if (!is.null(r$error)) return(aut_falla(r$error))
    # The rules first on a strict read, so nothing is proposed that cannot be applied.
    v <- tryCatch(asesor_autorizados_vigentes(asesor_autorizados_leer(cid())), error = function(e) NULL)
    if (is.null(v)) return(aut_falla("lectura"))
    motivo <- asesor_autorizado_cabe(v, r$fila)
    if (!is.null(motivo)) return(aut_falla(motivo))
    g <- multifirma_gancho(shared, "asesor_autorizado", r$fila$id, asesor_autorizado_cambio(r$fila))
    if (identical(g, "propuesta")) { aut_form(FALSE); aut_error(""); aut_version(aut_version() + 1L); return() }
    if (!identical(g, "libre")) return()
    hecho <- tryCatch(modificar_asesor_autorizado_agregar(cid(), r$fila, evento = list(usuario = u$user, modulo = "asesor",
                        accion = "asesor_autorizado_designar", target_id = r$fila$id, home = home(),
                        descripcion = tr("tablas.ajustes.asesor_autorizado.log.designar", nombre = r$fila$nombre, idioma = "es"))),
      asesor_autorizado_error = function(e) { aut_falla(conditionMessage(e)); NULL },
      error = function(e) { aut_falla("guardar"); NULL })
    aut_version(aut_version() + 1L)
    if (isTRUE(hecho)) {
      aut_form(FALSE); aut_error("")
      showNotification(tr("tablas.ajustes.asesor_autorizado.hecho_registrar"), type = "message", duration = 6)
    }
  }, ignoreInit = TRUE)

  # Revoking: not protected by multifirma, at once, after a confirmation.
  observeEvent(input$aut_revocar, {
    s <- aut_sel()
    if (is.null(s) || !aut_permitido()) return()
    aut_form(FALSE); aut_conf(s$id)
  }, ignoreInit = TRUE)
  output$aut_confirmar <- renderUI({
    id <- aut_conf()
    if (is.null(id)) return(NULL)
    div(class = "border rounded p-2 mt-2 small",
      tags$p(class = "mb-1", tr("tablas.ajustes.asesor_autorizado.confirmar_revocar")),
      div(class = "d-flex gap-2",
        actionButton("aut_revocar_si", tr("tablas.ajustes.asesor_autorizado.revocar"), class = "btn btn-sm btn-danger"),
        actionButton("aut_revocar_no", tr("tablas.ajustes.asesor_autorizado.cancelar"), class = "btn btn-sm btn-outline-secondary")))
  })
  observeEvent(input$aut_revocar_no, aut_conf(NULL), ignoreInit = TRUE)
  observeEvent(input$aut_revocar_si, {
    id <- aut_conf(); u <- usuario()
    if (is.null(id) || !aut_permitido()) return()
    # Before closing the confirmation: the window fires this input again.
    if (!credencial_fresca(session, "designar_receptor_asesor", "aut_revocar_si")) return()
    aut_conf(NULL)
    f <- tryCatch(modificar_asesor_autorizado_revocar(cid(), id, u$user, evento = list(usuario = u$user, modulo = "asesor",
                    accion = "asesor_autorizado_revocar", target_id = id, home = home(),
                    descripcion = tr("tablas.ajustes.asesor_autorizado.log.revocar", idioma = "es"))),
      asesor_autorizado_error = function(e) { aut_falla(conditionMessage(e)); NULL },
      error = function(e) { aut_falla("guardar"); NULL })
    aut_version(aut_version() + 1L)
    if (!is.null(f)) showNotification(tr("tablas.ajustes.asesor_autorizado.hecho_revocar"), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  invisible(NULL)
}
