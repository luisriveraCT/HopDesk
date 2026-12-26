# =============================================================================
# R/asesor_exportaciones_pantalla.R -- Usuarios › «Exportaciones del asesor»
# (E2_asesor_exportacion_paso0.md §2; export paso 1, part 2). Staff only,
# with can_prepare_asesor_export (judged on the session's OWN staff
# permissions by tiersServer, never "ver como").
#
# The list of requests of the clients the session may see, and the form to
# register one: the client, the authorized person who signed (read strictly
# from the client's register), what the form asks for, the period, the
# users, and the signed PDF. Registering asks for a fresh credential (R/
# sesion_pase.R) and goes through asesor_export_subir() (R/asesor_
# exportaciones.R). A request whose notice did not leave can send it again.
# Nothing is read until the tab is open.
# Function definitions only: no constants at the top level.
# =============================================================================

.aexp_t <- function(k, ...) tr(paste0("niveles.asesor_export.", k), ...)

asesor_exportaciones_ui <- function(id) {
  ns <- NS(id)
  div(class = "p-2",
    tags$p(class = "small text-muted mb-2", .aexp_t("ayuda")),
    uiOutput(ns("estado")),
    hd_table_ui(ns("tabla"), alto = "auto"),
    uiOutput(ns("acciones")),
    uiOutput(ns("form")),
    uiOutput(ns("revision")))
}

.aexp_estados <- function() c("recibida", "aprobada", "rechazada", "enviada")
.aexp_columnas <- function() list(
  col_texto("folio", "niveles.asesor_export.col_folio"),
  col_texto("cliente", "niveles.asesor_export.col_cliente"),
  col_texto("persona", "niveles.asesor_export.col_persona"),
  col_texto("que_ver", "niveles.asesor_export.col_que"),
  col_texto("periodo", "niveles.asesor_export.col_periodo"),
  col_insignia("estado", "niveles.asesor_export.col_estado", mapa = list(
    recibida  = list(texto = "niveles.asesor_export.estado.recibida",  tono = "aviso"),
    aprobada  = list(texto = "niveles.asesor_export.estado.aprobada",  tono = "exito"),
    rechazada = list(texto = "niveles.asesor_export.estado.rechazada", tono = "neutro"),
    enviada   = list(texto = "niveles.asesor_export.estado.enviada",   tono = "exito"))),
  col_insignia("aviso", "niveles.asesor_export.col_aviso", mapa = list(
    salio    = list(texto = "niveles.asesor_export.aviso_salio",    tono = "exito"),
    no_salio = list(texto = "niveles.asesor_export.aviso_no_salio", tono = "aviso"))),
  col_fecha_hora("avisada_en", "niveles.asesor_export.col_avisada_en"),
  col_texto("subida_por", "niveles.asesor_export.col_subida_por"),
  col_fecha_hora("subida_en", "niveles.asesor_export.col_subida_en"))

# The rows the table shows: only the clients in `clientes` (named: display
# name = name), newest first.
asesor_exportaciones_filas <- function(d, clientes) {
  vacia <- data.frame(id = character(), folio = character(), cliente = character(), persona = character(),
                      que_ver = character(), periodo = character(), estado = character(), aviso = character(),
                      avisada_en = as.POSIXct(character(), tz = "UTC"),
                      subida_por = character(), subida_en = as.POSIXct(character(), tz = "UTC"),
                      avisada = logical(), stringsAsFactors = FALSE)
  if (!is.data.frame(d) || !nrow(d)) return(vacia)
  d <- d[d$client_id %in% unname(clientes), , drop = FALSE]
  if (!nrow(d)) return(vacia)
  d <- d[order(-as.numeric(d$subida_en)), , drop = FALSE]
  nombre <- names(clientes)[match(d$client_id, unname(clientes))]
  data.frame(id = d$folio, folio = d$folio, cliente = ifelse(is.na(nombre) | !nzchar(nombre), d$client_id, nombre),
             persona = paste0(d$autorizado_nombre, " (", d$autorizado_correo, ")"),
             que_ver = vapply(d$que, function(x) .aexp_t(paste0("que_corto.", x)), character(1)),
             periodo = paste(format(as.Date(d$desde)), "–", format(as.Date(d$hasta))),
             estado = d$estado,
             aviso = ifelse(is.na(d$avisada_en), "no_salio", "salio"), avisada_en = as.POSIXct(d$avisada_en, tz = "UTC"),
             subida_por = d$subida_por, subida_en = as.POSIXct(d$subida_en, tz = "UTC"),
             avisada = !is.na(d$avisada_en), stringsAsFactors = FALSE)
}

# puede(): the session's key to register (reactive). puede_aprobar(): the
# top tier's key to review, shorten the wait and reject (part 3a). quien():
# its user. registrar_obj: session$registerDataObj (tests pass theirs). clientes():
# named vector of the clients it may see. activo(): the tab is open.
# usuarios_de(cid): a client's accounts (for «algunos usuarios»).
asesor_exportaciones_server <- function(id, puede, quien, clientes, activo, puede_aprobar = function() FALSE,
                                        registrar_obj = NULL,
                                        usuarios_de = function(cid) auth_load_usuarios(client_id = cid),
                                        hoy = function() hoy_usuario(), ahora = function() Sys.time()) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    version <- reactiveVal(0L)
    abierto <- reactiveVal(FALSE)
    error   <- reactiveVal("")
    vivo <- reactive(isTRUE(activo()) && (isTRUE(puede()) || isTRUE(puede_aprobar())))
    revisando <- reactiveVal(NULL)   # the folio under review
    panel <- reactiveVal("")          # "acortar" | "rechazar" | "enviar" while that form is open
    visor <- visor_documento_server("visor", registrar = registrar_obj)

    datos <- reactive({
      version()
      if (!vivo()) return(NULL)
      tryCatch(asesor_exportaciones_leer(), error = function(e) NULL)
    })
    filas <- reactive(asesor_exportaciones_filas(datos(), clientes()))
    t <- hd_table_server("tabla", tabla = "asesor_exportaciones", datos = filas, columnas = .aexp_columnas(),
                         piezas = c("sel_fila"), vacio = "niveles.asesor_export.vacio")
    sel <- reactive({
      f <- filas(); s <- t$seleccion()
      if (!length(s)) return(NULL)
      i <- which(f$id == s[1]); if (!length(i)) NULL else f[i[1], , drop = FALSE]
    })

    output$estado <- renderUI({
      if (!vivo() || !is.null(datos())) return(NULL)
      div(class = "alert alert-warning py-1 px-2 small mb-2", .aexp_t("lectura_fallida"))
    })
    output$acciones <- renderUI({
      if (!vivo() || is.null(datos())) return(NULL)
      s <- sel()
      div(class = "d-flex gap-2 mt-2",
        if (!isTRUE(abierto()) && isTRUE(puede())) actionButton(ns("nueva"), .aexp_t("nueva"), class = "btn btn-sm btn-primary"),
        if (!is.null(s) && identical(s$estado, "recibida") && isTRUE(puede_aprobar()))
          actionButton(ns("revisar"), .aexp_t("revisar"), class = "btn btn-sm btn-outline-primary"),
        if (!is.null(s) && identical(s$estado, "recibida") && !isTRUE(s$avisada) && isTRUE(puede()))
          actionButton(ns("reavisar"), .aexp_t("reavisar"), class = "btn btn-sm btn-outline-secondary"))
    })

    observeEvent(input$nueva, { if (isTRUE(puede())) { error(""); abierto(TRUE) } }, ignoreInit = TRUE)
    observeEvent(input$cancelar, { abierto(FALSE); error("") }, ignoreInit = TRUE)

    # The client's authorized people, strictly: NULL when the read failed.
    personas <- reactive({
      cid <- input$cliente
      if (!isTRUE(abierto()) || is.null(cid) || !nzchar(cid) || !cid %in% unname(clientes())) return(data.frame())
      tryCatch(asesor_autorizados_vigentes(asesor_autorizados_leer(cid)), error = function(e) NULL)
    })
    cuentas <- reactive({
      cid <- input$cliente
      if (!identical(input$usuarios_modo, "algunos") || is.null(cid) || !nzchar(cid)) return(character())
      u <- tryCatch(usuarios_de(cid), error = function(e) NULL)
      if (!is.data.frame(u) || !"username" %in% names(u)) return(character())
      if ("deleted" %in% names(u)) u <- u[!(u$deleted %in% TRUE), , drop = FALSE]
      sort(unique(as.character(u$username)))
    })

    output$form <- renderUI({
      if (!isTRUE(abierto()) || !isTRUE(puede())) return(NULL)
      h <- hoy(); tope <- seq(h, length.out = 2L, by = paste0("-", .asesor_export_meses(), " months"))[2]
      cl <- clientes()
      div(class = "border rounded p-2 mt-2",
        selectInput(ns("cliente"), .aexp_t("cliente"), choices = c(stats::setNames("", .aexp_t("elige_cliente")), cl), width = "320px"),
        uiOutput(ns("personas_ui")),
        radioButtons(ns("que"), .aexp_t("que_label"), inline = TRUE,
                     choices = stats::setNames(.asesor_export_ques(), vapply(.asesor_export_ques(), function(x) .aexp_t(paste0("que_corto.", x)), character(1)))),
        dateRangeInput(ns("periodo"), .aexp_t("periodo"), start = max(tope, h - 90), end = h, min = tope, max = h,
                       separator = .aexp_t("periodo_al"), width = "320px"),
        radioButtons(ns("usuarios_modo"), .aexp_t("usuarios_label"), inline = TRUE,
                     choices = stats::setNames(c("todos", "algunos"), c(.aexp_t("usuarios_todos"), .aexp_t("usuarios_algunos")))),
        uiOutput(ns("cuentas_ui")),
        fileInput(ns("pdf"), .aexp_t("pdf_label"), accept = c("application/pdf", ".pdf"), width = "320px",
                  buttonLabel = .aexp_t("pdf_boton"), placeholder = .aexp_t("pdf_vacio")),
        uiOutput(ns("error_txt")),
        div(class = "d-flex gap-2",
          actionButton(ns("registrar"), .aexp_t("registrar"), class = "btn btn-sm btn-primary"),
          actionButton(ns("cancelar"), .aexp_t("cancelar"), class = "btn btn-sm btn-outline-secondary")))
    })
    output$personas_ui <- renderUI({
      p <- personas()
      if (is.null(p)) return(div(class = "alert alert-warning py-1 px-2 small", .aexp_t("personas_fallida")))
      if (is.null(input$cliente) || !nzchar(input$cliente)) return(NULL)
      if (!nrow(p)) return(div(class = "alert alert-info py-1 px-2 small", .aexp_t("sin_personas")))
      radioButtons(ns("persona"), .aexp_t("persona"), selected = character(),
                   choices = stats::setNames(p$id, paste(p$nombre, p$cargo, p$correo, sep = " · ")))
    })
    output$cuentas_ui <- renderUI({
      if (!identical(input$usuarios_modo, "algunos")) return(NULL)
      selectizeInput(ns("cuentas"), .aexp_t("cuentas"), choices = cuentas(), multiple = TRUE, width = "320px")
    })
    output$error_txt <- renderUI({
      e <- error(); if (!nzchar(e)) return(NULL)
      div(class = "text-danger small mb-2", e)
    })
    falla <- function(codigo) {
      error(.aexp_t(paste0("error.", codigo)))
      showNotification(.aexp_t(paste0("error.", codigo)), type = "warning", duration = 7)
    }

    observeEvent(input$registrar, {
      if (!isTRUE(abierto()) || !isTRUE(puede())) return()
      # Who receives a client's advisor log: the fingerprint or the password
      # again past 12 h (R/sesion_pase.R).
      if (!credencial_fresca(session, "subir_solicitud_asesor", "registrar")) return()
      cid <- input$cliente
      if (is.null(cid) || !nzchar(cid) || !cid %in% unname(clientes())) return(falla("cliente"))
      aut <- input$persona
      if (is.null(aut) || !nzchar(aut)) return(falla("no_vigente"))
      usuarios <- if (identical(input$usuarios_modo, "algunos")) as.character(input$cuentas %||% character()) else NULL
      pr <- input$periodo
      r <- asesor_export_pedido(input$que, pr[1], pr[2], usuarios = usuarios, hoy = hoy())
      if (!is.null(r$error)) return(falla(r$error))
      f <- input$pdf
      if (is.null(f) || !nrow(f)) return(falla("pdf_vacio"))
      if (isTRUE(f$size[1] > .asesor_export_pdf_max())) return(falla("pdf_grande"))
      bytes <- tryCatch(readBin(f$datapath[1], "raw", f$size[1]), error = function(e) raw())
      res <- tryCatch(asesor_export_subir(cid, aut, r$pedido, bytes, quien(), ahora = ahora()),
                      asesor_export_error = function(e) e, error = function(e) e)
      if (inherits(res, "asesor_export_error")) return(falla(res$codigo))
      if (inherits(res, "error")) {
        message("[asesor_export] no se registro: ", .aex_sin_llave(conditionMessage(res)))
        return(falla("guardar"))
      }
      abierto(FALSE); error(""); version(version() + 1L)
      if (isTRUE(res$avisada)) showNotification(.aexp_t("hecho", folio = res$folio), type = "message", duration = 6)
      else showNotification(.aexp_t("hecho_sin_aviso", folio = res$folio), type = "warning", duration = 10)
    }, ignoreInit = TRUE)

    observeEvent(input$reavisar, {
      s <- sel()
      if (is.null(s) || !isTRUE(puede())) return()
      res <- tryCatch(asesor_export_reavisar(s$folio, quien(), ahora = ahora()),
                      asesor_export_error = function(e) e, error = function(e) e)
      version(version() + 1L)
      if (inherits(res, "asesor_export_error")) return(showNotification(.aexp_t(paste0("error.", res$codigo)), type = "warning", duration = 7))
      if (inherits(res, "error")) {
        message("[asesor_export] aviso no reenviado: ", .aex_sin_llave(conditionMessage(res)))
        return(showNotification(.aexp_t("error.guardar"), type = "warning", duration = 7))
      }
      if (isTRUE(res)) showNotification(.aexp_t("reavisado", folio = s$folio), type = "message", duration = 6)
      else showNotification(.aexp_t("aviso_fallo"), type = "warning", duration = 8)
    }, ignoreInit = TRUE)

    # ── Part 3a: the review (top tier only) ─────────────────────────────────
    fila_rev <- reactive({
      f <- revisando(); d <- datos()
      if (is.null(f) || is.null(d)) return(NULL)
      r <- d[d$folio %in% f, , drop = FALSE]
      if (nrow(r) == 1L) r else NULL
    })
    cerrar_rev <- function() { revisando(NULL); panel(""); visor$cerrar() }
    observeEvent(input$revisar, {
      s <- sel()
      if (is.null(s) || !isTRUE(puede_aprobar())) return()
      d <- datos(); f <- d[d$folio %in% s$folio, , drop = FALSE]
      if (nrow(f) != 1L) return()
      bytes <- tryCatch(asesor_export_pdf_leer(f), asesor_export_error = function(e) e, error = function(e) e)
      if (inherits(bytes, "asesor_export_error"))
        return(showNotification(.aexp_t(paste0("error.", bytes$codigo)), type = "error", duration = 8))
      if (inherits(bytes, "error")) {
        message("[asesor_export] PDF no leido: ", .aex_sin_llave(conditionMessage(bytes)))
        return(showNotification(.aexp_t("lectura_fallida"), type = "error", duration = 8))
      }
      revisando(f$folio); panel("")
      visor$abrir(NULL, traer = function() list(bytes = bytes, ext = "pdf", nombre = paste0(f$folio, ".pdf")), descargable = FALSE)
    }, ignoreInit = TRUE)
    observeEvent(input$cerrar_revision, cerrar_rev(), ignoreInit = TRUE)
    # The designation as it is NOW in the client's register (strict).
    designacion <- reactive({
      f <- fila_rev(); if (is.null(f)) return(NULL)
      tryCatch({
        a <- asesor_autorizados_vigentes(asesor_autorizados_leer(f$client_id))
        a[a$id %in% f$autorizado_id, , drop = FALSE]
      }, error = function(e) "fallo")
    })
    output$revision <- renderUI({
      f <- fila_rev()
      if (is.null(f) || !isTRUE(puede_aprobar())) return(NULL)
      invalidateLater(60000)
      dato <- function(k, v) tags$tr(tags$th(class = "pe-3 fw-normal text-muted", .aexp_t(k)), tags$td(v))
      a <- designacion()
      des <- if (identical(a, "fallo")) div(class = "alert alert-warning py-1 px-2 small", .aexp_t("designacion_fallida"))
             else if (!is.data.frame(a) || nrow(a) != 1L) div(class = "alert alert-danger py-1 px-2 small", .aexp_t("designacion_revocada"))
             else div(class = "small", .aexp_t("designacion_vigente", nombre = a$nombre, cargo = a$cargo, correo = a$correo,
                                               telefono = a$telefono, por = a$designada_por))
      listo <- asesor_export_listo_en(f)
      falta <- if (is.na(listo)) NA_real_ else as.numeric(difftime(listo, ahora(), units = "mins"))
      # «Enviar» only with the wait over and the person who signed still live.
      se_envia <- identical(f$estado, "recibida") && !is.na(falta) && falta <= 0 && is.data.frame(a) && nrow(a) == 1L
      espera <- if (is.na(listo)) .aexp_t("espera_sin_aviso") else {
        if (falta <= 0) .aexp_t("espera_lista")
        else .aexp_t("espera_faltan", h = floor(falta / 60), m = ceiling(falta %% 60))
      }
      div(class = "border rounded p-2 mt-2",
        div(class = "row g-3",
          div(class = "col-lg-6", tags$h6(.aexp_t("revision_pdf")), visor_documento_ui(ns("visor"))),
          div(class = "col-lg-6",
            tags$h6(.aexp_t("revision_capturado")),
            tags$table(class = "table table-sm small mb-2", tags$tbody(
              dato("col_folio", f$folio), dato("col_cliente", f$client_id),
              dato("col_persona", paste0(f$autorizado_nombre, " (", f$autorizado_correo, ")")),
              dato("col_que", .aexp_t(paste0("que_corto.", f$que))),
              dato("col_periodo", paste(format(as.Date(f$desde)), "–", format(as.Date(f$hasta)))),
              dato("col_usuarios", if (identical(f$usuarios, "*")) .aexp_t("usuarios_todos_texto") else f$usuarios),
              dato("col_subida_por", f$subida_por), dato("col_huella", tags$code(class = "small", f$solicitud_sha256)))),
            tags$h6(.aexp_t("revision_designacion")), des,
            div(class = "small mt-2 mb-2", espera,
              if (!is.na(f$espera_motivo)) div(class = "text-muted", .aexp_t("espera_acortada", horas = f$espera_horas,
                                                                              por = f$espera_acortada_por, motivo = f$espera_motivo))),
            div(class = "d-flex gap-2 flex-wrap",
              if (se_envia) actionButton(ns("enviar"), .aexp_t("enviar"), class = "btn btn-sm btn-primary"),
              if (!is.na(listo) && !se_envia) actionButton(ns("acortar"), .aexp_t("acortar"), class = "btn btn-sm btn-outline-secondary"),
              actionButton(ns("rechazar"), .aexp_t("rechazar"), class = "btn btn-sm btn-outline-danger"),
              actionButton(ns("cerrar_revision"), .aexp_t("cerrar_revision"), class = "btn btn-sm btn-outline-secondary")),
            uiOutput(ns("panel_ui")))))
    })
    observeEvent(input$acortar, if (isTRUE(puede_aprobar())) panel("acortar"), ignoreInit = TRUE)
    observeEvent(input$rechazar, if (isTRUE(puede_aprobar())) panel("rechazar"), ignoreInit = TRUE)
    observeEvent(input$enviar, if (isTRUE(puede_aprobar())) panel("enviar"), ignoreInit = TRUE)
    output$panel_ui <- renderUI({
      switch(panel(),
        acortar = div(class = "border-top pt-2 mt-2",
          hd_numero_input(ns("acortar_horas"), .aexp_t("acortar_horas"), formato = "entero",
                          value = .asesor_export_espera_min_h(), min = .asesor_export_espera_min_h(),
                          max = .asesor_export_espera_h() - 1, step = 1, width = "260px"),
          textAreaInput(ns("acortar_motivo"), .aexp_t("acortar_motivo"), rows = 2, width = "100%"),
          actionButton(ns("acortar_si"), .aexp_t("acortar_confirmar"), class = "btn btn-sm btn-primary")),
        rechazar = div(class = "border-top pt-2 mt-2",
          textAreaInput(ns("rechazar_motivo"), .aexp_t("rechazar_motivo"), rows = 2, width = "100%"),
          actionButton(ns("rechazar_si"), .aexp_t("rechazar_confirmar"), class = "btn btn-sm btn-danger")),
        enviar = {
          a <- designacion()
          if (!is.data.frame(a) || nrow(a) != 1L) NULL
          else div(class = "border-top pt-2 mt-2",
            p(class = "small mb-2", .aexp_t("enviar_a", nombre = a$nombre, correo = a$correo)),
            p(class = "small text-muted mb-2", .aexp_t("enviar_nota")),
            actionButton(ns("enviar_si"), .aexp_t("enviar_confirmar"), class = "btn btn-sm btn-primary"))
        },
        NULL)
    })
    aviso_error <- function(res) {
      if (inherits(res, "asesor_export_error")) return(showNotification(.aexp_t(paste0("error.", res$codigo)), type = "warning", duration = 8))
      message("[asesor_export] ", .aex_sin_llave(conditionMessage(res)))
      showNotification(.aexp_t("error.guardar"), type = "warning", duration = 8)
    }
    observeEvent(input$acortar_si, {
      f <- fila_rev()
      if (is.null(f) || !isTRUE(puede_aprobar()) || !identical(panel(), "acortar")) return()
      # Shortening the wait brings the sending closer: a fresh credential.
      if (!credencial_fresca(session, "acortar_espera_asesor", "acortar_si")) return()
      h <- input$acortar_horas
      res <- tryCatch(asesor_export_acortar(f$folio, h, input$acortar_motivo, quien(), ahora = ahora()),
                      asesor_export_error = function(e) e, error = function(e) e)
      if (inherits(res, "error")) return(aviso_error(res))
      panel(""); version(version() + 1L)
      showNotification(.aexp_t("hecho_acortar", folio = f$folio, horas = h), type = "message", duration = 6)
    }, ignoreInit = TRUE)
    observeEvent(input$rechazar_si, {
      f <- fila_rev()
      if (is.null(f) || !isTRUE(puede_aprobar()) || !identical(panel(), "rechazar")) return()
      res <- tryCatch(asesor_export_rechazar(f$folio, input$rechazar_motivo, quien(), ahora = ahora()),
                      asesor_export_error = function(e) e, error = function(e) e)
      if (inherits(res, "error")) return(aviso_error(res))
      cerrar_rev(); version(version() + 1L)
      if (isTRUE(res)) showNotification(.aexp_t("hecho_rechazar", folio = f$folio), type = "message", duration = 6)
      else showNotification(.aexp_t("rechazo_sin_aviso", folio = f$folio), type = "warning", duration = 10)
    }, ignoreInit = TRUE)

    # Sending is approving: a fresh credential. asesor_export_enviar() reads
    # the register again: the address is the one live at this click.
    observeEvent(input$enviar_si, {
      f <- fila_rev()
      if (is.null(f) || !isTRUE(puede_aprobar()) || !identical(panel(), "enviar")) return()
      if (!credencial_fresca(session, "enviar_export_asesor", "enviar_si")) return()
      res <- tryCatch(asesor_export_enviar(f$folio, quien(), ahora = ahora(), zona = zona_navegador(session)),
                      asesor_export_error = function(e) e, error = function(e) e)
      if (inherits(res, "error")) { panel(""); version(version() + 1L); return(aviso_error(res)) }
      version(version() + 1L)
      if (isTRUE(res$ok)) {
        cerrar_rev()
        showNotification(.aexp_t("hecho_enviar", folio = f$folio), type = "message", duration = 8)
      } else {
        panel("")
        showNotification(.aexp_t("envio_fallido", folio = f$folio, error = res$error), type = "error", duration = 12)
      }
    }, ignoreInit = TRUE)

    list(datos = datos, version = version, revisando = revisando)
  })
}
