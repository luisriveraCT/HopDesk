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
    uiOutput(ns("form")))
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

# puede(): the session's staff key (reactive). quien(): its user. clientes():
# named vector of the clients it may see. activo(): the tab is open.
# usuarios_de(cid): a client's accounts (for «algunos usuarios»).
asesor_exportaciones_server <- function(id, puede, quien, clientes, activo,
                                        usuarios_de = function(cid) auth_load_usuarios(client_id = cid),
                                        hoy = function() hoy_usuario(), ahora = function() Sys.time()) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    version <- reactiveVal(0L)
    abierto <- reactiveVal(FALSE)
    error   <- reactiveVal("")
    vivo <- reactive(isTRUE(activo()) && isTRUE(puede()))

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
        if (!isTRUE(abierto())) actionButton(ns("nueva"), .aexp_t("nueva"), class = "btn btn-sm btn-primary"),
        if (!is.null(s) && identical(s$estado, "recibida") && !isTRUE(s$avisada))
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

    list(datos = datos, version = version)
  })
}
