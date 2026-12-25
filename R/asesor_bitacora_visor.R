# =============================================================================
# R/asesor_bitacora_visor.R -- «Bitácora del asesor», the screen that reads
# the advisor's conversation log (E2_asesor_contexto_bitacora_paso0.md §2.3,
# approved by Luis 2026-12-25; paso 1, part 2b).
#
# A staff tab in Usuarios. Only a session whose OWN staff permissions hold
# can_read_asesor_bitacora (the top tier at the start; never "ver como")
# reads anything, and the server asks again on every read. The client
# selector offers the active clients and «HopDesk (interno)», where the
# Staff advisor saves its conversations. A month's index is a table with no
# text; selecting a row opens that conversation, and only that one reaches
# the browser: as the person saw it, and its coded copy in another tab.
# No export and no row copy (hd_registro: asesor_bitacora_indice).
#
# Every entry and exit (with its duration) and every conversation opened is
# logged as class S with home hd-admin: the client sees none of it (Luis,
# 2026-12-25 PM). Temporary access for other staff, the watermark, the
# signature on copied text and blocked printing come in their own parts.
# =============================================================================

asesor_bitacora_visor_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "mt-3", shiny::uiOutput(ns("cuerpo")))
}

# What the advisor writes as a question's result (R/asesor_module.R) and how
# the index shows it: the errors and the limits each under one label.
.abv_resultados <- function() {
  r <- function(clave, tono) list(texto = paste0("niveles.asesor_bitacora.resultado.", clave), tono = tono)
  list(ok = r("ok", "exito"), rechazo = r("rechazo", "aviso"), incompleta = r("incompleta", "aviso"),
       cancelada = r("cancelada", "neutro"), tope = r("limite", "neutro"), limite_diario = r("limite", "neutro"),
       no_disponible = r("error", "aviso"), error_api = r("error", "aviso"), error_tiempo = r("error", "aviso"),
       error_autenticacion = r("error", "aviso"))
}

.abv_columnas <- function() list(
  col_fecha_hora("fin", "niveles.asesor_bitacora.col_fin"),
  col_texto("usuario", "niveles.asesor_bitacora.col_usuario"),
  col_insignia("resultado", "niveles.asesor_bitacora.col_resultado", mapa = .abv_resultados()),
  col_texto("herramientas", "niveles.asesor_bitacora.col_herramientas"),
  col_numero("usd", "niveles.asesor_bitacora.col_usd", decimales = 4L))

.abv_vacia <- function() data.frame(id = character(), conv_id = character(), n = integer(),
  fin = as.POSIXct(character(), tz = "UTC"), usuario = character(), resultado = character(),
  herramientas = character(), usd = numeric(), stringsAsFactors = FALSE)

# The log's row for this screen: class S, home hd-admin (R/app_audit.R).
.abv_log <- function(quien, accion, cid, descripcion, target_id = NA_character_, metadata = NULL)
  tryCatch(log_action(quien %||% "desconocido", module = "asesor_bitacora", action = accion,
                      description = descripcion, target_id = target_id, metadata = metadata,
                      client_id = cid, viewer_home_client_id = .T87_CASA_STAFF),
           error = function(e) cat(sprintf("[ASESOR] bitacora: registro %s fallido: %s\n", accion, conditionMessage(e)), file = stderr()))

# One question as the person saw it, and its coded copy. Every text is a
# plain text node (escaped), shown with its line breaks.
.abv_pregunta_ui <- function(f) {
  txt <- function(x) shiny::tags$div(class = "abv-texto", style = "white-space: pre-wrap;", as.character(x %||% ""))
  meta <- paste(format(f$fin, "%Y-%m-%d %H:%M", tz = "UTC"), "UTC", "·", f$usuario, "·", f$resultado,
                if (nzchar(f$herramientas %||% "")) paste("·", f$herramientas) else "",
                "·", sprintf("%.4f USD", f$usd %||% 0))
  shiny::tags$div(class = "border rounded p-2 mb-2",
    shiny::tags$div(class = "small text-muted mb-1", sprintf("%d · %s", f$n, meta)),
    bslib::navset_underline(
      bslib::nav_panel(tr("niveles.asesor_bitacora.vista_persona"),
        shiny::tags$div(class = "mt-2",
          shiny::tags$div(class = "fw-semibold small", tr("niveles.asesor_bitacora.pregunta")), txt(f$pregunta),
          shiny::tags$div(class = "fw-semibold small mt-2", tr("niveles.asesor_bitacora.respuesta")), txt(f$respuesta))),
      bslib::nav_panel(tr("niveles.asesor_bitacora.vista_codificada"),
        shiny::tags$div(class = "mt-2",
          shiny::tags$div(class = "fw-semibold small", tr("niveles.asesor_bitacora.pregunta_codificada")), txt(f$pregunta_codificada),
          shiny::tags$div(class = "fw-semibold small mt-2", tr("niveles.asesor_bitacora.copia_api")),
          shiny::tags$pre(class = "small", style = "white-space: pre-wrap; max-height: 40vh; overflow: auto;",
                          as.character(f$api_json %||% ""))))))
}

# puede_leer: reactive, TRUE when the session's OWN staff permissions hold
# can_read_asesor_bitacora. quien: reactive, the user name for the log.
# clientes: reactive, named client ids (name = what the selector shows).
# activo: reactive, TRUE while this tab is the one shown.
asesor_bitacora_visor_server <- function(id, puede_leer, quien, clientes, activo = shiny::reactive(TRUE)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    permitido <- function() isTRUE(tryCatch(puede_leer(), error = function(e) FALSE))
    opciones <- shiny::reactive({
      if (!permitido()) return(character())
      cl <- tryCatch(clientes(), error = function(e) character())
      c(cl, stats::setNames(.T87_CASA_STAFF, tr("niveles.asesor_bitacora.cliente_interno")))
    })
    # A client id from the browser counts only if it is one of the choices.
    cliente <- shiny::reactive({
      c_ <- as.character(input$cliente %||% "")
      if (length(c_) == 1L && nzchar(c_) && c_ %in% opciones()) c_ else NULL
    })
    mes <- shiny::reactive({
      m <- as.character(input$mes %||% "")
      if (length(m) == 1L && m %in% asesor_bitacora_meses()) m else NULL
    })

    output$cuerpo <- shiny::renderUI({
      if (!permitido())
        return(shiny::tags$div(class = "text-muted small mt-2", tr("niveles.asesor_bitacora.requiere_permiso")))
      op <- opciones()
      shiny::tagList(
        shiny::tags$h6(class = "fw-semibold mb-2", tr("niveles.asesor_bitacora.titulo")),
        shiny::tags$div(class = "d-flex flex-wrap gap-2 align-items-end",
          shiny::selectInput(ns("cliente"), tr("niveles.asesor_bitacora.cliente"), choices = op, selected = op[[1]]),
          shiny::selectInput(ns("mes"), tr("niveles.asesor_bitacora.mes"), choices = asesor_bitacora_meses())),
        shiny::uiOutput(ns("estado")),
        hd_table_ui(ns("indice_t"), alto = "30vh"),
        shiny::uiOutput(ns("conversacion")))
    })

    # The month's index. NULL: nothing chosen; "fallo": the read failed.
    indice <- shiny::reactive({
      cid <- cliente(); m <- mes()
      if (is.null(cid) || is.null(m) || !permitido()) return(NULL)
      tryCatch(asesor_bitacora_indice_leer(cid, m), error = function(e) {
        cat(sprintf("[ASESOR] bitacora: indice no leido: cliente=%s mes=%s: %s\n", cid, m, conditionMessage(e)), file = stderr())
        "fallo"
      })
    })
    filas <- shiny::reactive({
      d <- indice()
      if (!is.data.frame(d)) return(.abv_vacia())
      d[, names(.abv_vacia()), drop = FALSE]
    })
    output$estado <- shiny::renderUI({
      if (identical(indice(), "fallo"))
        shiny::tags$div(class = "alert alert-warning py-1 px-2 small mb-2", tr("niveles.asesor_bitacora.lectura_fallida"))
    })
    t_ind <- hd_table_server("indice_t", tabla = "asesor_bitacora_indice", datos = filas, columnas = .abv_columnas(),
                             piezas = c("sel_fila"), vacio = "niveles.asesor_bitacora.vacio")

    # ── Entry and exit (class S, with the time on screen) ────────────────────
    visita <- NULL
    cerrar_visita <- function() {
      if (is.null(visita)) return(invisible())
      seg <- round(as.numeric(difftime(Sys.time(), visita$t0, units = "secs")))
      .abv_log(visita$quien, "asesor_bitacora_salir", visita$cid,
               tr("niveles.asesor_bitacora.log.salir", segundos = seg), metadata = list(duracion_s = seg))
      visita <<- NULL
    }
    shiny::observe({
      a <- isTRUE(activo()); cid <- cliente(); p <- permitido()
      shiny::isolate({
        if (!is.null(visita) && (!a || !p || !identical(visita$cid, cid))) cerrar_visita()
        if (a && p && !is.null(cid) && is.null(visita)) {
          visita <<- list(cid = cid, quien = quien(), t0 = Sys.time())
          .abv_log(visita$quien, "asesor_bitacora_entrar", cid, tr("niveles.asesor_bitacora.log.entrar"))
        }
      })
    })
    session$onSessionEnded(function() shiny::isolate(cerrar_visita()))

    # ── One conversation, on selecting a row ─────────────────────────────────
    abierta <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(cliente(), mes()), abierta(NULL), ignoreInit = TRUE)
    shiny::observeEvent(t_ind$seleccion(), {
      s <- t_ind$seleccion(); f <- filas(); cid <- cliente(); m <- mes()
      if (!length(s) || is.null(cid) || is.null(m)) return()
      if (!permitido()) { abierta(NULL); return() }
      i <- which(f$id == s[1]); if (!length(i)) return()
      conv_id <- f$conv_id[i[1]]
      d <- tryCatch(asesor_bitacora_conversacion_leer(cid, m, conv_id), error = function(e) {
        cat(sprintf("[ASESOR] bitacora: conversacion no leida: cliente=%s conversacion=%s: %s\n", cid, conv_id, conditionMessage(e)),
            file = stderr())
        NULL
      })
      if (is.null(d)) { abierta("fallo"); return() }
      abierta(list(d = d, n = f$n[i[1]]))
      .abv_log(quien(), "asesor_bitacora_abrir", cid, tr("niveles.asesor_bitacora.log.abrir", preguntas = nrow(d)),
               target_id = conv_id, metadata = list(mes = m, pregunta = f$n[i[1]], preguntas = nrow(d)))
    }, ignoreInit = TRUE)

    output$conversacion <- shiny::renderUI({
      a <- abierta()
      if (is.null(a) || !permitido()) return(NULL)
      if (identical(a, "fallo"))
        return(shiny::tags$div(class = "alert alert-warning py-1 px-2 small mt-2", tr("niveles.asesor_bitacora.conversacion_fallida")))
      shiny::tags$div(class = "mt-3",
        shiny::tags$h6(class = "fw-semibold", tr("niveles.asesor_bitacora.conversacion", preguntas = nrow(a$d))),
        lapply(seq_len(nrow(a$d)), function(k) .abv_pregunta_ui(a$d[k, , drop = FALSE])))
    })

    invisible(list(abierta = abierta, indice = indice))
  })
}
