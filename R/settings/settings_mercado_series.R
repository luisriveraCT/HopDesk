# =============================================================================
# R/settings/settings_mercado_series.R -- «Series de mercado» (piece 3 of the
# list without Yahoo, tablas/tareas/SERIES_MERCADO_pantalla_paso0.md): the
# HopDesk staff adds a public market series by its code.
#
# STAFF ONLY, by an internal permission (can_manage_market_series,
# R/permisos.R): a client session never has it (permisos_resueltos() turns
# internal keys off for a client tier), so the hub never draws the button
# (R/settings/settings_hub.R), this panel never renders, its table never
# travels (HD_ARCHIVOS_PERMISO, R/tier_registry.R), and every observer checks
# puede() again before writing -- an input sent by hand does nothing.
#
# The source is asked in a child process (R/mercado_series.R,
# mercado_extra_revisar()): the session never waits on the network. One
# child at a time per session; a later() tick every second picks up its
# result, and one past MERCADO_EXTRA_TOPE_SEG is killed.
# =============================================================================

# Fail-closed: a user whose permisos cannot be read cannot add.
.mser_puede_usuario <- function(usuario)
  isTRUE(tryCatch(puede(usuario, "can_manage_market_series"), error = function(e) FALSE))
.mser_puede <- function(shared)
  .mser_puede_usuario(tryCatch(shared$usuario(), error = function(e) NULL))

# The hub's button (NULL without the permission: not in the DOM at all).
mercado_series_boton_hub <- function(usuario) {
  if (!.mser_puede_usuario(usuario)) return(NULL)
  actionButton("stg_btn_mercado_series",
    tagList(icon("chart-line"), " ", tr("tablas.ajustes.mercado_series.boton")),
    class = "btn btn-sm btn-outline-secondary text-start w-100")
}

.mser_fuentes <- function() stats::setNames(MERCADO_EXTRA_FUENTES,
  vapply(MERCADO_EXTRA_FUENTES, function(f) tr(paste0("tablas.ajustes.mercado_series.fuente_", f)), character(1)))

.mser_panel_ui <- function() {
  tagList(
    tags$h6(class = "fw-semibold mb-1", tr("tablas.ajustes.mercado_series.titulo")),
    tags$p(class = "small text-muted mb-2", tr("tablas.ajustes.mercado_series.ayuda")),
    uiOutput("mser_estado"),
    hd_table_ui("mercado_series_t", alto = "38vh"),
    div(class = "d-flex flex-wrap gap-2 align-items-end mt-2",
      div(selectInput("mser_fuente", tr("tablas.ajustes.mercado_series.fuente"), choices = .mser_fuentes(),
                      selected = "fred", width = "230px")),
      div(textInput("mser_codigo", tr("tablas.ajustes.mercado_series.codigo"),
                    placeholder = tr("tablas.ajustes.mercado_series.codigo_ejemplo"), width = "340px")),
      actionButton("mser_revisar", tagList(icon("magnifying-glass"), " ", tr("tablas.ajustes.mercado_series.revisar")),
                   class = "btn btn-sm btn-outline-primary")),
    uiOutput("mser_revision"),
    div(class = "d-flex flex-wrap gap-2 mt-2",
      actionButton("mser_desactivar", tagList(icon("ban"), " ", tr("tablas.ajustes.mercado_series.desactivar")),
                   class = "btn btn-sm btn-outline-danger"))
  )
}

.mser_columnas <- function() list(
  col_texto("id", "tablas.ajustes.mercado_series.col_id"),
  col_texto("fuente_nombre", "tablas.ajustes.mercado_series.col_fuente"),
  col_texto("codigo", "tablas.ajustes.mercado_series.col_codigo"),
  col_texto("titulo", "tablas.ajustes.mercado_series.col_titulo"),
  col_texto("frecuencia_nombre", "tablas.ajustes.mercado_series.col_frecuencia"),
  col_texto("unidad", "tablas.ajustes.mercado_series.col_unidad"),
  col_insignia("origen", "tablas.ajustes.mercado_series.col_origen", mapa = list(
    codigo      = list(texto = "tablas.ajustes.mercado_series.origen_codigo",      tono = "neutro"),
    agregada    = list(texto = "tablas.ajustes.mercado_series.origen_agregada",    tono = "exito"),
    desactivada = list(texto = "tablas.ajustes.mercado_series.origen_desactivada", tono = "aviso")))
)

# The table's rows: every series of the code's catalog (one per id, its
# primary source) and every added one. NULL `extra` = the added ones could
# not be read (the screen says so; the code's rows still show).
mercado_series_filas <- function(extra) {
  base <- MERCADO_CATALOGO[order(MERCADO_CATALOGO$prioridad), , drop = FALSE]
  base <- base[!duplicated(base$id), , drop = FALSE]
  nombre_fuente <- function(f) vapply(f, function(x) {
    clave <- paste0("tablas.ajustes.mercado_series.fuente_", x)
    t <- tr(clave); if (identical(t, clave)) x else t
  }, character(1), USE.NAMES = FALSE)
  nombre_frec <- function(f) vapply(f, function(x) tr(paste0("tablas.ajustes.mercado_series.frecuencia_", x)),
                                    character(1), USE.NAMES = FALSE)
  a <- data.frame(id = base$id, fuente = base$fuente, codigo = base$codigo, titulo = NA_character_,
                  frecuencia = base$frecuencia, unidad = base$unidad, origen = "codigo", stringsAsFactors = FALSE)
  if (is.data.frame(extra) && nrow(extra))
    a <- rbind(a, data.frame(id = extra$id, fuente = extra$fuente, codigo = extra$codigo, titulo = extra$titulo,
                             frecuencia = extra$frecuencia, unidad = extra$unidad,
                             origen = ifelse(extra$activa, "agregada", "desactivada"), stringsAsFactors = FALSE))
  a$fuente_nombre <- nombre_fuente(a$fuente)
  a$frecuencia_nombre <- nombre_frec(a$frecuencia)
  a
}

settings_mercado_series_observer <- function(input, output, session, shared) {
  version  <- reactiveVal(0L)
  revision <- reactiveVal(NULL)    # list(fuente, codigo, resultado) of the last «Revisar»
  trabajo  <- reactiveVal(NULL)    # the running child: list(tipo, job, inicio, ...)
  lectura_ok <- reactiveVal(TRUE)
  usuario_actual <- function() tryCatch(shared$current_user(), error = function(e) "system")
  evento <- function(accion, descripcion, metadata = list())
    list(usuario = usuario_actual(), modulo = "ajustes", accion = accion, descripcion = descripcion,
         metadata = metadata, home = tryCatch(shared$home_client_id(), error = function(e) NULL))
  avisar_error <- function(e)
    showNotification(if (inherits(e, "mercado_error")) tr(e$clave)
                     else tr("tablas.ajustes.mercado_series.error_guardar", error = conditionMessage(e)),
                     type = "error", duration = 6)

  filas <- reactive({
    version()
    if (!.mser_puede(shared)) return(mercado_series_filas(NULL)[0, , drop = FALSE])
    extra <- tryCatch(mercado_extra_refrescar(), error = function(e) NULL)
    lectura_ok(!is.null(extra))
    mercado_series_filas(extra)
  })
  t_mser <- hd_table_server("mercado_series_t", tabla = "mercado_series", datos = filas,
                            columnas = .mser_columnas(), piezas = c("sel_fila", "buscar"),
                            vacio = "tablas.ajustes.mercado_series.vacio")

  observeEvent(input$stg_btn_mercado_series, {
    if (!.mser_puede(shared)) return()
    revision(NULL)
    version(version() + 1L)
    output$settings_panel <- renderUI({ if (.mser_puede(shared)) .mser_panel_ui() })
  }, ignoreInit = TRUE)

  output$mser_estado <- renderUI({
    version()
    if (!.mser_puede(shared) || isTRUE(lectura_ok())) return(NULL)
    tags$div(class = "alert alert-warning py-1 px-2 small mb-2", tr("tablas.ajustes.mercado_series.lectura_fallida"))
  })

  # A child at a time: picks up its result every second.
  observe({
    tr_ <- trabajo()
    req(tr_)
    invalidateLater(1000)
    vivo <- isTRUE(tryCatch(tr_$job$is_alive(), error = function(e) FALSE))
    if (vivo && as.numeric(difftime(Sys.time(), tr_$inicio, units = "secs")) <= MERCADO_EXTRA_TOPE_SEG) return()
    if (vivo) tryCatch(tr_$job$kill(), error = function(e) NULL)
    r <- if (vivo) NULL else .mercado_resultado_hijo(tr_$job)
    trabajo(NULL)
    if (identical(tr_$tipo, "revisar")) {
      revision(list(fuente = tr_$fuente, codigo = tr_$codigo,
                    resultado = r %||% .mercado_extra_resultado("falla")))
      return()
    }
    # tipo "cargar": the history the child brought, written here.
    if (is.null(r) || !identical(r$status, "ok")) {
      showNotification(tr("tablas.ajustes.mercado_series.carga_fallo", id = tr_$id), type = "warning", duration = 8)
      return()
    }
    n <- tryCatch(mercado_serie_agregar(tr_$id, data.frame(fecha = r$filas$fecha, valor = r$filas$valor,
                                                           fuente = r$filas$fuente, obtenido_en = tr_$obtenido)),
                  error = function(e) NA_integer_)
    if (is.na(n)) showNotification(tr("tablas.ajustes.mercado_series.carga_fallo", id = tr_$id), type = "warning", duration = 8)
    else showNotification(tr("tablas.ajustes.mercado_series.cargada", id = tr_$id, n = n), type = "message", duration = 6)
  })

  observeEvent(input$mser_revisar, {
    if (!.mser_puede(shared)) return()   # silent: a client never learns the permission's name
    if (!is.null(trabajo())) { showNotification(tr("tablas.ajustes.mercado_series.ocupado"), type = "warning"); return() }
    fuente <- as.character(input$mser_fuente %||% "")[1]
    codigo <- mercado_extra_normalizar(input$mser_codigo)
    if (!mercado_extra_codigo_valido(fuente, codigo)) {
      revision(list(fuente = fuente, codigo = codigo, resultado = .mercado_extra_resultado("codigo")))
      return()
    }
    job <- mercado_extra_lanzar(.mercado_extra_hijo_revisar,
                                list(archivos = .mercado_extra_archivos_hijo(), fuente = fuente, codigo = codigo))
    if (is.null(job)) { revision(list(fuente = fuente, codigo = codigo, resultado = .mercado_extra_resultado("falla"))); return() }
    revision(list(fuente = fuente, codigo = codigo, resultado = NULL))   # «revisando...»
    trabajo(list(tipo = "revisar", job = job, inicio = Sys.time(), fuente = fuente, codigo = codigo))
  }, ignoreInit = TRUE)

  output$mser_revision <- renderUI({
    rv <- revision()
    if (is.null(rv) || !.mser_puede(shared)) return(NULL)
    r <- rv$resultado
    if (is.null(r)) return(tags$p(class = "small text-muted mt-2", tr("tablas.ajustes.mercado_series.revisando")))
    if (!identical(r$estado, "ok"))
      return(tags$div(class = "alert alert-warning py-1 px-2 small mt-2",
                      tr(paste0("tablas.ajustes.mercado_series.estado_", r$estado), licencia = r$licencia %||% "")))
    dato <- function(clave, valor) tags$li(tags$span(class = "fw-semibold", tr(clave)), " ",
                                           if (is.null(valor) || is.na(valor)) "-" else as.character(valor))
    tags$div(class = "border rounded p-2 mt-2 small",
      tags$ul(class = "list-unstyled mb-2",
        dato("tablas.ajustes.mercado_series.col_titulo", r$titulo),
        dato("tablas.ajustes.mercado_series.col_frecuencia", tr(paste0("tablas.ajustes.mercado_series.frecuencia_", r$frecuencia))),
        dato("tablas.ajustes.mercado_series.col_unidad", r$unidad),
        dato("tablas.ajustes.mercado_series.ultimo", if (is.na(r$ultimo)) NA else format(r$ultimo)),
        dato("tablas.ajustes.mercado_series.licencia",
             if (identical(rv$fuente, "fred")) r$licencia else tr(paste0("tablas.ajustes.mercado_series.licencia_", rv$fuente)))),
      actionButton("mser_agregar", tagList(icon("plus"), " ", tr("tablas.ajustes.mercado_series.agregar")),
                   class = "btn btn-sm btn-primary"))
  })

  observeEvent(input$mser_agregar, {
    if (!.mser_puede(shared)) return()   # silent: a client never learns the permission's name
    rv <- revision()
    if (is.null(rv) || is.null(rv$resultado) || !identical(rv$resultado$estado, "ok")) return()
    if (!is.null(trabajo())) { showNotification(tr("tablas.ajustes.mercado_series.ocupado"), type = "warning"); return() }
    fila <- mercado_extra_fila(rv$fuente, rv$codigo, rv$resultado, por = usuario_actual())
    tryCatch({
      modificar_mercado_extra_agregar(fila, evento = evento("mercado_serie_agregar",
        sprintf("Serie de mercado agregada: %s (%s %s)", fila$id, rv$fuente, fila$codigo), list(id = fila$id)))
      revision(NULL)
      updateTextInput(session, "mser_codigo", value = "")
      version(version() + 1L)
      job <- mercado_extra_lanzar(.mercado_extra_hijo_cargar,
                                  list(archivos = .mercado_extra_archivos_hijo(), fila = fila, hoy = format(hoy_en())))
      if (is.null(job)) showNotification(tr("tablas.ajustes.mercado_series.carga_fallo", id = fila$id), type = "warning", duration = 8)
      else {
        trabajo(list(tipo = "cargar", job = job, inicio = Sys.time(), id = fila$id,
                     obtenido = format(Sys.time(), tz = "UTC", "%Y-%m-%dT%H:%M:%SZ")))
        showNotification(tr("tablas.ajustes.mercado_series.agregada", id = fila$id), type = "message", duration = 6)
      }
    }, error = avisar_error)
  }, ignoreInit = TRUE)

  observeEvent(input$mser_desactivar, {
    if (!.mser_puede(shared)) return()   # silent: a client never learns the permission's name
    f <- filas()
    ids <- f$id[f$id %in% t_mser$seleccion() & f$origen == "agregada"]
    if (!length(ids)) { showNotification(tr("tablas.ajustes.mercado_series.desactivar_nada"), type = "warning"); return() }
    tryCatch({
      for (i in ids) modificar_mercado_extra_desactivar(i, evento = evento("mercado_serie_desactivar",
        sprintf("Serie de mercado desactivada: %s", i), list(id = i)))
      version(version() + 1L)
      showNotification(tr("tablas.ajustes.mercado_series.desactivadas", n = length(ids)), type = "message", duration = 4)
    }, error = function(e) { version(version() + 1L); avisar_error(e) })
  }, ignoreInit = TRUE)

  invisible(NULL)
}
