# =============================================================================
# R/panorama_historial_module.R — Panorama › "Todo el historial" (T95c)
# =============================================================================
# Everything the user could see in Panorama, one month at a time (hd_table,
# class C: the same as the other logs), with what expired and what they took
# off their view, each row with its state "for me" (panorama_historial(),
# R/panorama_datos.R). Withdrawn ones only for their author or a moderator
# (avisos_visibles(historial = TRUE), R/avisos.R). The live file
# (avisos/avisos.rds) holds 13 months; T95d: when the reader goes back to a
# month of the window's start or before it, the archived years
# (avisos/historial/<año>.rds, R/avisos_archivo.R) are read once per session
# and go through the same filter. Archived rows offer no action.
#
# One action: "Volver a mostrar" (the catalog's "reactivar") on discarded
# rows. A client user: avisos_restaurar() (logged restaurar_aviso with its
# event). Staff inside a client (ver-como or a jump): only in their session,
# the same desc_sesion as the feed -- never the client's data.
#
# Mounted lazily by panoramaServer the first time it is opened, so the
# fixtures that load Panorama in parts never need this file (T120's lesson).
# =============================================================================

panoramaHistorialUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "pan-historial",
    shiny::div(class = "pan-publicar-cabeza",
      shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "pan-boton pan-boton--claro",
        onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("volver")),
        "← ", tr("panorama.historial.volver")),
      shiny::div(class = "pan-kicker", tr("panorama.historial.titulo"))),
    shiny::p(class = "pan-meta", tr("panorama.historial.explica")),
    shiny::div(class = "pan-tarjeta", hd_table_ui(ns("tabla"))))
}

# desc_sesion: the feed's reactiveVal of ids discarded in this session (staff).
# soy_staff, al_volver, al_cambiar: functions; abierta, visita, tz: reactives.
panoramaHistorialServer <- function(id, shared, abierta, al_volver, desc_sesion, soy_staff, visita,
                                    al_cambiar = function() NULL, tz = shiny::reactive("UTC")) {
  shiny::moduleServer(id, function(input, output, session) {
    cid <- shiny::reactive(tryCatch(shared$effective_client_id(), error = function(e) NULL))
    usr <- shiny::reactive(tryCatch(shared$usuario(), error = function(e) NULL))
    version <- shiny::reactiveVal(0L)
    anteriores <- shiny::reactiveVal(NULL)   # T95d: the archived years' rows, once read
    shiny::observeEvent(input$volver, al_volver(), ignoreInit = TRUE)

    filas <- shiny::reactive({
      version()
      vacia <- panorama_historial(NULL, NULL)
      if (!isTRUE(abierta())) return(vacia)
      c <- cid(); u <- usr()
      if (is.null(c) || !nzchar(c) || is.null(u)) return(vacia)
      # A failed read stop()s: the table shows its "could not load" notice,
      # never an empty history that looks like nothing ever happened.
      ant <- anteriores()
      if (is.null(ant)) {
        v <- avisos_visibles(c, u, propios = TRUE, historial = TRUE)
        return(panorama_historial(v, u$user, visita(), desc_sesion(), nivel = u$tier, tz = tz()))
      }
      # T95d: the live file plus the archived years (the live copy wins on a
      # repeated id), through the same filter.
      viva <- avisos_leer(c)
      solo_archivo <- setdiff(ant$id, viva$id)
      df <- dplyr::bind_rows(viva, ant[ant$id %in% solo_archivo, , drop = FALSE])
      v <- avisos_visibles(c, u, df = df, propios = TRUE, historial = TRUE)
      out <- panorama_historial(v, u$user, visita(), desc_sesion(), nivel = u$tier, tz = tz())
      out$.acciones[out$id %in% solo_archivo] <- ""   # archived: nothing to restore
      out
    })

    tipo_mapa <- list(
      com = list(texto = "panorama.feed.chip.com", tono = "info"),
      sol = list(texto = "panorama.feed.chip.sol", tono = "morado"),
      req = list(texto = "panorama.feed.chip.req", tono = "aviso"),
      ale = list(texto = "panorama.feed.chip.ale", tono = "peligro"),
      act = list(texto = "panorama.feed.chip.act", tono = "neutro"))
    estado_tono <- c(retirado = "peligro", descartado = "neutro", hecho = "exito", vencido = "aviso",
                     nuevo = "info", visto = "neutro")
    estado_mapa <- lapply(stats::setNames(PANORAMA_HIST_ESTADOS, PANORAMA_HIST_ESTADOS), function(e)
      list(texto = paste0("panorama.historial.estado.", e), tono = estado_tono[[e]]))
    tabla <- hd_table_server(
      "tabla", tabla = "avisos_historial", datos = filas,
      columnas = list(
        col_fecha_hora("cuando", "panorama.historial.col.fecha"),
        col_insignia("tipo", "panorama.historial.col.tipo", mapa = tipo_mapa),
        col_texto("titulo", "panorama.historial.col.titulo"),
        col_texto("de", "panorama.historial.col.de"),
        col_texto("para", "panorama.historial.col.para"),
        col_insignia("estado", "panorama.historial.col.estado", mapa = estado_mapa),
        col_texto("detalle", "panorama.historial.col.detalle"),
        col_numero("veces", "panorama.historial.col.veces")),
      filtros = list(list(campo = "tipo"), list(campo = "de"), list(campo = "estado")),
      periodo = list(campo = "dia", inicial = hoy_usuario(session)),   # the reader's today (R/zona.R)
      acciones_fila = "reactivar",   # "Volver a mostrar"; .acciones shows it on discarded rows only
      vacio = "panorama.historial.vacio")

    # T95d: the first time the month shown is the live window's first month
    # or earlier, read the archived years (once per session). A failed read
    # says so and is tried again on the next month change.
    shiny::observeEvent(tabla$periodo(), {
      if (!is.null(anteriores())) return()
      m <- tabla$periodo(); c <- cid()
      if (is.null(m) || is.null(c) || !nzchar(c)) return()
      # A fixture that loads Panorama by pieces may not have R/avisos_archivo.R.
      if (!exists("avisos_historial_anios", mode = "function") || !exists(".avisos_limite", mode = "function")) return()
      if (m > format(.avisos_limite(Sys.time()), "%Y-%m")) return()   # its own zone (UMBRAL_TZ)
      r <- tryCatch(avisos_historial_anios(c), error = function(e) e)
      if (inherits(r, "error")) {
        shiny::showNotification(tr("panorama.historial.error_anteriores"), type = "error"); return()
      }
      anteriores(r)
    }, ignoreInit = TRUE)

    # "Volver a mostrar". The ids come from the browser: only rows this
    # server drew as discarded for this user are taken.
    shiny::observeEvent(tabla$accion(), {
      a <- tabla$accion()
      if (!identical(a$accion, "reactivar") || !length(a$ids)) return()
      c <- cid(); u <- usr(); if (is.null(c) || is.null(u)) return()
      f <- filas()
      ids <- intersect(as.character(a$ids), f$id[f$estado %in% "descartado"])
      if (soy_staff()) {
        # Staff inside a client: only what they took off in this session.
        ids <- intersect(ids, desc_sesion())
        if (!length(ids)) return()
        desc_sesion(setdiff(desc_sesion(), ids))
      } else {
        if (!length(ids)) return()
        r <- tryCatch(avisos_restaurar(c, ids, u$user, home = tryCatch(shared$home_client_id(), error = function(e) NULL)),
                      error = function(e) e)
        if (inherits(r, "error")) {
          shiny::showNotification(tr("comun.error_guardar"), type = "error"); return()
        }
        ids <- r
        if (!length(ids)) return()
      }
      version(version() + 1L)
      al_cambiar()
      shiny::showNotification(tr_n("panorama.historial.restaurado", length(ids)), type = "message", duration = 4)
    }, ignoreInit = TRUE)

    invisible(list(filas = filas))
  })
}
