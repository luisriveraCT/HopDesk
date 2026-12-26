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
# 2026-12-25 PM).
#
# Part 2b-2 (paso 0 §3.3): a faint watermark over the whole screen, «account
# · client · date time» (the account and client from the server, the time
# from the browser, every minute; it takes no clicks and prints too), and a
# signature line added to any text copied from the screen
# (www/asesor_bitacora.js). Each copy is logged (class S) with how many
# characters and from which question, never the text, against the
# conversation the SERVER has open.
#
# Part 3c: staff without the key may read one client's log under a
# temporary access (R/asesor_accesos.R, given and revoked in Accesos). They
# see a notice first and press «Entendido» (logged); the access is read
# again, strictly, before every index and every conversation, and every
# minute while on screen; one that ended closes the screen and sends its
# summary. Their print stylesheet shows only a notice. Print attempts and
# the capture key are logged for everyone; copies are gathered into one
# row per conversation and minute. Under an access, each conversation
# opened, copy and print attempt also counts in the access's row.
# =============================================================================

asesor_bitacora_visor_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    htmltools::singleton(htmltools::tags$head(
      htmltools::tags$link(rel = "stylesheet", href = "asesor_bitacora.css?v=2"),
      htmltools::tags$script(src = "asesor_bitacora.js?v=2"))),
    shiny::div(class = "mt-3", shiny::uiOutput(ns("cuerpo"))))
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

# One question as the person saw it, and its coded copy. Every text is a
# plain text node (escaped), shown with its line breaks.
.abv_pregunta_ui <- function(f) {
  txt <- function(x) shiny::tags$div(class = "abv-texto", style = "white-space: pre-wrap;", as.character(x %||% ""))
  # No time here: the index row it was opened from shows it, in the browser's
  # zone (col_fecha_hora; tests/test_zona_horaria.R).
  meta <- paste(f$usuario, "·", f$resultado,
                if (nzchar(f$herramientas %||% "")) paste("·", f$herramientas) else "",
                "·", sprintf("%.4f USD", f$usd %||% 0))
  shiny::tags$div(class = "border rounded p-2 mb-2", `data-n` = f$n,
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
# Part 3c, temporary access (R/asesor_accesos.R): accesos, the strict reader
# of the access table (NULL: no temporary access); resumir, sends the
# summary of the ended accesses; nombre_cliente(cid), the name to show for a
# client reached only by an access. ahora: the clock. copias_cada: seconds
# the copies of one conversation are gathered into one row (0: one row each).
asesor_bitacora_visor_server <- function(id, puede_leer, quien, clientes, activo = shiny::reactive(TRUE),
                                         accesos = NULL, resumir = NULL, nombre_cliente = function(cid) cid,
                                         ahora = Sys.time, copias_cada = 60) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    permitido <- function() isTRUE(tryCatch(puede_leer(), error = function(e) FALSE))
    yo <- function() as.character(shiny::isolate(tryCatch(quien(), error = function(e) NULL)) %||% "")
    abierta <- shiny::reactiveVal(NULL)

    # ── Temporary access (part 3c) ───────────────────────────────────────────
    # estado: "sin_leer" until the first strict read, then "ok" or "fallo"
    # after each one. vivos: the clients this person has a live access to.
    # A failed read never takes an access away nor gives one: the screen says
    # it could not check, and nothing is read under it.
    estado <- shiny::reactiveVal("sin_leer")
    vivos <- shiny::reactiveVal(character())
    entendido <- shiny::reactiveVal(FALSE)
    tuvo <- shiny::reactiveVal(FALSE)
    ultima <- NULL
    comprobar <- function() {
      if (is.null(accesos)) return(NULL)
      a <- tryCatch(accesos(), error = function(e) {
        cat(sprintf("[ASESOR] bitacora: acceso no comprobado: %s\n", conditionMessage(e)), file = stderr())
        NULL
      })
      if (!is.data.frame(a)) { estado("fallo"); return(NULL) }
      antes <- shiny::isolate(vivos())
      nuevos <- asesor_accesos_clientes(a, yo(), ahora())
      ultima <<- a
      estado("ok"); vivos(nuevos)
      if (length(nuevos)) tuvo(TRUE)
      fuera <- setdiff(antes, nuevos)
      if (length(fuera)) {
        ab <- shiny::isolate(abierta())
        if (is.list(ab) && ab$cid %in% fuera) abierta(NULL)
        # The first to notice an ended access sends its summary (once:
        # resumen_enviado with If-Match, R/asesor_accesos.R).
        if (is.function(resumir))
          tryCatch(resumir(), error = function(e) cat(sprintf("[ASESOR] acceso: resumen no enviado: %s\n", conditionMessage(e)), file = stderr()))
      }
      a
    }
    # The live access to `cid` in the last table read (no read).
    vigente <- function(cid) if (is.null(cid)) NA_character_ else asesor_acceso_vigente(ultima, yo(), cid, ahora())
    # Before every read: "" under the key; an access id under a live
    # temporary access (read again, strictly); NA without either; NULL when
    # the access could not be checked.
    puerta <- function(cid) {
      if (permitido()) return("")
      if (is.null(accesos) || !isTRUE(shiny::isolate(entendido()))) return(NA_character_)
      a <- comprobar()
      if (is.null(a)) return(NULL)
      asesor_acceso_vigente(a, yo(), cid, ahora())
    }

    # What the screen is: "permiso" (the key), "temporal" (a live access,
    # notice accepted), "aviso" (a live access, notice not yet accepted),
    # "fallo" (no key and the access could not be checked) or "nada".
    modo <- shiny::reactiveVal("nada")
    shiny::observe({
      m <- if (permitido()) "permiso"
           else if (is.null(accesos)) "nada"
           else if (length(vivos())) (if (isTRUE(entendido())) "temporal" else "aviso")
           else if (identical(estado(), "fallo")) "fallo"
           else "nada"
      modo(m)
    })
    leyendo <- function() modo() %in% c("permiso", "temporal")
    # The key asked again where nothing reactive says it changed.
    habil <- function() { m <- modo(); (identical(m, "permiso") && permitido()) || identical(m, "temporal") }
    # Each time the tab is shown, a session without the key checks its access.
    shiny::observe({
      if (!isTRUE(activo()) || is.null(accesos) || permitido()) return()
      shiny::isolate(comprobar())
    })
    # While a temporary access is on screen: checked again every minute, and
    # right after it expires (a revoked or expired access closes the screen).
    vueltas <- 0L
    shiny::observe({
      if (!identical(modo(), "temporal") || !isTRUE(activo())) { vueltas <<- 0L; return() }
      if (vueltas > 0L) shiny::isolate(comprobar())
      vueltas <<- vueltas + 1L
      mios <- if (is.data.frame(ultima)) ultima[.asesor_acceso_vivo(ultima, ahora()) & ultima$grantee %in% yo(), , drop = FALSE] else NULL
      falta <- if (is.data.frame(mios) && nrow(mios))
        min(as.numeric(difftime(as.POSIXct(mios$expires_at, tz = "UTC"), ahora(), units = "secs"))) else 60
      shiny::invalidateLater(1000 * max(1, min(60, falta + 1)))
    })

    opciones <- shiny::reactive({
      m <- modo()
      if (identical(m, "permiso")) {
        cl <- tryCatch(clientes(), error = function(e) character())
        return(c(cl, stats::setNames(.T87_CASA_STAFF, tr("niveles.asesor_bitacora.cliente_interno"))))
      }
      if (!identical(m, "temporal")) return(character())
      v <- setdiff(vivos(), .T87_CASA_STAFF)
      stats::setNames(v, vapply(v, function(cid) {
        n <- tryCatch(as.character(nombre_cliente(cid))[1], error = function(e) NA_character_)
        if (length(n) == 1L && !is.na(n) && nzchar(n)) n else cid
      }, ""))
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
    reg <- function(accion, cid, descripcion, target_id = NA_character_, metadata = NULL, acceso = NA_character_,
                    campo = NULL, n = 1L, por = yo())
      asesor_bitacora_registrar(por, accion, cid, descripcion, target_id = target_id, metadata = metadata,
                                acceso = if (length(acceso) == 1L && !is.na(acceso) && nzchar(acceso)) acceso else NA_character_,
                                campo = campo, n = n)
    aviso <- function(clave) shiny::tags$div(class = "alert alert-warning py-1 px-2 small mt-2", tr(clave))

    output$cuerpo <- shiny::renderUI({
      m <- modo()
      if (identical(m, "fallo")) return(aviso("niveles.asesor_bitacora.acceso_no_comprobado"))
      if (identical(m, "aviso"))
        return(shiny::tags$div(class = "card mt-2", shiny::tags$div(class = "card-body",
          shiny::tags$p(class = "mb-2", tr("niveles.asesor_bitacora.aviso_temporal")),
          shiny::actionButton(ns("entendido"), tr("niveles.asesor_bitacora.entendido"), class = "btn-primary btn-sm"))))
      if (!identical(m, "permiso") && !identical(m, "temporal"))
        return(shiny::tags$div(class = "text-muted small mt-2",
          tr(if (isTRUE(tuvo())) "niveles.asesor_bitacora.acceso_terminado" else "niveles.asesor_bitacora.requiere_permiso")))
      op <- opciones()
      temporal <- identical(m, "temporal")
      # The zone the watermark covers and whose copies are signed: the
      # signature with the account; {fecha} is the browser's date and time.
      # Under a temporary access its content does not print (only the notice).
      shiny::tags$div(class = paste("abv-zona", if (temporal) "abv-sin-imprimir"),
        `data-firma` = tr("niveles.asesor_bitacora.firma_copia", cuenta = yo()),
        `data-input` = ns("copia"), `data-imprimir` = ns("imprimir"), `data-captura` = ns("captura"),
        if (temporal) shiny::tags$div(class = "abv-aviso-impresion", tr("niveles.asesor_bitacora.impresion_bloqueada")),
        shiny::uiOutput(ns("marca")),
        shiny::tags$h6(class = "fw-semibold mb-2", tr("niveles.asesor_bitacora.titulo")),
        shiny::tags$div(class = "d-flex flex-wrap gap-2 align-items-end",
          shiny::selectInput(ns("cliente"), tr("niveles.asesor_bitacora.cliente"), choices = op, selected = op[[1]]),
          shiny::selectInput(ns("mes"), tr("niveles.asesor_bitacora.mes"), choices = asesor_bitacora_meses())),
        shiny::uiOutput(ns("estado")),
        hd_table_ui(ns("indice_t"), alto = "30vh"),
        shiny::uiOutput(ns("conversacion")))
    })
    # The watermark's account and client; the browser adds the time.
    output$marca <- shiny::renderUI({
      cid <- cliente()
      if (!leyendo() || is.null(cid)) return(NULL)
      op <- opciones()
      shiny::tags$div(class = "abv-marca", `aria-hidden` = "true",
                      `data-texto` = paste(quien() %||% "", names(op)[match(cid, op)], sep = " · "))
    })

    # «Entendido»: the notice a temporary access sees before anything, logged.
    shiny::observeEvent(input$entendido, {
      if (permitido() || !length(vivos())) return()
      entendido(TRUE)
      for (cid in vivos())
        reg("asesor_bitacora_entendido", cid, tr("niveles.asesor_bitacora.log.entendido"), acceso = vigente(cid))
    })

    # The month's index. NULL: nothing chosen; "fallo": the read failed;
    # "sin_comprobar": the temporary access could not be checked.
    indice <- shiny::reactive({
      cid <- cliente(); m <- mes()
      if (is.null(cid) || is.null(m) || !leyendo()) return(NULL)
      p <- shiny::isolate(puerta(cid))
      if (is.null(p)) return("sin_comprobar")
      if (is.na(p)) return(NULL)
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
      ix <- indice()
      if (identical(ix, "fallo")) return(aviso("niveles.asesor_bitacora.lectura_fallida"))
      if (identical(ix, "sin_comprobar")) return(aviso("niveles.asesor_bitacora.acceso_no_comprobado"))
    })
    t_ind <- hd_table_server("indice_t", tabla = "asesor_bitacora_indice", datos = filas, columnas = .abv_columnas(),
                             piezas = c("sel_fila"), vacio = "niveles.asesor_bitacora.vacio")

    # ── Copies: one row per conversation and per copias_cada seconds ─────────
    copias <- new.env(parent = emptyenv()); copias$g <- list()
    hay_copias <- shiny::reactiveVal(0L)
    volcar_copias <- function(todas = TRUE) {
      t <- ahora()
      for (k in names(copias$g)) {
        g <- copias$g[[k]]
        if (!todas && as.numeric(difftime(t, g$t0, units = "secs")) < copias_cada) next
        copias$g[[k]] <- NULL
        reg("asesor_bitacora_copiar", g$cid,
            tr("niveles.asesor_bitacora.log.copiar", veces = g$copias, caracteres = g$caracteres),
            target_id = g$conv,
            metadata = list(copias = g$copias, caracteres = g$caracteres, mes = g$mes,
                            preguntas = if (length(g$preguntas)) sort(g$preguntas) else NA_integer_),
            acceso = g$acceso, campo = "copias", n = g$copias, por = g$por)
      }
      hay_copias(length(copias$g))
    }
    shiny::observe({
      if (hay_copias() < 1L) return()
      shiny::invalidateLater(1000 * max(1, copias_cada))
      shiny::isolate(volcar_copias(FALSE))
    })

    # ── Entry and exit (class S, with the time on screen) ────────────────────
    visita <- NULL
    cerrar_visita <- function() {
      volcar_copias(TRUE)
      if (is.null(visita)) return(invisible())
      seg <- round(as.numeric(difftime(Sys.time(), visita$t0, units = "secs")))
      reg("asesor_bitacora_salir", visita$cid, tr("niveles.asesor_bitacora.log.salir", segundos = seg),
          metadata = list(duracion_s = seg), acceso = visita$acceso, por = visita$quien)
      visita <<- NULL
    }
    shiny::observe({
      a <- isTRUE(activo()); cid <- cliente(); p <- leyendo() && habil()
      shiny::isolate({
        if (!is.null(visita) && (!a || !p || !identical(visita$cid, cid))) cerrar_visita()
        if (a && p && !is.null(cid) && is.null(visita)) {
          visita <<- list(cid = cid, quien = yo(), t0 = Sys.time(),
                          acceso = if (identical(modo(), "temporal")) vigente(cid) else NA_character_)
          reg("asesor_bitacora_entrar", cid, tr("niveles.asesor_bitacora.log.entrar"), acceso = visita$acceso)
        }
      })
    })
    session$onSessionEnded(function() shiny::isolate(cerrar_visita()))

    # ── One conversation, on selecting a row ─────────────────────────────────
    shiny::observeEvent(list(cliente(), mes()), abierta(NULL), ignoreInit = TRUE)
    shiny::observeEvent(t_ind$seleccion(), {
      s <- t_ind$seleccion(); f <- filas(); cid <- cliente(); m <- mes()
      if (!length(s) || is.null(cid) || is.null(m)) return()
      if (!leyendo()) { abierta(NULL); return() }
      p <- puerta(cid)
      if (is.null(p)) { abierta("sin_comprobar"); return() }
      if (is.na(p)) { abierta(NULL); return() }
      i <- which(f$id == s[1]); if (!length(i)) return()
      conv_id <- f$conv_id[i[1]]
      d <- tryCatch(asesor_bitacora_conversacion_leer(cid, m, conv_id), error = function(e) {
        cat(sprintf("[ASESOR] bitacora: conversacion no leida: cliente=%s conversacion=%s: %s\n", cid, conv_id, conditionMessage(e)),
            file = stderr())
        NULL
      })
      if (is.null(d)) { abierta("fallo"); return() }
      abierta(list(d = d, n = f$n[i[1]], cid = cid, mes = m, conv_id = conv_id, acceso = if (nzchar(p)) p else NA_character_))
      reg("asesor_bitacora_abrir", cid, tr("niveles.asesor_bitacora.log.abrir", preguntas = nrow(d)),
          target_id = conv_id, metadata = list(mes = m, pregunta = f$n[i[1]], preguntas = nrow(d)),
          acceso = p, campo = "abiertas")
    }, ignoreInit = TRUE)

    # Where an event from the browser belongs: the conversation open here, or
    # the chosen client; never what the browser says.
    donde <- function() {
      a <- abierta(); conv <- if (is.list(a)) a
      cid <- if (!is.null(conv)) conv$cid else cliente()
      if (is.null(cid)) return(NULL)
      list(conv = conv, cid = cid, mes = if (!is.null(conv)) conv$mes else mes(),
           acceso = if (identical(modo(), "temporal")) vigente(cid) else NA_character_)
    }

    # ── A copy from the screen (the browser signed it) ───────────────────────
    # Only how many characters and from which question; gathered per
    # conversation and logged as one row (copias_cada).
    shiny::observeEvent(input$copia, {
      if (!habil()) return()
      x <- input$copia
      car <- suppressWarnings(as.integer(x$caracteres))
      if (length(car) != 1L || is.na(car) || car < 1L) return()
      car <- min(car, 10000000L)
      w <- donde(); if (is.null(w)) return()
      n <- suppressWarnings(as.integer(x$n))
      n <- if (!is.null(w$conv) && length(n) == 1L && !is.na(n) && n %in% w$conv$d$n) n else NA_integer_
      conv_id <- if (is.null(w$conv)) NA_character_ else w$conv$conv_id
      k <- paste(w$cid, conv_id, w$mes %||% "", w$acceso, sep = "|")
      g <- copias$g[[k]] %||% list(t0 = ahora(), cid = w$cid, conv = conv_id, mes = w$mes, copias = 0L,
                                   caracteres = 0L, preguntas = integer(), acceso = w$acceso, por = yo())
      g$copias <- g$copias + 1L
      g$caracteres <- min(g$caracteres + car, 10000000L)
      if (!is.na(n)) g$preguntas <- union(g$preguntas, n)
      copias$g[[k]] <- g
      if (copias_cada <= 0) volcar_copias(TRUE) else hay_copias(length(copias$g))
    })

    # ── Printing and screen captures (the browser tells; part 3c) ────────────
    # A print attempt is logged for everyone, and counted under a temporary
    # access (whose print stylesheet shows only the notice). The capture key
    # is logged as possible: the browser does not always see it.
    shiny::observeEvent(input$imprimir, {
      if (!habil()) return()
      w <- donde(); if (is.null(w)) return()
      via <- as.character(input$imprimir$via %||% "")
      via <- if (length(via) == 1L && via %in% c("teclado", "navegador")) via else NA_character_
      temporal <- identical(modo(), "temporal")
      reg("asesor_bitacora_imprimir_intento", w$cid, tr("niveles.asesor_bitacora.log.imprimir"),
          target_id = if (is.null(w$conv)) NA_character_ else w$conv$conv_id,
          metadata = list(via = via, bloqueada = temporal, mes = w$mes), acceso = w$acceso,
          campo = if (temporal) "impresiones")
    })
    shiny::observeEvent(input$captura, {
      if (!habil()) return()
      w <- donde(); if (is.null(w)) return()
      reg("asesor_bitacora_captura_posible", w$cid, tr("niveles.asesor_bitacora.log.captura"),
          target_id = if (is.null(w$conv)) NA_character_ else w$conv$conv_id,
          metadata = list(mes = w$mes), acceso = w$acceso)
    })

    output$conversacion <- shiny::renderUI({
      a <- abierta()
      if (is.null(a) || !leyendo()) return(NULL)
      if (identical(a, "fallo")) return(aviso("niveles.asesor_bitacora.conversacion_fallida"))
      if (identical(a, "sin_comprobar")) return(aviso("niveles.asesor_bitacora.acceso_no_comprobado"))
      shiny::tags$div(class = "mt-3",
        shiny::tags$h6(class = "fw-semibold", tr("niveles.asesor_bitacora.conversacion", preguntas = nrow(a$d))),
        lapply(seq_len(nrow(a$d)), function(k) .abv_pregunta_ui(a$d[k, , drop = FALSE])))
    })

    invisible(list(abierta = abierta, indice = indice, modo = modo, vivos = vivos, estado = estado,
                   comprobar = comprobar, volcar_copias = volcar_copias))
  })
}
