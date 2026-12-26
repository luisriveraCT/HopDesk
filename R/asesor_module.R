# =============================================================================
# R/asesor_module.R -- the advisor's button, panel and question loop
# (ASESOR_IA_paso1 §6 and §7)
#
# The advisor exists for a session only when all four hold (§7.1): the bucket
# is the pilot's (dev), the client is in the pilot list, ANTHROPIC_API_KEY is
# set (only checked with nzchar(), never read here) and the user has
# can_use_asesor with at least one tool to offer. Otherwise no button and no
# panel: the app is the same without it.
#
# One question: the text is coded (R/asesor_codigos.R), the brake is asked
# (R/asesor_consumo.R), the request goes to a child process (R/asesor_api.R)
# and this session polls it every half second; each response is counted,
# checked (stop_reason first) and, when it asks for tools, they run here
# against this session's reactives and the next request goes out. One line
# per question in the activity log, never its text.
# =============================================================================

# The pilot: dev and, since Luis turned it on in prod (2026-12-25 PM), the
# prod bucket too -- only for the pilot client.
ASESOR_PILOTO <- list(buckets = c("antiguedad-rds-dev", "antiguedad-rds"), clientes = "networks")
ASESOR_SONDEO_MS <- 500L

# The navbar's own label for each tab a tool points to ("Ver en ...").
ASESOR_PESTANA_ETIQUETA <- c(CAL = "comun.app.pestana.calendario", PAN = "panorama.pestana",
                             BNC = "comun.app.pestana.bancos", PSV = "comun.app.pestana.pasivos",
                             VEN = "comun.app.pestana.vencidos", FC = "comun.app.pestana.forecasting")

# The suggested usage questions (Luis, 2026-12-25 PM): one shows above the
# question box and changes every session. Each says which guide section it is
# about; the text is comun.asesor.sugerencia.<id>. The browser picks the one
# after the last it showed (www/hd_asesor.js, localStorage).
ASESOR_SUGERENCIAS <- as.data.frame(matrix(c(
  "panorama_avisos",         "PAN",
  "calendario_agenda",       "CAL",
  "calendario_mover",        "CAL",
  "calendario_flujo",        "CAL",
  "vencidos_antiguedad",     "VEN",
  "agenda_archivo",          "PH",
  "agenda_confirmar",        "PH",
  "bancos_importar",         "BNC",
  "bancos_deshacer",         "BNC",
  "interco_plan",            "IC",
  "pasivos_nuevo",           "PSV",
  "requisicion_nueva",       "REQ",
  "reporte_pdf",             "RPT",
  "usuarios_alta",           "TIERS",
  "notas_ocultar",           "general"),
  ncol = 2, byrow = TRUE, dimnames = list(NULL, c("id", "pestana"))), stringsAsFactors = FALSE)

# The suggestions `u` may see: only those of guide sections it may ask about.
asesor_sugerencias <- function(u, secciones = asesor_ayuda_pestanas(u)) {
  ASESOR_SUGERENCIAS$id[ASESOR_SUGERENCIAS$pestana %in% secciones]
}

asesor_activo <- function(u, cid, bucket = tryCatch(.s3_bucket(), error = function(e) NA_character_), con_llave = nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
  if (is.null(u) || !is.character(bucket) || length(bucket) != 1L || is.na(bucket) ||
      !bucket %in% ASESOR_PILOTO$buckets) return(FALSE)
  if (!is.character(cid) || length(cid) != 1L || !cid %in% ASESOR_PILOTO$clientes) return(FALSE)
  if (!isTRUE(con_llave)) return(FALSE)
  if (!isTRUE(puede(u, "can_use_asesor"))) return(FALSE)
  length(asesor_herramientas_ofrecidas(u)) > 0L
}

# What the tools read, from this session's `shared` (paso 0 §2.3): the same
# reactives and filters as the screens. Call inside isolate().
asesor_contexto <- function(shared, hoy) {
  base <- tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||% MONEDA_BASE_OMISION
  list(
    hoy = as.Date(hoy), base = base,
    tier = tryCatch(shared$tier_efectivo(), error = function(e) NULL),
    filas = function(libro) {
      f <- shared[[paste0("df_combined_", libro)]]
      d <- if (is.function(f)) f() else NULL
      if (is.null(d)) NULL else panorama_filas_vigentes(d, libro, shared)
    },
    agenda      = function() shared$pagar_hoy_db(),
    provisiones = function() shared$pasivos_provisions_db(),
    pasivos     = function() shared$pasivos_liabilities_db(),
    saldos      = function() .tm_bank_balances(shared, base),
    cmap        = function() shared$company_map(),
    empresas    = function() shared$empresas_db())
}

# The names and RFC this session knows (for coding the question and for the
# counterparty picker): the ledgers the tier sees, the liabilities' parties
# and the client's own companies.
asesor_catalogo <- function(ctx) {
  cont <- list()
  for (l in c("AR", "AP")) {
    if (!isTRUE(nivel_ve_libro(ctx$tier, l))) next
    d <- .ase_leer(ctx$filas, l)
    if (is.data.frame(d) && nrow(d) && "Parte" %in% names(d))
      cont[[l]] <- data.frame(nombre = as.character(d$Parte), rfc = .ase_rfc(d), stringsAsFactors = FALSE)
  }
  p <- .ase_leer(ctx$provisiones)
  if (is.data.frame(p) && nrow(p) && "parte" %in% names(p))
    cont$P <- data.frame(nombre = as.character(p$parte), rfc = NA_character_, stringsAsFactors = FALSE)
  cont <- do.call(rbind, c(list(data.frame(nombre = character(), rfc = character(), stringsAsFactors = FALSE)), cont))
  cont <- cont[!is.na(cont$nombre) & nzchar(trimws(cont$nombre)), , drop = FALSE]
  cont <- cont[!duplicated(paste(asesor_normalizar(cont$nombre), cont$rfc)), , drop = FALSE]
  e <- .ase_leer(ctx$empresas)
  emp <- data.frame(nombre = character(), iniciales = character(), rfc = character(), stringsAsFactors = FALSE)
  if (is.data.frame(e) && nrow(e)) {
    e <- e[!(e$deleted %in% TRUE), , drop = FALSE]
    emp <- rbind(data.frame(nombre = as.character(e$razon_social), iniciales = as.character(e$initials),
                            rfc = as.character(e$rfc), stringsAsFactors = FALSE),
                 data.frame(nombre = as.character(e$nombre_corto), iniciales = as.character(e$initials),
                            rfc = as.character(e$rfc), stringsAsFactors = FALSE))
  }
  list(contrapartes = cont, empresas = emp)
}

# ── UI ───────────────────────────────────────────────────────────────────────

asesorBotonUI <- function(id) shiny::uiOutput(shiny::NS(id)("boton"), inline = TRUE)

asesorPanelUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$style(shiny::HTML(paste0(
      ".hd-asesor-msjs{flex:1;overflow-y:auto;padding:10px}",
      ".hd-asesor-msj{margin:0 0 10px;padding:8px 10px;border-radius:8px;font-size:.86rem;line-height:1.35}",
      ".hd-asesor-msj.usuario{background:var(--hd-superficie-2);margin-left:36px;white-space:pre-wrap}",
      ".hd-asesor-msj.asesor{border:1px solid var(--hd-borde);margin-right:12px}",
      ".hd-asesor-msj.aviso{background:var(--hd-aviso-suave);color:var(--hd-aviso-texto)}",
      ".hd-asesor-pie{padding:8px 10px;border-top:1px solid var(--hd-borde)}",
      ".hd-asesor-pie textarea{font-size:.86rem}",
      ".hd-asesor-pie .form-group{margin-bottom:6px}",
      ".hd-asesor-pie .control-label{font-size:.75rem;font-weight:normal;color:var(--hd-texto-tenue);margin-bottom:2px}",
      # the picker sits at the bottom of the screen: its list opens upward
      ".hd-asesor-pie .selectize-dropdown{top:auto !important;bottom:100%;margin-bottom:2px}",
      ".hd-asesor-proteccion{font-size:.75rem;color:var(--hd-texto-tenue);margin:2px 0 6px}",
      ".hd-asesor-acciones{display:flex;align-items:center;gap:8px}",
      ".hd-asesor-acciones .hd-asesor-ayuda{flex:1;font-size:.72rem;color:var(--hd-texto-tenue)}",
      ".hd-asesor-enviar{padding:2px 12px;font-size:.8rem}",
      ".hd-asesor-arranque .btn{font-size:.78rem;margin:0 4px 4px 0;text-align:left}",
      ".hd-asesor-sugerencia{font-size:.75rem;color:var(--hd-texto-tenue);margin:0 0 4px}",
      ".hd-asesor-sugerencia .btn-link{font-size:.75rem;padding:0;vertical-align:baseline;text-align:left}"))),
    shiny::tags$script(src = "hd_asesor.js?v=3"),
    # The shared side panel (R/panel_lateral.R): right side, Ocultar/Cerrar,
    # its bubbles when hidden. Opened only from the menu entry (output$boton).
    panel_lateral(ns("caja"), "der", tr("comun.asesor.titulo"), "comments",
                  shiny::uiOutput(ns("panel"), style = "display:contents"),
                  cabecera = shiny::actionButton(ns("nueva"), tr("comun.asesor.nueva"),
                                                 class = "btn btn-outline-secondary btn-sm")))
}

# «Prueba: ...»: every suggestion `ids` travels in data-hd-sugerencias; the
# first one is drawn (no JavaScript, first visit) and hdAsesor.sugerencia()
# shows the one that follows the last this browser showed. A click puts it in
# the box and sends it like a typed question.
asesor_sugerencia_ui <- function(ns, ids) {
  if (!length(ids)) return(NULL)
  lista <- lapply(ids, function(i) list(id = i, texto = tr(paste0("comun.asesor.sugerencia.", i))))
  shiny::tagList(
    shiny::div(id = ns("sugerencia"), class = "hd-asesor-sugerencia",
               `data-hd-sugerencias` = as.character(jsonlite::toJSON(lista, auto_unbox = TRUE)),
               tr("comun.asesor.sugerencia.prueba"), " ",
               shiny::tags$button(type = "button", id = ns("sugerencia_txt"), class = "btn btn-link",
                                  `data-id` = ids[1], onclick = .asesor_js(ns, "sugerir"), lista[[1]]$texto)),
    shiny::tags$script(shiny::HTML(sprintf("window.hdAsesor && hdAsesor.sugerencia('%s');", ns("")))))
}

# Sending and Enter live in www/hd_asesor.js (window.hdAsesor), so the panel
# reacts at once, before any trip to the server.
.asesor_js <- function(ns, accion) sprintf("return hdAsesor.%s('%s');", accion, ns(""))

# ── Server ───────────────────────────────────────────────────────────────────

# `tz`: a reactive with the user's zone, for tests; by default the browser's
# (zona_navegador(), R/zona.R).
asesorServer <- function(id, shared, ir_a = function(tab) NULL, tz = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    usr <- shiny::reactive(tryCatch(shared$usuario(), error = function(e) NULL))
    cid <- shiny::reactive(tryCatch(shared$effective_client_id(), error = function(e) NULL))
    activo <- shiny::reactive(asesor_activo(usr(), cid()))
    zona <- shiny::reactive({
      z <- if (is.function(tz)) tz() else zona_navegador(session)
      if (is.character(z) && length(z) == 1L && z %in% OlsonNames()) z else ZONA_OMISION
    })
    hoy <- function() hoy_en(shiny::isolate(zona()))

    estado   <- shiny::reactiveVal("listo")   # listo | esperando | tope | limite_diario | no_disponible
    version  <- shiny::reactiveVal(0L)
    progreso <- shiny::reactiveVal(character())
    sondeo   <- shiny::reactiveVal(FALSE)
    conv <- NULL; pend <- NULL; usd_mes <- NA_real_
    nueva <- function() {
      u <- shiny::isolate(usr())
      conv <<- asesor_conversacion_nueva(asesor_herramientas_ofrecidas(u), asesor_ayuda_pestanas(u))
      version(version() + 1L)
    }
    tocar <- function() version(shiny::isolate(version()) + 1L)

    output$boton <- shiny::renderUI({
      if (!activo()) return(NULL)
      shiny::tags$a(class = "nav-link", href = "#", role = "button", onclick = panel_lateral_abrir_js(ns("caja"), menu = TRUE),
                    shiny::icon("comments"), " ", tr("comun.asesor.boton"))
    })

    output$panel <- shiny::renderUI({
      if (!activo()) return(NULL)
      shiny::isolate(if (is.null(conv)) nueva())
      shiny::tagList(
        shiny::div(class = "hd-asesor-msjs", shiny::uiOutput(ns("mensajes"))),
        shiny::div(class = "hd-asesor-pie",
          asesor_sugerencia_ui(ns, asesor_sugerencias(shiny::isolate(usr()))),
          shiny::uiOutput(ns("selector")),
          shiny::textAreaInput(ns("pregunta"), label = NULL, rows = 2, width = "100%",
                               placeholder = tr("comun.asesor.placeholder")),
          shiny::div(class = "hd-asesor-proteccion", shiny::icon("lock"), " ", tr("comun.asesor.proteccion")),
          shiny::uiOutput(ns("pie_estado")),
          # What hdAsesor.enviar() shows at once, while the server takes the question.
          shiny::div(id = ns("pensando_plantilla"), style = "display:none",
                     shiny::div(class = "small", shiny::icon("spinner", class = "fa-spin"), " ", tr("comun.asesor.pensando")))))
    })

    # The counterparty picker: names as HopDesk has them, so they are coded.
    # Its choices travel with it (no server-side search): built when the
    # panel is open and again when the data change, so it never opens empty.
    catalogo <- shiny::reactive({
      if (!activo()) return(NULL)
      asesor_catalogo(asesor_contexto(shared, hoy()))
    })
    output$selector <- shiny::renderUI({
      c <- catalogo(); shiny::req(c)
      shiny::selectizeInput(ns("contraparte"), label = tr("comun.asesor.contraparte_etiqueta"),
                            choices = sort(unique(c$contrapartes$nombre)), selected = character(0), width = "100%",
                            options = list(placeholder = tr("comun.asesor.contraparte_placeholder")))
    })
    shiny::observeEvent(input$contraparte, {
      n <- input$contraparte
      if (is.null(n) || !nzchar(n)) return()
      shiny::updateTextAreaInput(session, "pregunta", value = trimws(paste(input$pregunta %||% "", n)))
      shiny::updateSelectizeInput(session, "contraparte", selected = character(0))
    }, ignoreInit = TRUE)

    output$mensajes <- shiny::renderUI({
      version(); shiny::req(activo())
      p <- conv$pantalla %||% list()
      burbujas <- lapply(p, function(m) {
        cuerpo <- if (identical(m$rol, "asesor")) asesor_texto_html(m$texto) else htmltools::htmlEscape(m$texto)
        enlaces <- if (length(m$tabs)) shiny::div(class = "small mt-1", lapply(m$tabs, function(t)
          shiny::tags$a(href = "#", class = "me-2",
                        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", ns("ir"), t),
                        tr("comun.asesor.ver_en", pantalla = tr(ASESOR_PESTANA_ETIQUETA[[t]])))))
        shiny::div(class = paste("hd-asesor-msj", m$rol), shiny::HTML(as.character(cuerpo)), enlaces)
      })
      arranque <- if (!length(p)) shiny::div(class = "hd-asesor-arranque",
        shiny::tags$p(class = "small text-muted", tr("comun.asesor.aviso_datos")),
        lapply(Filter(function(h) h %in% conv$herramientas, ASESOR_HERRAMIENTAS$id), function(h)
          shiny::tags$button(`data-hd-espera` = "auto", type = "button", class = "btn btn-outline-secondary btn-sm",
                             onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});", ns("arranque"), h),
                             tr(paste0("comun.asesor.arranque.", h)))))
      shiny::tagList(arranque, burbujas)
    })

    output$pie_estado <- shiny::renderUI({
      e <- estado(); version()
      if (identical(e, "esperando")) {
        pr <- progreso()
        return(shiny::div(
          shiny::div(class = "small", shiny::icon("spinner", class = "fa-spin"), " ",
                     if (length(pr)) tr("comun.asesor.consultando", lista = paste(vapply(pr, function(h)
                       tr(paste0("comun.asesor.herramienta.", h)), ""), collapse = ", ")) else tr("comun.asesor.pensando")),
          shiny::actionButton(ns("cancelar"), tr("comun.asesor.cancelar"), class = "btn btn-outline-secondary btn-sm mt-1")))
      }
      if (e %in% c("tope", "limite_diario", "no_disponible")) {
        mes_sig <- as.integer(format(Sys.time(), "%m", tz = "UTC")) %% 12L + 1L   # the cap's month is UTC (§4)
        txt <- tr(paste0("comun.asesor.estado.", e), mes = tr(paste0("tablas.periodo.mes_largo.", mes_sig)))
        u <- usr()
        extra <- if (identical(e, "tope") && isTRUE(u$is_staff) && !is.na(usd_mes))
          shiny::div(class = "small", tr("comun.asesor.tope.staff", usd = format(round(usd_mes, 2), nsmall = 2), tope = ASESOR_TOPE_USD))
        return(shiny::div(class = "hd-asesor-msj aviso", txt, extra))
      }
      shiny::div(class = "hd-asesor-acciones",
        shiny::span(class = "hd-asesor-ayuda", tr("comun.asesor.ayuda_enter")),
        shiny::tags$button(`data-hd-espera` = "auto", type = "button", id = ns("enviar"),
                           class = "btn btn-primary btn-sm hd-asesor-enviar",
                           onclick = .asesor_js(ns, "enviar"), shiny::icon("paper-plane"), " ", tr("comun.asesor.enviar")))
    })

    shiny::observeEvent(input$ir, {
      t <- as.character(input$ir %||% "")[1]
      vis <- tryCatch(menu_visible(usr(), .asesor_pestanas()), error = function(e) NULL)
      if (!is.na(t) && t %in% ASESOR_HERRAMIENTAS$pestana && isTRUE(vis[t])) ir_a(t)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$nueva, {
      if (identical(estado(), "esperando")) return()
      nueva()
    }, ignoreInit = TRUE)

    # ── The question loop ──────────────────────────────────────────────────
    registrar <- function(resultado) {
      u <- shiny::isolate(usr()); q <- conv$pregunta
      meta <- list(herramientas = paste(q$herramientas %||% character(), collapse = ","),
                   rondas = q$rondas %||% 0L, llamadas = q$llamadas %||% 0L,
                   tokens_entrada = q$uso$entrada %||% 0, tokens_cache_escritura = q$uso$cache_escritura %||% 0,
                   tokens_cache_lectura = q$uso$lectura %||% 0, tokens_salida = q$uso$salida %||% 0,
                   usd = round(q$usd %||% 0, 4), resultado = resultado, modelo_servido = q$modelo %||% NA_character_,
                   respaldo = isTRUE(q$respaldo),
                   duracion_s = if (is.null(q$t0)) 0 else round(as.numeric(difftime(Sys.time(), q$t0, units = "secs")), 1),
                   request_id = paste(q$request_ids %||% character(), collapse = ","))
      # One row per question, only in hd-admin (class S, R/app_audit.R): the
      # client's log shows only «empezó» and «terminó» (Luis, 2026-12-25 PM).
      tryCatch(log_action(u$user, module = "asesor", action = "asesor_pregunta", description = tr("comun.asesor.log.descripcion"),
                          metadata = meta, client_id = shiny::isolate(cid()), viewer_home_client_id = .T87_CASA_STAFF),
               error = function(e) message("[asesor] log no escrito: ", conditionMessage(e)))
    }

    # What the client sees of the advisor, like a login (Luis, 2026-12-25 PM):
    # «empezó» at this session's first question for a client, «terminó» when
    # the Shiny session ends. Class C: a user who got the permission by
    # accident shows up there. One pair per client the session asked in.
    sesiones <- list()
    sesion_inicio <- function(u, c) {
      if (!is.null(sesiones[[c]])) return(invisible())
      casa <- tryCatch(shiny::isolate(shared$home_client_id()), error = function(e) c)
      sesiones[[c]] <<- list(user = u$user, casa = casa, fin = tr("comun.asesor.log.sesion_fin"))
      tryCatch(log_action(u$user, module = "asesor", action = "asesor_sesion_inicio", description = tr("comun.asesor.log.sesion_inicio"),
                          client_id = c, viewer_home_client_id = casa),
               error = function(e) message("[asesor] log no escrito: ", conditionMessage(e)))
      invisible()
    }
    session$onSessionEnded(function() {
      for (c in names(sesiones)) {
        s <- sesiones[[c]]
        tryCatch(log_action(s$user, module = "asesor", action = "asesor_sesion_fin", description = s$fin,
                            client_id = c, viewer_home_client_id = s$casa),
                 error = function(e) message("[asesor] log no escrito: ", conditionMessage(e)))
      }
    })

    # The conversation log (R/asesor_bitacora.R): the row is built now and
    # saved once the answer is on screen (later), so nobody waits on S3. A
    # failed save loses that row only: a stderr line and a class-S row.
    bitacora <- function(resultado, api) {
      u <- shiny::isolate(usr()); c <- shiny::isolate(cid())
      casa <- tryCatch(shiny::isolate(shared$home_client_id()), error = function(e) NA_character_)
      fila <- tryCatch(asesor_bitacora_fila(conv, resultado, api, u$user, casa), error = function(e) NULL)
      if (is.null(fila) || is.null(c) || !nzchar(c)) return(invisible())
      mes <- conv$bitacora_mes
      later::later(function() tryCatch(asesor_bitacora_guardar(c, fila, mes), error = function(e) {
        cat(sprintf("[ASESOR] bitacora no guardada: conversacion=%s n=%d\n", fila$conv_id, fila$n), file = stderr())
        tryCatch(log_action(fila$usuario, module = "asesor", action = "asesor_bitacora_guardar_fallido",
                            description = tr("comun.asesor.log.bitacora_fallida"), target_id = fila$id,
                            client_id = c, viewer_home_client_id = .T87_CASA_STAFF), error = function(e) NULL)
      }), 0.05)
      invisible()
    }

    terminar <- function(resultado, texto = NULL) {
      sondeo(FALSE); pend <<- NULL; progreso(character())
      api <- asesor_bitacora_api(conv)   # before any revert: the log keeps what left
      if (identical(resultado, "ok")) {
        tabs <- unique(stats::na.omit(asesor_herramienta_pestana(conv$pregunta$herramientas)))
        conv$pantalla[[length(conv$pantalla) + 1L]] <- list(rol = "asesor", texto = asesor_traducir(texto, conv$tabla), tabs = tabs)
        conv$preguntas <- conv$preguntas + 1L
      } else {
        asesor_revertir(conv)
        aviso <- if (resultado %in% c("tope", "limite_diario", "no_disponible")) NULL else tr(paste0("comun.asesor.estado.", resultado))
        if (!is.null(aviso)) conv$pantalla[[length(conv$pantalla) + 1L]] <- list(rol = "aviso", texto = aviso, tabs = NULL)
      }
      if (!is.null(conv$pregunta)) { registrar(resultado); bitacora(resultado, api) }
      conv$pregunta <- NULL
      estado(if (resultado %in% c("tope", "limite_diario", "no_disponible")) resultado else "listo")
      tocar()
    }

    lanzar <- function() {
      json <- asesor_cuerpo_json(conv)
      fr <- asesor_freno(asesor_peor_caso(json))
      usd_mes <<- fr$usd
      if (!isTRUE(fr$ok)) return(terminar(if (identical(fr$motivo, "tope")) "tope" else "no_disponible"))
      if (conv$pregunta$llamadas == 0L &&
          asesor_preguntas_dia(fr$df, shiny::isolate(cid()), shiny::isolate(usr())$user, format(hoy())) >= ASESOR_MAX_PREGUNTAS_DIA)
        return(terminar("limite_diario"))
      pend <<- tryCatch(.asesor_pedir(json), error = function(e) NULL)
      if (is.null(pend)) return(terminar("error_api"))
      paso()
    }

    correr <- function(nombre, entrada) {
      progreso(unique(c(shiny::isolate(progreso()), nombre)))
      shiny::isolate(asesor_correr_herramienta(nombre, entrada, conv$herramientas, usr(),
                                               asesor_contexto(shared, hoy()), conv$tabla))
    }

    paso <- function() {
      r <- .asesor_recoger(pend)
      if (is.null(r)) { sondeo(TRUE); return(invisible()) }
      pend <<- NULL
      primera <- conv$pregunta$llamadas == 0L
      # The brake first (§3, step 3): what a 200 billed is added before any
      # tool runs. If it cannot be written the advisor turns off; the
      # response is still read (no tool runs) so the log has its tokens.
      resp <- if (identical(as.integer(r$estado %||% NA), 200L))
        tryCatch(jsonlite::fromJSON(r$cuerpo, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(resp) && !asesor_consumo_sumar(shiny::isolate(cid()), shiny::isolate(usr())$user, format(hoy()),
                                                 asesor_uso(resp), asesor_costo_usd(resp), pregunta = primera)) {
        asesor_procesar(conv, r, function(nombre, entrada) list(ok = FALSE, contenido = "{}"))
        return(terminar("no_disponible"))
      }
      res <- asesor_procesar(conv, r, correr)
      if (identical(res$paso, "llamar")) return(lanzar())
      terminar(res$resultado, res$texto)
    }

    shiny::observe({
      shiny::req(sondeo())
      shiny::invalidateLater(ASESOR_SONDEO_MS)
      shiny::isolate(if (!is.null(pend)) paso())
    })

    enviar <- function(texto) {
      u <- usr()
      if (!isTRUE(activo())) {
        if (!is.null(u) && !is.null(cid()))
          tryCatch(log_action(u$user, module = "asesor", action = "asesor_pregunta", description = tr("comun.asesor.log.descripcion"),
                              metadata = list(resultado = "sin_permiso"), client_id = cid(), viewer_home_client_id = .T87_CASA_STAFF),
                   error = function(e) NULL)
        return()
      }
      if (!identical(estado(), "listo")) return()
      texto <- trimws(as.character(texto %||% ""))
      if (!nzchar(texto)) return()
      if (is.null(conv)) nueva()
      if (conv$preguntas >= ASESOR_MAX_PREGUNTAS_CONV) {
        shiny::showNotification(tr("comun.asesor.max_conv"), type = "warning", duration = 6)
        return()
      }
      sesion_inicio(u, cid())
      # The client's approved notes, once per conversation (its second system
      # block, R/asesor_contexto.R), coded with the conversation's table like
      # the question. A failed read or notes left out: one line here.
      if (is.null(conv$notas_estado)) {
        notas <- asesor_contexto_para_conversacion(conv, cid(), catalogo() %||% list())
        if (notas %in% c("fallo", "omitidas"))
          conv$pantalla[[length(conv$pantalla) + 1L]] <- list(rol = "aviso", texto = tr(paste0("comun.asesor.notas.", notas), n = conv$notas_omitidas), tabs = NULL)
      }
      cod <- asesor_codificar_pregunta(texto, conv$tabla, catalogo() %||% list())
      conv$pantalla[[length(conv$pantalla) + 1L]] <- list(rol = "usuario", texto = texto, tabs = NULL)
      asesor_abrir_pregunta(conv, cod$texto, hoy(), shiny::isolate(zona()))
      shiny::updateTextAreaInput(session, "pregunta", value = "")
      estado("esperando"); tocar()
      lanzar()
    }

    # hdAsesor.enviar() sends the text with the click (Enter or the button),
    # so a question typed fast is never read from a stale input$pregunta.
    # Whatever enviar() decides, the footer and the messages are drawn again:
    # that clears the "thinking" the browser showed when nothing left.
    shiny::observeEvent(input$enviar_txt, {
      on.exit(tocar())
      enviar(input$enviar_txt$texto)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$arranque, {
      h <- as.character(input$arranque %||% "")[1]
      if (!is.na(h) && h %in% ASESOR_HERRAMIENTAS$id) enviar(tr(paste0("comun.asesor.arranque.", h)))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$cancelar, {
      if (!identical(estado(), "esperando")) return()
      asesor_cancelar(pend)
      terminar("cancelada")
    }, ignoreInit = TRUE)

    invisible(list(estado = estado, conversacion = function() conv))
  })
}
