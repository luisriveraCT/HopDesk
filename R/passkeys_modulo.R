# =============================================================================
# R/passkeys_modulo.R — «Huella o Face ID» in the ☰ panel
#
# The person registers THIS device to sign in with its fingerprint, Face ID or
# PIN (R/passkeys.R checks everything), sees the devices registered and
# removes any of them. Registering asks for the password first
# (sesion_reautenticar(): the sign-in's own check and attempt limit), so a
# stolen pass alone can never add a passkey (paso 1, §4.1). The passkey is the
# PERSON's: a staff member visiting a client is offered it too, and it is
# registered for their own account -- usuario() is current_user_info(), the
# account they signed in with (user and home client_id), never the client
# visited; the table lives in hd-admin and the log carries the home client_id.
# Off (no button, nothing happens) while passkeys_activo() is FALSE.
# www/passkeys.js shows the button only where the browser can do passkeys.
# Opened from the ☰ line and from Ajustes › «Mi cuenta» (the module returns
# abrir(), which app.R hands to the hub as shared$passkeys_abrir).
# =============================================================================

PASSKEY_AUTORIZA_S <- 180   # after the password, the device has this long to answer

# The ☰ line under the user's name (next to «Mi correo»). Hidden until
# www/passkeys.js marks the page as able (html.hd-passkey-si).
passkeys_boton <- function(ns) {
  if (!isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) return(NULL)
  tags$button(type = "button", id = ns("abrir_boton"), `data-hd-espera` = "no",   # it only opens a dialog
    class = "btn btn-sm btn-link hd-passkey-boton",
    style = "flex-basis:100%; text-align:left; font-size:.75rem; padding:2px 0; color:inherit;",
    onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'});", ns("abrir")),
    icon("fingerprint"), " ", tr("cuentas.passkey.boton"))
}

.pk_fecha <- function(x) {
  d <- suppressWarnings(as.Date(substr(as.character(x %||% NA_character_), 1L, 10L)))
  if (is.na(d)) "" else format(d, "%d/%m/%Y")
}

# The module. `usuario()`: current_user_info() -- the signed-in person (user,
# home client_id), the same while visiting a client. `visitando()`: TRUE
# while staff visits a client; it only adds a line to the dialog saying the
# passkey is for their own account (who registers it never depends on it).
# Returns list(abrir): opens the dialog from elsewhere (Ajustes).
passkeys_server <- function(id, usuario, visitando = function() FALSE, ahora = Sys.time) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    version <- reactiveVal(0L)
    aviso <- reactiveVal(NULL)          # list(ok = TRUE/FALSE, clave)
    autorizado <- reactiveVal(NULL)     # when the password was confirmed (POSIXct)

    quien <- function() tolower(trimws(as.character(tryCatch(usuario()$user, error = function(e) NULL) %||% "")))
    casa  <- function() as.character(tryCatch(usuario()$client_id, error = function(e) NULL) %||% NA_character_)
    puede <- function() isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE)) && nzchar(quien())
    registrar_log <- function(accion, texto) tryCatch(
      log_action(user = quien(), module = "acceso", action = accion, description = texto,
                 client_id = casa(), viewer_home_client_id = casa()),
      error = function(e) message("[PASSKEY] log_action failed"))

    lista <- reactive({
      version()
      if (!puede()) return(NULL)
      t <- .pk_tabla_leer()
      if (is.null(t)) return(NULL)
      passkey_listar(quien(), t)
    })

    abrir <- function() {
      if (!puede()) return(invisible(FALSE))
      aviso(NULL); autorizado(NULL); version(version() + 1L)
      showModal(modalDialog(
        title = tr("cuentas.passkey.titulo"),
        tags$p(tr("cuentas.passkey.texto")),
        if (isTRUE(tryCatch(visitando(), error = function(e) FALSE)))
          tags$p(class = "alert alert-info py-2 small", id = ns("visita"),
                 tr("cuentas.passkey.visita", usuario = trimws(as.character(usuario()$user %||% "")))),
        uiOutput(ns("lista")),
        tags$hr(),
        textInput(ns("dispositivo"), tr("cuentas.passkey.dispositivo"), width = "100%"),
        passwordInput(ns("pwd"), tr("cuentas.passkey.contrasena"), width = "100%"),
        uiOutput(ns("aviso")),
        footer = tagList(modalButton(tr("cuentas.passkey.cerrar")),
                         actionButton(ns("registrar"), tr("cuentas.passkey.registrar"), class = "btn btn-primary")),
        easyClose = TRUE))
      invisible(TRUE)
    }
    observeEvent(input$abrir, abrir())

    output$lista <- renderUI({
      l <- lista()
      if (is.null(l)) return(tags$p(class = "text-danger small", tr("cuentas.passkey.ilegible")))
      if (!nrow(l)) return(tags$p(class = "small text-muted", tr("cuentas.passkey.ninguno")))
      tags$div(
        tags$div(class = "small fw-semibold mb-1", tr("cuentas.passkey.lista")),
        lapply(seq_len(nrow(l)), function(i) {
          uso <- if (is.na(l$ultimo_uso[i])) "" else paste0(" · ", tr("cuentas.passkey.uso", fecha = .pk_fecha(l$ultimo_uso[i])))
          tags$div(class = "d-flex align-items-center gap-2 small mb-1",
            tags$span(class = "flex-grow-1", if (nzchar(l$dispositivo[i] %||% "")) l$dispositivo[i] else tr("cuentas.passkey.este_dispositivo"), " · ",
                      tr("cuentas.passkey.alta", fecha = .pk_fecha(l$alta[i])), uso),
            tags$button(type = "button", class = "btn btn-sm btn-outline-danger", `data-hd-espera` = "no",
              onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'});", ns("quitar"),
                                jsonlite::toJSON(l$id_credencial[i], auto_unbox = TRUE)),
              tr("cuentas.passkey.quitar")))
        }))
    })

    output$aviso <- renderUI({
      a <- aviso()
      if (is.null(a)) return(NULL)
      tags$div(class = paste("small mt-2", if (isTRUE(a$ok)) "text-success" else "text-danger"), tr(a$clave))
    })

    # 1. The password, then the device's own prompt (create()).
    observeEvent(input$registrar, {
      pwd <- isolate(input$pwd) %||% ""
      updateTextInput(session, "pwd", value = "")
      if (!puede()) return()
      if (!isTRUE(tryCatch(sesion_reautenticar(quien(), pwd), error = function(e) FALSE))) {
        aviso(list(ok = FALSE, clave = "cuentas.passkey.contrasena_mal")); return()
      }
      t <- .pk_tabla_leer()
      op <- if (is.null(t)) NULL else passkey_opciones_registro(quien(), tabla = t, ahora = ahora())
      if (is.null(op)) { aviso(list(ok = FALSE, clave = "cuentas.passkey.no_registrada")); return() }
      autorizado(ahora())
      aviso(NULL)
      session$sendCustomMessage("hdPasskeyCrear", list(opciones = op, input = ns("creada"),
                                                       dispositivo = isolate(input$dispositivo) %||% ""))
    })

    # 2. The device's answer: saved only within PASSKEY_AUTORIZA_S of the password.
    observeEvent(input$creada, {
      r <- input$creada
      cuando <- autorizado(); autorizado(NULL)
      if (!puede()) return()
      if (!is.null(r$error)) {
        aviso(list(ok = FALSE, clave = if (identical(r$error, "InvalidStateError")) "cuentas.passkey.ya_registrado"
                                      else "cuentas.passkey.cancelada"))
        return()
      }
      if (is.null(cuando) || as.numeric(difftime(ahora(), cuando, units = "secs")) > PASSKEY_AUTORIZA_S) {
        aviso(list(ok = FALSE, clave = "cuentas.passkey.no_registrada")); return()
      }
      if (isTRUE(passkey_registrar(quien(), r, ahora = ahora()))) {
        registrar_log("registrar_huella", tr("cuentas.passkey.log.registrar"))
        aviso(list(ok = TRUE, clave = "cuentas.passkey.registrada"))
        version(version() + 1L)
      } else aviso(list(ok = FALSE, clave = "cuentas.passkey.no_registrada"))
    })

    # Removing one of the person's own devices.
    observeEvent(input$quitar, {
      id <- input$quitar
      if (!puede() || !is.character(id) || length(id) != 1L || nchar(id) > 1400L || !grepl("^[A-Za-z0-9_-]+$", id)) return()
      if (isTRUE(passkey_quitar(quien(), id, ahora = ahora()))) {
        registrar_log("quitar_huella", tr("cuentas.passkey.log.quitar"))
        aviso(list(ok = TRUE, clave = "cuentas.passkey.quitada"))
      } else aviso(list(ok = FALSE, clave = "cuentas.passkey.no_quitada"))
      version(version() + 1L)
    })

    list(abrir = abrir)
  })
}
