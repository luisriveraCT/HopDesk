# =============================================================================
# R/mi_correo.R — «Mi correo»: the user registers or changes their own e-mail
#
# Correo del usuario, part 4 (hopdesk_coord/tablas/tareas/CORREO_USUARIO_paso0.md).
# Until now only an admin could set an account's e-mail (Usuarios ▸ ✎). Here
# the user does it themselves, from the ☰ panel (the line under their name)
# or from Panorama's notice (destino MI_CUENTA):
#
#   1. they type the address; the server checks it (format, not their current
#      one, not used by another account: the client's table and the global
#      index's fingerprint, T179) and mails a 6-digit code to it;
#   2. they type the code (MI_CORREO_MINUTOS to do it, MI_CORREO_INTENTOS
#      tries); only then the address is saved -- re-read, rebased (base =),
#      with its log row saying before and after -- and the e-mails that
#      waited for it (R/correos_pendientes.R) are delivered.
#
# The code proves the address is theirs before anything with the client's
# figures (the weekly e-mail) goes to it: a typo never receives them.
# Only the account at home: a staff member visiting a client writes nothing.
# The code lives in this session only (hashed); a reload starts again.
# =============================================================================

MI_CORREO_MINUTOS  <- 15L   # to type the code
MI_CORREO_INTENTOS <- 5L    # wrong codes before it must be asked again
MI_CORREO_CODIGOS  <- 5L    # codes one session may ask for

# Six random digits (openssl, never R's RNG).
mi_correo_codigo_nuevo <- function() {
  b <- as.integer(openssl::rand_bytes(3))
  sprintf("%06d", (b[1] * 65536L + b[2] * 256L + b[3]) %% 1000000L)
}
.mi_correo_hash <- function(x) as.character(openssl::sha256(enc2utf8(as.character(x))))

# The account's row in `usuarios` (live, by user name), or NULL.
.mi_correo_fila <- function(usuarios, usuario) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(NULL)
  vivo <- if ("deleted" %in% names(usuarios)) !(usuarios$deleted %in% TRUE) else rep(TRUE, nrow(usuarios))
  i <- which(vivo & tolower(trimws(usuarios$username)) == tolower(trimws(usuario)))
  if (length(i)) i[1] else NULL
}

# Checks a new address for `usuario` of client `cid`. `usuarios`: the
# client's table; `indice`: username_index.rds (or NULL: not checked there);
# `huella`: the address's fingerprint (or NA: unknown, not checked there).
# Returns list(error = <dictionary key> or NULL, correo = normalised). Pure.
mi_correo_revisar <- function(correo, usuario, cid, usuarios, indice = NULL, huella = NA_character_) {
  c0 <- correo_normalizar(correo %||% "")
  if (is.na(c0)) c0 <- ""
  mal <- function(k) list(error = k, correo = c0)
  e <- correo_error(c0)
  if (!is.null(e)) return(mal(e))
  i <- .mi_correo_fila(usuarios, usuario)
  if (is.null(i)) return(mal("cuentas.mi_correo.error.sin_cuenta"))
  actual <- correo_normalizar(usuarios$email[i] %||% NA_character_)
  if (!is.na(actual) && identical(actual, c0)) return(mal("cuentas.mi_correo.error.mismo"))
  vivo <- if ("deleted" %in% names(usuarios)) !(usuarios$deleted %in% TRUE) else rep(TRUE, nrow(usuarios))
  otros <- vivo & seq_len(nrow(usuarios)) != i
  em <- tolower(trimws(as.character(usuarios$email)))
  ex <- lapply(if ("emails_extra" %in% names(usuarios)) usuarios$emails_extra else rep(NA_character_, nrow(usuarios)),
               correos_extra_leer)
  if (any(otros & (em %in% c0 | vapply(ex, function(v) c0 %in% tolower(v), logical(1)))))
    return(mal("cuentas.mi_correo.error.ocupado"))
  if (is.data.frame(indice) && nrow(indice) && !is.na(huella) && "correo_huella" %in% names(indice)) {
    mio <- tolower(trimws(indice$username)) == tolower(trimws(usuario)) &
      tolower(trimws(indice$home_folder)) == tolower(trimws(cid))
    if (any(indice$active %in% TRUE & !mio & indice$correo_huella %in% huella))
      return(mal("cuentas.mi_correo.error.ocupado"))
  }
  list(error = NULL, correo = c0)
}

# Saves `correo` as `usuario`'s main address in client `cid`: strict re-read,
# the check again (another session may have taken it), rebased save with its
# log row (before and after). Returns list(ok, error = key, correos = the
# account's addresses now). Never delivers anything (the caller does).
mi_correo_guardar <- function(cid, usuario, correo, home = NULL) {
  usuarios <- auth_load_usuarios(client_id = cid)   # stop()s on a failed read
  indice <- tryCatch(.read_username_index(), error = function(e) NULL)
  huella <- tryCatch(correo_huella(correo), error = function(e) NA_character_)
  r <- mi_correo_revisar(correo, usuario, cid, usuarios, indice, huella)
  if (!is.null(r$error)) return(list(ok = FALSE, error = r$error))
  i <- .mi_correo_fila(usuarios, usuario)
  limpio <- function(x) { x <- tolower(trimws(as.character(x))); x[!is.na(x) & nzchar(x)] }
  antes <- limpio(c(usuarios$email[i], correos_extra_leer(if ("emails_extra" %in% names(usuarios)) usuarios$emails_extra[i] else NA)))
  nuevo <- usuarios
  nuevo$email[i] <- r$correo
  despues <- limpio(c(r$correo, correos_extra_leer(if ("emails_extra" %in% names(nuevo)) nuevo$emails_extra[i] else NA)))
  evento <- list(accion = "cambiar_mi_correo", modulo = "usuarios", usuario = usuario, home = home %||% cid,
                 descripcion = tr("cuentas.log.correos", usuario = usuario, idioma = "es"),
                 target_id = usuario,
                 metadata = list(correos = list(antes = antes, despues = despues), via = "mi_correo"))
  auth_save_usuarios(nuevo, client_id = cid, base = usuarios, evento = evento)
  list(ok = TRUE, error = NULL, correos = usuario_correos(nuevo[i, , drop = FALSE]))
}

# The e-mail with the code, in the client's theme and the user's language.
mi_correo_email_html <- function(nombre, codigo, tema = NULL, idioma = NULL) {
  idioma <- idioma %||% hd_idioma()
  t <- function(k, ...) .email_esc(tr(paste0("cuentas.mi_correo.correo.", k), ..., idioma = idioma))
  body <- sprintf(
    '<p style="margin:0 0 14px;">%s</p>
     <p style="margin:0 0 14px;font-family:Consolas,Menlo,monospace;font-size:30px;letter-spacing:8px;font-weight:bold;color:{{leg-encabezado-07090d}};">%s</p>
     <p style="margin:0;font-size:13px;color:{{texto-2}};">%s</p>',
    t("intro"), .email_esc(codigo), t("caduca", minutos = as.character(MI_CORREO_MINUTOS)))
  .email_shell(body, tema = tema, idioma = idioma,
               etiqueta = t("etiqueta"), titulo = t("saludo", nombre = nombre),
               tono = "primario", tono_suave = "primario-suave",
               preheader = t("preheader"),
               footer = .email_footer_default(t("pie"), idioma))
}

# The line under the user's name in the ☰ panel, only while the account has
# no confirmed address: a call to register one. Once it has one the line is
# gone (Luis: «ya no tiene función ahí»); it is changed from Ajustes › «Mi
# cuenta». A button (no form): it opens the dialog.
mi_correo_boton <- function(ns, correo) {
  sin <- is.null(correo) || is.na(correo) || !nzchar(correo)
  if (!sin) return(NULL)
  tags$button(type = "button", id = ns("abrir_boton"), `data-hd-espera` = "no",   # it only opens a dialog
    class = "btn btn-sm hd-mi-correo btn-warning",
    style = "flex-basis:100%; text-align:left; font-size:.75rem; padding:2px 0; color:inherit;",
    onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'});", ns("abrir")),
    icon("envelope"), " ",
    tr("cuentas.mi_correo.registrar"))
}

# The module. `usuario()`: current_user_info() (user, name, client_id);
# `visitando()`: TRUE while staff visits a client (nothing is written);
# `senal()`: changes when accounts change (shared$usuarios_db, T83);
# `tema()`: the session's theme for the e-mail (or NULL).
# Returns a reactive: list(correo = the main address or NA, leido = TRUE when
# the account was read) -- Panorama's notice reads it. Its attribute "abrir"
# opens the dialog from elsewhere (Ajustes › «Mi cuenta», settings_hub.R).
mi_correo_server <- function(id, usuario, visitando = function() FALSE, senal = function() 0,
                             tema = function() NULL, idioma = function() hd_idioma(), ahora = Sys.time) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    cambio <- reactiveVal(0L)
    pendiente <- reactiveVal(NULL)   # list(correo, hash, vence, intentos)
    pedidos <- reactiveVal(0L)

    estado <- reactive({
      senal(); cambio()
      info <- usuario()
      if (is.null(info) || !nzchar(info$user %||% "") || identical(info$user, "unknown"))
        return(list(correo = NA_character_, leido = FALSE))
      us <- tryCatch(auth_load_usuarios(client_id = info$client_id), error = function(e) NULL)
      i <- .mi_correo_fila(us, info$user)
      if (is.null(i)) return(list(correo = NA_character_, leido = FALSE))
      c0 <- correo_normalizar(us$email[i] %||% NA_character_)
      list(correo = if (!is.na(c0) && is.null(correo_error(c0))) c0 else NA_character_, leido = TRUE)
    })

    paso1 <- function(valor = "", error = NULL) showModal(modalDialog(
      title = tagList(icon("envelope"), " ", tr("cuentas.mi_correo.titulo")),
      tags$p(class = "small text-muted", tr("cuentas.mi_correo.ayuda")),
      textInput(ns("correo"), tr("cuentas.mi_correo.campo"), value = valor, width = "100%"),
      if (!is.null(error)) tags$div(class = "text-danger small", role = "alert", error),
      tags$script(HTML(sprintf("setTimeout(function(){var e=document.getElementById('%s'); if (e) e.focus();}, 300);",
                               ns("correo")))),
      footer = tagList(modalButton(tr("comun.cancelar")),
                       actionButton(ns("mandar"), tr("cuentas.mi_correo.mandar"), class = "btn btn-primary")),
      easyClose = TRUE))

    paso2 <- function(correo, error = NULL) showModal(modalDialog(
      title = tagList(icon("envelope"), " ", tr("cuentas.mi_correo.titulo")),
      tags$p(tr("cuentas.mi_correo.enviado", correo = correo, minutos = as.character(MI_CORREO_MINUTOS))),
      textInput(ns("codigo"), tr("cuentas.mi_correo.codigo"), width = "100%"),
      if (!is.null(error)) tags$div(class = "text-danger small", role = "alert", error),
      tags$script(HTML(sprintf("setTimeout(function(){var e=document.getElementById('%s'); if (e) e.focus();}, 300);",
                               ns("codigo")))),
      footer = tagList(actionButton(ns("otro"), tr("cuentas.mi_correo.otro"), class = "btn btn-outline-secondary"),
                       actionButton(ns("confirmar"), tr("cuentas.mi_correo.confirmar"), class = "btn btn-primary")),
      easyClose = FALSE))

    abrir <- function() {
      if (isTRUE(visitando())) {
        showNotification(tr("cuentas.mi_correo.error.visitando"), type = "warning"); return(invisible(FALSE))
      }
      e <- isolate(estado())$correo
      paso1(if (is.na(e)) "" else e)
      invisible(TRUE)
    }
    observeEvent(input$abrir, abrir(), ignoreInit = TRUE)

    observeEvent(input$otro, { pendiente(NULL); paso1(input$correo %||% "") }, ignoreInit = TRUE)

    observeEvent(input$mandar, {
      if (isTRUE(visitando())) return()
      # The own e-mail (with «forgot my password») is how a stolen session keeps
      # the account: 12 h, fingerprint again (R/sesion_pase.R).
      if (!credencial_fresca(session, "cambiar_correo", "mandar")) return()
      info <- usuario()
      if (pedidos() >= MI_CORREO_CODIGOS) { paso1(input$correo, tr("cuentas.mi_correo.error.muchos")); return() }
      us <- tryCatch(auth_load_usuarios(client_id = info$client_id), error = function(e) NULL)
      if (is.null(us)) { paso1(input$correo, tr("cuentas.mi_correo.error.no_se_leyo")); return() }
      indice <- tryCatch(.read_username_index(), error = function(e) NULL)
      huella <- tryCatch(correo_huella(correo_normalizar(input$correo %||% "")), error = function(e) NA_character_)
      r <- mi_correo_revisar(input$correo, info$user, info$client_id, us, indice, huella)
      if (!is.null(r$error)) { paso1(input$correo, tr(r$error)); return() }
      codigo <- mi_correo_codigo_nuevo()
      pedidos(pedidos() + 1L)
      enviado <- tryCatch(isTRUE(send_email(r$correo, tr("cuentas.mi_correo.correo.asunto", idioma = idioma()),
                                            mi_correo_email_html(info$name %||% info$user, codigo, tema = tema(), idioma = idioma()),
                                            queue_on_fail = FALSE)),
                          error = function(e) FALSE)
      if (!enviado) { paso1(input$correo, tr("cuentas.mi_correo.error.no_salio")); return() }
      pendiente(list(correo = r$correo, hash = .mi_correo_hash(codigo),
                     vence = as.POSIXct(ahora(), tz = "UTC") + MI_CORREO_MINUTOS * 60, intentos = 0L))
      paso2(r$correo)
    }, ignoreInit = TRUE)

    observeEvent(input$confirmar, {
      if (isTRUE(visitando())) return()
      p <- pendiente()
      if (is.null(p)) { paso1(input$correo %||% ""); return() }
      if (as.POSIXct(ahora(), tz = "UTC") > p$vence || p$intentos >= MI_CORREO_INTENTOS) {
        pendiente(NULL); paso1(p$correo, tr("cuentas.mi_correo.error.caduco")); return()
      }
      cod <- gsub("[^0-9]", "", input$codigo %||% "")
      if (!identical(.mi_correo_hash(cod), p$hash)) {
        p$intentos <- p$intentos + 1L; pendiente(p)
        paso2(p$correo, tr("cuentas.mi_correo.error.codigo")); return()
      }
      info <- usuario()
      g <- tryCatch(mi_correo_guardar(info$client_id, info$user, p$correo),
                    error = function(e) { message("[MI_CORREO] save failed: ", conditionMessage(e)); list(ok = FALSE, error = "cuentas.mi_correo.error.no_guardo") })
      if (!isTRUE(g$ok)) { paso2(p$correo, tr(g$error)); return() }
      pendiente(NULL)
      removeModal()
      cambio(cambio() + 1L)
      ent <- tryCatch(correos_pendientes_entregar(info$client_id, info$user, g$correos, quien = info$user),
                      error = function(e) { message("[MI_CORREO] pending e-mails not delivered: ", conditionMessage(e)); NULL })
      n <- if (is.null(ent)) 0L else ent$enviados
      showNotification(if (n > 0L) tr_n("cuentas.mi_correo.listo_con", n) else tr("cuentas.mi_correo.listo"),
                       type = "message", duration = 5)
    }, ignoreInit = TRUE)

    attr(estado, "abrir") <- abrir
    estado
  })
}
