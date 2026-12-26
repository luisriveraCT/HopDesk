# =============================================================================
# R/multifirma_intervencion_staff.R
# «Intervenciones de multifirma» in Niveles › Solicitudes: HopDesk's side of
# the intervention (INT_multifirma_paso0b.md §2.3-2.5), over the core
# (R/multifirma_intervencion.R).
#   - the top tier (can_manage_hopdesk_perms): authorizes a request, picking
#     the staff member who applies, with a fresh signature bound to the
#     change (password typed now, or the passkey with contexto =
#     cambio_sha256; the 12 h credential never counts); denies it with a
#     reason; revokes a key; resumes an objected case B with a reason; reads
#     the legal representative's PDF;
#   - staff with can_apply_multifirma_intervencion: uploads case B (the
#     client, the signed PDF, its folio, the whole change) and, holding the
#     key, applies it once after the 72 h notice, with a fresh signature.
# Nobody enters the client: the list shows the folio, the client, the change
# and the state, nothing of the client's data.
# The PDF is kept in hd-admin/adjuntos/multifirma_intervencion/<sha256>.pdf
# (the attachments' store); the request keeps its folio and SHA-256.
# Mounted by tiersServer (R/tiers_module.R); each action asks the session's
# own staff permissions again (never «ver como»).
# =============================================================================

MFI_PDF_MAX <- 10 * 1024^2
MFI_PDF_PREFIJO <- "hd-admin/adjuntos/multifirma_intervencion/"

.mfis_pdf_llave <- function(sha) paste0(MFI_PDF_PREFIJO, sha, ".pdf")

# The bytes of an uploaded file, when it is a PDF of an allowed size. NULL otherwise.
multifirma_intervencion_pdf_bytes <- function(ruta) {
  if (!is.character(ruta) || length(ruta) != 1L || !file.exists(ruta)) return(NULL)
  n <- file.size(ruta)
  if (is.na(n) || n <= 0 || n > MFI_PDF_MAX) return(NULL)
  b <- readBin(ruta, "raw", n)
  if (length(b) < 5L || !identical(rawToChar(b[1:5]), "%PDF-")) return(NULL)
  b
}

# HopDesk's accounts that may hold a key: live, staff, not the top tier, with
# can_apply_multifirma_intervencion (defaults and their own switches).
multifirma_intervencion_staff_elegibles <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(character())
  ok <- vapply(seq_len(nrow(usuarios)), function(i) {
    c_ <- .mf_cuenta(usuarios[i, , drop = FALSE])
    if (is.null(c_) || !isTRUE(c_$viva) || !is_staff_tier(c_$tier) || nivel_es_tope(c_$tier)) return(FALSE)
    p <- permisos_resueltos(c_$tier, { x <- usuarios$permisos[i] %||% NA; if (is.na(x)) "{}" else as.character(x) })
    isTRUE(p[["can_apply_multifirma_intervencion"]])
  }, logical(1))
  .mf_usuario(usuarios$username[ok])
}

.mfis_columnas <- function() c(
  list(col_texto("cliente", "tablas.ajustes.multifirma.intervencion.staff.col.cliente")),
  .mfc_columnas_int(),
  list(col_texto("pedida_por", "tablas.ajustes.multifirma.intervencion.staff.col.pedida_por"),
       col_texto("grantee", "tablas.ajustes.multifirma.intervencion.staff.col.grantee")))

# Rows for HopDesk: the card's, plus the client's name and the people.
multifirma_intervencion_staff_filas <- function(df, nombres = character()) {
  base <- multifirma_intervencion_filas(df)
  if (!nrow(base)) return(cbind(base, cliente = character(), pedida_por = character(), grantee = character()))
  i <- match(base$id, df$id)
  cid <- df$client_id[i]
  base$cliente <- ifelse(cid %in% names(nombres), unname(nombres[cid]), cid)
  base$pedida_por <- df$pedida_por[i]
  base$grantee <- ifelse(is.na(df$grantee[i]), "", df$grantee[i])
  base
}

multifirma_intervencion_staff_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "mt-3", shiny::uiOutput(ns("cuerpo")))
}

# quien: the session's login. es_principal / puede_aplicar: reactives over
# the session's OWN staff permissions. clientes: named vector (names = the
# clients' names, values = their ids). log_evento(accion, descripcion,
# metadata): the module's event for the writes (T72).
multifirma_intervencion_staff_server <- function(id, quien, es_principal, puede_aplicar, clientes, evento) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    version <- shiny::reactiveVal(0L)
    refrescar <- function() version(version() + 1L)
    pendiente <- shiny::reactiveVal(NULL)   # list(tipo, id, folio, contexto, grantee)

    principal <- function() isTRUE(tryCatch(es_principal(), error = function(e) FALSE))
    aplica    <- function() isTRUE(tryCatch(puede_aplicar(), error = function(e) FALSE))
    ve        <- function() principal() || aplica()
    yo        <- function() .mf_usuario(tryCatch(quien(), error = function(e) NA_character_))
    aviso     <- function(codigo, tipo = "warning")
      showNotification(multifirma_intervencion_motivo_texto(codigo %||% "otro"), type = tipo, duration = 6)
    staff_usuarios <- function() tryCatch(auth_load_usuarios(client_id = .HD_ADMIN_CID), error = function(e) NULL)
    cambiada_de <- function(usuarios) {
      if (!is.data.frame(usuarios)) return(NA)
      usuarios$password_changed_at[match(yo(), .mf_usuario(usuarios$username))]
    }

    datos <- shiny::reactive({
      version()
      if (!ve()) return(list(df = NULL, error = FALSE))
      tryCatch(list(df = multifirma_intervenciones_leer(), error = FALSE), error = function(e) list(df = NULL, error = TRUE))
    })
    nombres <- shiny::reactive({
      cl <- tryCatch(clientes(), error = function(e) character())
      if (!length(cl)) character() else stats::setNames(names(cl), unname(cl))
    })
    filas <- shiny::reactive(multifirma_intervencion_staff_filas(if (ve()) datos()$df, nombres()))
    tabla <- hd_table_server("tabla", tabla = "multifirma_intervenciones_staff", datos = filas,
                             columnas = .mfis_columnas(), piezas = c("sel_fila", "buscar"),
                             vacio = "tablas.ajustes.multifirma.intervencion.vacio")
    elegida <- function() {
      d <- datos()$df; id <- tabla$seleccion()
      if (!is.data.frame(d) || !length(id)) return(NULL)
      i <- match(id[1], d$id)
      if (is.na(i)) NULL else d[i, , drop = FALSE]
    }

    output$cuerpo <- shiny::renderUI({
      if (!ve()) return(NULL)
      d <- datos()
      shiny::tagList(
        shiny::tags$p(class = "small fw-semibold text-muted mb-1", tr("tablas.ajustes.multifirma.intervencion.staff.titulo")),
        if (isTRUE(d$error)) shiny::tags$div(class = "alert alert-warning py-1 px-2 small",
                                             tr("tablas.ajustes.multifirma.intervencion.lectura_fallida")),
        hd_table_ui(ns("tabla"), alto = "30vh"),
        shiny::uiOutput(ns("detalle")),
        shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
          if (principal()) shiny::tagList(
            shiny::actionButton(ns("autorizar"), shiny::tagList(shiny::icon("key"), " ", tr("tablas.ajustes.multifirma.intervencion.staff.autorizar")),
                                class = "btn btn-sm btn-primary"),
            shiny::actionButton(ns("negar"), tr("tablas.ajustes.multifirma.intervencion.staff.negar"), class = "btn btn-sm btn-outline-danger"),
            shiny::actionButton(ns("revocar"), tr("tablas.ajustes.multifirma.intervencion.staff.revocar"), class = "btn btn-sm btn-outline-danger"),
            shiny::actionButton(ns("reanudar"), tr("tablas.ajustes.multifirma.intervencion.staff.reanudar"), class = "btn btn-sm btn-outline-primary"),
            shiny::downloadButton(ns("pdf"), tr("tablas.ajustes.multifirma.intervencion.staff.pdf"), class = "btn btn-sm btn-outline-secondary")),
          if (aplica()) shiny::tagList(
            shiny::actionButton(ns("aplicar"), shiny::tagList(shiny::icon("check"), " ", tr("tablas.ajustes.multifirma.intervencion.staff.aplicar")),
                                class = "btn btn-sm btn-success"),
            shiny::actionButton(ns("subir_b"), shiny::tagList(shiny::icon("file-pdf"), " ", tr("tablas.ajustes.multifirma.intervencion.staff.subir_b")),
                                class = "btn btn-sm btn-outline-primary"))))
    })

    output$detalle <- shiny::renderUI({
      p <- elegida()
      if (is.null(p)) return(NULL)
      r <- tryCatch(jsonlite::fromJSON(p$respaldo, simplifyVector = TRUE), error = function(e) list())
      respaldo <- if (identical(p$caso, "B"))
        tr("tablas.ajustes.multifirma.intervencion.staff.respaldo_b", folio = r$pdf_folio %||% "", sha = substr(r$pdf_sha256 %||% "", 1, 12))
      else tr("tablas.ajustes.multifirma.intervencion.staff.respaldo_a",
              firmantes = paste(unique(as.character(r$firmas$usuario %||% character())), collapse = ", "))
      shiny::tags$div(class = "border rounded p-2 mt-2 small",
        shiny::tags$p(class = "mb-1", shiny::tags$strong(multifirma_intervencion_filas(p)$resumen)),
        shiny::tags$p(class = "mb-1", respaldo),
        if (!is.na(p$motivo)) shiny::tags$p(class = "mb-1 text-muted", tr("tablas.ajustes.multifirma.intervencion.staff.motivo", motivo = p$motivo)),
        shiny::tags$p(class = "mb-0 text-muted", tr("tablas.ajustes.multifirma.detalle.huella", sha = substr(p$cambio_sha256, 1, 12))))
    })

    # ── The signing step (authorize, apply): password typed now or passkey ──
    huella_disponible <- function() {
      if (!isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) return(FALSE)
      t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
      !is.null(t) && nrow(passkey_listar(yo(), t)) > 0L
    }
    modal_firma <- function(titulo, texto, extra = NULL) hd_modal(
      titulo = shiny::tagList(shiny::icon("signature"), " ", titulo), easyClose = FALSE, cerrar_id = ns("cancelar"),
      shiny::tags$p(class = "mb-2", shiny::tags$strong(texto)),
      extra,
      if (huella_disponible()) shiny::div(class = "hd-passkey-boton mb-2",
        shiny::actionButton(ns("huella"), shiny::tagList(shiny::icon("fingerprint"), " ", tr("tablas.ajustes.multifirma.firma.huella")),
                            class = "btn btn-sm btn-outline-primary")),
      shiny::tags$p(class = "small text-muted", tr("tablas.ajustes.multifirma.firma.ayuda")),
      shiny::passwordInput(ns("pwd"), tr("tablas.ajustes.multifirma.firma.contrasena"), width = "100%"),
      shiny::div(class = "d-flex gap-2 justify-content-end mt-2",
        shiny::actionButton(ns("cancelar"), tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
        shiny::actionButton(ns("firma_ok"), shiny::tagList(shiny::icon("signature"), " ", tr("tablas.ajustes.multifirma.firma.boton")),
                            class = "btn btn-sm btn-primary")))
    shiny::observeEvent(input$cancelar, { pendiente(NULL); removeModal() }, ignoreInit = TRUE)

    firma_lista <- function() {
      pd <- pendiente()
      if (is.null(pd) || !pd$tipo %in% c("autorizar", "aplicar")) return(NULL)
      if (identical(pd$tipo, "autorizar") && !principal()) return(NULL)
      if (identical(pd$tipo, "aplicar") && !aplica()) return(NULL)
      pd
    }
    shiny::observeEvent(input$firma_ok, {
      pd <- firma_lista()
      if (is.null(pd)) return()
      pwd <- input$pwd %||% ""
      shiny::updateTextInput(session, "pwd", value = "")
      if (!isTRUE(tryCatch(sesion_reautenticar(yo(), pwd), error = function(e) FALSE))) {
        showNotification(tr("tablas.ajustes.multifirma.motivo.contrasena_incorrecta"), type = "error", duration = 5)
        return()
      }
      completar(pd, "contrasena")
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$huella, {
      pd <- firma_lista()
      if (is.null(pd)) return()
      t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
      op <- if (is.null(t)) NULL else tryCatch(passkey_opciones_firma("multifirma", yo(), tabla = t, contexto = pd$contexto),
                                               error = function(e) NULL)
      if (is.null(op)) { showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5); return() }
      session$sendCustomMessage("hdPasskeyFirmar", list(opciones = op, input = ns("huella_firma")))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$huella_firma, {
      pd <- firma_lista()
      if (is.null(pd)) return()
      r <- input$huella_firma
      if (!is.null(r$error)) {
        if (!identical(r$error, "NotAllowedError")) showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5)
        return()
      }
      if (!isTRUE(tryCatch(passkey_confirmar_multifirma(yo(), r, pd$contexto), error = function(e) FALSE))) {
        showNotification(tr("tablas.ajustes.multifirma.motivo.huella"), type = "warning", duration = 5)
        return()
      }
      completar(pd, "huella")
    }, ignoreInit = TRUE)

    completar <- function(pd, metodo) {
      usuarios <- staff_usuarios()
      if (is.null(usuarios)) { aviso("error_guardar"); return() }
      pendiente(NULL); removeModal()
      if (identical(pd$tipo, "autorizar")) {
        ev <- evento("multifirma_intervencion_autorizar",
                     tr("tablas.ajustes.multifirma.log.int_autorizar", idioma = "es", folio = pd$folio, staff = pd$grantee),
                     list(folio = pd$folio, grantee = pd$grantee))
        r <- tryCatch(modificar_multifirma_intervencion_autorizar(pd$id, yo(), pd$grantee,
                        multifirma_intervencion_staff_elegibles(usuarios), metodo, cambiada_de(usuarios), evento = ev),
                      error = function(e) .mfi_res(FALSE, "error_guardar"))
        if (isTRUE(r$ok)) despues(pd$id, "int_autorizada", ev)
        if (isTRUE(r$ok)) showNotification(tr("tablas.ajustes.multifirma.intervencion.staff.aviso.autorizada"), type = "message", duration = 6)
        else aviso(r$motivo)
      } else {
        ev <- evento("multifirma_intervencion_aplicar", tr("tablas.ajustes.multifirma.log.int_aplicar", idioma = "es", folio = pd$folio),
                     list(folio = pd$folio))
        r <- tryCatch(modificar_multifirma_intervencion_aplicar(pd$id, yo(), metodo, cambiada_de(usuarios), evento = ev),
                      error = function(e) .mfi_res(FALSE, "error_aplicar"))
        if (isTRUE(r$ok)) despues(pd$id, "int_aplicada", ev)
        # A change that no longer matches (the configuration moved, or the
        # change was altered) cancels it: that is logged too.
        if (!isTRUE(r$ok) && r$motivo %in% c("config_cambio", "cambio_alterado")) {
          cancel <- evento("multifirma_intervencion_cancelar",
                           tr("tablas.ajustes.multifirma.log.int_cancelar", idioma = "es", folio = pd$folio),
                           list(folio = pd$folio, motivo = r$motivo))
          multifirma_intervencion_registro_cliente(.HD_ADMIN_CID, cancel)
          despues(pd$id, NULL, cancel)
        }
        if (isTRUE(r$ok)) showNotification(tr("tablas.ajustes.multifirma.intervencion.staff.aviso.aplicada"), type = "message", duration = 6)
        else aviso(r$motivo)
      }
      refrescar()
    }

    # After a write: who hears of it (e-mail) and the client's copy of the log line.
    despues <- function(id, tipo_correo, ev) {
      fila <- tryCatch({ d <- multifirma_intervenciones_leer(); d[d$id %in% id, , drop = FALSE] }, error = function(e) NULL)
      if (!is.data.frame(fila) || nrow(fila) != 1L) return(invisible())
      if (!is.null(tipo_correo)) multifirma_intervencion_avisar(fila, tipo_correo)
      multifirma_intervencion_registro_cliente(fila$client_id, ev)
    }

    seleccion_o_aviso <- function() {
      p <- elegida()
      if (is.null(p)) showNotification(tr("tablas.ajustes.multifirma.motivo.sin_seleccion"), type = "warning")
      p
    }

    # ── The top tier ──
    shiny::observeEvent(input$autorizar, {
      if (!principal()) return()
      p <- seleccion_o_aviso(); if (is.null(p)) return()
      if (!identical(p$estado, "pedida")) { aviso("no_pendiente"); return() }
      usuarios <- staff_usuarios()
      if (is.null(usuarios)) { aviso("error_guardar"); return() }
      opciones <- setdiff(multifirma_intervencion_staff_elegibles(usuarios), c(yo(), .mf_usuario(p$pedida_por)))
      if (!length(opciones)) { aviso("staff_no_valido"); return() }
      pendiente(list(tipo = "autorizar_elegir", id = p$id, folio = p$folio, contexto = p$cambio_sha256))
      showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.intervencion.staff.autorizar"), easyClose = FALSE, cerrar_id = ns("cancelar"),
        shiny::tags$p(class = "small", tr("tablas.ajustes.multifirma.intervencion.staff.autorizar_texto", folio = p$folio)),
        shiny::selectInput(ns("grantee"), tr("tablas.ajustes.multifirma.intervencion.staff.grantee_elegir"), choices = opciones, width = "100%"),
        shiny::div(class = "d-flex gap-2 justify-content-end mt-2",
          shiny::actionButton(ns("cancelar"), tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("autorizar_seguir"), tr("tablas.ajustes.multifirma.intervencion.staff.seguir"), class = "btn btn-sm btn-primary"))))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$autorizar_seguir, {
      pd <- pendiente()
      if (is.null(pd) || !identical(pd$tipo, "autorizar_elegir") || !principal()) return()
      pd$tipo <- "autorizar"; pd$grantee <- .mf_usuario(input$grantee %||% NA_character_)
      pendiente(pd)
      showModal(modal_firma(tr("tablas.ajustes.multifirma.intervencion.staff.autorizar"),
                                   tr("tablas.ajustes.multifirma.intervencion.staff.firma_autorizar", folio = pd$folio, staff = pd$grantee)))
    }, ignoreInit = TRUE)

    con_motivo <- function(tipo, p) {
      pendiente(list(tipo = tipo, id = p$id, folio = p$folio))
      showModal(hd_modal(titulo = tr(paste0("tablas.ajustes.multifirma.intervencion.staff.", tipo)), easyClose = FALSE, cerrar_id = ns("cancelar"),
        shiny::tags$p(class = "small", tr(paste0("tablas.ajustes.multifirma.intervencion.staff.", tipo, "_texto"), folio = p$folio)),
        shiny::textInput(ns("motivo"), tr("tablas.ajustes.multifirma.intervencion.staff.motivo_campo"), width = "100%"),
        shiny::div(class = "d-flex gap-2 justify-content-end mt-2",
          shiny::actionButton(ns("cancelar"), tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("motivo_ok"), tr(paste0("tablas.ajustes.multifirma.intervencion.staff.", tipo)), class = "btn btn-sm btn-danger"))))
    }
    shiny::observeEvent(input$negar, {
      if (!principal()) return()
      p <- seleccion_o_aviso(); if (is.null(p)) return()
      if (!identical(p$estado, "pedida")) { aviso("no_pendiente"); return() }
      con_motivo("negar", p)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$reanudar, {
      if (!principal()) return()
      p <- seleccion_o_aviso(); if (is.null(p)) return()
      if (!identical(p$estado, "objetada")) { aviso("no_pendiente"); return() }
      con_motivo("reanudar", p)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$revocar, {
      if (!principal()) return()
      p <- seleccion_o_aviso(); if (is.null(p)) return()
      if (!p$estado %in% c("autorizada", "objetada")) { aviso("no_pendiente"); return() }
      pendiente(list(tipo = "revocar", id = p$id, folio = p$folio))
      showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.intervencion.staff.revocar"), easyClose = FALSE, cerrar_id = ns("cancelar"),
        shiny::tags$p(tr("tablas.ajustes.multifirma.intervencion.staff.revocar_texto", folio = p$folio)),
        shiny::div(class = "d-flex gap-2 justify-content-end mt-2",
          shiny::actionButton(ns("cancelar"), tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("revocar_ok"), tr("tablas.ajustes.multifirma.intervencion.staff.revocar"), class = "btn btn-sm btn-danger"))))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$motivo_ok, {
      pd <- pendiente()
      if (is.null(pd) || !pd$tipo %in% c("negar", "reanudar") || !principal()) return()
      motivo <- substr(trimws(input$motivo %||% ""), 1L, 300L)
      ev <- evento(paste0("multifirma_intervencion_", pd$tipo),
                   tr(paste0("tablas.ajustes.multifirma.log.int_", pd$tipo), idioma = "es", folio = pd$folio, motivo = motivo),
                   list(folio = pd$folio, motivo = motivo))
      r <- tryCatch(if (identical(pd$tipo, "negar")) modificar_multifirma_intervencion_negar(pd$id, yo(), motivo, evento = ev)
                    else modificar_multifirma_intervencion_reanudar(pd$id, yo(), motivo, evento = ev),
                    error = function(e) .mfi_res(FALSE, "error_guardar"))
      if (!isTRUE(r$ok)) { aviso(r$motivo); return() }   # sin_motivo: the dialog stays open
      despues(pd$id, if (identical(pd$tipo, "negar")) "int_negada" else "int_reanudada", ev)
      pendiente(NULL); removeModal()
      showNotification(tr(paste0("tablas.ajustes.multifirma.intervencion.staff.aviso.", pd$tipo)), type = "message", duration = 6)
      refrescar()
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$revocar_ok, {
      pd <- pendiente()
      if (is.null(pd) || !identical(pd$tipo, "revocar") || !principal()) return()
      pendiente(NULL); removeModal()
      ev <- evento("multifirma_intervencion_revocar", tr("tablas.ajustes.multifirma.log.int_revocar", idioma = "es", folio = pd$folio),
                   list(folio = pd$folio))
      r <- tryCatch(modificar_multifirma_intervencion_revocar(pd$id, yo(), evento = ev),
                    error = function(e) .mfi_res(FALSE, "error_guardar"))
      if (isTRUE(r$ok)) despues(pd$id, NULL, ev)
      if (isTRUE(r$ok)) showNotification(tr("tablas.ajustes.multifirma.intervencion.staff.aviso.revocar"), type = "message", duration = 6)
      else aviso(r$motivo)
      refrescar()
    }, ignoreInit = TRUE)

    # The legal representative's PDF (case B), for the top tier only.
    output$pdf <- shiny::downloadHandler(
      filename = function() { p <- elegida(); paste0(if (is.null(p)) "intervencion" else p$folio, ".pdf") },
      content = function(file) {
        p <- elegida()
        r <- if (is.null(p)) list() else tryCatch(jsonlite::fromJSON(p$respaldo, simplifyVector = TRUE), error = function(e) list())
        sha <- r$pdf_sha256 %||% ""
        b <- if (principal() && identical(p$caso, "B") && grepl("^[0-9a-f]{64}$", sha))
          tryCatch(almacen_leer(ADJ_ALMACEN_ACTUAL, .HD_ADMIN_CID, .mfis_pdf_llave(sha)), error = function(e) NULL)
        if (is.null(b) || !identical(adjdoc_sha256(b), sha)) {
          aviso("sin_pdf"); writeBin(raw(0), file); return(invisible())
        }
        writeBin(b, file)
      })

    # ── Staff with the permission: apply with the key ──
    shiny::observeEvent(input$aplicar, {
      if (!aplica()) return()
      p <- seleccion_o_aviso(); if (is.null(p)) return()
      if (!identical(.mf_usuario(p$grantee), yo())) { aviso("sin_llave"); return() }
      if (!identical(p$estado, "autorizada") || !is.na(p$usada_at)) { aviso("llave_no_vigente"); return() }
      if (Sys.time() < p$aviso_hasta) { aviso("en_aviso"); return() }
      pendiente(list(tipo = "aplicar", id = p$id, folio = p$folio, contexto = p$cambio_sha256))
      showModal(modal_firma(tr("tablas.ajustes.multifirma.intervencion.staff.aplicar"),
                                   tr("tablas.ajustes.multifirma.intervencion.staff.firma_aplicar", folio = p$folio,
                                      resumen = multifirma_intervencion_filas(p)$resumen)))
    }, ignoreInit = TRUE)

    # ── Staff with the permission: upload case B ──
    cliente_b <- shiny::reactive({
      c_ <- as.character(input$b_cliente %||% "")
      cl <- tryCatch(clientes(), error = function(e) character())
      if (length(c_) == 1L && nzchar(c_) && c_ %in% cl) c_ else NULL
    })
    shiny::observeEvent(input$subir_b, {
      if (!aplica()) return()
      pendiente(list(tipo = "subir_b"))
      showModal(hd_modal(titulo = tr("tablas.ajustes.multifirma.intervencion.staff.subir_b"), easyClose = FALSE, cerrar_id = ns("cancelar"),
        shiny::tags$p(class = "small", tr("tablas.ajustes.multifirma.intervencion.staff.subir_b_texto")),
        shiny::selectInput(ns("b_cliente"), tr("tablas.ajustes.multifirma.intervencion.staff.col.cliente"),
                           choices = c(stats::setNames("", tr("tablas.ajustes.multifirma.intervencion.staff.elige_cliente")),
                                       tryCatch(clientes(), error = function(e) character())), width = "100%"),
        shiny::fileInput(ns("b_pdf"), tr("tablas.ajustes.multifirma.intervencion.staff.pdf_campo"), accept = ".pdf", width = "100%"),
        shiny::textInput(ns("b_folio"), tr("tablas.ajustes.multifirma.intervencion.staff.folio_campo"), width = "100%"),
        shiny::uiOutput(ns("b_form")),
        shiny::div(class = "d-flex gap-2 justify-content-end mt-2",
          shiny::actionButton(ns("cancelar"), tr("comun.cancelar"), class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton(ns("subir_b_ok"), tr("tablas.ajustes.multifirma.intervencion.staff.subir_b_boton"), class = "btn btn-sm btn-primary"))))
    }, ignoreInit = TRUE)
    output$b_form <- shiny::renderUI({
      cid <- cliente_b()
      if (is.null(cid) || !aplica()) return(NULL)
      cfg <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
      usuarios <- tryCatch(auth_load_usuarios(client_id = cid), error = function(e) NULL)
      if (is.null(cfg) || is.null(usuarios))
        return(shiny::tags$div(class = "alert alert-warning py-1 px-2 small", tr("tablas.ajustes.multifirma.lectura_fallida")))
      if (!identical(cfg$estado, "encendida"))
        return(shiny::tags$div(class = "alert alert-warning py-1 px-2 small", multifirma_intervencion_motivo_texto("no_encendida")))
      .mfc_form_config(multifirma_elegibles_nombrados(usuarios), cfg, con_quien = TRUE, ns = ns)
    })
    shiny::observeEvent(input$subir_b_ok, {
      pd <- pendiente()
      if (is.null(pd) || !identical(pd$tipo, "subir_b") || !aplica()) return()
      cid <- cliente_b()
      if (is.null(cid)) { aviso("no_existe"); return() }
      bytes <- multifirma_intervencion_pdf_bytes(input$b_pdf$datapath %||% NA_character_)
      if (is.null(bytes)) { aviso("sin_pdf"); return() }
      folio <- substr(trimws(input$b_folio %||% ""), 1L, 60L)
      actual <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
      usuarios <- tryCatch(auth_load_usuarios(client_id = cid), error = function(e) NULL)
      if (is.null(actual) || is.null(usuarios)) { aviso("error_guardar"); return() }
      nueva <- multifirma_config_del_form(input$mfc_firmantes, input$mfc_m, input$mfc_obligatorio, input$mfc_acciones,
                                          input$mfc_quien %||% actual$quien_cambia, input$mfc_apagar, actual$firmantes)
      sha <- adjdoc_sha256(bytes)
      # The PDF first: a request whose PDF was not kept would point at nothing.
      guardado <- tryCatch({ almacen_guardar(ADJ_ALMACEN_ACTUAL, .mfis_pdf_llave(sha), bytes, "application/pdf"); TRUE },
                           error = function(e) FALSE)
      # The key is the PDF's own SHA-256 and is never overwritten: one already
      # there is this same PDF (checked, not assumed).
      if (!guardado) guardado <- isTRUE(tryCatch(
        identical(adjdoc_sha256(almacen_leer(ADJ_ALMACEN_ACTUAL, .HD_ADMIN_CID, .mfis_pdf_llave(sha))), sha), error = function(e) FALSE))
      if (!guardado) { aviso("error_guardar"); return() }
      ev <- evento("multifirma_intervencion_pedir",
                   tr("tablas.ajustes.multifirma.log.int_pedir_b", idioma = "es", cliente = cid, folio = folio),
                   list(cliente = cid, caso = "B", pdf_folio = folio, pdf_sha256 = sha))
      r <- tryCatch(modificar_multifirma_intervencion_pedir_b(cid, list(config = nueva), sha, folio, yo(), usuarios, evento = ev),
                    error = function(e) .mfi_res(FALSE, "error_guardar"))
      if (isTRUE(r$ok)) {
        d <- tryCatch(multifirma_intervenciones_de(cid), error = function(e) NULL)
        nueva_id <- if (is.data.frame(d)) d$id[d$estado %in% "pedida"][1] else NA
        if (!is.na(nueva_id)) despues(nueva_id, "int_pedida", ev)
      }
      if (!isTRUE(r$ok)) {
        if (identical(r$motivo, "config_invalida") && length(r$detalle)) {
          showNotification(multifirma_motivo_texto(r$detalle[1]), type = "warning", duration = 6)
        } else aviso(r$motivo)
        return()
      }
      pendiente(NULL); removeModal()
      showNotification(tr("tablas.ajustes.multifirma.intervencion.staff.aviso.subida"), type = "message", duration = 6)
      refrescar()
    }, ignoreInit = TRUE)

    invisible(NULL)
  })
}
