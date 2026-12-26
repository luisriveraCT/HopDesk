# =============================================================================
# R/settings/settings_cuentas.R
# Cuentas de Empresa UI helpers and settings_cuentas_observer().
# =============================================================================
# (Originally part of R/settings_module.R; split in Stage 7.1 for session efficiency.)

# =============================================================================
# Cuentas de Empresa
# =============================================================================
# The account write, shared by the save button and a signed multifirma
# proposal: the row with that id is replaced (or added), and the PPL default
# of its siblings (same company and currency) is cleared on S3's current
# accounts. Other sessions hear of it (sync bus) once it is saved.
modificar_cuenta_guardar <- function(new_row, client_id, evento = NULL) {
  id <- new_row$id[1]
  r <- modificar_tabla_completa(S3_KEYS$ctas_cuentas, client_id, .schema_ctas_cuentas, function(ctas) {
    if (isTRUE(new_row$is_ppl_default[1])) {
      otra <- is.na(ctas$id) | ctas$id != id
      mask <- !is.na(ctas$Empresa) & ctas$Empresa == new_row$Empresa[1] &
              !is.na(ctas$Moneda)  & toupper(ctas$Moneda) == toupper(new_row$Moneda[1]) & otra
      ctas$is_ppl_default[mask] <- FALSE
    }
    iniciales_vigentes(dplyr::bind_rows(ctas[is.na(ctas$id) | ctas$id != id, , drop = FALSE], new_row),
                       "ctas_cuentas", client_id)
  }, evento = evento)
  bump_sync_version("ctas_cuentas", client_id = client_id)
  r
}

# S3's accounts right now (no cache): a failed read stops; no file = none.
.cuentas_leer_frescas <- function(client_id)
  .hd_admin_completar(.s3_leer_para_escribir(S3_KEYS$ctas_cuentas, client_id), .schema_ctas_cuentas)

# What multifirma protects in an account: a new one, a reactivated one, or
# another bank, account number or CLABE. Pure.
cuenta_requiere_firmas <- function(ctas, new_row) {
  i <- match(new_row$id[1], ctas$id)
  if (is.na(i)) return(TRUE)
  if (!isTRUE(ctas$activa[i])) return(TRUE)
  norm <- function(x) { x <- trimws(as.character(x)); ifelse(is.na(x), "", x) }
  campos <- c("banco_id", "cuenta", "clabe_interbancaria")
  any(vapply(campos, function(k) !identical(norm(ctas[[k]][i]), norm(new_row[[k]][1])), logical(1)))
}

# The proposal's change back to an account row (it was stored as JSON),
# column by column as the schema types them; it is saved active.
.cuenta_fila_de_cambio <- function(cambio) {
  f <- cambio$fila; s <- .schema_ctas_cuentas()
  fila <- lapply(stats::setNames(names(s), names(s)), function(k) {
    x <- f[[k]]
    v <- if (is.null(x) || !length(x)) NA else x[[1]]
    if (is.logical(s[[k]])) isTRUE(as.logical(v)) else if (is.numeric(s[[k]])) as.numeric(v) else as.character(v)
  })
  fila$activa <- TRUE
  tibble::as_tibble(fila)
}

# Multifirma's applier for "cuentas_bancarias". The fingerprint is the whole
# current row (or "new"): any edit made while it was being signed makes the
# proposal expire instead of being overwritten.
multifirma_aplicador_cuentas_bancarias <- function() list(
  objetivo_sha256 = function(cid, objetivo) {
    ctas <- .cuentas_leer_frescas(cid)
    i <- match(objetivo, ctas$id)
    multifirma_sha256(if (is.na(i)) list(nueva = as.character(objetivo))
                      else lapply(as.list(ctas[i, names(.schema_ctas_cuentas()), drop = FALSE]), function(x) x[[1]]))
  },
  aplicar = function(cid, cambio, evento = NULL) {
    fila <- .cuenta_fila_de_cambio(cambio)
    if (is.na(fila$id) || !nzchar(fila$id) || is.na(fila$cuenta) || !nzchar(fila$cuenta)) stop("[multifirma] cuenta incompleta", call. = FALSE)
    modificar_cuenta_guardar(fila, client_id = cid, evento = evento)
    invisible(TRUE)
  })

# The summary signers read (screen and e-mail): only the account's last 4 digits.
multifirma_resumen_cuentas_bancarias <- function(cambio, objetivo) {
  f <- .cuenta_fila_de_cambio(cambio)
  num <- gsub("\\s", "", f$cuenta %||% "")
  tr(if (isTRUE(cambio$nueva)) "tablas.ajustes.multifirma.resumen.cuenta_nueva" else "tablas.ajustes.multifirma.resumen.cuenta_cambio",
     cuenta = if (nchar(num) > 4) paste0("••••", substr(num, nchar(num) - 3, nchar(num))) else num,
     moneda = f$Moneda, empresa = f$Empresa)
}

# editar = FALSE (no can_manage_bancos): the tables still show, without the
# buttons that write; the server checks again in each save.
.cuentas_panel_ui <- function(cmap, editar = TRUE) {
  div(
    div(class = "d-flex align-items-center gap-2 mb-2",
      tags$h6(class = "fw-semibold mb-0",
        tagList(icon("building-columns"), " ", tr("tablas.ajustes.cuentas.titulo"))),
      tags$span(class = "text-muted small",
        tr("tablas.ajustes.cuentas.nota_antes"), " ",
        tags$span(class = "badge bg-primary", "PPL"),
        " ", tr("tablas.ajustes.cuentas.nota_despues"))
    ),

    div(class = "row g-3",

      # ── Banco catalog (left) ─────────────────────────────────────────────
      div(class = "col-md-4",
        div(class = "card h-100",
          div(class = "card-header d-flex align-items-center py-2",
            tags$span(class = "fw-semibold small flex-grow-1",
                      tagList(icon("university"), " ", tr("tablas.ajustes.cuentas.bancos"))),
            if (editar)
              actionButton("cta_new_banco", tagList(icon("plus"), " ", tr("tablas.ajustes.cuentas.nuevo_banco")),
                           class = "btn btn-sm btn-outline-primary py-0 px-2")
          ),
          div(class = "card-body p-0",
            hd_table_ui("bancos_cat_t", alto = "auto")
          )
        )
      ),

      # ── Accounts (right) ─────────────────────────────────────────────────
      div(class = "col-md-8",
        div(class = "card h-100",
          div(class = "card-header d-flex align-items-center gap-2 py-2",
            tags$span(class = "fw-semibold small", tagList(icon("credit-card"), " ", tr("tablas.ajustes.cuentas.cuentas"))),
            div(class = "ms-auto d-flex gap-2",
              div(style = "width:175px;",
                selectInput("cta_empresa_filter", NULL,
                  choices = c(stats::setNames("", tr("tablas.ajustes.cuentas.todas_empresas")),
                              setNames(names(cmap), unname(cmap))),
                  width = "100%")
              ),
              if (editar)
                actionButton("cta_new_cuenta", tagList(icon("plus"), " ", tr("tablas.ajustes.cuentas.nueva_cuenta")),
                             class = "btn btn-sm btn-outline-primary")
            )
          ),
          div(class = "card-body p-0",
            hd_table_ui("cuentas_t", alto = "auto")
          )
        )
      )
    ),

    tags$hr(class = "my-3"),
    uiOutput("cuentas_edit_form")
  )
}

# Rows of the bank catalog (bancos_cat, T16): id, nombre, clave.
.bancos_cat_filas <- function(bancos) {
  if (!is.data.frame(bancos) || !nrow(bancos))
    return(data.frame(id = character(), nombre = character(), clave = character(), stringsAsFactors = FALSE))
  data.frame(id = as.character(bancos$id), nombre = as.character(bancos$nombre),
             clave = as.character(bancos$clave), stringsAsFactors = FALSE)
}

# Rows of the company accounts (cuentas_empresa, T16): the active ones of
# `empresa` ("" = all), with their bank's name and "ppl" on the PPL source
# account. Selected by id, never by position.
.cuentas_empresa_filas <- function(ctas, bancos, empresa = "") {
  vacia <- data.frame(id = character(), ppl = character(), Empresa = character(), banco = character(),
                      Moneda = character(), alias = character(), cuenta = character(),
                      razon_social = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(ctas) || !nrow(ctas)) return(vacia)
  ctas <- ctas[!is.na(ctas$activa) & ctas$activa, , drop = FALSE]
  if (nzchar(empresa %||% "")) ctas <- ctas[!is.na(ctas$Empresa) & ctas$Empresa == empresa, , drop = FALSE]
  if (!nrow(ctas)) return(vacia)
  banco <- if (is.data.frame(bancos) && nrow(bancos)) bancos$nombre[match(ctas$banco_id, bancos$id)] else NA_character_
  data.frame(id = as.character(ctas$id),
             ppl = ifelse(!is.na(ctas$is_ppl_default) & ctas$is_ppl_default, "ppl", NA_character_),
             Empresa = as.character(ctas$Empresa), banco = as.character(banco),
             Moneda = as.character(ctas$Moneda), alias = as.character(ctas$alias),
             cuenta = as.character(ctas$cuenta), razon_social = as.character(ctas$razon_social),
             stringsAsFactors = FALSE)
}

# ── Cuentas observer (called once from app.R server) ──────────────────────────
settings_cuentas_observer <- function(input, output, session, shared) {

  editing_cuenta_id <- reactiveVal(NULL)
  editing_banco_id  <- reactiveVal(NULL)
  # Without can_manage_bancos the forms open read-only (no Guardar/Eliminar).
  .puede_bancos <- function() puede(tryCatch(isolate(shared$usuario()), error = function(e) NULL), "can_manage_bancos")

  # ── The two tables (T16: hd_table, rows by id) ──────────────────────────────
  # After a save or a delete the tables re-read S3: this observer runs after
  # the save handlers (lower priority), so they need no line of their own.
  refrescar <- reactiveVal(0L)
  observeEvent(list(input$banco_save, input$banco_delete, input$cuenta_save, input$cuenta_delete),
               refrescar(refrescar() + 1L), ignoreInit = TRUE, priority = -10)
  .leer_bancos <- function()
    tryCatch(load_ctas_bancos(client_id = shared$effective_client_id()), error = function(e) .schema_ctas_bancos())
  # T121: the session's catalog when it holds one, otherwise a strict read;
  # NULL = could not be read (never shown as "no accounts": the table says
  # so above it, and opening an account tells the user to retry).
  .leer_cuentas <- function() {
    v <- tryCatch(if (is.function(shared$ctas_cuentas)) shared$ctas_cuentas(), error = function(e) NULL)
    if (is.data.frame(v)) return(v)
    tryCatch(load_ctas_cuentas(client_id = shared$effective_client_id()), error = function(e) {
      message("[AJUSTES] accounts not read: ", conditionMessage(e)); NULL })
  }
  # The client's base currency (monedas fase 3, T37): a new account's, and
  # what a row without one is. Read once per form, never as a dependency.
  .moneda_base <- function()
    tryCatch(isolate(shared$moneda_base_cliente())$moneda, error = function(e) NULL) %||% MONEDA_BASE_OMISION
  # The currencies the client's accounts already use, the base first: they go
  # on top of the catalog in the form's selector. Isolated: the form is a
  # renderUI and must not redraw (losing what is typed) when accounts change.
  .monedas_cuentas <- function(base) {
    m <- isolate(.leer_cuentas())$Moneda
    monedas_en_datos(if (length(m)) ppl_moneda_cuenta(as.character(m), base) else character(), base)
  }

  t_bancos <- hd_table_server(
    "bancos_cat_t", tabla = "bancos_cat",
    datos = reactive({ refrescar(); .bancos_cat_filas(.leer_bancos()) }),
    columnas = list(
      col_texto("nombre", "tablas.ajustes.bancos.banco"),
      col_texto("clave",  "tablas.ajustes.bancos.clave", recorte = FALSE)
    ),
    acciones_fila = "editar",
    vacio = "tablas.ajustes.bancos.vacio"
  )
  cuentas_tabla <- reactive({ refrescar(); .leer_cuentas() })   # one read for the rows and the notice
  t_cuentas <- hd_table_server(
    "cuentas_t", tabla = "cuentas_empresa",
    datos = reactive({
      .cuentas_empresa_filas(cuentas_tabla(), .leer_bancos(), input$cta_empresa_filter %||% "")
    }),
    aviso = reactive(if (!is.data.frame(cuentas_tabla())) tr("comun.cuentas_no_leidas")),   # T121
    columnas = list(
      col_insignia("ppl", "tablas.ajustes.cuentas.ppl", mapa = list(
        ppl = list(texto = "tablas.ajustes.cuentas.ppl", tono = "info"))),
      col_empresa("Empresa", "tablas.ajustes.cuentas.empresa"),
      col_texto("banco",        "tablas.ajustes.cuentas.banco"),
      col_texto("Moneda",       "tablas.ajustes.cuentas.moneda", recorte = FALSE),
      col_texto("alias",        "tablas.ajustes.cuentas.alias"),
      col_texto("cuenta",       "tablas.ajustes.cuentas.cuenta", recorte = FALSE),
      col_texto("razon_social", "tablas.ajustes.cuentas.razon_social")
    ),
    acciones_fila = "editar",
    vacio = "tablas.ajustes.cuentas.vacio"
  )

  # ── + Banco ──────────────────────────────────────────────────────────────────
  observeEvent(input$cta_new_banco, {
    editing_banco_id(NULL); editing_cuenta_id(NULL)
    output$cuentas_edit_form <- renderUI({ .banco_form_ui(NULL, editar = .puede_bancos()) })
  }, ignoreInit = TRUE)

  # ── Select banco ─────────────────────────────────────────────────────────────
  # ✎ or a double click opens the bank by its id (it used to take the row's
  # position in a fresh read: with another session's change in between, it
  # opened another bank).
  observeEvent(t_bancos$accion(), {
    a <- t_bancos$accion()
    if (!a$accion %in% c("editar", "detalle")) return()
    bancos <- .leer_bancos()
    row <- bancos[!is.na(bancos$id) & bancos$id == a$ids[1], , drop = FALSE]
    if (!nrow(row)) return()
    editing_banco_id(row$id[1]); editing_cuenta_id(NULL)
    output$cuentas_edit_form <- renderUI({ .banco_form_ui(row[1, ], editar = .puede_bancos()) })
  })

  # ── Save banco ────────────────────────────────────────────────────────────────
  observeEvent(input$banco_save, {
    if (!puede_o_avisa(shared, "can_manage_bancos")) return()
    eid    <- editing_banco_id()
    nombre <- trimws(input$banco_nombre %||% "")
    clave  <- trimws(input$banco_clave  %||% "")
    if (!nzchar(nombre)) {
      showNotification(tr("tablas.ajustes.bancos.falta_nombre"), type = "warning"); return()
    }
    new_row <- tibble::tibble(
      id = if (is.null(eid)) uuid::UUIDgenerate() else eid,
      nombre = nombre, clave = clave
    )
    # On S3's current catalog (CM12); a failed read or save is said and
    # nothing else changes.
    guardado <- tryCatch({
      modificar_ctas_bancos(function(bancos) {
        if (is.null(eid)) dplyr::bind_rows(bancos, new_row)
        else dplyr::rows_update(bancos, new_row, by = "id", unmatched = "ignore")
      }, client_id = shared$effective_client_id()); TRUE
    }, error = function(e) { message("[CTAS] banco save failed: ", e$message); FALSE })
    if (!guardado) { showNotification(tr("comun.error_guardar"), type = "error"); return() }
    editing_banco_id(NULL)
    output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
    showNotification(tr(if (is.null(eid)) "tablas.ajustes.bancos.agregado" else "tablas.ajustes.bancos.actualizado"),
                     type = "message", duration = 2)
    log_action(
      user        = tryCatch(shared$current_user(), error = function(e) "system"),
      module      = "settings_cuentas",
      action      = if (is.null(eid)) "agregar_banco" else "editar_banco",
      description = paste0(if (is.null(eid)) "Banco agregado: " else "Banco editado: ", nombre),
      target_id   = new_row$id,
      metadata    = list(nombre = nombre, clave = clave),
      client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
      viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
    )
  }, ignoreInit = TRUE)

  # ── Delete banco ──────────────────────────────────────────────────────────────
  observeEvent(input$banco_delete, {
    if (!puede_o_avisa(shared, "can_manage_bancos")) return()
    eid <- editing_banco_id(); if (is.null(eid)) return()
    bancos  <- tryCatch(load_ctas_bancos(client_id = shared$effective_client_id()), error = function(e) .schema_ctas_bancos())
    deleted_nombre <- { m <- bancos$nombre[bancos$id == eid]; if (length(m)) m[1] else eid }
    # Removes only this bank, on S3's current catalog (CM12); deleting the
    # last one empties it on purpose. A bank some account uses is refused
    # (CM17) and the accounts are listed, copyable, so they can be changed.
    res <- tryCatch(borrar_banco_si_libre(eid, client_id = shared$effective_client_id()),
                    error = function(e) { message("[CTAS] banco delete failed: ", e$message); NULL })
    if (is.null(res)) { showNotification(tr("comun.error_guardar"), type = "error"); return() }
    if (!res$borrado) {
      filas <- .banco_en_uso_filas(res$en_uso, shared$company_map())
      showModal(.banco_en_uso_modal(deleted_nombre, filas)); return()
    }
    editing_banco_id(NULL)
    output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
    showNotification(tr("tablas.ajustes.bancos.eliminado"), type = "message", duration = 2)
    log_action(
      user        = tryCatch(shared$current_user(), error = function(e) "system"),
      module      = "settings_cuentas",
      action      = "eliminar_banco",
      description = paste0("Banco eliminado: ", deleted_nombre),
      target_id   = eid,
      client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
      viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
    )
  }, ignoreInit = TRUE)

  # ── + Cuenta ──────────────────────────────────────────────────────────────────
  observeEvent(input$cta_new_cuenta, {
    # The bank open in the form (by id) is the new account's bank, as the
    # selected bank row used to be.
    pre_b  <- editing_banco_id()
    editing_cuenta_id(NULL); editing_banco_id(NULL)
    bancos <- .leer_bancos()
    if (!is.null(pre_b) && !pre_b %in% bancos$id) pre_b <- NULL
    pre_e  <- isolate(input$cta_empresa_filter %||% "")
    output$cuentas_edit_form <- renderUI({
      base <- .moneda_base()
      .cuenta_form_ui(NULL, bancos, pre_b, pre_e, cmap = shared$company_map(), editar = .puede_bancos(),
                      base = base, primero = .monedas_cuentas(base))
    })
  }, ignoreInit = TRUE)

  # ── Select cuenta ─────────────────────────────────────────────────────────────
  # ✎ or a double click opens the account by its id. It used to take the row's
  # position in a list re-read and re-filtered: a change in between opened
  # another account -- the one whose number goes into the PPL file as source.
  observeEvent(t_cuentas$accion(), {
    a <- t_cuentas$accion()
    if (!a$accion %in% c("editar", "detalle")) return()
    ctas <- .leer_cuentas()
    if (!is.data.frame(ctas)) { showNotification(tr("comun.cuentas_no_leidas"), type = "error", duration = 8); return() }
    row  <- ctas[!is.na(ctas$id) & ctas$id == a$ids[1], , drop = FALSE]
    if (!nrow(row)) return()
    row <- row[1, ]
    ef  <- isolate(input$cta_empresa_filter %||% "")
    editing_cuenta_id(row$id); editing_banco_id(NULL)
    output$cuentas_edit_form <- renderUI({
      base <- .moneda_base()
      .cuenta_form_ui(row, .leer_bancos(), row$banco_id, ef, cmap = shared$company_map(), editar = .puede_bancos(),
                      base = base, primero = .monedas_cuentas(base))
    })
  })

  # ── Save cuenta ───────────────────────────────────────────────────────────────
  observeEvent(input$cuenta_save, {
    if (!puede_o_avisa(shared, "can_manage_bancos")) return()
    if (!credencial_fresca(session, "cuenta_bancaria", "cuenta_save")) return()   # 12 h: fingerprint again (R/sesion_pase.R)
    shinyjs::disable("cuenta_save")
    on.exit(shinyjs::enable("cuenta_save"), add = TRUE)

    eid         <- editing_cuenta_id()
    empresa_val <- input$cta_empresa %||% ""
    cuenta_val  <- trimws(input$cta_cuenta %||% "")
    moneda_val  <- input$cta_moneda  %||% .moneda_base()

    if (!nzchar(empresa_val)) {
      showNotification(tr("tablas.ajustes.cuentas.falta_empresa"), type = "warning"); return()
    }
    if (!nzchar(cuenta_val)) {
      showNotification(tr("tablas.ajustes.cuentas.falta_cuenta"), type = "warning"); return()
    }
    # T66: checked here, the field no longer stops anything. A negative is
    # accepted (an overdraft, a credit line); empty or a text (NA) is not --
    # it used to become 0 silently. A form without the field keeps 0.
    rev_saldo <- hd_numero_revisar(if (is.null(input$cta_saldo_inicial)) 0 else input$cta_saldo_inicial,
                                   tr("tablas.ajustes.cuentas.saldo_inicial"))
    if (!rev_saldo$ok) {
      showNotification(rev_saldo$aviso, type = "warning"); return()
    }

    is_default <- isTRUE(input$cta_is_ppl_default)

    new_row <- tibble::tibble(
      id                  = if (is.null(eid)) uuid::UUIDgenerate() else eid,
      banco_id            = input$cta_banco_id %||% NA_character_,
      Empresa             = empresa_val,
      razon_social        = trimws(input$cta_razon_social %||% ""),
      rfc                 = trimws(input$cta_rfc          %||% ""),
      Moneda              = toupper(moneda_val),
      alias               = trimws(substr(input$cta_alias %||% "", 1, 15)),
      cuenta              = cuenta_val,
      clabe_interbancaria = trimws(input$cta_clabe        %||% ""),
      is_ppl_default      = is_default,
      saldo_inicial       = rev_saldo$valor,
      activa              = TRUE
    )

    # Multifirma: a new account, another bank/account/CLABE, or reactivating
    # one waits for the signatures when the client protects it. The rest of
    # the edits (alias, balance, PPL default) are written as always.
    cid <- shared$effective_client_id()
    if (!identical(multifirma_estado_accion(cid, "cuentas_bancarias"), "libre")) {
      previas <- tryCatch(.cuentas_leer_frescas(cid), error = function(e) NULL)
      # The hook says what it found (a failed read included) and decides.
      if (is.null(previas) || cuenta_requiere_firmas(previas, new_row)) {
        g <- multifirma_gancho(shared, "cuentas_bancarias", new_row$id,
                               list(nueva = is.null(eid), fila = as.list(new_row)))
        if (identical(g, "propuesta")) {
          editing_cuenta_id(NULL)
          output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
        }
        if (!identical(g, "libre")) return()
      }
    }

    # On S3's current accounts, never the session's copy (CM12). A failure is
    # said. Its log row (the log_action that came after, same words and
    # metadata) rides with the save: written only if it saved.
    ev_cuenta <- list(accion = if (is.null(eid)) "agregar_cuenta" else "editar_cuenta", modulo = "settings_cuentas",
                      usuario = tryCatch(shared$current_user(), error = function(e) "system"),
                      home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                      descripcion = tr(if (is.null(eid)) "tablas.ajustes.cuentas.log.agregada" else "tablas.ajustes.cuentas.log.editada",
                                       empresa = empresa_val, cuenta = cuenta_val, idioma = "es"),
                      target_id = new_row$id,
                      metadata = list(empresa = empresa_val, moneda = moneda_val, cuenta = cuenta_val))
    updated <- tryCatch(modificar_cuenta_guardar(new_row, client_id = cid, evento = ev_cuenta),
      error = function(e) { message("[CTAS] cuenta save failed: ", e$message); NULL })
    if (is.null(updated)) { showNotification(tr("comun.error_guardar"), type = "error"); return() }
    if (!is.null(shared$ctas_cuentas)) shared$ctas_cuentas(updated)

    editing_cuenta_id(NULL)
    output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
    showNotification(
      tr(if (is.null(eid)) "tablas.ajustes.cuentas.agregada" else "tablas.ajustes.cuentas.actualizada"),
      type = "message", duration = 2)
  }, ignoreInit = TRUE)

  # ── Delete cuenta ─────────────────────────────────────────────────────────────
  observeEvent(input$cuenta_delete, {
    if (!puede_o_avisa(shared, "can_manage_bancos")) return()
    if (!credencial_fresca(session, "cuenta_bancaria", "cuenta_delete")) return()
    eid <- editing_cuenta_id(); if (is.null(eid)) return()
    # Deactivates only this account, on S3's current accounts (CM12).
    updated <- tryCatch(
      modificar_ctas_cuentas(function(ctas) { ctas$activa[!is.na(ctas$id) & ctas$id == eid] <- FALSE; ctas },
                             client_id = shared$effective_client_id()),
      error = function(e) { message("[CTAS] cuenta deactivate failed: ", e$message); NULL })
    if (is.null(updated)) { showNotification(tr("comun.error_guardar"), type = "error"); return() }
    deleted_row <- updated[!is.na(updated$id) & updated$id == eid, , drop = FALSE]
    bump_sync_version("ctas_cuentas", client_id = shared$effective_client_id())
    if (!is.null(shared$ctas_cuentas)) shared$ctas_cuentas(updated)
    editing_cuenta_id(NULL)
    output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
    showNotification(tr("tablas.ajustes.cuentas.desactivada"), type = "message", duration = 2)
    log_action(
      user        = tryCatch(shared$current_user(), error = function(e) "system"),
      module      = "settings_cuentas",
      action      = "desactivar_cuenta",
      description = paste0("Cuenta desactivada: ",
                           if (nrow(deleted_row)) paste0(deleted_row$Empresa[1], " — ", deleted_row$cuenta[1]) else eid),
      target_id   = eid,
      client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
      viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
    )
  }, ignoreInit = TRUE)

  # ── Cancel ────────────────────────────────────────────────────────────────────
  observeEvent(input$cta_cancel, {
    editing_cuenta_id(NULL); editing_banco_id(NULL)
    output$cuentas_edit_form <- renderUI({ .cuentas_form_empty() })
  }, ignoreInit = TRUE)
}

# ── Empty placeholder ─────────────────────────────────────────────────────────
.cuentas_form_empty <- function() {
  div(class = "text-muted small fst-italic",
    icon("hand-pointer"),
    " ", tr("tablas.ajustes.cuentas.form_vacio"))
}

# The bank catalog for the picker: its first and last labels ("write it by
# hand", "Other") in the user's language; the banks' own names are names.
.bancos_mx_opciones <- function() {
  b <- .BANCOS_MX_CHOICES
  names(b)[b == ""] <- tr("tablas.ajustes.cuentas.banco.escribir_manual")
  names(b)[length(b)] <- tr("tablas.ajustes.cuentas.banco.otro")   # its last entry is Other
  b
}

# ── Bank form ─────────────────────────────────────────────────────────────────
.banco_form_ui <- function(row = NULL, editar = TRUE) {
  is_new  <- is.null(row)
  nom_val <- if (!is_new) row$nombre %||% "" else ""
  cla_val <- if (!is_new) row$clave  %||% "" else ""

  div(class = "catalogo-form border rounded p-3 bg-light",
    tags$h6(class = "fw-semibold mb-3",
      if (is_new) tagList(icon("plus"), " ", tr("tablas.ajustes.cuentas.banco.agregar"))
      else        tagList(icon("pencil"), " ", tr("tablas.ajustes.cuentas.banco.editar"))),

    div(class = "row g-2",
      div(class = "col-12 mb-1",
        tags$label(tr("tablas.ajustes.cuentas.banco.seleccion_rapida"), class = "form-label small text-muted mb-1"),
        selectInput("banco_picker", NULL,
                    choices = .bancos_mx_opciones(), selected = "", width = "270px")
      ),
      div(class = "col-md-7",
        tags$label(tr("tablas.ajustes.cuentas.banco.nombre"), class = "form-label small fw-semibold mb-1"),
        textInput("banco_nombre", NULL, value = nom_val, width = "100%",
                  placeholder = tr("tablas.ajustes.cuentas.banco.nombre_ejemplo"))
      ),
      div(class = "col-md-3",
        tags$label(tr("tablas.ajustes.cuentas.banco.clave"), class = "form-label small fw-semibold mb-1"),
        textInput("banco_clave", NULL, value = cla_val, width = "100%",
                  placeholder = "030")
      )
    ),

    # Autofill: picker value is "Nombre|clave"; JS splits and fills the two inputs
    tags$script(HTML("
      $(document).on('change', '#banco_picker', function() {
        var parts = $(this).val().split('|');
        if (parts.length === 2 && parts[0] !== '' && parts[0] !== 'Otro') {
          $('#banco_nombre').val(parts[0]);
          $('#banco_clave' ).val(parts[1]);
          Shiny.setInputValue('banco_nombre', parts[0], {priority:'event'});
          Shiny.setInputValue('banco_clave',  parts[1], {priority:'event'});
        }
      });
    ")),

    div(class = "d-flex gap-2 mt-3",
      if (editar)
        actionButton("banco_save",
          tagList(icon("floppy-disk"), " ", if (is_new) tr("tablas.ajustes.cuentas.banco.agregar") else tr("comun.guardar")),
          class = "btn btn-primary btn-sm"),
      if (editar && !is_new)
        actionButton("banco_delete", tagList(icon("trash"), " ", tr("tablas.ajustes.cuentas.banco.eliminar")),
                     class = "btn btn-outline-danger btn-sm") else NULL,
      actionButton("cta_cancel", tr("comun.cancelar"), class = "btn btn-outline-secondary btn-sm")
    )
  )
}

# ── Bank in use (CM17) ────────────────────────────────────────────────────────
# Shown only by the banco_delete observer, after its can_manage_bancos check.
# "Copiar" copies the tab-separated list; if the browser refuses, the text
# shows selected so it can be copied by hand.
.banco_en_uso_modal <- function(banco, filas) {
  modalDialog(
    title = tr("comun.banco_en_uso.titulo", banco = banco),
    tags$p(tr_n("comun.banco_en_uso.explica", nrow(filas))),
    tags$ul(class = "small mb-2", lapply(seq_len(nrow(filas)), function(i)
      tags$li(tr("comun.banco_en_uso.linea", empresa = filas$empresa[i], moneda = filas$moneda[i],
                 cuenta = filas$cuenta[i], activa = filas$activa[i])))),
    tags$textarea(id = "banco_en_uso_texto", readonly = NA, rows = min(nrow(filas) + 1L, 8L),
                  class = "form-control form-control-sm font-monospace d-none",
                  .banco_en_uso_texto(filas)),
    footer = tagList(
      tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
        onclick = paste0(
          "var b=this,t=document.getElementById('banco_en_uso_texto');",
          "function bien(){b.textContent=hdT('comun.copiado');}",
          "function mal(){t.classList.remove('d-none');t.select();}",
          "try{navigator.clipboard.writeText(t.value).then(bien,mal);}catch(e){mal();}"),
        icon("copy"), " ", tr("comun.copiar")),
      modalButton(tr("comun.cerrar"))
    ),
    easyClose = TRUE
  )
}

# ── Account form ──────────────────────────────────────────────────────────────
.cuenta_form_ui <- function(row = NULL, bancos = NULL, pre_banco_id = NULL,
                             pre_empresa = "", cmap, editar = TRUE,
                             base = MONEDA_BASE_OMISION, primero = character(),
                             idioma = hd_idioma()) {
  is_new <- is.null(row)

  banco_choices <- if (!is.null(bancos) && nrow(bancos)) {
    setNames(bancos$id, bancos$nombre)
  } else { c("(agrega un banco primero)" = "") }

  sel_banco   <- if (!is_new) row$banco_id %||% "" else pre_banco_id %||% ""
  emp_val     <- if (!is_new) row$Empresa  %||% "" else pre_empresa
  razon_val   <- if (!is_new) row$razon_social %||% "" else ""
  rfc_val     <- if (!is_new) row$rfc  %||% "" else ""
  # An old row may say "Pesos"/"Dólares": ppl_moneda_cuenta() reads it as the
  # code (it used to fall to the selector's first option, MXN, even for
  # "Dólares"). Nothing, or something outside the catalog, is the base.
  moneda_val  <- if (!is_new) ppl_moneda_cuenta(as.character(row$Moneda %||% NA_character_), base) else base
  alias_val   <- if (!is_new) row$alias    %||% "" else ""
  cuenta_val  <- if (!is_new) row$cuenta   %||% "" else ""
  clabe_val   <- if (!is_new) row$clabe_interbancaria %||% "" else ""
  default_val <- if (!is_new) isTRUE(row$is_ppl_default) else TRUE  # default TRUE for convenience

  razon_ph <- if (nzchar(emp_val) && emp_val %in% names(cmap))
    unname(cmap[emp_val]) else tr("tablas.ajustes.cuentas.razon_social_ejemplo")

  div(class = "catalogo-form border rounded p-3 bg-light",
    tags$h6(class = "fw-semibold mb-3",
      if (is_new) tagList(icon("plus"), " ", tr("tablas.ajustes.cuentas.form.nueva"))
      else        tagList(icon("pencil"), " ", tr("tablas.ajustes.cuentas.form.editar"))),

    div(class = "row g-2",

      # Row 1: Empresa + Banco + Moneda + PPL checkbox
      div(class = "col-md-3",
        tags$label(tr("tablas.ajustes.cuentas.empresa"), class = "form-label small fw-semibold mb-1"),
        selectInput("cta_empresa", NULL,
          choices  = c(stats::setNames("", tr("tablas.ajustes.cuentas.form.seleccionar")),
                       setNames(names(cmap), unname(cmap))),
          selected = emp_val, width = "100%")
      ),
      div(class = "col-md-3",
        tags$label(tr("tablas.ajustes.cuentas.banco"), class = "form-label small fw-semibold mb-1"),
        selectInput("cta_banco_id", NULL,
                    choices = banco_choices, selected = sel_banco, width = "100%")
      ),
      # The whole catalog (Luis, T37), the base and the accounts' currencies
      # on top; "USD — Dólar estadounidense" needs the wider column.
      div(class = "col-md-3",
        tags$label(tr("tablas.ajustes.cuentas.moneda"), class = "form-label small fw-semibold mb-1"),
        selectInput("cta_moneda", NULL,
                    choices = monedas_opciones(primero = c(base, primero), idioma = idioma),
                    selected = moneda_val, width = "100%")
      ),
      div(class = "col-md-3 d-flex align-items-end pb-1",
        div(class = "form-check",
          tags$input(
            type  = "checkbox", class = "form-check-input",
            id    = "cta_is_ppl_default",
            # An attribute, not a child: list(checked = "checked") as an
            # unnamed argument rendered the word "checked" next to an always
            # empty box, so saving any edit cleared the account's PPL flag.
            checked = if (default_val) "checked" else NULL
          ),
          tags$label(class = "form-check-label small fw-semibold",
                     `for` = "cta_is_ppl_default",
            tagList(tags$span(class = "badge bg-primary me-1", "PPL"),
                    tr("tablas.ajustes.cuentas.form.usar_origen"))
          )
        )
      ),

      # Row 2: Cuenta origen + CLABE interbancaria + Alias
      div(class = "col-md-4",
        # No digit count: it isn't known for every bank and it may change.
        tags$label(tr("tablas.ajustes.cuentas.cuenta"), class = "form-label small fw-semibold mb-1"),
        textInput("cta_cuenta", NULL, value = cuenta_val, width = "100%",
                  placeholder = tr("tablas.ajustes.cuentas.form.numero_cuenta"))
      ),
      div(class = "col-md-5",
        tags$label(
          tagList(tr("tablas.ajustes.cuentas.form.clabe"),
            tags$span(class = "text-muted fw-normal", " ", tr("tablas.ajustes.cuentas.form.clabe_digitos"))),
          class = "form-label small fw-semibold mb-1"),
        textInput("cta_clabe", NULL, value = clabe_val, width = "100%",
                  placeholder = "030310012345678901")
      ),
      div(class = "col-md-3",
        tags$label(tr("tablas.ajustes.cuentas.form.alias"), class = "form-label small fw-semibold mb-1"),
        textInput("cta_alias", NULL, value = alias_val, width = "100%",
                  placeholder = "EMP-MXN")
      ),

      # Row 3: Saldo inicial + Razón social + RFC
      div(class = "col-md-3",
        tags$label(
          tagList(tr("tablas.ajustes.cuentas.saldo_inicial"),
            tags$span(class = "text-muted fw-normal", " ", tr("tablas.ajustes.cuentas.form.saldo_apertura"))),
          class = "form-label small fw-semibold mb-1"),
        hd_numero_input("cta_saldo_inicial", NULL, formato = "monto",
                        value = if (!is_new) (row$saldo_inicial %||% 0) else 0,
                        step = 1000, width = "100%")   # no min: a negative is an overdraft (T66_E2_min0)
      ),
      div(class = "col-md-6",
        tags$label(tr("tablas.ajustes.cuentas.form.razon_social"), class = "form-label small fw-semibold mb-1"),
        textInput("cta_razon_social", NULL, value = razon_val, width = "100%",
                  placeholder = razon_ph)
      ),
      div(class = "col-md-3",
        tags$label("RFC", class = "form-label small fw-semibold mb-1"),
        textInput("cta_rfc", NULL, value = rfc_val, width = "100%",
                  placeholder = "EMP850101HX1")
      )
    ),

    div(class = "small text-muted mt-2 border-top pt-2",
      icon("circle-info"),
      " ", tr("tablas.ajustes.cuentas.form.ayuda_antes"), " ", tags$strong(tr("tablas.ajustes.cuentas.cuenta")), " ", tr("tablas.ajustes.cuentas.form.ayuda_despues")
    ),

    div(class = "d-flex gap-2 mt-3",
      if (editar)
        actionButton("cuenta_save",
          tagList(icon("floppy-disk"), " ", if (is_new) tr("tablas.ajustes.cuentas.form.agregar") else tr("tablas.ajustes.cuentas.form.guardar")),
          class = "btn btn-primary btn-sm"),
      if (editar && !is_new)
        actionButton("cuenta_delete", tagList(icon("trash"), " ", tr("tablas.ajustes.cuentas.form.desactivar")),
                     class = "btn btn-outline-danger btn-sm") else NULL,
      actionButton("cta_cancel", tr("comun.cancelar"), class = "btn btn-outline-secondary btn-sm")
    )
  )
}


