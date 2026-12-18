# =============================================================================
# R/settings/settings_companies.R
# Socios Comerciales UI helpers and settings_companies_observer().
# =============================================================================
# (Originally part of R/settings_module.R; split in Stage 7.1 for session efficiency.)

# ── Policy audit-log detail helper ───────────────────────────────────────────
# Resolves the comma-separated policy_id lists in compute_policy_moves()'s
# `policy_ids` column (R/policy_engine.R) down to the unique set of policy
# names that actually drove this apply, for the Actividad detail popup and PDF
# export ("if it was a policy I need to know which one, in a basic way" —
# Mouse, 2026-08-26 Actividad audit spec). Never errors -- an empty/NULL
# catalog or moves frame returns an empty vector rather than blocking the
# apply's own log_action call.
.policy_names_from_moves <- function(moves, catalog) {
  ids <- if (!is.null(moves) && "policy_ids" %in% names(moves)) {
    # as.character() first -- an all-NA policy_ids column defaults to logical
    # type (e.g. a synthetic/edge data frame that never assigned a policy),
    # and strsplit() throws "non-character argument" on a logical vector
    # rather than coercing it like most other string functions here do.
    pids <- as.character(moves$policy_ids)
    unique(unlist(strsplit(pids[!is.na(pids)], ",", fixed = TRUE)))
  } else character(0)
  ids <- trimws(ids[nzchar(trimws(ids %||% ""))])
  if (!length(ids)) return(list(ids = character(0), names = character(0)))
  nm <- if (!is.null(catalog) && is.data.frame(catalog) && nrow(catalog) &&
            all(c("id", "name") %in% names(catalog)))
    catalog$name[match(ids, catalog$id)]
  else rep(NA_character_, length(ids))
  list(ids = ids, names = unname(ifelse(is.na(nm), ids, nm)))
}

# =============================================================================
# SOCIOS COMERCIALES (COMPANIES) — UI helpers
# =============================================================================

# Document key of a policy move. Includes ledger so an AR and an AP document
# with the same number are distinct.
.policy_move_doc <- function(d) paste(d$ledger, d$Empresa, d$Moneda, d$Documento, sep = "·")

# Invoice key of a policy move: the document plus its posting date
# (fecha_factura), because the ERP reuses a DocNum in another year (T52).
# A row without the date (written before T52) has "" there.
.policy_move_llave <- function(d) {
  f <- if ("fecha_factura" %in% names(d)) format(as.Date(d$fecha_factura)) else rep(NA_character_, nrow(d))
  paste(.policy_move_doc(d), ifelse(is.na(f), "", f), sep = "·")
}

# A row of fresco without the posting date (written before T52).
.policy_moves_sin_fecha <- function(d)
  if ("fecha_factura" %in% names(d)) is.na(d$fecha_factura) else rep(TRUE, nrow(d))

# Whether each row of `nuevos` is a document that is one invoice: a single
# posting date among `facturas` (the snapshot's open invoices,
# politica_facturas(); by default `nuevos` itself). The same rule as the
# join's (.politica_doc_unica(), R/data_pipeline.R).
.policy_moves_doc_unica <- function(nuevos, facturas = NULL) {
  if (!is.data.frame(facturas) || !nrow(facturas)) facturas <- nuevos
  k  <- .policy_move_doc(facturas)
  ff <- if ("fecha_factura" %in% names(facturas)) as.Date(facturas$fecha_factura) else as.Date(rep(NA_character_, nrow(facturas)))
  unica <- .politica_doc_unica(k, ff)
  kn <- .policy_move_doc(nuevos)
  r  <- unica[match(kn, k)]
  is.na(r) | r
}

# Which rows of `nuevos` already have their policy row in `fresco`: their own
# (same document and posting date), or one written before T52 without the
# date on the same document while that document is one invoice (those are
# never recomputed in bulk).
.policy_moves_cubiertos <- function(fresco, nuevos, facturas = NULL) {
  if (!is.data.frame(fresco) || !nrow(fresco)) return(rep(FALSE, nrow(nuevos)))
  sin_fecha <- .policy_moves_sin_fecha(fresco)
  .policy_move_llave(nuevos) %in% .policy_move_llave(fresco) |
    (.policy_move_doc(nuevos) %in% .policy_move_doc(fresco[sin_fecha, , drop = FALSE]) &
       .policy_moves_doc_unica(nuevos, facturas))
}

# `fresco` plus the rows of `nuevos` whose invoice it does not have yet.
# Never rewrites an existing row. The only row it removes is an undated one
# (before T52) of a document that now gets its dated rows: one row per
# invoice, the old one replaced rather than left beside them. Pure: no I/O.
.policy_moves_sumar <- function(fresco, nuevos, facturas = NULL) {
  faltan <- .policy_moves_faltan(fresco, nuevos, facturas)
  if (!nrow(faltan)) return(fresco)
  con_fecha <- !.policy_moves_sin_fecha(faltan)
  if (is.data.frame(fresco) && nrow(fresco) && any(con_fecha)) {
    reemplazada <- .policy_moves_sin_fecha(fresco) &
      .policy_move_doc(fresco) %in% .policy_move_doc(faltan[con_fecha, , drop = FALSE])
    fresco <- fresco[!reemplazada, , drop = FALSE]
  }
  dplyr::bind_rows(fresco, faltan)
}

# The rows of `nuevos` that .policy_moves_sumar() adds: not yet covered, one
# per invoice.
.policy_moves_faltan <- function(fresco, nuevos, facturas = NULL) {
  faltan <- nuevos[!.policy_moves_cubiertos(fresco, nuevos, facturas), , drop = FALSE]
  faltan[!duplicated(.policy_move_llave(faltan)), , drop = FALSE]
}

# The policy rows Aplicar políticas computes for `pp` (interco already out):
# AP and AR, each with its ledger. `al_fallar(ledger, mensaje)` runs when a
# ledger's computation fails, which then counts as no rows.
.politica_nuevos <- function(sap, pp, catalog, ov, user, al_fallar = function(ledger, mensaje) NULL) {
  una <- function(df, ledger) {
    if (is.null(df) || !nrow(df)) return(NULL)
    tryCatch(compute_policy_moves(df, pp, catalog, overrides_df = ov, ledger = ledger, applied_by = user),
             error = function(e) { al_fallar(ledger, conditionMessage(e)); NULL })
  }
  dplyr::bind_rows(una(sap$AP, "AP"), una(sap$AR, "AR"))
}

# The rows of `nuevos` that a scope writes (T54): what the Apply modal counts
# and what the save adds are the same selection, so the notice can never say
# another number. A document is ledger·Empresa·Moneda·Documento
# (.policy_move_doc()): an AR and an AP with the same number are two.
#   new          not covered yet in `existentes` (.policy_moves_faltan())
#   skip_manual  without a date moved by hand in `manual` (moves.rds)
#   all          every one
.politica_a_escribir <- function(scope, nuevos, existentes = NULL, manual = NULL, facturas = NULL) {
  if (is.null(nuevos) || !nrow(nuevos)) return(nuevos)
  switch(scope,
    new         = .policy_moves_faltan(existentes, nuevos, facturas),
    skip_manual = nuevos[!.factura_movida(nuevos, manual, facturas), , drop = FALSE],
    nuevos)
}

.companies_panel_ui <- function() {
  div(
    div(class = "d-flex align-items-center gap-2 mb-2",
      tags$h6(class = "fw-semibold mb-0",
              tagList(icon("handshake"), " ", tr("tablas.ajustes.socios.titulo"))),
      uiOutput("cmp_apply_btn_ui", class = "ms-auto d-flex align-items-center gap-2")
    ),

    div(class = "mb-2",
      tags$label(class = "form-label small fw-semibold mb-1",
                 tr("tablas.ajustes.socios.socio")),
      selectizeInput("cmp_partner_sel", NULL, choices = character(0),
        width = "100%",
        options = list(
          placeholder = tr("tablas.ajustes.socios.buscar_socio"),
          maxOptions  = 300
        )
      )
    ),

    # Configured partners summary (visible when no partner is selected)
    div(id = "cmp_list_section",
      uiOutput("cmp_assigned_list_ui")
    ),

    shinyjs::hidden(
      div(id = "cmp_editor_section",
        tags$hr(class = "my-2"),
        div(class = "d-flex align-items-center mb-2",
          div(
            tags$span(class = "small fw-semibold", tr("tablas.ajustes.socios.pila")),
            uiOutput("cmp_editor_title_ui", inline = TRUE)
          ),
          div(class = "ms-auto",
            actionButton("cmp_btn_clear_partner",
              tagList(icon("xmark"), " ", tr("tablas.ajustes.socios.limpiar")),
              class = "btn btn-sm btn-outline-secondary py-0 px-2")
          )
        ),

        uiOutput("cmp_stack_ui"),

        div(class = "d-flex align-items-center gap-2 mt-2 mb-3",
          div(class = "flex-grow-1",
            selectizeInput("cmp_add_sel", NULL, choices = character(0),
              width = "100%",
              options = list(placeholder = tr("tablas.ajustes.socios.buscar_politica"), maxOptions = 100))
          ),
          actionButton("cmp_btn_add",
            tagList(icon("plus"), " ", tr("tablas.ajustes.socios.agregar")),
            class = "btn btn-sm btn-outline-primary")
        ),

        tags$hr(class = "my-2"),
        div(class = "row g-2 mb-3",
          div(class = "col-md-6",
            tags$label(class = "form-label small fw-semibold mb-1",
                       tr("tablas.ajustes.socios.aplicar_a")),
            radioButtons("cmp_ledger", NULL, inline = TRUE,
              choices = stats::setNames(c("AP", "AR", ""), c(tr("tablas.ajustes.socios.pagar"), tr("tablas.ajustes.socios.cobrar"), tr("tablas.ajustes.socios.ambas"))),
              selected = "AP"
            )
          ),
          div(class = "col-md-6",
            tags$label(class = "form-label small fw-semibold mb-1 d-block",
                       tr("tablas.ajustes.socios.es_ic")),
            uiOutput("cmp_interco_toggle_ui")
          )
        ),

        actionButton("cmp_btn_save",
          tagList(icon("floppy-disk"), " ", tr("tablas.ajustes.socios.guardar")),
          class = "btn btn-outline-secondary btn-sm")
      )
    )
  )
}

.cmp_stack_row <- function(idx, pol_name, pol_type, total) {
  div(class = "d-flex align-items-center gap-2 py-1 border-bottom",
    tags$span(class = "text-muted small", sprintf("%d.", idx)),
    .policy_type_badge(pol_type),
    tags$span(class = "flex-grow-1 small", pol_name),
    tags$button(
      class    = "btn btn-sm btn-outline-secondary py-0 px-1",
      disabled = if (idx == 1L) NA else NULL,
      onclick  = sprintf(
        "Shiny.setInputValue('cmp_action',{action:'up',idx:%d,nonce:Math.random()},{priority:'event'})",
        idx),
      icon("chevron-up")
    ),
    tags$button(
      class    = "btn btn-sm btn-outline-secondary py-0 px-1",
      disabled = if (idx == total) NA else NULL,
      onclick  = sprintf(
        "Shiny.setInputValue('cmp_action',{action:'down',idx:%d,nonce:Math.random()},{priority:'event'})",
        idx),
      icon("chevron-down")
    ),
    tags$button(
      class   = "btn btn-sm btn-outline-danger py-0 px-1",
      onclick = sprintf(
        "Shiny.setInputValue('cmp_action',{action:'remove',idx:%d,nonce:Math.random()},{priority:'event'})",
        idx),
      icon("xmark")
    )
  )
}

.cmp_apply_modal <- function(n_interco_partes) {
  modalDialog(
    title = tagList(icon("wand-magic-sparkles"), " ", tr("tablas.ajustes.socios.aplicar.titulo")),
    tagList(
      uiOutput("cmp_apply_count_ui"),
      if (n_interco_partes > 0L)
        div(class = "alert alert-warning small py-2 mb-2",
          icon("triangle-exclamation"), " ",
          strong(n_interco_partes),
          " ", tr_n("tablas.ajustes.socios.aplicar.ic_omitidos", n_interco_partes)
        )
      else NULL,
      tags$hr(class = "my-2"),
      tags$p(class = "fw-semibold small mb-2", tr("tablas.ajustes.socios.aplicar.alcance")),
      radioButtons("cmp_apply_scope", NULL,
        choices = stats::setNames(c("new", "skip_manual", "all"),
          c(tr("tablas.ajustes.socios.aplicar.solo_nuevas"), tr("tablas.ajustes.socios.aplicar.sin_manual"), tr("tablas.ajustes.socios.aplicar.todos"))),
        selected = "new"
      ),
      tags$p(class = "small text-muted mb-0",
             tr("tablas.ajustes.socios.aplicar.sin_socio"))
    ),
    footer = tagList(
      actionButton("cmp_apply_cancel", tr("comun.cancelar"),
                   class = "btn btn-secondary btn-sm"),
      actionButton("cmp_apply_confirm",
                   tagList(icon("check"), " ", tr("comun.confirmar")),
                   class = "btn btn-success btn-sm")
    ),
    size = "m", easyClose = FALSE
  )
}

# =============================================================================
# settings_companies_observer
# =============================================================================
settings_companies_observer <- function(input, output, session, shared) {

  cmp_stack          <- reactiveVal(character())
  cmp_active_parte   <- reactiveVal(NULL)
  policies_dirty     <- reactiveVal(FALSE)
  apply_ctx          <- reactiveVal(NULL)   # preflight context for dynamic counter
  cmp_interco_state  <- reactiveVal(FALSE)  # TRUE = Es intercompañía
  cmp_has_changes    <- reactiveVal(FALSE)  # TRUE = unsaved edits in editor
  cmp_loading        <- reactiveVal(FALSE)  # TRUE while programmatic ledger update in flight

  # Drive "Guardar cambios" button colour: gray = no changes, blue = dirty
  observe({
    if (isTRUE(cmp_has_changes())) {
      shinyjs::removeClass("cmp_btn_save", "btn-outline-secondary")
      shinyjs::addClass("cmp_btn_save", "btn-primary")
    } else {
      shinyjs::removeClass("cmp_btn_save", "btn-primary")
      shinyjs::addClass("cmp_btn_save", "btn-outline-secondary")
    }
  })

  # compute_policy_moves() now self-normalises Parte / FechaVenc_Original when
  # they are missing (raw SAP data), so no heavy pre-processing is needed here.
  .prep_sap <- function(raw_list) raw_list

  # Revert button — only shown when policy moves exist
  output$cmp_revert_btn_ui <- renderUI({
    pm <- tryCatch(shared$policy_moves_db(), error = function(e) NULL)
    if (!is.null(pm) && nrow(pm) > 0L && .puede_politicas())
      actionButton("cmp_btn_revert",
                   tagList(icon("rotate-left"), " ", tr("tablas.ajustes.socios.revertir")),
                   class = "btn btn-sm btn-outline-warning")
    else NULL
  })

  # Tab switch — re-render panel on Reglas <-> Socios toggle
  observeEvent(input$pol_active_tab, {
    tab <- input$pol_active_tab %||% "reglas"
    output$settings_panel <- renderUI({ .policies_merged_panel_ui(tab) })
    if (identical(tab, "socios")) {
      .refresh_partner_choices()
      .refresh_add_sel()
    }
  }, ignoreInit = TRUE)

  # Revert: open modal
  observeEvent(input$cmp_btn_revert, {
    pm <- tryCatch(shared$policy_moves_db(), error = function(e) NULL)
    if (is.null(pm) || !nrow(pm)) return()
    showModal(.cmp_revert_modal(unique(pm$Parte)))
  }, ignoreInit = TRUE)

  # Revert: confirm
  observeEvent(input$cmp_revert_confirm, {
    if (!puede_o_avisa(shared, "can_manage_policies")) return()
    sel <- input$cmp_revert_partes_sel
    if (!length(sel)) { removeModal(); return() }
    sel_lc <- tolower(trimws(sel))
    cid    <- shared$effective_client_id()
    tryCatch({
      # Only the chosen partners' dates go, on S3's current table (CM12e).
      pm_new <- modificar_policy_moves(function(pm) pm[!tolower(trimws(pm$Parte)) %in% sel_lc, , drop = FALSE],
                                       client_id = cid, permitir_reduccion = TRUE)
      bump_sync_version("policy_moves_db", client_id = cid)
      shared$policy_moves_db(pm_new)
      removeModal()
      show_settings_modal(input, output, session, shared)
      output$settings_panel <- renderUI({ .policies_merged_panel_ui("socios") })
      .refresh_partner_choices()
      .refresh_add_sel()
      showNotification(
        tr_n("tablas.ajustes.aviso.politicas_revertidas", as.character(length(sel))),
        type = "message", duration = 4)
      log_action(
        user        = tryCatch(shared$current_user(), error = function(e) "system"),
        module      = "settings_companies",
        action      = "revertir_politica_socio",
        description = sprintf("Fechas de política revertidas para %d socio%s: %s",
                              length(sel), if (length(sel) == 1L) "" else "s",
                              paste(sel, collapse = ", ")),
        metadata    = list(partes = sel),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      )
    }, error = function(e) {
      showNotification(tr("tablas.ajustes.aviso.error_revertir", error = conditionMessage(e)),
                       type = "error", duration = 5)
    })
  }, ignoreInit = TRUE)

  # Revert: cancel
  observeEvent(input$cmp_revert_cancel2, {
    removeModal()
    show_settings_modal(input, output, session, shared)
    output$settings_panel <- renderUI({ .policies_merged_panel_ui("socios") })
    .refresh_partner_choices()
    .refresh_add_sel()
  }, ignoreInit = TRUE)

  # Mark dirty whenever partner policies are saved from any observer
  observeEvent(shared$partner_policies_db(), {
    policies_dirty(TRUE)
  }, ignoreInit = TRUE)

  # Interco toggle — flip state on each click
  observeEvent(input$cmp_interco_click, {
    cmp_interco_state(!cmp_interco_state())
    cmp_has_changes(TRUE)
  }, ignoreInit = TRUE)

  output$cmp_interco_toggle_ui <- renderUI({
    is_ic <- cmp_interco_state()
    tags$button(
      class   = paste("btn btn-sm",
                      if (is_ic) "btn-warning" else "btn-outline-secondary"),
      onclick = paste0("Shiny.setInputValue('cmp_interco_click',",
                       "{nonce:Math.random()},{priority:'event'})"),
      if (is_ic)
        tagList(icon("check"), " ", tr("tablas.ajustes.socios.si"))
      else
        tagList(icon("xmark"), " ", tr("tablas.ajustes.socios.no"))
    )
  })

  output$cmp_apply_btn_ui <- renderUI({
    if (!.puede_politicas()) return(NULL)   # Aplicar writes the policy dates (T16b)
    dirty <- policies_dirty()
    tagList(
      if (dirty)
        tags$span(class = "small text-warning fst-italic me-1",
                  icon("circle-exclamation", class = "me-1"), tr("tablas.ajustes.socios.sin_aplicar"))
      else NULL,
      actionButton("cmp_btn_apply",
        tagList(icon("wand-magic-sparkles"), " ", tr("tablas.ajustes.socios.aplicar.boton")),
        class = if (dirty) "btn btn-sm btn-success" else "btn btn-sm btn-outline-secondary"
      )
    )
  })

  # Dynamic counter inside the apply modal — re-renders when scope radio changes
  output$cmp_apply_count_ui <- renderUI({
    scope <- input$cmp_apply_scope %||% "all"
    ctx   <- apply_ctx()
    if (is.null(ctx)) return(NULL)
    n <- ctx$count_for_scope(scope)
    tags$p(tr_n("tablas.ajustes.alcance_cuenta", n))
  })

  .get_catalog_cmp <- function() {
    db <- tryCatch(shared$policy_catalog_db(), error = function(e) NULL)
    if (!is.null(db) && nrow(db) > 0) db
    else tryCatch(load_policy_catalog(client_id = shared$effective_client_id()), error = function(e) .schema_policy_catalog()[0L, ])
  }

  .get_pp_cmp <- function() {
    db <- tryCatch(shared$partner_policies_db(), error = function(e) NULL)
    if (!is.null(db)) db
    else tryCatch(load_partner_policies(client_id = shared$effective_client_id()), error = function(e) NULL)
  }

  .all_partes <- function() {
    from_sap <- tryCatch({
      d <- shared$sap_data()
      c(
        if (!is.null(d$AP) && "Parte" %in% names(d$AP)) unique(d$AP$Parte) else character(),
        if (!is.null(d$AR) && "Parte" %in% names(d$AR)) unique(d$AR$Parte) else character()
      )
    }, error = function(e) character())

    from_pp <- tryCatch({
      pp <- .get_pp_cmp()
      if (!is.null(pp) && nrow(pp)) pp$parte else character()
    }, error = function(e) character())

    from_pasivos <- tryCatch({
      liabs <- shared$pasivos_liabilities_db()
      if (!is.null(liabs) && nrow(liabs) && "parte" %in% names(liabs))
        unique(liabs$parte[liabs$estado %in% c("active", "paused") & nzchar(liabs$parte %||% "")])
      else character()
    }, error = function(e) character())

    all_p <- c(from_sap, from_pp, from_pasivos)
    sort(unique(all_p[nzchar(trimws(all_p))]))
  }

  # ── Refresh partner choices when the panel becomes visible ───────────────
  # The selectize doesn't exist until renderUI fires; delay 200ms so it's ready.
  # Never pass `selected` — we must not reset any partner the user picked between
  # the button click and the delayed callback firing.
  .refresh_partner_choices <- function() {
    partes <- .all_partes()
    shinyjs::delay(200, {
      updateSelectizeInput(session, "cmp_partner_sel",
        choices = setNames(partes, partes)
      )
    })
  }

  # Direct panel open
  observeEvent(input$stg_btn_companies, {
    .refresh_partner_choices()
  }, ignoreInit = TRUE)

  # IC-discard → companies path (safe no-op if the panel shown is not companies)
  observeEvent(input$ic_discard_confirm, {
    partes <- .all_partes()
    shinyjs::delay(250, {
      updateSelectizeInput(session, "cmp_partner_sel",
        choices = setNames(partes, partes)
      )
    })
  }, ignoreInit = TRUE)

  # ── Populate "add policy" selectInput from catalog ────────────────────────
  .refresh_add_sel <- function() {
    catalog <- .get_catalog_cmp()
    choices <- if (!is.null(catalog) && nrow(catalog)) {
      setNames(catalog$id, catalog$name)
    } else {
      stats::setNames("", tr("tablas.ajustes.socios.catalogo_vacio"))
    }
    shinyjs::delay(150, {
      updateSelectizeInput(session, "cmp_add_sel", choices = choices)
    })
  }
  observeEvent(input$stg_btn_companies, { .refresh_add_sel() }, ignoreInit = TRUE)
  observeEvent(shared$policy_catalog_db(), { .refresh_add_sel() }, ignoreInit = TRUE)

  # Ledger radio change driven by user (not programmatic updateRadioButtons)
  observeEvent(input$cmp_ledger, {
    if (!isTRUE(cmp_loading())) cmp_has_changes(TRUE)
  }, ignoreInit = TRUE)

  # ── Partner selection → load stack ────────────────────────────────────────
  observeEvent(input$cmp_partner_sel, {
    parte <- input$cmp_partner_sel
    if (is.null(parte) || !nzchar(trimws(parte))) {
      cmp_active_parte(NULL)
      cmp_stack(character())
      cmp_has_changes(FALSE)
      shinyjs::hide("cmp_editor_section")
      return()
    }

    cmp_loading(TRUE)
    cmp_active_parte(parte)

    pp <- .get_pp_cmp()
    if (!is.null(pp) && nrow(pp)) {
      rows <- pp[tolower(trimws(pp$parte)) == tolower(trimws(parte)), , drop = FALSE]
      rows <- rows[order(rows$policy_order), , drop = FALSE]
      cmp_stack(rows$policy_id)
      if (nrow(rows)) {
        led <- rows$ledger[[1]] %||% "AP"
        updateRadioButtons(session, "cmp_ledger",
          selected = if (is.na(led) || !nzchar(led)) "" else led)
        cmp_interco_state(isTRUE(rows$is_interco[[1]]))
      } else {
        updateRadioButtons(session, "cmp_ledger", selected = "AP")
        cmp_interco_state(FALSE)
      }
    } else {
      cmp_stack(character())
      updateRadioButtons(session, "cmp_ledger", selected = "AP")
      cmp_interco_state(FALSE)
    }

    cmp_has_changes(FALSE)
    shinyjs::delay(100, cmp_loading(FALSE))

    shinyjs::hide("cmp_list_section")
    shinyjs::show("cmp_editor_section")
    .refresh_add_sel()
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # ── Configured partners summary list ─────────────────────────────────────
  output$cmp_assigned_list_ui <- renderUI({
    pp      <- .get_pp_cmp()
    catalog <- .get_catalog_cmp()
    if (is.null(pp) || !nrow(pp)) {
      return(div(class = "text-muted small py-3 text-center fst-italic",
        icon("circle-info", class = "me-1"),
        tr("tablas.ajustes.socios.sin_socio")
      ))
    }

    id_to_type <- if (!is.null(catalog) && nrow(catalog))
      setNames(as.list(catalog$type), catalog$id) else list()

    # Build one row per unique parte
    partes_conf <- sort(unique(pp$parte))
    rows <- lapply(partes_conf, function(p) {
      p_rows <- pp[pp$parte == p, , drop = FALSE]
      p_rows <- p_rows[order(p_rows$policy_order), , drop = FALSE]
      n_pol  <- nrow(p_rows)
      is_ic  <- isTRUE(p_rows$is_interco[[1]])
      pol_badges <- tagList(lapply(seq_len(min(n_pol, 3L)), function(i) {
        pid <- p_rows$policy_id[[i]]
        .policy_type_badge(id_to_type[[pid]] %||% "?")
      }))
      p_esc <- gsub("'", "\\'", p, fixed = TRUE)
      div(class = "d-flex align-items-center gap-2 py-1 border-bottom",
        pol_badges,
        tags$span(class = "flex-grow-1 small", p),
        if (is_ic) tags$span(class = "badge bg-secondary rounded-pill",
                             style = "font-size:0.65em;", "IC") else NULL,
        tags$button(
          class   = "btn btn-sm btn-outline-secondary py-0 px-2",
          title   = tr("tablas.ajustes.socios.editar"),
          onclick = sprintf(
            "Shiny.setInputValue('cmp_partner_sel','%s',{priority:'event'})", p_esc),
          icon("pen-to-square")
        )
      )
    })

    tagList(
      tags$p(class = "small text-muted mb-2",
             sprintf("%d socio%s configurado%s",
                     length(partes_conf),
                     if (length(partes_conf) != 1L) "s" else "",
                     if (length(partes_conf) != 1L) "s" else "")),
      div(tagList(rows))
    )
  })

  # ── Editor section title (shows active partner name) ─────────────────────
  output$cmp_editor_title_ui <- renderUI({
    parte <- cmp_active_parte()
    if (is.null(parte)) return(NULL)
    tags$span(class = "small text-muted ms-2",
              paste0("— ", parte))
  })

  # ── Render stack ──────────────────────────────────────────────────────────
  output$cmp_stack_ui <- renderUI({
    stack   <- cmp_stack()
    catalog <- .get_catalog_cmp()

    if (!length(stack)) {
      return(div(class = "text-muted small py-2 fst-italic",
                 tr("tablas.ajustes.socios.sin_politicas")))
    }

    id_to_type <- if (!is.null(catalog) && nrow(catalog))
      setNames(as.list(catalog$type), catalog$id) else list()
    id_to_name <- if (!is.null(catalog) && nrow(catalog))
      setNames(as.list(catalog$name), catalog$id) else list()

    rows <- lapply(seq_along(stack), function(i) {
      pid  <- stack[[i]]
      .cmp_stack_row(i,
        pol_name = id_to_name[[pid]] %||% pid,
        pol_type = id_to_type[[pid]] %||% "?",
        total    = length(stack)
      )
    })
    div(tagList(rows))
  })

  # ── Stack manipulation ────────────────────────────────────────────────────
  observeEvent(input$cmp_action, {
    act <- input$cmp_action
    req(!is.null(act$action), !is.null(act$idx))
    idx   <- as.integer(act$idx)
    stack <- cmp_stack()

    if      (act$action == "up"     && idx > 1L)             stack[c(idx - 1L, idx)] <- stack[c(idx, idx - 1L)]
    else if (act$action == "down"   && idx < length(stack))  stack[c(idx, idx + 1L)] <- stack[c(idx + 1L, idx)]
    else if (act$action == "remove" && idx >= 1L && idx <= length(stack)) stack <- stack[-idx]

    cmp_stack(stack)
    cmp_has_changes(TRUE)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  # ── Add policy ────────────────────────────────────────────────────────────
  observeEvent(input$cmp_btn_add, {
    pid <- input$cmp_add_sel
    req(!is.null(pid), nzchar(pid))
    cmp_stack(c(cmp_stack(), pid))
    cmp_has_changes(TRUE)
  }, ignoreInit = TRUE)

  # ── Clear partner selection ───────────────────────────────────────────────
  observeEvent(input$cmp_btn_clear_partner, {
    cmp_active_parte(NULL)
    cmp_stack(character())
    cmp_has_changes(FALSE)
    updateSelectizeInput(session, "cmp_partner_sel",
      choices  = setNames(.all_partes(), .all_partes()),
      selected = character(0))
    shinyjs::hide("cmp_editor_section")
    shinyjs::show("cmp_list_section")
  }, ignoreInit = TRUE)

  # ── Save partner policies ─────────────────────────────────────────────────
  observeEvent(input$cmp_btn_save, {
    if (!puede_o_avisa(shared, "can_manage_policies")) return()
    parte <- isolate(cmp_active_parte())
    if (is.null(parte) || !nzchar(parte)) {
      showNotification(tr("tablas.ajustes.aviso.sin_socio"), type = "warning")
      return()
    }

    stack      <- isolate(cmp_stack())
    ledger     <- input$cmp_ledger %||% "AP"
    is_interco <- isTRUE(cmp_interco_state())
    user       <- tryCatch(shared$current_user_info()$username, error = function(e) "")
    now        <- Sys.time()

    new_rows <- if (length(stack)) tibble::tibble(
      parte        = rep(parte, length(stack)),
      policy_id    = stack,
      policy_order = seq_along(stack),
      ledger       = rep(ledger, length(stack)),
      is_interco   = rep(is_interco, length(stack)),
      is_manual    = TRUE,
      linked_by    = rep(user, length(stack)),
      linked_at    = rep(now, length(stack))
    ) else NULL
    es_parte <- function(x) tolower(trimws(x)) == tolower(trimws(parte))
    cid <- shared$effective_client_id()

    tryCatch({
      # Only this partner's rows change, on S3's current table (CM12e).
      pp_new <- modificar_partner_policies(function(pp) {
        pp <- pp[!es_parte(pp$parte), , drop = FALSE]
        if (is.null(new_rows)) pp else dplyr::bind_rows(pp, new_rows)
      }, client_id = cid, permitir_reduccion = TRUE)
      bump_sync_version("partner_policies_db", client_id = cid)
      shared$partner_policies_db(pp_new)

      # Clear stale policy moves for this partner — they'll recompute on next
      # Apply. On S3's current table; a failure is said, not swallowed.
      limpio <- tryCatch({
        kept_moves <- modificar_policy_moves(function(pm) pm[!es_parte(pm$Parte), , drop = FALSE],
                                             client_id = cid, permitir_reduccion = TRUE)
        bump_sync_version("policy_moves_db", client_id = cid)
        shared$policy_moves_db(kept_moves)
        TRUE
      }, error = function(e) { message("[POLICY_SAVE] clearing old dates failed: ", e$message); FALSE })
      if (!limpio) showNotification(tr("comun.error_guardar"), type = "warning", duration = 6)

      cmp_active_parte(NULL)
      cmp_stack(character())
      cmp_has_changes(FALSE)
      updateSelectizeInput(session, "cmp_partner_sel",
        choices  = setNames(.all_partes(), .all_partes()),
        selected = character(0))
      shinyjs::hide("cmp_editor_section")
      shinyjs::show("cmp_list_section")
      showNotification(
        tr("tablas.ajustes.aviso.politicas_guardadas", parte = parte),
        type = "message", duration = 3
      )
      log_action(
        user        = user,
        module      = "settings_companies",
        action      = "guardar_politicas_socio",
        description = sprintf('Políticas de "%s" guardadas (%d política(s), ledger=%s, interco=%s)',
                              parte, length(stack), ledger, is_interco),
        target_id   = parte,
        metadata    = list(parte = parte, policy_ids = stack, ledger = ledger, is_interco = is_interco),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      )
    }, error = function(e) {
      showNotification(tr("tablas.ajustes.aviso.error_guardar", error = e$message), type = "error", duration = 5)
    })
  }, ignoreInit = TRUE)

  # ── Apply: preflight → show modal ─────────────────────────────────────────
  observeEvent(input$cmp_btn_apply, {
    pp      <- .get_pp_cmp()
    catalog <- .get_catalog_cmp()

    if (is.null(pp) || !nrow(pp)) {
      showNotification(tr("tablas.ajustes.aviso.sin_asignadas"), type = "warning")
      return()
    }
    if (is.null(catalog) || !nrow(catalog)) {
      showNotification(tr("tablas.ajustes.aviso.catalogo_vacio"), type = "warning")
      return()
    }

    sap <- .prep_sap(tryCatch(shared$sap_data(), error = function(e) list()))
    ov  <- tryCatch(shared$holiday_overrides_db(), error = function(e) NULL)

    is_ic     <- !is.na(pp$is_interco) & pp$is_interco
    n_interco <- length(unique(pp$parte[is_ic]))

    # The count is what the save writes (T54): the same rows
    # (.politica_nuevos()) and the same selection per scope
    # (.politica_a_escribir()), from this session's tables. It used to count
    # the partners' invoices by Empresa·Moneda·Documento, without the ledger,
    # so an AR and an AP with the same number covered each other.
    nuevos    <- .politica_nuevos(sap, pp[!is_ic, , drop = FALSE], catalog, ov, user = "")
    facturas  <- politica_facturas(sap)
    ex_moves  <- tryCatch(shared$policy_moves_db(), error = function(e) NULL)
    manual_db <- tryCatch(shared$moves_db(),          error = function(e) NULL)
    count_for_scope <- function(scope)
      NROW(.politica_a_escribir(scope, nuevos, ex_moves, manual_db, facturas))

    apply_ctx(list(
      count_for_scope = count_for_scope,
      n_interco       = n_interco
    ))

    showModal(.cmp_apply_modal(n_interco))
  }, ignoreInit = TRUE)

  # ── Apply: confirmed → compute and save ───────────────────────────────────
  observeEvent(input$cmp_apply_confirm, {
    if (!puede_o_avisa(shared, "can_manage_policies")) return()
    # scope default (fixed 2026-09-26): this used to fall back to "all", the
    # ONE scope that deletes manual date overrides (see the prune block at the
    # end of this handler). A Shiny radio that has not rendered yet reports
    # NULL -- the same hidden-widget-never-fires-its-initial-value trap this
    # codebase has hit before -- so a confirm arriving before the modal's
    # radio initialised silently ran the destructive scope and wiped every
    # manual move for every computed document. "new" is additive-only and
    # matches what the automatic post-SAP-refresh path does, so a missing
    # input can now only under-apply, never destroy.
    scope   <- isolate(input$cmp_apply_scope) %||% "new"
    pp_all  <- .get_pp_cmp()
    catalog <- .get_catalog_cmp()
    sap     <- .prep_sap(tryCatch(shared$sap_data(), error = function(e) list()))
    ov      <- tryCatch(shared$holiday_overrides_db(), error = function(e) NULL)

    # Step 1 — strip interco
    is_ic <- !is.na(pp_all$is_interco) & pp_all$is_interco
    pp    <- pp_all[!is_ic, , drop = FALSE]

    removeModal()
    show_settings_modal(input, output, session, shared)
    output$settings_panel <- renderUI({ .policies_merged_panel_ui("socios") })
    .refresh_partner_choices()
    .refresh_add_sel()

    if (!nrow(pp)) {
      showNotification(tr("tablas.ajustes.aviso.solo_intercompania"), type = "warning")
      return()
    }

    user <- tryCatch(shared$current_user_info()$username, error = function(e) "system")

    message(sprintf(
      "[POLICY_APPLY] scope=%s  pp_partes=%s  catalog_ids=%s  AP_rows=%s  AR_rows=%s",
      scope,
      paste(unique(pp$parte), collapse = ","),
      paste(if (!is.null(catalog)) catalog$id else "NULL", collapse = ","),
      if (!is.null(sap$AP)) nrow(sap$AP) else "NULL",
      if (!is.null(sap$AR)) nrow(sap$AR) else "NULL"
    ))
    if (!is.null(sap$AR) && nrow(sap$AR))
      message("[POLICY_APPLY] sap$AR cols: ", paste(names(sap$AR), collapse = ", "))
    if (!is.null(sap$AP) && nrow(sap$AP))
      message("[POLICY_APPLY] sap$AP cols: ", paste(names(sap$AP), collapse = ", "))

    # The same rows the Apply modal counted (T54).
    new_moves <- .politica_nuevos(sap, pp, catalog, ov, user, al_fallar = function(ledger, msg) {
      message("[POLICY_ERROR] ", ledger, ": ", msg)
      clave <- if (identical(ledger, "AP")) "tablas.ajustes.aviso.error_politicas_ap"
               else "tablas.ajustes.aviso.error_politicas_ar"
      showNotification(tr(clave, error = msg), type = "error", duration = 15)
    })

    if (is.null(new_moves) || !nrow(new_moves)) {
      # Diagnostic: surface the actual Parte values on both sides so mismatch is visible
      sap_partes_lc <- tolower(trimws(unique(c(
        if (!is.null(sap$AP) && "Parte" %in% names(sap$AP)) sap$AP$Parte else character(),
        if (!is.null(sap$AR) && "Parte" %in% names(sap$AR)) sap$AR$Parte else character()
      ))))
      sap_partes_lc <- sap_partes_lc[nzchar(sap_partes_lc) & !is.na(sap_partes_lc)]
      pp_partes_lc  <- tolower(trimws(unique(pp$parte)))
      matched       <- intersect(sap_partes_lc, pp_partes_lc)

      if (length(sap_partes_lc) == 0L) {
        showNotification(
          tr("tablas.ajustes.aviso.sin_columna_parte",
             # No data loaded is 0 rows, not the word "NULL" (textos-codigo)
             ap = if (!is.null(sap$AP)) as.character(nrow(sap$AP)) else "0",
             ar = if (!is.null(sap$AR)) as.character(nrow(sap$AR)) else "0"),
          type = "error", duration = 15
        )
      } else if (length(matched) == 0L) {
        sap_s <- paste0('"', paste(head(sort(sap_partes_lc), 3L), collapse='","'), '"')
        pp_s  <- paste0('"', paste(head(sort(pp_partes_lc),  3L), collapse='","'), '"')
        showNotification(
          tr("tablas.ajustes.aviso.sin_coincidencias", sap = sap_s, politicas = pp_s),
          type = "error", duration = 15
        )
      } else {
        # Check for broken policy UUIDs (assigned but not in catalog)
        catalog_ids <- if (!is.null(catalog)) catalog$id else character()
        broken_ids  <- unique(pp$policy_id[!pp$policy_id %in% catalog_ids])
        if (length(broken_ids)) {
          showNotification(
            tr("tablas.ajustes.aviso.politica_no_encontrada"),
            type = "error", duration = 15
          )
        } else {
          # Check if AR partners have no AR data
          ar_partes_lc <- tolower(trimws(unique(pp$parte[pp$ledger == "AR"])))
          if (length(ar_partes_lc) && (is.null(sap$AR) || !nrow(sap$AR))) {
            showNotification(
              tr("tablas.ajustes.aviso.sin_datos_ar"),
              type = "warning", duration = 10
            )
          } else {
            showNotification(
              tr("tablas.ajustes.aviso.sin_fechas"),
              type = "warning"
            )
          }
        }
      }
      return()
    }

    computed_partes_lc <- tolower(trimws(unique(new_moves$Parte)))
    # The snapshot's open invoices: whether a document is one invoice or a
    # reused number (T52).
    facturas <- politica_facturas(sap)

    # ── Merge new_moves with existing per scope ────────────────────────────
    # "new"         → keep all existing; only add docs not yet computed
    # "skip_manual" → apply only to docs without a manual date override;
    #                 preserve existing policy moves for manually-dated docs
    # "all"         → replace for computed partners; keep for others;
    #                 also clear manual date overrides so policy date shows
    # The merge runs on S3's current policy_moves, never this session's copy
    # (CM12e): each scope removes only what it replaces.
    cambio <- switch(scope,
      "new" = function(existing_moves) .policy_moves_sumar(existing_moves, new_moves, facturas),
      "skip_manual" = function(existing_moves) {
        man_db   <- tryCatch(shared$moves_db(), error = function(e) NULL)
        # The same selection the Apply modal counted (T54), per invoice (T52b).
        apply_these <- .politica_a_escribir("skip_manual", new_moves, manual = man_db, facturas = facturas)
        # Keep existing for: manually-dated invoices OR uncomputed partners
        keep_ex <- existing_moves[
          .factura_movida(existing_moves, man_db, facturas) |
            !tolower(trimws(existing_moves$Parte)) %in% computed_partes_lc, ,
          drop = FALSE
        ]
        dplyr::bind_rows(keep_ex, apply_these)
      },
      function(existing_moves) {
        # "all" — replace for computed partners, keep for others
        unaffected <- existing_moves[
          !tolower(trimws(existing_moves$Parte)) %in% computed_partes_lc, , drop = FALSE]
        dplyr::bind_rows(unaffected, new_moves)
      }
    )
    cid <- shared$effective_client_id()

    tryCatch({
      moves <- if (identical(scope, "new")) modificar_policy_moves(cambio, client_id = cid)
               else modificar_policy_moves(cambio, client_id = cid, permitir_reduccion = TRUE)
      bump_sync_version("policy_moves_db", client_id = cid)
      shared$policy_moves_db(moves)

      # "Todos sin excepción": clear manual date overrides for computed docs so
      # FechaEff shows the policy date rather than the superseded override.
      # Pruned from S3's current moves, read strictly right before (CM12e).
      if (scope == "all") {
        man_db <- leer_tabla_para_escribir(S3_KEYS$moves, cid, .schema_moves)
        if (nrow(man_db)) {
          # ledger included (fixed 2026-09-26): every other key in this
          # function is (ledger, Empresa, Moneda, Documento) -- only this
          # prune built a weaker one. AR and AP legitimately reuse the same
          # document number, so an AR policy silently matched, and deleted,
          # the manual move of the SAME-numbered AP invoice (and vice versa).
          # Per invoice (T52b): the move of the other invoice with the same
          # number (another year) is never pruned; an undated move only for
          # a document that is one invoice (the readers' rule).
          pruned <- man_db[!.mudanza_alcanza(man_db, new_moves, facturas), , drop = FALSE]
          if (nrow(pruned) < nrow(man_db)) {
            save_moves(pruned, client_id = cid)
            bump_sync_version("moves_db", client_id = cid)
            shared$moves_db(pruned)
          }
        }
      }

      policies_dirty(FALSE)

      # Diagnostic: which partners had matching invoices vs which didn't
      expected_partes_lc <- tolower(trimws(unique(pp$parte)))
      unmatched          <- expected_partes_lc[!expected_partes_lc %in% computed_partes_lc]
      scope_lbl <- switch(scope, new = tr("tablas.ajustes.aviso.alcance_nuevos"),
                          skip_manual = tr("tablas.ajustes.aviso.alcance_sin_modificar"),
                          tr("tablas.ajustes.aviso.alcance_todos"))
      msg <- tr("tablas.ajustes.aviso.politicas_aplicadas", alcance = scope_lbl,
                documentos = as.character(nrow(new_moves)), socios = as.character(length(computed_partes_lc)))
      if (length(unmatched)) {
        display <- paste(sort(unmatched)[seq_len(min(3L, length(unmatched)))], collapse = ", ")
        if (length(unmatched) > 3L) display <- paste0(display, "…")
        msg <- paste0(msg, tr("tablas.ajustes.aviso.politicas_sin_documentos", partes = display))
      }
      showNotification(msg, type = "message", duration = 6)
      pol_catalog <- tryCatch(shared$policy_catalog_db(), error = function(e) NULL)
      pol_info    <- .policy_names_from_moves(new_moves, pol_catalog)
      log_action(
        user        = user,
        module      = "settings_companies",
        action      = "aplicar_politicas",
        description = msg,
        metadata    = list(scope = scope, n_moves = nrow(new_moves),
                           partes = unique(new_moves$Parte),
                           policy_ids = pol_info$ids, policy_names = pol_info$names),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      )
    }, error = function(e) {
      showNotification(tr("tablas.ajustes.aviso.error_guardar", error = e$message), type = "error", duration = 5)
    })
  }, ignoreInit = TRUE)

  observeEvent(input$cmp_apply_cancel, {
    removeModal()
    show_settings_modal(input, output, session, shared)
    output$settings_panel <- renderUI({ .policies_merged_panel_ui("socios") })
    .refresh_partner_choices()
    .refresh_add_sel()
  }, ignoreInit = TRUE)

  # ── Auto-apply "Solo nuevas" ──────────────────────────────────────────────
  # Computes policy dates for any document that does not have one yet.
  # Existing policy dates are NEVER overwritten or removed by this path: the
  # new documents are added on S3's current table (modificar_tabla rereads it
  # strictly), never on this session's copy, which may be stale or empty.
  # A failed read writes nothing. `origen` only labels the log.
  .auto_aplicar_politicas <- function(origen) {
    sap     <- tryCatch(shared$sap_data(),             error = function(e) list())
    pp_all  <- tryCatch(shared$partner_policies_db(),  error = function(e) NULL)
    catalog <- tryCatch(shared$policy_catalog_db(),    error = function(e) NULL)
    ov      <- tryCatch(shared$holiday_overrides_db(), error = function(e) NULL)

    if (is.null(sap) || (is.null(sap$AP) && is.null(sap$AR))) return()
    if (is.null(pp_all) || !nrow(pp_all))                      return()
    if (is.null(catalog) || !nrow(catalog))                    return()

    is_ic <- !is.na(pp_all$is_interco) & pp_all$is_interco
    pp    <- pp_all[!is_ic, , drop = FALSE]
    if (!nrow(pp)) return()

    calcular <- function(df, ledger) {
      if (is.null(df) || !nrow(df)) return(NULL)
      tryCatch(
        compute_policy_moves(df, pp, catalog, overrides_df = ov,
                             ledger = ledger, applied_by = "auto"),
        error = function(e) {
          message(sprintf("[POLICY_AUTO_ERROR] %s (%s): %s", ledger, origen, conditionMessage(e)))
          NULL
        }
      )
    }
    new_moves <- dplyr::bind_rows(calcular(sap$AP, "AP"), calcular(sap$AR, "AR"))
    if (is.null(new_moves) || !nrow(new_moves)) return()
    facturas <- politica_facturas(sap)   # one invoice or a reused number (T52)

    # Nothing new against this session's copy: skip the S3 reread.
    existing_moves <- tryCatch(shared$policy_moves_db(), error = function(e) NULL)
    if (!is.null(existing_moves) && nrow(existing_moves) &&
        all(.policy_moves_cubiertos(existing_moves, new_moves, facturas))) return()

    cid       <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
    viewer    <- tryCatch(shared$home_client_id(),      error = function(e) NULL)
    antes     <- NULL
    escrito <- tryCatch(
      modificar_tabla(S3_KEYS$policy_moves, cid, .schema_policy_moves, function(fresco) {
        antes <<- fresco
        .policy_moves_sumar(fresco, new_moves, facturas)
      }),
      error = function(e) {
        message(sprintf("[POLICY_AUTO_ERROR] save (%s): %s", origen, conditionMessage(e)))
        tryCatch(log_action(
          user        = "system",
          module      = "settings_companies",
          action      = "auto_aplicar_politicas_fallido",
          description = sprintf("Auto-aplicación de políticas (%s) no guardada: %s",
                                origen, conditionMessage(e)),
          client_id             = cid,
          viewer_home_client_id = viewer
        ), error = function(e2) message("[POLICY_AUTO_ERROR] log: ", conditionMessage(e2)))
        NULL
      }
    )
    if (is.null(escrito) || is.null(antes)) return()
    truly_new <- escrito[!.policy_move_llave(escrito) %in% .policy_move_llave(antes), , drop = FALSE]
    if (!nrow(truly_new)) return()

    if (exists(".cache_set", mode = "function")) .cache_set("policy_moves", escrito, cid)
    bump_sync_version("policy_moves_db", client_id = cid)
    shared$policy_moves_db(escrito)
    policies_dirty(FALSE)
    tryCatch(log_action(
      user        = "system",
      module      = "settings_companies",
      action      = "auto_aplicar_politicas",
      description = sprintf("Auto-aplicación de políticas (%s): %d documento(s) nuevo(s) calculados (%d socio(s))",
                            origen, nrow(truly_new), length(unique(truly_new$Parte))),
      metadata    = local({
        pol_info <- .policy_names_from_moves(
          truly_new, tryCatch(shared$policy_catalog_db(), error = function(e) NULL))
        list(n_moves = nrow(truly_new), partes = unique(truly_new$Parte),
             policy_ids = pol_info$ids, policy_names = pol_info$names)
      }),
      client_id             = cid,
      viewer_home_client_id = viewer
    ), error = function(e) message("[POLICY_AUTO_ERROR] log: ", conditionMessage(e)))
  }

  # Whenever new SAP data arrives (live fetch, cache hit, or snapshot seed after
  # the initial flush).
  observeEvent(shared$sap_data(), .auto_aplicar_politicas("tras refresco SAP"),
               ignoreInit = TRUE)

  # Retry when partner policies first become available. Fixes a startup race:
  # the SAP dispatch (priority=-1) fires sap_data() before Phase 2 (priority=-2)
  # loads partner_policies_db, so the observer above finds pp_all=NULL.
  observeEvent(shared$partner_policies_db(), .auto_aplicar_politicas("retry al cargar socios"),
               ignoreInit = TRUE)
}
