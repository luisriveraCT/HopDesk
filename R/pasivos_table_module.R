# =============================================================================
# R/pasivos_table_module.R
# Stage 3 (modified in Stage 4): Pasivos tab — two sub-tabs (Tabla / Lista),
# action buttons (+ Agregar pasivo, + Provisión manual), pencil-icon row edit,
# and cell-click handler for the single-provision editor.
# =============================================================================

# ── UI ─────────────────────────────────────────────────────────────────────────
pasivos_table_module_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "pasivos-table-module",
    pasivos_table_css(),

    # ── Action buttons (always visible, above both sub-tabs) ────────────────
    shiny::div(
      class = "d-flex gap-2 px-3 py-2 border-bottom bg-white",
      shiny::actionButton(ns("btn_add_liability"),
                          shiny::tagList(shiny::icon("plus"), " ", tr("tablas.pasivos.btn.agregar")),
                          class = "btn btn-primary btn-sm",
                          onclick = "Shiny.setInputValue('pasivos_add_liability', Math.random(), {priority:'event'})"),
      shiny::actionButton(ns("btn_add_provision_manual"),
                          shiny::tagList(shiny::icon("plus"), " ", tr("tablas.pasivos.btn.provision_manual")),
                          class = "btn btn-outline-secondary btn-sm")
    ),

    # ── Sub-tabs ────────────────────────────────────────────────────────────
    shiny::tabsetPanel(
      id       = ns("subtabs"),
      selected = "tabla",

      # ── Tabla sub-tab ───────────────────────────────────────────────────
      # The table engine (T17b): filters, search, Copiar and Excel are the
      # table's own; above it stay what only Pasivos has -- the granularity,
      # the window (← 60 / 60 →) and the summary line.
      shiny::tabPanel(
        tr("tablas.pasivos.tab.tabla"), value = "tabla",
        shiny::div(
          shiny::div(
            class = "d-flex flex-wrap gap-2 align-items-center px-3 py-2 border-bottom bg-white",
            shinyWidgets::radioGroupButtons(
              inputId      = ns("granularity"), label = NULL,
              choiceValues = c("day", "week", "month", "year"),
              choiceNames  = list(
                shiny::tags$span(tr("tablas.pasivos.gran.dia"), title = tr("tablas.pasivos.gran_ayuda.dia")),
                shiny::tags$span(tr("tablas.pasivos.gran.semana"), title = tr("tablas.pasivos.gran_ayuda.semana")),
                shiny::tags$span(tr("tablas.pasivos.gran.mes"), title = tr("tablas.pasivos.gran_ayuda.mes")),
                shiny::tags$span(tr("tablas.pasivos.gran.anio"), title = tr("tablas.pasivos.gran_ayuda.anio"))
              ),
              selected = "day", size = "sm", status = "outline-secondary"
            ),
            shiny::actionButton(ns("extend_left"), tr("tablas.pasivos.ventana.antes"),
                                class = "btn btn-outline-secondary btn-sm pasivos-extend-btn"),
            shiny::actionButton(ns("extend_right"), tr("tablas.pasivos.ventana.despues"),
                                class = "btn btn-outline-secondary btn-sm pasivos-extend-btn"),
            shiny::div(class = "d-flex flex-wrap align-items-center gap-2 small ms-2",
                       shiny::uiOutput(ns("summary_line"), inline = TRUE))
          ),
          shiny::div(class = "px-2 py-1", hd_table_ui(ns("tabla"), alto = "ventana"))
        )
      ),

      # ── Lista sub-tab ────────────────────────────────────────────────────
      shiny::tabPanel(
        tr("tablas.pasivos.tab.lista"), value = "lista",
        pasivos_list_module_ui(ns("list"))
      ),

      # ── Costo de la deuda sub-tab (T78) ──────────────────────────────────
      shiny::tabPanel(
        tr("tablas.pasivos.tab.deuda"), value = "deuda",
        pasivos_deuda_ui(ns("deuda"))
      ),

      # ── Papelera sub-tab (T18) ───────────────────────────────────────────
      shiny::tabPanel(
        tr("tablas.pasivos.tab.papelera"), value = "papelera",
        pasivos_papelera_ui(ns("papelera"))
      )
    )
    # (A uiOutput "provision_manual_modal_placeholder" was here since 28a92aa
    # with no render: it kept Pasivos in .recalculating forever, so browser
    # tests never finished measuring it. The manual provision opens with
    # showModal(); it never needed a placeholder.)
  )
}


# ── Server ─────────────────────────────────────────────────────────────────────
pasivos_table_module_server <- function(id, shared) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The client's base currency (T33): its rows, sections and badges first.
    # A reactiveVal, so saving the group config without changing the base
    # rebuilds nothing (a reactive would invalidate the whole table).
    leer_base <- function() tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
      MONEDA_BASE_OMISION
    base <- shiny::reactiveVal(shiny::isolate(leer_base()))
    shiny::observe(base(leer_base()))
    # What a currency selector puts on top: the base, then the currencies of
    # this client's liabilities and provisions; the rest of the catalog below.
    monedas_primero <- function() monedas_en_datos(
      shiny::isolate(tryCatch(c(shared$pasivos_liabilities_db()$moneda_pago, shared$pasivos_provisions_db()$moneda_pago),
                              error = function(e) character())), shiny::isolate(base()))

    # ── Start the list sub-module ───────────────────────────────────────────
    pasivos_list_module_server("list", shared)
    pasivos_papelera_server("papelera", shared)
    pasivos_deuda_server("deuda", shared, base)   # T78

    # ── Action: + Provisión manual ──────────────────────────────────────────
    # E3b: what to call with the saved provision's id when the modal was
    # opened from a requisition. Per session; a plain "+ Provisión manual"
    # clears it, and ppm_save takes it (once) only after a successful save.
    ppm_estado <- new.env(parent = emptyenv())
    ppm_estado$al_guardar <- NULL

    shiny::observeEvent(input$btn_add_provision_manual, ignoreInit = TRUE, {
      # The permission before the modal, as abrir_provision_manual() does: it
      # used to open and refuse only at «Guardar», after the form was filled.
      if (!pasivos_autoriza("pasivos.create_provision_manual")) return()
      ppm_estado$al_guardar <- NULL   # a plain provision links nothing
      # Use full names (same as show_combined_entry_modal) so stored empresa matches
      # the full-name empresa_sel_rv filter in df_combined → Calendario picks it up.
      empresa_choices <- tryCatch(sort(unique(shared$empresa_sel())),
                                  error = function(e) character(0))
      shiny::showModal(.ppm_modal_ui(empresa_choices, ns = ns, base = base(), primero = monedas_primero()))
    })

    # E3b: the same modal, filled from a requisition (prefill: what
    # requisicion_prefill_provision() gives). al_guardar(provision_id) is
    # called once, only after the provision was saved; if it fails or says
    # FALSE the provision stays (Requisiciones gives the notice). The
    # requisition keeps the empresa's initials: turned into the full name
    # with the session's company map, among every company the session sees.
    abrir_provision_manual <- function(prefill, al_guardar) {
      if (!pasivos_autoriza("pasivos.create_provision_manual")) return(invisible(FALSE))
      cmap <- tryCatch(shared$company_map(), error = function(e) NULL)
      choices <- sort(unique(unname(as.character(cmap %||% character(0)))))
      ini <- prefill$empresa %||% NA_character_
      nombre <- if (length(ini) != 1L || is.na(ini) || !nzchar(ini)) NA_character_
                else if (ini %in% names(cmap)) unname(cmap[[ini]])
                else if (ini %in% choices) ini
                else NA_character_
      p <- as.list(prefill %||% list()); p$empresa <- nombre
      ppm_estado$al_guardar <- if (is.function(al_guardar)) al_guardar else NULL
      shiny::showModal(.ppm_modal_ui(choices, ns = ns, prefill = p, base = base(), primero = monedas_primero()))
      if (is.na(nombre))
        shiny::showNotification(tr("tablas.pasivos.manual.elegir_empresa_aviso"), type = "warning", duration = 8)
      invisible(TRUE)
    }

    # Vendor suggestions for the manual provision modal
    output$ppm_parte_suggestions <- shiny::renderUI({
      q <- input$ppm_parte %||% ""
      if (!nzchar(trimws(q))) return(NULL)
      prov <- tryCatch(shared$proveedores_db(), error = function(e) NULL)
      if (is.null(prov) || !nrow(prov)) return(NULL)
      matches <- tryCatch(
        find_proveedor_matches(
          query          = list(parte = q, rfc = "", no_cuenta = "", alias = ""),
          proveedores_df = prov,
          threshold      = 15L,
          top_n          = 6L
        ),
        error = function(e) NULL
      )
      if (is.null(matches) || !nrow(matches)) return(NULL)
      shiny::div(
        class = "border rounded bg-white shadow-sm mt-1",
        style = "max-height:220px; overflow-y:auto; z-index:9999; position:relative;",
        lapply(seq_len(nrow(matches)), function(i) {
          m   <- matches[i, ]
          nom <- m$nombre %||% ""
          ali <- m$alias  %||% ""
          sc  <- round(m$.score %||% 0)
          payload <- jsonlite::toJSON(list(nombre = nom, codigo = ali), auto_unbox = TRUE)
          shiny::div(
            class = "d-flex align-items-start gap-2 py-1 px-1 rounded",
            style = "cursor:pointer;",
            onmouseover = "this.style.background='var(--hd-hover)'",
            onmouseout  = "this.style.background=''",
            onclick = sprintf(
              "Shiny.setInputValue('%s',%s,{priority:'event'})",
              ns("ppm_parte_pick"), payload
            ),
            shiny::div(
              class = "flex-grow-1",
              shiny::tags$div(class = "fw-semibold", nom),
              if (nzchar(ali)) shiny::tags$div(class = "text-muted small", ali) else NULL
            ),
            shiny::tags$span(
              class = "badge rounded-pill ms-auto",
              style = "background:var(--hd-leg-texto-2-6c757d); font-size:11px; align-self:center;",
              paste0(sc, "%")
            )
          )
        })
      )
    })

    shiny::observeEvent(input$ppm_parte_pick, ignoreInit = TRUE, {
      pick <- input$ppm_parte_pick
      if (is.null(pick)) return()
      nom <- if (is.list(pick)) pick$nombre %||% "" else ""
      cod <- if (is.list(pick)) pick$codigo %||% "" else ""
      if (nzchar(nom))
        shiny::updateTextInput(session, "ppm_parte", value = nom)
      shiny::updateTextInput(session, "ppm_codigo", value = cod)
    })

    # ── Helper: build a new orphan provision tibble from modal inputs ──────────
    # pagar_hoy_id is always NA_character_ here: a freshly-created provision
    # is never staged to Agenda directly (Mouse's rule) -- only its converted
    # derivative item can be, via the separate convert-to-comprobante modal.
    .ppm_build_new_prov <- function(new_id, now, user, empresa) {
      tibble::tibble(
        id                       = new_id,
        liability_id             = NA_character_,
        origin                   = "manual",
        occurrence_index         = NA_integer_,
        estado                   = "provisional",
        fecha_calculada          = as.Date(input$ppm_fecha %||% hoy_usuario()),
        fecha_efectiva           = as.Date(input$ppm_fecha %||% hoy_usuario()),
        policy_ids               = NA_character_,
        empresa                  = empresa,
        parte                    = input$ppm_parte       %||% "",
        codigo_parte             = input$ppm_codigo      %||% "",
        moneda_pago              = input$ppm_moneda      %||% base(),
        cotizado_en              = NA_character_,
        amount_pago              = as.numeric(input$ppm_importe %||% 0),
        amount_cotizado          = NA_real_,
        fx_rate_used             = NA_real_,
        componente_capital       = NA_real_,
        componente_interes       = NA_real_,
        componente_fees          = NA_real_,
        componente_iva           = NA_real_,
        amount_pago_override     = NA_real_,
        amount_cotizado_override = NA_real_,
        fecha_efectiva_override  = as.Date(NA),
        documento                = input$ppm_documento   %||% "",
        referencia               = input$ppm_referencia  %||% "",
        notas                    = input$ppm_notas       %||% "",
        manual_inv_id            = NA_character_,
        pagar_hoy_id             = NA_character_,
        bancos_conf_id           = NA_character_,
        reverted_count           = 0L,
        generated_by             = user,
        generated_at             = now,
        last_edited_by           = user,
        last_edited_at           = now
      )
    }

    # Button 1 — Agregar a calendario: save provision; calendar updates in real time
    shiny::observeEvent(input$ppm_save, ignoreInit = TRUE, {
      user    <- tryCatch(shared$current_user(), error = function(e) "")
      empresa <- input$ppm_empresa %||% ""

      if (!has_capability(user, "pasivos.create_provision_manual")) {
        shiny::showNotification(tr("tablas.pasivos.sin_permiso"), type = "error"); return()
      }
      # E3b: a requisition whose company could not be matched opens with none
      # selected -- never saved under another company without a notice.
      if (!nzchar(empresa)) {
        shiny::showNotification(tr("tablas.pasivos.manual.elegir_empresa_aviso"), type = "error"); return()
      }
      # CM22: `%||% Sys.Date()` below does not catch a cleared date (NA).
      if (!fecha_valida(input$ppm_fecha)) {
        shiny::showNotification(tr("comun.aviso.fecha_requerida"), type = "error"); return()
      }
      # T66: the number field no longer stops a negative in the browser.
      if (isTRUE(as.numeric(input$ppm_importe %||% NA_real_) < 0)) {
        shiny::showNotification(tr("tablas.pasivos.manual.importe_negativo"), type = "error"); return()
      }

      shinyjs::disable("ppm_save")
      on.exit(shinyjs::enable("ppm_save"), add = TRUE)

      new_id   <- uuid::UUIDgenerate()
      now      <- Sys.time()
      new_prov <- .ppm_build_new_prov(new_id, now, user, empresa)

      # Read from the in-memory reactiveVal (same pattern as wizard) so we merge
      # with the most current state, not a potentially stale S3 snapshot.
      existing <- tryCatch(shared$pasivos_provisions_db(),
                           error = function(e) .schema_pasivos_provision())
      if (is.null(existing) || !is.data.frame(existing))
        existing <- .schema_pasivos_provision()

      new_all <- dplyr::bind_rows(existing, new_prov)

      ok <- tryCatch({ save_pasivos_provisions(new_all, client_id = shared$effective_client_id(), base = existing); TRUE },
                     error = function(e) {
                       shiny::showNotification(
                         tr("tablas.pasivos.error_guardar", error = conditionMessage(e)),
                         type = "error"); FALSE })
      if (!ok) return()

      # Push to in-memory reactiveVal first so Calendario / Vencidos re-render
      # immediately — same pattern the wizard uses.
      # Flag prevents the ledger auto-refresh observer from re-opening the
      # calendar day modal after this external save.
      tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
      shared$pasivos_provisions_db(new_all)
      bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())

      tryCatch(pasivos_log_audit(
        action_type = "provision.generated", user = user,
        empresa = empresa, target_kind = "provision", target_id = new_id,
        after = as.list(new_prov),
        notes = "manual orphan provision via Pasivos tab",
        client_id = shared$effective_client_id()
      ), error = function(e) NULL)
      # C (Alertas del equipo): only after the save; never throws.
      avisos_actividad(shared$effective_client_id(), "crear_provision", user, list(cuerpo = empresa))

      shiny::removeModal()
      shiny::showNotification(tr("tablas.pasivos.manual_creada"), type = "message", duration = 3)

      # E3b: the requisition behind this modal, once, after the save. Taken
      # and cleared before the call, so a second click cannot repeat it.
      cb <- ppm_estado$al_guardar
      ppm_estado$al_guardar <- NULL
      if (is.function(cb))
        tryCatch(cb(new_id), error = function(e)
          message("[pasivos] al_guardar failed for provision ", new_id, ": ", conditionMessage(e)))
    })

    # ── Visible window ──────────────────────────────────────────────────────
    vis_window <- shiny::reactiveVal(list(
      start = hoy_usuario() - 7L,   # T131 B6: the user's day (CM27)
      end   = hoy_usuario() + 53L
    ))

    shiny::observeEvent(input$extend_right, {
      w <- vis_window(); w$end <- w$end + 60L; vis_window(w)
    })
    shiny::observeEvent(input$extend_left, {
      w <- vis_window(); w$start <- w$start - 60L; vis_window(w)
    })
    granularidad <- shiny::reactive(input$granularity %||% "day")

    # ── Long-form data ──────────────────────────────────────────────────────
    # Everything the user may see (company visibility); the table engine
    # filters and searches it in the browser (T17b).
    liabs_visibles <- shiny::reactive({
      liabs <- tryCatch(shared$pasivos_liabilities_db(), error = function(e) NULL)
      if (is.null(liabs)) liabs <- .schema_pasivos_liability()
      allowed <- tryCatch(shared$visible_initials(), error = function(e) NULL)
      if (!is.null(allowed) && nrow(liabs) && "empresa" %in% names(liabs))
        liabs <- liabs[liabs$empresa %in% allowed, , drop = FALSE]
      liabs
    })
    long_df <- shiny::reactive({
      provs <- tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL)
      mi    <- tryCatch(shared$manual_inv(),             error = function(e) NULL)
      bc    <- tryCatch(shared$bancos_confirmados(),     error = function(e) NULL)

      if (is.null(provs)) provs <- .schema_pasivos_provision()
      if (is.null(mi))    mi    <- data.frame()
      if (is.null(bc))    bc    <- data.frame()

      # Respect group-based company visibility (NULL = no filter; character(0) = none)
      allowed <- tryCatch(shared$visible_initials(), error = function(e) NULL)
      if (!is.null(allowed)) {
        if (nrow(provs) && "empresa" %in% names(provs))
          provs <- provs[provs$empresa %in% allowed, , drop = FALSE]
        if (nrow(mi) && "empresa" %in% names(mi))
          mi    <- mi[mi$empresa %in% allowed, , drop = FALSE]
      }

      mi_ap <- if (nrow(mi) && "ledger" %in% names(mi))
        mi[mi$ledger == "AP", , drop = FALSE] else mi
      bc_ok <- confirmaciones_vigentes(bc)

      tryCatch(
        pasivos_table_build_long(
          provisions         = provs,
          manual_items       = mi_ap,
          bancos_confirmados = bc_ok,
          liabilities        = liabs_visibles(),
          filters            = list(empresa = character(0), categorias = c("regular", "financiero", "tarjeta"),
                                    subcategorias = character(0), currency = "All", search = "",
                                    granularity = granularidad(), provision_type = "todas"),
          base               = base(),
          hoy                = hoy_usuario()   # T131 B6
        ),
        error = function(e) {
          message("[pasivos_table] build_long error: ", conditionMessage(e))
          pasivos_table_build_long(.schema_pasivos_provision(), data.frame(), data.frame(),
                                   .schema_pasivos_liability(), list())
        }
      )
    })

    # ── Wide form, and the engine's rows and columns ────────────────────────
    wide <- shiny::reactive({
      w <- vis_window()
      pasivos_table_pivot_wide(
        long_df      = long_df(),
        granularity  = granularidad(),
        window_start = w$start,
        window_end   = w$end,
        base         = base(),
        hoy          = hoy_usuario()   # T131 B6
      )
    })
    # ── The requisition clip (E3b) ──────────────────────────────────────────
    # Only orphan rows (a manual provision: row_id "orphan_<provision_id>",
    # the provision and its converted item alike) can come from a
    # requisition. Which provision each row is lives here, on the server;
    # the browser only sends the row's id.
    mapa_clip <- shiny::reactive({
      ldf <- long_df()
      h <- ldf[startsWith(as.character(ldf$row_id), "orphan_") & !(ldf$row_is_fee %in% TRUE) &
                 !is.na(ldf$cell_provision_id), c("row_id", "cell_provision_id"), drop = FALSE]
      h <- h[!duplicated(h$row_id), , drop = FALSE]
      data.frame(row_id = as.character(h$row_id), provision_id = as.character(h$cell_provision_id),
                 stringsAsFactors = FALSE)
    })
    # req_clip() costs two S3 reads: it is asked again only when the set of
    # orphan provisions or req_version() change, never on a plain refresh of
    # the table (the last ids, version and answer are kept here).
    # PERF20 A: no observe here. An observe is never suspended: the one this
    # used to have made EVERY opening build the whole Pasivos table
    # (long_df(), ~7.4 s of a cold opening in prod's first [PERFIL]) though
    # the table itself waits to be seen (T102, hdt.esperar_vista). clips() is
    # read only by the table's data (filas_tabla), so the T102 gate holds it
    # back too: the table is built when Pasivos is opened.
    clip_memo <- new.env(parent = emptyenv())
    clips <- shiny::reactive({
      v <- if (is.function(shared$req_version)) shared$req_version()
      ids <- sort(unique(mapa_clip()$provision_id))
      # No orphans: forgotten, as the reactiveVal did -- the same ones back
      # ask again.
      if (!length(ids) || !is.function(shared$req_clip)) { clip_memo$hay <- FALSE; return(NULL) }
      if (identical(clip_memo$hay, TRUE) && identical(clip_memo$ids, ids) && identical(clip_memo$v, v)) return(clip_memo$r)
      r <- tryCatch(shared$req_clip(ids), error = function(e) NULL)
      clip_memo$hay <- TRUE; clip_memo$ids <- ids; clip_memo$v <- v; clip_memo$r <- r
      r
    })
    filas_tabla <- shiny::reactive({
      d <- pasivos_tabla_datos(wide(), liabs_visibles())
      cl <- clips()
      d$.adjuntos <- rep(0L, nrow(d))
      if (nrow(d) && is.data.frame(cl) && nrow(cl)) {
        m <- mapa_clip()
        pid <- m$provision_id[match(d$id, m$row_id)]
        tot <- suppressWarnings(as.integer(cl$total[match(pid, as.character(cl$provision_id))]))
        tot[is.na(tot) | tot < 0L] <- 0L
        d$.adjuntos <- tot
      }
      d
    })
    cols_tabla  <- shiny::reactive(pasivos_tabla_columnas(wide(), hoy_usuario(), granularidad()))

    tabla <- hd_table_server(
      "tabla", tabla = "pasivos_tabla", datos = filas_tabla, columnas = cols_tabla,
      piezas = c("accion_celda", "tono_celda", "sangria", "copiar_celda", "copiar_tsv"),
      accion_celda = list(clic = "editar_celda"),
      acciones_fila = "editar",
      secciones = list(list(campo = "Moneda", orden = function() .pasivos_cur_order(long_df()$row_moneda, base()))),
      filtros = list(
        list(campo = "Empresa", titulo = "tablas.pasivos.filtro.empresa"),
        list(campo = "Categoria", titulo = "tablas.pasivos.filtro.categoria",
             ayuda = stats::setNames(paste0("tablas.pasivos.cat_ayuda.", c("regular", "financiero", "tarjeta")),
                                     vapply(paste0("tablas.pasivos.cat.", c("regular", "financiero", "tarjeta")), tr, character(1)))),
        list(campo = "Subcategoria", titulo = "tablas.pasivos.filtro.subcategoria"),
        list(campo = "Moneda", titulo = "tablas.pasivos.filtro.moneda"),
        list(campo = "Tipo", titulo = "tablas.pasivos.filtro.tipo",
             ayuda = stats::setNames(paste0("tablas.pasivos.tipo_ayuda.", c("programada", "manual")),
                                     vapply(paste0("tablas.pasivos.tipo.", c("programada", "manual")), tr, character(1))))),
      vacio = "tablas.pasivos.vacio",
      visibles = TRUE)

    # ── The list behind a cell of several (provisiones_celda, Luis P4) ──────
    lista_celda <- shiny::reactiveVal(NULL)
    t_lista <- hd_table_server(
      "lista_celda", tabla = "provisiones_celda",
      datos = shiny::reactive({ d <- lista_celda(); shiny::req(!is.null(d)); d }),
      columnas = list(col_fecha("Fecha", "tablas.pasivos.col.fecha"),
                      col_texto("Pasivo", "tablas.pasivos.col.pasivo"),
                      col_dinero("Importe", "tablas.pasivos.col.importe", sumar = FALSE),
                      col_texto("Estado", "tablas.pasivos.col.estado")),
      piezas = "acc_fila", acciones_fila = c("editar", "provision", "comprobante"))
    shiny::observeEvent(t_lista$accion(), {
      a <- t_lista$accion()
      if (is.null(a) || !length(a$ids)) return()
      shiny::removeModal()
      switch(a$accion,
        editar = .pt_emitir("pasivos_cell_click", a$ids[1]),
        provision = , comprobante = .pt_emitir("pasivos_convert_request", a$ids[1]),
        NULL)
    }, ignoreInit = TRUE)

    # ── The table's actions, to the same global inputs as before ────────────
    # The cell's click, ⚡ / ↩ and ✎ keep sending what the rest of Pasivos
    # already listens to (pasivos_module.R, the wizard of T18): the same
    # input, the same value. The id goes as JSON, never written into code.
    .pt_emitir <- function(input_id, valor)
      shinyjs::runjs(sprintf("Shiny.setInputValue(%s, %s, {priority: 'event'});",
                             jsonlite::toJSON(input_id, auto_unbox = TRUE),
                             jsonlite::toJSON(as.character(valor), auto_unbox = TRUE)))
    shiny::observeEvent(tabla$accion(), {
      a <- tabla$accion()
      if (is.null(a)) return()
      switch(a$accion,
        editar_celda = {
          # One provision: its editor, as before. A cell that adds up
          # several: the list of them (Luis, P4).
          ids <- pasivos_tabla_ids_celda(wide(), a$celda %||% "")
          if (length(ids) == 1L) .pt_emitir("pasivos_cell_click", ids)
          else if (length(ids) > 1L) {
            lista_celda(pasivos_tabla_lista_celda(
              ids, tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL), liabs_visibles(),
              tryCatch(shared$manual_inv(), error = function(e) NULL), hoy = hoy_usuario()))   # T131 B6 (E)
            shiny::showModal(hd_modal(titulo = tr("tablas.pasivos.lista_celda"), hd_table_ui(ns("lista_celda"))))
          }
        },
        provision = , comprobante = .pt_emitir("pasivos_convert_request", a$celda),
        editar = if (length(a$ids)) .pt_emitir("pasivos_edit_liability", a$ids[1]),
        # E3b: the clip. Only a row of the server's map opens anything; the
        # permission is checked by the contract (shared$req_abrir_evidencia).
        adjuntos = {
          m <- mapa_clip()
          pid <- if (length(a$ids)) m$provision_id[match(as.character(a$ids[1]), m$row_id)] else NA_character_
          if (!is.na(pid) && is.function(shared$req_abrir_evidencia)) shared$req_abrir_evidencia(pid)
        },
        NULL)
    }, ignoreInit = TRUE)

    # ── Summary ──────────────────────────────────────────────────────────────
    # Over what the table shows (its search and filters).
    output$summary_line <- shiny::renderUI({
      ldf <- long_df()
      vis <- tabla$visibles()
      if (!is.null(vis)) ldf <- ldf[ldf$row_id %in% vis, , drop = FALSE]
      if (!nrow(ldf))
        return(shiny::tags$span(class = "text-muted", tr("tablas.pasivos.resumen.sin_datos")))

      n_provs <- sum(ldf$cell_kind %in% c("provision", "overdue_provision"), na.rm = TRUE)
      n_items <- sum(ldf$cell_kind %in%
                       c("manual_item", "confirmed_item", "overdue_manual"), na.rm = TRUE)
      n_liabs <- length(unique(ldf$row_id))
      summary_text <- tr("tablas.pasivos.resumen.texto", pasivos = n_liabs, provisiones = n_provs, items = n_items)

      # Per-currency badges: provisions due in the next 7 natural days
      today <- hoy_usuario()   # T131 B6
      fut <- ldf[ldf$cell_kind == "provision" & !is.na(ldf$fecha) &
                   ldf$fecha >= today & ldf$fecha <= today + 7L,
                 , drop = FALSE]
      # Badges follow the whole table's order (base first, present or not), as
      # its sections do. Their colour is the client's one order (T136,
      # moneda_color()): the same USD as in Bancos, the Calendario and the
      # Reporte, whatever falls in the next 7 days.
      orden_tabla   <- unique(c(base(), .pasivos_cur_order(long_df()$row_moneda, base())))
      colores_orden <- monedas_orden_sesion(shared, orden_tabla)
      presentes  <- unique(fut$cell_currency[!is.na(fut$cell_currency)])
      currencies <- c(intersect(orden_tabla, presentes), setdiff(presentes, orden_tabla))

      badges <- lapply(currencies, function(cur) {
        rows_cur <- fut[fut$cell_currency == cur, , drop = FALSE]
        total    <- sum(rows_cur$cell_amount, na.rm = TRUE)
        n        <- nrow(rows_cur)
        col      <- moneda_color(cur, colores_orden)
        shiny::tags$span(
          class = "badge rounded-1",
          style = sprintf(
            "background:%s; color:var(--hd-texto-inverso); font-size:11px; font-weight:500; padding:3px 9px;",
            col),
          tr("tablas.pasivos.resumen.proximas", monto = monto_moneda(total, cur), n = n)   # the code after (T55b)
        )
      })

      shiny::tagList(
        shiny::tags$span(class = "text-muted", summary_text),
        badges
      )
    })

    invisible(list(tabla = tabla, filas = filas_tabla, columnas = cols_tabla, wide = wide, long = long_df,
                   abrir_provision_manual = abrir_provision_manual))
  })
}


# ── Manual provision modal UI ─────────────────────────────────────────────────
# prefill (E3b): what requisicion_prefill_provision() gives, empresa already
# turned into its full name (or NA when it could not be). With it, every
# field starts with the requisition's value and can be changed; an empresa
# that could not be turned into a name selects none (ppm_save then asks for
# one), never another company.
.ppm_modal_ui <- function(empresa_choices = character(), ns = identity, prefill = NULL,
                          base = MONEDA_BASE_OMISION, primero = base) {
  val <- function(campo, defecto) {
    v <- prefill[[campo]]
    if (is.null(v) || !length(v) || is.na(v[1])) defecto else v[1]
  }
  emp_sel <- if (is.null(prefill)) empresa_choices[1] %||% "" else val("empresa", "")
  if (!is.null(prefill) && !nzchar(emp_sel))
    empresa_choices <- c(stats::setNames("", tr("tablas.pasivos.manual.elegir_empresa")), empresa_choices)
  moneda <- val("moneda", base); if (!moneda_valida(moneda)) moneda <- base
  shiny::modalDialog(
    title     = tr("tablas.pasivos.manual.titulo"),
    size      = "m",
    easyClose = FALSE,
    shiny::fluidRow(
      shiny::column(6,
        shiny::selectInput(ns("ppm_empresa"),   tr("tablas.pasivos.manual.empresa"),
                           choices  = empresa_choices,
                           selected = emp_sel),
        shiny::selectInput(ns("ppm_moneda"),    tr("tablas.pasivos.manual.moneda"),
                           # a "m" modal's half column (~220 px): only the code (T48)
                           choices = monedas_opciones(primero = primero, idioma = hd_idioma(), etiqueta = "codigo"),
                           selected = moneda),
        shiny::textInput(ns("ppm_documento"),   tr("tablas.pasivos.manual.documento"), value = "")
      ),
      shiny::column(6,
        shiny::textInput(ns("ppm_parte"),       tr("tablas.pasivos.manual.parte"), value = val("parte", "")),
        shiny::uiOutput(ns("ppm_parte_suggestions")),
        shiny::textInput(ns("ppm_codigo"),      tr("tablas.pasivos.manual.codigo"),            value = ""),
        hd_numero_input(ns("ppm_importe"),  tr("tablas.pasivos.manual.importe"),
                            formato = "monto", value = val("monto", 0), min = 0),
        shiny::textInput(ns("ppm_referencia"),  tr("tablas.pasivos.manual.referencia"),
                         value = val("referencia", ""))
      )
    ),
    shiny::fluidRow(
      shiny::column(6,
        shiny::dateInput(ns("ppm_fecha"), tr("tablas.pasivos.manual.fecha"),
                         value = hoy_usuario(), weekstart = 1, language = "es")
      ),
      shiny::column(6,
        shiny::textAreaInput(ns("ppm_notas"), tr("tablas.pasivos.manual.notas"), rows = 3,
                             value = val("notas", ""))
      )
    ),
    footer = shiny::tagList(
      shiny::modalButton(tr("tablas.pasivos.manual.cancelar")),
      # No "send to Agenda" option here, deliberately: a provision may never
      # enter Agenda directly (Mouse's rule) -- only its converted derivative
      # item can, via the separate convert-to-comprobante modal.
      shiny::actionButton(ns("ppm_save"), tr("tablas.pasivos.manual.guardar"),
                          class = "btn btn-primary")
    )
  )
}
