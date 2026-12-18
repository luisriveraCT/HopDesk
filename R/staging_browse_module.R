# =============================================================================
# R/staging_browse_module.R
# Manual entry modal for Cobro (CxC) and Pago (CxP).
# Also contains the Abono Parcial modal (partial payment recording).
#
# Public API:
#   show_combined_entry_modal(ledger, sap_data, session)
#     — call from pick_ar / pick_ap observers in app.R (after removeModal())
#
#   show_abono_modal(sap_data, session, empresa_vals)
#     — call from pick_abono observer in app.R (after removeModal())
#
#   setup_abono_browse(input, output, session, sap_data, abonos_db, pagar_hoy_db, current_user,
#                      client_id = NULL, autorizado = function() FALSE)
#     — call ONCE inside the server function, at startup; its table is
#       hd_table "abono_parcial" (T25). Returns invisible(list(facturas, tabla)).
# =============================================================================

# ── Show the manual entry modal ───────────────────────────────────────────────
show_combined_entry_modal <- function(ledger, sap_data, session,
                                      empresa_vals = character(0)) {
  # Use empresa_vals (from empresa_sel_rv) as the authoritative source.
  # This prevents stale SAP snapshot Empresa names (generated with an older COMPANY_MAP)
  # from appearing as choices; picking a stale name would cause the manual entry to be
  # silently filtered out by the empresa toggle in the calendar.
  empresas  <- sort(unique(c(empresa_vals)))
  lbl_title <- tr(if (ledger == "AR") "tablas.abono.manual.titulo_ar" else "tablas.abono.manual.titulo_ap")

  showModal(modalDialog(
    title     = lbl_title,
    size      = "l",
    easyClose = TRUE,
    footer    = tagList(
      actionButton("me_cancel", tr("comun.cancelar"), class = "btn btn-secondary"),
      actionButton("me_save",   tr("comun.guardar"),  class = "btn btn-primary"),
      if (ledger == "AP")
        actionButton("me_save_as_provision", tr("tablas.abono.manual.guardar_provision"),
                     style = "background-color:var(--hd-provision);color:var(--hd-texto-inverso);border:none;")
      else NULL
    ),

    manual_entry_tab_content(ledger, empresas, monedas = .monedas_del_libro(sap_data, ledger),
                             base = moneda_base_sesion(session))
  ))
}

# =============================================================================
# Abono Parcial — partial payment recording (hd_table "abono_parcial", T25)
# Rows are staged to Agenda de Hoy (pagar_hoy) as tipo_item="abono"/status="pending".
# Calendar balance deduction only takes effect after explicit "Confirmar pagos"
# in Agenda de Hoy, which writes confirmed rows to abonos_db with status="active".
# The table is the engine's: one row per invoice (id ledger|Empresa|Moneda|
# Documento), checkboxes, groups by Parte + Empresa within each currency,
# search, and the amount typed in its cell (edicion_celda, up to the
# balance; typing ticks the row). What is staged is what it always was.
# =============================================================================

# The invoices the modal offers: the ledger's SAP rows in the window and the
# company / currency filters, by due date, their balance net of CONFIRMED
# abonos (a pending one staged in the Agenda doesn't count yet -- mirrors
# build_ledger_df()'s join in R/data_pipeline.R, found 2026-07-24), and those
# with nothing left to pay dropped. Importe (where the typing starts) is the
# balance. attr(, "motivo"): the dictionary key saying why it came out empty.
abono_facturas <- function(df_src, abonos, ledger, desde, hasta, empresa = "", moneda = "") {
  vacia <- data.frame(id = character(), Parte = character(), Referencia = character(), Documento = character(),
                      Empresa = character(), Moneda = character(), Vence = as.Date(character()),
                      Saldo = numeric(), Importe = numeric(), Codigo = character(), stringsAsFactors = FALSE)
  sale <- function(motivo) { attr(vacia, "motivo") <- motivo; vacia }
  if (is.null(df_src) || !nrow(df_src)) return(sale("tablas.abono.sin_sap"))

  # Abonos etapa 1: the same rule as build_ledger_df() (abonos_por_reflejar(),
  # data_pipeline.R), on the whole ledger before the filters, so "one invoice
  # of that document" means the same here as there. SaldoERP (the ERP's own
  # balance) and the posting date travel to the Agenda row: they become the
  # abono's saldo_erp_ref and fecha_factura.
  df_src <- as.data.frame(df_src, check.names = FALSE, stringsAsFactors = FALSE)
  ab <- abonos_por_reflejar(df_src, abonos, ledger)
  df_src[[".saldo_erp"]] <- df_src[["Saldo vencido"]]
  df_src[["Saldo vencido"]] <- pmax(0, df_src[["Saldo vencido"]] - ab$abono_por_reflejar)

  df <- df_src |>
    dplyr::filter(`Fecha de vencimiento` >= as.Date(desde), `Fecha de vencimiento` <= as.Date(hasta))
  if (nzchar(empresa %||% "")) df <- df |> dplyr::filter(Empresa == empresa)
  if (nzchar(moneda %||% ""))  df <- df |> dplyr::filter(Moneda == moneda)
  df <- df |> dplyr::arrange(`Fecha de vencimiento`)
  if (!nrow(df)) return(sale("tablas.abono.sin_rango"))

  df <- df[df[["Saldo vencido"]] > 0, , drop = FALSE]
  if (!nrow(df)) return(sale("tablas.abono.sin_saldo"))

  col  <- function(n) if (n %in% names(df)) as.character(df[[n]]) else rep("", nrow(df))
  doc  <- col("Documento"); doc[is.na(doc)] <- ""
  ref  <- col("Factura");   ref[is.na(ref) | !nzchar(ref)] <- doc[is.na(ref) | !nzchar(ref)]
  cod  <- col(if (ledger == "AR") "Código de cliente" else "Código de proveedor"); cod[is.na(cod)] <- ""
  id   <- paste(ledger, col("Empresa"), col("Moneda"), doc, sep = "|")
  n    <- stats::ave(seq_along(id), id, FUN = seq_along)
  id[n > 1L] <- paste0(id[n > 1L], "#", n[n > 1L])
  data.frame(id = id, Parte = col("Parte"), Referencia = ref, Documento = doc, Empresa = col("Empresa"),
             Moneda = col("Moneda"), Vence = as.Date(df[["Fecha de vencimiento"]]),
             Saldo = df[["Saldo vencido"]], Importe = df[["Saldo vencido"]], Codigo = cod,
             SaldoERP = df[[".saldo_erp"]],
             FechaFactura = if ("Fecha de contabilización" %in% names(df))
                              as.Date(df[["Fecha de contabilización"]]) else as.Date(NA),
             stringsAsFactors = FALSE)
}

.ab_columnas <- function() list(
  col_texto("Parte", "tablas.abono.col.parte"),
  col_texto("Referencia", "tablas.abono.col.referencia", recorte = FALSE),
  col_texto("Documento", "tablas.abono.col.documento", recorte = FALSE, opcional = TRUE),
  col_empresa("Empresa", "tablas.abono.col.empresa"),
  col_fecha("Vence", "tablas.abono.col.vence"),
  col_dinero("Saldo", "tablas.abono.col.saldo", sumar = FALSE),
  col_dinero("Importe", "tablas.abono.col.importe",
             editable = list(min = 0, max = "Saldo", aviso = "tablas.abono.mayor_saldo")))

# ── Show the abono modal ──────────────────────────────────────────────────────
# The server's filters (they change what is read, T13 P5) above the table;
# "Enviar a Agenda" in the footer. Search, groups and collapsing are the
# engine's.
show_abono_modal <- function(sap_data, session, empresa_vals) {
  today <- hoy_usuario()
  campo <- function(etiqueta, control) div(tags$label(etiqueta, class = "form-label mb-0 small text-muted"), control)
  todas <- stats::setNames("", tr("tablas.abono.todas"))
  showModal(hd_modal(
    titulo = tr("tablas.abono.titulo"),
    encabezado = div(class = "d-flex flex-wrap gap-2 align-items-end",
      campo(tr("tablas.abono.tipo"),
            selectInput("ab_ledger", NULL, selected = "AP", width = "115px",
                        choices = stats::setNames(c("AP", "AR"), c(tr("tablas.abono.tipo_ap"), tr("tablas.abono.tipo_ar"))))),
      campo(tr("tablas.abono.desde"),
            dateInput("ab_desde", NULL, value = today - 15, weekstart = 1, language = "es", width = "130px")),
      campo(tr("tablas.abono.hasta"),
            dateInput("ab_hasta", NULL, value = today + 15, weekstart = 1, language = "es", width = "130px")),
      campo(tr("tablas.abono.empresa"),
            selectInput("ab_empresa", NULL, choices = c(todas, sort(unique(empresa_vals))), selected = "", width = "200px")),
      campo(tr("tablas.abono.moneda"),
            # Only the currencies the invoices have, the base first (T39).
            selectInput("ab_moneda", NULL, selected = "", width = "100px",
                        choices = c(todas, monedas_para_filtrar(
                          monedas_de_sap(tryCatch(sap_data(), error = function(e) NULL)),
                          moneda_base_sesion(session)))))),
    pie = div(class = "d-flex justify-content-between align-items-center w-100",
      div(tags$span(class = "badge bg-warning text-dark", tr("tablas.abono.insignia")),
          tags$small(class = "text-muted ms-2", tr("tablas.abono.nota"))),
      actionButton("ab_stage", tr("tablas.abono.enviar"), class = "btn btn-primary")),
    hd_table_ui("ab_tabla", alto = "ventana")
  ))
}

# ── Server-side setup — call ONCE inside server() ────────────────────────────
setup_abono_browse <- function(input, output, session,
                                sap_data, abonos_db, pagar_hoy_db, current_user,
                                client_id = NULL, autorizado = function() FALSE) {

  # The filters live in the modal; before it opens (or while it isn't
  # there) they take the modal's defaults.
  facturas <- reactive({
    ledger <- input$ab_ledger %||% "AP"
    sap    <- sap_data()
    abono_facturas(if (ledger == "AR") sap$AR else sap$AP, abonos_db(), ledger,
                   desde   = input$ab_desde %||% (hoy_usuario() - 15),   # T131 B11
                   hasta   = input$ab_hasta %||% (hoy_usuario() + 15),
                   empresa = input$ab_empresa %||% "", moneda = input$ab_moneda %||% "")
  })

  tabla <- hd_table_server("ab_tabla", tabla = "abono_parcial", datos = facturas, columnas = .ab_columnas(),
    piezas = c("casillas", "edicion_celda"),
    # The base's section first, then by number of invoices (T39).
    secciones = list(list(campo = "Moneda", orden = function()
      monedas_para_filtrar(facturas()$Moneda, moneda_base_sesion(session)))),
    grupo = c("Empresa", "Parte"),
    aviso = reactive({ m <- attr(facturas(), "motivo"); if (is.null(m)) NULL else tr(m) }),
    vacio = "tablas.abono.vacio")

  # Stage abono rows to pagar_hoy ONLY — no immediate abonos_db write.
  # Calendar reduction takes effect only when "Confirmar pagos" in Agenda de Hoy
  # writes confirmed rows to abonos_db with status = "active".
  observeEvent(input$ab_stage, {
   if (!isTRUE(autorizado())) return()
   tryCatch({
    df  <- facturas()
    sel <- tabla$seleccion()
    filas <- df[df$id %in% sel, , drop = FALSE]
    if (!nrow(filas)) {
      showNotification(tr("tablas.abono.sin_seleccion"), type = "warning", duration = 4)
      return()
    }
    # The amount typed in the row's cell; a row not typed in pays its balance.
    ed <- tabla$ediciones()
    importe <- filas$Saldo
    k <- match(filas$id, as.character(ed$id))
    importe[!is.na(k)] <- suppressWarnings(as.numeric(ed$valor[k[!is.na(k)]]))

    ledger <- input$ab_ledger %||% "AP"
    # Read fresh from S3 first (safe_load_pagar_hoy -- mode-aware, found
    # 2026-07-25); a stale base here would silently drop another session's
    # concurrent stage/unstage. A failed read saves nothing: the session's
    # copy is never the base (it was until T25, as in Vencidos / the lupa
    # until T23); the error says so and the session and the modal stay.
    ph <- tryCatch(safe_load_pagar_hoy(username = current_user(), client_id = client_id()),
                   error = function(e) NULL)
    if (is.null(ph)) {
      showNotification(tr("tablas.abono.error_leer"), type = "error", duration = 8)
      return()
    }
    ph_base <- ph   # CM09: the save applies only the accepted rows on S3 (A2)

    # The browser only warns (the cell turns red); the server checks again,
    # against ITS balance at the click (net of confirmed abonos), never the
    # one a browser says (T25 C2: it trusted data-saldo).
    acepta <- !is.na(importe) & importe > 0 & importe <= filas$Saldo + 1e-6
    rejected <- filas$Referencia[!acepta]
    accepted <- filas[acepta, , drop = FALSE]
    importe  <- importe[acepta]

    if (nrow(accepted)) {
      for (i in seq_len(nrow(accepted))) {
        new_row <- tibble::tibble(
          id        = uuid::UUIDgenerate(),
          ledger    = ledger,
          Empresa   = accepted$Empresa[i],
          Moneda    = accepted$Moneda[i],
          Documento = accepted$Documento[i],
          Parte     = accepted$Parte[i],
          Codigo    = trimws(accepted$Codigo[i]),
          tipo_item = "abono",
          Importe   = importe[i],
          # The invoice's real due date, not the staging date (found
          # 2026-07-24: this always showed "today" in Agenda de Hoy).
          FechaVenc = accepted$Vence[i],
          staged_by = current_user(),
          staged_at = Sys.time(),
          status    = "pending",
          source    = "manual",
          # Abonos etapa 1: the invoice's identity and what the ERP owed now.
          fecha_factura = accepted$FechaFactura[i],
          saldo_erp_ref = accepted$SaldoERP[i]
        )
        ph <- upsert_pagar_hoy(ph, new_row, keys = "id")
      }

      # Rule 17: a save that failed never says "enviados", never logs a
      # success and never closes the modal; the session's copy changes only
      # once S3 has it.
      guardado <- tryCatch({
        save_pagar_hoy(ph, current_user(), client_id = client_id(), base = ph_base)
        TRUE
      }, error = function(e) {
        showNotification(tr("tablas.abono.error_guardar", error = conditionMessage(e)), type = "error", duration = 8)
        FALSE
      })
      if (!guardado) return()
      pagar_hoy_db(ph)

      n <- nrow(accepted)
      showNotification(tr_n("tablas.abono.enviados", n), type = "message", duration = 4)
      tryCatch(
        log_action(
          user        = tryCatch(current_user(), error = function(e) "system"),
          module      = "staging_browse",
          action      = "enviar_abonos_a_agenda",
          description = paste0(n, if (n == 1L) " abono enviado" else " abonos enviados", " a Agenda de hoy"),
          metadata    = list(n = n, ledger = ledger),
          client_id             = tryCatch(client_id(), error = function(e) NULL),
          # T180: the actor's home, from the session (app.R), never a NULL
          # (that made a client user's row "staff inside" on the shared deployment).
          viewer_home_client_id = tryCatch(shiny::isolate(session$userData$hd_cliente_casa()), error = function(e) NULL)
        ),
        error = function(e) NULL
      )
    }

    if (length(rejected))
      showNotification(tr_n("tablas.abono.rechazados", length(rejected), facturas = paste(rejected, collapse = ", ")),
                       type = "warning", duration = 6)

    if (nrow(accepted)) {
      tabla$limpiar_ediciones()
      removeModal()
    }
   }, error = function(e) {
     warning("[AB_STAGE] observer failed: ", conditionMessage(e))
     showNotification(tr("tablas.abono.error"), type = "error", duration = 8)
   })
  }, ignoreInit = TRUE)

  invisible(list(facturas = facturas, tabla = tabla))
}
