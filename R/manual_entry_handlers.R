# =============================================================================
# R/manual_entry_handlers.R
# =============================================================================

# Returns the UI content (form rows + JS) for the manual entry modal.
# Used by show_combined_entry_modal() in staging_browse_module.R.
# The currencies of one ledger's SAP documents (AR or AP), one per document;
# nothing when the snapshot is not there.
.monedas_del_libro <- function(sap_data, ledger) {
  df <- tryCatch(sap_data()[[ledger]], error = function(e) NULL)
  if (is.data.frame(df) && "Moneda" %in% names(df)) as.character(df$Moneda) else character()
}

# `monedas`: the ledger's documents' currencies; the selector offers them
# first (the base on top), then the whole catalog (monedas fase 3, T39).
manual_entry_tab_content <- function(ledger, empresas, monedas = character(),
                                     base = moneda_base_sesion()) {
  party_lbl  <- tr(if (ledger == "AR") "tablas.manual.cliente" else "tablas.manual.proveedor")
  codigo_lbl <- tr(if (ledger == "AR") "tablas.manual.codigo_cliente" else "tablas.manual.codigo_proveedor")
  agregar_lbl <- tr("tablas.manual.agregar_agenda")
  tagList(
    fluidRow(
      column(6,
        selectInput("me_empresa",  tr("tablas.manual.empresa"),  choices = empresas,
                    selected = empresas[1]),
        selectInput("me_moneda",   tr("tablas.manual.moneda"),   choices = monedas_para_capturar(monedas, base),
                    selected = base),
        textInput("me_documento",  tr("tablas.manual.documento"), value = ""),
        textInput("me_factura",    tr("comun.concepto"),     value = "")
      ),
      column(6,
        textInput("me_parte",      party_lbl,                     value = ""),
        uiOutput("me_prov_suggestions"),
        textInput("me_codigo",     codigo_lbl, value = ""),
        hd_numero_input("me_importe", tr("tablas.manual.importe"), formato = "monto", value = 0, min = 0)
      )
    ),
    fluidRow(
      column(6,
        dateInput("me_fecha", tr("tablas.manual.fecha_venc"),
                  value = hoy_usuario(), weekstart = 1, language = "es")
      ),
      column(6,
        textAreaInput("me_notas", tr("tablas.manual.notas"), rows = 3, value = "")
      )
    ),
    div(class = "mt-3",
      div(class = "mb-2",
        hd_boton("me_agenda_toggle",   # T107: a toggle in the browser only (HD_BOTONES_SIN_ESPERA)
          label = agregar_lbl,
          class = "btn btn-sm btn-outline-success",
          espera = "no"
        )
      ),
      div(
        tags$span(class = "badge bg-warning text-dark", paste0("\u270e ", tr("tablas.manual.entrada_manual"))),
        tags$small(class = "text-muted ms-2", tr("tablas.manual.solo_app"))
      )
    ),
    tags$script(HTML(paste0("
      var meTxt = ", jsonlite::toJSON(list(on = paste0("\u2713 ", tr("tablas.manual.en_agenda")), off = agregar_lbl),
                                      auto_unbox = TRUE), ";
      Shiny.setInputValue('me_agenda_active', false, {priority: 'event'});
      $(document).off('click.meagenda').on('click.meagenda', '#me_agenda_toggle', function() {
        var $b = $(this);
        var nowActive = !$b.data('me-active');
        $b.data('me-active', nowActive);
        Shiny.setInputValue('me_agenda_active', nowActive, {priority: 'event'});
        if (nowActive) {
          $b.removeClass('btn-outline-success').addClass('btn-success')
            .text(meTxt.on);
        } else {
          $b.removeClass('btn-success').addClass('btn-outline-success')
            .text(meTxt.off);
        }
      });
    ")))
  )
}

# Opens the manual-entry form pre-filled for editing an existing row.
# Sets active_entry_ledger and stores the edit id in session$userData so
# the me_save observer in app.R can distinguish insert from update.
manual_edit_handlers <- function(input, output, session,
                                  existing_row, sap_data, manual_inv,
                                  current_user, active_entry_ledger,
                                  empresa_vals = NULL) {
  ledger <- existing_row$ledger %||% active_entry_ledger()
  if (is.null(ledger)) return()

  # Use empresa_vals (from company_map_rv) when available so choices are always
  # consistent with the empresa_sel filter; fall back to the session's SAP values
  # (never the global COMPANY_MAP, which can hold another client's companies).
  empresas <- if (!is.null(empresa_vals) && length(empresa_vals)) {
    sort(unique(empresa_vals))
  } else {
    ar <- sap_data()$AR
    ap <- sap_data()$AP
    sort(unique(c(
      if (!is.null(ar) && "Empresa" %in% names(ar)) ar$Empresa else character(),
      if (!is.null(ap) && "Empresa" %in% names(ap)) ap$Empresa else character()
    )))
  }
  party_lbl  <- tr(if (ledger == "AR") "tablas.manual.cliente" else "tablas.manual.proveedor")
  codigo_lbl <- tr(if (ledger == "AR") "tablas.manual.codigo_cliente" else "tablas.manual.codigo_proveedor")

  active_entry_ledger(ledger)
  session$userData[["me_edit_id"]] <- existing_row$id %||% ""

  showModal(modalDialog(
    title     = tr("tablas.manual.editar", libro = ledger),
    size      = "l",
    easyClose = TRUE,
    footer = tagList(
      actionButton("me_cancel", tr("comun.cancelar"), class = "btn btn-secondary"),
      actionButton("me_save",   tr("comun.guardar"),  class = "btn btn-primary")
    ),
    fluidRow(
      column(6,
        selectInput("me_empresa",  tr("tablas.manual.empresa"),  choices = empresas,
                    selected = existing_row$Empresa %||% empresas[1]),
        selectInput("me_moneda",   tr("tablas.manual.moneda"),
                    choices  = monedas_para_capturar(c(existing_row$Moneda, .monedas_del_libro(sap_data, ledger)),
                                                     moneda_base_sesion(session)),
                    selected = existing_row$Moneda %||% moneda_base_sesion(session)),
        textInput("me_documento",  tr("tablas.manual.documento"),
                  value = existing_row$Documento %||% ""),
        textInput("me_factura",    tr("comun.concepto"),
                  value = existing_row$Factura %||% "")
      ),
      column(6,
        textInput("me_parte",  party_lbl,
                  value = existing_row$Parte %||% ""),
        uiOutput("me_prov_suggestions"),
        textInput("me_codigo", codigo_lbl,
                  value = existing_row$Codigo %||% ""),
        hd_numero_input("me_importe", tr("tablas.manual.importe"), formato = "monto",
                        value = existing_row$Importe %||% 0, min = 0)
      )
    ),
    fluidRow(
      column(6,
        dateInput("me_fecha", tr("tablas.manual.fecha_venc"),
                  value     = tryCatch(
                    as.Date(existing_row[["Fecha de vencimiento"]]),
                    error = function(e) hoy_usuario()),
                  weekstart = 1, language = "es")
      ),
      column(6,
        textAreaInput("me_notas", tr("tablas.manual.notas"), rows = 3,
                      value = existing_row$Notas %||% "")
      )
    ),
    div(class = "mt-2",
      tags$span(class = "badge bg-info text-dark", paste0("\u270e ", tr("tablas.manual.editando"))),
      tags$small(class = "text-muted ms-2", tr("tablas.manual.solo_app"))
    )
  ))
}
