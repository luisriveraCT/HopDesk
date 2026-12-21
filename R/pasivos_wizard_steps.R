# =============================================================================
# R/pasivos_wizard_steps.R
# Stage 4: Step UI builders for the pasivos wizard.
# Each function returns a tagList rendered inside the wizard modal.
# All IDs are prefixed "pwiz_" (root-level, not module-namespaced).
# =============================================================================

# ── Step indicator ─────────────────────────────────────────────────────────────
# Returns a horizontal Bootstrap-pill breadcrumb for the wizard steps.
# Past steps are clickable (actionLink), future steps are muted, current is filled.
pasivos_wizard_step_indicator <- function(current_step_id, all_step_ids, all_step_labels) {
  n <- length(all_step_ids)
  cur_idx <- match(current_step_id, all_step_ids)
  if (is.na(cur_idx)) cur_idx <- 1L

  pills <- lapply(seq_len(n), function(i) {
    lbl <- all_step_labels[i]
    sid <- all_step_ids[i]
    if (i < cur_idx) {
      # Past — clickable
      shiny::tags$span(
        class = "badge rounded-pill border border-primary text-primary me-1",
        style = "cursor:pointer; font-size:11px; padding:5px 10px;",
        onclick = sprintf(
          "Shiny.setInputValue('pwiz_goto_step', '%s', {priority:'event'})", sid),
        lbl
      )
    } else if (i == cur_idx) {
      # Current — filled
      shiny::tags$span(
        class = "badge rounded-pill bg-primary me-1",
        style = "font-size:11px; padding:5px 10px;",
        lbl
      )
    } else {
      # Future — muted
      shiny::tags$span(
        class = "badge rounded-pill bg-secondary bg-opacity-25 text-muted me-1",
        style = "font-size:11px; padding:5px 10px;",
        lbl
      )
    }
  })

  shiny::div(
    class = "d-flex flex-wrap align-items-center mb-3 pb-2 border-bottom",
    pills
  )
}

# ── Labels from the dictionary ────────────────────────────────────────────────
# A choices vector whose labels are tablas.pasivos.pasos.<prefijo>.<value>.
.wiz_opciones <- function(prefijo, valores)
  stats::setNames(valores, vapply(valores, function(v) tr(paste0("tablas.pasivos.pasos.", prefijo, ".", v)), ""))
.wiz_mayus <- function(s) paste0(toupper(substr(s, 1, 1)), substring(s, 2))
# Weekdays 1 (Monday) .. 7 and months 1..12, capitalised as a choice label.
.wiz_dias_semana <- function()
  stats::setNames(1:7, .wiz_mayus(vapply(1:7, function(i) tr(paste0("comun.dia.", i)), "")))
.wiz_meses <- function()
  stats::setNames(1:12, .wiz_mayus(vapply(1:12, function(i) tr(paste0("tablas.periodo.mes_largo.", i)), "")))

# ── Steps per category ─────────────────────────────────────────────────────────
.wiz_steps_for <- function(categoria) {
  switch(categoria %||% "",
    regular    = list(
      ids    = c("categoria", "detalles", "recurrencia", "revision"),
      labels = .wiz_paso_nombres(c("categoria", "detalles", "recurrencia", "revision"))
    ),
    financiero = list(
      ids    = c("categoria", "detalles", "terminos", "cargos", "revision"),
      labels = .wiz_paso_nombres(c("categoria", "detalles", "terminos", "cargos", "revision"))
    ),
    tarjeta    = list(
      ids    = c("categoria", "detalles", "recurrencia", "revision"),
      labels = .wiz_paso_nombres(c("categoria", "detalles", "configuracion", "revision"))
    ),
    # Default (no category chosen yet): 4-step layout
    list(
      ids    = c("categoria", "detalles", "recurrencia", "revision"),
      labels = .wiz_paso_nombres(c("categoria", "detalles", "detalles2", "revision"))
    )
  )
}

.wiz_paso_nombres <- function(claves)
  unname(vapply(claves, function(k) tr(paste0("tablas.pasivos.pasos.paso.", k)), ""))

# ── Error callout helper ──────────────────────────────────────────────────────
# The input ids a validation error is about (T63): "pwiz_<field>" by default;
# the rate's error is about any of its inputs.
.WIZ_ERROR_CAMPOS <- list(
  tasa_actual = c("pwiz_tasa_anual", "pwiz_tasa_periodo", "pwiz_tasa_tipo", "pwiz_tasa_spread",
                  "pwiz_tasa_fetched")
)
.wiz_error_campos <- function(clave) {
  ids <- .WIZ_ERROR_CAMPOS[[clave]]
  if (is.null(ids)) ids <- paste0("pwiz_", sub("^impuesto_", "imp_", clave))   # impuesto_valor_2 -> pwiz_imp_valor_2
  paste(ids, collapse = " ")
}

# The errors of the last Siguiente. Each line names its fields' input ids
# (data-campos): when the user changes one of them the browser hides that line,
# and the box once it is empty (T63: Luis typed the principal after an empty
# Siguiente and the box still said "El principal debe ser mayor que cero"). Not
# redrawn from the server: that would redraw the step from the draft and wipe
# what is being typed.
.wiz_error_box <- function(errors) {
  if (!length(errors)) return(NULL)
  claves <- names(errors) %||% rep("", length(errors))
  shiny::tagList(
    shiny::div(
      class = "alert alert-danger py-2 mb-3 pwiz-errores",
      shiny::tags$ul(
        class = "mb-0 ps-3",
        lapply(seq_along(errors), function(i)
          shiny::tags$li(`data-campos` = if (nzchar(claves[i])) .wiz_error_campos(claves[i]) else NULL,
                         unlist(errors[[i]], use.names = FALSE)))
      )
    ),
    shiny::tags$script(shiny::HTML(paste0(
      "$(document).off('input.pwizerr change.pwizerr').on('input.pwizerr change.pwizerr', '.modal input, .modal select', function () {",
      "  var id = this.id || this.name; if (!id) return;",
      "  $('.pwiz-errores li[data-campos]').filter(function () { return (' ' + $(this).attr('data-campos') + ' ').indexOf(' ' + id + ' ') >= 0; }).hide();",
      "  $('.pwiz-errores').each(function () { if (!$(this).find('li:visible').length) $(this).hide(); });",
      "});")))
  )
}

# ── Step 1: Categoría ──────────────────────────────────────────────────────────
pasivos_step_ui_categoria <- function(draft, errors = list()) {
  cur <- draft$categoria %||% ""
  cur_flavor <- draft$flavor %||% ""

  card <- function(value, title, desc, selected) {
    cls <- if (identical(selected, value))
      "card mb-2 border-primary shadow-sm"
    else
      "card mb-2 border"
    shiny::div(
      class = cls, style = "cursor:pointer;",
      onclick = sprintf(
        "document.getElementById('pwiz_categoria_%s').click()", value),
      shiny::div(
        class = "card-body py-2 px-3 d-flex align-items-start gap-2",
        shiny::tags$input(
          type  = "radio", name  = "pwiz_categoria_radio",
          id    = sprintf("pwiz_categoria_%s", value),
          value = value,
          checked = if (identical(cur, value)) NA else NULL,
          style = "margin-top:3px; flex-shrink:0;",
          onchange = sprintf(
            "Shiny.setInputValue('pwiz_categoria', '%s', {priority:'event'})", value)
        ),
        shiny::div(
          shiny::tags$strong(title),
          shiny::tags$div(class = "text-muted small", desc)
        )
      )
    )
  }

  shiny::tagList(
    .wiz_error_box(errors),
    shiny::tags$p(class = "fw-semibold mb-2", tr("tablas.pasivos.pasos.que_tipo")),
    card("regular",    tr("tablas.pasivos.pasos.cat.regular"), tr("tablas.pasivos.pasos.cat_ayuda.regular"), cur),
    card("financiero", tr("tablas.pasivos.pasos.cat.financiero"), tr("tablas.pasivos.pasos.cat_ayuda.financiero"), cur),
    card("tarjeta",    tr("tablas.pasivos.pasos.cat.tarjeta"), tr("tablas.pasivos.pasos.cat_ayuda.tarjeta"), cur),

    # Hidden Shiny input that holds the value
    shiny::tags$div(
      style = "display:none;",
      shiny::textInput("pwiz_categoria", NULL, value = cur)
    ),

    # Sub-question for financiero flavor
    shiny::conditionalPanel(
      condition = "input.pwiz_categoria == 'financiero'",
      shiny::div(
        class = "mt-3 p-3 bg-light rounded",
        shiny::tags$p(class = "fw-semibold mb-2",
                      tr("tablas.pasivos.pasos.instrumento")),
        shiny::radioButtons(
          "pwiz_flavor", NULL,
          choices = .wiz_opciones("flavor", c("credito_simple", "arrendamiento", "arrendamiento_puro",
                                              "linea_revolvente", "otro")),
          selected = if (nzchar(cur_flavor)) cur_flavor else "credito_simple"
        )
      )
    )
  )
}

# ── Step 2: Detalles ───────────────────────────────────────────────────────────
pasivos_step_ui_detalles <- function(draft, empresa_choices = character(),
                                      existing_subcats = character(),
                                      errors = list(), base = MONEDA_BASE_OMISION, primero = base) {
  cat <- draft$categoria %||% "regular"

  subcat_choices <- sort(unique(c(
    "servicios", "renta", "credito_simple", "arrendamiento",
    "linea_revolvente", "tarjeta_credito", "impuestos", "otro",
    existing_subcats
  )))

  shiny::tagList(
    .wiz_error_box(errors),
    shiny::fluidRow(
      shiny::column(6,
        shiny::textInput("pwiz_nombre", tr("tablas.pasivos.pasos.nombre"),
                         value = draft$nombre %||% "",
                         placeholder = tr("tablas.pasivos.pasos.nombre_marcador")),
        # T105: what it finances or pays; one short line (PASIVOS_OBJETO_MAX)
        shiny::tagAppendAttributes(
          shiny::textInput("pwiz_objeto", tr("tablas.pasivos.objeto.etiqueta"),
                           value = draft$objeto %||% "",
                           placeholder = tr("tablas.pasivos.objeto.marcador")),
          maxlength = PASIVOS_OBJETO_MAX, .cssSelector = "input"),
        shiny::tags$small(class = "text-muted d-block mb-3",
                          tr("tablas.pasivos.objeto.ayuda", max = PASIVOS_OBJETO_MAX)),
        shiny::selectInput("pwiz_empresa", tr("tablas.pasivos.pasos.empresa"),
                           choices  = empresa_choices,
                           selected = draft$empresa %||% (empresa_choices[1] %||% "")),
        shiny::textInput("pwiz_parte", tr("tablas.pasivos.pasos.parte"),
                         value = draft$parte %||% "",
                         placeholder = tr("tablas.pasivos.pasos.parte_marcador")),
        shiny::uiOutput("pwiz_parte_suggestions"),
        shiny::textInput("pwiz_codigo_parte", tr("tablas.pasivos.pasos.codigo_parte"),
                         value = draft$codigo_parte %||% ""),
        shiny::textInput("pwiz_referencia_default", tr("tablas.pasivos.asistente.concepto_plantilla"),
                         value = draft$referencia_default %||% "",
                         placeholder = tr("tablas.pasivos.pasos.referencia_marcador")),
        shiny::textInput("pwiz_documento_template", tr("tablas.pasivos.pasos.documento"),
                         value = draft$documento_template %||% "",
                         placeholder = tr("tablas.pasivos.pasos.documento_marcador"))
      ),
      shiny::column(6,
        shiny::selectizeInput("pwiz_subcategoria", tr("tablas.pasivos.pasos.subcategoria"),
                              choices  = subcat_choices,
                              selected = draft$subcategoria %||% "",
                              options  = list(create = TRUE,
                                             placeholder = tr("tablas.pasivos.pasos.subcategoria_marcador"))),
        shiny::selectInput("pwiz_moneda_pago", tr("tablas.pasivos.pasos.moneda_pago"),
                           choices  = monedas_opciones(primero = primero, idioma = hd_idioma()),
                           selected = draft$moneda_pago %||% base),
        shiny::tags$div(
          class = "mb-3",
          shiny::tags$small(class = "text-muted",
            tr("tablas.pasivos.pasos.moneda_pago_ayuda"))
        ),
        shiny::selectInput("pwiz_cotizado_en", tr("tablas.pasivos.pasos.cotizado_en"),
                           choices  = c(stats::setNames("", tr("tablas.pasivos.pasos.misma_que_pago")), monedas_opciones(primero = primero, idioma = hd_idioma())),
                           selected = draft$cotizado_en %||% "")
      )
    ),
    # T71: the liability's note; every provision (and its payment) inherits it.
    shiny::textAreaInput("pwiz_notas", tr("tablas.pasivos.nota.etiqueta"), value = draft$notas %||% "",
                         rows = 2, width = "100%", placeholder = tr("tablas.pasivos.nota.marcador")),
    shiny::tags$small(class = "text-muted d-block mb-2", tr("tablas.pasivos.nota.ayuda")),

    # Tarjeta-only fields
    if (identical(cat, "tarjeta")) {
      shiny::div(
        class = "mt-2 p-3 bg-light rounded",
        shiny::tags$p(class = "fw-semibold mb-2", tr("tablas.pasivos.pasos.tarjeta_datos")),
        shiny::fluidRow(
          shiny::column(4,
            hd_numero_input("pwiz_tarjeta_closing_day", tr("tablas.pasivos.pasos.dia_corte"),
                                formato = "entero", value = draft$tarjeta_closing_day %||% 28L,
                                min = 1, max = 31, step = 1)
          ),
          shiny::column(4,
            hd_numero_input("pwiz_tarjeta_due_day", tr("tablas.pasivos.pasos.dia_vencimiento"),
                                formato = "entero", value = draft$tarjeta_due_day %||% 15L,
                                min = 1, max = 31, step = 1)
          ),
          shiny::column(4,
            hd_numero_input("pwiz_tarjeta_credit_limit", tr("tablas.pasivos.pasos.limite_credito"),
                                formato = "monto", value = draft$tarjeta_credit_limit %||% NA_real_,
                                min = 0)
          )
        )
      )
    } else NULL
  )
}

# ── T70: the optional end date (regular and tarjeta) ─────────────────────────
# Blank = no end; the line under it says what that means (pwiz_fecha_fin_ayuda,
# drawn by the server as the date changes).
pasivos_fin_ui <- function(draft) {
  fin <- tryCatch(as.Date(draft$fecha_fin %||% NA), error = function(e) as.Date(NA))
  shiny::div(class = "mt-3",
    suppressWarnings(shiny::dateInput("pwiz_fecha_fin", tr("tablas.pasivos.fin.etiqueta"),
                                      value = if (is.na(fin)) NA else fin, weekstart = 1, language = "es")),
    shiny::uiOutput("pwiz_fecha_fin_ayuda"))
}

# ── Step 3a: Recurrencia (regular) ────────────────────────────────────────────
pasivos_step_ui_recurrencia_regular <- function(draft, errors = list()) {
  rt <- draft$recurrence_type %||% "monthly_day"
  rp <- draft$recurrence_params %||% list()

  shiny::tagList(
    .wiz_error_box(errors),
    shiny::fluidRow(
      shiny::column(6,
        shiny::selectInput("pwiz_periodicidad", tr("tablas.pasivos.pasos.periodicidad"),
          choices = .wiz_opciones("periodicidad", c("monthly_day", "monthly_nth_weekday", "biweekly", "weekly",
                                                    "interval_days", "bimestral", "quarterly", "yearly", "custom")),
          selected = rt
        ),
        shiny::dateInput("pwiz_fecha_inicio", tr("tablas.pasivos.pasos.fecha_inicio"),
                         value     = draft$fecha_inicio %||% hoy_usuario(),
                         weekstart = 1, language = "es"),
        pasivos_fin_ui(draft)   # T70
      ),
      shiny::column(6,
        # Dynamic sub-fields depend on periodicidad — rendered by server
        shiny::uiOutput("pwiz_periodicidad_subfields"),

        # Amount section
        shiny::div(
          class = "mt-3 p-3 bg-light rounded",
          shiny::tags$p(class = "fw-semibold mb-2 small", tr("tablas.pasivos.pasos.monto")),
          shiny::conditionalPanel(
            condition = "input.pwiz_cotizado_en !== ''",
            hd_numero_input("pwiz_amount_cotizado",
                                shiny::uiOutput("pwiz_cotizado_label"),
                                formato = "monto", value = draft$amount_default_cot %||% NA_real_,
                                min = 0)
          ),
          shiny::div(
            class = "d-flex align-items-center gap-2",
            shiny::div(class = "flex-grow-1",
              hd_numero_input("pwiz_amount_default", tr("tablas.pasivos.pasos.monto_pagar"),
                                  formato = "monto", value = draft$amount_default %||% NA_real_,
                                  min = 0)
            ),
            shiny::div(
              style = "padding-top:24px;",
              shiny::uiOutput("pwiz_amount_auto_badge")
            )
          ),
          shiny::uiOutput("pwiz_fx_info")
        )
      )
    )
  )
}

# ── Step 3b: Configuración mensual (tarjeta) ──────────────────────────────────
pasivos_step_ui_recurrencia_tarjeta <- function(draft, errors = list()) {
  src <- draft$tarjeta_provision_source %||% "registered_expenses"

  shiny::tagList(
    .wiz_error_box(errors),
    shiny::tags$p(class = "fw-semibold mb-2", tr("tablas.pasivos.pasos.origen")),
    shiny::radioButtons(
      "pwiz_tarjeta_provision_source",
      NULL,
      choices = .wiz_opciones("origen", c("registered_expenses", "average_12m", "manual")),
      selected = src
    ),
    shiny::tags$small(class = "text-muted d-block mb-3",
      shiny::conditionalPanel(
        condition = "input.pwiz_tarjeta_provision_source == 'registered_expenses'",
        tr("tablas.pasivos.pasos.origen_ayuda.registered_expenses")
      ),
      shiny::conditionalPanel(
        condition = "input.pwiz_tarjeta_provision_source == 'average_12m'",
        tr("tablas.pasivos.pasos.origen_ayuda.average_12m")
      ),
      shiny::conditionalPanel(
        condition = "input.pwiz_tarjeta_provision_source == 'manual'",
        tr("tablas.pasivos.pasos.origen_ayuda.manual")
      )
    ),
    shiny::conditionalPanel(
      condition = "input.pwiz_tarjeta_provision_source == 'manual'",
      hd_numero_input("pwiz_amount_default",
                          tr("tablas.pasivos.pasos.monto_base"),
                          formato = "monto", value = draft$amount_default %||% NA_real_,
                          min   = 0)
    ),
    pasivos_fin_ui(draft)   # T70
  )
}

# ── Step 3: Dispatcher ─────────────────────────────────────────────────────────
pasivos_step_ui_recurrencia <- function(draft, errors = list()) {
  if (identical(draft$categoria, "tarjeta"))
    pasivos_step_ui_recurrencia_tarjeta(draft, errors)
  else
    pasivos_step_ui_recurrencia_regular(draft, errors)
}

# ── Step 4: Términos del crédito (financiero) ─────────────────────────────────
# T115: convencion_omision -- the client's day-count convention, the one a
# NEW liability starts on (a saved one shows its own).
pasivos_step_ui_terminos <- function(draft, errors = list(), convencion_omision = PASIVOS_CONVENCION_OMISION) {
  conv_sel <- if (pasivos_convencion_valida(draft$convencion_dias)) draft$convencion_dias else convencion_omision
  flavor   <- draft$flavor %||% "credito_simple"
  is_puro  <- identical(flavor, "arrendamiento_puro")
  tt       <- draft$tasa_tipo %||% "fija"
  ma       <- draft$metodo_amortizacion %||% "francesa"
  pg       <- as.integer(draft$periodo_gracia %||% 0L)
  if (is.na(pg)) pg <- 0L

  shiny::tagList(
    .wiz_error_box(errors),
    shiny::fluidRow(

      # ── Left column ──────────────────────────────────────────────────────────
      shiny::column(6,
        hd_numero_input("pwiz_principal_original",
                            if (is_puro) tr("tablas.pasivos.pasos.contraprestacion")
                            else tr("tablas.pasivos.pasos.principal"),
                            formato = "monto", value = draft$principal_original %||% NA_real_, min = 0),
        hd_numero_input("pwiz_saldo_capital",
                            tr("tablas.pasivos.pasos.saldo_capital"),
                            formato = "monto", value = draft$saldo_capital %||% NA_real_, min = 0),
        shiny::tags$small(class = "text-muted",
          tr("tablas.pasivos.pasos.saldo_capital_ayuda")),

        shiny::hr(class = "my-2"),

        # ── Período de gracia ───────────────────────────────────────────────
        hd_numero_input("pwiz_periodo_gracia",
                            tr("tablas.pasivos.pasos.gracia"),
                            formato = "entero", value = pg, min = 0, step = 1),
        shiny::tags$small(class = "text-muted d-block",
          if (is_puro)
            tr("tablas.pasivos.pasos.gracia_ayuda_puro")
          else
            tr("tablas.pasivos.pasos.gracia_ayuda")
        ),
        shiny::uiOutput("pwiz_plazo_breakdown"),

        # ── Cuota de gracia personalizada (sólo cuando gracia > 0) ────────
        shiny::conditionalPanel(
          condition = "input.pwiz_periodo_gracia > 0",
          shiny::div(
            class = "mt-2 p-3 bg-light rounded",
            shiny::div(
              class = "d-flex align-items-center gap-2 mb-1",
              shiny::tags$span(class = "fw-semibold small", tr("tablas.pasivos.pasos.cuota_gracia")),
              shiny::tags$span(class = "badge bg-secondary bg-opacity-50 small fw-normal",
                               tr("tablas.pasivos.pasos.opcional"))
            ),
            hd_numero_input(
              "pwiz_monto_gracia",
              NULL,
              formato = "monto", value = draft$monto_gracia %||% NA_real_,
              min   = 0
            ),
            shiny::tags$small(
              class = "text-muted",
              tr("tablas.pasivos.pasos.cuota_gracia_ayuda")
            )
          )
        ),

        shiny::hr(class = "my-2"),

        # ── Tasa (oculta para arrendamiento_puro) ─────────────────────────
        if (!is_puro) {
          shiny::tagList(
            # ── Rate type selector (top) ────────────────────────────────────
            shiny::radioButtons("pwiz_tasa_tipo", tr("tablas.pasivos.pasos.tipo_tasa"),
                                # T63: variable_prime = US Prime Rate (FRED DPRIME)
                                choices = .wiz_opciones("tasa", c("fija", "variable_sofr", "variable_tiie28", "variable_prime")),
                                selected = if (identical(tt, "variable_otro")) "fija" else tt,
                                inline = FALSE),
            if (identical(tt, "variable_otro"))
              shiny::div(class = "alert alert-info small py-2 mt-1",
                tr("tablas.pasivos.pasos.variable_otro_aviso")
              ),

            # ── T115: the day-count convention (as the contract says) ──────
            shiny::div(class = "mb-3",
              shiny::selectInput("pwiz_convencion_dias", tr("tablas.pasivos.convencion.titulo"),
                choices = stats::setNames(PASIVOS_CONVENCIONES,
                  vapply(PASIVOS_CONVENCIONES, function(k) tr(paste0("tablas.pasivos.convencion.opcion.", k)), character(1))),
                selected = conv_sel, width = "100%"),
              shiny::tags$small(class = "text-muted d-block", tr("tablas.pasivos.convencion.ayuda"))),

            # ── Fija: dual annual ↔ per-period inputs ───────────────────────
            shiny::conditionalPanel(
              condition = "input.pwiz_tasa_tipo === 'fija'",
              shiny::div(
                class = "mb-3",
                shiny::tags$label(class = "form-label small fw-semibold",
                                  tr("tablas.pasivos.pasos.tasa_interes")),
                shiny::div(
                  class = "d-flex gap-3",
                  shiny::div(
                    style = "width: 130px;",
                    shiny::tags$small(class = "text-muted d-block mb-1", tr("tablas.pasivos.pasos.anual_pct")),
                    hd_numero_input("pwiz_tasa_anual", NULL,
                                        formato = "tasa", value = draft$tasa_actual %||% NA_real_,
                                        min = 0, step = 0.001)
                  ),
                  shiny::div(
                    class = "d-flex align-items-center",
                    style = "padding-top: 22px; font-size: 18px; color: var(--hd-leg-borde-fuerte-adb5bd);",
                    "⇌"
                  ),
                  shiny::div(
                    style = "width: 130px;",
                    shiny::uiOutput("pwiz_tasa_periodo_label"),
                    hd_numero_input("pwiz_tasa_periodo", NULL,
                                        formato = "tasa", value = {
                                          ta <- draft$tasa_actual %||% NA_real_
                                          f  <- draft$frecuencia_pago %||% "mensual"
                                          p  <- switch(f, mensual=12L, anual=1L, semanal=52L, diaria=365L, 12L)
                                          if (!is.na(ta)) round(.wiz_tasa_periodo(ta, p, conv_sel), 3) else NA_real_
                                        },
                                        min = 0, step = 0.001)
                  )
                ),
                shiny::uiOutput("pwiz_tasa_nota")
              )
            ),

            # ── Variable: fetch widget (Hoy/Ayer + spread + preview) ────────
            shiny::conditionalPanel(
              condition = "input.pwiz_tasa_tipo !== 'fija'",
              shiny::div(
                class = "mb-3",
                shiny::div(style = "display:none;",
                  hd_numero_input("pwiz_tasa_fetched", NULL, formato = "tasa", decimales = 6, value = NA_real_)
                ),
                shiny::uiOutput("pwiz_rate_dia_buttons"),
                hd_numero_input("pwiz_tasa_spread", tr("tablas.pasivos.pasos.sobretasa"),
                                    formato = "tasa", decimales = 2, value = draft$tasa_spread %||% 0, step = 1),   # may be negative (TIIE - 25 bps)
                shiny::uiOutput("pwiz_variable_rate_preview")
              )
            ),

            # ── JS: blur shadow inputs (fire only when user leaves the field)
            shiny::tags$script(shiny::HTML(
              "(function(){
                $(document).off('.pwizrate')
                  .on('focusout.pwizrate','#pwiz_tasa_anual',function(){
                    var v=hdNumero.valor(this);   // T66: never parseFloat on the text
                    if(v!==null) Shiny.setInputValue('pwiz_tasa_anual_blur',v,{priority:'event'});
                  })
                  .on('focusout.pwizrate','#pwiz_tasa_periodo',function(){
                    var v=hdNumero.valor(this);   // T66: never parseFloat on the text
                    if(v!==null) Shiny.setInputValue('pwiz_tasa_periodo_blur',v,{priority:'event'});
                  });
              })();"
            ))
          )
        } else {
          # Hidden inputs so collection code doesn't error on NULL
          shiny::tagList(
            shiny::div(style = "display:none;",
              hd_numero_input("pwiz_tasa_anual",   NULL, formato = "tasa", value = 0, min = 0),
              hd_numero_input("pwiz_tasa_periodo", NULL, formato = "tasa", value = 0, min = 0),
              hd_numero_input("pwiz_tasa_spread",  NULL, formato = "tasa", decimales = 2, value = 0),
              hd_numero_input("pwiz_tasa_fetched", NULL, formato = "tasa", decimales = 6, value = NA_real_),
              shiny::radioButtons("pwiz_tasa_tipo",    NULL,
                                  choices = c("fija"), selected = "fija")
            ),
            shiny::div(class = "alert alert-info small py-2 mb-0",
              shiny::tags$strong(tr("tablas.pasivos.pasos.puro_titulo")), " ",
              tr("tablas.pasivos.pasos.puro_texto")
            )
          )
        }
      ),

      # ── Right column ─────────────────────────────────────────────────────────
      shiny::column(6,
        shiny::dateInput("pwiz_fecha_inicio",
                         tr("tablas.pasivos.pasos.fecha_inicio_contrato"),
                         value     = draft$fecha_inicio %||% hoy_usuario(),
                         weekstart = 1, language = "es"),
        # ── Compound plazo + frecuencia row ──────────────────────────────────
        shiny::div(
          class = "mb-1",
          shiny::tags$label(class = "form-label small fw-semibold",
                            tr("tablas.pasivos.pasos.periodos_amortizacion")),
          shiny::div(
            class = "d-flex",
            style = "max-width: 220px;",
            shiny::div(
              style = "flex: 0 0 80px;",
              hd_numero_input("pwiz_plazo_meses", NULL,
                                  formato = "entero", value = draft$plazo_meses %||% 60L,
                                  min = 1, step = 1,
                                  width = "80px")
            ),
            shiny::div(
              style = "flex: 0 0 120px; margin-left: -1px;",
              shiny::selectInput("pwiz_frecuencia_pago", NULL,
                                 choices = .wiz_opciones("frecuencia", c("mensual", "anual", "semanal", "diaria")),
                                 selected = draft$frecuencia_pago %||% "mensual",
                                 width   = "120px")
            )
          )
        ),
        shiny::uiOutput("pwiz_plazo_helper_text"),

        # ── Día / semana / mes de pago (frequency-aware) ─────────────────────
        # Mensual: single day-of-month input
        shiny::conditionalPanel(
          condition = "input.pwiz_frecuencia_pago === 'mensual'",
          hd_numero_input("pwiz_dia_pago", tr("tablas.pasivos.pasos.dia_pago"),
                              formato = "entero", value = draft$dia_pago %||% 28L,
                              min = 1, max = 31, step = 1)
        ),
        # Anual: month select + leap-year-aware day select side by side
        shiny::conditionalPanel(
          condition = "input.pwiz_frecuencia_pago === 'anual'",
          shiny::div(
            class = "d-flex gap-2 align-items-end",
            shiny::div(
              class = "flex-grow-1",
              shiny::selectInput("pwiz_mes_pago", tr("tablas.pasivos.pasos.mes_pago"),
                                 choices = .wiz_meses(),
                                 selected = as.character(draft$mes_pago %||% 1L))
            ),
            shiny::div(
              style = "width: 80px; flex-shrink: 0;",
              {
                mo     <- as.integer(draft$mes_pago %||% 1L)
                n_days <- as.integer(lubridate::days_in_month(
                            as.Date(sprintf("2024-%02d-01", mo))))
                cur_d  <- min(as.integer(draft$dia_pago %||% 1L), n_days)
                shiny::selectInput("pwiz_dia_pago_anual", tr("tablas.pasivos.pasos.dia"),
                                   choices  = setNames(seq_len(n_days), seq_len(n_days)),
                                   selected = as.character(cur_d))
              }
            )
          )
        ),
        shiny::conditionalPanel(
          condition = "input.pwiz_frecuencia_pago === 'semanal'",
          shiny::selectInput("pwiz_dia_semana_pago", tr("tablas.pasivos.pasos.dia_semana"),
                             choices = .wiz_dias_semana(),
                             selected = as.character(draft$dia_pago %||% 5L))
        ),
        shiny::conditionalPanel(
          condition = "input.pwiz_frecuencia_pago === 'diaria'",
          shiny::tags$small(class = "text-muted d-block mb-3",
                            tr("tablas.pasivos.pasos.diaria_ayuda"))
        ),

        shiny::br(),

        # ── Método de amortización (oculto para arrendamiento_puro) ──────
        if (!is_puro) {
          shiny::radioButtons("pwiz_metodo_amortizacion",
                              tr("tablas.pasivos.pasos.metodo"),
                              choices = .wiz_opciones("metodo", c("francesa", "alemana", "americana", "custom")),
                              selected = ma)
        } else {
          shiny::div(style = "display:none;",
            shiny::radioButtons("pwiz_metodo_amortizacion", NULL,
                                choices = c(francesa = "francesa"),
                                selected = "francesa")
          )
        }
      )
    ),

    # ── CSV (solo para método custom, no aplica en arrendamiento_puro) ────────
    if (!is_puro) {
      shiny::conditionalPanel(
        condition = "input.pwiz_metodo_amortizacion == 'custom'",
        shiny::div(
          class = "mt-2",
          shiny::textAreaInput("pwiz_schedule_csv",
            tr("tablas.pasivos.pasos.tabla_csv"),
            value = draft$schedule_csv_raw %||% "",
            rows  = 6,
            placeholder = "periodo,fecha,capital,interes,fees\n1,2026-06-28,3000,1500,0\n2,2026-07-28,3030,1470,0"
          ),
          shiny::uiOutput("pwiz_csv_parse_error")
        )
      )
    } else NULL
  )
}

# ── Step 5: Cargos iniciales y residual (financiero) ──────────────────────────
pasivos_step_ui_cargos <- function(draft, cargos_list = list(),
                                    errors = list(), base = MONEDA_BASE_OMISION, primero = base) {
  has_res <- !is.null(draft$valor_residual) &&
             is.list(draft$valor_residual) &&
             length(draft$valor_residual) > 0 &&
             !is.null(draft$valor_residual$monto)

  res_monto    <- if (has_res) draft$valor_residual$monto    %||% NA_real_ else NA_real_
  res_moneda   <- if (has_res) draft$valor_residual$moneda   %||% base     else base
  res_fecha    <- if (has_res) draft$valor_residual$fecha    %||% NA       else NA
  res_behavior <- if (has_res) draft$valor_residual$behavior %||% "replace_last" else "replace_last"

  shiny::tagList(
    .wiz_error_box(errors),

    # ── Cargos iniciales ──────────────────────────────────────────────────────
    shiny::tags$p(class = "fw-semibold mb-2", tr("tablas.pasivos.pasos.cargos")),
    shiny::uiOutput("pwiz_cargos_table"),
    shiny::actionButton("pwiz_add_cargo", tr("tablas.pasivos.pasos.agregar_cargo"),
                        class = "btn btn-outline-secondary btn-sm mb-3"),

    shiny::hr(),

    # ── Impuestos (T63): added to each payment of this liability ─────────────
    shiny::tags$p(class = "fw-semibold mb-1", tr("tablas.pasivos.impuestos.titulo")),
    shiny::tags$p(class = "text-muted small mb-2", tr("tablas.pasivos.impuestos.explica")),
    shiny::uiOutput("pwiz_impuestos_table"),
    shiny::actionButton("pwiz_add_impuesto", tr("tablas.pasivos.impuestos.agregar"),
                        class = "btn btn-outline-secondary btn-sm mb-3"),

    shiny::hr(),

    # ── Valor residual ────────────────────────────────────────────────────────
    shiny::tags$p(class = "fw-semibold mb-2",
                  tr("tablas.pasivos.pasos.residual")),
    shiny::checkboxInput("pwiz_has_residual",
                         tr("tablas.pasivos.pasos.residual_activar"),
                         value = has_res),
    shiny::conditionalPanel(
      condition = "input.pwiz_has_residual",
      shiny::fluidRow(
        shiny::column(4,
          hd_numero_input("pwiz_residual_monto", tr("tablas.pasivos.pasos.monto"),
                              formato = "monto", value = res_monto, min = 0)
        ),
        shiny::column(4,
          shiny::selectInput("pwiz_residual_moneda", tr("tablas.pasivos.pasos.moneda"),
                             # a column of 4 (~230 px): only the code (T48)
                             choices  = monedas_opciones(primero = primero, idioma = hd_idioma(), etiqueta = "codigo"),
                             selected = res_moneda)
        ),
        shiny::column(4,
          shiny::dateInput("pwiz_residual_fecha", tr("tablas.pasivos.pasos.fecha"),
                           value     = if (!is.na(res_fecha)) res_fecha else hoy_usuario(),
                           weekstart = 1, language = "es")
        )
      ),
      shiny::tags$p(class = "fw-semibold small mb-1", tr("tablas.pasivos.pasos.comportamiento")),
      shiny::radioButtons(
        "pwiz_residual_behavior", NULL,
        choices = .wiz_opciones("residual_modo", c("replace_last", "add_to_last", "separate")),
        selected = res_behavior
      )
    )
  )
}

# ── Step 6: Revisión ───────────────────────────────────────────────────────────
pasivos_step_ui_revision <- function(draft, errors = list()) {
  shiny::tagList(
    .wiz_error_box(errors),
    # T63: the summary, then the schedule at the modal's full width: at
    # 1293 px, side by side, the table ended after "Interés" and each
    # payment's taxes and total to pay needed a horizontal scroll.
    shiny::fluidRow(
      shiny::column(12,
        shiny::tags$h6(tr("tablas.pasivos.pasos.resumen")),
        shiny::uiOutput("pwiz_revision_summary")
      )
    ),
    shiny::fluidRow(
      shiny::column(12, class = "mt-2",
        # T109: a financiero's title (and its "Ver tabla completa") comes with
        # its table, in pwiz_amort_cabecera.
        if (!identical(draft$categoria, "financiero")) shiny::tags$h6(tr("tablas.pasivos.pasos.proximas")),
        shiny::uiOutput("pwiz_revision_schedule")
      )
    ),
    shiny::div(
      class = "mt-3 p-2 bg-light rounded small text-muted",
      shiny::uiOutput("pwiz_revision_notice")
    ),
    adjuntos_pasivo_ui()   # T106: the liability's documents (R/adjuntos_pasivo_ui.R), collapsed, read on expand
  )
}

# ── Periodicidad sub-fields (rendered dynamically by server) ──────────────────
# Returns tagList for the current periodicidad choice.
pasivos_periodicidad_subfields_ui <- function(periodicidad, draft) {
  rp <- draft$recurrence_params %||% list()

  switch(periodicidad %||% "monthly_day",

    monthly_day = hd_numero_input(
      "pwiz_rp_day", tr("tablas.pasivos.pasos.dia_mes_1_31"),
      formato = "entero", value = rp$day %||% 1L, min = 1, max = 31, step = 1
    ),

    monthly_nth_weekday = shiny::tagList(
      shiny::selectInput("pwiz_rp_nth", tr("tablas.pasivos.pasos.ocurrencia"),
        choices  = stats::setNames(c(1, 2, 3, 4, 5, -1),
                                   vapply(c("1", "2", "3", "4", "5", "ultima"),
                                          function(k) tr(paste0("tablas.pasivos.pasos.nth.", k)), "")),
        selected = rp$nth %||% 1L
      ),
      shiny::selectInput("pwiz_rp_wday", tr("tablas.pasivos.pasos.dia_semana"),
        choices  = .wiz_dias_semana(),
        selected = rp$wday %||% 1L
      )
    ),

    # Two fixed calendar dates per month — day2=31 clamps to real month-end
    # automatically (28th/29th/30th), same mechanism quarterly/yearly already
    # rely on. Pre-selected 15 + 31 to match the standard Mexican-payroll
    # quincena pattern by default.
    biweekly = shiny::tagList(
      hd_numero_input("pwiz_rp_day1", tr("tablas.pasivos.pasos.dia1_mes"),
                          formato = "entero", value = rp$day1 %||% 15L, min = 1, max = 31, step = 1),
      hd_numero_input("pwiz_rp_day2", tr("tablas.pasivos.pasos.dia2_mes"),
                          formato = "entero", value = rp$day2 %||% 31L, min = 1, max = 31, step = 1)
    ),

    weekly = shiny::selectInput("pwiz_rp_wday", tr("tablas.pasivos.pasos.dia_semana"),
      choices  = .wiz_dias_semana(),
      selected = rp$wday %||% 5L
    ),

    interval_days = shiny::tagList(
      shiny::dateInput("pwiz_rp_anchor", tr("tablas.pasivos.pasos.fecha_ancla"),
                       value     = rp$anchor_date %||% hoy_usuario(),
                       weekstart = 1, language = "es"),
      hd_numero_input("pwiz_rp_interval_days", tr("tablas.pasivos.pasos.cada_cuantos_dias"),
                          formato = "entero", value = rp$interval_days %||% 30L, min = 1, step = 1)
    ),

    quarterly = shiny::tagList(
      hd_numero_input("pwiz_rp_anchor_month",
                          tr("tablas.pasivos.pasos.mes_ancla"),
                          formato = "entero", value = rp$anchor_month %||% 1L,
                          min = 1, max = 12, step = 1),
      hd_numero_input("pwiz_rp_day",
                          tr("tablas.pasivos.pasos.dia_mes"),
                          formato = "entero", value = rp$day %||% 1L,
                          min = 1, max = 31, step = 1)
    ),

    bimestral = shiny::tagList(
      hd_numero_input("pwiz_rp_anchor_month",
                          tr("tablas.pasivos.pasos.mes_ancla"),
                          formato = "entero", value = rp$anchor_month %||% 1L,
                          min = 1, max = 12, step = 1),
      hd_numero_input("pwiz_rp_day",
                          tr("tablas.pasivos.pasos.dia_mes"),
                          formato = "entero", value = rp$day %||% 1L,
                          min = 1, max = 31, step = 1)
    ),

    yearly = shiny::tagList(
      hd_numero_input("pwiz_rp_month",
                          tr("tablas.pasivos.pasos.mes_1_12"),
                          formato = "entero", value = rp$month %||% 1L,
                          min = 1, max = 12, step = 1),
      hd_numero_input("pwiz_rp_day",
                          tr("tablas.pasivos.pasos.dia_mes"),
                          formato = "entero", value = rp$day %||% 1L,
                          min = 1, max = 31, step = 1)
    ),

    custom = shiny::tagList(
      shiny::dateInput("pwiz_rp_custom_add", tr("tablas.pasivos.pasos.agregar_fecha"),
                       weekstart = 1, language = "es"),
      shiny::actionButton("pwiz_rp_custom_add_btn",
                          tr("tablas.pasivos.pasos.agregar_fecha_boton"),
                          class = "btn btn-outline-secondary btn-sm mb-2"),
      shiny::uiOutput("pwiz_rp_custom_dates_list")
    ),

    NULL
  )
}

# ── Cargo row UI ───────────────────────────────────────────────────────────────
# Returns a single cargo row for the cargos step.
# T63: one tax row -- free name (placeholder "IVA"), percentage (default) or
# fixed amount per payment, its value, and, for loans, whether a percentage
# applies to the whole payment or to the interest only.
pasivos_impuesto_row_ui <- function(i, imp = list(), financiero = FALSE) {
  etiqueta <- function(k) if (i == 1L) tr(k) else NULL
  shiny::div(
    class = "d-flex gap-2 align-items-end mb-2", id = paste0("pwiz_imp_row_", i),
    # T63: every input takes its box's width (Shiny's default 300 px pushed
    # the remove button out of the modal at 1293 px).
    shiny::div(style = "flex:1 1 0; min-width:0;",
      shiny::textInput(paste0("pwiz_imp_nombre_", i), etiqueta("tablas.pasivos.impuestos.nombre"),
                       value = imp$nombre %||% "", placeholder = "IVA", width = "100%")),
    shiny::div(style = "width:140px; flex:none;",
      shiny::selectInput(paste0("pwiz_imp_tipo_", i), etiqueta("tablas.pasivos.impuestos.tipo"), width = "100%",
        choices = stats::setNames(c("porcentual", "fijo"),
                                  c(tr("tablas.pasivos.impuestos.porcentual"), tr("tablas.pasivos.impuestos.fijo"))),
        selected = imp$tipo %||% "porcentual")),
    shiny::div(style = "width:100px; flex:none;",
      hd_numero_input(paste0("pwiz_imp_valor_", i), etiqueta("tablas.pasivos.impuestos.valor"),
                          formato = "tasa", value = imp$valor %||% NA_real_, min = 0, width = "100%")),
    if (isTRUE(financiero)) shiny::div(style = "width:160px; flex:none;",
      shiny::selectInput(paste0("pwiz_imp_base_", i), etiqueta("tablas.pasivos.impuestos.base"), width = "100%",
        choices = stats::setNames(c("pago", "intereses"),
                                  c(tr("tablas.pasivos.impuestos.base_pago"), tr("tablas.pasivos.impuestos.base_intereses"))),
        selected = imp$base %||% "pago")),
    shiny::div(style = paste0("flex:none;", if (i == 1L) " padding-top:24px;" else ""),
      shiny::actionButton(paste0("pwiz_imp_rm_", i), "\u00d7", class = "btn btn-outline-danger btn-sm"))
  )
}

pasivos_cargo_row_ui <- function(i, cargo = list(), base = MONEDA_BASE_OMISION, primero = base) {
  shiny::div(
    class = "d-flex gap-2 align-items-end mb-2",
    id    = paste0("pwiz_cargo_row_", i),
    shiny::div(class = "flex-grow-1",
      shiny::textInput(paste0("pwiz_cargo_desc_", i), if (i == 1L) tr("tablas.pasivos.pasos.descripcion") else NULL,
                       value = cargo$desc %||% "")
    ),
    shiny::div(style = "width:130px;",
      hd_numero_input(paste0("pwiz_cargo_monto_", i), if (i == 1L) tr("tablas.pasivos.pasos.monto") else NULL,
                          formato = "monto", value = cargo$monto %||% 0, min = 0)
    ),
    shiny::div(style = "width:90px;",
      shiny::selectInput(paste0("pwiz_cargo_moneda_", i), if (i == 1L) tr("tablas.pasivos.pasos.moneda") else NULL,
                         # 90 px: only the code fits ("USD"), T48
                         choices = monedas_opciones(primero = primero, idioma = hd_idioma(), etiqueta = "codigo"),
                         selected = cargo$moneda %||% base)
    ),
    shiny::div(style = "width:150px;",
      shiny::dateInput(paste0("pwiz_cargo_fecha_", i), if (i == 1L) tr("tablas.pasivos.pasos.fecha") else NULL,
                       value = cargo$fecha %||% hoy_usuario(),
                       weekstart = 1, language = "es")
    ),
    shiny::div(
      style = if (i == 1L) "padding-top:24px;" else NULL,
      shiny::actionButton(
        paste0("pwiz_cargo_rm_", i), "×",
        class = "btn btn-outline-danger btn-sm"
      )
    )
  )
}
