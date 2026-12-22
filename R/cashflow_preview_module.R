# =============================================================================
# R/cashflow_preview_module.R
# In-app Cash Flow Preview panel — slides in alongside the Calendar.
#
# Stage 1 : Animation shell — arrow toggles panels, placeholder content.
# Stage 2 : Preview controls toolbar (date range, grouping, currency, FX).
# Stage 3 : Data pipeline wiring (build_export_combined_df + build_cashflow_export_data).
# Stage 4 : The table is the hd_table engine (T17c, table "flujo_caja"):
#           cashflow_tabla_datos() / cashflow_tabla_columnas() below.
# Stage 5 : Export shortcut — pre-fills the export modal from preview settings.
# Stage 6 : Polish (Esc key, responsive, performance, WCAG).
# =============================================================================

# ── Stage 4: the table, for the engine ───────────────────────────────────────
# The numbers are the module's (build_cashflow_export_data(), what the
# exports use too); here they only change shape. One row per counterparty
# (a provision its own row), grouped by currency (the band) and Cobros /
# Pagos (the group: closed, it is one row with each column's sum), then each
# currency's FLUJO NETO and POS. ACUMULADA as summary rows (.resumen) at the
# end of its band. Día 0 lives on the position row, the only one it can be
# typed in (.dia0); the position adds it to the running net.
#
# Ids: "<moneda>|<ar|ap>|<n>" for a counterparty (they last one build, which
# is all a preview needs), "neto|<moneda>" and "acum|<moneda>".
cashflow_tabla_datos <- function(ed, day0_vals = list()) {
  labels <- ed$bucket_labels %||% character(0)
  n_b <- length(labels)
  b   <- paste0("b", seq_len(n_b))
  vacia <- function() {
    d <- data.frame(id = character(0), Contraparte = character(0), Etiqueta = character(0),
                    Moneda = character(0), Tipo = character(0), Dia0 = numeric(0),
                    stringsAsFactors = FALSE)
    for (k in b) d[[k]] <- numeric(0)
    d$Total <- numeric(0); d$.resumen <- character(0); d$.dia0 <- logical(0); d$.provision <- logical(0)
    d
  }
  if (is.null(ed) || !length(ed$data)) return(vacia())
  # A data.frame from columns that are each one value or one per row.
  bloque <- function(id, nombre, etiqueta, moneda, tipo, dia0, valores, total, resumen, puede_dia0, provision) {
    d <- data.frame(id = id, Contraparte = nombre, Etiqueta = etiqueta, Moneda = moneda, Tipo = tipo,
                    Dia0 = dia0, stringsAsFactors = FALSE)
    for (j in seq_len(n_b)) d[[b[j]]] <- valores[[j]]
    d$Total <- total; d$.resumen <- resumen; d$.dia0 <- puede_dia0; d$.provision <- provision
    d
  }
  partes <- list()
  for (cd in ed$data) {
    cur <- cd$currency
    for (lado in c("ar", "ap")) {
      w <- cd[[paste0(lado, "_wide")]]
      if (is.null(w) || !nrow(w)) next
      et <- vapply(seq_len(nrow(w)), function(i)
        hd_etiqueta_clave(c(if (isTRUE(w$tag_urgent[i])) "urgent", if (isTRUE(w$tag_important[i])) "important")),
        character(1))
      prov <- if ("is_provision" %in% names(w)) as.logical(w$is_provision) else rep(FALSE, nrow(w))
      prov[is.na(prov)] <- FALSE
      partes[[length(partes) + 1L]] <- bloque(
        id = sprintf("%s|%s|%d", cur, lado, seq_len(nrow(w))), nombre = as.character(w$Parte), etiqueta = et,
        moneda = cur, tipo = tr(if (lado == "ar") "tablas.cobros" else "tablas.pagos"), dia0 = NA_real_,
        valores = lapply(labels, function(l) if (l %in% names(w)) as.numeric(w[[l]]) else rep(0, nrow(w))),
        total = as.numeric(w$Total), resumen = "", puede_dia0 = FALSE, provision = prov)
    }
    s <- cd$summary
    if (!is.null(s) && nrow(s)) {
      en <- function(v, j) if (j <= length(v)) v[j] else 0
      d0 <- as.numeric(day0_vals[[cur]] %||% 0)
      partes[[length(partes) + 1L]] <- bloque(
        id = paste0("neto|", cur), nombre = tr("tablas.flujo.neto", moneda = cur), etiqueta = "",
        moneda = cur, tipo = "", dia0 = NA_real_, valores = lapply(seq_len(n_b), function(j) en(s$net_day, j)),
        total = sum(s$net_day, na.rm = TRUE), resumen = "neto", puede_dia0 = FALSE, provision = FALSE)
      if ("net_cum" %in% names(s))
        partes[[length(partes) + 1L]] <- bloque(
          id = paste0("acum|", cur), nombre = tr("tablas.flujo.acumulada", moneda = cur), etiqueta = "",
          moneda = cur, tipo = "", dia0 = d0, valores = lapply(seq_len(n_b), function(j) en(s$net_cum, j) + d0),
          total = s$net_cum[nrow(s)] + d0, resumen = "acumulada", puede_dia0 = TRUE, provision = FALSE)
    }
  }
  if (!length(partes)) return(vacia())
  do.call(rbind, partes)
}

# The columns: the counterparty (fixed on the left), its tag, Día 0, one per
# period (compact, empty at 0; a summary row's tone by its sign) and the
# Total in whole pesos (halves up). A function: the periods change with the range.
# Today's period stands out (Luis, 2026-12-22, as in Pasivos): its title
# «Hoy · <label>» and the column marked (destacar: solid title, framed, bold).
# `buckets` are the periods' first days (build_cashflow_export_data()'s
# all_buckets) and `agrupacion` its grouping_used: by days the column of
# `hoy`, by weeks the one whose week holds it. Without buckets, none.
cashflow_tabla_columnas <- function(labels, buckets = NULL, agrupacion = "daily", hoy = hoy_en()) {
  j_hoy <- .cf_columna_hoy(buckets, agrupacion, hoy)
  c(list(col_texto("Contraparte", tr("tablas.flujo.contraparte"), fija = TRUE),
         col_etiqueta("Etiqueta", tr("tablas.flujo.etiqueta")),
         col_dinero("Dia0", tr("tablas.flujo.dia0"), sumar = FALSE, formato = "compacto", tono = "signo",
                    editable = list(expresion = TRUE, filas = ".dia0", min = -1e15))),
    lapply(seq_along(labels), function(j) {
      es_hoy <- identical(j, j_hoy)
      col_dinero(paste0("b", j), if (es_hoy) paste0(tr("tablas.flujo.hoy"), " \u00b7 ", labels[j]) else labels[j],
                 formato = "compacto", cero = "vacio", tono = "signo", destacar = es_hoy)
    }),
    list(col_dinero("Total", tr("tablas.flujo.total"), formato = "entero", cero = "vacio", tono = "signo")))
}

# The position of today's period among `buckets` (their first days), or NA:
# by days the one equal to `hoy`; by weeks (or longer) the last one that
# starts on or before it, if `hoy` is before the next one starts.
.cf_columna_hoy <- function(buckets, agrupacion, hoy) {
  if (!length(buckets) || is.null(hoy) || is.na(hoy)) return(NA_integer_)
  b <- as.Date(buckets); h <- as.Date(hoy)
  if (identical(agrupacion, "daily")) { j <- match(h, b); return(if (is.na(j)) NA_integer_ else as.integer(j)) }
  j <- max(c(0L, which(b <= h)))
  if (j == 0L) return(NA_integer_)
  fin <- if (j < length(b)) b[j + 1L] else b[j] + 7L     # weeks: 7 days
  if (h < fin) as.integer(j) else NA_integer_
}

# ── Constants ─────────────────────────────────────────────────────────────────

# The preview's state (range, grouping, currency mode, base currency and FX
# rates), kept for the day. One key per client ("hopdesk_cf_preview_state:
# <client_id>", T27): it was one key for every client, so staff switching
# clients in the same browser got the first one's FX rates. The old key is
# removed on opening (it may hold another client's rates) and never read.
.CF_STORAGE_KEY  <- "hopdesk_cf_preview_state"
.cf_estado_llave <- function(cliente) {
  if (!is.character(cliente) || length(cliente) != 1L || is.na(cliente) || !nzchar(cliente)) return(NULL)
  as.character(jsonlite::toJSON(paste0(.CF_STORAGE_KEY, ":", cliente), auto_unbox = TRUE))
}
# Día 0 per currency, {"MXN": 1500, ...}: kept until it is changed, not just
# for the day like the rest (T17c, Luis resp. 2). Before, it lasted the session.
# One key per client ("hopdesk_cf_dia0:<client_id>"): staff switching from
# one client to another in the same browser must never see the first one's
# balance. No client, no key: nothing is read or kept.
.CF_DIA0_KEY     <- "hopdesk_cf_dia0"
# The key as a JavaScript string literal (the id escaped), or NULL.
.cf_dia0_llave <- function(cliente) {
  if (!is.character(cliente) || length(cliente) != 1L || is.na(cliente) || !nzchar(cliente)) return(NULL)
  as.character(jsonlite::toJSON(paste0(.CF_DIA0_KEY, ":", cliente), auto_unbox = TRUE))
}
# Today in the BROWSER's own calendar, "AAAA-MM-DD". The saved state is kept
# for the day, and both the day it was saved and today come from here: the
# server's Sys.Date() wrote it and toISOString() (UTC) read it, so from 18:00
# in Mexico (already tomorrow in UTC) it was never restored.
.CF_HOY_JS <- paste0("(function(d){return d.getFullYear()+'-'+('0'+(d.getMonth()+1)).slice(-2)+'-'+",
                     "('0'+d.getDate()).slice(-2);})(new Date())")
.GRP_CYCLE       <- c(auto = "daily", daily = "weekly", weekly = "auto")
# The buttons' texts: tablas.flujo.agrupacion.<auto|daily|weekly> and
# tablas.flujo.moneda_modo.<separate|fused>.
.cf_txt_agrupacion <- function(g) tr(paste0("tablas.flujo.agrupacion.", g))
.cf_txt_moneda     <- function(m) tr(paste0("tablas.flujo.moneda_modo.", m))

# ── Helpers ───────────────────────────────────────────────────────────────────

# Default date range: Mon–Sun of current week
.cf_default_from <- function() lubridate::floor_date(hoy_usuario(), "week", week_start = 1)
.cf_default_to   <- function() .cf_default_from() + 6L

# The date range button's text, from the dictionary: "02–08 nov" within a
# month, "26 oct – 01 nov" across two. The one place it is written -- the
# server sets it with shinyjs::html() whenever the range changes (the
# picker, a restored state). It used to come from here at first, then from
# the picker's own text ("26 Oct - 01 Nov") after a change, and the
# updateActionButton() calls on this plain <button> did nothing.
.cf_range_label <- function(d1, d2) {
  dd <- function(d) sprintf("%02d", lubridate::day(d))
  mes <- function(d) tr(paste0("comun.mes.", lubridate::month(d)))
  if (identical(format(d1, "%Y-%m"), format(d2, "%Y-%m")))
    tr("tablas.flujo.rango", desde = dd(d1), hasta = dd(d2), mes = mes(d2))
  else
    tr("tablas.flujo.rango_meses", desde = dd(d1), mes_desde = mes(d1), hasta = dd(d2), mes_hasta = mes(d2))
}

# Build minimal JSON for a named numeric vector — avoids jsonlite dependency
.nvec_to_json <- function(v) {
  if (!length(v)) return("{}")
  paste0("{", paste0('"', names(v), '":', unname(v), collapse = ","), "}")
}

# Foreign currencies = all detected currencies minus the base currency
.cf_foreign_curs <- function(shared, base_cur) {
  setdiff(.cf_all_curs(shared), toupper(base_cur %||% MONEDA_BASE_OMISION))
}

# All detected currencies (for base-cur selector choices): the month's of the
# ledgers, plus every currency of the data the table converts (monedas fase
# 2: one outside the month used to get no rate field, and counted 1.0).
.cf_all_curs <- function(shared) {
  ar <- tryCatch(shared$currency_choices[["AR"]](), error = function(e) character(0))
  ap <- tryCatch(shared$currency_choices[["AP"]](), error = function(e) character(0))
  datos <- tryCatch(.cf_monedas_de_datos(shared), error = function(e) character(0))
  m <- unique(toupper(trimws(c(ar, ap, datos))))
  m[!is.na(m) & grepl("^[A-Z]{3}$", m)]   # code-shaped only: they become ids and JS selectors
}

# ── UI ────────────────────────────────────────────────────────────────────────

cashflowPreviewUI <- function(id) {
  ns <- NS(id)

  tagList(
  div(
    id    = "cf-panel-preview",
    class = "cf-panel cf-panel-preview h-100",
    style = "display:flex; flex-direction:column;",

    # ── Main toolbar ─────────────────────────────────────────────────────────
    div(
      class = "cf-preview-toolbar",

      # Back arrow — always left-most
      actionButton(
        ns("btn_back"),
        icon("chevron-left"),
        label = NULL,
        class = "btn btn-link cf-back-arrow p-0 me-1",
        title = tr("tablas.flujo.volver"),
        style = "color:var(--hd-encabezado); font-size:1.15rem; line-height:1; flex-shrink:0;"
      ),

      # Date range — button trigger + hidden input for Shiny binding.
      # A <button> is never targeted by Chrome's password manager; the
      # hidden input carries the Shiny value but is never user-focusable.
      div(
        class = "cf-ctrl cf-ctrl-date",
        style = "position:relative; display:inline-block;",

        # Visible trigger button (no autocomplete heuristics apply to buttons)
        tags$button(
          id    = ns("btn_date_range"),
          type  = "button",
          class = "form-control cf-date-btn",
          style = paste0("width:140px;text-align:left;cursor:pointer;",
                         "padding:4px 8px;background:var(--hd-superficie);font-size:inherit;color:inherit;"),
          .cf_range_label(.cf_default_from(), .cf_default_to())
        ),

        # Hidden airDatepicker: overlaid behind button, opacity 0, pointer-
        # events none — Chrome can never focus it through user interaction
        div(
          style = "position:absolute;top:0;left:0;opacity:0;pointer-events:none;z-index:-1;",
          shinyWidgets::airDatepickerInput(
            ns("date_range"),
            label      = NULL,
            value      = c(.cf_default_from(), .cf_default_to()),
            range      = TRUE,
            dateFormat = "dd MMM",
            width      = "140px",
            addon      = "none"
          )
        ),

        # Open the picker via the shinyWidgets binding store (ae.store[id])
        # which is the authoritative reference to the AirDatepicker instance
        tags$script(HTML(sprintf(
          "(function(){
            var inpId='%s', btnId='%s';
            function getDP(){
              try {
                var bs=Shiny.inputBindings.getBindings();
                for(var i=0;i<bs.length;i++){
                  var b=bs[i].binding;
                  if(b.store && b.store[inpId] && b.store[inpId].show) return b.store[inpId];
                }
              } catch(e){}
              return null;
            }
            // Toggle open/close on button click
            $(document).on('click','#'+btnId,function(){
              var dp=getDP(); if(!dp) return;
              if(dp.visible) dp.hide(); else dp.show();
            });
            // Close when clicking outside the calendar or button
            $(document).on('mousedown', function(e){
              var dp=getDP(); if(!dp||!dp.visible) return;
              var $cal=$(dp.$datepicker), $btn=$('#'+btnId);
              if(!$cal.is(e.target)&&!$cal.has(e.target).length&&
                 !$btn.is(e.target)&&!$btn.has(e.target).length) dp.hide();
            });
            // Close on Escape
            $(document).on('keydown', function(e){
              if(e.key==='Escape'){ var dp=getDP(); if(dp&&dp.visible) dp.hide(); }
            });
          })();",
          ns("date_range"), ns("btn_date_range")
        )))
      ),

      # Grouping toggle (cycles Auto → Diario → Semanal)
      actionButton(ns("btn_grouping"), label = .cf_txt_agrupacion("auto"),
                   class = "btn btn-outline-secondary btn-sm cf-ctrl cf-grp-btn",
                   title = tr("tablas.flujo.agrupacion_ayuda")),

      # Currency mode toggle (Separadas ↔ Base)
      actionButton(ns("btn_curmode"), label = .cf_txt_moneda("separate"),
                   class = "btn btn-outline-secondary btn-sm cf-ctrl cf-cur-btn",
                   title = tr("tablas.flujo.moneda_modo_ayuda")),

      # Opening / closing every group is the engine's own button, in the table.

      # Export shortcut — pre-fills the export modal (wired in Stage 5)
      actionButton(ns("btn_export"),
                   tagList(icon("file-export"), " ", tr("tablas.flujo.exportar")),
                   class = "btn btn-outline-primary btn-sm cf-ctrl ms-auto",
                   title = tr("tablas.flujo.exportar_ayuda"))
    ),

    # ── FX sub-row (visible only in Base / fused mode) ───────────────────────
    uiOutput(ns("fx_section_ui")),

    # ── Preview body: the engine (T17c) ──────────────────────────────────────
    # Día 0 is typed in its cell (edicion_celda, arithmetic only); the
    # dialog and its own evaluator are gone.
    div(
      class = "cf-preview-body",
      style = "flex:1; overflow:auto; min-height:0;",
      hd_table_ui(ns("tabla"), alto = "ventana")
    )
  )
  ) # close tagList
}

# ── Server ────────────────────────────────────────────────────────────────────

cashflowPreviewServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Day 0 starting balances per currency (keyed by currency code)
    cf_day0_rv <- reactiveVal(list())

    # ── Reactive state ───────────────────────────────────────────────────────
    rv <- reactiveValues(
      date_from     = .cf_default_from(),
      date_to       = .cf_default_to(),
      grouping      = "auto",      # "auto" | "daily" | "weekly"
      currency_mode = "separate",  # "separate" | "fused"
      base_cur      = NULL,        # NULL: the client's base (base_ef())
      fx_rates      = c(),         # named numeric: e.g. c(USD = 18.5)
      fx_modes      = list(),      # named list: cur -> "live" | "date"
      fx_dates      = list()       # named list: cur -> Date
    )

    # The session's client. The preview's state and Día 0 belong to one client.
    cliente <- reactive({
      cid <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
      if (is.character(cid) && length(cid) == 1L && !is.na(cid) && nzchar(cid)) cid else NULL
    })

    # T27: switching client starts the preview's state over (A's range and FX
    # rates are A's), and nothing is saved for the new client until its own
    # saved state has been read back (listo_para): a save still pending from
    # A, or the defaults, never land under B's key.
    cliente_estado <- NULL
    listo_para     <- NULL
    observe({
      cid <- cliente()
      if (identical(cid, cliente_estado)) return()
      cliente_estado <<- cid
      listo_para     <<- NULL
      isolate({
        rv$date_from <- .cf_default_from(); rv$date_to <- .cf_default_to()
        rv$grouping <- "auto"; rv$currency_mode <- "separate"; rv$base_cur <- NULL
        rv$fx_rates <- c(); rv$fx_modes <- list(); rv$fx_dates <- list()
      })
      shinyWidgets::updateAirDateInput(session, "date_range", value = c(isolate(rv$date_from), isolate(rv$date_to)))
      shinyjs::html("btn_date_range", .cf_range_label(isolate(rv$date_from), isolate(rv$date_to)))
      shiny::updateActionButton(session, "btn_grouping", label = .cf_txt_agrupacion("auto"))
      shiny::updateActionButton(session, "btn_curmode",  label = .cf_txt_moneda("separate"))
    })

    # Tracks which currency inputs have had observers registered (Stage 2)
    .registered_curs <- character(0)

    # ── Panel open/close ─────────────────────────────────────────────────────

    observeEvent(input$btn_back, {
      shared$cf_preview_open(FALSE)
    })

    # ── Stage 6: Esc key closes preview ─────────────────────────────────────
    # Inject a document-level keyup listener once; fires Shiny.setInputValue
    # so the observer below can call shared$cf_preview_open(FALSE).
    # [CAMBIA T17c] An Esc that something else already took doesn't close it:
    # leaving a cell being typed in (Día 0), any field, or the open date
    # picker. It used to close the whole preview too. Seen on keydown, in the
    # capture phase: by keyup the editor or the picker is already gone.
    observe({
      if (isTRUE(shared$cf_preview_open())) {
        shinyjs::runjs(sprintf(
          "(function(){
            if(window._cfEscBound) return;
            window._cfEscBound = true;
            var tomada = false;
            document.addEventListener('keydown', function(e){
              if(e.key!=='Escape') return;
              var t = e.target, tag = t && t.tagName;
              tomada = tag==='INPUT' || tag==='TEXTAREA' || tag==='SELECT' || !!(t && t.isContentEditable) ||
                       !!document.querySelector('.air-datepicker.-active-');
            }, true);
            document.addEventListener('keyup', function(e){
              if(e.key==='Escape'){
                if(tomada){ tomada = false; return; }
                Shiny.setInputValue('%s', Date.now(), {priority:'event'});
              }
            });
          })();",
          ns("esc_key")
        ))
      }
    })

    observeEvent(input$esc_key, {
      if (isTRUE(shared$cf_preview_open())) shared$cf_preview_open(FALSE)
    }, ignoreInit = TRUE)

    observe({
      if (isTRUE(shared$cf_preview_open())) {
        shinyjs::addClass(selector = ".cf-slide-wrapper",
                          class    = "cf-preview-active", asis = TRUE)
        shinyjs::addClass(selector = "body",
                          class    = "cf-preview-open",   asis = TRUE)
      } else {
        shinyjs::removeClass(selector = ".cf-slide-wrapper",
                             class    = "cf-preview-active", asis = TRUE)
        shinyjs::removeClass(selector = "body",
                             class    = "cf-preview-open",   asis = TRUE)
      }
    })

    # ── Restore state from localStorage ──────────────────────────────────────

    # Read on opening and when the client changes: this client's key only
    # (saved today), and the old shared key removed. The answer always comes,
    # with the client it was read for and the state or null.
    # Once this client's state was read back (listo_para), reopening doesn't
    # read again: the session holds it, and a change still waiting for its
    # save (800 ms) would be overwritten by what the browser kept before.
    observe({
      if (!isTRUE(shared$cf_preview_open())) return()
      cid   <- cliente()
      llave <- .cf_estado_llave(cid)
      shinyjs::runjs(sprintf(
        "(function(){ try { localStorage.removeItem('%s'); } catch(e) {} })();", .CF_STORAGE_KEY))
      if (is.null(llave) || identical(cid, listo_para)) return()
      shinyjs::runjs(sprintf("
          (function() {
            var s = null;
            try {
              var g = JSON.parse(localStorage.getItem(%s) || '{}');
              if (g && g.saved_date === %s) s = g;
            } catch(e) {}
            Shiny.setInputValue('%s', {cliente: %s, estado: s}, {priority:'event'});
          })();
        ", llave, .CF_HOY_JS, ns("stored_state"), jsonlite::toJSON(cid, auto_unbox = TRUE)))
    })

    # The answer: only for the client it was read for (one that arrives after
    # a switch is dropped). From then on this client's state is saved.
    observeEvent(input$stored_state, {
      m <- input$stored_state
      if (!is.list(m) || is.null(cliente()) || !identical(m$cliente, cliente())) return()
      listo_para <<- m$cliente
      s <- m$estado
      if (!is.list(s) || !length(s)) return()
      tryCatch({
        if (!is.null(s$date_from) && !is.null(s$date_to)) {
          d1 <- as.Date(s$date_from); d2 <- as.Date(s$date_to)
          if (!is.na(d1) && !is.na(d2) && d2 >= d1) {
            rv$date_from <- d1; rv$date_to <- d2
            shinyWidgets::updateAirDateInput(session, "date_range",
                                             value = c(d1, d2))
            shinyjs::html("btn_date_range", .cf_range_label(d1, d2))
          }
        }
        if (!is.null(s$grouping) && s$grouping %in% names(.GRP_CYCLE)) {
          rv$grouping <- s$grouping
          shiny::updateActionButton(session, "btn_grouping",
                                    label = .cf_txt_agrupacion(s$grouping))
        }
        if (!is.null(s$currency_mode) && s$currency_mode %in% c("separate", "fused")) {
          rv$currency_mode <- s$currency_mode
          shiny::updateActionButton(session, "btn_curmode",
                                    label = .cf_txt_moneda(s$currency_mode))
        }
        if (is.character(s$base_cur) && length(s$base_cur) == 1L && moneda_valida(s$base_cur)) {
          rv$base_cur <- s$base_cur
        }
        if (!is.null(s$fx_rates) && length(s$fx_rates)) {
          rates <- unlist(s$fx_rates)
          rv$fx_rates <- setNames(as.numeric(rates), names(rates))
        }
      }, error = function(e) NULL)  # stale or malformed storage — silently ignore
    }, ignoreInit = TRUE)

    # ── Save state to localStorage (debounced 800 ms) ────────────────────────

    .state_to_save <- reactive({
      list(rv$date_from, rv$date_to, rv$grouping, rv$currency_mode,
           rv$base_cur, rv$fx_rates)
    }) |> debounce(800)

    observeEvent(.state_to_save(), {
      # Under this client's key, and only once its saved state was read back.
      cid   <- cliente()
      llave <- .cf_estado_llave(cid)
      if (is.null(llave) || !identical(cid, listo_para)) return()
      shinyjs::runjs(sprintf(
        "try{localStorage.setItem(%s,JSON.stringify({date_from:'%s',date_to:'%s',grouping:'%s',currency_mode:'%s',base_cur:'%s',fx_rates:%s,saved_date:%s}));}catch(e){}",
        llave,
        format(rv$date_from, "%Y-%m-%d"),
        format(rv$date_to,   "%Y-%m-%d"),
        rv$grouping,
        rv$currency_mode,
        rv$base_cur %||% "",
        .nvec_to_json(rv$fx_rates),
        .CF_HOY_JS
      ))
    }, ignoreInit = TRUE)

    # ── Date range ────────────────────────────────────────────────────────────

    observeEvent(input$date_range, {
      v <- input$date_range
      if (!is.null(v) && length(v) == 2 && !anyNA(v)) {
        rv$date_from <- as.Date(v[[1]])
        rv$date_to   <- as.Date(v[[2]])
        shinyjs::html("btn_date_range", .cf_range_label(rv$date_from, rv$date_to))
      }
    }, ignoreInit = TRUE)

    # ── Grouping toggle ───────────────────────────────────────────────────────

    observeEvent(input$btn_grouping, {
      rv$grouping <- .GRP_CYCLE[[ rv$grouping ]]
      shiny::updateActionButton(session, "btn_grouping",
                                label = .cf_txt_agrupacion(rv$grouping))
    }, ignoreInit = TRUE)

    # ── Currency mode toggle ──────────────────────────────────────────────────

    observeEvent(input$btn_curmode, {
      rv$currency_mode <- if (rv$currency_mode == "separate") "fused" else "separate"
      shiny::updateActionButton(session, "btn_curmode",
                                label = .cf_txt_moneda(rv$currency_mode))
    }, ignoreInit = TRUE)

    # ── Base currency selector ────────────────────────────────────────────────

    # A base chosen here (or restored); NULL means the client's (Ajustes,
    # monedas fase 1). Changing it drops the rates typed in this session:
    # they were against the other base (they used to be applied to the new
    # one, an EUR/MXN rate used as EUR/USD).
    observeEvent(input$base_cur, {
      b <- input$base_cur
      if (is.character(b) && length(b) == 1L && moneda_valida(b) && !identical(b, base_ef())) {
        rv$base_cur <- b
        rv$fx_rates <- c()
      }
    }, ignoreInit = TRUE)

    base_ef <- reactive({
      b <- rv$base_cur
      if (is.character(b) && length(b) == 1L && moneda_valida(b)) b
      else tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||% MONEDA_BASE_OMISION
    })

    # The rate of each foreign currency and where it comes from (monedas
    # fase 2, R/fx_tipos.R): typed in this session (rv$fx_rates) or by this
    # user today (kept on the server, Exportar's too), Banxico's, crossed,
    # or none. The table converts with these; it used to convert with
    # rv$fx_rates only, so an untouched field (showing the FIX) counted 1.0.
    tipos_rv <- reactive({
      base <- base_ef()
      esc  <- fx_escritos_de(fx_escritos_leer(cliente()), tryCatch(shared$current_user(), error = function(e) NULL), base)
      loc  <- rv$fx_rates
      if (length(loc)) esc[names(loc)] <- as.numeric(loc)
      f <- fx_fuentes_hoy()
      fx_tipos(.cf_foreign_curs(shared, base), base, esc, f$fix, f$divisas)
    })

    # ── FX section UI (rendered only in fused / Base mode) ───────────────────

    output$fx_section_ui <- renderUI({
      if (rv$currency_mode != "fused") return(NULL)

      base_sel     <- base_ef()
      base_choices <- unique(c(base_sel, .cf_all_curs(shared)))
      base_choices <- base_choices[moneda_valida(base_choices)]
      tipos        <- tipos_rv()
      foreign      <- tipos$moneda

      div(
        class = "cf-fx-section d-flex align-items-center flex-wrap gap-3 px-3 py-2",
        style = "border-bottom:1px solid var(--hd-borde); background:var(--hd-superficie-2); font-size:0.82rem;",

        # Base currency selector
        div(class = "d-flex align-items-center gap-1",
          tags$small(tr("tablas.flujo.base"), style = "color:var(--hd-leg-texto-2-5a7596); white-space:nowrap;"),
          selectInput(ns("base_cur"), label = NULL,
                      choices  = base_choices,
                      selected = base_sel,
                      width    = "80px")
        ),

        # Per-currency FX rows
        lapply(foreign, function(cur) {
          mode <- rv$fx_modes[[cur]] %||% "live"
          i    <- match(cur, tipos$moneda)
          rate <- tipos$valor[i]          # NA: no source, the field asks for it
          org  <- tipos$origen[i]

          div(class = "d-flex align-items-center gap-1 cf-fx-row",
            tags$small(cur, style = "color:var(--hd-leg-texto-2-5a7596); font-weight:600; min-width:28px;"),

            # Live / date toggle button
            # TODO(forecasting-fx): when Forecasting exposes FX series, replace
            # fx_tipo() (today's rate) with resolve_fx_rate(cur, base_sel, mode, ref_date)
            # where resolve_fx_rate() calls:
            #   mode=="live" & ref_date==today → forecasting_get_estimate(pair, today, type="open")
            #   ref_date < today               → forecasting_get_estimate(pair, ref_date, type="close")
            #   ref_date > today               → forecasting_get_estimate(pair, ref_date, type="forecast")
            actionButton(
              ns(paste0("fx_mode_", tolower(cur))),
              label = if (mode == "live") tr("tablas.flujo.fx_vivo")
                      else format(rv$fx_dates[[cur]] %||% hoy_usuario(), "%d %b"),   # T131 A3
              class = paste0(
                "btn btn-xs cf-fx-mode-btn ",
                if (mode == "live") "cf-fx-live" else "cf-fx-date"
              )
            ),

            # Date input — shown only when mode == "date"
            if (mode == "date") {
              dateInput(
                ns(paste0("fx_date_", tolower(cur))),
                label = NULL,
                value = rv$fx_dates[[cur]] %||% hoy_usuario(),
                width = "110px"
              )
            },

            # Rate field (hd_numero_input, T66) — JS focusout handler fires _blur shadow input on blur/Enter
            hd_numero_input(
              ns(paste0("fx_rate_", tolower(cur))),
              label     = NULL,
              formato   = "tasa",
              decimales = 4,
              value     = if (is.na(rate)) NA else round(rate, 4),
              min       = 0,
              step      = 0.01,
              width     = "88px"
            ),
            # Where the rate comes from (propuesta A): "Banxico · 13 nov",
            # "Escrito por ti · hoy", "Sin fuente: escríbelo".
            tags$small(class = paste("cf-fx-origen", if (identical(org, "sin_fuente")) "text-warning" else "text-muted"),
                       style = "white-space:nowrap;", fx_origen_texto(org, tipos$fecha[i]))
          )
        }),

        # Bind focusout on every rate input so Shiny only sees a value when the
        # user leaves the field — not on every keystroke.
        tags$script(HTML(paste0(
          "(function(){",
            "$(document).off('.cffxblur')",
            paste0(lapply(foreign, function(cur) {
              sel  <- paste0("#", ns(paste0("fx_rate_", tolower(cur))))
              bkey <- paste0(ns(paste0("fx_rate_", tolower(cur))), "_blur")
              paste0(
                ".on('focusout.cffxblur','", sel, "',function(){",
                  "if(!String(this.value||'').trim()) return;",
                  "var v=hdNumero.valor(this);",
                  "Shiny.setInputValue('", bkey, "',v===null?'':v,{priority:'event'});",
                "})"
              )
            }), collapse = ""),
          ";})()"
        )))
      )
    })

    # ── Dynamic FX observers (registered once per currency) ──────────────────
    # Currencies can change as SAP data loads; register observers for new ones.

    available_foreign <- reactive({
      .cf_foreign_curs(shared, base_ef())
    })

    observe({
      new_curs <- setdiff(available_foreign(), .registered_curs)
      if (!length(new_curs)) return()

      lapply(new_curs, function(cur) {
        local({
          cur_ <- cur

          # FX mode (Live / date) toggle
          # TODO(forecasting-fx): when mode toggles to "date", seed rv$fx_rates[[cur_]]
          # via resolve_fx_rate(cur_, rv$base_cur, "date", rv$fx_dates[[cur_]] %||% Sys.Date())
          # instead of leaving the last known rate in place.
          observeEvent(input[[ paste0("fx_mode_", tolower(cur_)) ]], {
            mode <- rv$fx_modes[[cur_]] %||% "live"
            rv$fx_modes[[cur_]] <- if (mode == "live") "date" else "live"
            if (rv$fx_modes[[cur_]] == "date" && is.null(rv$fx_dates[[cur_]])) {
              rv$fx_dates[[cur_]] <- hoy_usuario()   # T131 A2: the user's day, as the dateInput
            }
          }, ignoreInit = TRUE)

          # FX date picker (visible only when mode == "date")
          # TODO(forecasting-fx): on date change, update rv$fx_rates[[cur_]] via
          # resolve_fx_rate(cur_, rv$base_cur, "date", as.Date(d)) instead of keeping
          # the user-entered override as the sole source of truth.
          observeEvent(input[[ paste0("fx_date_", tolower(cur_)) ]], {
            d <- input[[ paste0("fx_date_", tolower(cur_)) ]]
            if (!is.null(d) && !is.na(as.Date(d))) {
              rv$fx_dates[[cur_]] <- as.Date(d)
            }
          }, ignoreInit = TRUE)

          # FX rate — observe the blur shadow input (fires only on focusout / Enter,
          # not on every keystroke). The JS in fx_section_ui sets fx_rate_{cur}_blur.
          observeEvent(input[[ paste0("fx_rate_", tolower(cur_), "_blur") ]], {
            r <- input[[ paste0("fx_rate_", tolower(cur_), "_blur") ]]
            # T66: a typed text ('' from the script), 0 or a negative is
            # told, not dropped silently.
            rev_r <- hd_numero_revisar(r, tr("tablas.flujo.fx.tipo_de", par = paste0(cur_, "/", base_ef())),
                                       min = 0.0001)
            if (!rev_r$ok) showNotification(rev_r$aviso, type = "warning")
            if (rev_r$ok) {
              r <- rev_r$valor
              rv$fx_rates[[ cur_ ]] <- r
              # Kept for the day on the server too (monedas fase 2), so
              # Exportar and a later session show it as "Escrito por ti". A
              # failed save is logged: this session still uses the rate.
              tryCatch(fx_escrito_guardar(cliente(), tryCatch(shared$current_user(), error = function(e) NULL),
                                          cur_, base_ef(), r),
                       error = function(e) {
                         message("[cashflow_preview] tipo escrito no guardado: ", conditionMessage(e))
                         # T74: told, like its twin in Exportar; this session still uses the rate.
                         showNotification(tr("tablas.flujo.fx.no_guardado"), type = "warning", duration = 6)
                       })
            }
          }, ignoreInit = TRUE)
        })
      })

      .registered_curs <<- c(.registered_curs, new_curs)
    })

    # ── Stage 3: Data pipeline ────────────────────────────────────────────────
    # Mirrors the export pipeline exactly. Guarded by req(cf_preview_open()) so
    # it never fires while the panel is hidden — no cost to calendar performance.
    # Debounced 400 ms so rapid FX-rate edits don't thrash build_export_combined_df.

    .preview_raw <- reactive({
      req(isTRUE(shared$cf_preview_open()))
      ic_val <- tryCatch(shared$ic_mode[["AR"]](), error = function(e) "exclude")
      build_export_combined_df(shared, ic_mode_val = ic_val)
    })

    preview_export_data <- reactive({
      req(isTRUE(shared$cf_preview_open()))
      df_raw <- .preview_raw()
      req(!is.null(df_raw))

      tags_df  <- tryCatch(shared$tags_db(),      error = function(e) NULL)
      emp_sel  <- tryCatch(shared$empresa_sel(),   error = function(e) character(0)) %||% character(0)
      # Fused: every rate of tipos_rv() (a currency without one stops the
      # table, never counts 1.0); by currency: none.
      fx_vec   <- if (identical(rv$currency_mode, "fused")) fx_tipos_valores(tipos_rv()) else c()

      build_cashflow_export_data(
        df            = df_raw,
        tags_df       = tags_df,
        emp_sel       = emp_sel,
        date_from     = rv$date_from,
        date_to       = rv$date_to,
        grouping      = rv$grouping,
        currency_mode = rv$currency_mode,
        base_cur      = base_ef(),
        fx_rates      = fx_vec
      )
    }) |> debounce(400)

    # ── Stage 4: the table (engine) ───────────────────────────────────────────
    # A pipeline error is logged and shows as no rows ("Sin movimientos ..."),
    # as before; while the data isn't ready the engine says it is loading.
    ed_tabla <- reactive({
      tryCatch(preview_export_data(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        message("[CF_PREVIEW] pipeline error: ", conditionMessage(e))
        NULL
      })
    })
    filas_tabla <- reactive(cashflow_tabla_datos(ed_tabla(), cf_day0_rv()))
    # Today in the browser's zone, the day the range buttons use.
    cols_tabla  <- reactive({
      ed <- ed_tabla()
      cashflow_tabla_columnas(ed$bucket_labels %||% character(0), ed$all_buckets,
                              ed$grouping_used %||% "daily", hoy_usuario())
    })

    tabla <- hd_table_server(
      "tabla", tabla = "flujo_caja", datos = filas_tabla, columnas = cols_tabla,
      piezas = c("sumas_columnas", "filas_resumen", "edicion_celda", "dinero_compacto", "tono_celda",
                 "expandir", "etiquetas"),
      # The base first, then by number of documents (T39, rule 2); counted on
      # the documents, not on the table rows (every currency has the same rows).
      secciones = list(list(campo = "Moneda", orden = function()
        monedas_para_filtrar(.cf_monedas_de_datos(shared), base_ef()))),
      grupo = c("Moneda", "Tipo"),
      vacio = "tablas.flujo.vacio")

    # ── Día 0: typed in the position row's cell (per currency) ───────────────
    # What was typed becomes the currency's Día 0 and the table is rebuilt
    # from it; the typed values are then let go (the data says it now).
    # Each send of the browser (its nonce) is taken once: t$ediciones() is
    # worked out again whenever the data changes (a client switch rebuilds
    # it), and an edit already taken must not come back as a new Día 0.
    nonce_tomado <- NULL
    observeEvent(tabla$ediciones(), {
      n <- input[["tabla-ediciones"]]$nonce
      if (is.null(n) || identical(n, nonce_tomado)) return()
      nonce_tomado <<- n
      e <- tabla$ediciones()
      e <- e[e$valido & startsWith(e$id, "acum|"), , drop = FALSE]
      if (!nrow(e)) return()
      vals <- cf_day0_rv()
      for (k in seq_len(nrow(e))) vals[[ sub("^acum\\|", "", e$id[k]) ]] <- as.numeric(e$valor[k])
      cf_day0_rv(vals)
      tabla$limpiar_ediciones()
      # [CAMBIA T17c] kept in the browser until it is changed, under the
      # client's own key; without a client, nowhere.
      llave <- .cf_dia0_llave(cliente())
      if (!is.null(llave))
        shinyjs::runjs(sprintf("try{localStorage.setItem(%s,JSON.stringify(%s));}catch(e){}", llave,
                               jsonlite::toJSON(vals, auto_unbox = TRUE, digits = NA)))
    }, ignoreInit = TRUE)

    # A Día 0 is a balance of one client: switching client starts from none
    # and reads that client's key, never another's. Read on opening too.
    # (cliente() is defined with the preview's state, above.)
    cliente_dia0 <- NULL
    observe({
      cid <- cliente()
      if (!identical(cid, cliente_dia0)) {
        cliente_dia0 <<- cid
        cf_day0_rv(list())
      }
      llave <- .cf_dia0_llave(cid)
      if (is.null(llave) || !isTRUE(shared$cf_preview_open())) return()
      shinyjs::runjs(sprintf(
        "(function(){ try { var d0 = JSON.parse(localStorage.getItem(%s) || '{}');
           if (d0 && typeof d0 === 'object') Shiny.setInputValue('%s', {cliente: %s, valores: d0}, {priority:'event'});
         } catch(e) {} })();",
        llave, ns("dia0_guardado"), jsonlite::toJSON(cid, auto_unbox = TRUE)))
    })

    # What the browser kept: only for the client it was read for (an answer
    # that arrives after a switch is dropped), only finite numbers under a
    # currency's code; what was typed in the session wins.
    observeEvent(input$dia0_guardado, {
      g <- input$dia0_guardado
      if (!is.list(g) || !identical(g$cliente, cliente())) return()
      g <- g$valores
      if (!is.list(g) || !length(g) || is.null(names(g))) return()
      vals <- cf_day0_rv()
      for (cur in names(g)) {
        v <- suppressWarnings(as.numeric(g[[cur]]))
        if (grepl("^[A-Z]{3}$", cur) && length(v) == 1L && is.finite(v) && is.null(vals[[cur]])) vals[[cur]] <- v
      }
      cf_day0_rv(vals)
    }, ignoreInit = TRUE)

    # ── Export shortcut (Stage 5) ─────────────────────────────────────────────
    # Fires shared$cf_preview_prefill with the current preview settings so that
    # setup_cashflow_export_server() can pre-fill the export modal.
    observeEvent(input$btn_export, {
      shared$cf_preview_prefill(list(
        date_from     = rv$date_from,
        date_to       = rv$date_to,
        grouping      = rv$grouping,
        currency_mode = rv$currency_mode,
        base_cur      = base_ef(),
        fx_rates      = rv$fx_rates
      ))
    }, ignoreInit = TRUE)

    # For tests (testServer): what the table gets.
    invisible(list(datos = filas_tabla, columnas = cols_tabla, tabla = tabla, day0 = cf_day0_rv))
  })
}
