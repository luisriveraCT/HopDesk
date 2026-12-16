# =============================================================================
# R/treasury_map_module.R — Treasury Cash Flow Map
# =============================================================================
# Visualizes intercompany cash flow as a directed graph.
# Nodes = group companies (with bank balances); Edges = IC AR balances.
# AR invoice (Empresa X, Parte Y) → Y owes X → edge Y→X.
# Sub-module called from interco_module.R.
# =============================================================================

# ── Helpers ───────────────────────────────────────────────────────────────────

# Match SAP Parte display names → company initials (case-insensitive, partial).
.tm_parte_to_ini <- function(parte_vec, cmap) {
  inv_map <- setNames(names(cmap), unname(cmap))
  lc_keys <- tolower(names(inv_map))

  vapply(parte_vec, function(p) {
    lp <- tolower(trimws(p %||% ""))
    if (!nzchar(lp)) return(NA_character_)
    idx <- which(lc_keys == lp)
    if (length(idx)) return(inv_map[[idx[1]]])
    idx2 <- which(startsWith(lp, lc_keys) | startsWith(lc_keys, lp))
    if (length(idx2)) return(inv_map[[idx2[1]]])
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# Bank balance per company per currency.
# Returns named list: result[[ini]][[currency]] = numeric. A currency with no
# account is absent (readers use `%||% NA_real_`). `base`: the client's base
# currency, for an account whose Moneda is empty or unknown.
.tm_bank_balances <- function(shared, base = MONEDA_BASE_OMISION) {
  cmap   <- tryCatch(shared$company_map(), error = function(e) c())
  result <- setNames(lapply(names(cmap), function(ini) list()), names(cmap))

  ctas <- tryCatch(
    if (!is.null(shared$ctas_cuentas)) shared$ctas_cuentas() else NULL,
    error = function(e) NULL
  )
  if (is.null(ctas) || !nrow(ctas)) return(result)

  cts_active <- ctas[!is.na(ctas$activa) & ctas$activa == TRUE, , drop = FALSE]
  if (!nrow(cts_active)) return(result)

  movs <- tryCatch(shared$bancos_movimientos(), error = function(e) NULL)

  for (i in seq_len(nrow(cts_active))) {
    ct <- cts_active[i, ]

    emp_raw <- trimws(ct$Empresa %||% "")
    ini <- if (emp_raw %in% names(cmap)) emp_raw
           else if (emp_raw %in% unname(cmap)) names(cmap)[cmap == emp_raw][1]
           else NA_character_
    if (is.na(ini)) next

    # "Pesos" / "Dólares" / a catalog code; anything else, the base (T36:
    # an EUR account used to be added to the pesos).
    mon <- ppl_moneda_cuenta(ct$Moneda, base)

    saldo_ini <- as.numeric(ct$saldo_inicial %||% 0)
    if (is.na(saldo_ini)) saldo_ini <- 0

    if (!is.null(movs) && nrow(movs)) {
      movs_ct <- movs[
        !is.na(movs$cuenta_id) & movs$cuenta_id == ct$id &
        !is.na(movs$eliminado) & !movs$eliminado &
        (is.na(movs$fuente) | movs$fuente != "agenda"), , drop = FALSE]
      saldo <- saldo_ini + sum(movs_ct$abono, na.rm = TRUE) - sum(movs_ct$cargo, na.rm = TRUE)
    } else {
      saldo <- saldo_ini
    }

    cur_val <- result[[ini]][[mon]] %||% NA_real_
    result[[ini]][[mon]] <- if (is.na(cur_val)) saldo else cur_val + saldo
  }
  result
}

# BFS: all paths from any node → target, max max_hops hops.
# edges_df: data.frame(from, to) with company initials.
# Returns list of character vectors (each a path, e.g. c("NCS","NL","NTS")).
.tm_bfs_paths <- function(edges_df, target_ini, max_hops = 3) {
  if (is.null(edges_df) || !nrow(edges_df)) return(list())

  all_nodes <- unique(c(edges_df$from, edges_df$to))
  adj <- setNames(vector("list", length(all_nodes)), all_nodes)
  for (n in all_nodes) adj[[n]] <- character()
  for (i in seq_len(nrow(edges_df))) {
    f <- edges_df$from[i]; t <- edges_df$to[i]
    if (!is.na(f) && !is.na(t) && f != t)
      adj[[f]] <- unique(c(adj[[f]], t))
  }

  paths <- list()
  for (src in setdiff(all_nodes, target_ini)) {
    queue <- list(src)
    while (length(queue) > 0) {
      path  <- queue[[1]]; queue <- queue[-1]
      last  <- path[length(path)]
      if (last == target_ini) {
        if (length(path) > 1) paths <- c(paths, list(path))
        next
      }
      if (length(path) > max_hops) next
      for (nxt in (adj[[last]] %||% character())) {
        if (!nxt %in% path) queue <- c(queue, list(c(path, nxt)))
      }
    }
  }
  paths
}

.tm_fmt <- function(x, cur) {
  if (is.na(x)) return("\u2014")
  monto_moneda(abs(x), cur, decimales = 0L)   # "1,234 MXN": the code after (T55c); the arrow gives the direction
}

# The payment plan's total per currency, in the order the currencies first
# appear in the plan: c(MXN = 3500, USD = 300). Every item has its Moneda
# (the add sets it from the invoice's currency).
.tm_plan_totales <- function(plan) {
  mon <- vapply(plan, function(x) as.character(x$Moneda %||% NA_character_), character(1))
  imp <- vapply(plan, function(x) as.numeric(x$Importe %||% 0), numeric(1))
  orden <- unique(mon)
  stats::setNames(vapply(orden, function(m) sum(imp[mon %in% m], na.rm = TRUE), numeric(1)), orden)
}

# SVG node image with gradient fill — base64-encoded data URI.
# vis.js renders on canvas (not CSS), so gradients require SVG embedding.
# Square canvas (sz×sz) so vis.js aspect-ratio scaling doesn't distort the ellipse.
# `tema`: the session's theme. SVG in a data: URI cannot read var(--hd-*),
# so the colours are resolved here (TEMA stage 4); read inside map_data(),
# a change of theme redraws.
.tm_node_svg <- function(ini, bal_lbl, is_tgt, bv, tema = tema_de_sesion()) {
  sz <- 120L; cx <- 60L; cy <- 60L
  rx <- 56L;  ry <- 24L   # wide, flat ellipse inside square canvas
  col <- function(rol) tema_color(rol, tema)

  # ── Color scheme ───────────────────────────────────────────────────────────
  if (is_tgt) {
    g1 <- col("leg-encabezado-hover-4a6fa5"); g2 <- col("leg-encabezado-1a2e5a")   # navy: light -> deep
    fc <- col("encabezado-texto");  sc <- col("leg-encabezado-borde-0f1e3d")
    tc <- tema_mezcla("encabezado-texto", 68, tema)
  } else if (!is.na(bv) && bv > 0) {
    g1 <- col("leg-exito-suave-6ee7b7"); g2 <- col("leg-exito-059669")   # in favour: mint -> deep green
    fc <- col("leg-exito-texto-064e3b");  sc <- col("leg-exito-047857")
    tc <- col("exito-texto")
  } else if (!is.na(bv) && bv <= 0) {
    g1 <- col("leg-peligro-suave-fda4af"); g2 <- col("leg-peligro-be123c")   # against: blush -> deep rose
    fc <- col("leg-peligro-texto-4c0519");  sc <- col("leg-peligro-9f1239")
    tc <- col("leg-peligro-texto-881337")
  } else {
    g1 <- col("leg-superficie-2-e2e8f0"); g2 <- col("leg-texto-tenue-94a3b8")   # no balance: light -> medium
    fc <- col("leg-texto-1e293b");  sc <- col("leg-texto-2-64748b")
    tc <- col("leg-texto-2-475569")
  }

  uid <- ini   # company initials are unique alphanumeric — safe as SVG id suffix

  svg <- paste0(
    '<svg xmlns="http://www.w3.org/2000/svg" width="', sz, '" height="', sz, '">',
    '<defs>',
      '<linearGradient id="g', uid, '" x1="15%" y1="0%" x2="85%" y2="100%">',
        '<stop offset="0%" stop-color="', g1, '"/>',
        '<stop offset="100%" stop-color="', g2, '"/>',
      '</linearGradient>',
      '<filter id="sh', uid, '" x="-18%" y="-30%" width="136%" height="160%">',
        '<feDropShadow dx="0" dy="2" stdDeviation="3.5" flood-opacity="0.22"/>',
      '</filter>',
    '</defs>',
    '<ellipse cx="', cx, '" cy="', cy, '" rx="', rx, '" ry="', ry, '"',
      ' fill="url(#g', uid, ')" stroke="', sc, '" stroke-width="2"',
      ' filter="url(#sh', uid, ')"/>',
    # Company initials — bold, larger
    '<text x="', cx, '" y="', cy - 5L, '"',
      ' text-anchor="middle" dominant-baseline="middle"',
      ' font-family="system-ui,-apple-system,BlinkMacSystemFont,sans-serif"',
      ' font-size="15" font-weight="700" letter-spacing="0.4"',
      ' fill="', fc, '">', htmltools::htmlEscape(ini), '</text>',
    # Balance label — smaller, lighter
    '<text x="', cx, '" y="', cy + 11L, '"',
      ' text-anchor="middle" dominant-baseline="middle"',
      ' font-family="system-ui,-apple-system,BlinkMacSystemFont,sans-serif"',
      ' font-size="9.5" font-weight="500"',
      ' fill="', tc, '">', htmltools::htmlEscape(bal_lbl), '</text>',
    '</svg>'
  )

  paste0("data:image/svg+xml;base64,",
         base64enc::base64encode(charToRaw(enc2utf8(svg))))
}

# =============================================================================
# UI
# =============================================================================

treasuryMapUI <- function(id) {
  ns <- NS(id)
  div(
    class = "tm-wrap",
    tags$style(HTML("
      /* ── Outer container ── */
      .tm-wrap { padding: 4px 0 12px; }

      /* ── Controls bar ── */
      .tm-controls {
        display: flex;
        gap: 12px;
        align-items: flex-end;
        margin-bottom: 12px;
        flex-wrap: wrap;
      }
      .tm-controls .form-label {
        font-size: .75rem;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: .04em;
        color: var(--hd-texto-2);
        margin-bottom: 4px;
      }

      /* ── Graph card ── */
      .tm-graph-card {
        border: 1px solid var(--hd-borde);
        border-radius: 10px;
        overflow: hidden;
        background: var(--hd-superficie);
        box-shadow: var(--hd-leg-sombra-000000-17659d);
      }
      .tm-graph-card .vis-network canvas {
        background: transparent !important;
      }

      /* ── Bottom panels row ── */
      .tm-panels-row {
        display: flex;
        gap: 12px;
        margin-top: 12px;
      }

      /* ── Generic panel card ── */
      .tm-panel {
        flex: 1;
        border: 1px solid var(--hd-borde);
        border-radius: 10px;
        background: var(--hd-superficie);
        box-shadow: var(--hd-leg-sombra-000000-0504d0);
        min-width: 0;
        overflow: hidden;
      }
      .tm-panel-header {
        background: var(--hd-superficie-2);
        border-bottom: 1px solid var(--hd-borde);
        padding: 9px 14px 8px;
        display: flex;
        align-items: center;
        gap: 7px;
      }
      .tm-panel-header .tm-panel-title {
        font-size: .82rem;
        font-weight: 700;
        color: var(--hd-texto);
        letter-spacing: .01em;
        margin: 0;
      }
      .tm-panel-body { padding: 10px 14px 12px; }

      /* ── Route rows ── */
      .tm-route {
        display: flex;
        align-items: center;
        gap: 6px;
        padding: 5px 0;
        border-bottom: 1px solid var(--hd-leg-borde-f3f4f6);
        font-size: .82rem;
      }
      .tm-route:last-child { border-bottom: none; }
      .tm-route-path { font-weight: 600; color: var(--hd-leg-texto-1f2937); }
      .tm-route-amt  { font-size: .75rem; color: var(--hd-texto-tenue); margin-left: auto; }

      /* ── Hop badges ── */
      .tm-badge-direct { background:var(--hd-leg-exito-suave-d1fae5); color:var(--hd-exito-texto); border:1px solid var(--hd-leg-exito-suave-6ee7b7); font-size:.7rem; padding:1px 7px; border-radius:99px; font-weight:700; }
      .tm-badge-2      { background:var(--hd-leg-aviso-suave-fef9c3); color:var(--hd-leg-aviso-texto-854d0e); border:1px solid var(--hd-leg-aviso-fde047); font-size:.7rem; padding:1px 7px; border-radius:99px; font-weight:700; }
      .tm-badge-3      { background:var(--hd-peligro-suave); color:var(--hd-leg-peligro-texto-991b1b); border:1px solid var(--hd-leg-peligro-suave-fca5a5); font-size:.7rem; padding:1px 7px; border-radius:99px; font-weight:700; }

      /* ── Plan items ── */
      .tm-plan-item {
        display: flex;
        justify-content: space-between;
        align-items: center;
        padding: 4px 0;
        border-bottom: 1px solid var(--hd-leg-borde-f3f4f6);
        font-size: .81rem;
        color: var(--hd-texto);
      }
      .tm-plan-item:last-child { border-bottom: none; }
      .tm-plan-item .tm-plan-amt { font-variant-numeric: tabular-nums; color: var(--hd-texto-2); }
      .tm-plan-total {
        display: flex;
        justify-content: space-between;
        align-items: center;
        font-weight: 700;
        font-size: .84rem;
        color: var(--hd-leg-texto-111827);
        margin-top: 8px;
        padding-top: 8px;
        border-top: 2px solid var(--hd-borde);
      }

      /* ── Edge detail panel ── */
      .tm-edge-panel {
        margin-top: 12px;
        border: 1px solid var(--hd-borde);
        border-left: 4px solid var(--hd-leg-acento-f97316);
        border-radius: 10px;
        background: var(--hd-superficie);
        box-shadow: var(--hd-leg-sombra-000000-0504d0);
        overflow: hidden;
      }
      .tm-edge-panel.tm-edge-empty {
        border-left-color: var(--hd-leg-borde-fuerte-d1d5db);
        background: var(--hd-superficie-2);
      }
      .tm-edge-panel-header {
        background: var(--hd-leg-acento-p8-fff7ed);
        border-bottom: 1px solid var(--hd-leg-acento-p35-fed7aa);
        padding: 9px 14px 8px;
        display: flex;
        align-items: center;
        gap: 8px;
      }
      .tm-edge-panel-header.tm-edge-header-empty {
        background: var(--hd-superficie-2);
        border-bottom-color: var(--hd-borde);
      }
      .tm-edge-panel-body { padding: 10px 14px 12px; }

      /* ── Empty state text ── */
      .tm-empty {
        color: var(--hd-texto-tenue);
        font-size: .82rem;
        font-style: italic;
        margin: 0;
      }
    ")),

    # ── Controls ──────────────────────────────────────────────────────────────
    div(class = "tm-controls",
      div(
        tags$label(tr("tablas.mapa.empresa_objetivo"), class = "form-label d-block"),
        selectInput(ns("target_co"), NULL,
                    choices = character(0),  # filled per session by the observe() in the server
                    width = "230px")
      ),
      div(
        tags$label(tr("tablas.mapa.moneda"), class = "form-label d-block"),
        # The base and the data's currencies, filled by the server (T36).
        selectInput(ns("map_cur"), NULL, choices = character(0), width = "90px")
      )
    ),

    # ── Graph canvas ──────────────────────────────────────────────────────────
    # PERF23 partida 4: the widget (and with it vis, visNetwork-binding and
    # htmlwidgets, ~860 KB) comes from the server (output$map_net_ui) when the
    # map's view is first seen -- Interco keeps that view display:none until
    # «Mapa IC», and Shiny suspends a hidden renderUI. Every other page
    # opening loads without the library.
    div(class = "tm-graph-card",
      uiOutput(ns("map_net_ui"))
    ),

    # ── Bottom: Routes + Payment plan ─────────────────────────────────────────
    div(class = "tm-panels-row",

      # Routes panel
      div(class = "tm-panel",
        div(class = "tm-panel-header",
          tags$span(icon("route"), style = "color:var(--hd-leg-primario-6366f1); font-size:.9rem;"),
          tags$p(class = "tm-panel-title", tr("tablas.mapa.rutas_titulo"))
        ),
        div(class = "tm-panel-body",
          uiOutput(ns("bfs_routes_ui"))
        )
      ),

      # Payment plan panel
      div(class = "tm-panel",
        div(class = "tm-panel-header",
          tags$span(icon("list-check"), style = "color:var(--hd-leg-exito-10b981); font-size:.9rem;"),
          tags$p(class = "tm-panel-title", tr("tablas.mapa.plan_titulo"))
        ),
        div(class = "tm-panel-body",
          uiOutput(ns("payment_plan_ui")),
          div(id = ns("send_btn_wrap"), style = "display:none; margin-top:8px;",
            actionButton(ns("send_to_agenda"),
                         tagList(icon("calendar-plus"), paste0(" ", tr("tablas.mapa.enviar_agenda"))),
                         class = "btn btn-sm btn-success")
          )
        )
      )
    ),

    # ── Edge detail (invoice list) ─────────────────────────────────────────────
    uiOutput(ns("edge_detail_ui"))
  )
}

# =============================================================================
# Server
# =============================================================================

treasuryMapServer <- function(id, shared, ic_invoices_rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    inv_map_rv <- reactive({
      cmap <- shared$company_map()
      setNames(names(cmap), unname(cmap))
    })

    observe({
      cmap <- shared$company_map()
      sel  <- isolate(input$target_co)
      if (is.null(sel) || !sel %in% names(cmap)) sel <- names(cmap)[1]
      updateSelectInput(session, "target_co",
                        choices  = setNames(names(cmap), unname(cmap)),
                        selected = sel)
    })

    # ── Currency (T36) ─────────────────────────────────────────────────────────
    # The client's base, in a reactiveVal: saving Ajustes with the same base
    # does not recompute the map.
    leer_base <- function() tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
      MONEDA_BASE_OMISION
    base <- reactiveVal(isolate(leer_base()))
    observe(base(leer_base()))
    # The currency the map shows: the selector's, the base until it is filled.
    moneda_sel <- reactive(input$map_cur %||% base())
    # The selector offers the base, then the currencies of the open IC invoices
    # and of the active bank accounts, by number of documents. A currency with
    # no balance is no use on a map of balances (Coordinador, T36 P2).
    monedas_mapa <- reactiveVal(NULL)
    observe({
      dat  <- tryCatch(ic_invoices_rv(), error = function(e) NULL)
      ar   <- if (is.list(dat) && is.data.frame(dat$ar)) dat$ar else NULL
      ctas <- tryCatch(if (is.function(shared$ctas_cuentas)) shared$ctas_cuentas(), error = function(e) NULL)
      de_ctas <- if (is.data.frame(ctas) && nrow(ctas) && "Moneda" %in% names(ctas)) {
        act <- if ("activa" %in% names(ctas)) ctas$activa %in% TRUE else rep(TRUE, nrow(ctas))
        ppl_moneda_cuenta(ctas$Moneda[act], base())
      } else character()
      m <- monedas_en_datos(c(if (!is.null(ar) && "Moneda" %in% names(ar)) as.character(ar$Moneda), de_ctas), base())
      if (!identical(m, isolate(monedas_mapa()))) monedas_mapa(m)
    })
    observeEvent(monedas_mapa(), {
      m   <- monedas_mapa()
      sel <- isolate(input$map_cur)
      updateSelectInput(session, "map_cur", choices = m,
                        selected = if (!is.null(sel) && sel %in% m) sel else m[1])
    })

    # ── State ──────────────────────────────────────────────────────────────────
    payment_plan  <- reactiveVal(list())
    selected_edge <- reactiveVal(NULL)   # list(from_ini, to_ini) or NULL
    # What writes (Agregar al plan, Enviar a Agenda) shows only with
    # can_register_payments; send_to_agenda still checks it on the server.
    .puede_registrar <- reactive(isTRUE(tryCatch(puede(shared$usuario(), "can_register_payments"),
                                                 error = function(e) FALSE)))

    # ── Edge summary (AR only, by currency) ────────────────────────────────────
    edges_summary <- reactive({
      dat <- tryCatch(ic_invoices_rv(), error = function(e) NULL)
      cur <- moneda_sel()
      ar  <- if (!is.null(dat)) dat$ar else NULL
      if (is.null(ar) || !nrow(ar)) return(NULL)

      amt_col <- if ("Saldo vencido" %in% names(ar)) "Saldo vencido" else "DocTotal"
      ar_c    <- ar[!is.na(ar$Moneda) & ar$Moneda == cur, , drop = FALSE]
      if (!nrow(ar_c)) return(NULL)

      ar_c$from_ini <- .tm_parte_to_ini(ar_c$Parte, shared$company_map())
      ar_c$to_ini   <- ar_c$.ini
      ar_c <- ar_c[!is.na(ar_c$from_ini) & !is.na(ar_c$to_ini) &
                    ar_c$from_ini != ar_c$to_ini, , drop = FALSE]
      if (!nrow(ar_c)) return(NULL)

      agg <- ar_c |>
        dplyr::group_by(from_ini, to_ini) |>
        dplyr::summarise(Total = sum(.data[[amt_col]], na.rm = TRUE),
                         Facturas = dplyr::n(), .groups = "drop") |>
        dplyr::filter(Total > 0)

      if (!nrow(agg)) NULL else agg
    })

    # ── Bank balances — recompute when IC data refreshes ───────────────────────
    bank_balances <- reactive({
      ic_invoices_rv()  # reactive dependency: refreshes together with IC data
      .tm_bank_balances(shared, base())
    })

    # ── visNetwork data ────────────────────────────────────────────────────────
    map_data <- reactive({
      cmap   <- shared$company_map()
      cur    <- moneda_sel()
      target <- input$target_co %||% names(cmap)[1]
      bal    <- bank_balances()
      esum   <- edges_summary()

      # Nodes — SVG image nodes with gradient fill
      nodes <- do.call(rbind, lapply(names(cmap), function(ini) {
        full    <- cmap[[ini]]
        bv      <- bal[[ini]][[cur]] %||% NA_real_
        is_tgt  <- identical(ini, target)
        bal_lbl <- if (!is.na(bv)) .tm_fmt(bv, cur) else tr("tablas.mapa.sin_datos")

        data.frame(
          id    = ini,
          label = "",          # text is embedded in SVG
          image = .tm_node_svg(ini, bal_lbl, is_tgt, bv),
          shape = "image",
          title = paste0("<b>", htmltools::htmlEscape(full), "</b><br/>",
                         tr("tablas.mapa.nodo_saldo", moneda = cur), " <b>", htmltools::htmlEscape(bal_lbl), "</b>"),
          size             = if (is_tgt) 44 else 36,   # vis.js renders at 2×size px
          borderWidth      = 0,
          borderWidthSelected = 0,
          # Keep color fields transparent — visual is fully in SVG
          color.background           = "#00000000",
          color.border               = "#00000000",
          color.highlight.background = "#00000000",
          color.highlight.border     = "#00000000",
          stringsAsFactors = FALSE
        )
      }))

      # Edges
      if (!is.null(esum) && nrow(esum)) {
        max_t <- max(esum$Total, na.rm = TRUE)
        edges <- do.call(rbind, lapply(seq_len(nrow(esum)), function(i) {
          r   <- esum[i, ]
          lbl <- .hd_dinero_compacto(r$Total)   # "350K", "1.5M" (T55c); the tooltip names the currency
          tema <- tema_de_sesion()
          data.frame(
            id    = i,
            from  = r$from_ini, to = r$to_ini,
            label = lbl,
            title = paste0("<b>", r$from_ini, " \u2192 ", r$to_ini, "</b><br/>",
                           .tm_fmt(r$Total, cur), "<br/>", tr("tablas.mapa.arista_facturas", n = r$Facturas)),
            arrows = "to",
            width  = 1 + 4 * (r$Total / max_t),
            color  = tema_color("leg-exito-texto-1b3a2a", tema),           # very dark green
            color.highlight = tema_color("leg-acento-00c4a7", tema),       # teal on selection
            color.hover     = tema_color("leg-exito-texto-2d6a4f", tema),  # dark green on hover
            font.size  = 11,
            font.color = tema_color("leg-exito-texto-1b3a2a", tema),       # match arrow color
            font.strokeWidth = 3,
            font.strokeColor = tema_mezcla("superficie", 92, tema),        # halo for legibility on the card
            stringsAsFactors = FALSE
          )
        }))
      } else {
        edges <- data.frame(id = integer(), from = character(), to = character(),
                            label = character(), arrows = character(), width = numeric(),
                            stringsAsFactors = FALSE)
      }

      list(nodes = nodes, edges = edges, esum = esum)
    })

    # ── Render graph ──────────────────────────────────────────────────────────
    # PERF23 partida 4: the widget's container, and its library with it, only
    # once the map's view can be seen (treasuryMapUI). Nothing it reads ever
    # changes, so it renders once per session.
    output$map_net_ui <- renderUI(visNetwork::visNetworkOutput(ns("map_net"), height = "400px"))
    output$map_net <- visNetwork::renderVisNetwork({
      md <- map_data()
      visNetwork::visNetwork(md$nodes, md$edges, width = "100%") |>
        visNetwork::visEdges(
          arrows = list(to = list(enabled = TRUE, scaleFactor = 0.65)),
          smooth = list(type = "curvedCW", roundness = 0.18)
          # No vis.js shadow on edges — edge labels need legibility on gradient bg
        ) |>
        visNetwork::visOptions(
          highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE)
        ) |>
        visNetwork::visPhysics(
          solver = "forceAtlas2Based",
          forceAtlas2Based = list(gravitationalConstant = -80, springLength = 150,
                                  centralGravity = 0.01)
        ) |>
        visNetwork::visLayout(randomSeed = 42) |>
        visNetwork::visInteraction(hover = TRUE) |>
        visNetwork::visEvents(
          click = sprintf(
            "function(e) { Shiny.setInputValue('%s', {nodes: e.nodes, edges: e.edges, nonce: Math.random()}, {priority:'event'}); }",
            ns("net_click")
          )
        )
    })

    # ── Update selected edge color via proxy (no full re-render) ──────────────
    observe({
      edge <- selected_edge()
      md   <- isolate(map_data())
      esum <- md$esum
      if (is.null(esum) || !nrow(esum)) return()

      proxy <- visNetwork::visNetworkProxy(ns("map_net"))

      # Reset all edges to default dark green
      visNetwork::visUpdateEdges(proxy,
        data.frame(id = seq_len(nrow(esum)), color = tema_color("leg-exito-texto-1b3a2a", tema_de_sesion()), stringsAsFactors = FALSE)
      )

      # Highlight selected edge in orange
      if (!is.null(edge)) {
        sel_idx <- which(esum$from_ini == edge$from_ini & esum$to_ini == edge$to_ini)
        if (length(sel_idx))
          visNetwork::visUpdateEdges(proxy,
            data.frame(id = sel_idx[1], color = tema_color("leg-acento-f97316", tema_de_sesion()), stringsAsFactors = FALSE)
          )
      }
    })

    # ── Unified click handler: node → set target; edge → show invoices ─────────
    observeEvent(input$net_click, {
      click <- input$net_click

      if (length(click$nodes) > 0) {
        node_id <- as.character(click$nodes[[1]])
        if (node_id %in% names(shared$company_map()))
          updateSelectInput(session, "target_co", selected = node_id)
        selected_edge(NULL)

      } else if (length(click$edges) > 0) {
        md      <- map_data()
        esum    <- md$esum
        if (is.null(esum)) return()
        edge_id <- suppressWarnings(as.integer(click$edges[[1]]))
        if (is.na(edge_id) || edge_id < 1 || edge_id > nrow(esum)) return()
        row <- esum[edge_id, ]
        selected_edge(list(from_ini = row$from_ini, to_ini = row$to_ini))

      } else {
        selected_edge(NULL)
      }
    }, ignoreNULL = TRUE)

    # ── BFS routes panel ──────────────────────────────────────────────────────
    output$bfs_routes_ui <- renderUI({
      target <- input$target_co %||% names(shared$company_map())[1]
      esum   <- edges_summary()
      if (is.null(esum) || !nrow(esum))
        return(tags$p(class = "tm-empty", tr("tablas.mapa.sin_saldos")))

      paths <- .tm_bfs_paths(
        data.frame(from = esum$from_ini, to = esum$to_ini, stringsAsFactors = FALSE),
        target, max_hops = 3
      )
      if (!length(paths))
        return(tags$p(class = "tm-empty",
                      tr("tablas.mapa.sin_rutas", empresa = target)))

      paths <- paths[order(vapply(paths, length, integer(1)))]

      tagList(lapply(paths, function(path) {
        hops <- length(path) - 1
        bottleneck <- Inf
        for (j in seq_len(hops)) {
          r <- esum[esum$from_ini == path[j] & esum$to_ini == path[j + 1], ]
          if (nrow(r)) bottleneck <- min(bottleneck, r$Total[1])
        }
        hop_lbl   <- if (hops == 1) tr("tablas.mapa.directo") else tr("tablas.mapa.pasos", n = hops)
        badge_cls <- if (hops == 1) "tm-badge-direct" else if (hops == 2) "tm-badge-2" else "tm-badge-3"
        amt_lbl   <- if (is.finite(bottleneck)) .tm_fmt(bottleneck, moneda_sel()) else ""

        div(class = "tm-route",
          tags$span(class = "tm-route-path", paste(path, collapse = " \u2192 ")),
          tags$span(class = badge_cls, hop_lbl),
          if (nzchar(amt_lbl))
            tags$span(class = "tm-route-amt", paste0(tr("tablas.mapa.max"), "\u00a0", amt_lbl))
        )
      }))
    })

    # ── Edge detail panel ─────────────────────────────────────────────────────
    output$edge_detail_ui <- renderUI({
      edge <- selected_edge()

      if (is.null(edge)) {
        return(
          div(class = "tm-edge-panel tm-edge-empty",
            div(class = "tm-edge-panel-header tm-edge-header-empty",
              tags$span(icon("hand-pointer"), style = "color:var(--hd-texto-tenue); font-size:.9rem;"),
              tags$p(class = "tm-panel-title", style = "color:var(--hd-texto-2); font-weight:500;",
                     tr("tablas.mapa.detalle_titulo"))
            ),
            div(class = "tm-edge-panel-body",
              tags$p(class = "tm-empty",
                     tr("tablas.mapa.detalle_ayuda"))
            )
          )
        )
      }

      # The panel depends on the edge only, never on its invoices: rebuilding
      # it when the data changed (another session confirming one) re-created
      # the table and dropped the user's marks, search and scroll. The engine
      # follows the data by itself, and says so when the edge has none.
      cmap <- isolate(shared$company_map())
      from_full <- cmap[[edge$from_ini]] %||% edge$from_ini
      to_full   <- cmap[[edge$to_ini]]   %||% edge$to_ini

      div(class = "tm-edge-panel",
        div(class = "tm-edge-panel-header",
          tags$span(icon("arrow-right-arrow-left"), style = "color:var(--hd-leg-acento-f97316); font-size:.9rem;"),
          tags$p(class = "tm-panel-title",
                 tagList(
                   tags$span(from_full),
                   tags$span(" \u2192 ", style = "color:var(--hd-leg-acento-f97316);"),
                   tags$span(to_full),
                   tags$span(
                     class = "fw-normal ms-2",
                     style = "font-size:.76rem; color:var(--hd-texto-tenue);",
                     tr("tablas.mapa.debe_a", de = edge$from_ini, a = edge$to_ini)
                   )
                 )),
          actionButton(ns("close_edge_detail"), icon("xmark"),
                       class = "btn btn-sm btn-outline-secondary ms-auto",
                       style = "padding:1px 7px; font-size:.78rem;",
                       title = tr("comun.cerrar"))
        ),
        # Without can_register_payments the invoices are only to read: no
        # "Agregar al plan" (the plan feeds "Enviar a Agenda").
        div(class = "tm-edge-panel-body",
          if (.puede_registrar())
            tags$p(class = "small text-muted mb-2",
                   tr("tablas.mapa.agregar_ayuda")),
          hd_table_ui(ns("arista_t")),
          if (.puede_registrar())
            actionButton(ns("add_to_plan"),
                         tagList(icon("plus"), paste0(" ", tr("tablas.mapa.agregar_plan"))),
                         class = "btn btn-sm btn-outline-primary mt-2",
                         style = "font-size:.8rem;")
        )
      )
    })

    observeEvent(input$close_edge_detail, selected_edge(NULL), ignoreInit = TRUE)

    # ── Invoice table ──────────────────────────────────────────────────────────
    # The edge's invoices in the order the table shows them (by due date).
    # Both the table and "Agregar al plan" build the list here, so they can't
    # disagree on which invoices belong to the edge.
    edge_invoices <- function(edge, ar, cur) {
      due_col <- "Fecha de vencimiento"
      sub <- ar[ar$.ini == edge$to_ini & !is.na(ar$Moneda) & ar$Moneda == cur, , drop = FALSE]
      sub$from_ini <- .tm_parte_to_ini(sub$Parte, shared$company_map())
      sub <- sub[!is.na(sub$from_ini) & sub$from_ini == edge$from_ini, , drop = FALSE]
      if (due_col %in% names(sub)) sub <- sub[order(sub[[due_col]]), , drop = FALSE]
      sub
    }
    # The edge's invoices on the engine, keyed by facturas_ids() (as
    # Intercompany's pair detail). "Agregar al plan" reads the selection as
    # those ids: it used to be DT positions mapped through the Documentos the
    # last render left, so a list that changed under the user (another
    # session confirming one of them) shifted the marks to other invoices.
    # Empty, never an error, before there is an edge or data: a datos() that
    # throws closes the whole session (2026-11-03).
    # D\u00edas: the same cuts the colour had (\u2264 0, 1\u201330, more than 30), as a badge
    # and as a number to sort by.
    .arista_tabla <- reactive({
      edge <- selected_edge()
      dat  <- tryCatch(ic_invoices_rv(), error = function(e) NULL)
      # The open invoices and, locked at $0, the already confirmed ones (the
      # ERP's are never removed from a view; Luis, 2026-11-04).
      ar   <- if (!is.null(dat)) dplyr::bind_rows(dat$ar, dat$ar_pagadas) else NULL
      sub  <- if (!is.null(edge) && is.data.frame(ar) && nrow(ar))
                edge_invoices(edge, ar, moneda_sel()) else NULL
      if (is.null(sub)) sub <- tibble::tibble(Empresa = character(), Moneda = character(), Documento = character())
      amt_col <- if ("Saldo vencido" %in% names(sub)) "Saldo vencido" else "DocTotal"
      col <- function(n, def = NA) if (n %in% names(sub)) sub[[n]] else rep(def, nrow(sub))
      dias  <- as.integer(hoy_usuario() - as.Date(col("Fecha de vencimiento")))   # T131 B5
      tramo <- ifelse(is.na(dias), "", ifelse(dias <= 0, "al_dia", ifelse(dias <= 30, "d1_30", "mas_30")))
      pagada <- col(".pagada", FALSE) %in% TRUE   # locked at $0: not selectable
      tramo[pagada] <- "pagada"
      data.frame(
        id        = facturas_ids(sub),
        Documento = as.character(col("Documento", "")),
        Factura   = as.character(col("Factura", "")),
        Contab    = as.Date(col("Fecha de contabilizaci\u00f3n")),
        Vence     = as.Date(col("Fecha de vencimiento")),
        Saldo     = as.numeric(col(amt_col, 0)),
        Moneda    = as.character(col("Moneda", "")),
        Tramo     = tramo,
        Dias      = dias,
        .bloqueada = pagada,
        stringsAsFactors = FALSE
      )
    })
    arista_t <- hd_table_server(
      "arista_t", tabla = "mapa_ic", datos = .arista_tabla,
      columnas = list(
        col_texto("Documento",  "tablas.interco.documento", recorte = FALSE),
        col_texto("Factura",    "tablas.interco.referencia", recorte = FALSE),
        col_fecha("Contab",     "tablas.interco.contabilizacion"),
        col_fecha("Vence",      "tablas.interco.vencimiento"),
        col_dinero("Saldo",     "tablas.interco.saldo", moneda = "Moneda"),
        col_texto("Moneda",     "tablas.interco.moneda", recorte = FALSE),
        col_insignia("Tramo",   "tablas.interco.tramo", mapa = list(
          al_dia = list(texto = "tablas.interco.al_dia", tono = "neutro"),
          d1_30  = list(texto = "tablas.interco.d1_30",  tono = "amarillo"),
          mas_30 = list(texto = "tablas.interco.mas_30", tono = "rojo"),
          pagada = list(texto = "tablas.interco.pagada", tono = "exito"))),
        col_numero("Dias",      "tablas.interco.dias", opcional = TRUE, visible = TRUE)
      ),
      vacio = "tablas.interco.detalle_vacio"
    )

    # ── Add to payment plan ────────────────────────────────────────────────────
    observeEvent(input$add_to_plan, {
      edge    <- selected_edge(); req(edge)
      sel_ids <- arista_t$seleccion()
      if (!length(sel_ids)) {
        showNotification(tr("tablas.interco.aviso.elige_factura"), type = "warning", duration = 2)
        return()
      }

      dat <- tryCatch(ic_invoices_rv(), error = function(e) NULL)
      ar  <- if (!is.null(dat)) dat$ar else NULL; req(!is.null(ar))

      cur     <- moneda_sel()
      amt_col <- if ("Saldo vencido" %in% names(ar)) "Saldo vencido" else "DocTotal"
      due_col <- "Fecha de vencimiento"

      cmap <- shared$company_map()
      sub  <- edge_invoices(edge, ar, cur)
      req(nrow(sub) > 0)

      selected  <- sub[stats::na.omit(match(sel_ids, facturas_ids(sub))), , drop = FALSE]
      new_items <- lapply(seq_len(nrow(selected)), function(i) {
        row <- selected[i, ]
        doc <- tryCatch(as.character(row[["Documento"]][1]), error = function(e)
                tryCatch(as.character(row[["Factura"]][1]), error = function(e) ""))
        list(
          from_ini  = edge$from_ini,
          to_ini    = edge$to_ini,
          from_full = cmap[[edge$from_ini]] %||% edge$from_ini,
          to_full   = cmap[[edge$to_ini]]   %||% edge$to_ini,
          Documento = doc,
          # The creditor's folio: how the send finds the debtor's AP invoice.
          Factura   = if ("Factura" %in% names(row)) as.character(row[["Factura"]][1]) else NA_character_,
          Importe   = as.numeric(row[[amt_col]][1] %||% 0),
          FechaVenc = tryCatch(as.character(as.Date(row[[due_col]][1])),
                               error = function(e) as.character(hoy_usuario())),   # T131 A5
          Moneda    = cur
        )
      })

      plan  <- payment_plan()
      exist <- vapply(plan, function(x) paste0(x$to_ini, "_", x$Documento), character(1))
      added <- 0L
      for (r in new_items) {
        key <- paste0(r$to_ini, "_", r$Documento)
        if (!key %in% exist) { plan <- c(plan, list(r)); exist <- c(exist, key); added <- added + 1L }
      }
      payment_plan(plan)
      showNotification(tr("tablas.interco.aviso.anadidas_plan", n = as.character(added)), type = "message", duration = 2)
    }, ignoreInit = TRUE)

    observeEvent(input$clear_plan, { payment_plan(list()) }, ignoreInit = TRUE)

    # ── Payment plan UI ────────────────────────────────────────────────────────
    output$payment_plan_ui <- renderUI({
      plan <- payment_plan()
      if (!length(plan)) {
        shinyjs::hide("send_btn_wrap")
        return(tags$p(class = "tm-empty",
                      tr("tablas.mapa.plan_vacio")))
      }
      if (.puede_registrar()) shinyjs::show("send_btn_wrap") else shinyjs::hide("send_btn_wrap")

      # One Total per currency: each item carries its invoice's Moneda, and the
      # plan can hold several (add MXN, switch the selector, add USD). With
      # more than one, each item says its own; with one, it looks as before.
      totales <- .tm_plan_totales(plan)
      varias  <- length(totales) > 1L

      div(
        tagList(lapply(plan, function(x) {
          div(class = "tm-plan-item",
            tags$span(paste0(x$from_ini, " \u2192 ", x$to_ini, " \u00b7 ", x$Documento)),
            tags$span(class = "tm-plan-amt",
                      if (varias) .tm_fmt(x$Importe, x$Moneda)
                      else monto_moneda(x$Importe, x$Moneda, decimales = 0L, codigo = FALSE))
          )
        })),
        tagList(lapply(names(totales), function(m)
          div(class = "tm-plan-total",
            tags$span(tr("tablas.mapa.total")),
            tags$span(.tm_fmt(totales[[m]], m))
          ))),
        actionButton(ns("clear_plan"), tagList(icon("trash"), paste0(" ", tr("tablas.mapa.limpiar"))),
                     class = "btn btn-sm btn-outline-danger mt-2",
                     style = "font-size:.76rem; padding:2px 8px;")
      )
    })

    # ── Send to Agenda de Hoy ──────────────────────────────────────────────────
    observeEvent(input$send_to_agenda, {
      plan <- payment_plan(); req(length(plan) > 0)
      # Sending to the Agenda needs can_register_payments on every path
      # (tests/test_agenda_permiso.R); denied, the plan stays as it is.
      if (!puede_o_avisa(shared, "can_register_payments")) return()

      # Read fresh from S3 first (safe_load_pagar_hoy -- mode-aware, found
      # 2026-07-25); a stale base here would silently drop another session's
      # concurrent stage/unstage.
      ph <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                         client_id = shared$effective_client_id()),
                    error = function(e) NULL) %||%
            tryCatch(shared$pagar_hoy_db(), error = function(e) NULL) %||%
            tibble::tibble(id = character(), ledger = character(), Empresa = character(),
                           Moneda = character(), Documento = character(), Parte = character(),
                           Importe = numeric(), FechaVenc = as.Date(character()),
                           staged_by = character(), staged_at = as.POSIXct(character()),
                           status = character())

      user_id <- tryCatch(as.character(shared$current_user()), error = function(e) "icmap")

      # The plan holds the creditor's AR invoices; what gets paid is the
      # debtor's AP invoice for the same folio (R/ic_mapa_llave.R). Items
      # without exactly one stay in the plan, unsent: confirming them would
      # close nothing and leave the debt open to be paid twice.
      ap_ic <- tryCatch(ic_invoices_rv()$ap, error = function(e) NULL)
      ap_de <- lapply(plan, ic_mapa_ap_deudor, ap = ap_ic, cmap = shared$company_map())
      sin_ap <- vapply(ap_de, is.null, logical(1))
      if (any(sin_ap))
        showNotification(sprintf(tr("comun.ic_sin_ap_deudor"), sum(sin_ap),
                                 paste(vapply(plan[sin_ap], function(x) x$Documento, character(1)), collapse = ", ")),
                         type = "warning", duration = 10)
      if (all(sin_ap)) return()
      ap_de <- ap_de[!sin_ap]

      # The Agenda row comes from agenda_filas_factura() (Luis, 2026-11-04:
      # confirming ALWAYS closes the invoice), built from the debtor's own AP
      # invoice that ic_mapa_ap_deudor() found: it carries that invoice's
      # identity, posting date included, which the confirmation copies, and
      # refuses on the server what is already confirmed.
      filas_ap <- dplyr::bind_rows(lapply(seq_along(ap_de), function(i) {
        x <- plan[!sin_ap][[i]]; a <- ap_de[[i]]
        r <- ap_ic[ap_ic$.ini == x$from_ini & ap_ic$Moneda == x$Moneda &
                     as.character(ap_ic$Documento) == a$Documento, , drop = FALSE][1, , drop = FALSE]
        r$Codigo <- a$Codigo
        r
      }))
      new_rows <- agenda_filas_factura(filas_ap, user_id, ledger = "AP",
                                       confirmaciones = tryCatch(isolate(shared$bancos_confirmados()),
                                                                 error = function(e) NULL))
      rech <- attr(new_rows, "rechazadas")
      if (length(rech))
        showNotification(tr("tablas.interco.ya_confirmadas", n = length(rech), docs = paste(rech, collapse = ", ")),
                         type = "warning", duration = 8)
      # All confirmed already: they leave the plan, the unmatched ones stay.
      quedan <- plan[sin_ap]
      if (!nrow(new_rows)) { payment_plan(quedan); return() }

      combined <- upsert_pagar_hoy(ph, new_rows)
      # A failed save used to be swallowed and announced as "enviadas": the
      # plan emptied and nothing reached the Agenda. Now it says so and the
      # plan stays as it was.
      guardado <- tryCatch({
        save_pagar_hoy(combined, shared$current_user(), client_id = shared$effective_client_id(), base = ph); TRUE
      }, error = function(e) { message("[treasury_map] send to Agenda: ", conditionMessage(e)); FALSE })
      if (!guardado) {
        showNotification(tr("comun.error_guardar"), type = "error", duration = 8)
        return()
      }
      shared$pagar_hoy_db(combined)
      payment_plan(plan[sin_ap])     # the unsent ones stay, for the user to see
      showNotification(tr("tablas.interco.aviso.enviadas_agenda", n = as.character(nrow(new_rows))),
                       type = "message", duration = 3)
      log_action(
        user        = user_id,
        module      = "treasury_map",
        action      = "enviar_ruta_a_agenda",
        description = paste0(nrow(new_rows), " factura(s) del plan de pago enviada(s) a Agenda de Hoy"),
        metadata    = list(n = nrow(new_rows), documentos = new_rows$Documento),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      )
    }, ignoreInit = TRUE)

    # ── Preset target from pagar_hoy button ───────────────────────────────────
    observe({
      req(!is.null(shared$ic_map_target))
      tgt <- shared$ic_map_target()
      req(!is.null(tgt), nzchar(tgt$ini %||% ""))
      if (tgt$ini %in% names(shared$company_map()))
        updateSelectInput(session, "target_co", selected = tgt$ini)
    })
  })
}
