# =============================================================================
# R/pasivos_table_pivot.R
# Stage 3: Pure data-shaping helpers for the Pasivos table view.
# No I/O, no reactives — fully testable standalone.
# =============================================================================

# The currencies present in `currencies` (one per row), in display order: the
# client's base first, then the data's by number of rows (monedas_en_datos(),
# R/monedas.R). Values come back as they are in the data, so they can be
# levels of a factor over it; an empty value goes last.
.pasivos_cur_order <- function(currencies, base = MONEDA_BASE_OMISION) {
  x <- as.character(currencies)
  x <- x[!is.na(x)]
  llenos <- x[nzchar(trimws(x))]
  orden <- monedas_en_datos(llenos, base)
  crudos <- unique(llenos)
  c(crudos[order(match(toupper(trimws(crudos)), orden), crudos)], unique(x[!nzchar(trimws(x))]))
}

# ── pasivos_table_build_long ──────────────────────────────────────────────────
# Build a LONG-form tibble of (row, date, cell_payload) used by the renderer.
#
# Inputs:
#   provisions         : tibble matching .schema_pasivos_provision()
#   manual_items       : manual_inv tibble filtered to ledger == "AP"
#   bancos_confirmados : bancos_confirmados tibble (eliminado=FALSE pre-filtered by caller)
#   liabilities        : tibble matching .schema_pasivos_liability()
#   filters            : list(empresa, categorias, subcategorias, currency, search, granularity,
#                             provision_type) — "todas" | "programadas" | "manuales"
#   base               : the client's base currency (shared$moneda_base_cliente());
#                        its rows go first, then the data's currencies (R/monedas.R)
#
# Returns: tibble with one row per (liability + date) combination.
pasivos_table_build_long <- function(provisions, manual_items,
                                     bancos_confirmados, liabilities,
                                     filters, fx = if (exists(".fx_para_mostrar", mode = "function")) .fx_para_mostrar() else NULL,
                                     base = MONEDA_BASE_OMISION, hoy = hoy_en()) {
  today <- as.Date(hoy)   # T131 B6: the module passes the user's day; never Sys.Date() (CM27)

  # ── 1. Apply liability filters ───────────────────────────────────────────────
  # An archived liability (estado "deleted") is out, provisions and all, as
  # in the Calendario since CM06 (Luis, 2026-11-04: T17b (a)).
  liabs_in_scope <- liabilities
  if (nrow(liabs_in_scope) && "estado" %in% names(liabs_in_scope))
    liabs_in_scope <- liabs_in_scope[is.na(liabs_in_scope$estado) | liabs_in_scope$estado != "deleted", , drop = FALSE]
  if (length(filters$empresa) > 0L) {
    liabs_in_scope <- liabs_in_scope[liabs_in_scope$empresa %in% filters$empresa, , drop = FALSE]
  }
  if (length(filters$categorias) > 0L) {
    liabs_in_scope <- liabs_in_scope[liabs_in_scope$categoria %in% filters$categorias, , drop = FALSE]
  }
  if (length(filters$subcategorias) > 0L) {
    liabs_in_scope <- liabs_in_scope[liabs_in_scope$subcategoria %in% filters$subcategorias, , drop = FALSE]
  }
  if (!is.null(filters$search) && nzchar(trimws(filters$search))) {
    pat <- strip_accents(tolower(trimws(filters$search)))
    nm_hit    <- grepl(pat, strip_accents(tolower(liabs_in_scope$nombre %||% "")), fixed = TRUE)
    parte_hit <- grepl(pat, strip_accents(tolower(liabs_in_scope$parte  %||% "")), fixed = TRUE)
    liabs_in_scope <- liabs_in_scope[nm_hit | parte_hit, , drop = FALSE]
  }

  # ── 2. Filter provisions to in-scope liabilities OR in-scope orphans ─────────
  if (!is.null(provisions) && nrow(provisions)) {
    in_scope_lib  <- !is.na(provisions$liability_id) &
                     provisions$liability_id %in% liabs_in_scope$id
    is_orphan     <- is.na(provisions$liability_id) | !nzchar(provisions$liability_id %||% "")
    emp_match     <- if (length(filters$empresa) > 0L)
                       provisions$empresa %in% filters$empresa
                     else rep(TRUE, nrow(provisions))
    provisions_in <- provisions[in_scope_lib | (is_orphan & emp_match), , drop = FALSE]
  } else {
    provisions_in <- provisions[integer(0), , drop = FALSE]
  }

  # ── 2b. Filter by provision type (todas / programadas / manuales) ────────────
  ptype <- filters$provision_type %||% "todas"
  if (ptype != "todas" && nrow(provisions_in)) {
    is_linked <- !is.na(provisions_in$liability_id) & nzchar(provisions_in$liability_id %||% "")
    if (ptype == "programadas") {
      provisions_in <- provisions_in[is_linked, , drop = FALSE]
    } else if (ptype == "manuales") {
      provisions_in <- provisions_in[!is_linked, , drop = FALSE]
    }
  }

  # ── 2c. Warn on unknown estados; keep only active lifecycle rows ─────────────
  known_estados <- c("provisional", "converted", "item_confirmed", "closed", "deleted")
  if (nrow(provisions_in)) {
    unknown <- setdiff(unique(provisions_in$estado), c(known_estados, NA_character_))
    if (length(unknown)) {
      warning("[pasivos_table] unknown estado values seen: ",
              paste(unknown, collapse = ", "),
              " — these rows will be dropped from the table.")
    }
    provisions_in <- provisions_in[
      !is.na(provisions_in$estado) &
        provisions_in$estado %in% c("provisional", "converted", "item_confirmed"),
      , drop = FALSE
    ]
  }

  # ── 3. Rows of the pending provisions; 4. of the converted / confirmed ones,
  # through their manual items ─────────────────────────────────────────────────
  # PERF20: by columns (.pasivos_filas_provision(), .pasivos_filas_item()); a
  # tibble per row was ~7.4 s of a cold opening in prod. CM21 holds: a row
  # that fails is left out alone and said in the log by id
  # (.pasivos_filas_seguras()); every other row is still shown.
  pendientes <- provisions_in[!provisions_in$estado %in% c("converted", "item_confirmed"), , drop = FALSE]
  partes <- list(.pasivos_filas_seguras(pendientes, "provision", pendientes$id, function(p)
    .pasivos_filas_provision(p, liabs_in_scope, base, fx, today)))
  if (!is.null(manual_items) && nrow(manual_items) &&
      "provision_id" %in% names(manual_items)) {
    conv_provs <- provisions_in[provisions_in$estado %in% c("converted", "item_confirmed"), , drop = FALSE]
    mi_match   <- manual_items[!is.na(manual_items$provision_id) &
                                manual_items$provision_id %in% conv_provs$id, , drop = FALSE]
    mi_id_de <- if ("id" %in% names(mi_match)) mi_match$id else rep(NA_character_, nrow(mi_match))
    partes <- c(partes, list(.pasivos_filas_seguras(mi_match, "manual item", mi_id_de, function(mi)
      .pasivos_filas_item(mi, conv_provs, liabs_in_scope, bancos_confirmados, base, today))))
  }

  # ── 5. Combine, de-dup, filter by currency ───────────────────────────────────
  rows_bind <- Filter(function(x) !is.null(x) && nrow(x), partes)
  if (!length(rows_bind)) {
    return(tibble::tibble(
      row_id = character(), row_label = character(),
      row_display_label = character(), row_is_fee = logical(),
      row_empresa = character(), row_categoria = character(),
      row_subcategoria = character(), row_parte = character(),
      row_moneda = character(), fecha = as.Date(character()),
      cell_kind = character(), cell_amount = numeric(), cell_currency = character(),
      cell_provision_id = character(), cell_manual_id = character(),
      cell_bancos_conf_id = character(), cell_has_override = logical(),
      cell_aprox = logical(), cell_overdue_severity = character()
    ))
  }
  long_df <- dplyr::bind_rows(rows_bind)

  # Deduplicate (row_id + fecha): if collision, sum amounts and keep first kind
  long_df <- long_df %>%
    dplyr::group_by(row_id, row_label, row_display_label, row_is_fee,
                    row_empresa, row_categoria, row_subcategoria,
                    row_parte, row_moneda, fecha, cell_currency) %>%
    dplyr::summarise(
      # T17b (Luis, P4): how many it adds up, and all their provision ids,
      # so the cell can say so and a click can list them. First: summarise()
      # goes in order, and below cell_provision_id becomes the first one.
      cell_n            = dplyr::n(),
      cell_ids          = paste(unique(stats::na.omit(cell_provision_id)), collapse = ","),
      cell_kind         = dplyr::first(cell_kind),
      cell_amount       = sum(cell_amount, na.rm = TRUE),
      cell_provision_id = dplyr::first(cell_provision_id),
      cell_manual_id    = dplyr::first(cell_manual_id),
      cell_bancos_conf_id = dplyr::first(cell_bancos_conf_id),
      cell_has_override = any(cell_has_override, na.rm = TRUE),
      cell_aprox        = any(cell_aprox, na.rm = TRUE),
      cell_overdue_severity = dplyr::first(cell_overdue_severity),
      .groups = "drop"
    )

  if (!is.null(filters$currency) && filters$currency != "All" && nzchar(filters$currency)) {
    long_df <- long_df[long_df$cell_currency == filters$currency, , drop = FALSE]
  }

  # ── 6. Sort: currency first (the base, then the data's), then by empresa/label ──
  cur_fac  <- factor(long_df$row_moneda, levels = .pasivos_cur_order(long_df$row_moneda, base))
  long_df <- long_df[order(cur_fac, long_df$row_empresa, long_df$row_categoria,
                            long_df$row_subcategoria, long_df$row_label, long_df$fecha), ]
  long_df
}

# ── PERF20: the rows of pasivos_table_build_long(), by columns ───────────────
# A value that may be missing: x itself, with `si_falta` where it is NA (and
# all of it when the column is not there) -- what `x[1] %||% si_falta` gave
# one row at a time.
.pasivos_o <- function(x, si_falta, n) {
  if (is.null(x) || !length(x)) return(rep(si_falta, n))
  x[is.na(x)] <- si_falta
  x
}

# Each value as a date, NA where it is not one (one at a time when the whole
# column does not convert: as before, a bad value is NA, not an error).
.pasivos_fechas <- function(x, n) {
  if (is.null(x) || !length(x)) return(rep(as.Date(NA), n))
  r <- tryCatch(as.Date(x), error = function(e) NULL)
  if (!is.null(r)) return(r)
  structure(vapply(seq_along(x), function(i)
    as.numeric(tryCatch(as.Date(x[i]), error = function(e) as.Date(NA))), numeric(1)), class = "Date")
}

# The liability of each row among those in scope (the first with its id), or
# NA: the row is an orphan.
.pasivos_su_pasivo <- function(lid, liabs) {
  j <- if (nrow(liabs)) match(lid, liabs$id, incomparables = NA) else rep(NA_integer_, length(lid))
  j[is.na(lid) | !nzchar(lid)] <- NA_integer_
  j
}

# CM21: one bad row must not take the others. `construir` builds the rows of
# a set at once; when it fails, it builds them one at a time and the rows that
# fail are left out alone, said in the log by id. NULL with no rows.
.pasivos_filas_seguras <- function(df, que, ids, construir) {
  if (is.null(df) || !nrow(df)) return(NULL)
  r <- tryCatch(construir(df), error = function(e) e)
  if (!inherits(r, "error")) return(r)
  partes <- lapply(seq_len(nrow(df)), function(k) tryCatch(construir(df[k, , drop = FALSE]), error = function(e) {
    message("[pasivos_table] ", que, " ", ids[k] %||% "?", " left out: ", conditionMessage(e))
    NULL
  }))
  partes <- Filter(function(x) !is.null(x) && nrow(x), partes)
  if (length(partes)) dplyr::bind_rows(partes) else NULL
}

# The pending provisions' cells: one row per provision with a payment date.
# An initial fee gets a row of its own under its liability, right after it.
.pasivos_filas_provision <- function(p, liabs_in_scope, base, fx, today) {
  n <- nrow(p)
  j <- .pasivos_su_pasivo(p$liability_id, liabs_in_scope)
  con_lib <- !is.na(j)
  is_fee <- as.character(p$origin) %in% "initial_fee"
  parent_label <- .pasivos_o(p$parte, tr("tablas.pasivos.sin_nombre"), n)
  parent_label[con_lib] <- liabs_in_scope$nombre[j[con_lib]]
  base_id <- paste0("orphan_", p$id); base_id[con_lib] <- p$liability_id[con_lib]
  occ_abs <- abs(as.integer(p$occurrence_index))
  row_id <- base_id
  row_id[is_fee] <- paste0(base_id[is_fee], "_fee_", occ_abs[is_fee])
  # Sort key of a fee: parent label + separator + fee index so fees always follow parent
  row_label <- parent_label
  row_label[is_fee] <- paste0(parent_label[is_fee], "\x01", sprintf("%04d", occ_abs[is_fee]))
  display <- parent_label
  display[is_fee] <- .pasivos_o(p$referencia, tr("tablas.pasivos.cargo_inicial"), n)[is_fee]
  categoria <- rep("regular", n); categoria[con_lib] <- liabs_in_scope$categoria[j[con_lib]]
  subcat <- rep("", n);           subcat[con_lib]    <- liabs_in_scope$subcategoria[j[con_lib]]
  moneda <- .pasivos_o(p$moneda_pago, base, n)

  eff_date <- .pasivos_fechas(p$fecha_efectiva, n)
  amount <- p$amount_pago
  hay_ov <- !is.na(p$amount_pago_override)
  amount[hay_ov] <- p$amount_pago_override[hay_ov]
  # banxico-fix: quoted in USD, paid in MXN -> today's FIX, "≈" (display only)
  ax <- if (exists("fx_monto_aprox", mode = "function")) fx_monto_aprox(p$amount_cotizado, p$cotizado_en, p$moneda_pago,
          p$amount_pago_override, fx) else list(aprox = rep(FALSE, n), importe_aprox = rep(NA_real_, n))
  aprox <- ax$aprox %in% TRUE
  amount[aprox] <- ax$importe_aprox[aprox]
  vencida <- eff_date < today

  r <- tibble::tibble(
    row_id            = row_id,
    row_label         = row_label,
    row_display_label = display,
    row_is_fee        = is_fee,
    row_empresa       = .pasivos_o(p$empresa, "", n),
    row_categoria     = categoria,
    row_subcategoria  = subcat,
    row_parte         = .pasivos_o(p$parte, "", n),
    row_moneda        = moneda,
    fecha             = eff_date,
    cell_kind         = ifelse(vencida, "overdue_provision", "provision"),
    cell_amount       = amount,
    cell_currency     = moneda,
    cell_provision_id = p$id,
    cell_manual_id    = NA_character_,
    cell_bancos_conf_id = NA_character_,
    cell_has_override = !is.na(p$amount_pago_override) | !is.na(p$fecha_efectiva_override),
    cell_aprox        = aprox,
    cell_overdue_severity = ifelse(vencida, "overdue_provision", ifelse(eff_date == today, "due_today", "none"))
  )
  r[!is.na(eff_date), , drop = FALSE]
}

# The converted / confirmed provisions' cells, through their manual items:
# on the item's due date. Paid (a current confirmation) leaves the table, no
# exception (rule 22; Luis, 2026-11-04: T17b (b)); a deleted confirmation
# doesn't count: bancos_confirmados comes through confirmaciones_vigentes().
.pasivos_filas_item <- function(mi, conv_provs, liabs_in_scope, bancos_confirmados, base, today) {
  jp <- match(mi$provision_id, conv_provs$id)   # a repeated provision id: the first
  mi <- mi[!is.na(jp), , drop = FALSE]; jp <- jp[!is.na(jp)]
  n <- nrow(mi)
  p <- conv_provs[jp, , drop = FALSE]
  j <- .pasivos_su_pasivo(p$liability_id, liabs_in_scope)
  con_lib <- !is.na(j)
  row_id <- paste0("orphan_", p$id); row_id[con_lib] <- p$liability_id[con_lib]
  row_label <- .pasivos_o(p$parte, "", n); row_label[con_lib] <- liabs_in_scope$nombre[j[con_lib]]
  categoria <- rep("regular", n); categoria[con_lib] <- liabs_in_scope$categoria[j[con_lib]]
  subcat <- rep("", n);           subcat[con_lib]    <- liabs_in_scope$subcategoria[j[con_lib]]
  moneda <- .pasivos_o(p$moneda_pago, base, n)

  fecha_col <- if ("FechaVenc" %in% names(mi)) "FechaVenc" else "Fecha de vencimiento"
  item_date <- .pasivos_fechas(mi[[fecha_col]], n)
  # No due date (the convert modal lets the date be cleared): shown on its
  # provision's date, so an unpaid item is not hidden; with neither, out.
  sin_fecha <- is.na(item_date)
  item_date[sin_fecha] <- .pasivos_fechas(p$fecha_efectiva, n)[sin_fecha]
  fuera <- sin_fecha & is.na(item_date)

  bc_col  <- if ("id" %in% names(bancos_confirmados)) "id" else
             if ("confirmacion_id" %in% names(bancos_confirmados)) "confirmacion_id" else ""
  bc_prov_col <- if ("provision_id" %in% names(bancos_confirmados)) "provision_id" else ""
  pagada <- if (nzchar(bc_col) && nzchar(bc_prov_col) && !is.null(bancos_confirmados) && nrow(bancos_confirmados)) {
    pv <- bancos_confirmados[[bc_prov_col]]
    p$id %in% pv[!is.na(pv)]
  } else rep(FALSE, n)
  vencida <- item_date < today
  mi_id <- if ("id" %in% names(mi)) mi$id else rep(NA_character_, n)

  r <- tibble::tibble(
    row_id            = row_id,
    row_label         = row_label,
    row_display_label = row_label,
    row_is_fee        = FALSE,
    row_empresa       = .pasivos_o(p$empresa, "", n),
    row_categoria     = categoria,
    row_subcategoria  = subcat,
    row_parte         = .pasivos_o(p$parte, "", n),
    row_moneda        = moneda,
    fecha             = item_date,
    cell_kind         = ifelse(vencida, "overdue_manual", "manual_item"),
    cell_amount       = if ("Importe" %in% names(mi)) mi$Importe else NA_real_,
    cell_currency     = moneda,
    cell_provision_id = p$id,
    cell_manual_id    = mi_id,
    cell_bancos_conf_id = NA_character_,
    cell_has_override = !is.na(p$amount_pago_override) | !is.na(p$fecha_efectiva_override),
    cell_aprox        = FALSE,
    cell_overdue_severity = ifelse(vencida, "overdue_manual", ifelse(item_date == today, "due_today", "none"))
  )
  # What the log says, row by row, once the rows are built.
  for (k in which(sin_fecha)) {
    if (fuera[k]) message("[pasivos_table] manual item ", mi_id[k] %||% "?",
                          " left out: no due date and its provision has none")
    else message("[pasivos_table] manual item ", mi_id[k] %||% "?",
                 " has no due date; shown on its provision's date ", format(item_date[k]))
  }
  r[!fuera & !pagada, , drop = FALSE]
}


# ── pasivos_table_pivot_wide ──────────────────────────────────────────────────
# Pivot the long tibble into a wide grid structure for display.
#
# Returns list(metadata_cols, date_cols, cells) where cells is indexed
# [[row_id]][[date_col_label]].
pasivos_table_pivot_wide <- function(long_df, granularity = "day",
                                     window_start, window_end, base = MONEDA_BASE_OMISION, hoy = hoy_en()) {
  # A long frame from before banxico-fix (no cell_aprox): nothing approximate.
  if (!"cell_aprox" %in% names(long_df)) long_df$cell_aprox <- rep(FALSE, nrow(long_df))

  # Generate date column labels for the window
  date_cols <- .pasivos_date_seq(window_start, window_end, granularity)

  # Empty-input shortcut
  if (is.null(long_df) || !nrow(long_df)) {
    return(list(
      metadata_cols = tibble::tibble(
        row_id = character(), row_label = character(),
        row_display_label = character(), row_is_fee = logical(),
        row_empresa = character(), row_categoria = character(),
        row_subcategoria = character(), row_parte = character(),
        row_moneda = character(), has_overdue = logical(), has_due_soon = logical(),
        has_very_soon = logical()
      ),
      date_cols = date_cols,
      cells     = list()
    ))
  }

  # Rows built by hand (tests) may come without the count / ids of T17b.
  if (!"cell_n" %in% names(long_df)) long_df$cell_n <- 1L
  if (!"cell_ids" %in% names(long_df)) long_df$cell_ids <- ifelse(is.na(long_df$cell_provision_id), "", long_df$cell_provision_id)

  # Map each fecha to a column label bucket
  long_df[["col_label"]] <- .pasivos_fecha_to_col(long_df$fecha, granularity)

  # Filter to window
  long_df <- long_df[long_df$col_label %in% date_cols, , drop = FALSE]

  # Aggregate within bucket for non-day granularities (sum amounts, merge kinds)
  if (granularity != "day") {
    long_df <- long_df %>%
      dplyr::group_by(row_id, row_label, row_display_label, row_is_fee,
                      row_empresa, row_categoria, row_subcategoria,
                      row_parte, row_moneda, col_label, cell_currency) %>%
      dplyr::summarise(
        cell_kind         = dplyr::first(cell_kind),
        cell_amount       = sum(cell_amount, na.rm = TRUE),
        fecha             = min(fecha),
        cell_provision_id = dplyr::first(cell_provision_id),
        cell_manual_id    = dplyr::first(cell_manual_id),
        cell_bancos_conf_id = dplyr::first(cell_bancos_conf_id),
        cell_has_override = any(cell_has_override, na.rm = TRUE),
        cell_aprox        = any(cell_aprox, na.rm = TRUE),
        cell_overdue_severity = dplyr::first(cell_overdue_severity),
        cell_n            = sum(cell_n),
        cell_ids          = paste(unique(unlist(strsplit(cell_ids[nzchar(cell_ids)], ",", fixed = TRUE))), collapse = ","),
        .groups = "drop"
      )
  }

  # Build metadata: one row per row_id (using first occurrence for labels)
  today_piv <- as.Date(hoy)   # T131 B6
  meta_raw <- long_df %>%
    dplyr::group_by(row_id) %>%
    dplyr::summarise(
      row_label         = dplyr::first(row_label),
      row_display_label = dplyr::first(row_display_label),
      row_is_fee        = dplyr::first(row_is_fee),
      row_empresa       = dplyr::first(row_empresa),
      row_categoria     = dplyr::first(row_categoria),
      row_subcategoria  = dplyr::first(row_subcategoria),
      row_parte         = dplyr::first(row_parte),
      row_moneda        = dplyr::first(row_moneda),
      has_overdue      = any(cell_overdue_severity %in% c("overdue_provision","overdue_manual"),
                             na.rm = TRUE),
      has_due_soon     = any(
        cell_kind %in% c("provision", "manual_item") &
        !is.na(fecha) & fecha >= today_piv & fecha <= today_piv + 7L,
        na.rm = TRUE
      ),
      # More-intense highlight: due today or within 2 days
      has_very_soon    = any(
        cell_kind %in% c("provision", "manual_item") &
        !is.na(fecha) & fecha >= today_piv & fecha <= today_piv + 2L,
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  # summarise() doesn't preserve sort order — re-sort by currency priority then label
  # so the render loop sees the base's rows first, then the data's currencies,
  # producing exactly one separator per currency group instead of one per
  # adjacent-currency boundary.
  meta_raw <- meta_raw[order(
    factor(meta_raw$row_moneda, levels = .pasivos_cur_order(long_df$row_moneda, base)),   # the long form's order
    meta_raw$row_empresa, meta_raw$row_categoria,
    meta_raw$row_subcategoria, meta_raw$row_label
  ), ]

  # Build cells: named list [[row_id]][[col_label]] = list of cell payload
  cells <- list()
  for (k in seq_len(nrow(long_df))) {
    r  <- long_df$row_id[k]
    cl <- long_df$col_label[k]
    cells[[r]][[cl]] <- list(
      cell_kind           = long_df$cell_kind[k],
      cell_amount         = long_df$cell_amount[k],
      cell_currency       = long_df$cell_currency[k],
      cell_provision_id   = long_df$cell_provision_id[k],
      cell_manual_id      = long_df$cell_manual_id[k],
      cell_bancos_conf_id = long_df$cell_bancos_conf_id[k],
      cell_has_override   = long_df$cell_has_override[k],
      cell_aprox          = if ("cell_aprox" %in% names(long_df)) long_df$cell_aprox[k] else FALSE,
      cell_overdue_severity = long_df$cell_overdue_severity[k],
      fecha               = long_df$fecha[k],
      cell_n              = long_df$cell_n[k],
      cell_ids            = long_df$cell_ids[k]
    )
  }

  list(metadata_cols = meta_raw, date_cols = date_cols, cells = cells)
}


# ── For the table engine (T17b step 3) ────────────────────────────────────────
# pasivos_tabla_datos(wide, liabilities): the wide pivot as hd_table rows --
# one per liability (or orphan, or fee), one money column per period
# (field .pasivos_campo(label)) with the cell's companion fields for the
# piece accion_celda:
#   .id     the provision's id; a cell that adds up several: "agg:<row>\t<label>"
#           (a click lists them, Luis P4); none: ""
#   .marca  pendiente (an item to pay) / vencida (an overdue item) / confirmada
#   .boton  provision (⚡ convert) / comprobante (↩ a converted one's receipt);
#           none on a cell that adds up several (its list has them)
#   .n      how many it adds up;  .mano  amount or date changed by hand
#   .tono   provision morado, overdue provision aviso, overdue item peligro,
#           pending item neutro, confirmed exito
# and per row .semaforo (vencida / muy_pronto / pronto), .nivel (1: a fee
# under its liability) and .acciones ("editar" only on a real liability).
.pasivos_campo <- function(lbl) paste0("c_", gsub("[^0-9A-Za-z]", "_", lbl))
.pasivos_celda_marca <- c(manual_item = "pendiente", overdue_manual = "vencida", confirmed_item = "confirmada")
.pasivos_celda_tono  <- c(provision = "morado", overdue_provision = "aviso", overdue_manual = "peligro",
                          manual_item = "neutro", confirmed_item = "exito")

pasivos_tabla_datos <- function(wide, liabilities = NULL, fx = if (exists(".fx_para_mostrar", mode = "function")) .fx_para_mostrar() else NULL) {
  ayuda_aprox <- if (exists("fx_aprox_ayuda", mode = "function")) fx_aprox_ayuda(fx) else ""   # the help of a "≈" cell (banxico-fix)
  meta <- wide$metadata_cols
  n <- nrow(meta)
  fee <- as.logical(meta$row_is_fee %||% rep(FALSE, n)); fee[is.na(fee)] <- FALSE
  bandera <- function(x) { x <- as.logical(x %||% rep(FALSE, n)); x[is.na(x)] <- FALSE; x }
  ov <- bandera(meta$has_overdue); vs <- bandera(meta$has_very_soon); ds <- bandera(meta$has_due_soon)
  reales <- if (!is.null(liabilities) && nrow(liabilities)) as.character(liabilities$id) else character(0)
  # For the engine's filters: an orphan (a manual provision, no liability)
  # has no category -- it shows under "(Sin valor)" (Luis: one filter, like
  # Buscar) -- and is "Manual"; the rest are "Programada".
  huerfana <- startsWith(as.character(meta$row_id), "orphan_")
  cat_txt <- vapply(as.character(meta$row_categoria %||% rep("", n)), function(k)
    if (is.na(k) || !k %in% c("regular", "financiero", "tarjeta")) "" else tr(paste0("tablas.pasivos.cat.", k)),
    character(1), USE.NAMES = FALSE)
  d <- data.frame(
    id = as.character(meta$row_id),
    Pasivo = ifelse(is.na(meta$row_display_label), meta$row_label, meta$row_display_label),
    # A fee's Parte is its liability's name (row_label is "<name>\001<index>"):
    # it says whose it is, and searching the liability finds its fees, as
    # today's search (by liability) did.
    Parte = ifelse(fee, sub("\001.*$", "", meta$row_label), meta$row_parte %||% ""),
    Empresa = meta$row_empresa %||% rep("", n),
    Moneda = meta$row_moneda %||% rep("", n),
    Categoria = ifelse(huerfana, "", cat_txt),
    Subcategoria = ifelse(huerfana | is.na(meta$row_subcategoria), "", meta$row_subcategoria),
    Tipo = ifelse(huerfana, tr("tablas.pasivos.tipo.manual"), tr("tablas.pasivos.tipo.programada")),
    .semaforo = ifelse(fee, "", ifelse(ov, "vencida", ifelse(vs, "muy_pronto", ifelse(ds, "pronto", "")))),
    .nivel = as.integer(fee),
    .acciones = ifelse(!fee & meta$row_id %in% reales, "editar", ""),
    stringsAsFactors = FALSE, check.names = FALSE)
  for (lbl in wide$date_cols) {
    campo <- .pasivos_campo(lbl)
    celdas <- lapply(d$id, function(r) wide$cells[[r]][[lbl]])
    hay <- !vapply(celdas, is.null, logical(1))
    toma <- function(nombre, vacio) vapply(celdas, function(c) {
      v <- if (is.null(c)) NULL else c[[nombre]]
      if (is.null(v) || length(v) != 1L || is.na(v)) vacio else v
    }, vacio)
    tipo  <- toma("cell_kind", "")
    cuant <- toma("cell_n", 1L)
    prov  <- toma("cell_provision_id", "")
    varias <- hay & cuant > 1L
    d[[campo]] <- ifelse(hay, toma("cell_amount", NA_real_), NA_real_)
    d[[paste0(campo, ".id")]] <- ifelse(varias, paste0("agg:", d$id, "\t", lbl), prov)
    d[[paste0(campo, ".marca")]] <- unname(ifelse(tipo %in% names(.pasivos_celda_marca), .pasivos_celda_marca[tipo], ""))
    d[[paste0(campo, ".boton")]] <- ifelse(varias | !nzchar(prov), "",
      ifelse(tipo %in% c("provision", "overdue_provision"), "provision",
             ifelse(tipo %in% c("manual_item", "overdue_manual"), "comprobante", "")))
    d[[paste0(campo, ".n")]] <- ifelse(hay, cuant, 0L)
    d[[paste0(campo, ".mano")]] <- toma("cell_has_override", FALSE)
    d[[paste0(campo, ".aprox")]] <- ifelse(toma("cell_aprox", FALSE) & nzchar(ayuda_aprox), ayuda_aprox, "")
    d[[paste0(campo, ".tono")]] <- unname(ifelse(tipo %in% names(.pasivos_celda_tono), .pasivos_celda_tono[tipo], ""))
  }
  d
}

# The ids a cell's click stands for: one provision, or the list behind an
# "agg:<row>\t<label>" cell (from the same wide pivot the rows came from).
pasivos_tabla_ids_celda <- function(wide, celda) {
  if (!startsWith(celda, "agg:")) return(celda)
  partes <- strsplit(sub("^agg:", "", celda), "\t", fixed = TRUE)[[1]]
  if (length(partes) != 2L) return(character(0))
  c1 <- wide$cells[[partes[1]]][[partes[2]]]
  if (is.null(c1) || !nzchar(c1$cell_ids %||% "")) return(character(0))
  strsplit(c1$cell_ids, ",", fixed = TRUE)[[1]]
}

# The rows of provisiones_celda (Luis, P4): what a cell of several adds up,
# one row per provision -- its date, liability (or part), amount (the item's
# for a converted one, else the override or the amount), currency and state;
# ✎ opens it, ⚡ converts a provisional one, ↩ handles a converted one's
# receipt (the same as the table's cells).
pasivos_tabla_lista_celda <- function(ids, provisions, liabilities = NULL, manual_items = NULL, hoy = hoy_en()) {
  vacia <- data.frame(id = character(0), Fecha = as.Date(character(0)), Pasivo = character(0), Importe = numeric(0),
                      Moneda = character(0), Estado = character(0), .provision = logical(0), .acciones = character(0),
                      stringsAsFactors = FALSE, check.names = FALSE)
  if (!length(ids) || is.null(provisions) || !nrow(provisions)) return(vacia)
  p <- provisions[match(ids, provisions$id), , drop = FALSE]
  p <- p[!is.na(p$id), , drop = FALSE]
  if (!nrow(p)) return(vacia)
  nombre <- if (!is.null(liabilities) && nrow(liabilities)) liabilities$nombre[match(p$liability_id, liabilities$id)] else NA_character_
  convertida <- p$estado %in% c("converted", "item_confirmed")
  item <- if (!is.null(manual_items) && nrow(manual_items) && "provision_id" %in% names(manual_items))
    manual_items[match(p$id, manual_items$provision_id), , drop = FALSE] else NULL
  fecha_item <- if (!is.null(item)) as.Date(item[["FechaVenc"]] %||% item[["Fecha de vencimiento"]]) else as.Date(rep(NA, nrow(p)))
  fecha <- as.Date(ifelse(convertida & !is.na(fecha_item), fecha_item, p$fecha_efectiva), origin = "1970-01-01")
  importe <- ifelse(convertida & !is.null(item) & !is.na(item$Importe %||% NA), item$Importe %||% NA,
                    ifelse(is.na(p$amount_pago_override), p$amount_pago, p$amount_pago_override))
  estado <- ifelse(!convertida, "provision", ifelse(!is.na(fecha) & fecha < as.Date(hoy), "vencido", "pendiente"))
  data.frame(
    id = p$id, Fecha = fecha, Pasivo = ifelse(is.na(nombre), p$parte %||% "", nombre), Importe = as.numeric(importe),
    Moneda = p$moneda_pago %||% "", Estado = vapply(estado, function(e) tr(paste0("tablas.pasivos.estado.", e)), character(1)),
    .provision = !convertida, .acciones = ifelse(convertida, "editar,comprobante", "editar,provision"),
    stringsAsFactors = FALSE, check.names = FALSE, row.names = NULL)
}

# The columns: the liability fixed at the left, its part and company, then
# one money column per period (today's shaded, its title «Hoy · <label>»),
# titled with its label.
pasivos_tabla_columnas <- function(wide, hoy = hoy_en(), granularidad = "day") {
  hoy_lbl <- .pasivos_fecha_to_col(as.Date(hoy), granularidad)
  c(list(col_texto("Pasivo", "tablas.pasivos.col.pasivo", fija = TRUE),
         col_texto("Parte", "tablas.pasivos.col.parte"),
         col_empresa("Empresa", "tablas.pasivos.col.empresa")),
    lapply(wide$date_cols, function(lbl) {
      campo <- .pasivos_campo(lbl)
      es_hoy <- identical(lbl, hoy_lbl)
      # Today's title says so (Luis, 2026-12-21): «Hoy · <label>».
      col_dinero(campo, if (es_hoy) paste0(tr("tablas.pasivos.hoy"), " \u00b7 ", lbl) else lbl,
                 sumar = FALSE, accion = TRUE, tono = paste0(campo, ".tono"), destacar = es_hoy)
    }))
}

# ── Internal helpers ──────────────────────────────────────────────────────────

.pasivos_date_seq <- function(start, end, granularity) {
  start <- as.Date(start); end <- as.Date(end)
  switch(granularity,
    day   = as.character(seq(start, end, by = "day")),
    week  = {
      days  <- seq(start, end, by = "day")
      unique(format(days, "%G-W%V"))
    },
    month = {
      days  <- seq(start, end, by = "day")
      unique(format(days, "%Y-%m"))
    },
    year  = {
      days  <- seq(start, end, by = "day")
      unique(format(days, "%Y"))
    },
    as.character(seq(start, end, by = "day"))
  )
}

.pasivos_fecha_to_col <- function(fechas, granularity) {
  switch(granularity,
    day   = as.character(fechas),
    week  = format(as.Date(fechas), "%G-W%V"),
    month = format(as.Date(fechas), "%Y-%m"),
    year  = format(as.Date(fechas), "%Y"),
    as.character(fechas)
  )
}
