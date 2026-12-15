# =============================================================================
# tests/helpers/perf20_oraculo.R
# PERF20: the three Pasivos functions as they were before it (master a2e5d64a,
# TANDA101), VERBATIM but for the name (_viejo): the oracle the vectorized
# ones must equal with identical() (tests/test_perf20_pasivos_vector.R).
# Never edited by hand: regenerated from git if ever needed.
# =============================================================================

pasivos_generate_provisions_viejo <- function(liability,
                                         window_start = hoy_en(),
                                         window_end   = NULL,
                                         policies_for_liability = list(),
                                         holidays_cache = list(),
                                         today = window_start,
                                         client_id = pasivos_cliente_sesion()) {
  window_start <- as.Date(window_start)
  # T120: the holidays come with the policies (pasivos_politicas_de()).
  if (!length(holidays_cache) && length(attr(policies_for_liability, "festivos")))
    holidays_cache <- attr(policies_for_liability, "festivos")
  cat <- liability$categoria

  if (is.null(window_end)) {
    window_end <- switch(cat,
      regular    = window_start + lubridate::years(2),
      financiero = as.Date(liability$fecha_vence),
      tarjeta    = window_start + lubridate::years(2),
      window_start + lubridate::years(2)
    )
  }
  window_end <- as.Date(window_end)
  if (is.na(window_end)) window_end <- window_start + lubridate::years(2)
  # T70: a regular or tarjeta liability may have an end date (fecha_vence; NA =
  # no end): nothing is generated after it.
  if (cat %in% c("regular", "tarjeta")) {
    fin <- pasivos_fecha_fin(liability)
    if (!is.na(fin) && fin < window_end) window_end <- fin
  }
  nota_pasivo <- pasivos_nota_de(liability)   # T71: every provision is born with it

  schema <- .schema_pasivos_provision()
  imps   <- pasivos_impuestos_de(liability)   # T63: taxes on each payment (none -> as before)

  # ── Build raw date+amount stream ─────────────────────────────────────────
  if (identical(cat, "financiero")) {
    sched <- pasivos_generate_schedule(liability, today = today, client_id = client_id)
    # Filter to non-historico rows in window
    stream <- sched[!sched$historico &
                      sched$fecha >= window_start &
                      sched$fecha <= window_end, , drop = FALSE]
    if (!nrow(stream)) return(schema)

    n_rows <- nrow(stream)
    rows <- lapply(seq_len(n_rows), function(i) {
      row_s <- stream[i, , drop = FALSE]

      fecha_calc <- row_s$fecha
      # Apply policies
      fecha_ef <- .pasivos_fecha_politica(fecha_calc, policies_for_liability, holidays_cache, as.Date(today))
      pol_ids <- if (length(policies_for_liability)) {
        paste(vapply(policies_for_liability, function(p) p$id %||% "", character(1)),
              collapse = ",")
      } else { "" }

      # Currency — fee rows use their own moneda; regular rows use liability's
      amt_cot     <- row_s$total
      fee_moneda  <- row_s[["moneda"]][[1L]]
      is_fee_row  <- identical(as.character(row_s$origin[[1L]]), "initial_fee") &&
                       !is.null(fee_moneda) && !is.na(fee_moneda) && nzchar(fee_moneda)
      if (is_fee_row) {
        row_moneda_pago <- fee_moneda
        cot_en          <- NA_character_
        fx_res          <- list(amount_pago = amt_cot, fx_rate_used = NA_real_)
      } else {
        row_moneda_pago <- liability$moneda_pago
        cot_en <- liability$cotizado_en
        cot_en <- if (is.null(cot_en) || length(cot_en) == 0) NA_character_ else cot_en
        fx_res  <- pasivos_recompute_pago_from_cotizado(
          amt_cot, cot_en, row_moneda_pago, fecha_ef, client_id = client_id
        )
      }

      # Documento substitution
      tmpl <- liability$documento_template
      tmpl <- if (is.null(tmpl) || length(tmpl) == 0 || is.na(tmpl)) NA_character_ else {
        tmpl <- gsub("\\{YYYY\\}", format(fecha_ef, "%Y"), tmpl)
        tmpl <- gsub("\\{MM\\}",   format(fecha_ef, "%m"), tmpl)
        tmpl <- gsub("\\{DD\\}",   format(fecha_ef, "%d"), tmpl)
        tmpl
      }

      # T63: the liability's taxes on each scheduled payment, in its payment
      # currency (after FX); "intereses" takes the interest converted the same
      # way. Initial fees (their own currency and amount) carry none. With no
      # taxes nothing changes: componente_iva NA, amount_pago as before.
      imp_k <- NA_real_
      if (!is_fee_row && length(imps)) {
        conv  <- if (!is.na(amt_cot) && amt_cot != 0) fx_res$amount_pago / amt_cot else 1
        imp_k <- pasivos_impuestos_pago(imps, fx_res$amount_pago, (row_s$interes %||% 0) * conv)
        fx_res$amount_pago <- fx_res$amount_pago + imp_k
      }

      tibble::tibble(
        id                   = uuid::UUIDgenerate(),
        liability_id         = liability$id,
        origin               = row_s$origin,
        occurrence_index     = as.integer(row_s$periodo),
        estado               = "provisional",
        fecha_calculada      = fecha_calc,
        fecha_efectiva       = fecha_ef,
        policy_ids           = pol_ids,
        empresa              = liability$empresa,
        parte                = liability$parte,
        codigo_parte         = liability$codigo_parte,
        moneda_pago          = row_moneda_pago,
        cotizado_en          = cot_en,
        amount_pago          = fx_res$amount_pago,
        amount_cotizado      = amt_cot,
        fx_rate_used         = fx_res$fx_rate_used,
        componente_capital   = row_s$capital,
        componente_interes   = row_s$interes,
        componente_fees      = row_s$fees,
        componente_iva       = imp_k,
        amount_pago_override     = NA_real_,
        amount_cotizado_override = NA_real_,
        fecha_efectiva_override  = as.Date(NA),
        documento            = tmpl,
        referencia           = if (is_fee_row) (row_s[["fee_desc"]][[1L]] %||% "") else (liability$referencia_default %||% NA_character_),
        notas                = nota_pasivo,
        manual_inv_id        = NA_character_,
        pagar_hoy_id         = NA_character_,
        bancos_conf_id       = NA_character_,
        reverted_count       = 0L,
        generated_by         = "system",
        generated_at         = Sys.time(),
        last_edited_by       = NA_character_,
        last_edited_at       = as.POSIXct(NA)
      )
    })

  } else {
    # regular or tarjeta
    # Expand enough recurrence dates to cover the window
    # PV-1: with a fecha_inicio, each date's index is its place counted from
    # the start (pasivos_recurrencia_fechas()): the same date keeps the same
    # index whatever day it is generated, and nothing is generated before the
    # start. Without one (older liabilities), as before: counted from
    # window_start.
    ini <- suppressWarnings(as.Date((liability$fecha_inicio %||% NA)[1]))
    if (!is.na(ini)) {
      todas <- tryCatch(pasivos_recurrencia_fechas(liability, window_end),
                        error = function(e) as.Date(character(0)))
      en_ventana <- todas >= window_start & todas <= window_end
      dates   <- todas[en_ventana]
      indices <- which(en_ventana)
    } else {
      n_approx <- as.integer(ceiling(as.numeric(window_end - window_start) / 14)) + 60L
      dates <- tryCatch(
        pasivos_expand_recurrence(
          liability$recurrence_type,
          liability$recurrence_params[[1]] %||% list(),
          window_start, n_approx
        ),
        error = function(e) as.Date(character(0))
      )
      dates   <- dates[dates >= window_start & dates <= window_end]
      indices <- seq_along(dates)
    }
    if (!length(dates)) return(schema)

    cot_en <- liability$cotizado_en
    cot_en <- if (is.null(cot_en) || length(cot_en) == 0) NA_character_ else cot_en
    use_cotizado <- !is.na(cot_en) && nzchar(cot_en)
    amt_default <- if (use_cotizado) {
      as.numeric(liability$amount_default_cot)
    } else {
      as.numeric(liability$amount_default)
    }

    rows <- lapply(seq_along(dates), function(i) {
      fecha_calc <- dates[i]
      fecha_ef <- .pasivos_fecha_politica(fecha_calc, policies_for_liability, holidays_cache, as.Date(today))
      pol_ids <- if (length(policies_for_liability)) {
        paste(vapply(policies_for_liability, function(p) p$id %||% "", character(1)),
              collapse = ",")
      } else { "" }

      fx_res <- pasivos_recompute_pago_from_cotizado(
        amt_default, cot_en, liability$moneda_pago, fecha_ef, client_id = client_id
      )
      # T63: taxes on the whole payment (no interest here), in its currency.
      imp_k <- NA_real_
      if (length(imps)) {
        imp_k <- pasivos_impuestos_pago(imps, fx_res$amount_pago)
        fx_res$amount_pago <- fx_res$amount_pago + imp_k
      }

      tmpl <- liability$documento_template
      tmpl <- if (is.null(tmpl) || length(tmpl) == 0 || is.na(tmpl)) NA_character_ else {
        tmpl <- gsub("\\{YYYY\\}", format(fecha_ef, "%Y"), tmpl)
        tmpl <- gsub("\\{MM\\}",   format(fecha_ef, "%m"), tmpl)
        tmpl <- gsub("\\{DD\\}",   format(fecha_ef, "%d"), tmpl)
        tmpl
      }

      tibble::tibble(
        id                   = uuid::UUIDgenerate(),
        liability_id         = liability$id,
        origin               = "rule",
        occurrence_index     = as.integer(indices[i]),
        estado               = "provisional",
        fecha_calculada      = fecha_calc,
        fecha_efectiva       = fecha_ef,
        policy_ids           = pol_ids,
        empresa              = liability$empresa,
        parte                = liability$parte,
        codigo_parte         = liability$codigo_parte,
        moneda_pago          = liability$moneda_pago,
        cotizado_en          = cot_en,
        amount_pago          = fx_res$amount_pago,
        amount_cotizado      = if (use_cotizado) amt_default else NA_real_,
        fx_rate_used         = fx_res$fx_rate_used,
        componente_capital   = NA_real_,
        componente_interes   = NA_real_,
        componente_fees      = NA_real_,
        componente_iva       = imp_k,
        amount_pago_override     = NA_real_,
        amount_cotizado_override = NA_real_,
        fecha_efectiva_override  = as.Date(NA),
        documento            = tmpl,
        referencia           = liability$referencia_default,
        notas                = nota_pasivo,
        manual_inv_id        = NA_character_,
        pagar_hoy_id         = NA_character_,
        bancos_conf_id       = NA_character_,
        reverted_count       = 0L,
        generated_by         = "system",
        generated_at         = Sys.time(),
        last_edited_by       = NA_character_,
        last_edited_at       = as.POSIXct(NA)
      )
    })
  }

  dplyr::bind_rows(rows)
}

pasivos_reconcile_provisions_viejo <- function(existing, generated, mode = "regenerate", nota_anterior = NULL,
                                         liability = NULL, liability_antes = liability) {
  empty <- existing[0L, , drop = FALSE]

  if (!nrow(existing)) {
    return(list(keep = empty, update = empty, insert = generated,
                conflicts = empty))
  }

  # PV-1: matched by the date's place; the rows this call keeps go back with
  # their stored index (a paid or converted row is not rewritten), the ones it
  # changes (update, conflicts) take the absolute one.
  indice_guardado <- NULL
  if (!is.null(liability) && NROW(liability) &&
      isTRUE(liability$categoria[1] %in% c("regular", "tarjeta"))) {
    indice_guardado <- stats::setNames(existing$occurrence_index, existing$id)
    existing$occurrence_index <- .pasivos_claves_recurrencia(
      existing, if (!is.null(liability_antes) && NROW(liability_antes)) liability_antes else liability,
      liability, generated)
  }

  # Orphans always go to keep
  orphans    <- existing[is.na(existing$liability_id), , drop = FALSE]
  rule_exist <- existing[!is.na(existing$liability_id), , drop = FALSE]

  # Non-provisional always kept (immutability rule 1)
  immutable  <- rule_exist[rule_exist$estado != "provisional", , drop = FALSE]
  mutable    <- rule_exist[rule_exist$estado == "provisional", , drop = FALSE]

  keep_rows     <- dplyr::bind_rows(orphans, immutable)
  update_rows   <- empty
  insert_rows   <- empty
  conflict_rows <- empty

  # Occurrences that already exist in ANY estado. Inserts used to be checked
  # against the provisional ones only, so regenerating (or extending past) a
  # converted, paid or deleted occurrence created it again as a new
  # provisional row: a duplicate, or a deleted one coming back (found
  # 2026-11-01).
  .occ <- function(df) paste(df$liability_id, df$occurrence_index, sep = "\r")
  ya_existe <- .occ(rule_exist)

  if (identical(mode, "extend")) {
    max_idx  <- if (nrow(mutable)) max(mutable$occurrence_index, na.rm = TRUE) else -Inf
    max_date <- if (nrow(mutable)) max(mutable$fecha_efectiva, na.rm = TRUE) else as.Date(-Inf)
    insert_rows <- generated[
      generated$occurrence_index > max_idx |
        (!is.na(generated$fecha_efectiva) & generated$fecha_efectiva > max_date),
      , drop = FALSE
    ]
    insert_rows <- insert_rows[!.occ(insert_rows) %in% ya_existe, , drop = FALSE]
    keep_rows <- dplyr::bind_rows(keep_rows, mutable)

  } else if (identical(mode, "rate_update")) {
    # Only update componente_interes (and derived amount_pago) on mutable non-overridden rows
    matched <- dplyr::inner_join(
      mutable[, c("id", "liability_id", "occurrence_index"), drop = FALSE],
      generated[, c("liability_id", "occurrence_index", "componente_interes",
                    "componente_capital", "componente_fees", "amount_pago"), drop = FALSE],
      by = c("liability_id", "occurrence_index")
    )
    for (i in seq_len(nrow(mutable))) {
      row_ex <- mutable[i, , drop = FALSE]
      has_override <- !is.na(row_ex$amount_pago_override)
      if (has_override) {
        keep_rows <- dplyr::bind_rows(keep_rows, row_ex)
        next
      }
      m <- matched[matched$id == row_ex$id, , drop = FALSE]
      if (!nrow(m)) {
        keep_rows <- dplyr::bind_rows(keep_rows, row_ex)
        next
      }
      row_ex$componente_interes <- m$componente_interes[1]
      row_ex$amount_pago <- m$componente_capital[1] + m$componente_interes[1] + m$componente_fees[1]
      update_rows <- dplyr::bind_rows(update_rows, row_ex)
    }

  } else {
    # regenerate mode
    for (i in seq_len(nrow(mutable))) {
      row_ex <- mutable[i, , drop = FALSE]
      g_match <- generated[
        !is.na(generated$liability_id) &
          generated$liability_id == row_ex$liability_id &
          !is.na(generated$occurrence_index) &
          generated$occurrence_index == row_ex$occurrence_index,
        , drop = FALSE
      ]
      if (!nrow(g_match)) {
        # No longer in generated — keep (deletions are explicit in Stage 4)
        keep_rows <- dplyr::bind_rows(keep_rows, row_ex)
        next
      }
      g <- g_match[1, , drop = FALSE]

      # Check for conflicts
      in_conflict <- FALSE
      for (fld in .PROVISION_OVERRIDEABLE_FIELDS) {
        ov_col <- .override_col(fld)
        if (!is.na(ov_col) && ov_col %in% names(row_ex)) {
          has_override <- !is.na(row_ex[[ov_col]])
          if (!has_override) next
          # Override is set — check if generated wants to change the field
          if (fld %in% names(g) && fld %in% names(row_ex)) {
            ex_val <- row_ex[[fld]]
            gn_val <- g[[fld]]
            different <- !isTRUE(all.equal(ex_val, gn_val, check.attributes = FALSE))
            if (different) { in_conflict <- TRUE; break }
          }
        }
      }

      if (in_conflict) {
        conflict_rows <- dplyr::bind_rows(conflict_rows, row_ex)
      } else {
        # Update non-overridden fields from generated
        updated_row <- row_ex
        for (fld in setdiff(names(g), c("id", "liability_id", "occurrence_index",
                                          "estado", "generated_by", "generated_at",
                                          "manual_inv_id", "pagar_hoy_id",
                                          "bancos_conf_id", "reverted_count",
                                          "last_edited_by", "last_edited_at"))) {
          # The hand edits themselves (*_override) are the person's, never the
          # engine's: a generated row has them NA, and copying it erased every
          # amount or date edited by hand on the liability's pending
          # provisions whenever the wizard saved without changing that field
          # (renaming it was enough; found 2026-11-22, PV-1).
          if (grepl("_override$", fld)) next
          ov_col <- .override_col(fld)
          # Skip if this field is protected by a non-NA override
          if (!is.na(ov_col) && ov_col %in% names(row_ex) && !is.na(row_ex[[ov_col]])) next
          if (identical(fld, "notas") && .nota_propia(row_ex$notas, nota_anterior)) next
          if (fld %in% names(updated_row)) updated_row[[fld]] <- g[[fld]]
        }
        update_rows <- dplyr::bind_rows(update_rows, updated_row)
      }
    }

    # Rows in generated not in existing (any estado) → insert
    insert_rows <- dplyr::bind_rows(insert_rows,
                                    generated[!.occ(generated) %in% ya_existe, , drop = FALSE])
  }

  if (!is.null(indice_guardado) && nrow(keep_rows)) {
    k <- keep_rows$id %in% names(indice_guardado)
    keep_rows$occurrence_index[k] <- unname(indice_guardado[keep_rows$id[k]])
  }

  list(keep = keep_rows, update = update_rows,
       insert = insert_rows, conflicts = conflict_rows)
}

pasivos_table_build_long_viejo <- function(provisions, manual_items,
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

  # CM21: one bad row used to stop the whole build, and long_df()'s tryCatch
  # then showed an empty table (prod, 2026-11-09: a manual item with no due
  # date). Now a row that fails is left out alone and said in the log by id;
  # every other row is still shown.
  fila_segura <- function(que, id, expr) tryCatch(expr, error = function(e) {
    message("[pasivos_table] ", que, " ", id %||% "?", " left out: ", conditionMessage(e))
    NULL
  })

  # ── 3. Build per-provision rows ───────────────────────────────────────────────
  out_rows <- lapply(seq_len(nrow(provisions_in)), function(k) fila_segura("provision", provisions_in$id[k], {
    p <- provisions_in[k, , drop = FALSE]

    # Skip states that are surfaced via manual_items instead
    if (p$estado %in% c("converted", "item_confirmed")) return(NULL)

    # Liability metadata
    lib_row <- if (!is.na(p$liability_id) && nzchar(p$liability_id %||% "") &&
                   nrow(liabs_in_scope)) {
      liabs_in_scope[!is.na(liabs_in_scope$id) & liabs_in_scope$id == p$liability_id, , drop = FALSE]   # T99
    } else NULL

    is_fee         <- identical(as.character(p$origin[[1L]]), "initial_fee")
    parent_lid      <- if (!is.null(lib_row) && nrow(lib_row)) p$liability_id[[1L]] else NA_character_
    parent_label    <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$nombre[1] else
                         (p$parte[1] %||% "Sin nombre")
    if (is_fee) {
      occ_abs  <- abs(as.integer(p$occurrence_index[[1L]]))
      row_id   <- paste0(parent_lid %||% paste0("orphan_", p$id[[1L]]), "_fee_", occ_abs)
      fee_disp <- p$referencia[[1L]] %||% "Cargo inicial"
      # Sort key: parent label + separator + fee index so fees always follow parent
      row_label <- paste0(parent_label, "\x01", sprintf("%04d", occ_abs))
    } else {
      row_id    <- if (!is.null(lib_row) && nrow(lib_row)) p$liability_id[[1L]] else paste0("orphan_", p$id[[1L]])
      row_label <- parent_label
    }
    row_empresa     <- p$empresa[1] %||% ""
    row_categoria   <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$categoria[1] else "regular"
    row_subcategoria <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$subcategoria[1] else ""
    row_parte       <- p$parte[1] %||% ""
    row_moneda      <- p$moneda_pago[1] %||% base

    eff_date  <- tryCatch(as.Date(p$fecha_efectiva[1]), error = function(e) as.Date(NA))
    if (is.na(eff_date)) return(NULL)
    amount    <- if (!is.na(p$amount_pago_override[1])) p$amount_pago_override[1] else p$amount_pago[1]
    # banxico-fix: quoted in USD, paid in MXN -> today's FIX, "≈" (display only)
    ax        <- if (exists("fx_monto_aprox", mode = "function")) fx_monto_aprox(p$amount_cotizado[1], p$cotizado_en[1], p$moneda_pago[1],
                                p$amount_pago_override[1], fx) else list(aprox = FALSE, importe_aprox = NA_real_)
    if (isTRUE(ax$aprox)) amount <- ax$importe_aprox

    cell_kind   <- if (eff_date < today) "overdue_provision" else "provision"
    overdue_sev <- if (eff_date < today) "overdue_provision" else
                   if (eff_date == today) "due_today" else "none"

    tibble::tibble(
      row_id            = row_id,
      row_label         = row_label,
      row_display_label = if (is_fee) fee_disp else parent_label,
      row_is_fee        = is_fee,
      row_empresa       = row_empresa,
      row_categoria     = row_categoria,
      row_subcategoria  = row_subcategoria,
      row_parte         = row_parte,
      row_moneda        = row_moneda,
      fecha             = eff_date,
      cell_kind         = cell_kind,
      cell_amount       = amount,
      cell_currency     = row_moneda,
      cell_provision_id = p$id[1],
      cell_manual_id    = NA_character_,
      cell_bancos_conf_id = NA_character_,
      cell_has_override = !is.na(p$amount_pago_override[1]) ||
                          !is.na(p$fecha_efectiva_override[1]),
      cell_aprox        = isTRUE(ax$aprox),
      cell_overdue_severity = overdue_sev
    )
  }))

  # ── 4. Build rows for converted/item_confirmed provisions via manual_items ────
  if (!is.null(manual_items) && nrow(manual_items) &&
      "provision_id" %in% names(manual_items)) {
    conv_provs <- provisions_in[provisions_in$estado %in% c("converted", "item_confirmed"), , drop = FALSE]
    mi_match   <- manual_items[!is.na(manual_items$provision_id) &
                                manual_items$provision_id %in% conv_provs$id, , drop = FALSE]

    mi_id_de <- if ("id" %in% names(mi_match)) mi_match$id else rep(NA_character_, nrow(mi_match))
    mi_rows <- lapply(seq_len(nrow(mi_match)), function(k) fila_segura("manual item", mi_id_de[k], {
      mi <- mi_match[k, , drop = FALSE]
      p  <- conv_provs[conv_provs$id == mi$provision_id[1], , drop = FALSE]
      if (!nrow(p)) return(NULL)
      p  <- p[1, , drop = FALSE]   # a repeated provision id must not reach the && below

      lib_row <- if (!is.na(p$liability_id) && nzchar(p$liability_id %||% "") &&
                     nrow(liabs_in_scope)) {
        liabs_in_scope[!is.na(liabs_in_scope$id) & liabs_in_scope$id == p$liability_id, , drop = FALSE]   # T99
      } else NULL

      row_id         <- if (!is.null(lib_row) && nrow(lib_row)) p$liability_id[1] else paste0("orphan_", p$id[1])
      row_label       <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$nombre[1] else (p$parte[1] %||% "")
      row_empresa     <- p$empresa[1] %||% ""
      row_categoria   <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$categoria[1] else "regular"
      row_subcategoria <- if (!is.null(lib_row) && nrow(lib_row)) lib_row$subcategoria[1] else ""
      row_parte       <- p$parte[1] %||% ""
      row_moneda      <- p$moneda_pago[1] %||% base

      fecha_col <- if ("FechaVenc" %in% names(mi)) "FechaVenc" else "Fecha de vencimiento"
      item_date <- tryCatch(as.Date(mi[[fecha_col]][1]), error = function(e) as.Date(NA))
      # No due date (the convert modal lets the date be cleared): shown on its
      # provision's date, so an unpaid item is not hidden; with neither, out.
      if (is.na(item_date)) {
        item_date <- tryCatch(as.Date(p$fecha_efectiva[1]), error = function(e) as.Date(NA))
        if (is.na(item_date)) stop("no due date and its provision has none")
        message("[pasivos_table] manual item ", mi_id_de[k] %||% "?",
                " has no due date; shown on its provision's date ", format(item_date))
      }

      bc_col  <- if ("id" %in% names(bancos_confirmados)) "id" else
                 if ("confirmacion_id" %in% names(bancos_confirmados)) "confirmacion_id" else ""
      bc_prov_col <- if ("provision_id" %in% names(bancos_confirmados)) "provision_id" else ""
      bc_row <- if (nzchar(bc_col) && nzchar(bc_prov_col) &&
                    !is.null(bancos_confirmados) && nrow(bancos_confirmados)) {
        bancos_confirmados[!is.na(bancos_confirmados[[bc_prov_col]]) &
                           bancos_confirmados[[bc_prov_col]] == p$id[1], , drop = FALSE]
      } else data.frame()

      # Paid (a current confirmation) leaves the table, no exception (rule
      # 22; Luis, 2026-11-04: T17b (b)). A deleted confirmation doesn't
      # count: bancos_confirmados comes through confirmaciones_vigentes().
      if (nrow(bc_row)) return(NULL)
      cell_kind <- if (item_date < today) "overdue_manual" else "manual_item"
      overdue_sev <- switch(cell_kind,
        overdue_manual  = "overdue_manual",
        manual_item     = if (item_date == today) "due_today" else "none",
        confirmed_item  = "none",
        "none"
      )
      bc_id_val <- if (nrow(bc_row) && nzchar(bc_col)) bc_row[[bc_col]][1] else NA_character_
      mi_id_col <- if ("id" %in% names(mi)) "id" else character(0)
      mi_id_val <- if (length(mi_id_col)) mi[[mi_id_col]][1] else NA_character_

      tibble::tibble(
        row_id            = row_id,
        row_label         = row_label,
        row_display_label = row_label,
        row_is_fee        = FALSE,
        row_empresa       = row_empresa,
        row_categoria     = row_categoria,
        row_subcategoria  = row_subcategoria,
        row_parte         = row_parte,
        row_moneda        = row_moneda,
        fecha             = item_date,
        cell_kind         = cell_kind,
        cell_amount       = if ("Importe" %in% names(mi)) mi$Importe[1] else NA_real_,
        cell_currency     = row_moneda,
        cell_provision_id = p$id[1],
        cell_manual_id    = mi_id_val,
        cell_bancos_conf_id = bc_id_val,
        cell_has_override = !is.na(p$amount_pago_override[1]) ||
                            !is.na(p$fecha_efectiva_override[1]),
        cell_aprox        = FALSE,
        cell_overdue_severity = overdue_sev
      )
    }))
    out_rows <- c(out_rows, mi_rows)
  }

  # ── 5. Combine, de-dup, filter by currency ───────────────────────────────────
  rows_bind <- Filter(Negate(is.null), out_rows)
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
