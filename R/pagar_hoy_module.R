# =============================================================================
# R/pagar_hoy_module.R  —  Agenda de Hoy
#
# Changes vs prior version:
#   1. AP table now color-codes rows by supplier catalog match status:
#        green  = alias found, CLABE present → will be included in PPL file
#        yellow = partial match (alias found but CLABE missing)
#        red    = no match → will be EXCLUDED from PPL file
#   2. "↓ Bajío" download button replaced by smarter flow:
#        - Generates PPL via generate_ppl() (ppl_generator.R, verified format)
#        - Shows a match-report modal FIRST: n included / n excluded + which ones
#        - User confirms, then download fires
#   3. Supplier catalog now loaded from load_proveedores() (S3, managed in
#      Bancos → Proveedores — Phase 2 admin UI). Falls back to empty gracefully.
#   4. generate_bajio_file() replaced by generate_ppl() from ppl_generator.R
# =============================================================================

# ── Payment audit-log detail helper ──────────────────────────────────────────
# Builds the per-invoice detail array captured in confirmar_pago/confirmar_cobro's
# log_action metadata: exactly the same source fields (Parte, Documento, Importe)
# used to write the bancos_confirmados rows a few lines above each confirm
# handler, so the Actividad detail popup and PDF export can show which invoices/
# partners were paid, in which currency/account, without re-deriving it from
# bancos_confirmados (avoids any risk of a match mismatch against a concurrent
# write). Stage 1 of the Actividad audit overhaul, 2026-08-26.
.pago_audit_detalle <- function(factura_rows, cur, cuenta_sel, fecha) {
  if (is.null(factura_rows) || !nrow(factura_rows)) return(list())
  lapply(seq_len(nrow(factura_rows)), function(i) list(
    parte     = as.character(factura_rows$Parte[i]     %||% NA_character_),
    documento = as.character(factura_rows$Documento[i]  %||% NA_character_),
    importe   = as.numeric(factura_rows$Importe[i]      %||% NA_real_),
    moneda    = as.character(cur                        %||% NA_character_),
    cuenta_id = as.character(cuenta_sel                  %||% NA_character_),
    fecha     = as.character(fecha                      %||% NA_character_)
  ))
}

# Aggregates a list of per-file summary lists (one per bundled PPL file in a
# "Descargar todos" ZIP click, each already shaped like
# .log_pago_generado()'s own metadata) into the whole-click summary metadata
# logged once for the bulk action. Pure function -- no Shiny/reactive
# dependency -- so it's unit-testable without the module's server body.
# 2026-08-27: added so the ZIP button's log reflects "N files in one click",
# not just N indistinguishable per-file entries.
.zip_pago_aggregate_metadata <- function(summaries) {
  if (!length(summaries))
    return(list(n_archivos = 0L, empresas = character(0), n_pagos_total = 0L,
               total_general = 0, archivos = list()))
  list(
    n_archivos    = length(summaries),
    empresas      = unique(vapply(summaries, function(x) as.character(x$empresa %||% ""), character(1))),
    n_pagos_total = sum(vapply(summaries, function(x) as.integer(x$n_pagos %||% 0L), integer(1)), na.rm = TRUE),
    total_general = sum(vapply(summaries, function(x) as.numeric(x$total %||% 0), numeric(1)), na.rm = TRUE),
    archivos      = summaries
  )
}

pagarHoyUI <- function(id) {
  ns <- NS(id)
  tagList(
  tags$script(HTML("
    Shiny.addCustomMessageHandler('ph_update_badge', function(msg) {
      var attempts = 0;
      function tryUpdate() {
        var el = document.getElementById(msg.id);
        if (el) {
          el.innerHTML = msg.html;
        } else if (attempts < 12) {
          attempts++;
          setTimeout(tryUpdate, 150);
        }
      }
      tryUpdate();
    });
  ")),
  tags$script(HTML(sprintf("
    $(document).off('click.phlookup').on('click.phlookup', '.ph-lookup-btn', function(e) {
      e.stopPropagation();
      Shiny.setInputValue('%s', {parte: $(this).data('parte'), codigo: $(this).data('codigo') || ''}, {priority:'event'});
    });
    $(document).off('click.phlink').on('click.phlink', '.ph-link-btn', function(e) {
      e.stopPropagation();
      Shiny.setInputValue('%s', {
        parte:  $(this).data('parte'),
        alias:  $(this).data('alias'),
        emp:    $(this).data('emp'),
        nonce:  Math.random()
      }, {priority:'event'});
    });
    $(document).off('click.phunlink').on('click.phunlink', '.ph-unlink-btn', function(e) {
      e.stopPropagation();
      Shiny.setInputValue('%s', {
        parte: $(this).data('parte'),
        emp:   $(this).data('emp'),
        nonce: Math.random()
      }, {priority:'event'});
    });
    $(document).off('click.phcycle').on('click.phcycle', '.ph-cycle-alias-btn', function(e) {
      e.stopPropagation();
      Shiny.setInputValue('%s', {
        parte: $(this).data('parte'),
        emp:   $(this).data('emp'),
        current_alias: $(this).data('current-alias'),
        current_clabe: $(this).data('current-clabe') || '',
        nonce: Math.random()
      }, {priority:'event'});
    });
  ",
    paste0(id, "-ph_lookup_parte"),
    paste0(id, "-ph_link_supplier"),
    paste0(id, "-ph_unlink_supplier"),
    paste0(id, "-ph_cycle_alias")
  ))),
  div(
    class = "ph-container d-flex flex-column h-100",
    div(class = "ph-summary-bar d-flex align-items-center gap-3 px-3 py-2 border-bottom bg-white",
      div(class = "d-flex align-items-center gap-2",
        tags$span(class = "text-muted small", tr("tablas.agenda.fecha")),
        # T131 B1: the client's day, as hoy() below. MÓVIL F0: the dictionary's
        # month (comun.fecha_corta), not the server's locale (%b said "Dec").
        tags$strong(local({
          d <- as.POSIXlt(hoy_en())
          tr("comun.fecha_corta", dia = sprintf("%02d", d$mday), mes = tr(paste0("comun.mes.", d$mon + 1L)),
             anio = as.character(d$year + 1900L))
        }))
      ),
      div(class = "vr"),
      uiOutput(ns("global_total_ui")),
      actionButton(ns("load_bancos_saldos"),
        tagList(icon("download"), paste0(" ", tr("tablas.agenda.cargar_saldos"))),
        class = "btn btn-sm btn-outline-info"
      ),
      div(class = "ms-auto d-flex gap-2",
        uiOutput(ns("preview_all_ui"), inline = TRUE),
        actionButton(ns("clear_all"), tr("tablas.agenda.vaciar"), icon = hd_icono("trash-can"),
                     class = "btn btn-sm btn-outline-danger")
      )
    ),
    uiOutput(ns("ph_panels_ui"))
  )
  ) # end tagList
}

# ── Payment-file audit logging ───────────────────────────────────────────────
# Called from both PPL generation paths below (the single-account
# downloadHandler and the "Descargar todos" ZIP bundler) right after a file
# is actually written -- a structured, permanent record of who generated
# what, when, from which account, to which beneficiaries. See
# R/pagos_generados_persistence.R for the storage design and why it does
# not store the file bytes themselves. Never throws -- a logging failure
# must never block the user's actual download.
# CM30: one flag per row of `df` (columns Empresa, Moneda): TRUE when its
# company and currency have no origin account (get_cuenta_ppl() is ""), so
# no PPL file is generated for it. Asked once per company and currency.
.ph_sin_origen <- function(df, shared) {
  if (is.null(df) || !nrow(df)) return(logical(0))
  par <- paste(df$Empresa, df$Moneda, sep = "\x1f")
  sin <- vapply(unique(par), function(p) {
    i <- match(p, par)
    !nzchar(trimws(get_cuenta_ppl(df$Empresa[i], df$Moneda[i], shared) %||% ""))
  }, logical(1))
  unname(sin[par])
}

# The inner HTML of one company tab's currency pills: `counts` is a table of
# the pending rows by currency (names = codes). T183: each pill's colour is
# its currency's place in the client's order, moneda_color() (R/monedas.R),
# never its code: `orden` is monedas_orden_sesion(), the same one Bancos and
# Pasivos use, so USD is the same colour on every screen. The code is
# written in the pill: the colour is never the only way to tell them apart.
.ph_badge_html <- function(counts, orden = character()) {
  if (!length(counts)) return("")
  parts <- vapply(names(counts), function(cur) {
    n <- as.integer(counts[[cur]])
    if (is.na(n) || n <= 0L) return("")
    paste0('<span class="ph-ctr-pill" style="background:', moneda_color(cur, orden), ';">', n,
           ' <span class="ph-ctr-cur">', htmltools::htmlEscape(cur), '</span></span>')
  }, character(1))
  paste(parts[nzchar(parts)], collapse = "")
}

# T93 (2b): `ppl_rows` (one per row of `filas`, same order) with the Agenda
# row each payment comes from -- its id, Documento and the invoice's posting
# date -- for .log_pago_generado(). generate_ppl() ignores these columns:
# the file's bytes do not change.
.ph_ppl_con_agenda <- function(ppl_rows, filas) {
  n <- nrow(ppl_rows)
  col <- function(x) if (is.null(x)) rep(NA_character_, n) else as.character(x)
  ppl_rows$agenda_item_id <- col(filas[["id"]])
  ppl_rows$documento      <- col(filas[["Documento"]])
  ppl_rows$fecha_factura  <- col(filas[["fecha_factura"]])
  ppl_rows
}

.log_pago_generado <- function(shared, emp, moneda, cuenta_origen, ppl_rows,
                                fname, source_type, banco_origen = NA_character_) {
  if (is.null(ppl_rows) || !nrow(ppl_rows)) return(invisible(NULL))
  tryCatch({
    ben <- lapply(seq_len(nrow(ppl_rows)), function(i) list(
      alias    = as.character(ppl_rows$alias[i] %||% NA_character_),
      clabe    = as.character(ppl_rows$clabe_dest[i] %||% NA_character_),
      banco    = as.character(ppl_rows$banco_dest[i] %||% NA_character_),
      importe  = as.numeric(ppl_rows$importe[i] %||% NA_real_),
      concepto = as.character(ppl_rows$concepto[i] %||% NA_character_),
      # T93 (2b): the Agenda row each payment came from, so the bank's report
      # can confirm THAT row. Additive: an older entry lacks them, and
      # parse_pago_beneficiarios() still returns its 5 columns.
      agenda_item_id = as.character(ppl_rows$agenda_item_id[i] %||% NA_character_),
      documento      = as.character(ppl_rows$documento[i]      %||% NA_character_),
      fecha_factura  = as.character(ppl_rows$fecha_factura[i]  %||% NA_character_)
    ))
    n_pagos <- nrow(ppl_rows)
    total   <- sum(as.numeric(ppl_rows$importe), na.rm = TRUE)
    cid       <- tryCatch(shared$effective_client_id(), error = function(e) NULL) %||% Sys.getenv("CLIENT_ID")
    home_cid  <- tryCatch(shared$home_client_id(),      error = function(e) NULL)
    user      <- tryCatch(shared$current_user(),        error = function(e) NULL) %||% "unknown"
    # T92: a payment file is never logged without its origin account (CM30
    # stops the file before this). If a path ever gets here without one, it
    # is logged as such and said in the server log -- never silent again,
    # as in October 2026 (4 files with no account in pagos_generados).
    if (!length(cuenta_origen) || is.na(cuenta_origen[1]) || !nzchar(trimws(as.character(cuenta_origen[1])))) {
      message("[PAGOS_AUDIT] payment file logged WITHOUT an origin account: ", emp, " ", moneda)
      tryCatch(log_action(user, "pagar_hoy", "generar_archivo_pago_sin_cuenta",
                          sprintf("Archivo de pago sin cuenta origen registrada: %s (%s)", emp, moneda),
                          target_id = emp,
                          metadata  = list(empresa = emp, moneda = moneda, source = source_type,
                                           archivo = as.character(fname %||% NA_character_)),
                          client_id = cid, viewer_home_client_id = home_cid),
               error = function(e) NULL)
    }
    add_pago_generado(
      list(
        id            = uuid::UUIDgenerate(),
        ts            = Sys.time(),
        user          = user,
        client_id     = cid,
        empresa       = emp,
        moneda        = moneda,
        cuenta_origen = as.character(cuenta_origen %||% NA_character_),
        banco_origen  = as.character(banco_origen  %||% NA_character_),
        n_pagos       = n_pagos,
        total         = total,
        # as.character() strips jsonlite::toJSON()'s "json" S3 class -- left
        # unwrapped, dplyr::bind_rows() cannot reconcile it against the
        # schema's plain-character column and silently fails every write
        # (found 2026-08-26 via a direct functional reproduction after this
        # exact silent failure meant NO payment file was ever logged).
        beneficiarios = as.character(jsonlite::toJSON(ben, auto_unbox = TRUE)),
        source        = source_type,
        archivo       = as.character(fname %||% NA_character_),
        tipo          = "pago_ppl",
        detalle       = NA_character_
      ),
      client_id = cid
    )

    # Stage 4 of the Actividad audit overhaul (2026-08-26): generating a bank
    # payment file (real CLABEs, real transfer instructions) is exactly the
    # kind of event Mouse asked to "see everything" for in the general
    # Actividad log, not only in the separate "Ver archivos de pago" viewer
    # add_pago_generado() feeds -- the two are dual-written here so the same
    # event is queryable from either screen. Logged from THIS shared helper
    # (both the per-company and the bulk-ZIP download handlers call it) so
    # both download buttons get this for free, and BEFORE the caller writes
    # the actual PPL bytes to the browser's download target, per Mouse's
    # explicit requirement: "The log needs to happen even before the actual
    # document is downloaded to the user's computer."
    log_action(
      user, "pagar_hoy", "generar_archivo_pago",
      sprintf("Archivo de pago generado: %s (%d pago(s), %s)",
             emp, n_pagos, moneda),
      target_id = emp,
      metadata  = list(empresa = emp, moneda = moneda,
                       cuenta_origen = as.character(cuenta_origen %||% NA_character_),
                       banco_origen  = as.character(banco_origen  %||% NA_character_),
                       n_pagos = n_pagos, total = total, source = source_type,
                       archivo = as.character(fname %||% NA_character_),
                       beneficiarios = ben),
      client_id             = cid,
      viewer_home_client_id = home_cid
    )
  }, error = function(e) message("[PAGOS_AUDIT] .log_pago_generado failed: ", e$message))
}

# Confirmar pagos (AP) of `rows` -- the Agenda's Confirmar, moved here
# untouched (T93) so the bank's report can confirm through the very same
# path: what is written, its order and its log are the observer's, line by
# line. rows: the Agenda rows to confirm (invoices and abonos); cuenta_sel:
# the bank account id or NA; .parte_ap: the T72-F event; .ph_fallido and
# .link_counter: the calling server's own (its failure notice and the
# tables' refresh counter).
# T104: the origin account of a confirmation, checked on the server: it must
# be an account of the client's catalog in the payment's currency. Returns
# list(foto) -- its snapshot for the log (cuenta_foto()) -- or
# list(error = "sin_cuenta" | "lectura").
.ph_cuenta_confirmacion <- function(shared, cuenta_sel, cur) {
  cuenta_sel <- as.character(cuenta_sel %||% NA_character_)[1]
  if (is.na(cuenta_sel) || !nzchar(trimws(cuenta_sel))) return(list(error = "sin_cuenta"))
  cid  <- shared$effective_client_id()
  ctas <- tryCatch(if (is.function(shared$ctas_cuentas)) shared$ctas_cuentas() else load_ctas_cuentas(client_id = cid),
                   error = function(e) NULL)
  bnk  <- load_ctas_bancos(client_id = cid)   # only the bank's name; it never stops (empty if unreadable)
  if (!is.data.frame(ctas)) return(list(error = "lectura"))
  foto <- cuenta_foto(cuenta_sel, ctas, bnk, moneda = cur)
  if (is.null(foto)) list(error = "sin_cuenta") else list(foto = foto)
}

# Abonos etapa 1: the saldo_erp_ref an abono keeps when it is confirmed -- the
# larger of what the ERP owed when it was sent (the Agenda row) and what it
# owes now, so a payment the ERP recorded in between is still seen as a drop.
# NA when neither is known (the abono then weighs in full, as before).
.ph_abono_saldo_ref <- function(shared, abono_rows, ledger) {
  enviado <- suppressWarnings(as.numeric(abono_rows$saldo_erp_ref %||% rep(NA_real_, nrow(abono_rows))))
  raw <- tryCatch(shared$sap_data()[[ledger]], error = function(e) NULL)
  ahora <- rep(NA_real_, nrow(abono_rows))
  if (is.data.frame(raw) && nrow(raw) && all(c("Empresa", "Moneda", "Documento", "Saldo vencido") %in% names(raw))) {
    fc <- "Fecha de contabilización"
    for (i in seq_len(nrow(abono_rows))) {
      m <- raw$Empresa %in% abono_rows$Empresa[i] & raw$Moneda %in% abono_rows$Moneda[i] &
           trimws(as.character(raw$Documento)) %in% trimws(as.character(abono_rows$Documento[i]))
      f <- abono_rows$fecha_factura[i]
      if (!is.na(f) && fc %in% names(raw)) m <- m & as.Date(raw[[fc]]) %in% as.Date(f)
      if (sum(m) == 1L) ahora[i] <- suppressWarnings(as.numeric(raw[["Saldo vencido"]][m]))
    }
  }
  r <- pmax(enviado, ahora, na.rm = TRUE)
  r[is.na(enviado) & is.na(ahora)] <- NA_real_
  r
}

.ph_confirmar_ap <- function(shared, emp, cur, rows, cuenta_sel, fecha_pago, .parte_ap,
                             .ph_fallido, .link_counter, extra = NULL) {
  # T72-F: every write of this action leaves a staff-only "/parte" trace once
  # it worked; the client's one row stays the log_action below (and its
  # _incompleto), word for word. Made here, beside that log (the Agenda's
  # Confirmar passes NULL); the bank's report passes its own upload's /parte.
  if (is.null(.parte_ap))
    .parte_ap <- evento_parte_de("confirmar_pago", "pagar_hoy", shared$current_user(),
                                 tryCatch(shared$home_client_id(), error = function(e) NULL))
  # T104: no confirmation without its origin account -- from the Agenda or
  # from the bank's report, checked here before anything is read or written.
  cuenta_ap <- .ph_cuenta_confirmacion(shared, cuenta_sel, cur)
  if (!is.null(cuenta_ap$error)) {
    showNotification(tr(if (identical(cuenta_ap$error, "lectura")) "comun.reintentar"
                        else "tablas.agenda.confirmar.sin_cuenta_servidor"), type = "error", duration = 10)
    return()
  }
  abono_error <- NULL   # T72-F (a): the abono's save error, if it failed
  # Split: abono rows go to abonos_db; invoice rows go through normal path
  abono_rows   <- rows |> dplyr::filter(!is.na(tipo_item) & tipo_item == "abono")
  factura_rows <- rows |> dplyr::filter(is.na(tipo_item)  | tipo_item != "abono")

  # Confirming ALWAYS fully removes the item from Agenda, for every
  # source -- ERP rows are never left behind with status=="confirmed".
  # Calendario's crossout for ERP rows comes entirely from
  # bancos_confirmados matching, never from anything lingering here;
  # removing an item from Agenda is always safe regardless of source,
  # since Agenda never holds the real data (Mouse, 2026-07-23).
  # sap_fact_ids/man_fact_ids are still split below, for the
  # manual_inv-archiving decision, not for what happens here.
  # The Agenda as S3 holds it now, read strictly BEFORE any write
  # (CM33): if it cannot be read, nothing is confirmed anywhere --
  # neither bancos_confirmados nor the Agenda nor the log -- so the
  # invoice is never closed with its Agenda row left behind, nor the
  # other way round. This copy is also the save's `base`: only these
  # ids leave S3's Agenda, whatever another session staged or removed
  # in the meantime (as Quitar does, CM09).
  ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                          client_id = shared$effective_client_id()),
                      error = function(e) { message("[pagar_hoy] confirm AP, Agenda read: ", conditionMessage(e)); NULL })
  if (is.null(ph_base)) {
    showNotification(tr("comun.reintentar"), type = "error", duration = 8)
    return()
  }

  # Write invoice rows to bancos_confirmados BEFORE unstaging from pagar_hoy.
  # save_pagar_hoy() bumps the cross-session sync version which triggers the poll
  # observer to reload bancos_confirmados from S3. Writing to S3 first ensures
  # the poll reads the updated state rather than the pre-confirmation snapshot.
  if (nrow(factura_rows) && !is.null(shared$bancos_confirmados)) {
    nuevas <- dplyr::bind_rows(lapply(seq_len(nrow(factura_rows)), function(i) tibble::tibble(
        confirmacion_id = uuid::UUIDgenerate(),
        agenda_item_id  = as.character(factura_rows$id[i]),
        empresa         = as.character(emp),
        parte           = as.character(factura_rows$Parte[i]),
        documento       = as.character(factura_rows$Documento[i]),
        codigo          = as.character(factura_rows$Codigo[i] %||% NA_character_),
        importe         = factura_rows$Importe[i],
        moneda          = as.character(cur),
        cuenta_id       = as.character(cuenta_sel %||% NA_character_),
        fecha           = as.Date(fecha_pago),
        tipo            = "pago",
        mov_id          = NA_character_,
        confirmado_at   = Sys.time(),
        confirmado_por  = autor_registrable(shared$current_user()),   # CM35
        eliminado       = FALSE,
        provision_id    = as.character(factura_rows$provision_id[i] %||% NA_character_),
        # The invoice's identity for compute_confirmed_flags(): closes it
        # even if the ERP later moves its balance.
        fecha_factura   = as.Date(factura_rows$fecha_factura[i] %||% NA),
        parcialidad     = as.Date(factura_rows$parcialidad[i] %||% NA)   # its installment only
      )))
    # T93: a confirmation that comes from the bank's report carries its
    # clave de rastreo, authorisation and row in respuestas_banco (extra:
    # agenda_item_id + those 3). Without `extra` (the Agenda's own Confirmar)
    # nothing here runs and `nuevas` is exactly as before.
    if (!is.null(extra) && nrow(nuevas)) {
      m <- match(nuevas$agenda_item_id, as.character(extra$agenda_item_id))
      nuevas$clave_rastreo <- as.character(extra$clave_rastreo)[m]
      nuevas$autorizacion  <- as.character(extra$autorizacion)[m]
      nuevas$respuesta_id  <- as.character(extra$respuesta_id)[m]
    }
    # Appended to what S3 holds now (modificar_bancos_confirmados). If
    # that fails, stop here: the items stay in Agenda, unconfirmed,
    # instead of leaving Agenda with no confirmation saved.
    conf_db <- tryCatch(
      modificar_bancos_confirmados(shared$effective_client_id(), function(c) dplyr::bind_rows(c, nuevas), evento = .parte_ap),
      error = function(e) { message("[pagar_hoy] confirm AP: ", conditionMessage(e)); NULL })
    if (is.null(conf_db)) {
      showNotification(tr("comun.reintentar"), type = "error", duration = 8)
      return()
    }
    shared$bancos_confirmados(conf_db)
    bump_sync_version("bancos_confirmados_db", client_id = shared$effective_client_id())
  }

  # Removal by id from the Agenda read above (ph_base), rebased on S3.
  ph <- ph_base
  sap_fact_ids <- factura_rows$id[is_erp_sourced(factura_rows$source)]
  man_fact_ids <- factura_rows$id[!is_erp_sourced(factura_rows$source)]
  rm_ids <- c(factura_rows$id, abono_rows$id)
  if (length(rm_ids)) {
    ph <- unstage_pagar_hoy(ph, tibble::tibble(id = rm_ids), keys = "id")
  }
  shared$pagar_hoy_db(ph)
  # found 2026-08-05: this call used to be bare, no error handling at
  # all -- unlike the bancos_confirmados write just above, which
  # already has its own tryCatch. A transient failure here (a flaky
  # connection during this exact S3 write) aborted the observer
  # uncaught: bancos_confirmados had already been written, so the
  # action WAS "confirmed" somewhere, but the item was never durably
  # cleared from Agenda (S3 unchanged, even though shared$pagar_hoy_db()
  # just above had already optimistically updated in-memory -- so the
  # acting user saw nothing wrong), and the audit-log call further
  # down this same path never ran either -- no Actividad entry. One
  # root cause,
  # both of Mouse's reported symptoms. save_pagar_hoy_with_retry()
  # (R/persistence.R) gives this a bounded, synchronous retry instead
  # of silently failing once; on total failure it's treated as fatal
  # for THIS confirm (stop before abono activation and before logging
  # a false success), but the failure itself is now logged too, so
  # Actividad shows the inconsistency instead of nothing at all.
  save_result <- save_pagar_hoy_with_retry(ph, shared$current_user(),
                                            client_id = shared$effective_client_id(),
                                            base = ph_base, evento = .parte_ap)
  if (!isTRUE(save_result$ok)) {
    showNotification(
      tr("tablas.agenda.aviso.confirmada_agenda_no", n = as.character(save_result$attempts)),
      type = "error", duration = 15
    )
    tryCatch(log_action(
      user = shared$current_user(), module = "pagar_hoy",
      action = "confirmar_pago_incompleto",
      description = sprintf(
        "Confirmación de %s registrada en bancos_confirmados, pero Agenda no se pudo actualizar tras %d intento(s): %s",
        emp, save_result$attempts,
        if (!is.null(save_result$error)) conditionMessage(save_result$error) else "error desconocido"),
      target_id = emp,
      metadata  = list(empresa = emp, ids = rm_ids,
                       moneda = as.character(cur %||% NA_character_),
                       cuenta_id = as.character(cuenta_sel %||% NA_character_),
                       cuenta_origen = cuenta_ap$foto,   # T104
                       fecha_pago = as.character(fecha_pago %||% NA_character_),
                       pagos = .pago_audit_detalle(factura_rows, cur, cuenta_sel, fecha_pago)),
      client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
      viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
    ), error = function(e) NULL)
    return()
  }

  # found 2026-08-05: the abono-activation and manual_inv-archiving
  # blocks below already individually tryCatch() each of their OWN
  # save_*() calls -- but the surrounding control flow (loops, index
  # lookups) was not itself guarded, so an unexpected failure there
  # would still abort the observer before ever reaching the
  # notification/audit-log block further down, silently suppressing
  # the audit entry for a confirm that, by this point, has already
  # fully and durably succeeded (bancos_confirmados written, Agenda
  # cleared). Wrapping the whole secondary-processing section in one
  # outer tryCatch means a hiccup HERE can never also swallow the log
  # entry for the primary confirm action.
  secondary_err_ap <- tryCatch({

  # Activate abonos: write to abonos_db so calendar balance deduction takes effect
  if (nrow(abono_rows) && !is.null(shared$abonos_db)) {
    ab_new <- tibble::tibble(
      id          = purrr::map_chr(seq_len(nrow(abono_rows)), ~uuid::UUIDgenerate()),
      ledger      = abono_rows$ledger,
      Empresa     = abono_rows$Empresa,
      Moneda      = abono_rows$Moneda,
      Documento   = abono_rows$Documento,
      Parte       = abono_rows$Parte,
      importe     = abono_rows$Importe,
      fecha_abono = as.Date(fecha_pago),
      notas       = "",
      created_by  = shared$current_user(),
      created_at  = Sys.time(),
      status      = "active",
      fecha_factura = as.Date(abono_rows$fecha_factura %||% rep(as.Date(NA), nrow(abono_rows))),   # abonos etapa 1
      saldo_erp_ref = .ph_abono_saldo_ref(shared, abono_rows, "AP")
    )
    # Added on S3's whole current table (CM19); the session's copy
    # changes only once it is saved.
    tryCatch({
      shared$abonos_db(modificar_abonos(function(ab) upsert_abono(ab, ab_new),
                                        client_id = shared$effective_client_id(), evento = .parte_ap))
      bump_sync_version("abonos_db", client_id = shared$effective_client_id())
    }, error = function(e) {
      abono_error <<- conditionMessage(e)
      showNotification(tr("tablas.agenda.aviso.error_abono", error = e$message), type = "warning")
    })
  }

  # Plain manual entries (no provision_id): archive instead of
  # hard-delete, so undo can restore the real row losslessly (Stage 3's
  # mechanism) instead of faking a stand-in in Agenda. Provision-
  # derived rows keep today's hard-delete behavior for now -- Stage 5
  # extends the same archiving treatment to them, alongside the
  # separate undo_conf/pasivos_observers.R collision fix.
  if (!is.null(shared$manual_inv) && nrow(factura_rows)) {
    # Read fresh from S3 rather than trusting this session's possibly
    # stale in-memory copy -- this handler archives-and-removes rows,
    # so a stale read here can silently resurrect a row another
    # session already archived, or drop one it just added (found
    # 2026-07-24, a real incident). Single fetch, threaded through
    # both the plain-manual block below and the provision-derived
    # block further down -- do not re-fetch a second time there, or
    # this block's own archive-removal would be silently discarded.
    mi <- tryCatch(load_manual(client_id = shared$effective_client_id()),
                   error = function(e) NULL) %||% shared$manual_inv()
    mi_base <- mi   # before any archive below changes it: the saves' rebase base (CM09)
    archived_mi_ids <- character(0)   # T85: the provisions' save names these too (if the first save failed)
    if (!is.null(mi) && nrow(mi) && "id" %in% names(mi)) {
      plain_manual <- factura_rows[
        !is_erp_sourced(factura_rows$source) & is.na(factura_rows$provision_id),
      , drop = FALSE]

      if (nrow(plain_manual)) {
        .biz_key <- function(df) paste(
          toupper(trimws(df[["Empresa"]])), toupper(trimws(df[["Moneda"]])),
          toupper(trimws(df[["Documento"]])),
          sprintf("%.2f", round(as.numeric(df[["Importe"]]), 2)))

        pap      <- shared$papelera_rv() %||% load_papelera(client_id = shared$effective_client_id())
        enlaces  <- list()   # agenda item -> papelera event, applied on S3 below
        archived_mi_ids <- character(0)

        for (i in seq_len(nrow(plain_manual))) {
          fr     <- plain_manual[i, , drop = FALSE]
          mi_idx <- which(mi[["id"]] == fr[["id"]])
          if (!length(mi_idx)) {
            # Rows staged via Calendar's "Stage all"/"Stage selection"
            # or Search's stage_all/stage_selected always mint a FRESH
            # pagar_hoy id, decoupled from manual_inv's own id (unlike
            # the direct manual-entry "send to agenda" path, which
            # deliberately shares the id) -- id-match alone silently
            # misses these, a latent gap found while building this
            # stage. Fall back to the business key.
            mi_idx <- which(.biz_key(mi) == .biz_key(fr) & !mi[["id"]] %in% archived_mi_ids)
          }
          if (!length(mi_idx)) next
          mi_idx     <- mi_idx[1]
          to_archive <- mi[mi_idx, , drop = FALSE]
          pap <- add_to_papelera(pap, to_archive, ledger = "AP",
                                 deleted_by = shared$current_user(), disposition = "confirmed")
          event_id <- pap[["event_id"]][nrow(pap)]
          archived_mi_ids <- c(archived_mi_ids, mi[["id"]][mi_idx])

          enlaces[[length(enlaces) + 1L]] <- list(ids = fr[["id"]], event = event_id)
        }

        if (length(archived_mi_ids)) {
          shared$papelera_rv(pap)
          tryCatch(save_papelera(pap, client_id = shared$effective_client_id(), evento = .parte_ap),
                   error = function(e) {
                     showNotification(tr("tablas.agenda.aviso.error_archivar_manual", error = e$message), type = "warning")
                     tryCatch(log_action(
                       shared$current_user(), "pagar_hoy", "archivar_manual_fallo_guardado",
                       conditionMessage(e),
                       client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
                       viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
                       error = function(e2) NULL)
                   })
          conf_now <- tryCatch(enlazar_archivo_confirmaciones(shared$effective_client_id(), enlaces, evento = .parte_ap),
                               error = function(e) .ph_fallido("enlazar_archivo", "confirmar_pago", emp, e))
          if (!is.null(conf_now)) shared$bancos_confirmados(conf_now)
          mi <- mi[!mi[["id"]] %in% archived_mi_ids, , drop = FALSE]
          shared$manual_inv(mi)
          tryCatch(save_manual(mi, client_id = shared$effective_client_id(), base = mi_base, evento = .parte_ap, quita = archived_mi_ids),
                   error = function(e) .ph_fallido("guardar_manual", "confirmar_pago", emp, e,
                                                   tr("tablas.agenda.aviso.error_eliminar_manual", error = e$message)))
        }
      }

      # Provision-derived rows: also archive (Stage 5), not hard-delete
      # -- per Mouse's explicit rule, confirmation-history covers
      # EVERYTHING that gets confirmed, no special-casing by origin.
      # Recovering these works differently though (see undo_conf):
      # this archived copy is what undo_conf() restores (Bancos), and
      # then the provision goes back to "converted"
      # (pasivos_provision_item_reversed); deleting the confirmation
      # instead revives it to "provisional".
      prov_ids_to_remove <- factura_rows$provision_id[!is.na(factura_rows$provision_id)]
      if (length(prov_ids_to_remove) && "provision_id" %in% names(mi)) {
        manual_ids <- mi[["id"]][!is.na(mi[["provision_id"]]) & mi[["provision_id"]] %in% prov_ids_to_remove]
        if (length(manual_ids)) {
          pap      <- shared$papelera_rv() %||% load_papelera(client_id = shared$effective_client_id())
          enlaces  <- list()   # agenda item -> papelera event, applied on S3 below
          for (mid in manual_ids) {
            to_archive <- mi[mi[["id"]] == mid, , drop = FALSE]
            pid   <- to_archive[["provision_id"]][1]
            fr_id <- factura_rows[["id"]][!is.na(factura_rows[["provision_id"]]) &
                                          factura_rows[["provision_id"]] == pid]
            pap <- add_to_papelera(pap, to_archive, ledger = "AP",
                                   deleted_by = shared$current_user(), disposition = "confirmed")
            event_id <- pap[["event_id"]][nrow(pap)]
            if (length(fr_id)) {
              enlaces[[length(enlaces) + 1L]] <- list(ids = fr_id, event = event_id)
            }
          }
          shared$papelera_rv(pap)
          tryCatch(save_papelera(pap, client_id = shared$effective_client_id(), evento = .parte_ap),
                   error = function(e) {
                     showNotification(tr("tablas.agenda.aviso.error_archivar_manual", error = e$message), type = "warning")
                     tryCatch(log_action(
                       shared$current_user(), "pagar_hoy", "archivar_manual_fallo_guardado",
                       conditionMessage(e),
                       client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
                       viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
                       error = function(e2) NULL)
                   })
          conf_now <- tryCatch(enlazar_archivo_confirmaciones(shared$effective_client_id(), enlaces, evento = .parte_ap),
                               error = function(e) .ph_fallido("enlazar_archivo", "confirmar_pago", emp, e))
          if (!is.null(conf_now)) shared$bancos_confirmados(conf_now)

          mi_updated <- mi[!mi[["id"]] %in% manual_ids, , drop = FALSE]
          shared$manual_inv(mi_updated)
          tryCatch(save_manual(mi_updated, client_id = shared$effective_client_id(), base = mi_base, evento = .parte_ap, quita = c(manual_ids, archived_mi_ids)),
                   error = function(e) .ph_fallido("guardar_manual", "confirmar_pago", emp, e,
                                                   tr("tablas.agenda.aviso.error_eliminar_manual", error = e$message)))
        }
      }
    }
  }

  }, error = function(e) e)
  if (inherits(secondary_err_ap, "error")) {
    showNotification(
      tr("tablas.agenda.aviso.pagos_confirmados_error", error = conditionMessage(secondary_err_ap)),
      type = "warning", duration = 10
    )
  }

  .link_counter(.link_counter() + 1L)
  removeModal()
  {
    n_pago  <- nrow(factura_rows)
    n_abono <- nrow(abono_rows)
    msg <- character(0)
    if (n_pago  > 0) msg <- c(msg, paste0(n_pago,  " pago(s) confirmado(s)"))
    if (n_abono > 0) msg <- c(msg, if (is.null(abono_error)) paste0(n_abono, " abono(s) aplicado(s) al saldo")
                                   else tr("tablas.agenda.log.abono_no_aplicado", n = n_abono))
    showNotification(paste(msg, collapse = " · "), type = "message", duration = 3)
    log_action(shared$current_user(), "pagar_hoy", "confirmar_pago",
               paste(msg, collapse = " · "),
               target_id = emp,
               metadata = c(list(empresa = emp, n_pago = n_pago, n_abono = n_abono,
                               sap_ids = sap_fact_ids, man_ids = man_fact_ids,
                               moneda = as.character(cur %||% NA_character_),
                               cuenta_id = as.character(cuenta_sel %||% NA_character_),
                               cuenta_origen = cuenta_ap$foto,   # T104
                               fecha_pago = as.character(fecha_pago %||% NA_character_),
                               pagos = .pago_audit_detalle(factura_rows, cur, cuenta_sel, fecha_pago),
                               secondary_error = if (inherits(secondary_err_ap, "error"))
                                 conditionMessage(secondary_err_ap) else NA_character_),
                            if (!is.null(abono_error)) list(abono_error = abono_error)),
               client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
               viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
    avisos_actividad(shared$effective_client_id(), "confirmar_pago", shared$current_user(), list(cuerpo = paste(c(emp, msg), collapse = " · ")))
  }
}

# T94: payments whose bank is missing from BanBajío's catalog but is of the
# 40 series go in the file as before ("40" + prefix, ppl_banco_como_antes());
# each file that carries one leaves a trace in the log, with the prefixes
# and how many -- never an account. Never throws: the download goes on.
.ph_log_bancos_como_antes <- function(shared, emp, moneda, ppl_rows, fname) {
  if (is.null(ppl_rows) || !nrow(ppl_rows)) return(invisible(NULL))
  tryCatch({
    viejo <- ppl_banco_como_antes(ppl_rows$clabe_dest, dplyr::coalesce(as.character(ppl_rows$banco_dest), ""),
                                  ppl_rows$medio_pago)
    if (!any(viejo)) return(invisible(NULL))
    pref <- substr(stringr::str_pad(trimws(as.character(ppl_rows$clabe_dest[viejo])), 18, "left", "0"), 1, 3)
    cid  <- tryCatch(shared$effective_client_id(), error = function(e) NULL) %||% Sys.getenv("CLIENT_ID")
    log_action(
      tryCatch(shared$current_user(), error = function(e) NULL) %||% "unknown", "pagar_hoy",
      "ppl_banco_fuera_catalogo",
      sprintf("Archivo de pago %s: %d pago(s) con banco fuera del catálogo de BanBajío, enviado(s) como antes (40 + %s)",
              as.character(fname %||% ""), sum(viejo), paste(sort(unique(pref)), collapse = ", ")),
      target_id = emp,
      metadata  = list(empresa = emp, moneda = moneda, archivo = as.character(fname %||% NA_character_),
                       n = sum(viejo), prefijos = sort(unique(pref))),
      client_id             = cid,
      viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
    )
  }, error = function(e) message("[PAGOS_AUDIT] .ph_log_bancos_como_antes failed: ", e$message))
  invisible(NULL)
}

pagarHoyServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # T72-F (b): a write of Confirmar after the confirmation itself (the
    # archive link, the manual entries) that fails is shown to the user and
    # logged as <accion>_fallido, with the action it belonged to. `aviso`:
    # the text the user sees (a dictionary text, already translated).
    .ph_fallido <- function(accion, de, emp, e, aviso = tr("comun.error_guardar")) {
      message("[pagar_hoy] ", accion, " failed: ", conditionMessage(e))
      showNotification(aviso, type = "warning")
      tryCatch(log_action(
        shared$current_user(), "pagar_hoy", paste0(accion, "_fallido"),
        conditionMessage(e),
        target_id             = emp,
        metadata              = list(accion = de, empresa = emp),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
        error = function(e2) NULL)
      NULL
    }

    # The client's base currency (monedas fase 3, T34): Ajustes generales, or
    # MONEDA_BASE_OMISION while nobody chose one (or when this shared has no
    # moneda_base_cliente, as in the test apps). Only here, never global.
    moneda_base <- reactive(tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
                              MONEDA_BASE_OMISION)
    # The client's zone (CM27): its business day dates the bank payment files
    # and the proposed payment date, not the server's clock. ZONA_OMISION
    # until the client setting exists (CM27 fase 1: only the source changes).
    zona <- reactive(tryCatch(shared$zona_cliente()$zona, error = function(e) NULL) %||% ZONA_OMISION)
    hoy  <- function() hoy_en(isolate(zona()))
    # The currency a company's selector shows; its base until it is drawn.
    moneda_sel <- function(emp) input[[paste0("bal_cur_", emp)]] %||% moneda_base()
    # Currencies of a company's active bank accounts (Settings → Cuentas de
    # Empresa), alphabetical. Only from shared$ctas_cuentas (already loaded):
    # never an S3 read inside a renderUI.
    monedas_cuentas <- function(emp) {
      ctas <- tryCatch(if (is.function(shared$ctas_cuentas)) shared$ctas_cuentas(), error = function(e) NULL)
      if (!is.data.frame(ctas) || !nrow(ctas) || !all(c("Empresa", "Moneda") %in% names(ctas))) return(character())
      cmap <- tryCatch(shared$company_map(), error = function(e) c())
      ini  <- c(emp, names(cmap)[unname(cmap) == emp])
      act  <- if ("activa" %in% names(ctas)) ctas$activa %in% TRUE else rep(TRUE, nrow(ctas))
      m    <- ctas$Moneda[act & trimws(ctas$Empresa) %in% ini]
      if (!length(m)) return(character())
      sort(unique(ppl_moneda_cuenta(m, moneda_base())))
    }

    # Reactive company list — sourced from shared$company_map() so adding a new
    # empresa via the Empresas panel updates the tabs without app restart.
    all_companies_rv <- reactive({
      cmap <- shared$company_map()
      sort(unname(cmap))
    })

    # Reverse map: full name → initials  (e.g. "Networks Trucking Services" → "NTS")
    ini_map_rv <- reactive({
      cmap <- shared$company_map()   # named: initials → nombre_corto
      setNames(names(cmap), unname(cmap))
    })

    # ── Opening balance store: per-company, per-currency ────────────────────
    saldos_apertura <- reactiveVal(setNames(list(), character()))

    # Seed empty slots when new companies appear
    observe({
      cur <- saldos_apertura()
      for (e in all_companies_rv()) {
        if (is.null(cur[[e]])) cur[[e]] <- list()
      }
      saldos_apertura(cur)
    })

    # Load persisted values from S3 once the session user is known
    local({
      loaded <- FALSE
      observe({
        if (loaded) return()
        user <- tryCatch(shared$current_user(), error = function(e) NULL)
        if (!nzchar(user %||% "")) return()
        loaded <<- TRUE
        stored <- tryCatch(
          load_saldos_apertura_user(user, client_id = shared$effective_client_id()),
          error = function(e) list()
        )
        if (length(stored)) {
          cur <- saldos_apertura()
          for (emp in names(stored)) {
            if (is.list(stored[[emp]])) cur[[emp]] <- stored[[emp]]
          }
          saldos_apertura(cur)
        }
      })
    })

    # ── Staged queue ────────────────────────────────────────────────────────
    # staged() = pending only. Confirmed items are cleared from the agenda
    # immediately upon confirmation — they appear in Bancos > Historial instead.
    # SAP confirmed items remain in pagar_hoy_db with status="confirmed" for
    # audit / sync-bus propagation, but are never shown in the agenda UI.
    staged <- reactive({
      ph <- shared$pagar_hoy_db()
      if (is.null(ph) || !nrow(ph)) return(tibble::tibble(
        id=character(), ledger=character(), Empresa=character(),
        Moneda=character(), Documento=character(), Parte=character(),
        Importe=numeric(), FechaVenc=as.Date(character()),
        staged_by=character(), staged_at=as.POSIXct(character()),
        status=character(), source=character(), confirmed_at=as.POSIXct(character())
      ))
      agenda_pendientes(ph)   # the same rows Panorama counts (R/agenda_filas.R, T60)
    })

    active_staged <- reactive({
      staged()
    })

    # ── Supplier catalog (reactive, reloads when bancos module changes it) ──
    provs_db <- reactive({
      # If shared$proveedores_db exists (Phase 2), use it; else load from S3
      if (!is.null(shared$proveedores_db)) {
        shared$proveedores_db()
      } else {
        tryCatch(load_proveedores(client_id = shared$effective_client_id()), error = function(e) .schema_proveedores())
      }
    })

    # ── Match helper: returns annotated AP rows with ppl_status column ──────
    # ppl_status: "ok" | "no_clabe" | "no_match"
    #
    # Vectorized replacement for the old purrr::map_int approach (O(rows×suppliers)).
    # Strategy:
    #   1. One vectorized toupper pass over the filtered catalog — O(m), done once.
    #   2. Named-vector exact lookup for alias then nombre — O(1) per row via hash.
    #   3. Substring scan only for still-unmatched rows against aliases ≥3 chars.
    .annotate_ap <- function(ap_rows, empresa) {
      provs <- provs_db()
      if (is.null(provs) || !nrow(provs)) {
        return(dplyr::mutate(ap_rows, ppl_status = "no_match", alias = NA_character_,
                              clabe_dest = NA_character_, medio_pago = NA_character_))
      }

      ini          <- names(isolate(shared$company_map()))[unname(isolate(shared$company_map())) == empresa]
      empresa_keys <- c(empresa, ini)
      emp_provs <- provs |>
        dplyr::filter(is.na(Empresa) | Empresa == "" | Empresa %in% empresa_keys) |>
        dplyr::select(nombre, alias, clabe, medio_pago, banco) |>
        dplyr::filter(!is.na(alias) | !is.na(nombre))

      if (!nrow(emp_provs)) {
        return(dplyr::mutate(ap_rows, ppl_status = "no_match", alias = NA_character_,
                              clabe_dest = NA_character_, medio_pago = NA_character_))
      }

      # Full-catalog lookup — used ONLY for session overrides, which may
      # point to aliases from a different empresa entry (e.g. NTSBB vs TDCBANORTE).
      all_provs <- provs |>
        dplyr::filter(!is.na(alias) & nzchar(trimws(alias))) |>
        dplyr::select(nombre, alias, clabe, medio_pago, banco)
      all_alias_up     <- toupper(trimws(all_provs$alias))
      all_alias_lookup <- setNames(seq_len(nrow(all_provs)), all_alias_up)
      all_alias_lookup <- all_alias_lookup[nzchar(names(all_alias_lookup))]

      # ── Override map: Parte → alias (manually linked by user) ───────────────
      # Overrides stored in shared$parte_alias_map_db take priority over all
      # fuzzy matching. Empresa "" means "applies to all companies".
      override_map <- tryCatch(
        if (!is.null(shared$parte_alias_map_db)) shared$parte_alias_map_db()
        else load_parte_alias_map(client_id = shared$effective_client_id()),
        error = function(e) NULL
      )

      # Build a named vector: parte_upper → alias, for this empresa
      override_alias <- character(0)
      if (!is.null(override_map) && nrow(override_map)) {
        ov <- override_map[
          is.na(override_map$Empresa) | override_map$Empresa == "" |
          override_map$Empresa %in% empresa_keys, , drop = FALSE]
        if (nrow(ov)) {
          override_alias <- setNames(ov$alias, toupper(trimws(ov$Parte)))
        }
      }

      # Pre-compute lookup vectors
      alias_up  <- toupper(trimws(emp_provs$alias  %||% ""))
      nombre_up <- toupper(trimws(emp_provs$nombre %||% ""))
      alias_lookup  <- setNames(seq_len(nrow(emp_provs)), alias_up)
      nombre_lookup <- setNames(seq_len(nrow(emp_provs)), nombre_up)
      alias_lookup  <- alias_lookup[nzchar(names(alias_lookup))]
      nombre_lookup <- nombre_lookup[nzchar(names(nombre_lookup))]

      parte_up  <- toupper(trimws(ap_rows$Parte))
      codigo_up <- toupper(trimws(ap_rows$Codigo %||% rep("", nrow(ap_rows))))

      # Pre-initialize output columns so Pass -1 can assign by index into an existing column.
      # (Tibbles reject `df$newcol[i] <- val` when the column doesn't yet exist.)
      ap_rows$alias      <- NA_character_
      ap_rows$clabe_dest <- NA_character_
      ap_rows$banco_dest <- NA_character_
      ap_rows$medio_pago <- NA_character_

      # sess_resolved tracks rows whose fields are already written and must not be
      # overwritten by later passes. Initialized here so Pass 0 can set it.
      # (Pass -1 is the highest-priority user-facing override and ignores this flag.)
      idx           <- rep(NA_integer_, length(parte_up))
      sess_resolved <- rep(FALSE, length(parte_up))

      # Pass 0: exact Codigo match — uses FULL catalog so cross-empresa codes
      # (e.g. NTSBB stored under empresa NTS but staging under NL) resolve correctly.
      # Writes directly to ap_rows and marks sess_resolved so later passes can't clobber it.
      if (any(nzchar(codigo_up))) {
        for (i in which(nzchar(codigo_up))) {
          all_hit <- all_alias_lookup[codigo_up[i]]
          if (!is.na(all_hit)) {
            ap_rows$alias[i]      <- all_provs$alias[all_hit]
            ap_rows$clabe_dest[i] <- all_provs$clabe[all_hit]
            ap_rows$banco_dest[i] <- all_provs$banco[all_hit]
            ap_rows$medio_pago[i] <- all_provs$medio_pago[all_hit]
            sess_resolved[i]      <- TRUE
          }
        }
      }

      # Pass -1: session-only alias overrides — highest-priority, overrides even Pass 0.
      # Uses full-catalog lookup so aliases belonging to a different empresa entry resolve.
      # Writes all four fields directly; does not check sess_resolved (intentional).
      sess_ovr <- tryCatch(.session_alias_overrides(), error = function(e) list())
      if (length(sess_ovr)) {
        for (i in seq_along(parte_up)) {
          key <- paste0(empresa, "|", parte_up[i])
          if (!is.null(sess_ovr[[key]])) {
            ovr_val   <- sess_ovr[[key]]
            ovr_parts <- strsplit(ovr_val, "\\|")[[1]]
            ovr_alias <- toupper(trimws(ovr_parts[1]))
            ovr_clabe <- if (length(ovr_parts) > 1) trimws(ovr_parts[2]) else ""
            # Match by alias+CLABE for uniqueness; fall back to alias-only (backward compat)
            hit_rows <- if (nzchar(ovr_clabe)) {
              which(toupper(trimws(all_provs$alias)) == ovr_alias &
                    trimws(all_provs$clabe %||% "") == ovr_clabe)
            } else {
              which(toupper(trimws(all_provs$alias)) == ovr_alias)
            }
            hit <- if (length(hit_rows)) hit_rows[1L] else NA_integer_
            if (!is.na(hit)) {
              ap_rows$alias[i]      <- all_provs$alias[hit]
              ap_rows$clabe_dest[i] <- all_provs$clabe[hit]
              ap_rows$banco_dest[i] <- all_provs$banco[hit]
              ap_rows$medio_pago[i] <- all_provs$medio_pago[hit]
              idx[i]           <- NA_integer_
              sess_resolved[i] <- TRUE
            }
          }
        }
      }

      # Pass 0b: override map — if this Parte has a saved link, use it directly.
      # Skip rows already resolved by the session override (user's explicit choice wins).
      # Falls back to all_alias_lookup (full catalog) when the empresa-scoped lookup
      # misses — handles cross-empresa aliases (e.g. NTSBB stored under a different
      # Empresa entry). When resolved via all_provs, fields are written directly and
      # the row is marked resolved so later passes leave it alone.
      if (length(override_alias)) {
        ov_hit <- override_alias[parte_up]
        for (i in seq_along(parte_up)) {
          if (!sess_resolved[i] && !is.na(ov_hit[i])) {
            alias_key <- toupper(trimws(ov_hit[i]))
            hit <- alias_lookup[alias_key]
            if (!is.na(hit)) {
              idx[i] <- hit          # resolved in empresa-scoped catalog — normal path
            } else {
              # Fall back to full catalog (cross-empresa alias)
              all_hit <- all_alias_lookup[alias_key]
              if (!is.na(all_hit)) {
                ap_rows$alias[i]      <- all_provs$alias[all_hit]
                ap_rows$clabe_dest[i] <- all_provs$clabe[all_hit]
                ap_rows$banco_dest[i] <- all_provs$banco[all_hit]
                ap_rows$medio_pago[i] <- all_provs$medio_pago[all_hit]
                idx[i]           <- NA_integer_   # already written, skip idx assign
                sess_resolved[i] <- TRUE
              }
            }
          }
        }
      }

      # Pass 1: exact alias match (for rows not yet resolved by any override)
      miss <- is.na(idx) & !sess_resolved
      if (any(miss)) idx[miss] <- alias_lookup[parte_up[miss]]

      # Pass 2: exact nombre match
      miss <- is.na(idx) & !sess_resolved
      if (any(miss)) idx[miss] <- nombre_lookup[parte_up[miss]]

      # Pass 3: alias substring scan
      still_miss <- which(is.na(idx) & !sess_resolved)
      if (length(still_miss) && length(alias_lookup)) {
        valid_aliases <- names(alias_lookup)[nchar(names(alias_lookup)) >= 3]
        for (i in still_miss) {
          hit <- which(stringr::str_detect(parte_up[i], stringr::fixed(valid_aliases)))
          if (length(hit)) idx[i] <- alias_lookup[valid_aliases[hit[1]]]
        }
      }

      # Assign fields from idx — but only for rows NOT already resolved by Pass -1
      # (those have idx = NA_integer_ and their fields already written above).
      needs_idx <- !is.na(idx)
      if (any(needs_idx)) {
        ap_rows$alias[needs_idx]      <- emp_provs$alias[idx[needs_idx]]
        ap_rows$clabe_dest[needs_idx] <- emp_provs$clabe[idx[needs_idx]]
        ap_rows$banco_dest[needs_idx] <- emp_provs$banco[idx[needs_idx]]
        ap_rows$medio_pago[needs_idx] <- emp_provs$medio_pago[idx[needs_idx]]
      }
      # T146: the medio the file will carry, from the bank and the account
      # (ppl_medio_pago, R/ppl_generator.R) -- never the vendor's stored
      # copy (88 of Networks' BanBajío vendors had "SPI" stored while the
      # file sent them BCO). Only rows with a vendor and a currency: an
      # unmatched row keeps NA, a row without Moneda keeps the stored medio.
      mon_t146 <- ap_rows[["Moneda"]] %||% rep(NA_character_, nrow(ap_rows))
      con_prov <- !is.na(ap_rows$alias) & !is.na(mon_t146)
      ap_rows$medio_pago[con_prov] <- ppl_medio_pago(
        mon_t146[con_prov], dplyr::coalesce(ap_rows$banco_dest[con_prov], ""), ap_rows$clabe_dest[con_prov])
      # ppl_status: check actual column values so Pass -1 rows are classified correctly
      ap_rows$ppl_status <- dplyr::case_when(
        is.na(ap_rows$alias)                                                       ~ "no_match",
        is.na(ap_rows$clabe_dest) | trimws(ap_rows$clabe_dest) == "" |
          ap_rows$clabe_dest == "000000000000000000"                               ~ "no_clabe",
        # EJD3: an account the file can't carry -- another bank's account that
        # is not an 18-digit CLABE (a card, a short account), or a BanBajío
        # account of 14, 15 or 17 digits (T182) -- would go in padded as a
        # false CLABE. Asked with the file's own rule and medio. The CLABE's
        # check digit is not asked here: SPEI refuses a wrong one.
        !ppl_cuenta_pagable(ap_rows$clabe_dest, dplyr::coalesce(as.character(ap_rows$banco_dest), ""),
                            ppl_medio_pago(ap_rows[["Moneda"]] %||% rep(NA_character_, nrow(ap_rows)),
                                           dplyr::coalesce(as.character(ap_rows$banco_dest), "")))
                                                                                   ~ "cuenta_no_clabe",
        # T94: a CLABE whose bank is not in BanBajío's catalog (Anexo 4) cannot
        # go in the file. Asked with the file's own rule: the medio the file
        # will carry and its bank key (ppl_banco_en_catalogo, R/ppl_generator.R).
        !ppl_banco_en_catalogo(ap_rows$clabe_dest, ap_rows$banco_dest,
                               ap_rows[["Moneda"]] %||% rep(NA_character_, nrow(ap_rows)))
                                                                                   ~ "banco_fuera_catalogo",
        TRUE                                                                       ~ "ok"
      )
      ap_rows
    }

    # ── Annotation cache — see .annotate_ap_cached below for its key ─────────
    # Prevents re-annotating the same AP rows on currency-switch or saldo edits.
    # The env lives for the module session; link/unlink still clear it.
    .annot_cache <- new.env(parent = emptyenv())

    # Session-only alias overrides: named list keyed by "empresa|parte_upper" → alias string.
    # Never saved to S3. Resets on page refresh. Used by .annotate_ap to override catalog match.
    .session_alias_overrides <- reactiveVal(list())

    # Incremented after every link/unlink to force table re-render
    .link_counter <- reactiveVal(0L)

    # The cache holds ONLY the columns .annotate_ap adds, by row id, and pastes
    # them onto the rows passed in -- so Importe, FechaVenc, tipo_item, id and
    # order always come from the fresh rows. It used to return the whole
    # cached row, keyed on Parte/Documento/Codigo alone: an Importe edited or
    # a date moved in the Calendar (.sync_staged), or an invoice re-staged as
    # an abono, came back with the old row, and the payment preview, the PPL
    # file and the .zip paid the OLD amount (found 2026-11-01, T06 inventory).
    # The key also carries everything the annotation reads -- the supplier
    # catalog, the saved Parte -> alias links, this session's overrides and
    # the company map -- so a CLABE corrected in Proveedores (here or in
    # another session, via the sync bus) is never paid to the old account.
    # Reading them here also makes the tables re-render when they change.
    # With every row's data fresh, the table's order (by FechaVenc) again
    # matches the order the confirm handlers sort by.
    .annot_cols <- c("alias", "clabe_dest", "banco_dest", "medio_pago", "ppl_status")
    .annotate_ap_cached <- function(ap_rows, empresa) {
      ids <- as.character(ap_rows[["id"]] %||% rep(NA_character_, nrow(ap_rows)))
      if (!nrow(ap_rows) || anyNA(ids) || anyDuplicated(ids)) return(.annotate_ap(ap_rows, empresa))
      o   <- order(ids)
      key <- paste0(empresa, "_", digest::digest(list(
        ids[o], ap_rows$Parte[o], ap_rows[["Codigo"]][o],
        provs_db(),
        if (!is.null(shared$parte_alias_map_db)) shared$parte_alias_map_db(),
        .session_alias_overrides(),
        shared$company_map())))
      ann <- .annot_cache[[key]]
      if (is.null(ann)) {
        full <- .annotate_ap(ap_rows, empresa)
        ann  <- data.frame(id = ids, full[, intersect(.annot_cols, names(full)), drop = FALSE],
                           stringsAsFactors = FALSE)
        .annot_cache[[key]] <- ann
      }
      m <- match(ids, ann$id)
      for (cl in setdiff(names(ann), "id")) ap_rows[[cl]] <- ann[[cl]][m]
      ap_rows
    }

    # Currency selectors are now live renderUI outputs — see per-company loop.

    # ── The Agenda's two tables (hd_table, T06) ─────────────────────────────
    # Their ids: the company's name without spaces or dots, so the element's
    # id also works as a CSS #selector.
    .ph_tabla_id <- function(libro, emp) paste0("tbl_", libro, "_", gsub("[^A-Za-z0-9]", "_", emp))
    .ph_columnas_ap <- list(
      col_insignia("Archivo", "tablas.agenda.archivo", mapa = list(
        ok       = list(texto = "tablas.agenda.incluido",     tono = "exito"),
        no_clabe = list(texto = "tablas.agenda.sin_clabe",    tono = "aviso"),
        no_match = list(texto = "tablas.agenda.sin_catalogo", tono = "peligro"),
        cuenta_no_clabe = list(texto = "tablas.ppl.cuenta_no_clabe", tono = "peligro"),   # EJD3
        banco_fuera_catalogo = list(texto = "tablas.ppl.banco_fuera_catalogo", tono = "peligro"))),
      col_texto("Proveedor", "tablas.agenda.proveedor"),
      col_texto("Cuenta", "tablas.agenda.cuenta"),
      col_insignia("Tipo", "tablas.facturas.tipo", mapa = list(
        abono = list(texto = "tablas.agenda.abono", tono = "aviso"))),
      col_texto("Referencia", "tablas.agenda.concepto"),
      col_texto("Documento", "tablas.facturas.documento", recorte = FALSE, opcional = TRUE, visible = FALSE),
      col_fecha("Vencimiento", "tablas.agenda.vencimiento"),
      col_dinero("Importe", "tablas.facturas.importe", moneda = "Moneda"))
    .ph_columnas_ar <- list(
      col_texto("Cliente", "tablas.agenda.cliente"),
      col_insignia("Tipo", "tablas.facturas.tipo", mapa = list(
        abono = list(texto = "tablas.agenda.abono", tono = "aviso"))),
      col_texto("Documento", "tablas.facturas.documento", recorte = FALSE),
      col_fecha("Vencimiento", "tablas.agenda.vencimiento"),
      col_dinero("Importe", "tablas.facturas.importe", moneda = "Moneda"))
    # Referencia -- the Pagos table's column and the PPL's concepto, the text
    # the supplier sees in its bank: ONE per Agenda row of `filas`, from that
    # row's own invoice, "" when there is none (each caller falls back to the
    # Documento). T52g: a lookup by Documento alone could hand a reused number
    # ANOTHER invoice's Factura (another year, another currency, a manual with
    # the same number). For one company, since the same number exists in two
    # (T06); SAP and the stores may name it in full or by its initials
    # (shared$company_map()); a source without an Empresa column isn't
    # filtered. By the row's source:
    #   - ERP row: SAP's row with the same Moneda, Documento and "Fecha de
    #     contabilización" = fecha_factura. A row without fecha_factura (older
    #     than agenda_filas_factura) takes its document's Factura only while
    #     the document is one invoice (.politica_doc_unica, the T52 rule). A
    #     SAP without the Moneda or the date column doesn't filter on it.
    #   - overrides = TRUE (the table): over that, the ✎'s override of ITS
    #     invoice (T52e: sobrescrituras_por_factura on number and posting
    #     date, never the number alone). Company and currency were never
    #     compared there (de_emp already keeps this company).
    #   - manual row: its manual_inv row by id (stage_manual_row_to_agenda
    #     copies the id); an older row whose id matches none, Moneda +
    #     Documento while the manuals have one Factura for it.
    #   - source NA (older Agenda rows): SAP by invoice first; without a SAP
    #     invoice, the manual as a manual row. Never a manual over a SAP
    #     invoice that matches.
    # A manual no longer overrides a SAP row: the ✎ corrects a SAP invoice's
    # Referencia (integrator, 2026-11-18).
    .ph_referencias <- function(emp, filas, overrides = FALSE) {
      n   <- NROW(filas)
      out <- rep("", n)
      if (!n) return(out)
      cmap   <- shared$company_map()
      claves <- c(emp, names(cmap)[unname(cmap) == emp])
      de_emp <- function(df) {
        if (is.null(df) || !nrow(df) || !"Empresa" %in% names(df)) return(df)
        df[trimws(as.character(df[["Empresa"]])) %in% claves, , drop = FALSE]
      }
      col <- function(df, nm) if (nm %in% names(df)) df[[nm]] else rep(NA, NROW(df))
      txt <- function(x) { x <- trimws(as.character(x)); x[is.na(x)] <- ""; x }
      doc <- txt(filas[["Documento"]])
      mon <- txt(col(filas, "Moneda"))
      fec <- suppressWarnings(as.Date(col(filas, "fecha_factura")))
      src <- as.character(col(filas, "source"))
      es_manual <- !is.na(src) & !is_erp_sourced(src)
      en_sap    <- rep(FALSE, n)

      # SAP, by invoice.
      sap <- de_emp(tryCatch(shared$sap_data()[["AP"]], error = function(e) NULL))
      if (!is.null(sap) && nrow(sap) && all(c("Factura", "Documento") %in% names(sap))) {
        s_doc <- txt(sap$Documento); s_fac <- txt(sap$Factura)
        s_mon <- if ("Moneda" %in% names(sap)) txt(sap$Moneda) else NULL
        s_fec <- if ("Fecha de contabilización" %in% names(sap))
          suppressWarnings(as.Date(sap[["Fecha de contabilización"]])) else as.Date(rep(NA_character_, nrow(sap)))
        unica <- .politica_doc_unica(paste(s_mon %||% "", s_doc, sep = "\r"), s_fec)
        for (i in which(!es_manual & nzchar(doc))) {
          c_i <- s_doc == doc[i] & (if (is.null(s_mon)) TRUE else s_mon == mon[i])
          if (!any(c_i)) next
          j <- which(c_i & !is.na(s_fec) & s_fec == fec[i])          # its own invoice
          if (!length(j) && (if (is.na(fec[i])) all(unica[c_i]) else all(is.na(s_fec[c_i]))))
            j <- which(c_i)                                           # undated: one invoice only
          if (length(j)) { out[i] <- s_fac[j[1L]]; en_sap[i] <- TRUE }
        }
      }

      if (isTRUE(overrides)) {
        ov  <- tryCatch(shared$sap_ov_db(), error = function(e) NULL)
        sel <- which(!es_manual & col(filas, "ledger") %in% "AP")
        if (!is.null(ov) && nrow(ov) && length(sel) &&
            all(c("ledger", "Documento", "Factura_override") %in% names(ov))) {
          ov <- de_emp(ov[ov[["ledger"]] == "AP" & !is.na(ov[["Factura_override"]]), , drop = FALSE])
          if (NROW(ov)) {
            ov$Empresa <- emp; ov$Moneda <- ""; ov$Documento <- trimws(as.character(ov$Documento))
            una <- data.frame(Empresa = emp, Moneda = "", Documento = doc[sel],
                              `Fecha de contabilización` = fec[sel],
                              check.names = FALSE, stringsAsFactors = FALSE)
            k <- sobrescrituras_por_factura(una, ov, "AP")
            v <- txt(ov$Factura_override[k])
            out[sel][nzchar(v)] <- v[nzchar(v)]
          }
        }
      }

      man <- tryCatch(shared$manual_inv(), error = function(e) NULL)
      if (!is.null(man) && nrow(man) && all(c("Documento", "Factura", "ledger") %in% names(man))) {
        man <- de_emp(man[man$ledger %in% "AP", , drop = FALSE])
        busca <- which((es_manual | is.na(src)) & !en_sap)
        if (NROW(man) && length(busca)) {
          m_fac <- txt(man$Factura)
          hecho <- integer(0)
          if ("id" %in% names(man)) {
            ids <- as.character(col(filas, "id"))[busca]
            j   <- match(ids, as.character(man$id))
            j[is.na(ids)] <- NA_integer_
            out[busca[!is.na(j)]] <- m_fac[j[!is.na(j)]]
            hecho <- busca[!is.na(j)]
          }
          m_doc <- txt(man$Documento)
          m_mon <- if ("Moneda" %in% names(man)) txt(man$Moneda) else NULL
          for (i in setdiff(busca, hecho)) {
            f <- unique(m_fac[m_doc == doc[i] & (if (is.null(m_mon)) TRUE else m_mon == mon[i])])
            if (length(f) == 1L) out[i] <- f
          }
        }
      }
      out
    }

    # "Ver datos de origen" (the class's crudos, in the Editar bar): the raw
    # SAP rows behind the marked rows -- nothing marked, the whole table --
    # in the same viewer as Vencidos and the lupa. By company AND document:
    # the same number exists in two companies. SAP may name the company by
    # its full name or its initials (shared$company_map()).
    ver_sap <- datos_sap_visor()   # the viewer's table, made once (T21)
    .ph_crudos <- function(libro, emp, d, ids) {
      docs <- d$Documento[if (length(ids)) d$id %in% ids else TRUE]
      raw  <- tryCatch(shared$sap_data()[[libro]], error = function(e) NULL)
      if (!is.null(raw) && nrow(raw) && all(c("Documento", "Empresa") %in% names(raw))) {
        cmap <- shared$company_map()
        de_emp <- trimws(as.character(raw[["Empresa"]])) %in% c(emp, names(cmap)[unname(cmap) == emp])
        raw <- raw[de_emp & trimws(as.character(raw[["Documento"]])) %in% trimws(as.character(docs)), , drop = FALSE]
        if (nrow(raw)) raw[["Ledger"]] <- libro
      } else raw <- NULL
      ver_sap(raw)
    }
    .ph_ap_vacia <- data.frame(id = character(), Archivo = character(), Proveedor = character(),
                               Cuenta = character(), Tipo = character(), Referencia = character(),
                               Documento = character(), Vencimiento = as.Date(character()),
                               Importe = numeric(), Moneda = character(), Codigo = character(),
                               CLABE = character(), .acciones = character(),
                               stringsAsFactors = FALSE, check.names = FALSE)
    .ph_ar_vacia <- data.frame(id = character(), Cliente = character(), Tipo = character(),
                               Documento = character(), Vencimiento = as.Date(character()),
                               Importe = numeric(), Moneda = character(),
                               stringsAsFactors = FALSE)

    # ── Global totals bar ────────────────────────────────────────────────────
    output$global_total_ui <- renderUI({
      s <- active_staged()   # pending-only for position calculation
      if (!nrow(s)) return(tags$span(class = "text-muted small", tr("tablas.agenda.sin_elementos")))
      ap <- s |> dplyr::filter(ledger == "AP") |>
        dplyr::group_by(Moneda) |> dplyr::summarise(t = sum(Importe, na.rm = TRUE), .groups = "drop")
      ar <- s |> dplyr::filter(ledger == "AR") |>
        dplyr::group_by(Moneda) |> dplyr::summarise(t = sum(Importe, na.rm = TRUE), .groups = "drop")
      all_cur <- sort(unique(c(ap$Moneda, ar$Moneda)))
      pills <- lapply(all_cur, function(cur) {
        out <- sum(ap$t[ap$Moneda == cur], na.rm = TRUE)
        in_ <- sum(ar$t[ar$Moneda == cur], na.rm = TRUE)
        net <- in_ - out
        tagList(
          if (out > 0) tags$span(class = "badge bg-danger me-1",
            paste0("\u2193 ", monto_moneda(out, cur))) else NULL,
          if (in_ > 0) tags$span(class = "badge bg-success me-1",
            paste0("\u2191 ", monto_moneda(in_, cur))) else NULL,
          # The net only when money goes both ways: with one flow it equals
          # that flow's pill, and showed the same amount twice (PENDIENTES 21-dic).
          if ((out > 0 && in_ > 0) || (out <= 0 && in_ <= 0))
            tags$span(class = paste("badge me-2", if (net >= 0) "bg-success" else "bg-danger"),
              paste0("= ", monto_moneda(net, cur))) else NULL
        )
      })
      div(class = "d-flex align-items-center gap-1 flex-wrap",
        tags$span(class = "text-muted small me-1", tr("tablas.agenda.posicion_neta")), !!!pills)
    })

    # ── Company tab panels — rebuilt when company list changes.
    #    isolate(staged()) pre-fills badge counts at render time so badges show
    #    immediately; the separate observer keeps them live on subsequent changes.
    output$ph_panels_ui <- renderUI({
      all_cos  <- all_companies_rv()
      ini_map  <- ini_map_rv()
      s_snap   <- isolate(active_staged())  # badges show pending-only count
      # T183: the colour order, read once for every tab and isolated (a new
      # SAP read must not rebuild the tabs; the observer below repaints).
      orden    <- isolate(monedas_orden_sesion(shared, s_snap$Moneda))
      panels <- lapply(all_cos, function(emp) {
        ini        <- ini_map[[emp]] %||% emp
        badge_id   <- ns(paste0("ph_badge_", make.names(emp, unique = FALSE)))
        emp_snap   <- dplyr::filter(s_snap, Empresa == emp)
        cur_counts <- if (nrow(emp_snap)) table(emp_snap$Moneda) else integer(0)
        tabPanel(
          title = HTML(paste0(
            '<span class="ph-tab-ini">', htmltools::htmlEscape(ini), '</span>',
            '<span id="', badge_id, '" class="ph-tab-badge">',
            .ph_badge_html(cur_counts, orden),
            '</span>'
          )),
          value = emp,
          div(class = "ph-company-panel p-3",
            div(class = "d-flex align-items-center gap-4 mb-3 px-3 py-2 rounded bg-light border",
              div(class = "d-flex gap-3 align-items-center",
                div(
                  tags$label(tr("tablas.agenda.moneda"), class = "form-label small text-muted mb-1"),
                  uiOutput(ns(paste0("cur_sel_", emp)))
                ),
                div(
                  tags$label(tr("tablas.agenda.saldo_apertura"), class = "form-label small text-muted mb-1"),
                  hd_numero_input(ns(paste0("bal_", emp)), NULL, formato = "monto",
                                  value = 0, step = 1000, width = "180px")   # no min: an overdraft (T66_E2_min0)
                )
              ),
              tags$div(class = "vr", style = "height:48px;"),
              uiOutput(ns(paste0("calc_", emp)))
            ),
            div(class = "ph-section mb-3",
              uiOutput(ns(paste0("hdr_ap_", emp))),
              uiOutput(ns(paste0("legend_", emp))),
              hd_table_ui(ns(.ph_tabla_id("ap", emp)))
            ),
            div(class = "ph-section",
              uiOutput(ns(paste0("hdr_ar_", emp))),
              hd_table_ui(ns(.ph_tabla_id("ar", emp)))
            )
          )
        )
      })
      do.call(tabsetPanel, c(panels, list(id = ns("company_tab"))))
    })

    # ── Tab badge live-updater — pending-only counts (badges = items needing action)
    observe({
      # T69: the badges say how many payments each company has in the Agenda
      # -- treasury, so never sent to a tier without the Agenda tab.
      permitida <- session$userData$hd_pestana_permitida
      if (is.function(permitida) && !isTRUE(tryCatch(permitida("PH"), error = function(e) FALSE))) return()
      s   <- active_staged()
      cos <- isolate(all_companies_rv())
      # T183: not isolated -- a new SAP read can change the order, and then
      # the pills repaint (one small message per company).
      orden <- monedas_orden_sesion(shared, s$Moneda)
      for (emp in cos) {
        badge_id   <- ns(paste0("ph_badge_", make.names(emp, unique = FALSE)))
        emp_s      <- dplyr::filter(s, Empresa == emp)
        cur_counts <- if (nrow(emp_s)) table(emp_s$Moneda) else integer(0)
        session$sendCustomMessage("ph_update_badge",
          list(id = badge_id, html = .ph_badge_html(cur_counts, orden)))
      }
    })

    # ── Per-company outputs and observers — registered once per empresa ──────
    observe({
      for (emp in all_companies_rv()) {
        if (isTRUE(session$userData[[paste0("ph_obs_", emp)]])) next
        session$userData[[paste0("ph_obs_", emp)]] <- TRUE

        local({
          emp <- emp  # capture loop variable

      # Currency selector — reactive so new currencies appear the instant invoices arrive
      output[[paste0("cur_sel_", emp)]] <- renderUI({
        s    <- staged()
        # The base first (it opens there), then the documents' currencies by
        # how many use each, then those of the company's active bank accounts
        # (T34: a company with no documents still offers its USD account).
        curs <- unique(c(monedas_en_datos(dplyr::filter(s, Empresa == emp)$Moneda, moneda_base()),
                         monedas_cuentas(emp)))
        cur_val <- isolate(input[[paste0("bal_cur_", emp)]])
        sel     <- if (!is.null(cur_val) && cur_val %in% curs) cur_val else curs[1]
        selectInput(ns(paste0("bal_cur_", emp)), NULL,
                    choices = curs, selected = sel, width = "100px")
      })

      # Balance calc strip — pending-only so confirmed items don't distort position
      output[[paste0("calc_", emp)]] <- renderUI({
        s_emp   <- active_staged() |> dplyr::filter(Empresa == emp)
        cur_sel <- moneda_sel(emp)
        bal_val <- saldos_apertura()[[emp]][[cur_sel]] %||% 0
        s_ap    <- s_emp |> dplyr::filter(ledger == "AP", Moneda == cur_sel)
        s_ar    <- s_emp |> dplyr::filter(ledger == "AR", Moneda == cur_sel)
        tp      <- sum(s_ap$Importe, na.rm = TRUE)
        tc      <- sum(s_ar$Importe, na.rm = TRUE)
        net     <- bal_val - tp + tc
        div(class = "d-flex gap-4 align-items-center small",
          div(class = "text-center",
            div(class = "text-muted mb-0", tr("tablas.agenda.saldo_apertura")),
            div(class = "fw-bold fs-6", monto_moneda(bal_val, cur_sel))),
          div(class = "text-center",
            div(class = "text-danger mb-0", tr("tablas.agenda.menos_pagos", moneda = cur_sel)),
            div(class = "fw-bold text-danger", monto_moneda(tp, cur_sel))),
          div(class = "text-center",
            div(class = "text-success mb-0", tr("tablas.agenda.mas_cobros", moneda = cur_sel)),
            div(class = "fw-bold text-success", monto_moneda(tc, cur_sel))),
          div(class = "text-center",
            div(class = "text-muted mb-0", tr("tablas.agenda.posicion_proyectada")),
            div(class = paste("fw-bold fs-5", if (net < 0) "text-danger" else "text-success"),
                monto_moneda(net, cur_sel))),
          actionButton(
            ns(paste0("open_icmap_", emp)),
            tagList(icon("diagram-project"), paste0(" ", tr("tablas.agenda.mapa_ic"))),
            class = "btn btn-sm btn-outline-secondary ms-auto",
            title = tr("tablas.agenda.abrir_mapa_ic", empresa = emp)
          )
        )
      })

      # ── Opening balance: sync numericInput ↔ saldos_apertura ────────────────
      # Observer 1 — currency switch: load stored value for new currency
      observeEvent(input[[paste0("bal_cur_", emp)]], {
        cur    <- moneda_sel(emp)
        stored <- saldos_apertura()[[emp]][[cur]] %||% 0
        hd_numero_update(session, paste0("bal_", emp), value = stored)
      }, ignoreInit = FALSE)

      # Observer 2 — numericInput edit: persist value for current currency
      # Dirty-check: if Observer 1 fired updateNumericInput with the same value
      # that's already stored, skip the write to break the Observer1→2 loop.
      observeEvent(input[[paste0("bal_", emp)]], {
        cur         <- moneda_sel(emp)
        # T66: empty or a text (NA) used to become 0 and be saved; now it is
        # told and nothing is saved or logged. The field sends only when it
        # is left (or Enter), so the aviso comes once, not on every key. A
        # negative is accepted: an overdraft (the old min = 0 is gone).
        rev_bal <- hd_numero_revisar(input[[paste0("bal_", emp)]], tr("tablas.agenda.saldo_apertura"))
        if (!rev_bal$ok) {
          showNotification(rev_bal$aviso, type = "warning"); return()
        }
        new_val     <- rev_bal$valor
        current_val <- saldos_apertura()[[emp]][[cur]] %||% 0
        if (isTRUE(abs(new_val - current_val) < 0.001)) return()
        # T171 H2: the cell is changed on S3's list as it is now (a strict
        # re-read), never on the session's copy: a copy loaded from a failed
        # read is list(), and saving it whole erased the user's other balances.
        # Saved first (rule 17): a failed read or write saves nothing. Then the
        # session keeps what it had, the field goes back to it (observer 2
        # sees it equal and writes nothing), the user is told, and no
        # "actualizado" is logged.
        sa <- tryCatch(
          modificar_saldos_apertura_user(shared$current_user(), shared$effective_client_id(), function(sa) {
            sa[[emp]][[cur]] <- new_val
            sa
          }),
          error = function(e) {
            message("[AGENDA] saldos_apertura not saved (T171): ", conditionMessage(e))
            NULL
          })
        if (is.null(sa)) {
          showNotification(tr("comun.error_guardar"), type = "error")
          hd_numero_update(session, paste0("bal_", emp), value = current_val)
          return()
        }
        saldos_apertura(sa)
        log_action(shared$current_user(), "pagar_hoy", "editar_saldo_apertura",
                   sprintf("Saldo de apertura de %s (%s) actualizado a %s", emp, cur, fmt_money(new_val)),
                   target_id = emp,
                   metadata = list(empresa = emp, moneda = cur, valor = new_val),
                   client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                   viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
      }, ignoreInit = TRUE)

      # ── Legend for color codes ──────────────────────────────────────────────
      output[[paste0("legend_", emp)]] <- renderUI({
        s_emp   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur_sel <- moneda_sel(emp)
        s_cur   <- s_emp |> dplyr::filter(Moneda == cur_sel)
        if (!nrow(s_cur)) return(NULL)

        ann   <- .annotate_ap_cached(s_cur, emp)
        n_ok  <- sum(ann$ppl_status == "ok")
        n_par <- sum(ann$ppl_status == "no_clabe")
        n_no  <- sum(ann$ppl_status == "no_match")

        div(class = "d-flex gap-3 align-items-center mb-2 px-1",
          tags$span(class = "small text-muted", tr("tablas.agenda.leyenda_archivo")),
          tags$span(class = "ph-legend-dot ph-ok"),
          tags$span(class = "small", tr("tablas.agenda.n_incluidos", n = as.character(n_ok))),
          if (n_par > 0) tagList(
            tags$span(class = "ph-legend-dot ph-partial"),
            tags$span(class = "small text-warning", tr("tablas.agenda.n_sin_clabe", n = as.character(n_par)))
          ) else NULL,
          if (n_no > 0) tagList(
            tags$span(class = "ph-legend-dot ph-nomatch"),
            tags$span(class = "small text-danger", tr("tablas.agenda.n_sin_catalogo", n = as.character(n_no)))
          ) else NULL
        )
      })

      # ── AP section header ────────────────────────────────────────────────────
      output[[paste0("hdr_ap_", emp)]] <- renderUI({
        s_emp   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur_sel <- moneda_sel(emp)
        s_cur   <- s_emp |> dplyr::filter(Moneda == cur_sel)
        s_pend  <- s_cur |> dplyr::filter(status == "pending")
        s_conf  <- s_cur |> dplyr::filter(status == "confirmed")
        tp      <- sum(s_pend$Importe, na.rm = TRUE)

        # BanBajio count - pending rows only (confirmed are already paid) — selection-aware so it matches modal
        n_ok <- if (nrow(s_pend)) {
          ann_s   <- .annotate_ap_cached(s_pend, emp) |> dplyr::arrange(FechaVenc)
          ann_s2  <- .ph_filas_objetivo(ann_s, t_ap, m_ap)
          sum(ann_s2$ppl_status == "ok", na.rm = TRUE)
        } else 0L

        conf_pill <- if (nrow(s_conf) > 0)
          tags$span(class = "badge bg-secondary ms-1",
            title = tr("tablas.agenda.pagos_confirmados_titulo"),
            tr("tablas.agenda.n_confirmados", n = as.character(nrow(s_conf))))
        else NULL

        div(class = "ph-section-header d-flex align-items-center gap-2 mb-1",
          tags$span(class = "badge bg-danger", tr("tablas.agenda.pagos")),
          tags$span(class = "text-muted small",
            if (nrow(s_pend))
              tr("tablas.agenda.n_pendientes", n = as.character(nrow(s_pend)), monto = monto_moneda(tp, cur_sel))
            else tr("tablas.agenda.sin_pagos_pendientes", moneda = cur_sel)),
          conf_pill,
          if (nrow(s_cur))
            div(class = "ms-auto d-flex gap-2",
              actionButton(ns(paste0("remove_ap_", emp)), tr("tablas.agenda.quitar"),
                           class = "btn btn-sm btn-outline-secondary"),
              actionButton(ns(paste0("dl_preview_", emp)),
                           tagList(icon("file-arrow-down"),
                             paste0(" ", tr("tablas.agenda.boton_archivo", n = as.character(n_ok)))),
                           class = if (n_ok > 0) "btn btn-sm btn-outline-primary"
                                   else "btn btn-sm btn-outline-secondary disabled",
                           title = if (n_ok < nrow(s_pend))
                             tr("tablas.agenda.n_sin_alias", n = as.character(nrow(s_pend) - n_ok))
                           else tr("tablas.agenda.todos_encontrados")),
              actionButton(ns(paste0("confirm_ap_", emp)), tr("tablas.agenda.confirmar_pagos"),
                           class = "btn btn-sm btn-success")
            ) else NULL
        )
      })

      # ── AR section header ────────────────────────────────────────────────────
      output[[paste0("hdr_ar_", emp)]] <- renderUI({
        s_emp   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AR")
        cur_sel <- moneda_sel(emp)
        s_cur   <- s_emp |> dplyr::filter(Moneda == cur_sel)
        s_pend  <- s_cur |> dplyr::filter(status == "pending")
        s_conf  <- s_cur |> dplyr::filter(status == "confirmed")
        tc      <- sum(s_pend$Importe, na.rm = TRUE)
        conf_pill <- if (nrow(s_conf) > 0)
          tags$span(class = "badge bg-secondary ms-1",
            title = tr("tablas.agenda.cobros_confirmados_titulo"),
            tr("tablas.agenda.n_confirmados", n = as.character(nrow(s_conf))))
        else NULL

        div(class = "ph-section-header d-flex align-items-center gap-2 mb-1",
          tags$span(class = "badge bg-success", tr("tablas.agenda.cobros_esperados")),
          tags$span(class = "text-muted small",
            if (nrow(s_pend))
              tr("tablas.agenda.n_pendientes", n = as.character(nrow(s_pend)), monto = monto_moneda(tc, cur_sel))
            else tr("tablas.agenda.sin_cobros_pendientes", moneda = cur_sel)),
          conf_pill,
          if (nrow(s_cur))
            div(class = "ms-auto d-flex gap-2",
              actionButton(ns(paste0("remove_ar_", emp)), tr("tablas.agenda.quitar"),
                           class = "btn btn-sm btn-outline-secondary"),
              actionButton(ns(paste0("confirm_ar_", emp)), tr("tablas.agenda.confirmar_cobros"),
                           class = "btn btn-sm btn-primary")
            ) else NULL
        )
      })

      # ── AP table (hd_table "agenda_pagos") ───────────────────────────────
      # The currency's pending payments by FechaVenc. The catalog match is
      # the Archivo badge (with the legend above); the account (⇕), the link
      # (✎) and the catalog search (🔍) are row buttons, by status. They used
      # to be a coloured row and buttons inside the Proveedor cell.
      ap_datos <- reactive({
        .link_counter()   # reactive dependency — re-renders on link/unlink
        cur_sel <- moneda_sel(emp)
        s_cur   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP", Moneda == cur_sel)
        if (!nrow(s_cur)) return(.ph_ap_vacia)

        sess_ovr <- tryCatch(.session_alias_overrides(), error = function(e) list())
        ann <- .annotate_ap_cached(s_cur, emp) |>
          dplyr::arrange(FechaVenc)
        if (!"Codigo"     %in% names(ann)) ann[["Codigo"]]     <- NA_character_
        if (!"tipo_item" %in% names(ann)) ann[["tipo_item"]] <- NA_character_
        ref_tbl <- .ph_referencias(emp, ann, overrides = TRUE)   # one per row, with the ✎ (T52e/T52g)
        ann <- ann |> dplyr::mutate(
            live_alias = {
              keys <- paste0(emp, "|", toupper(trimws(Parte)))
              resolved <- alias
              for (i in seq_along(keys)) {
                ovr <- sess_ovr[[keys[i]]]
                if (!is.null(ovr) && nzchar(ovr)) {
                  # Stored as "alias|clabe" compound key — extract alias part only
                  resolved[i] <- strsplit(ovr, "\\|")[[1]][1]
                }
              }
              resolved
            },
            Referencia = dplyr::if_else(nzchar(ref_tbl), ref_tbl, Documento))
        data.frame(
          id          = ann$id,
          Archivo     = ann$ppl_status,
          Proveedor   = ann$Parte,
          Cuenta      = ifelse(ann$ppl_status == "no_match" | is.na(ann$live_alias), "", ann$live_alias),
          Tipo        = ifelse(!is.na(ann$tipo_item) & ann$tipo_item == "abono", "abono", ""),
          Referencia  = ann$Referencia,
          Documento   = ann$Documento,
          Vencimiento = ann$FechaVenc,
          Importe     = ann$Importe,
          Moneda      = ann$Moneda,
          Codigo      = ifelse(is.na(ann$Codigo), "", as.character(ann$Codigo)),
          CLABE       = ifelse(is.na(ann$clabe_dest), "", as.character(ann$clabe_dest)),
          .acciones   = ifelse(ann$ppl_status == "no_match", "buscar", "cambiar_cuenta,editar"),
          stringsAsFactors = FALSE, check.names = FALSE)
      })
      t_ap <- hd_table_server(.ph_tabla_id("ap", emp), tabla = "agenda_pagos",
                              datos = ap_datos, columnas = .ph_columnas_ap,
                              acciones_fila = c("cambiar_cuenta", "buscar", "editar"),
                              vacio = "tablas.agenda.vacio_pagos", visibles = TRUE)

      # Row buttons: the same ⇕ / ✎ / 🔍 handlers the cell buttons called.
      observeEvent(t_ap$accion(), {
        a <- t_ap$accion()
        d <- isolate(ap_datos())
        if (identical(a$accion, "crudos")) { .ph_crudos("AP", emp, d, a$ids); return() }
        f <- d[d$id %in% a$ids, , drop = FALSE]
        if (!nrow(f)) return()
        if (identical(a$accion, "cambiar_cuenta"))
          .ph_ciclar_alias(list(parte = f$Proveedor[1], emp = emp, current_alias = f$Cuenta[1],
                                current_clabe = f$CLABE[1], nonce = a$nonce))
        else if (a$accion %in% c("editar", "buscar"))
          .ph_abrir_lookup(list(parte = f$Proveedor[1], codigo = f$Codigo[1]))
      }, ignoreInit = TRUE)

      # ── AR table (hd_table "agenda_cobros") ──────────────────────────────
      ar_datos <- reactive({
        cur_sel <- moneda_sel(emp)
        s_cur   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AR", Moneda == cur_sel)
        if (!nrow(s_cur)) return(.ph_ar_vacia)
        s_sorted <- s_cur |> dplyr::arrange(FechaVenc)
        tipo     <- s_sorted[["tipo_item"]] %||% rep(NA_character_, nrow(s_sorted))
        # Abono rows must be visually distinguishable from real Cobros, same
        # as the Pagos table -- otherwise a partial payment looks exactly
        # like a full invoice awaiting collection (found 2026-07-24).
        data.frame(
          id          = s_sorted$id,
          Cliente     = s_sorted$Parte,
          Tipo        = ifelse(!is.na(tipo) & tipo == "abono", "abono", ""),
          Documento   = s_sorted$Documento,
          Vencimiento = s_sorted$FechaVenc,
          Importe     = s_sorted$Importe,
          Moneda      = s_sorted$Moneda,
          stringsAsFactors = FALSE, check.names = FALSE)
      })
      t_ar <- hd_table_server(.ph_tabla_id("ar", emp), tabla = "agenda_cobros",
                              datos = ar_datos, columnas = .ph_columnas_ar,
                              vacio = "tablas.agenda.vacio_cobros", visibles = TRUE)
      observeEvent(t_ar$accion(), {
        a <- t_ar$accion()
        if (identical(a$accion, "crudos")) .ph_crudos("AR", emp, isolate(ar_datos()), a$ids)
      }, ignoreInit = TRUE)

      # Marks that vanish (the integrator, T06 review). The engine drops
      # from its selection the ids that leave the data and sends the shorter
      # selection, so "the user unmarked" and "another session confirmed or
      # removed the marked rows" look alike in t$seleccion(). Each table
      # keeps the marks it last saw: a drop is the data's when the dropped
      # ids left the table and this session didn't confirm or remove them
      # itself (propias). Then the marks stay, to say what went missing.
      .ph_marcas_de <- function(t, datos) {
        marcas  <- reactiveVal(character(0))
        propias <- character(0)
        observeEvent(t$seleccion(), {
          sel <- t$seleccion(); antes <- marcas()
          faltan <- setdiff(antes, sel)
          ajenas <- setdiff(faltan, c(isolate(datos())$id, propias))
          if (length(faltan) && length(ajenas) == length(faltan) && all(sel %in% antes)) return()
          marcas(sel)
        }, ignoreNULL = FALSE, ignoreInit = TRUE)
        list(marcas  = marcas,
             propias = function(ids) propias <<- unique(c(propias, as.character(ids))),
             olvidar = function() marcas(character(0)))
      }
      m_ap <- .ph_marcas_de(t_ap, ap_datos)
      m_ar <- .ph_marcas_de(t_ar, ar_datos)
      # Another currency is another set of rows: the old marks don't carry.
      observeEvent(input[[paste0("bal_cur_", emp)]], { m_ap$olvidar(); m_ar$olvidar() }, ignoreInit = TRUE)

      # The rows an action acts on, by id (never by row position): the
      # marked ones; nothing marked -> what the search or a filter leaves
      # showing; nothing narrowing -> the whole currency. Luis (2026-11-01):
      # "confirmar se puede llevar solo lo de la búsqueda, si hay algo en
      # búsqueda". What's marked always wins -- even when some or all of it
      # is gone: then only what's left (maybe nothing), never the whole
      # currency. attr "marcadas"/"faltan": how many were marked and how
      # many of those are no longer here.
      .ph_filas_objetivo <- function(s_sorted, t, m) {
        sel <- m$marcas()
        if (length(sel)) {
          rows <- s_sorted[s_sorted$id %in% sel, , drop = FALSE]
          attr(rows, "marcadas") <- length(sel)
          attr(rows, "faltan")   <- sum(!sel %in% s_sorted$id)
          return(rows)
        }
        vis <- t$visibles()
        if (!is.null(vis)) return(s_sorted[s_sorted$id %in% vis, , drop = FALSE])
        s_sorted
      }
      # Every marked row is gone: say so and do nothing (the marks are
      # forgotten, so the next click is a fresh choice). TRUE = stop.
      .ph_marcas_ausentes <- function(rows, m) {
        if (nrow(rows) || !(attr(rows, "faltan") %||% 0L)) return(FALSE)
        showNotification(tr("tablas.agenda.marcas_ausentes"), type = "warning", duration = 8)
        m$olvidar()
        TRUE
      }
      # Some of them are gone: the line the modal shows before acting.
      .ph_marcas_parcial <- function(rows) {
        f <- attr(rows, "faltan") %||% 0L
        if (!f || !nrow(rows)) return(NULL)
        div(class = "alert alert-warning py-2 small mb-2",
            tr("tablas.agenda.marcas_parcial", faltan = f, marcadas = attr(rows, "marcadas"), quedan = nrow(rows)))
      }

      # ── PPL preview + download flow ──────────────────────────────────────
      # Step 1: user clicks "BanBajío (n)" → show match report modal
      observeEvent(input[[paste0("dl_preview_", emp)]], {
        if (!puede_o_avisa(shared, "can_register_payments")) return()   # as "Descargar todos" (preview_all)
        if (!credencial_fresca(session, "archivo_ppl", paste0("dl_preview_", emp))) return()   # 12 h: fingerprint before the PPL (R/sesion_pase.R)
        s_emp   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur_sel <- moneda_sel(emp)
        if (!ppl_moneda_soportada(cur_sel)) {
          showNotification(
            tr("tablas.agenda.aviso.moneda_no_soportada", moneda = cur_sel),
            type = "error", duration = 6)
          return()
        }
        s_cur   <- s_emp |> dplyr::filter(Moneda == cur_sel)
        ann_all <- .annotate_ap_cached(s_cur, emp) |> dplyr::arrange(FechaVenc)
        ann     <- .ph_filas_objetivo(ann_all, t_ap, m_ap)
        if (.ph_marcas_ausentes(ann, m_ap)) return()
        parcial <- .ph_marcas_parcial(ann)
        if (!nrow(ann)) {
          showNotification(tr("tablas.agenda.aviso.selecciona_facturas_primero"), type = "warning"); return()
        }

        ok   <- ann |> dplyr::filter(ppl_status == "ok")
        skip <- ann |> dplyr::filter(ppl_status != "ok")

        # Build Referencia lookup (Documento → Factura) — same logic as download handler
        # so the preview shows the concepto that will actually appear in the PPL file.
        # One per row, by id (T52g): a row's own invoice, not its number's.
        ref_prev <- stats::setNames(.ph_referencias(emp, ann), as.character(ann$id))
        # Helper: resolve Referencia for a row; falls back to Documento
        .ref_label <- function(id, doc) {
          d <- trimws(as.character(doc))
          r <- unname(ref_prev[as.character(id)])
          if (length(r) && !is.na(r) && nzchar(r)) r else d
        }

        # Origin accounts for selector
        cuenta_data <- get_cuentas_ppl_data(emp, cur_sel, shared)
        # No origin account at all (CM30): the notice says where to set it up
        # and there is no download button -- the file would debit from
        # "000000000000". The same fallback content() uses below.
        origen_ok <- (!is.null(cuenta_data) && nrow(cuenta_data) > 0) ||
          nzchar(get_cuenta_ppl(emp, cur_sel, shared))

        showModal(modalDialog(
          title = tagList(icon("file-arrow-down"),
                          paste0(" ", tr("tablas.agenda.archivo_titulo", empresa = emp, moneda = cur_sel))),
          size  = "m",
          easyClose = TRUE,

          tagList(
            parcial,
            # Summary counts
            div(class = "d-flex gap-3 mb-3",
              div(class = "text-center px-3 py-2 rounded bg-success-subtle border border-success-subtle",
                div(class = "fs-4 fw-bold text-success", nrow(ok)),
                div(class = "small text-success", tr("tablas.agenda.incluidos"))),
              div(class = "text-center px-3 py-2 rounded bg-danger-subtle border border-danger-subtle",
                div(class = "fs-4 fw-bold text-danger", nrow(skip)),
                div(class = "small text-danger", tr("tablas.agenda.excluidos")))
            ),

            # Included list
            if (nrow(ok)) tagList(
              tags$p(class = "fw-semibold text-success mb-1",
                     icon("circle-check"), paste0(" ", tr("tablas.agenda.se_incluiran"))),
              tags$ul(class = "list-unstyled ms-2 small mb-3",
                lapply(seq_len(nrow(ok)), function(i)
                  tags$li(
                    tags$span(class = "badge bg-success me-1", ok$alias[i]),
                    ok$Parte[i], " — ", monto_moneda(ok$Importe[i], cur_sel),
                    tags$span(class = "text-muted ms-1",
                              paste0("[", .ref_label(ok$id[i], ok$Documento[i]), "]"))
                  )
                )
              )
            ) else NULL,

            # Excluded list
            if (nrow(skip)) tagList(
              tags$p(class = "fw-semibold text-danger mb-1",
                     icon("circle-xmark"), paste0(" ", tr("tablas.agenda.se_excluiran"))),
              tags$ul(class = "list-unstyled ms-2 small mb-3",
                lapply(seq_len(nrow(skip)), function(i)
                  tags$li(class = "text-danger",
                    icon("triangle-exclamation"),
                    skip$Parte[i], " — ", monto_moneda(skip$Importe[i], cur_sel),
                    tags$span(class = "text-muted ms-1",
                              paste0("[", .ref_label(skip$id[i], skip$Documento[i]), "]")),
                    # T94: the reason, when it is the receiving bank.
                    if (identical(skip$ppl_status[i], "banco_fuera_catalogo"))
                      tags$span(class = "badge bg-danger-subtle text-danger-emphasis ms-1",
                                tr("tablas.ppl.motivo_banco",
                                   prefijo = substr(stringr::str_pad(trimws(as.character(skip$clabe_dest[i])), 18, "left", "0"), 1, 3))),
                    # EJD3: the reason, when the account is not a CLABE.
                    if (identical(skip$ppl_status[i], "cuenta_no_clabe"))
                      tags$span(class = "badge bg-danger-subtle text-danger-emphasis ms-1",
                                tr("tablas.ppl.motivo_cuenta"))
                  )
                )
              ),
              tags$p(class = "small text-muted",
                     tr("requisiciones.ppl.agregar_al_catalogo"))
            ) else NULL,

            # T94: SPID asks for the operation's classification; it goes in
            # the file (field 17). Only the guide's codes, "07 Otro" first
            # chosen; the server checks the value again (ppl_clasificacion).
            # The file in this currency has not been tried with the bank yet.
            if (ppl_requiere_clasificacion(cur_sel)) tagList(
              selectInput(ns(paste0("ppl_clasif_", emp)), tr("tablas.ppl.clasificacion"),
                          choices = stats::setNames(names(PPL_CLASIFICACIONES),
                                                    vapply(unname(PPL_CLASIFICACIONES), tr, character(1))),
                          selected = PPL_CLASIFICACION_DEFECTO, width = "100%", selectize = FALSE),
              tags$div(class = "alert alert-warning small mb-2",
                icon("flask"), " ", tr("tablas.ppl.por_probar", moneda = cur_sel))
            ) else NULL,

            if (!origen_ok)
              tags$div(class = "alert alert-warning small mb-0",
                icon("triangle-exclamation"), " ",
                tr("tablas.pagos.sin_cuenta_origen", empresa = emp, moneda = cur_sel))
            else if (is.null(cuenta_data) || !nrow(cuenta_data))
              NULL
            else if (nrow(cuenta_data) == 1L) {
              cd <- cuenta_data[1L, ]
              tags$div(class = "border rounded px-3 py-2 small d-flex align-items-center gap-2",
                icon("building-columns"),
                tags$div(
                  tags$span(class = "fw-semibold",
                            if (nzchar(cd$banco)) cd$banco else cd$cuenta),
                  if (nzchar(cd$alias))
                    tags$span(class = "badge bg-secondary ms-2 fw-normal", cd$alias),
                  tags$span(class = "text-muted ms-2", cd$cuenta)
                )
              )
            } else
              radioButtons(
                ns(paste0("ppl_cuenta_", emp)), tr("tablas.agenda.cuenta_origen"),
                choiceNames = lapply(seq_len(nrow(cuenta_data)), function(i) {
                  cd <- cuenta_data[i, ]
                  div(class = "d-flex align-items-center gap-2 py-1",
                    div(
                      div(class = "fw-semibold lh-sm",
                          if (nzchar(cd$banco)) cd$banco else cd$cuenta),
                      div(class = "text-muted small",
                          cd$cuenta,
                          if (nzchar(cd$alias))
                            tags$span(class = "badge bg-secondary ms-1 fw-normal", cd$alias),
                          if (isTRUE(cd$is_ppl_default))
                            tags$span(class = "badge bg-primary-subtle border border-primary-subtle text-primary ms-1 fw-normal",
                                      tr("tablas.agenda.predeterminado")))
                    )
                  )
                }),
                choiceValues = cuenta_data$cuenta,
                selected = {
                  def <- cuenta_data$cuenta[cuenta_data$is_ppl_default]
                  if (length(def)) def[1L] else cuenta_data$cuenta[1L]
                }
              )
          ),

          footer = tagList(
            modalButton(tr("comun.cancelar")),
            if (nrow(ok) > 0 && origen_ok)
              downloadButton(ns(paste0("dl_ppl_", emp)),
                             tr("tablas.pagos.descargar_n", n = nrow(ok)), icon = hd_icono("download"),
                             class = "btn btn-primary")
          )
        ))
      }, ignoreInit = TRUE)

      # Step 2: actual PPL download
      output[[paste0("dl_ppl_", emp)]] <- downloadHandler(
        filename = function() {
          paste0("pagos_", emp, "_",
                 format(hoy(), "%d%m%Y"), "_001.txt")
        },
        content = function(file) {
          # No file at all without the permission, as the ZIP of every company.
          if (!puede_o_avisa(shared, "can_register_payments"))
            stop(permiso_denegado_texto(tryCatch(isolate(shared$usuario()), error = function(e) NULL),
                                        "can_register_payments"), call. = FALSE)
          # The preview asked for the fresh credential; a download without it
          # (a link kept open past 12 h) writes no file.
          if (!credencial_fresca_vigente(session)) stop(tr("sesion.fresca.ppl_bloqueado"), call. = FALSE)
          s_emp   <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
          cur_sel <- moneda_sel(emp)
          s_cur   <- s_emp |> dplyr::filter(Moneda == cur_sel)
          # Every marked row gone since the preview: say so (as Confirmar
          # does) and write no payment -- the file holds only that line, and
          # nothing is logged. Checked before annotating: the currency may
          # have no rows left at all.
          if (.ph_marcas_ausentes(.ph_filas_objetivo(s_cur, t_ap, m_ap), m_ap)) {
            writeLines(paste("#", tr("tablas.agenda.marcas_ausentes")), file)
            return()
          }
          ann_all  <- .annotate_ap_cached(s_cur, emp) |> dplyr::arrange(FechaVenc)
          ann      <- .ph_filas_objetivo(ann_all, t_ap, m_ap) |> dplyr::filter(ppl_status == "ok")

          if (!nrow(ann)) {
            writeLines("# No hay proveedores con alias en catálogo", file)
            return()
          }

          # Fetched unconditionally (not just in the no-selection fallback
          # branch below) so banco_origen can always be resolved by matching
          # it against whichever cuenta_origen actually ends up selected --
          # previously only fetched when no radio selection existed, so a
          # multi-account empresa always logged banco_origen = NA.
          cuenta_data_dl <- get_cuentas_ppl_data(emp, cur_sel, shared)
          cuenta_origen <- {
            sel_cta <- input[[paste0("ppl_cuenta_", emp)]] %||% ""
            if (nzchar(sel_cta)) {
              sel_cta
            } else {
              cd <- cuenta_data_dl
              if (!is.null(cd) && nrow(cd)) {
                def <- cd$cuenta[cd$is_ppl_default]
                if (length(def)) def[1L] else cd$cuenta[1L]
              } else get_cuenta_ppl(emp, cur_sel, shared)
            }
          }
          # No origin account (CM30): only the notice, nothing logged, no
          # payment written -- as for marks gone since the preview.
          if (!length(cuenta_origen) || is.na(cuenta_origen[1]) || !nzchar(trimws(cuenta_origen[1]))) {
            writeLines(paste("#", tr("tablas.pagos.sin_cuenta_origen", empresa = emp, moneda = cur_sel)), file)
            return()
          }
          # Look up Factura (Referencia) from live SAP data to use as concepto.
          # Falls back to Documento if Factura is missing or blank.
          ref_ind <- .ph_referencias(emp, ann)   # one per row, its own invoice (T52g)

          ppl_rows <- ann |>
            dplyr::transmute(
              alias      = alias,
              clabe_dest = clabe_dest,
              banco_dest = banco_dest,
              medio_pago = ppl_medio_pago(cur_sel, banco_dest, clabe_dest),
              importe    = Importe,
              concepto   = {
                doc <- trimws(as.character(Documento))
                substr(ifelse(nzchar(ref_ind), ref_ind, doc), 1, 75)
              }
            ) |>
            .ph_ppl_con_agenda(ann)

          banco_origen <- if (!is.null(cuenta_data_dl) && nrow(cuenta_data_dl)) {
            b <- cuenta_data_dl$banco[cuenta_data_dl$cuenta == cuenta_origen]
            if (length(b)) b[1L] else NA_character_
          } else NA_character_

          # EJD3 (B): the layout's own check, BEFORE anything is logged -- a
          # file that can't be generated must not leave a payment logged with
          # no file. If it fails: only the notice, in the file and on screen,
          # nothing logged, the rows stay pending (as CM30 does above).
          v_ppl <- layout_llamar(layout_de_cuenta(cuenta_origen), "validar", ppl_rows, cuenta_origen)
          if (!isTRUE(v_ppl$valid)) {
            msg_ppl <- ppl_validacion_texto(v_ppl, ppl_rows)
            writeLines(paste("#", msg_ppl), file)
            showNotification(msg_ppl, type = "error", duration = NULL)
            return()
          }

          # Logged BEFORE the PPL bytes are written to `file` -- Mouse's
          # explicit requirement that the log exist even before the document
          # reaches the user's computer. Shiny only streams a downloadHandler's
          # `file` to the browser after content() fully returns, so this
          # ordering also means a crash/error during generate_ppl()/write_ppl()
          # below can never produce a downloaded file with no matching log
          # entry -- the log always exists first.
          fname_ind <- paste0("pagos_", emp, "_", format(hoy(), "%d%m%Y"), "_001.txt")
          .log_pago_generado(
            shared, emp, cur_sel, cuenta_origen, ppl_rows,
            fname = fname_ind,
            source_type = "individual", banco_origen = banco_origen
          )
          .ph_log_bancos_como_antes(shared, emp, cur_sel, ppl_rows, fname_ind)
          # T94: the file's currency and, for SPID, the classification chosen
          # in the preview -- checked against the guide's codes, never used raw.
          # T84 B2: through the layouts' registry (R/pagos_layouts.R).
          lay   <- layout_de_cuenta(cuenta_origen)
          lines <- layout_llamar(lay, "generar", ppl_rows, cuenta_origen, hoy(), 1L, moneda = cur_sel,
                                 clasificacion = ppl_clasificacion(input[[paste0("ppl_clasif_", emp)]]))
          layout_llamar(lay, "escribir", lines, file)
          avisos_actividad(shared$effective_client_id(), "generar_archivo_pago", shared$current_user(), list(cuerpo = paste0(emp, " · ", nrow(ppl_rows), " pago(s) · ", cur_sel)))
          removeModal()
        }
      )

      # ── Remove AP ──────────────────────────────────────────────────────────
      observeEvent(input[[paste0("remove_ap_", emp)]], {
        s_emp <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur   <- moneda_sel(emp)
        s_cur <- s_emp |> dplyr::filter(Moneda == cur)
        sel   <- intersect(t_ap$seleccion(), s_cur$id)
        m_ap$propias(sel)
        if (!length(sel)) {
          showNotification(
            tr("tablas.agenda.aviso.selecciona_pago_quitar"),
            type = "warning", duration = 3)
          return()
        }
        rows  <- s_cur |> dplyr::arrange(FechaVenc) |> dplyr::filter(id %in% sel)
        if (!nrow(rows)) return()
        # Users may remove anything from Agenda regardless of source --
        # ERP-confirmed rows included. Agenda never holds the real data, so
        # removing a reference from it can never destroy anything; the only
        # real guardrail (no in-app action may remove an ERP row from
        # Calendario itself) lives elsewhere and is untouched by this.
        # Still read fresh from S3 before writing the whole table back --
        # removal is by id, so a stale base only risks silently dropping
        # another session's concurrent stage/unstage, never a wrong removal.
        # The copy this removal starts from is also the save's `base`: only
        # these ids leave S3's agenda, whatever another session staged (CM09).
        ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                                client_id = shared$effective_client_id()),
                            error = function(e) NULL) %||% shared$pagar_hoy_db()
        ph <- unstage_pagar_hoy(ph_base, rows |> dplyr::select(id), keys = "id")
        shared$pagar_hoy_db(ph)
        # found 2026-08-05: same bare-call bug as the confirm handlers (see
        # save_pagar_hoy_with_retry()'s own header comment in
        # R/persistence.R for the full incident) -- this one is actually
        # higher-stakes than a plain unstage: a failed save here must ALSO
        # stop before the provision-revert block below runs, or a provision
        # would get reverted to "provisional" (editable again) while its
        # linked pagar_hoy row is still sitting in S3, unremoved -- the
        # opposite of a safe no-op, a genuinely inconsistent state.
        remove_result <- save_pagar_hoy_with_retry(ph, shared$current_user(),
                                                    client_id = shared$effective_client_id(),
                                                    base = ph_base)
        if (!isTRUE(remove_result$ok)) {
          showNotification(
            tr("tablas.agenda.aviso.no_quitado", n = as.character(remove_result$attempts)),
            type = "error", duration = 15
          )
          tryCatch(log_action(
            user = shared$current_user(), module = "pagar_hoy",
            action = "quitar_pagos_incompleto",
            description = sprintf(
              "Intento de quitar %d pago(s) de %s no se pudo guardar tras %d intento(s): %s",
              nrow(rows), emp, remove_result$attempts,
              if (!is.null(remove_result$error)) conditionMessage(remove_result$error) else "error desconocido"),
            target_id = emp,
            metadata  = list(empresa = emp, n = nrow(rows), ids = rows$id),
            client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
            viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
          ), error = function(e) NULL)
          return()
        }

        # found 2026-08-05: this whole block already individually tryCatch()es
        # each of its OWN save_*() calls, but the surrounding control flow
        # (index lookups) was not itself guarded -- wrapping it means an
        # unexpected failure here can't also suppress the "quitar_pagos"
        # success log below for an unstage that, by this point, has already
        # durably succeeded.
        secondary_err_rmap <- tryCatch({
        # Revert any pasivos provisions linked to the removed rows
        prov_ids <- rows$provision_id[!is.na(rows$provision_id) &
                                        nzchar(rows$provision_id %||% "")]
        if (length(prov_ids)) {
          provs <- tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL)
          if (!is.null(provs) && nrow(provs)) {
            idx_p <- which(provs$id %in% prov_ids)
            if (length(idx_p)) {
              manual_ids <- provs$manual_inv_id[idx_p]
              manual_ids <- manual_ids[!is.na(manual_ids) & nzchar(manual_ids %||% "")]
              tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
              # found 2026-09-05: this used to mutate provs$estado/
              # manual_inv_id/pagar_hoy_id in-memory and save the whole
              # table in one shot with no audit call at all -- a user
              # could un-convert a provision just by "Quitar"-ing its
              # staged item here, leaving the same end state as the
              # explicit "↩ Deshacer conversión" button (R/pasivos_module.R)
              # but zero trace of who did it or when. Routed through the
              # same pasivos_provision_revive() the explicit button already
              # uses (R/pasivos_engine.R), which logs provision.revived --
              # one S3 round trip per provision instead of one for the
              # whole batch, but this list is a handful of rows at most and
              # correctness/auditability wins over that.
              # T74: a failed revive used to vanish (error = NULL); with no
              # offline queue on Connect Cloud the user must see it.
              revive_fallo <- FALSE
              for (pid in unique(provs$id[idx_p])) {
                tryCatch(
                  pasivos_provision_revive(pid, user = shared$current_user(),
                                            client_id = shared$effective_client_id()),
                  error = function(e) revive_fallo <<- TRUE
                )
              }
              if (revive_fallo)
                showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)
              provs_fresh <- tryCatch(
                load_pasivos_provisions(client_id = shared$effective_client_id()),
                error = function(e) NULL)
              if (!is.null(provs_fresh)) shared$pasivos_provisions_db(provs_fresh)
              if (length(manual_ids)) {
                # Read fresh from S3, not just this session's in-memory copy
                # -- this removes rows, so a stale read can silently
                # resurrect a row another session already removed (found
                # 2026-07-24, a real incident).
                mi <- tryCatch(load_manual(client_id = shared$effective_client_id()),
                              error = function(e) NULL) %||% tryCatch(shared$manual_inv(), error = function(e) NULL)
                if (!is.null(mi) && nrow(mi)) {
                  mi_base <- mi
                  mi <- mi[!mi$id %in% manual_ids, , drop = FALSE]
                  shared$manual_inv(mi)
                  # Rule 8: this failure used to vanish (error = NULL).
                  tryCatch(save_manual(mi, client_id = shared$effective_client_id(), base = mi_base, quita = manual_ids),
                           error = function(e) {
                             showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)
                             tryCatch(log_action(
                               shared$current_user(), "pagar_hoy", "quitar_agenda_manual_fallo_guardado",
                               conditionMessage(e), target_id = paste(manual_ids, collapse = ","),
                               client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
                               viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
                               error = function(e2) NULL)
                           })
                }
              }
            }
          }
        }
        }, error = function(e) e)
        if (inherits(secondary_err_rmap, "error")) {
          showNotification(
            tr("tablas.agenda.aviso.quitado_provision_error", error = conditionMessage(secondary_err_rmap)),
            type = "warning", duration = 10
          )
        }

        showNotification(tr("tablas.agenda.aviso.pagos_quitados", n = as.character(nrow(rows))), type = "message", duration = 2)
        log_action(shared$current_user(), "pagar_hoy", "quitar_pagos",
                   sprintf("%d pago(s) quitado(s) de %s", nrow(rows), emp),
                   target_id = emp,
                   metadata = list(empresa = emp, n = nrow(rows), ids = rows$id,
                                   secondary_error = if (inherits(secondary_err_rmap, "error"))
                                     conditionMessage(secondary_err_rmap) else NA_character_),
                   client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                   viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
      }, ignoreInit = TRUE)

      # ── Remove AR ──────────────────────────────────────────────────────────
      observeEvent(input[[paste0("remove_ar_", emp)]], {
        s_emp <- staged() |> dplyr::filter(Empresa == emp, ledger == "AR")
        cur   <- moneda_sel(emp)
        s_cur <- s_emp |> dplyr::filter(Moneda == cur)
        sel   <- intersect(t_ar$seleccion(), s_cur$id)
        m_ar$propias(sel)
        if (!length(sel)) {
          showNotification(
            tr("tablas.agenda.aviso.selecciona_cobro_quitar"),
            type = "warning", duration = 3)
          return()
        }
        rows  <- s_cur |> dplyr::arrange(FechaVenc) |> dplyr::filter(id %in% sel)
        if (!nrow(rows)) return()
        # Users may remove anything from Agenda regardless of source --
        # ERP-confirmed rows included. Agenda never holds the real data, so
        # removing a reference from it can never destroy anything; the only
        # real guardrail (no in-app action may remove an ERP row from
        # Calendario itself) lives elsewhere and is untouched by this.
        # Still read fresh from S3 before writing the whole table back --
        # removal is by id, so a stale base only risks silently dropping
        # another session's concurrent stage/unstage, never a wrong removal.
        # The copy this removal starts from is also the save's `base`: only
        # these ids leave S3's agenda, whatever another session staged (CM09).
        ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                                client_id = shared$effective_client_id()),
                            error = function(e) NULL) %||% shared$pagar_hoy_db()
        ph <- unstage_pagar_hoy(ph_base, rows |> dplyr::select(id), keys = "id")
        shared$pagar_hoy_db(ph)
        # found 2026-08-05: same bare-call bug as "Remove AP" above (see its
        # comment for the full incident) -- no linked-provision revert here
        # (provisions are AP-only), so this fix is simpler: guard the save,
        # and on failure stop before the success notification/log.
        remove_result <- save_pagar_hoy_with_retry(ph, shared$current_user(),
                                                    client_id = shared$effective_client_id(),
                                                    base = ph_base)
        if (!isTRUE(remove_result$ok)) {
          showNotification(
            tr("tablas.agenda.aviso.no_quitado", n = as.character(remove_result$attempts)),
            type = "error", duration = 15
          )
          tryCatch(log_action(
            user = shared$current_user(), module = "pagar_hoy",
            action = "quitar_cobros_incompleto",
            description = sprintf(
              "Intento de quitar %d cobro(s) de %s no se pudo guardar tras %d intento(s): %s",
              nrow(rows), emp, remove_result$attempts,
              if (!is.null(remove_result$error)) conditionMessage(remove_result$error) else "error desconocido"),
            target_id = emp,
            metadata  = list(empresa = emp, n = nrow(rows), ids = rows$id),
            client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
            viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
          ), error = function(e) NULL)
          return()
        }
        showNotification(tr("tablas.agenda.aviso.cobros_quitados", n = as.character(nrow(rows))), type = "message", duration = 2)
        log_action(shared$current_user(), "pagar_hoy", "quitar_cobros",
                   sprintf("%d cobro(s) quitado(s) de %s", nrow(rows), emp),
                   target_id = emp,
                   metadata = list(empresa = emp, n = nrow(rows), ids = rows$id),
                   client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                   viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
      }, ignoreInit = TRUE)

      # ── Confirm AP ──────────────────────────────────────────────────────────
      # Helper: build bank account choices from shared$ctas_cuentas (Settings →
      # Cuentas de Empresa), filtered to matching empresa + moneda.
      # Falls back gracefully if not loaded.
      .bancos_cuenta_choices_for <- function(emp_name, moneda) {
        cts_raw <- tryCatch(
          if (!is.null(shared$ctas_cuentas)) shared$ctas_cuentas()
          else load_ctas_cuentas(client_id = shared$effective_client_id()),
          error = function(e) NULL
        )
        if (is.null(cts_raw) || !nrow(cts_raw)) return(stats::setNames("", tr("tablas.agenda.sin_cuenta_registrada")))
        ini      <- names(shared$company_map())[unname(shared$company_map()) == emp_name]
        emp_keys <- unique(c(emp_name, ini))
        act <- dplyr::filter(cts_raw, activa == TRUE,
                             Empresa %in% emp_keys,
                             toupper(Moneda) == toupper(moneda))

        # Fallback: also include accounts whose alias starts with the empresa
        # initials — catches entries registered with a mismatched Empresa field
        # (e.g. NGFONDOAH stored as Empresa="" when COMPANY_MAP says "NG").
        if (length(ini) > 0) {
          ini_up <- toupper(ini[[1]])
          extra  <- dplyr::filter(cts_raw,
                                  activa == TRUE,
                                  toupper(Moneda) == toupper(moneda),
                                  !id %in% act$id,
                                  startsWith(toupper(trimws(alias)), ini_up))
          if (nrow(extra)) act <- dplyr::bind_rows(act, extra)
        }

        if (!nrow(act)) return(stats::setNames("", tr("tablas.agenda.sin_cuenta_registrada")))
        # Resolve bank names for readable labels
        bnk     <- tryCatch(load_ctas_bancos(client_id = shared$effective_client_id()), error = function(e) .schema_ctas_bancos())
        bnk_map <- setNames(bnk$nombre, bnk$id)
        setNames(act$id,
                 paste0(act$alias, " \u2014 ",
                        dplyr::coalesce(bnk_map[act$banco_id], tr("tablas.agenda.banco"))))
      }

      # The rows a Confirmar acts on, for the four confirm handlers (the modal
      # and the confirmation itself, Pagos and Cobros), by id from the table:
      # the marked ones; nothing marked -> what the search leaves; nothing
      # searched -> the whole currency (Luis, T01 and 2026-11-01). See
      # .ph_filas_objetivo. s_sorted: the currency's pending rows by FechaVenc.
      # propias = TRUE (the confirmation itself): these rows are about to
      # leave the table because of this session, not another one.
      .ph_filas_confirmar <- function(s_sorted, libro, propias = FALSE) {
        ap   <- identical(libro, "AP")
        rows <- .ph_filas_objetivo(s_sorted, if (ap) t_ap else t_ar, if (ap) m_ap else m_ar)
        if (propias) (if (ap) m_ap else m_ar)$propias(rows$id)
        rows
      }

      observeEvent(input[[paste0("confirm_ap_", emp)]], {
        if (!puede_o_avisa(shared, "can_confirm_payments")) return()
        if (!credencial_fresca(session, "confirmar_pagos", paste0("confirm_ap_", emp))) return()   # 12 h: fingerprint again (R/sesion_pase.R)
        s_emp <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur   <- moneda_sel(emp)
        s_cur <- s_emp |> dplyr::filter(Moneda == cur)
        s_sorted <- s_cur |> dplyr::arrange(FechaVenc)
        rows     <- .ph_filas_confirmar(s_sorted, "AP")
        if (.ph_marcas_ausentes(rows, m_ap)) return()
        if (!nrow(rows)) { showNotification(tr("tablas.agenda.aviso.selecciona_facturas"), type = "warning"); return() }

        cuenta_choices <- .bancos_cuenta_choices_for(emp, cur)

        no_cta_ap <- all(unname(cuenta_choices) == "")
        showModal(modalDialog(
          title = tr("tablas.agenda.confirmar_pagos_titulo", empresa = emp), size = "m", easyClose = TRUE,
          # T104: every confirmation carries its origin account -- without one
          # in this currency there is nothing to confirm with (the server
          # refuses it too, .ph_cuenta_confirmacion()).
          footer = tagList(modalButton(tr("comun.cancelar")), if (!no_cta_ap)
            tags$button(`data-hd-espera` = "auto",
              type    = "button",
              class   = "btn btn-success",
              onclick = sprintf(
                "Shiny.setInputValue('%s', {nonce: Math.random()}, {priority:'event'})",
                ns(paste0("do_confirm_ap_", emp))
              ),
              tr("tablas.agenda.boton_confirmar_pagos", n = as.character(nrow(rows)))
            )),
          .ph_marcas_parcial(rows),
          div(class = "mb-2 p-2 bg-light rounded border-start border-3 border-success",
            tags$span(class = "fw-semibold", emp),
            tags$span(class = "badge bg-secondary ms-2", cur)
          ),
          p(tr("tablas.agenda.n_facturas", n = as.character(nrow(rows)),
                   monto = monto_moneda(sum(rows$Importe, na.rm = TRUE), cur))),
          div(class = "row g-2 mb-2",
            div(class = "col-md-7",
              tags$label(tr("tablas.agenda.cuenta_bancaria"), class = "form-label small"),
              selectInput(ns(paste0("conf_cuenta_ap_", emp)), NULL,
                          choices = cuenta_choices, width = "100%", selectize = FALSE),
              if (no_cta_ap) tags$small(class = "text-danger d-block mt-1",
                tr("tablas.agenda.confirmar.sin_cuenta", empresa = emp, moneda = cur)) else NULL
            ),
            div(class = "col-md-5",
              tags$label(tr("tablas.agenda.fecha_pago"), class = "form-label small"),
              dateInput(ns(paste0("conf_fecha_ap_", emp)), NULL,
                        value = hoy(), format = "dd/mm/yyyy",
                        language = "es", width = "100%")
            )
          ),
          tags$ul(lapply(seq_len(min(nrow(rows), 8)), function(i)
            tags$li(paste0("[", rows$Empresa[i], "] ", rows$Parte[i],
                           " \u2014 ", monto_moneda(rows$Importe[i], cur)))))
        ))
      }, ignoreInit = TRUE)

      observeEvent(input[[paste0("do_confirm_ap_", emp)]], {
        if (!puede_o_avisa(shared, "can_confirm_payments")) return()
        if (!credencial_fresca(session, "confirmar_pagos", paste0("do_confirm_ap_", emp))) return()
        s_emp    <- staged() |> dplyr::filter(Empresa == emp, ledger == "AP")
        cur      <- moneda_sel(emp)
        s_cur    <- s_emp |> dplyr::filter(Moneda == cur)
        s_sorted <- s_cur |> dplyr::arrange(FechaVenc)
        rows <- .ph_filas_confirmar(s_sorted, "AP", propias = TRUE)
        if (.ph_marcas_ausentes(rows, m_ap)) return()
        if (!nrow(rows)) return()
        cuenta_sel_raw <- input[[paste0("conf_cuenta_ap_", emp)]]
        cuenta_sel <- if (!is.null(cuenta_sel_raw) && nzchar(trimws(as.character(cuenta_sel_raw)))) cuenta_sel_raw else NA_character_
        # T104: the account must be one of THIS company's, in this currency
        # (the modal's list); .ph_confirmar_ap() checks the catalog again.
        if (is.na(cuenta_sel) || !cuenta_sel %in% setdiff(unname(.bancos_cuenta_choices_for(emp, cur)), "")) {
          showNotification(tr("tablas.agenda.confirmar.sin_cuenta_servidor"), type = "error", duration = 10)
          return()
        }
        fecha_pago <- tryCatch(as.Date(input[[paste0("conf_fecha_ap_", emp)]]),
                               error = function(e) hoy())

        .ph_confirmar_ap(shared, emp, cur, rows, cuenta_sel, fecha_pago, NULL,
                         .ph_fallido = .ph_fallido, .link_counter = .link_counter)
      }, ignoreInit = TRUE)

      # ── Confirm AR ─────────────────────────────────────────────────────────
      observeEvent(input[[paste0("confirm_ar_", emp)]], {
        if (!puede_o_avisa(shared, "can_confirm_payments")) return()
        if (!credencial_fresca(session, "confirmar_cobros", paste0("confirm_ar_", emp))) return()
        s_emp    <- staged() |> dplyr::filter(Empresa == emp, ledger == "AR")
        cur      <- moneda_sel(emp)
        s_cur    <- s_emp |> dplyr::filter(Moneda == cur)
        s_sorted <- s_cur |> dplyr::arrange(FechaVenc)
        rows  <- .ph_filas_confirmar(s_sorted, "AR")
        if (.ph_marcas_ausentes(rows, m_ar)) return()
        if (!nrow(rows)) { showNotification(tr("tablas.agenda.aviso.selecciona_facturas"), type = "warning"); return() }

        cuenta_choices <- .bancos_cuenta_choices_for(emp, cur)

        no_cta_ar <- all(unname(cuenta_choices) == "")
        showModal(modalDialog(
          title = tr("tablas.agenda.confirmar_cobros_titulo", empresa = emp), size = "m", easyClose = TRUE,
          footer = tagList(modalButton(tr("comun.cancelar")),
            tags$button(`data-hd-espera` = "auto",
              type    = "button",
              class   = "btn btn-primary",
              onclick = sprintf(
                "Shiny.setInputValue('%s', {nonce: Math.random()}, {priority:'event'})",
                ns(paste0("do_confirm_ar_", emp))
              ),
              tr("tablas.agenda.boton_confirmar_cobros", n = as.character(nrow(rows)))
            )),
          .ph_marcas_parcial(rows),
          div(class = "mb-2 p-2 bg-light rounded border-start border-3 border-primary",
            tags$span(class = "fw-semibold", emp),
            tags$span(class = "badge bg-secondary ms-2", cur)
          ),
          p(tr("tablas.agenda.n_facturas", n = as.character(nrow(rows)),
                   monto = monto_moneda(sum(rows$Importe, na.rm = TRUE), cur))),
          div(class = "row g-2 mb-2",
            div(class = "col-md-7",
              tags$label(tr("tablas.agenda.cuenta_bancaria"), class = "form-label small"),
              selectInput(ns(paste0("conf_cuenta_ar_", emp)), NULL,
                          choices = cuenta_choices, width = "100%", selectize = FALSE),
              if (no_cta_ar) tags$small(class = "text-warning d-block mt-1",
                tr("tablas.agenda.sin_cuentas_cobro", moneda = cur, empresa = emp)) else NULL
            ),
            div(class = "col-md-5",
              tags$label(tr("tablas.agenda.fecha_cobro"), class = "form-label small"),
              dateInput(ns(paste0("conf_fecha_ar_", emp)), NULL,
                        value = hoy(), format = "dd/mm/yyyy",
                        language = "es", width = "100%")
            )
          ),
          tags$ul(lapply(seq_len(min(nrow(rows), 8)), function(i)
            tags$li(paste0("[", rows$Empresa[i], "] ", rows$Parte[i],
                           " \u2014 ", monto_moneda(rows$Importe[i], cur)))))
        ))
      }, ignoreInit = TRUE)

      observeEvent(input[[paste0("do_confirm_ar_", emp)]], {
        if (!puede_o_avisa(shared, "can_confirm_payments")) return()
        if (!credencial_fresca(session, "confirmar_cobros", paste0("do_confirm_ar_", emp))) return()
        # T72-F: every write of this action leaves a staff-only "/parte" trace once
        # it worked; the client's one row stays the log_action below (and its
        # _incompleto), word for word.
        abono_error <- NULL   # T72-F (a): the abono's save error, if it failed
        .parte_ar <- evento_parte_de("confirmar_cobro", "pagar_hoy", shared$current_user(),
                                    tryCatch(shared$home_client_id(), error = function(e) NULL))
        s_emp    <- staged() |> dplyr::filter(Empresa == emp, ledger == "AR")
        cur      <- moneda_sel(emp)
        s_cur    <- s_emp |> dplyr::filter(Moneda == cur)
        s_sorted <- s_cur |> dplyr::arrange(FechaVenc)
        rows <- .ph_filas_confirmar(s_sorted, "AR", propias = TRUE)
        if (.ph_marcas_ausentes(rows, m_ar)) return()
        if (!nrow(rows)) return()
        cuenta_sel_raw <- input[[paste0("conf_cuenta_ar_", emp)]]
        cuenta_sel <- if (!is.null(cuenta_sel_raw) && nzchar(trimws(as.character(cuenta_sel_raw)))) cuenta_sel_raw else NA_character_
        fecha_cobro<- tryCatch(as.Date(input[[paste0("conf_fecha_ar_", emp)]]),
                               error = function(e) hoy())

        # Split: abono rows go to abonos_db; invoice rows go through normal path
        abono_rows   <- rows |> dplyr::filter(!is.na(tipo_item) & tipo_item == "abono")
        factura_rows <- rows |> dplyr::filter(is.na(tipo_item)  | tipo_item != "abono")

        # Confirming ALWAYS fully removes the item from Agenda, for every
        # source -- ERP rows are never left behind with status=="confirmed".
        # Calendario's crossout for ERP rows comes entirely from
        # bancos_confirmados matching, never from anything lingering here;
        # removing an item from Agenda is always safe regardless of source,
        # since Agenda never holds the real data (Mouse, 2026-07-23).
        # sap_fact_ids/man_fact_ids are still split below, for the
        # manual_inv-archiving decision, not for what happens here.
        # The Agenda as S3 holds it now, read strictly BEFORE any write
        # (CM33): if it cannot be read, nothing is confirmed anywhere --
        # neither bancos_confirmados nor the Agenda nor the log -- so the
        # invoice is never closed with its Agenda row left behind, nor the
        # other way round. This copy is also the save's `base`: only these
        # ids leave S3's Agenda, whatever another session staged or removed
        # in the meantime (as Quitar does, CM09).
        ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                                client_id = shared$effective_client_id()),
                            error = function(e) { message("[pagar_hoy] confirm AR, Agenda read: ", conditionMessage(e)); NULL })
        if (is.null(ph_base)) {
          showNotification(tr("comun.reintentar"), type = "error", duration = 8)
          return()
        }

        # Write invoice rows to bancos_confirmados BEFORE unstaging from pagar_hoy.
        # save_pagar_hoy() bumps the cross-session sync version which triggers the poll
        # observer to reload bancos_confirmados from S3. Writing to S3 first ensures
        # the poll reads the updated state rather than the pre-confirmation snapshot.
        if (nrow(factura_rows) && !is.null(shared$bancos_confirmados)) {
          nuevas <- dplyr::bind_rows(lapply(seq_len(nrow(factura_rows)), function(i) tibble::tibble(
              confirmacion_id = uuid::UUIDgenerate(),
              agenda_item_id  = as.character(factura_rows$id[i]),
              empresa         = as.character(emp),
              parte           = as.character(factura_rows$Parte[i]),
              documento       = as.character(factura_rows$Documento[i]),
              codigo          = as.character(factura_rows$Codigo[i] %||% NA_character_),
              importe         = factura_rows$Importe[i],
              moneda          = as.character(cur),
              cuenta_id       = as.character(cuenta_sel %||% NA_character_),
              fecha           = as.Date(fecha_cobro),
              tipo            = "cobro",
              mov_id          = NA_character_,
              confirmado_at   = Sys.time(),
              confirmado_por  = autor_registrable(shared$current_user()),   # CM35
              eliminado       = FALSE,
              fecha_factura   = as.Date(factura_rows$fecha_factura[i] %||% NA),
              parcialidad     = as.Date(factura_rows$parcialidad[i] %||% NA)   # its installment only
            )))
          # Same as the AP confirm: appended to S3's current table; on a
          # failed read nothing is confirmed and the items stay in Agenda.
          conf_db <- tryCatch(
            modificar_bancos_confirmados(shared$effective_client_id(), function(c) dplyr::bind_rows(c, nuevas), evento = .parte_ar),
            error = function(e) { message("[pagar_hoy] confirm AR: ", conditionMessage(e)); NULL })
          if (is.null(conf_db)) {
            showNotification(tr("comun.reintentar"), type = "error", duration = 8)
            return()
          }
          shared$bancos_confirmados(conf_db)
          bump_sync_version("bancos_confirmados_db", client_id = shared$effective_client_id())
        }

        # Removal by id from the Agenda read above (ph_base), rebased on S3.
        ph <- ph_base
        sap_fact_ids <- factura_rows$id[is_erp_sourced(factura_rows$source)]
        man_fact_ids <- factura_rows$id[!is_erp_sourced(factura_rows$source)]
        rm_ids <- c(factura_rows$id, abono_rows$id)
        if (length(rm_ids)) {
          ph <- unstage_pagar_hoy(ph, tibble::tibble(id = rm_ids), keys = "id")
        }
        shared$pagar_hoy_db(ph)
        # found 2026-08-05: same bare-call bug as the AP handler above (see
        # its comment for the full incident) -- fixed identically here.
        save_result <- save_pagar_hoy_with_retry(ph, shared$current_user(),
                                                  client_id = shared$effective_client_id(),
                                                  base = ph_base, evento = .parte_ar)
        if (!isTRUE(save_result$ok)) {
          showNotification(
            tr("tablas.agenda.aviso.confirmada_agenda_no", n = as.character(save_result$attempts)),
            type = "error", duration = 15
          )
          tryCatch(log_action(
            user = shared$current_user(), module = "pagar_hoy",
            action = "confirmar_cobro_incompleto",
            description = sprintf(
              "Confirmación de %s registrada en bancos_confirmados, pero Agenda no se pudo actualizar tras %d intento(s): %s",
              emp, save_result$attempts,
              if (!is.null(save_result$error)) conditionMessage(save_result$error) else "error desconocido"),
            target_id = emp,
            metadata  = list(empresa = emp, ids = rm_ids,
                             moneda = as.character(cur %||% NA_character_),
                             cuenta_id = as.character(cuenta_sel %||% NA_character_),
                             fecha_cobro = as.character(fecha_cobro %||% NA_character_),
                             cobros = .pago_audit_detalle(factura_rows, cur, cuenta_sel, fecha_cobro)),
            client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
            viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
          ), error = function(e) NULL)
          return()
        }

        # found 2026-08-05: same outer-guard fix as the AP handler above (see
        # its comment for the full incident) -- fixed identically here.
        secondary_err_ar <- tryCatch({

        # Activate abonos: write to abonos_db so calendar balance deduction takes effect
        if (nrow(abono_rows) && !is.null(shared$abonos_db)) {
          ab_new <- tibble::tibble(
            id          = purrr::map_chr(seq_len(nrow(abono_rows)), ~uuid::UUIDgenerate()),
            ledger      = abono_rows$ledger,
            Empresa     = abono_rows$Empresa,
            Moneda      = abono_rows$Moneda,
            Documento   = abono_rows$Documento,
            Parte       = abono_rows$Parte,
            importe     = abono_rows$Importe,
            fecha_abono = as.Date(fecha_cobro),
            notas       = "",
            created_by  = shared$current_user(),
            created_at  = Sys.time(),
            status      = "active",
            fecha_factura = as.Date(abono_rows$fecha_factura %||% rep(as.Date(NA), nrow(abono_rows))),   # abonos etapa 1
            saldo_erp_ref = .ph_abono_saldo_ref(shared, abono_rows, "AR")
          )
          # Added on S3's whole current table (CM19); the session's copy
          # changes only once it is saved.
          tryCatch({
            shared$abonos_db(modificar_abonos(function(ab) upsert_abono(ab, ab_new),
                                              client_id = shared$effective_client_id(), evento = .parte_ar))
            bump_sync_version("abonos_db", client_id = shared$effective_client_id())
          }, error = function(e) {
            abono_error <<- conditionMessage(e)
            showNotification(tr("tablas.agenda.aviso.error_abono", error = e$message), type = "warning")
          })
        }

        # Plain manual entries (no provision_id): archive instead of
        # hard-delete, so undo can restore the real row losslessly (Stage 3's
        # mechanism) instead of faking a stand-in in Agenda. Provision-
        # derived rows keep today's hard-delete behavior for now -- Stage 5
        # extends the same archiving treatment to them, alongside the
        # separate undo_conf/pasivos_observers.R collision fix.
        if (!is.null(shared$manual_inv) && nrow(factura_rows)) {
          # Read fresh from S3 rather than trusting this session's possibly
          # stale in-memory copy -- this handler archives-and-removes rows,
          # so a stale read here can silently resurrect a row another
          # session already archived, or drop one it just added (found
          # 2026-07-24, a real incident). Single fetch, threaded through
          # both the plain-manual block below and the provision-derived
          # block further down -- do not re-fetch a second time there, or
          # this block's own archive-removal would be silently discarded.
          mi <- tryCatch(load_manual(client_id = shared$effective_client_id()),
                         error = function(e) NULL) %||% shared$manual_inv()
          mi_base <- mi   # before any archive below changes it: the saves' rebase base (CM09)
          archived_mi_ids <- character(0)   # T85: the provisions' save names these too (if the first save failed)
          if (!is.null(mi) && nrow(mi) && "id" %in% names(mi)) {
            plain_manual <- factura_rows[
              !is_erp_sourced(factura_rows$source) & is.na(factura_rows$provision_id),
            , drop = FALSE]

            if (nrow(plain_manual)) {
              .biz_key <- function(df) paste(
                toupper(trimws(df[["Empresa"]])), toupper(trimws(df[["Moneda"]])),
                toupper(trimws(df[["Documento"]])),
                sprintf("%.2f", round(as.numeric(df[["Importe"]]), 2)))

              pap      <- shared$papelera_rv() %||% load_papelera(client_id = shared$effective_client_id())
              enlaces  <- list()   # agenda item -> papelera event, applied on S3 below
              archived_mi_ids <- character(0)

              for (i in seq_len(nrow(plain_manual))) {
                fr     <- plain_manual[i, , drop = FALSE]
                mi_idx <- which(mi[["id"]] == fr[["id"]])
                if (!length(mi_idx)) {
                  # Rows staged via Calendar's "Stage all"/"Stage selection"
                  # or Search's stage_all/stage_selected always mint a FRESH
                  # pagar_hoy id, decoupled from manual_inv's own id (unlike
                  # the direct manual-entry "send to agenda" path, which
                  # deliberately shares the id) -- id-match alone silently
                  # misses these, a latent gap found while building this
                  # stage. Fall back to the business key.
                  mi_idx <- which(.biz_key(mi) == .biz_key(fr) & !mi[["id"]] %in% archived_mi_ids)
                }
                if (!length(mi_idx)) next
                mi_idx     <- mi_idx[1]
                to_archive <- mi[mi_idx, , drop = FALSE]
                pap <- add_to_papelera(pap, to_archive, ledger = "AR",
                                       deleted_by = shared$current_user(), disposition = "confirmed")
                event_id <- pap[["event_id"]][nrow(pap)]
                archived_mi_ids <- c(archived_mi_ids, mi[["id"]][mi_idx])

                enlaces[[length(enlaces) + 1L]] <- list(ids = fr[["id"]], event = event_id)
              }

              if (length(archived_mi_ids)) {
                shared$papelera_rv(pap)
                tryCatch(save_papelera(pap, client_id = shared$effective_client_id(), evento = .parte_ar),
                         error = function(e) {
                           showNotification(tr("tablas.agenda.aviso.error_archivar_manual", error = e$message), type = "warning")
                           tryCatch(log_action(
                             shared$current_user(), "pagar_hoy", "archivar_manual_fallo_guardado",
                             conditionMessage(e),
                             client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
                             viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
                             error = function(e2) NULL)
                         })
                conf_now <- tryCatch(enlazar_archivo_confirmaciones(shared$effective_client_id(), enlaces, evento = .parte_ar),
                                     error = function(e) .ph_fallido("enlazar_archivo", "confirmar_cobro", emp, e))
                if (!is.null(conf_now)) shared$bancos_confirmados(conf_now)
                mi <- mi[!mi[["id"]] %in% archived_mi_ids, , drop = FALSE]
                shared$manual_inv(mi)
                tryCatch(save_manual(mi, client_id = shared$effective_client_id(), base = mi_base, evento = .parte_ar, quita = archived_mi_ids),
                         error = function(e) .ph_fallido("guardar_manual", "confirmar_cobro", emp, e,
                                                         tr("tablas.agenda.aviso.error_eliminar_manual", error = e$message)))
              }
            }

            # Provision-derived rows: also archive (Stage 5), not hard-delete
            # -- per Mouse's explicit rule, confirmation-history covers
            # EVERYTHING that gets confirmed, no special-casing by origin.
            # Recovering these works differently though (see undo_conf):
            # this archived copy is what undo_conf() restores (Bancos), and
            # then the provision goes back to "converted"
            # (pasivos_provision_item_reversed); deleting the confirmation
            # instead revives it to "provisional".
            prov_ids_to_remove <- factura_rows$provision_id[!is.na(factura_rows$provision_id)]
            if (length(prov_ids_to_remove) && "provision_id" %in% names(mi)) {
              manual_ids <- mi[["id"]][!is.na(mi[["provision_id"]]) & mi[["provision_id"]] %in% prov_ids_to_remove]
              if (length(manual_ids)) {
                pap      <- shared$papelera_rv() %||% load_papelera(client_id = shared$effective_client_id())
                enlaces  <- list()   # agenda item -> papelera event, applied on S3 below
                for (mid in manual_ids) {
                  to_archive <- mi[mi[["id"]] == mid, , drop = FALSE]
                  pid   <- to_archive[["provision_id"]][1]
                  fr_id <- factura_rows[["id"]][!is.na(factura_rows[["provision_id"]]) &
                                                factura_rows[["provision_id"]] == pid]
                  pap <- add_to_papelera(pap, to_archive, ledger = "AR",
                                         deleted_by = shared$current_user(), disposition = "confirmed")
                  event_id <- pap[["event_id"]][nrow(pap)]
                  if (length(fr_id)) {
                    enlaces[[length(enlaces) + 1L]] <- list(ids = fr_id, event = event_id)
                  }
                }
                shared$papelera_rv(pap)
                tryCatch(save_papelera(pap, client_id = shared$effective_client_id(), evento = .parte_ar),
                         error = function(e) {
                           showNotification(tr("tablas.agenda.aviso.error_archivar_manual", error = e$message), type = "warning")
                           tryCatch(log_action(
                             shared$current_user(), "pagar_hoy", "archivar_manual_fallo_guardado",
                             conditionMessage(e),
                             client_id             = tryCatch(shared$effective_client_id(), error = function(e2) NULL),
                             viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e2) NULL)),
                             error = function(e2) NULL)
                         })
                conf_now <- tryCatch(enlazar_archivo_confirmaciones(shared$effective_client_id(), enlaces, evento = .parte_ar),
                                     error = function(e) .ph_fallido("enlazar_archivo", "confirmar_cobro", emp, e))
                if (!is.null(conf_now)) shared$bancos_confirmados(conf_now)

                mi_updated <- mi[!mi[["id"]] %in% manual_ids, , drop = FALSE]
                shared$manual_inv(mi_updated)
                tryCatch(save_manual(mi_updated, client_id = shared$effective_client_id(), base = mi_base, evento = .parte_ar, quita = c(manual_ids, archived_mi_ids)),
                         error = function(e) .ph_fallido("guardar_manual", "confirmar_cobro", emp, e,
                                                         tr("tablas.agenda.aviso.error_eliminar_manual", error = e$message)))
              }
            }
          }
        }

        }, error = function(e) e)
        if (inherits(secondary_err_ar, "error")) {
          showNotification(
            tr("tablas.agenda.aviso.cobros_confirmados_error", error = conditionMessage(secondary_err_ar)),
            type = "warning", duration = 10
          )
        }

        .link_counter(.link_counter() + 1L)
        removeModal()
        {
          n_cobro <- nrow(factura_rows)
          n_abono <- nrow(abono_rows)
          msg <- character(0)
          if (n_cobro  > 0) msg <- c(msg, paste0(n_cobro,  " cobro(s) confirmado(s)"))
          if (n_abono  > 0) msg <- c(msg, if (is.null(abono_error)) paste0(n_abono,  " abono(s) aplicado(s) al saldo")
                                          else tr("tablas.agenda.log.abono_no_aplicado", n = n_abono))
          showNotification(paste(msg, collapse = " · "), type = "message", duration = 3)
          log_action(shared$current_user(), "pagar_hoy", "confirmar_cobro",
                     paste(msg, collapse = " · "),
                     target_id = emp,
                     metadata = c(list(empresa = emp, n_cobro = n_cobro, n_abono = n_abono,
                                     sap_ids = sap_fact_ids, man_ids = man_fact_ids,
                                     moneda = as.character(cur %||% NA_character_),
                                     cuenta_id = as.character(cuenta_sel %||% NA_character_),
                                     fecha_cobro = as.character(fecha_cobro %||% NA_character_),
                                     cobros = .pago_audit_detalle(factura_rows, cur, cuenta_sel, fecha_cobro),
                                     secondary_error = if (inherits(secondary_err_ar, "error"))
                                       conditionMessage(secondary_err_ar) else NA_character_),
                                  if (!is.null(abono_error)) list(abono_error = abono_error)),
                     client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                     viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
        }
      }, ignoreInit = TRUE)

      # ── Interco map button ────────────────────────────────────────────────────
      observeEvent(input[[paste0("open_icmap_", emp)]], {
        cmap <- shared$company_map()
        ini  <- names(cmap)[cmap == emp]
        if (length(ini) && !is.null(shared$ic_map_target)) {
          shared$ic_map_target(list(ini = ini[1], nonce = as.numeric(Sys.time())))
        }
        shinyjs::runjs("
          var el = document.querySelector('[data-value=\"IC\"]');
          if (el) el.click();
        ")
      }, ignoreInit = TRUE)

        }) # end local
      }   # end for
    })    # end observe (per-empresa guard)

    # ── Supplier lookup & link modal ─────────────────────────────────────────
    # Linking/unlinking a supplier to a SAP Parte decides which bank account
    # that vendor is paid to: can_manage_proveedores, like the Proveedores
    # catalog. Without it the lookup is read-only (vincular_solo_admin note);
    # the link/unlink/cycle observers ask again with puede_o_avisa().
    .can_link <- function() {
      isTRUE(tryCatch(puede(isolate(shared$usuario()), "can_manage_proveedores"),
                      error = function(e) FALSE))
    }

    # Reactive: current search query for the lookup modal
    lookup_search_rv <- reactiveVal("")
    lookup_parte_rv  <- reactiveVal("")
    lookup_codigo_rv <- reactiveVal("")

    # The ✎/🔍 row buttons of the Pagos tables (hd_table acc_fila: editar,
    # buscar) call this with the row's Parte/Codigo; the lookup modal's own
    # buttons still go through input$ph_lookup_parte.
    .ph_abrir_lookup <- function(click) {
      q_parte  <- trimws(if (is.list(click)) click$parte %||% "" else click %||% "")
      q_codigo <- trimws(if (is.list(click)) click$codigo %||% "" else "")
      if (!nzchar(q_parte)) return()
      lookup_parte_rv(q_parte)
      lookup_codigo_rv(q_codigo)
      lookup_search_rv("")
      .render_lookup_modal(q_parte, "")
    }
    observeEvent(input$ph_lookup_parte, .ph_abrir_lookup(input$ph_lookup_parte), ignoreInit = TRUE)

    # Update search rv — results are rendered by output$ph_lookup_results (renderUI).
    # Never call showModal() here: recreating the modal on every keystroke causes
    # Shiny to re-initialize the textInput, which fires this observer again → loop.
    observeEvent(input$ph_lookup_search, {
      lookup_search_rv(trimws(input$ph_lookup_search %||% ""))
    }, ignoreInit = TRUE)

    # Reactive search results — rendered inside the modal without rebuilding it.
    output$ph_lookup_results <- renderUI({
      search_txt <- lookup_search_rv()
      q_parte    <- lookup_parte_rv()
      if (!nzchar(q_parte) || !nzchar(search_txt)) return(NULL)

      can_link <- .can_link()
      provs <- tryCatch(
        if (!is.null(shared$proveedores_db)) shared$proveedores_db()
        else load_proveedores(client_id = shared$effective_client_id()),
        error = function(e) NULL
      )
      if (is.null(provs)) return(NULL)

      s   <- strip_accents(tolower(search_txt))
      act <- provs[!is.na(provs$activo) & provs$activo == TRUE, ]
      hits <- act[
        grepl(s, strip_accents(tolower(act$nombre    %||% "")), fixed = TRUE) |
        grepl(s, strip_accents(tolower(act$alias     %||% "")), fixed = TRUE) |
        grepl(s, strip_accents(tolower(act$rfc       %||% "")), fixed = TRUE) |
        grepl(s, strip_accents(tolower(act$no_cuenta %||% "")), fixed = TRUE),
      ]

      if (nrow(hits) == 0)
        return(tags$p(class = "small text-muted fst-italic", tr("tablas.agenda.sin_resultados")))

      mk_link_btn <- function(prov_row, is_linked = FALSE) {
        ali <- prov_row$alias %||% ""
        if (can_link) {
          if (is_linked)
            tags$button(class = "btn btn-sm btn-outline-danger ph-unlink-btn ms-auto",
                        `data-parte` = q_parte, `data-emp` = "", tr("tablas.agenda.desvincular"))
          else
            tags$button(class = "btn btn-sm btn-success ph-link-btn ms-auto",
                        `data-parte` = q_parte, `data-alias` = ali, `data-emp` = "",
                        tr("tablas.agenda.vincular"))
        } else {
          tags$span(class = "text-muted small ms-auto fst-italic", tr("tablas.agenda.solo_lectura"))
        }
      }

      tagList(
        tags$p(class = "small text-muted mb-2",
               tr("tablas.agenda.n_resultados", n = as.character(nrow(hits)))),
        lapply(seq_len(min(nrow(hits), 8L)), function(i) {
          pr    <- hits[i, ]
          nom   <- pr$nombre    %||% ""
          ali   <- pr$alias     %||% ""
          rfc   <- pr$rfc       %||% "—"
          banco <- pr$banco %||% pr$banco_destino %||% "—"
          nc    <- pr$no_cuenta %||% pr$clabe %||% "—"
          div(class = "border rounded p-2 mb-2 bg-light",
            div(class = "d-flex align-items-start gap-2",
              div(class = "flex-grow-1",
                div(class = "fw-semibold small", nom,
                  if (nzchar(ali))
                    tags$span(class = "badge bg-secondary ms-1 fw-normal", ali)
                  else NULL
                ),
                div(class = "text-muted small",
                  paste0("RFC: ", rfc, "  •  ", tr("tablas.agenda.ficha_banco"), ": ", banco),
                  if (nzchar(trimws(nc)) && nc != "—")
                    paste0("  •  ", tr("tablas.agenda.ficha_cta"), ": ", nc)
                  else NULL
                )
              ),
              mk_link_btn(pr)
            )
          )
        })
      )
    })

    # Helper: build and show the lookup modal
    .render_lookup_modal <- function(q_parte, search_txt) {
      can_link  <- .can_link()
      provs     <- tryCatch(
        if (!is.null(shared$proveedores_db)) shared$proveedores_db()
        else load_proveedores(client_id = shared$effective_client_id()),
        error = function(e) NULL
      )
      override_map <- tryCatch(
        if (!is.null(shared$parte_alias_map_db)) shared$parte_alias_map_db()
        else load_parte_alias_map(client_id = shared$effective_client_id()),
        error = function(e) NULL
      )

      # Current link for this Parte
      current_link <- NULL
      if (!is.null(override_map) && nrow(override_map)) {
        hit <- override_map[toupper(trimws(override_map$Parte)) == toupper(q_parte), ]
        if (nrow(hit)) current_link <- hit[1, ]
      }

      # Auto-suggestions (fuzzy, threshold=15 for more results)
      auto_matches <- if (!is.null(provs) && nzchar(q_parte)) {
        tryCatch(
          find_proveedor_matches(
            query          = list(parte = q_parte, rfc = "", no_cuenta = "",
                                  alias = lookup_codigo_rv()),
            proveedores_df = provs,
            threshold      = 15L,
            top_n          = 5L
          ),
          error = function(e) NULL
        )
      } else NULL

      # Search results are rendered reactively by output$ph_lookup_results.

      # Helper: build one result card
      .result_card <- function(prov_row, score = NA, is_linked = FALSE) {
        nom   <- prov_row$nombre %||% ""
        ali   <- prov_row$alias  %||% ""
        rfc   <- prov_row$rfc    %||% "—"
        banco <- prov_row$banco  %||% prov_row$banco_destino %||% "—"
        nc    <- prov_row$no_cuenta %||% prov_row$clabe %||% "—"

        link_btn <- if (can_link) {
          if (is_linked) {
            tags$button(
              class    = "btn btn-sm btn-outline-danger ph-unlink-btn ms-auto",
              `data-parte` = q_parte,
              `data-emp`   = "",
              tr("tablas.agenda.desvincular")
            )
          } else {
            tags$button(
              class    = "btn btn-sm btn-success ph-link-btn ms-auto",
              `data-parte` = q_parte,
              `data-alias` = ali,
              `data-emp`   = "",
              tr("tablas.agenda.vincular")
            )
          }
        } else {
          tags$span(class = "text-muted small ms-auto fst-italic", tr("tablas.agenda.solo_lectura"))
        }

        div(class = paste("border rounded p-2 mb-2",
                          if (is_linked) "border-success bg-success-subtle"
                          else "bg-light"),
          div(class = "d-flex align-items-start gap-2",
            div(class = "flex-grow-1",
              div(class = "fw-semibold small", nom,
                if (nzchar(ali))
                  tags$span(class = "badge bg-secondary ms-1 fw-normal", ali)
                else NULL,
                if (is_linked)
                  tags$span(class = "badge bg-success ms-1", "\u2713 Vinculado")
                else NULL
              ),
              div(class = "text-muted small",
                paste0("RFC: ", rfc, "  \u2022  ", tr("tablas.agenda.ficha_banco"), ": ", banco),
                if (nzchar(trimws(nc)) && nc != "—")
                  paste0("  \u2022  ", tr("tablas.agenda.ficha_cta"), ": ", nc)
                else NULL
              ),
              if (!is.na(score))
                tags$span(class = "badge bg-info-subtle text-info border border-info-subtle small",
                          paste0("score: ", score))
              else NULL
            ),
            link_btn
          )
        )
      }

      # Build modal body
      current_link_ui <- if (!is.null(current_link)) {
        prov_row <- if (!is.null(provs) && nrow(provs)) {
          hit <- provs[toupper(trimws(provs$alias)) == toupper(trimws(current_link$alias)), ]
          if (nrow(hit)) hit[1, ] else NULL
        } else NULL
        if (!is.null(prov_row)) {
          tagList(
            tags$h6(class = "fw-semibold text-success mb-2",
                    tagList(icon("link"), paste0(" ", tr("tablas.agenda.vinculo_actual")))),
            .result_card(prov_row, score = NA, is_linked = TRUE),
            tags$hr()
          )
        } else NULL
      } else NULL

      auto_ui <- if (!is.null(auto_matches) && nrow(auto_matches)) {
        tagList(
          tags$h6(class = "fw-semibold text-muted mb-2",
                  tr("tablas.agenda.sugerencias", n = as.character(nrow(auto_matches)))),
          lapply(seq_len(nrow(auto_matches)), function(i) {
            .result_card(auto_matches[i, ], score = auto_matches$.score[i])
          })
        )
      } else {
        tags$p(class = "small text-muted fst-italic",
               tr("tablas.agenda.sin_sugerencias"))
      }

      search_ui <- tagList(
        tags$hr(),
        tags$h6(class = "fw-semibold text-muted mb-2",
                tagList(icon("magnifying-glass"), paste0(" ", tr("tablas.agenda.buscar_catalogo")))),
        textInput(NS(id, "ph_lookup_search"),
                  NULL,
                  value       = "",
                  placeholder = tr("tablas.agenda.buscar_placeholder"),
                  width       = "100%"),
        uiOutput(NS(id, "ph_lookup_results"))
      )

      tier_note <- if (!can_link) {
        div(class = "alert alert-secondary small py-1 px-2 mb-2",
            icon("lock"), paste0(" ", tr("tablas.agenda.vincular_solo_admin")))
      } else NULL

      showModal(modalDialog(
        title     = tagList(icon("link"), paste0(" ", tr("tablas.agenda.vincular_titulo", parte = q_parte))),
        size      = "m",
        easyClose = TRUE,
        footer    = modalButton(tr("comun.cerrar")),
        div(style = "max-height: 60vh; overflow-y: auto;",
          tier_note,
          current_link_ui,
          auto_ui,
          search_ui
        )
      ))
    }

    # ── Link supplier observer ────────────────────────────────────────────────
    observeEvent(input$ph_link_supplier, {
      if (!puede_o_avisa(shared, "can_manage_proveedores")) return()
      click  <- input$ph_link_supplier
      parte  <- trimws(click$parte %||% "")
      ali    <- trimws(click$alias %||% "")
      emp    <- trimws(click$emp   %||% "")
      if (!nzchar(parte) || !nzchar(ali)) return()
      # CM38/T175: when this session could not read the alias map (at the
      # opening or on a client jump) its copy is empty -- saving it would
      # wipe this client's links.
      if (isTRUE(tryCatch(shared$tabla_no_leida("parte_alias_map"), error = function(e) FALSE))) {
        showNotification(tr("comun.ctx.guardar_bloqueado"), type = "error"); return()
      }

      # Upsert: remove ANY existing entry for this Parte, add the new one.
      # Previously scoped to Parte+Empresa (only removing a prior row whose
      # Empresa was blank/NA, since emp is always "" from this UI) -- a
      # legacy or otherwise empresa-scoped row for the same Parte would
      # survive alongside the new global link, and .annotate_ap's override
      # lookup silently prefers whichever row comes first, so re-linking
      # could appear to silently do nothing (found 2026-08-26 while
      # investigating "vincular doesn't work"). One link per Parte, always
      # fully replaced.
      # CM34c: on S3's links as they are now, never the session's copy
      # (another session's links stay). A failed write tells the user and
      # changes nothing here; it used to end the session.
      fila <- tibble::tibble(
        Parte     = parte,
        Empresa   = emp,
        alias     = ali,
        linked_by = tryCatch(shared$current_user(), error = function(e) "unknown"),
        linked_at = as.character(Sys.time())
      )
      am <- tryCatch(
        modificar_parte_alias_map(function(f)
          dplyr::bind_rows(f[toupper(trimws(f$Parte)) != toupper(parte) | is.na(f$Parte), , drop = FALSE], fila),
          client_id = shared$effective_client_id()),
        error = function(e) {
          showNotification(tr("tablas.agenda.aviso.vinculo_no_guardado", parte = parte, error = conditionMessage(e)),
                           type = "error", duration = 8)
          NULL
        })
      if (is.null(am)) return()
      if (!is.null(shared$parte_alias_map_db)) shared$parte_alias_map_db(am)
      # Found 2026-08-26: this write was never followed by a
      # bump_sync_version() call, unlike every other registered-key save in
      # this file (see R/sync_bus.R's explicit contract). The current tab's
      # OWN reactiveVal update (line above) + .annot_cache invalidation below
      # made the link look like it worked in that one tab, but no other
      # session -- another open tab, a staff jump, a reload -- ever saw it,
      # since sync_bus's poller only re-reads when the version actually
      # changes. This is the real "doesn't persist / doesn't take effect" bug.
      bump_sync_version("parte_alias_map_db", client_id = shared$effective_client_id())

      # Invalidate annotation cache for this parte so it re-annotates immediately
      rm(list = ls(.annot_cache), envir = .annot_cache)
      .link_counter(.link_counter() + 1L)

      showNotification(
        tr("tablas.agenda.aviso.vinculado", parte = parte, alias = ali),
        type = "message", duration = 3)
      removeModal()
      log_action(tryCatch(shared$current_user(), error = function(e) "unknown"), "pagar_hoy", "vincular_proveedor",
                 sprintf("Vinculado: \"%s\" -> %s", parte, ali),
                 target_id = parte,
                 metadata = list(parte = parte, alias = ali, empresa = emp),
                 client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                 viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
    }, ignoreInit = TRUE, ignoreNULL = TRUE)

    # ── Unlink supplier observer ──────────────────────────────────────────────
    observeEvent(input$ph_unlink_supplier, {
      if (!puede_o_avisa(shared, "can_manage_proveedores")) return()
      click <- input$ph_unlink_supplier
      parte <- trimws(click$parte %||% "")
      emp   <- trimws(click$emp   %||% "")
      if (!nzchar(parte)) return()
      # CM38/T175: same as linking -- never save a copy this session could not read.
      if (isTRUE(tryCatch(shared$tabla_no_leida("parte_alias_map"), error = function(e) FALSE))) {
        showNotification(tr("comun.ctx.guardar_bloqueado"), type = "error"); return()
      }

      # Same Parte-only match as the link handler above -- see its comment.
      # CM34c: on S3's links as they are now; removing a link is a deliberate
      # reduction (the last one empties the table -- it used to be refused
      # and end the session), listed in the net's guardian.
      am <- tryCatch(
        modificar_parte_alias_map(function(f)
          f[toupper(trimws(f$Parte)) != toupper(parte) | is.na(f$Parte), , drop = FALSE],
          client_id = shared$effective_client_id(), permitir_reduccion = TRUE),
        error = function(e) {
          showNotification(tr("tablas.agenda.aviso.vinculo_no_guardado", parte = parte, error = conditionMessage(e)),
                           type = "error", duration = 8)
          NULL
        })
      if (is.null(am)) return()
      if (!is.null(shared$parte_alias_map_db)) shared$parte_alias_map_db(am)
      # See the link handler's identical comment above -- same missing-
      # bump_sync_version() bug, same fix.
      bump_sync_version("parte_alias_map_db", client_id = shared$effective_client_id())
      rm(list = ls(.annot_cache), envir = .annot_cache)
      .link_counter(.link_counter() + 1L)

      showNotification(tr("tablas.agenda.aviso.vinculo_eliminado", parte = parte),
                       type = "message", duration = 3)
      removeModal()
      log_action(tryCatch(shared$current_user(), error = function(e) "unknown"), "pagar_hoy", "desvincular_proveedor",
                 sprintf("Vínculo eliminado para: %s", parte),
                 target_id = parte,
                 metadata = list(parte = parte, empresa = emp),
                 client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                 viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
    }, ignoreInit = TRUE, ignoreNULL = TRUE)

    # ── Cycle alias observer ──────────────────────────────────────────────────
    # The ⇕ row button of the Pagos tables (cambiar_cuenta) calls this with
    # the row's Parte, empresa, alias and CLABE.
    .ph_ciclar_alias <- function(click) {
      req(click)
      parte       <- toupper(trimws(click$parte         %||% ""))
      emp         <- trimws(click$emp                   %||% "")
      cur_alias   <- toupper(trimws(click$current_alias %||% ""))
      if (!nzchar(parte)) return()

      # Get all active catalog entries for this supplier via word-overlap on nombre.
      # Extract significant words (4+ chars) from the SAP Parte name, then require
      # >=75% of those words to appear in the catalog nombre. This handles:
      #   - Capitalization differences (all uppercased before comparison)
      #   - Missing legal suffixes ("SA", "DE", "CV" are 2-3 chars, filtered out)
      #   - Multiple accounts for the same supplier (same words, different alias)
      # The empresa filter is intentionally omitted — word overlap is the guard.
      provs <- tryCatch(provs_db(), error = function(e) NULL)
      if (is.null(provs) || !nrow(provs)) return()

      sig_words  <- unique(Filter(function(w) nchar(w) >= 4L, strsplit(parte, "\\s+")[[1]]))
      n_required <- max(1L, ceiling(length(sig_words) * 0.75))

      emp_provs <- provs |>
        dplyr::filter(!is.na(alias) & nzchar(trimws(alias))) |>
        dplyr::filter(sapply(toupper(trimws(nombre)), function(nm) {
          sum(sig_words %in% strsplit(nm, "\\s+")[[1]]) >= n_required
        }))

      if (!nrow(emp_provs)) return()

      # Deduplicate by alias+clabe so identical catalog entries (same payment code
      # AND same CLABE registered under multiple empresas) don't trap the cycle
      # in an infinite loop between two indistinguishable rows.
      emp_provs <- emp_provs |>
        dplyr::mutate(.clabe_key = trimws(clabe %||% "")) |>
        dplyr::distinct(alias, .clabe_key, .keep_all = TRUE) |>
        dplyr::select(-.clabe_key)

      # Cycle: find current position using alias+CLABE compound key for uniqueness
      cur_clabe <- toupper(trimws(click$current_clabe %||% ""))
      aliases   <- trimws(emp_provs$alias)
      clabes    <- trimws(emp_provs$clabe %||% rep("", nrow(emp_provs)))

      cur_pos <- if (nzchar(cur_clabe)) {
        compound <- paste0(toupper(trimws(aliases)), "|", clabes)
        m <- match(paste0(cur_alias, "|", cur_clabe), compound)
        if (is.na(m)) match(cur_alias, toupper(trimws(aliases))) else m
      } else {
        match(cur_alias, toupper(trimws(aliases)))
      }
      next_pos   <- if (is.na(cur_pos) || cur_pos >= length(aliases)) 1L else cur_pos + 1L
      next_alias <- aliases[next_pos]
      next_clabe <- clabes[next_pos]

      # Store compound key "alias|clabe" so Pass -1 can pick the exact row
      key <- paste0(emp, "|", parte)
      ovr <- .session_alias_overrides()
      ovr[[key]] <- paste0(next_alias, "|", next_clabe)
      .session_alias_overrides(ovr)

      # Clear annotation cache and bump counter so renderDT re-fires immediately
      rm(list = ls(.annot_cache), envir = .annot_cache)
      .link_counter(.link_counter() + 1L)

      showNotification(
        paste0("\u21c4 ", click$parte, ": ", cur_alias, " \u2192 ", toupper(next_alias),
               if (nzchar(next_clabe)) paste0(" (", substr(next_clabe, nchar(next_clabe)-3, nchar(next_clabe)), ")") else ""),
        type = "message", duration = 2
      )
    }
    observeEvent(input$ph_cycle_alias, .ph_ciclar_alias(input$ph_cycle_alias), ignoreInit = TRUE, ignoreNULL = TRUE)

    # ── Download all — Step 1: preview modal ─────────────────────────────────
    # The preview (descargar_pagos, T21) is what the ZIP will hold: each AP
    # row gets the ZIP's own test -- .annotate_ap_cached() by company and
    # currency, ppl_status == "ok". The rows that pass go in (locked, "Entra");
    # the ones without an account say what is missing and start in "Omitir"
    # -- "Incluir sin cuenta" puts them in a separate _002 file, for the bank's
    # platform (T21b, Luis). The pills and the button count what goes in plus
    # what is included. The choices live on the server by id; each opening
    # gives its rows new ids ("<id>#<opening>"), so a choice from an earlier
    # opening matches nothing and every opening starts in "Omitir".
    .descargar_vista    <- reactiveVal(NULL)   # the table's rows
    .descargar_base     <- reactiveVal(NULL)   # the AP rows opened, with their ZIP test
    .descargar_apertura <- reactiveVal(0L)
    # The base, held in a reactiveVal: it only fires when the value really
    # changes, so the columns (and the table) are never sent again by a
    # group-config save that left the base as it was -- not while someone
    # is choosing rows.
    .descargar_base_mon <- reactiveVal(isolate(moneda_base()))
    observe(.descargar_base_mon(moneda_base()))
    t_descargar <- hd_table_server(
      "descargar_t", tabla = "descargar_pagos",
      datos = reactive(.descargar_vista()),
      columnas = reactive(list(
        col_opcion("zip", "tablas.pagos.zip", opciones = c(
          entra = "tablas.pagos.entra", omitir = "tablas.pagos.omitir", incluir = "tablas.pagos.incluir")),
        col_insignia("motivo", "tablas.pagos.motivo", mapa = list(
          no_match = list(texto = "tablas.pagos.falta_alias", tono = "peligro"),
          no_clabe = list(texto = "tablas.pagos.falta_clabe", tono = "aviso"),
          sin_origen = list(texto = "tablas.pagos.motivo_sin_origen", tono = "peligro"),
          cuenta_no_clabe = list(texto = "tablas.ppl.cuenta_no_clabe", tono = "peligro"),   # EJD3
          banco_fuera_catalogo = list(texto = "tablas.ppl.banco_fuera_catalogo", tono = "peligro"))),
        col_texto("Empresa", "tablas.pagos.empresa", iniciales_movil = shared$company_map),   # MÓVIL F2: initials on a phone
        # Every catalog currency gets its badge: the base "info", the rest
        # "exito" (T34; it was MXN info / USD exito, written by hand).
        col_insignia("Moneda", "tablas.pagos.moneda", mapa = {
          cods <- monedas_catalogo()
          stats::setNames(lapply(cods, function(m) list(texto = m, tono = if (identical(m, .descargar_base_mon())) "info" else "exito")), cods)
        }),
        col_texto("Parte", "tablas.pagos.parte"),
        col_texto("Referencia", "tablas.pagos.referencia", recorte = FALSE),
        col_dinero("Importe", "tablas.pagos.importe", moneda = "Moneda")
      )),
      vacio = "tablas.pagos.vacio"
    )
    # The staged ids marked "Incluir sin cuenta" in this opening, among the
    # ones that had no account when it opened.
    .descargar_incluidos <- reactive({
      b <- .descargar_base(); o <- t_descargar$opciones()
      if (is.null(b) || is.null(o) || !nrow(o)) return(character(0))
      intersect(sub("#[0-9]+$", "", o$id[o$opcion == "incluir"]),
                as.character(b$id[b$estado %in% c("no_match", "no_clabe")]))   # never "sin_origen" (CM30)
    })
    output$descargar_resumen <- renderUI({
      b <- .descargar_base(); req(b)
      inc <- .descargar_incluidos()
      lapply(sort(unique(b$Moneda)), function(m) {
        e <- b[b$Moneda == m & b$estado == "ok", , drop = FALSE]
        i <- b[b$Moneda == m & as.character(b$id) %in% inc, , drop = FALSE]
        if (!nrow(e) && !nrow(i)) return(NULL)
        tags$span(class = "badge bg-secondary me-1",
          tr("tablas.pagos.pildora", n = nrow(e), total = monto_moneda(sum(e$Importe, na.rm = TRUE), m)),
          if (nrow(i)) paste0(" ", tr("tablas.pagos.pildora_sin_cuenta", n = nrow(i),
                                      total = monto_moneda(sum(i$Importe, na.rm = TRUE), m))))
      })
    })
    output$descargar_boton <- renderUI({
      b <- .descargar_base(); req(b)
      n_e <- sum(b$estado == "ok"); m <- length(.descargar_incluidos())
      sin_o <- b[b$estado == "sin_origen", , drop = FALSE]
      pares <- unique(paste0(sin_o$Empresa, " (", sin_o$Moneda, ")"))
      tagList(
        if (length(pares)) tags$small(class = "text-danger me-2",
                                      tr("tablas.pagos.omitidas_sin_origen", lista = paste(pares, collapse = ", "))),
        if (m) tags$small(class = "text-warning me-2", tr("tablas.pagos.aviso_sin_cuenta", m = m)),
        # Nothing to put in the ZIP: no button, never an empty ZIP (CM30).
        if (n_e + m > 0) downloadButton(ns("download_all"),
          tagList(icon("file-zipper"), " ",
                  if (m) tr("tablas.pagos.descargar_zip_sin_cuenta", n = n_e + m, m = m)
                  else tr("tablas.pagos.descargar_zip", n = n_e)),
          class = "btn btn-primary")
        else if (length(pares)) tags$small(class = "text-muted", tr("tablas.pagos.nada_que_descargar"))
      )
    })
    # "Descargar todos" is can_register_payments: no button without it, and
    # the preview and the ZIP check it again on the server.
    .puede_descargar <- function()
      isTRUE(tryCatch(puede(shared$usuario(), "can_register_payments"), error = function(e) FALSE))
    output$preview_all_ui <- renderUI({
      if (!.puede_descargar()) return(NULL)
      actionButton(ns("preview_all"), tagList(icon("file-zipper"), " ", tr("tablas.pagos.boton_todos")),
                   class = "btn btn-sm btn-outline-primary")
    })
    observeEvent(input$preview_all, {
      if (!puede_o_avisa(shared, "can_register_payments")) return()
      if (!credencial_fresca(session, "archivo_ppl", "preview_all")) return()   # 12 h: fingerprint before the PPL
      s <- staged() |> dplyr::filter(ledger == "AP")
      if (!nrow(s)) {
        showNotification(tr("tablas.pagos.sin_pagos"), type = "warning"); return()
      }


      # The ZIP's test, row by row: the same function and the same grouping
      # (company, then currency) as download_all.
      estado <- stats::setNames(rep("no_match", nrow(s)), as.character(s$id))
      for (emp in unique(s$Empresa)) {
        for (cur in unique(dplyr::filter(s, Empresa == emp)$Moneda)) {
          ann <- .annotate_ap_cached(s |> dplyr::filter(Empresa == emp, Moneda == cur), emp)
          estado[as.character(ann$id)] <- ann$ppl_status
        }
      }
      b <- s; b$estado <- unname(estado[as.character(s$id)])
      # A company and currency with no origin account gets no file (CM30):
      # its rows say so and cannot go in, not even as "incluir sin cuenta".
      b$estado[.ph_sin_origen(b, shared)] <- "sin_origen"
      apertura <- .descargar_apertura() + 1L
      .descargar_apertura(apertura)
      .descargar_base(b)

      # Referencia, as the download writes it: one per row, its own invoice,
      # per company since the same number exists in two (T52g).
      r_pv <- character(nrow(b))
      for (emp in unique(b$Empresa)) {
        i <- which(b$Empresa == emp)
        r_pv[i] <- .ph_referencias(emp, b[i, , drop = FALSE])
      }
      b$ref_pv <- ifelse(nzchar(r_pv), r_pv, trimws(as.character(b$Documento)))   # a column: arrange() keeps it on its row

      # One row per AP item, sorted by Empresa then FechaVenc
      tbl <- b |>
        dplyr::arrange(Empresa, Moneda, FechaVenc) |>
        dplyr::transmute(
          id         = paste0(as.character(id), "#", apertura),
          zip        = dplyr::if_else(estado == "ok", "entra", "omitir"),
          motivo     = dplyr::if_else(estado == "ok", NA_character_, estado),
          Empresa    = Empresa,
          Moneda     = Moneda,
          Parte      = Parte,
          Referencia = ref_pv,
          Importe    = Importe
        ) |>
        as.data.frame()
      tbl$.bloqueada <- tbl$zip == "entra" | tbl$motivo %in% c("sin_origen", "banco_fuera_catalogo", "cuenta_no_clabe")   # what goes in, and what cannot, has no choice
      .descargar_vista(tbl)

      showModal(modalDialog(
        title = tagList(icon("file-zipper"), " ", tr("tablas.pagos.titulo")),
        size  = "l",
        easyClose = TRUE,
        div(class = "d-flex align-items-center gap-2 mb-3",
          tags$span(class = "fw-semibold small text-muted", tr("tablas.pagos.resumen")),
          uiOutput(ns("descargar_resumen"), inline = TRUE)
        ),
        hd_table_ui(ns("descargar_t")),
        tags$p(class = "small text-muted mt-2 mb-0",
          icon("circle-info"), " ", tr("tablas.pagos.nota_alias")),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          uiOutput(ns("descargar_boton"), inline = TRUE)
        )
      ))
    }, ignoreInit = TRUE)

    # ── Download all — Step 2: ZIP content ───────────────────────────────────
    output$download_all <- downloadHandler(
      filename = function() paste0("pagos_todos_", format(hoy(), "%d%m%Y"), ".zip"),
      content  = function(file) {
        # No file at all without the permission: stop() before anything is built.
        if (!puede_o_avisa(shared, "can_register_payments"))
          stop(permiso_denegado_texto(tryCatch(isolate(shared$usuario()), error = function(e) NULL),
                                      "can_register_payments"), call. = FALSE)   # T87-M5
        if (!credencial_fresca_vigente(session)) stop(tr("sesion.fresca.ppl_bloqueado"), call. = FALSE)
        s <- staged() |> dplyr::filter(ledger == "AP")
        if (!nrow(s)) { writeLines("", file); return() }
        tmpdir <- tempfile(); dir.create(tmpdir)
        on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)
        # Plain accumulator list, not nested lapply/unlist() -- unlist() on a
        # list of per-file LIST results (not plain scalars) risks silently
        # mangling the nested beneficiarios structure needed for the
        # aggregate log below, so this loop builds `results` explicitly
        # instead.
        results <- list()
        # CM30: a company and currency with no origin account gets no file --
        # skipped BEFORE anything is logged, the others still go in, and the
        # user is told which (the preview already said so).
        omitidas <- character(0)
        no_validos <- character(0)   # EJD3 (B): files that failed the layout's check
        for (emp in unique(s$Empresa)) {
          for (cur in unique(dplyr::filter(s, Empresa == emp)$Moneda)) {
            rows     <- s |> dplyr::filter(Empresa == emp, Moneda == cur)
            ann      <- .annotate_ap_cached(rows, emp) |> dplyr::filter(ppl_status == "ok")
            if (!nrow(ann)) next
            cuenta_origen <- get_cuenta_ppl(emp, cur, shared)
            if (!nzchar(trimws(cuenta_origen %||% ""))) { omitidas <- c(omitidas, paste0(emp, " (", cur, ")")); next }
            # Same account, fetched a second way purely to resolve the bank
            # NAME for logging -- get_cuenta_ppl() above only returns the
            # account number (needed for generate_ppl()'s own PPL-layout
            # requirement), not the bank, and there's no per-account picker
            # in this bulk/ZIP flow to otherwise disambiguate.
            cuenta_data_z <- get_cuentas_ppl_data(emp, cur, shared)
            banco_origen_z <- if (!is.null(cuenta_data_z) && nrow(cuenta_data_z)) {
              b <- cuenta_data_z$banco[cuenta_data_z$cuenta == cuenta_origen]
              if (length(b)) b[1L] else NA_character_
            } else NA_character_
            ref_z <- .ph_referencias(emp, ann)   # one per row, its own invoice (T52g)

            ppl_rows <- ann |> dplyr::transmute(
              alias = alias, clabe_dest = clabe_dest,
              banco_dest = banco_dest,
              medio_pago = ppl_medio_pago(cur, banco_dest, clabe_dest),
              importe = Importe,
              concepto = {
                doc <- trimws(as.character(Documento))
                substr(ifelse(nzchar(ref_z), ref_z, doc), 1, 75)
              }) |>
              .ph_ppl_con_agenda(ann)
            fname <- file.path(tmpdir,
              paste0("pagos_", emp, "_", cur, "_", format(hoy(), "%d%m%Y"), "_001.txt"))
            # EJD3 (B): the layout's check BEFORE anything is logged; a file
            # that fails is skipped (nothing logged, its rows stay pending) and
            # named below with its reason -- never as "sin cuenta de origen".
            v_z <- layout_llamar(layout_de_cuenta(cuenta_origen), "validar", ppl_rows, cuenta_origen)
            if (!isTRUE(v_z$valid)) {
              no_validos <- c(no_validos, paste0(emp, " (", cur, "): ", ppl_validacion_texto(v_z, ppl_rows)))
              next
            }
            # Logged BEFORE write_ppl() writes this PPL file to disk -- same
            # "log exists even before the document is produced" ordering as
            # the per-company handler above. This is the per-FILE record
            # (module="pagar_hoy", action="generar_archivo_pago") -- the
            # aggregate, whole-click summary is logged separately below,
            # once every file in this ZIP has been generated.
            .log_pago_generado(
              shared, emp, cur, cuenta_origen, ppl_rows,
              fname = basename(fname), source_type = "zip_bulk", banco_origen = banco_origen_z
            )
            .ph_log_bancos_como_antes(shared, emp, cur, ppl_rows, basename(fname))
            # T94: the currency's divisa; SPID's classification is the default
            # ("07 Otro") -- the ZIP has no per-file selector.
            lay <- layout_de_cuenta(cuenta_origen)   # T84 B2
            layout_llamar(lay, "escribir", layout_llamar(lay, "generar", ppl_rows, cuenta_origen, hoy(), 1L, moneda = cur,
                                                         clasificacion = PPL_CLASIFICACION_DEFECTO), fname)
            results[[length(results) + 1L]] <- list(
              fname = fname,
              summary = list(
                empresa = emp, moneda = cur,
                cuenta_origen = as.character(cuenta_origen  %||% NA_character_),
                banco_origen  = as.character(banco_origen_z %||% NA_character_),
                n_pagos = nrow(ppl_rows),
                total   = sum(as.numeric(ppl_rows$importe), na.rm = TRUE),
                archivo = basename(fname),
                beneficiarios = lapply(seq_len(nrow(ppl_rows)), function(i) list(
                  alias     = as.character(ppl_rows$alias[i]      %||% NA_character_),
                  clabe     = as.character(ppl_rows$clabe_dest[i] %||% NA_character_),
                  banco     = as.character(ppl_rows$banco_dest[i] %||% NA_character_),
                  importe   = as.numeric(ppl_rows$importe[i]      %||% NA_real_),
                  concepto  = as.character(ppl_rows$concepto[i]   %||% NA_character_)
                ))
              )
            )
          }
        }

        # T21b (Luis): the payments marked "Incluir sin cuenta" in the
        # preview go in a separate _002 file per company and currency, so the
        # _001 above never changes and a line the bank refuses can't take the
        # good ones down. Only ids still in the Agenda and still without an
        # account now (the same test as above, run again): a payment that got
        # its account since the preview went in _001 and never comes here.
        # The line: alias blank, CLABE in zeros (the app's own "no account"),
        # SPI or SPD by currency; the origin account by company AND currency.
        incluidos <- isolate(.descargar_incluidos())
        inc <- s[as.character(s$id) %in% incluidos, , drop = FALSE]
        sin_cuenta <- character(0)
        for (emp in unique(inc$Empresa)) {
          for (cur in unique(inc$Moneda[inc$Empresa == emp])) {
            ann_i <- .annotate_ap_cached(inc[inc$Empresa == emp & inc$Moneda == cur, , drop = FALSE], emp)
            # Only rows missing the account itself; a bank outside BanBajío's
            # catalog (T94) never goes in a file, not even this one.
            sin_cuenta <- c(sin_cuenta, as.character(ann_i$id[ann_i$ppl_status %in% c("no_match", "no_clabe")]))
          }
        }
        inc <- inc[as.character(inc$id) %in% sin_cuenta, , drop = FALSE]
        # No origin account: those rows get no _002 either, and are not
        # logged as included (CM30).
        sin_o <- .ph_sin_origen(inc, shared)
        if (any(sin_o)) {
          omitidas <- c(omitidas, unique(paste0(inc$Empresa[sin_o], " (", inc$Moneda[sin_o], ")")))
          inc <- inc[!sin_o, , drop = FALSE]
        }
        if (nrow(inc)) {
          fallo_auditoria <- NULL
          withCallingHandlers({
            for (emp in unique(inc$Empresa)) {
              for (cur in unique(inc$Moneda[inc$Empresa == emp])) {
                rows_i  <- inc[inc$Empresa == emp & inc$Moneda == cur, , drop = FALSE]
                origen  <- get_cuenta_ppl(emp, cur, shared)
                datos_c <- get_cuentas_ppl_data(emp, cur, shared)
                banco_o <- if (!is.null(datos_c) && nrow(datos_c)) {
                  b <- datos_c$banco[datos_c$cuenta == origen]
                  if (length(b)) b[1L] else NA_character_
                } else NA_character_
                doc_i <- trimws(as.character(rows_i$Documento))
                con_i <- .ph_referencias(emp, rows_i)   # one per row, its own invoice (T52g)
                ppl_i <- tibble::tibble(
                  alias = "", clabe_dest = "000000000000000000", banco_dest = "",
                  medio_pago = ppl_medio_pago(cur, ""),
                  importe = rows_i$Importe,
                  concepto = substr(ifelse(nzchar(con_i), con_i, doc_i), 1, 75)) |>
                  .ph_ppl_con_agenda(rows_i)
                fname_i <- file.path(tmpdir,
                  paste0("pagos_", emp, "_", cur, "_", format(hoy(), "%d%m%Y"), "_002.txt"))
                # EJD3 (B): the same check BEFORE the log. The no-account line
                # (zeros, bank "") passes it; a file that fails is skipped and
                # its rows leave `inc`, so "incluir_sin_cuenta" never logs them.
                v_i <- layout_llamar(layout_de_cuenta(origen), "validar", ppl_i, origen)
                if (!isTRUE(v_i$valid)) {
                  no_validos <- c(no_validos, paste0(emp, " (", cur, "): ", ppl_validacion_texto(v_i, ppl_i)))
                  inc <- inc[!(inc$Empresa == emp & inc$Moneda == cur), , drop = FALSE]
                  next
                }
                .log_pago_generado(shared, emp, cur, origen, ppl_i, fname = basename(fname_i),
                                   source_type = "zip_bulk_sin_cuenta", banco_origen = banco_o)
                lay_i <- layout_de_cuenta(origen)   # T84 B2
                layout_llamar(lay_i, "escribir", layout_llamar(lay_i, "generar", ppl_i, origen, hoy(), 2L, moneda = cur,
                                                               clasificacion = PPL_CLASIFICACION_DEFECTO), fname_i)
                results[[length(results) + 1L]] <- list(
                  fname = fname_i,
                  summary = list(
                    empresa = emp, moneda = cur,
                    cuenta_origen = as.character(origen  %||% NA_character_),
                    banco_origen  = as.character(banco_o %||% NA_character_),
                    n_pagos = nrow(ppl_i), total = sum(as.numeric(ppl_i$importe), na.rm = TRUE),
                    archivo = basename(fname_i),
                    beneficiarios = lapply(seq_len(nrow(ppl_i)), function(k) list(
                      alias = "", clabe = "000000000000000000", banco = "",
                      importe = as.numeric(ppl_i$importe[k]), concepto = as.character(ppl_i$concepto[k])))))
              }
            }
          }, message = function(m) {
            # .log_pago_generado() only message()s its failures: here the user sees them.
            if (grepl(".log_pago_generado failed", conditionMessage(m), fixed = TRUE))
              fallo_auditoria <<- sub("^.*failed: ", "", trimws(conditionMessage(m)))
          })
          # Who included which payments without an account (and when).
          # EJD3 (B): only those whose _002 was generated (none: no log).
          if (nrow(inc)) tryCatch(
            log_action(
              tryCatch(shared$current_user(), error = function(e) NULL) %||% "unknown",
              "pagar_hoy", "incluir_sin_cuenta",
              sprintf("Pagos incluidos sin cuenta en el ZIP: %d", nrow(inc)),
              target_id = paste(unique(inc$Empresa), collapse = ", "),
              metadata  = list(pagos = lapply(seq_len(nrow(inc)), function(k) list(
                id = as.character(inc$id[k]), empresa = as.character(inc$Empresa[k]),
                documento = as.character(inc$Documento[k]), parte = as.character(inc$Parte[k]),
                importe = as.numeric(inc$Importe[k]), moneda = as.character(inc$Moneda[k])))),
              client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
              viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)),
            error = function(e) fallo_auditoria <<- conditionMessage(e))
          if (!is.null(fallo_auditoria))
            showNotification(tr("tablas.pagos.auditoria_falla", error = fallo_auditoria), type = "warning", duration = 10)
        }

        # Stage: aggregate "Descargar todos" summary -- one entry reflecting
        # the WHOLE bulk click (every file it produced, with full per-file
        # beneficiary detail), on top of the per-file entries above. Found
        # 2026-08-27: those per-file entries alone read, from Actividad, as
        # indistinguishable from N separate single-company clicks -- nothing
        # tied them together as one bulk action, which is what "it does not
        # generate a log [for the bulk nature]" was actually reporting.
        # Logged BEFORE zip() below assembles the actual downloadable file,
        # same ordering as every other log_action call in this feature.
        if (length(results)) {
          # Wrapped defensively -- log_action has no top-level tryCatch of
          # its own (its "never throws" doc comment is achieved by careful
          # coercion at each field, not a blanket guard), so a genuinely
          # unexpected value shape here (found 2026-08-27: reported as "the
          # zip button logs nothing" with no visible error) could otherwise
          # throw and silently abort content() *before* zip() ever runs --
          # this must never take down the actual file download, and the
          # failure must be visible somewhere instead of vanishing.
          tryCatch({
            agg <- .zip_pago_aggregate_metadata(lapply(results, function(r) r$summary))
            user_z <- tryCatch(shared$current_user(), error = function(e) NULL) %||% "unknown"
            log_action(
              user_z, "pagar_hoy", "generar_archivo_pago_zip",
              sprintf("Descarga masiva de archivos de pago: %d archivo(s), %d empresa(s), %d pago(s) en total",
                     agg$n_archivos, length(agg$empresas), agg$n_pagos_total),
              target_id = paste(agg$empresas, collapse = ", "),
              metadata  = agg,
              client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
              viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
            )
          }, error = function(e) {
            message("[PAGAR_HOY] ZIP aggregate log_action call failed: ", conditionMessage(e))
            showNotification(
              tr("tablas.agenda.aviso.zip_sin_actividad", error = conditionMessage(e)),
              type = "warning", duration = 10)
          })
        }

        omitidas <- unique(omitidas)
        if (length(omitidas))
          showNotification(tr("tablas.pagos.omitidas_sin_origen", lista = paste(omitidas, collapse = ", ")),
                           type = "warning", duration = 10)
        # EJD3 (B): the files that failed the layout's check, each with its reason.
        if (length(no_validos))
          showNotification(tr("tablas.pagos.omitidas_no_validos", lista = paste(no_validos, collapse = " · ")),
                           type = "error", duration = NULL)
        fnames <- vapply(results, function(r) r$fname, character(1))
        # Never an empty ZIP: with every file skipped there is nothing to send.
        if (!length(fnames) && (length(omitidas) || length(no_validos))) stop(tr("tablas.pagos.nada_que_descargar"), call. = FALSE)
        if (length(fnames)) zip(file, fnames, flags = "-j")
        else writeLines("", file)
        if (length(fnames)) avisos_actividad(shared$effective_client_id(), "generar_archivo_pago", shared$current_user(), list(cuerpo = paste0(length(fnames), " archivo(s) en un ZIP")))
      }
    )

    # ── Clear all ────────────────────────────────────────────────────────────
    observeEvent(input$clear_all, {
      showModal(modalDialog(
        title = tr("tablas.agenda.vaciar_titulo"), size = "s", easyClose = TRUE,
        footer = tagList(modalButton(tr("comun.cancelar")),
          actionButton(ns("do_clear_all"), tr("tablas.agenda.vaciar_si"), class = "btn btn-danger")),
        tr("tablas.agenda.vaciar_pregunta")
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$do_clear_all, {
      # This wipes every pending row for every user/empresa in one write --
      # the largest blast radius of any pagar_hoy_db site. Read fresh from
      # S3 first: a stale base here would silently discard anything another
      # session staged moments ago, since that row was never in this
      # session's copy to begin with and this filter can only keep what's
      # already present.
      # Strict (CM33): a failed read saves nothing -- it used to fall back to
      # this session's copy and write that over S3. The copy read is the
      # save's `base`: Vaciar removes the pending rows it saw; a row another
      # session staged after this read survives, and the notice says so.
      ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                              client_id = shared$effective_client_id()),
                          error = function(e) { message("[AGENDA] do_clear_all read failed: ", e$message); NULL })
      if (is.null(ph_base)) {
        removeModal()
        showNotification(tr("tablas.agenda.aviso.no_guardado"), type = "error", duration = 6)
        return()
      }
      ph      <- dplyr::filter(ph_base, status != "pending")
      saved   <- tryCatch({
        save_pagar_hoy(ph, shared$current_user(), client_id = shared$effective_client_id(),
                       base = ph_base)
      }, error = function(e) {
        message("[AGENDA] do_clear_all save failed: ", e$message)
        FALSE
      })
      if (!isFALSE(saved)) {
        quitadas <- sum(ph_base$status == "pending", na.rm = TRUE)
        quedan   <- sum(saved$status == "pending", na.rm = TRUE)
        shared$pagar_hoy_db(saved)
        removeModal()
        showNotification(
          if (quedan > 0) tr("tablas.agenda.aviso.vaciada_quedan", n = as.character(quitadas), m = as.character(quedan))
          else tr("tablas.agenda.aviso.vaciada", n = as.character(quitadas)),
          type = "message", duration = if (quedan > 0) 6 else 2)
        log_action(tryCatch(shared$current_user(), error = function(e) "system"), "pagar_hoy", "vaciar_agenda",
                   "Agenda de hoy vaciada (todos los pendientes eliminados)",
                   client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                   viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
      } else {
        removeModal()
        showNotification(tr("tablas.agenda.aviso.no_guardado"),
                         type = "error", duration = 6)
      }
    }, ignoreInit = TRUE)

    # ── Load opening balances from Bancos module ─────────────────────────────
    observeEvent(input$load_bancos_saldos, {
      # ctas_cuentas is the Settings bank-account registry — single source of
      # truth used by the bancos Libro de Banco (NOT bancos_cuentas_db which is
      # a separate, empty object from bancos_persistence.R).
      # Columns: id, Empresa (initials), Moneda, saldo_inicial, activa, …
      # Movements: cuenta_id maps to ctas_cuentas$id.
      ctas <- tryCatch(
        if (!is.null(shared$ctas_cuentas)) shared$ctas_cuentas()
        else load_ctas_cuentas(client_id = shared$effective_client_id()),
        error = function(e) NULL
      )
      movs <- tryCatch(shared$bancos_movimientos(), error = function(e) NULL)

      if (is.null(ctas) || !nrow(ctas)) {
        showNotification(
          tr("tablas.agenda.aviso.sin_cuentas"),
          type = "warning", duration = 4)
        return()
      }

      cts_active <- ctas[!is.na(ctas$activa) & ctas$activa == TRUE, , drop = FALSE]
      if (!nrow(cts_active)) {
        showNotification(tr("tablas.agenda.aviso.sin_cuentas_activas"),
                         type = "warning")
        return()
      }

      # Compute running balance per account.
      # Mirror bancos_module movs_active: exclude eliminado=TRUE and fuente="agenda".
      # Include saldo_inicial from ctas_cuentas (opening balance set in Settings).
      # Balance = saldo_inicial + sum(abono) - sum(cargo) from active movements.
      saldos_por_cuenta <- list()
      for (i in seq_len(nrow(cts_active))) {
        ct <- cts_active[i, ]
        saldo_ini <- as.numeric(ct$saldo_inicial %||% 0)
        if (is.na(saldo_ini)) saldo_ini <- 0
        if (!is.null(movs) && nrow(movs)) {
          movs_ct <- movs[
            !is.na(movs$cuenta_id) & movs$cuenta_id == ct$id &
            !is.na(movs$eliminado) & movs$eliminado == FALSE &
            (is.na(movs$fuente) | movs$fuente != "agenda"), , drop = FALSE]
          total_cargo <- sum(movs_ct$cargo, na.rm = TRUE)
          total_abono <- sum(movs_ct$abono, na.rm = TRUE)
        } else {
          total_cargo <- 0; total_abono <- 0
        }
        saldo <- saldo_ini + total_abono - total_cargo

        emp_raw <- trimws(ct$Empresa %||% "")
        # ctas_cuentas stores initials (e.g. "NCS") — resolve to full name
        # COMPANY_MAP: c(NCS = "Networks Crossdocking Services", ...)
        cmap_load <- tryCatch(shared$company_map(), error = function(e) c())   # never the global: it may be another client's
        emp <- if (emp_raw %in% names(cmap_load)) {
          cmap_load[[emp_raw]]
        } else if (emp_raw %in% unname(cmap_load)) {
          emp_raw  # already a full name
        } else {
          ""  # unrecognised — skip
        }

        mon <- ppl_moneda_cuenta(ct$Moneda, moneda_base())

        if (nzchar(emp) && emp %in% all_companies_rv()) {
          key <- paste0(emp, "_", mon)
          saldos_por_cuenta[[key]] <- (saldos_por_cuenta[[key]] %||% 0) + saldo
        }
      }

      # Write into saldos_apertura. The cells to set are listed first, outside
      # cambio() (AWS1 may run it again on a 412: it must give the same list).
      poner <- list()
      # The currencies that came out of the accounts (any catalog code, not
      # only the old short list: a COP account stays COP), alphabetical.
      monedas_saldos <- sort(unique(sub("^.*_", "", names(saldos_por_cuenta))))
      for (emp in all_companies_rv()) {
        for (mon in monedas_saldos) {
          key <- paste0(emp, "_", mon)
          if (!is.null(saldos_por_cuenta[[key]]))
            poner[[length(poner) + 1L]] <- list(emp = emp, mon = mon, valor = saldos_por_cuenta[[key]])
        }
      }
      n_updated <- length(poner)
      # T171 H2: set on S3's list as it is now (a strict re-read), never on the
      # session's copy -- one loaded from a failed read is list(). Saved first
      # (rule 17): a failed read or write leaves the session and the fields as
      # they are, says so, and says nothing was loaded (no "cargados", no log).
      sa <- tryCatch(
        modificar_saldos_apertura_user(shared$current_user(), shared$effective_client_id(), function(sa) {
          for (p in poner) sa[[p$emp]][[p$mon]] <- p$valor
          sa
        }),
        error = function(e) {
          message("[AGENDA] saldos_apertura not saved (T171): ", conditionMessage(e))
          NULL
        })
      if (is.null(sa)) {
        showNotification(tr("comun.error_guardar"), type = "error")
        return()
      }
      saldos_apertura(sa)

      # Refresh visible numericInputs
      for (emp in all_companies_rv()) {
        cur <- moneda_sel(emp)
        hd_numero_update(session, paste0("bal_", emp),
                         value = sa[[emp]][[cur]] %||% 0)
      }

      showNotification(
        tr("tablas.agenda.aviso.saldos_cargados", n = as.character(n_updated)),
        type = "message", duration = 3)
      log_action(tryCatch(shared$current_user(), error = function(e) "system"), "pagar_hoy", "cargar_saldos_bancos",
                 sprintf("Saldos de apertura cargados desde Bancos: %d cuenta(s) actualizada(s)", n_updated),
                 metadata = list(n_updated = n_updated),
                 client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
                 viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL))
    }, ignoreInit = TRUE)

  }) # end moduleServer
}

# get_cuenta_ppl() is now defined in settings_module.R and handles all lookup logic.

# .schema_proveedores() lives only in R/persistence.R. This file used to
# redefine it with 9 of its columns; loaded later, the short copy replaced the
# real one for the whole app and took it down on 2026-11-03
# (tests/test_funciones_duplicadas.R now forbids a second definition).