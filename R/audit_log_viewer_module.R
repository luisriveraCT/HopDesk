# =============================================================================
# R/audit_log_viewer_module.R
# Stage 4 Part B — one shared filter/viewer component, reused by both the
# Actividad tab (mode = "own_client") and the Bitácora Global tab
# (mode = "multi_client"). Mouse's explicit instruction: "I want the filters
# to be the same for everyone who gets access to the logs."
#
# This module is the only caller of read_audit_log_scoped() (R/app_audit.R) —
# it never calls read_audit_log() directly (Stage 4 Part C railguard).
#
# auditLogViewerServer(id, shared, mode, allowed_client_ids = NULL,
#                       include_staff_log = FALSE)
#   mode = "own_client"    — no client selector; renders effective_client_id()'s
#                            own log. Used by Actividad.
#   mode = "multi_client"  — renders a client selector built from
#                            allowed_client_ids (already resolved by the
#                            caller), plus a "Hopdesk (interno)" option when
#                            include_staff_log is TRUE. Used by Bitácora Global.
#
# allowed_client_ids / include_staff_log may each be passed as a plain value
# OR as a zero-arg reactive/function — the caller's viewer-permission
# resolution depends on shared$current_user_info(), which isn't reliably
# resolved at the single synchronous instant a module is wired up, so both
# params are resolved lazily, at render/fetch time, via .resolve_param().
# =============================================================================

# =============================================================================
# Stage 2 of the Actividad audit overhaul (2026-08-26): a row's detail opens
# in a modal (since T10, from the row's ℹ or a double click; it was a click
# on the Descripción cell). Payment confirmations and policy
# applies get bespoke, information-dense rendering (Mouse's explicit
# priority: "if it was a payment I need full information about it"); login/
# logout get their own small bespoke views; every other module/action falls
# through to a generic key/value dump of its metadata JSON, so every log type
# is covered without needing one bespoke renderer per action. Pure data/
# classification helpers are kept separate from the tag-building ones so the
# former are unit-testable without a running Shiny session (see
# tests/test_activity_stage2_detail_modal.R).
# =============================================================================

# Classifies one audit row into which bespoke (or generic) detail view its
# popup should use. Pure function -- no UI, no reactive context.
.audit_detail_kind <- function(module, action) {
  # %||% only substitutes on NULL, not NA -- an explicit NA module/action
  # must be normalized to "" too, or module == "auth" && action == "login"
  # below evaluates to NA && NA (neither side is FALSE, so && can't
  # short-circuit) and `if (NA)` throws "missing value where TRUE/FALSE
  # needed" instead of falling through to the generic classification.
  module <- as.character(module %||% "")
  action <- as.character(action %||% "")
  if (is.na(module)) module <- ""
  if (is.na(action)) action <- ""
  if (module == "pagar_hoy" && action %in% c("confirmar_pago", "confirmar_pago_incompleto"))
    return("payment_pago")
  if (module == "pagar_hoy" && action %in% c("confirmar_cobro", "confirmar_cobro_incompleto"))
    return("payment_cobro")
  if (module == "settings_companies" && action %in% c("aplicar_politicas", "auto_aplicar_politicas"))
    return("policy")
  if (module == "pagar_hoy" && action == "generar_archivo_pago") return("payment_file")
  if (module == "pagar_hoy" && action == "generar_archivo_pago_zip") return("payment_file_zip")
  if (module == "cashflow_export" &&
      action %in% c("exportar_cashflow_pdf", "exportar_cashflow_word", "exportar_cashflow_excel"))
    return("cashflow_export")
  if (module == "auth" && action == "login")  return("login")
  if (module == "auth" && action == "logout") return("logout")
  # Bancos activity-logging enrichment, Stage 2 (2026-09-03):
  # the 4 bulk Bancos actions (import, bulk-delete, session reassign,
  # session-delete) carry a row-level movimientos summary
  # (.bancos_audit_rows_summary(), R/bancos_persistence.R) that the generic
  # key/value dump would render as an unreadable unlist()'d blob -- these get
  # a real table instead. The single-row undo/delete-confirmation actions
  # deliberately do NOT get a bespoke kind here: their metadata is a handful
  # of scalar fields, which the generic view already renders cleanly.
  if (module == "bancos" &&
      action %in% c("eliminar_movimientos", "reasignar_sesion",
                    "eliminar_sesion", "importar_movimientos"))
    return("bancos_movimientos")
  if (module == "bancos" && action %in% c("editar_movimiento_manual", "agregar_movimiento_manual"))
    return("bancos_manual_edit")
  # Stage 3 of the Bancos/Pasivos activity-logging extension (2026-09-03):
  # pasivos_log_audit() (R/pasivos_audit.R) already dual-writes every one of
  # its ~20 action types into this same app_audit log, with a consistent
  # metadata shape (target_kind, empresa, before, after) regardless of
  # action type -- so ONE generic before/after diff view (unlike Bancos'
  # per-action bespoke tables) covers all of them, rather than the previous
  # unlabeled unlist()-flattened blob the plain generic view produced for a
  # nested list.
  if (module == "pasivos") return("pasivos_diff")
  # Reporte activity logging (2026-09-04): "aplicar_filtros" carries the same
  # before/after shape as pasivos entries (arbitrary field set, no fixed
  # label map) -- reuses the same generic diff renderer rather than a
  # module-specific copy. Exports get their own small bespoke view since
  # they're a distinct kind of event (a document actually left the app),
  # not a settings change.
  if (module == "reporte" && action == "aplicar_filtros") return("reporte_filtros")
  if (module == "reporte" && action %in% c("exportar_html", "exportar_pdf")) return("reporte_export")
  # tier_config's before/after is a list of ~15-20 boolean permission flags
  # per tier -- same generic diff shape, same reuse (Grupo activity-logging
  # audit, 2026-09-04).
  if (module == "tiers" && action == "guardar_tier_config") return("tiers_config_diff")
  # T156: what the requisition's Historial tab would say, not a table dump.
  if (module == "requisiciones") return("requisiciones")
  "generic"
}

# T156: a module's name as people read it ("Requisiciones", not
# "requisiciones"), from the dictionary (tablas.actividad.modulos.<module>); a module
# without a name there shows as written. Never warns: tr() would.
audit_modulo_nombre <- function(module) {
  d <- tryCatch(i18n_dict(hd_idioma()), error = function(e) list())
  vapply(as.character(module), function(m) {
    if (is.na(m) || !nzchar(m)) return("")
    as.character(d[[paste0("tablas.actividad.modulos.", m)]] %||% m)
  }, "", USE.NAMES = FALSE)
}

# Choices of the Módulo filter: value = the module as stored, label = its
# name; sorted by name, "Todos" first.
audit_modulo_opciones <- function(mods) {
  mods <- unique(as.character(mods[!is.na(mods) & nzchar(mods)]))
  nom <- audit_modulo_nombre(mods)
  o <- order(tolower(nom))
  c(stats::setNames("Todos", tr("tablas.actividad.modulos.todos")), stats::setNames(mods[o], nom[o]))
}

# Parses one row's metadata JSON string back into a plain list. Never
# errors -- an unparseable/empty/NA value returns an empty list, same
# never-throw convention as pagos_generados_persistence.R's parse_pago_*().
.audit_parse_metadata <- function(metadata_json) {
  metadata_json <- metadata_json[1]
  if (is.null(metadata_json) || is.na(metadata_json) || !nzchar(metadata_json)) return(list())
  parsed <- tryCatch(jsonlite::fromJSON(metadata_json, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(parsed)) return(list())
  if (is.list(parsed)) parsed else as.list(parsed)
}

# Normalizes a payment-detail metadata field (the "pagos"/"cobros" array
# written by .pago_audit_detalle(), R/pagar_hoy_module.R) to a data frame
# with a fixed column set, regardless of whether it arrived as NULL, a
# single row, or many -- same defensive shape as
# pagos_generados_persistence.R's parse_pago_beneficiarios().
.audit_normalize_pagos <- function(x) {
  empty <- data.frame(parte = character(), documento = character(), importe = double(),
                      moneda = character(), cuenta_id = character(), fecha = character(),
                      stringsAsFactors = FALSE)
  if (is.null(x) || (is.list(x) && !length(x))) return(empty)
  df <- tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(empty)
  for (col in names(empty)) if (!col %in% names(df)) df[[col]] <- empty[[col]][NA_integer_]
  df[, names(empty), drop = FALSE]
}

# T104: each payment/collection confirmation's account as shown
# (cuenta_confirmacion_texto(), masked), in a column `cuenta_texto` (NA for
# any other row). The snapshot the log keeps since T104; for an older row, its
# cuenta_id in the catalog of the row's client as it is now -- read once per
# client: catalogo(cid) gives list(ctas, bancos), or NULL if it can't be read
# (then "No registrada" -- never a guess). Nothing is written.
.audit_con_cuentas <- function(df, catalogo) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  df$cuenta_texto <- NA_character_
  kind <- vapply(seq_len(nrow(df)), function(i) .audit_detail_kind(df$module[i], df$action[i]), character(1))
  pago <- which(kind %in% c("payment_pago", "payment_cobro"))
  if (!length(pago)) return(df)
  cache <- list()
  cid <- if ("client_id" %in% names(df)) as.character(df$client_id) else rep(NA_character_, nrow(df))
  cid[is.na(cid)] <- ""
  for (i in pago) {
    meta <- .audit_parse_metadata(df$metadata[i])
    cat_i <- NULL
    if (!is.list(meta$cuenta_origen) || !length(meta$cuenta_origen)) {
      if (is.null(cache[[paste0("c_", cid[i])]]))
        cache[[paste0("c_", cid[i])]] <- list(v = tryCatch(catalogo(cid[i]), error = function(e) NULL))
      cat_i <- cache[[paste0("c_", cid[i])]]$v
    }
    df$cuenta_texto[i] <- cuenta_confirmacion_texto(meta$cuenta_origen, meta$cuenta_id %||% NA_character_,
                                                    cat_i$ctas, cat_i$bancos)
    # A payment's row says its origin account in the description too (the
    # table and the PDF's table), as shown -- the stored text is untouched.
    if (identical(kind[i], "payment_pago"))
      df$description[i] <- tr("tablas.actividad.con_cuenta", descripcion = as.character(df$description[i] %||% ""),
                              cuenta = df$cuenta_texto[i])
  }
  df
}

# ── Per-kind detail bodies (tagList builders) ────────────────────────────────
.audit_detail_payment <- function(meta, key, label) {
  det    <- .audit_normalize_pagos(meta[[key]])
  fecha  <- meta$fecha_pago %||% meta$fecha_cobro %||% NA_character_
  header <- div(class = "mb-2 small",
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresa"), " ")),  meta$empresa   %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.moneda"), " ")),   meta$moneda    %||% ""),
    # T104: the account masked, never its id: the snapshot the log keeps, or
    # the id looked up by the viewer (.cuenta_texto), or "No registrada".
    tags$div(tags$strong(tr(if (identical(key, "cobros")) "tablas.actividad.cuenta_cobro" else "tablas.actividad.cuenta_origen"), " "),
             meta$.cuenta_texto %||% cuenta_confirmacion_texto(meta$cuenta_origen, meta$cuenta_id)),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.fecha"), " ")),    if (!is.na(fecha)) fecha else "")
  )
  if (!nrow(det)) {
    tagList(header, tags$p(class = "text-muted small",
                           tr("tablas.actividad.detalle.sin_detalle_de", que = tolower(label))))
  } else {
    tagList(header,
      tags$table(class = "table table-sm table-hover small",
        tags$thead(class = "table-light",
          tags$tr(tags$th(tr("tablas.actividad.detalle.col.socio")), tags$th(tr("tablas.actividad.detalle.col.documento")),
                  tags$th(class = "text-end", tr("tablas.actividad.detalle.col.importe")), tags$th(tr("tablas.actividad.detalle.col.moneda")))),
        tags$tbody(
          lapply(seq_len(nrow(det)), function(i)
            tags$tr(
              tags$td(det$parte[i]),
              tags$td(det$documento[i]),
              tags$td(class = "text-end",
                      monto_moneda(det$importe[i], det$moneda[i], codigo = FALSE)),
              tags$td(det$moneda[i])
            ))
        )
      )
    )
  }
}

.audit_detail_policy <- function(meta) {
  pol_names <- meta$policy_names %||% character(0)
  partes    <- meta$partes       %||% character(0)
  tagList(
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.politicas"), " ")),
             if (length(pol_names)) paste(pol_names, collapse = ", ") else "—"),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.documentos_calculados"), " ")), as.character(meta$n_moves %||% "")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.socios"), " ")),
             if (length(partes)) paste(partes, collapse = ", ") else "—")
  )
}

# Follow-up (2026-08-27): Calendario's cash flow export -- PDF, Word, and
# Excel all now log here (module="cashflow_export"; PDF already did, Word/
# Excel were dual-writing only to "Ver archivos de pago", never to this
# general log). Basic info only, matching .audit_detail_policy()'s level of
# detail above -- there's no beneficiary/bank-level data in a cash flow
# report the way there is for a payment file, so a full receipt-style view
# isn't warranted here.
# Keys of the dictionary, translated where shown.
.CF_IC_LABELS <- c(exclude = "tablas.actividad.detalle.ic.sin",
                   include = "tablas.actividad.detalle.ic.con",
                   only    = "tablas.actividad.detalle.ic.solo")
.CF_FORMATO_LABELS <- c(pdf = "PDF", word = "Word", excel = "Excel")

.audit_detail_cashflow_export <- function(meta) {
  empresas <- meta$empresas %||% character(0)
  ic_lbl   <- unname(.CF_IC_LABELS[as.character(meta$ic_mode %||% "")])
  fmt_lbl  <- unname(.CF_FORMATO_LABELS[as.character(meta$formato %||% "")])
  tagList(
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.rango"), " ")),
             sprintf("%s — %s", meta$date_from %||% "—", meta$date_to %||% "—")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresas"), " ")),
             if (length(empresas)) paste(empresas, collapse = ", ") else "—"),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.intercompania"), " ")), if (is.na(ic_lbl)) (meta$ic_mode %||% "—") else tr(ic_lbl)),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.modo_moneda"), " ")), meta$currency_mode %||% "—"),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.formato"), " ")), if (is.na(fmt_lbl)) (meta$formato %||% "—") else fmt_lbl)
  )
}

# Normalizes the "beneficiarios" metadata field written by
# .log_pago_generado() (R/pagar_hoy_module.R) -- same defensive shape as
# .audit_normalize_pagos(), different column set (this is a bank-transfer
# beneficiary, not an invoice).
.audit_normalize_beneficiarios <- function(x) {
  empty <- data.frame(alias = character(), clabe = character(), banco = character(),
                      importe = double(), concepto = character(), stringsAsFactors = FALSE)
  if (is.null(x) || (is.list(x) && !length(x))) return(empty)
  # A list of lists (one per beneficiary, before any JSON round trip) is ROWS:
  # as.data.frame() took each as a column and kept one row. bind_rows() reads
  # both shapes alike, as .audit_normalize_bancos_rows() below (T59).
  df <- tryCatch(as.data.frame(dplyr::bind_rows(x), stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(empty)
  for (col in names(empty)) if (!col %in% names(df)) df[[col]] <- empty[[col]][NA_integer_]
  df[, names(empty), drop = FALSE]
}

# Stage 4 of the Actividad audit overhaul (2026-08-26): a bank payment file
# (PPL) generation -- real CLABEs, real transfer instructions -- gets its own
# bespoke view, matching what R/pagos_audit_viewer_module.R already shows
# (and reusing its own mask_clabe() for consistency): full beneficiary
# breakdown, CLABE masked to its last 4 digits, plus origin account/bank.
# Shared beneficiary table -- one payment file's worth of rows, CLABE always
# masked. Used both by the single-file view and, per bundled file, by the
# ZIP/bulk aggregate view below.
.audit_beneficiarios_table <- function(det, moneda = NA_character_) {
  if (!nrow(det)) return(tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_beneficiarios")))
  tags$table(class = "table table-sm table-hover small",
    tags$thead(class = "table-light",
      tags$tr(tags$th(tr("tablas.actividad.detalle.col.beneficiario")), tags$th(tr("tablas.actividad.detalle.col.clabe")), tags$th(tr("tablas.actividad.detalle.col.banco")),
              tags$th(class = "text-end", tr("tablas.actividad.detalle.col.importe")), tags$th(tr("tablas.actividad.detalle.col.concepto")))),
    tags$tbody(
      lapply(seq_len(nrow(det)), function(i)
        tags$tr(
          tags$td(det$alias[i]),
          tags$td(mask_clabe(det$clabe[i])),
          tags$td(det$banco[i]),
          tags$td(class = "text-end",
                  monto_moneda(det$importe[i], moneda, codigo = FALSE)),
          tags$td(det$concepto[i])
        ))
    )
  )
}

.audit_detail_payment_file <- function(meta) {
  det <- .audit_normalize_beneficiarios(meta$beneficiarios)
  source_label <- switch(as.character(meta$source %||% ""),
                         individual = tr("tablas.actividad.detalle.origen_individual"), zip_bulk = tr("tablas.actividad.detalle.origen_zip"),
                         as.character(meta$source %||% "—"))
  header <- div(class = "mb-2 small",
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresa"), " ")), meta$empresa %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.moneda"), " ")), meta$moneda %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.cuenta_origen"), " ")), meta$cuenta_origen %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.banco_origen"), " ")), meta$banco_origen %||% "—"),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.total"), " ")),
             monto_moneda(as.numeric(meta$total %||% NA), meta$moneda %||% NA_character_),
             " ", tr("tablas.actividad.detalle.n_pagos", n = as.character(meta$n_pagos %||% nrow(det)))),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.origen"), " ")), source_label),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.archivo"), " ")), meta$archivo %||% "")
  )
  if (!nrow(det)) {
    tagList(header, .audit_beneficiarios_table(det, meta$moneda %||% NA_character_))
  } else {
    tagList(header,
      tags$p(class = "small text-muted mb-1", icon("circle-info"),
             " ", tr("tablas.actividad.detalle.enmascaradas")),
      .audit_beneficiarios_table(det, meta$moneda %||% NA_character_)
    )
  }
}

# Stage 4 follow-up (2026-08-27): the "Descargar todos" bulk/ZIP action's
# aggregate entry -- one summary header for the whole click, then every
# bundled file's own full beneficiary detail (same information density as a
# single-company download, per Mouse's explicit ask), not just a file count.
# A ZIP's "Total general", one total per currency from its files (each has
# its own total and moneda): "1,000.00 MXN · 50.00 USD". The stored
# total_general added the files' totals whatever their currency, so it is
# never shown. A record whose files don't all say their total and currency
# shows "—", never a mixed sum (T55c; the integrator's conditions).
.audit_zip_total_por_moneda <- function(archivos_list) {
  if (!length(archivos_list)) return("—")
  tot <- suppressWarnings(as.numeric(vapply(archivos_list, function(a) as.character(a$total %||% NA)[1], "")))
  mon <- toupper(trimws(vapply(archivos_list, function(a) as.character(a$moneda %||% NA)[1], "")))
  if (anyNA(tot) || anyNA(mon) || !all(nzchar(mon))) return("—")
  montos_por_moneda(tot, mon)
}

.audit_detail_payment_file_zip <- function(meta) {
  archivos <- meta$archivos
  archivos_list <- if (is.data.frame(archivos))
    lapply(seq_len(nrow(archivos)), function(i) as.list(archivos[i, , drop = FALSE]))
  else if (is.list(archivos)) archivos
  else list()

  header <- div(class = "mb-3 small",
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.archivos_generados"), " ")), as.character(meta$n_archivos %||% length(archivos_list))),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresas"), " ")),
             paste(meta$empresas %||% character(0), collapse = ", ")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.pagos_totales"), " ")), as.character(meta$n_pagos_total %||% "")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.total_general"), " ")), .audit_zip_total_por_moneda(archivos_list))
  )

  if (!length(archivos_list))
    return(tagList(header, tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_archivos"))))

  blocks <- lapply(seq_along(archivos_list), function(i) {
    a   <- archivos_list[[i]]
    det <- .audit_normalize_beneficiarios(a$beneficiarios)
    tagList(
      tags$hr(),
      tags$div(class = "small fw-semibold mb-1",
               tr("tablas.actividad.detalle.archivo_n", i = as.character(i), n = as.character(length(archivos_list)),
                  empresa = a$empresa %||% "", moneda = a$moneda %||% "")),
      div(class = "mb-1 small",
        tags$div(tags$strong(paste0(tr("tablas.actividad.cuenta_origen"), " ")), a$cuenta_origen %||% "",
                 " · ", tags$strong(paste0(tr("tablas.actividad.detalle.campo.banco"), " ")), a$banco_origen %||% "—"),
        tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.total"), " ")),
                 monto_moneda(as.numeric(a$total %||% NA), a$moneda %||% NA_character_),
                 " ", tr("tablas.actividad.detalle.n_pagos", n = as.character(a$n_pagos %||% nrow(det)))),
        tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.archivo"), " ")), a$archivo %||% "")
      ),
      .audit_beneficiarios_table(det, a$moneda %||% NA_character_)
    )
  })

  tagList(
    header,
    tags$p(class = "small text-muted mb-1", icon("circle-info"),
           " ", tr("tablas.actividad.detalle.enmascaradas_zip")),
    blocks
  )
}

.audit_detail_login <- function(meta) {
  tagList(
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.usuario"), " ")), meta$user %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.nivel"), " ")), meta$tier %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.personal_hopdesk"), " ")), tr(if (isTRUE(meta$is_staff)) "tablas.actividad.detalle.si" else "tablas.actividad.detalle.no"))
  )
}

.audit_detail_logout <- function(meta) {
  dur_val <- suppressWarnings(as.numeric(meta$duration_seconds %||% NA_real_))
  tagList(
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.usuario"), " ")), meta$user %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.duracion_activa"), " ")),
             if (!is.na(dur_val)) format_session_duration(dur_val) else tr("tablas.actividad.detalle.desconocida")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.inicio_sesion"), " ")), meta$login_ts  %||% tr("tablas.actividad.detalle.desconocido")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.cierre_sesion"), " ")), meta$logout_ts %||% "")
  )
}

# Normalizes the "rows" metadata field written by
# .bancos_audit_rows_summary() (R/bancos_persistence.R) -- same defensive
# shape as .audit_normalize_pagos()/.audit_normalize_beneficiarios().
.audit_normalize_bancos_rows <- function(x) {
  empty <- data.frame(fecha = character(), parte = character(), concepto = character(),
                      tipo = character(), cargo = double(), abono = double(),
                      stringsAsFactors = FALSE)
  if (is.null(x) || (is.list(x) && !length(x))) return(empty)
  # x arrives as a proper data.frame when it round-tripped through
  # jsonlite::fromJSON(simplifyVector = TRUE) (the real popup path -- a JSON
  # array of objects auto-simplifies to a data.frame there), but as a plain
  # list-of-lists when a caller (e.g. a test) hands it over directly without
  # that round trip. as.data.frame() on a list-of-lists treats each element
  # as a COLUMN, not a row -- dplyr::bind_rows() handles both shapes alike.
  df <- tryCatch(dplyr::bind_rows(x), error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(empty)
  for (col in names(empty)) if (!col %in% names(df)) df[[col]] <- empty[[col]][NA_integer_]
  df[, names(empty), drop = FALSE]
}

.audit_detail_bancos_movimientos <- function(meta) {
  det     <- .audit_normalize_bancos_rows(meta$rows)
  n_total <- suppressWarnings(as.integer(meta$n_total %||% nrow(det)))
  header  <- if (isTRUE(meta$truncated))
    tags$p(class = "small text-muted mb-1", icon("circle-info"),
           " ", tr("tablas.actividad.detalle.primeros", n = as.character(nrow(det)), total = as.character(n_total)))
  else NULL
  if (!nrow(det)) {
    tagList(header, tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_movimientos")))
  } else {
    tagList(header,
      tags$table(class = "table table-sm table-hover small",
        tags$thead(class = "table-light",
          tags$tr(tags$th(tr("tablas.actividad.detalle.col.fecha")), tags$th(tr("tablas.actividad.detalle.col.parte")), tags$th(tr("tablas.actividad.detalle.col.concepto")), tags$th(tr("tablas.actividad.detalle.col.tipo")),
                  tags$th(class = "text-end", tr("tablas.actividad.detalle.col.cargo")), tags$th(class = "text-end", tr("tablas.actividad.detalle.col.abono")))),
        tags$tbody(
          lapply(seq_len(nrow(det)), function(i)
            tags$tr(
              tags$td(det$fecha[i]),
              tags$td(det$parte[i]),
              tags$td(det$concepto[i]),
              tags$td(det$tipo[i]),
              tags$td(class = "text-end",
                      if (isTRUE(det$cargo[i] > 0)) monto_moneda(det$cargo[i], NA_character_) else ""),
              tags$td(class = "text-end",
                      if (isTRUE(det$abono[i] > 0)) monto_moneda(det$abono[i], NA_character_) else "")
            ))
        )
      )
    )
  }
}

# editar_movimiento_manual carries before/after (a genuine edit diff);
# agregar_movimiento_manual has no "before" (there's nothing to diff against)
# -- shown as a flat summary of the new row's fields instead.
.audit_detail_bancos_manual_edit <- function(meta) {
  after <- meta$after
  if (is.null(after)) {
    return(tagList(
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.cuenta"), " ")), meta$cuenta_id %||% ""),
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.tipo"), " ")), meta$tipo %||% ""),
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.cargo"), " ")), monto_moneda(as.numeric(meta$cargo %||% 0), NA_character_)),
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.abono"), " ")), monto_moneda(as.numeric(meta$abono %||% 0), NA_character_))
    ))
  }
  before <- meta$before %||% list()
  fields <- c(cuenta_id = "cuenta", fecha = "fecha", tipo = "tipo", parte = "parte",
             concepto = "concepto", cargo = "cargo", abono = "abono", notas = "notas")
  fields[] <- vapply(fields, function(k) tr(paste0("tablas.actividad.detalle.col.", k)), "")
  rows <- Filter(Negate(is.null), lapply(names(fields), function(f) {
    b <- before[[f]]; a <- after[[f]]
    b_s <- if (is.null(b) || is.na(b)) "" else as.character(b)
    a_s <- if (is.null(a) || is.na(a)) "" else as.character(a)
    if (identical(b_s, a_s)) return(NULL)
    tags$tr(tags$td(fields[[f]]), tags$td(b_s), tags$td(a_s))
  }))
  if (!length(rows))
    return(tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_cambios")))
  tags$table(class = "table table-sm table-hover small",
    tags$thead(class = "table-light", tags$tr(tags$th(tr("tablas.actividad.req.campo")), tags$th(tr("tablas.actividad.req.antes")), tags$th(tr("tablas.actividad.req.despues")))),
    tags$tbody(rows)
  )
}

# Every pasivos_log_audit() call passes the same metadata shape
# (target_kind, empresa, before, after) regardless of its ~20 action types,
# whose before/after field sets are themselves wildly heterogeneous
# (a liability's ~40 columns vs. a provision's ~20 vs. an estimate's 5) --
# so this renders a generic, field-agnostic before/after diff (only
# CHANGED fields, like .audit_detail_bancos_manual_edit() but without a
# fixed field-label map), rather than one bespoke view per action type.
# Reused as-is (not a copy) by the "reporte" module's aplicar_filtros action
# (Stage: Reporte/Grupo activity logging, 2026-09-04) -- same shape
# (before/after, arbitrary field set), same need, no reason for a second
# implementation. Named generically for that reason, not after either
# module.
.audit_generic_fmt_val <- function(v) {
  if (is.null(v)) return("")
  if (is.list(v)) return(paste(unlist(v), collapse = ", "))
  if (!length(v)) return("")
  if (length(v) == 1 && is.na(v)) return("")
  paste(as.character(v), collapse = ", ")
}

.audit_detail_generic_diff <- function(meta) {
  target_kind <- as.character(meta$target_kind %||% "")
  empresa     <- as.character(meta$empresa %||% "")
  header <- div(class = "mb-2 small",
    if (nzchar(target_kind)) tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.tipo"), " ")), target_kind) else NULL,
    if (nzchar(empresa) && !identical(empresa, "NA")) tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresa"), " ")), empresa) else NULL
  )
  before <- meta$before
  after  <- meta$after

  # "id" duplicates the target row's own id, already shown one line above as
  # "ID destino" (target_id) in the modal's common header -- every
  # liability/provision row's before/after carries it (schema PK), so
  # without this it appeared as a redundant, uninformative diff row on
  # nearly every liability/provision entry (found while probing this
  # renderer against a real liability row, not a hand-simplified test list).
  before <- before[setdiff(names(before), "id")]
  after  <- after[setdiff(names(after), "id")]

  if (is.null(before)) {
    if (!length(after))
      return(tagList(header, tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_detalle"))))
    rows <- lapply(names(after), function(k)
      tags$tr(tags$td(class = "fw-semibold", k), tags$td(.audit_generic_fmt_val(after[[k]]))))
    return(tagList(header, tags$table(class = "table table-sm small", tags$tbody(rows))))
  }

  all_fields <- union(names(before), names(after))
  diff_rows <- Filter(Negate(is.null), lapply(all_fields, function(f) {
    b <- .audit_generic_fmt_val(before[[f]])
    a <- .audit_generic_fmt_val(after[[f]])
    if (identical(b, a)) return(NULL)
    tags$tr(tags$td(f), tags$td(b), tags$td(a))
  }))
  if (!length(diff_rows))
    return(tagList(header, tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_cambios"))))
  tagList(header,
    tags$table(class = "table table-sm table-hover small",
      tags$thead(class = "table-light", tags$tr(tags$th(tr("tablas.actividad.req.campo")), tags$th(tr("tablas.actividad.req.antes")), tags$th(tr("tablas.actividad.req.despues")))),
      tags$tbody(diff_rows)
    )
  )
}

# Reporte export (.log_reporte_export(), R/reporte_module.R) -- a financial
# summary report actually left the app as a file, so this gets its own
# small view (format, coverage, totals) rather than the generic diff -- an
# export has no "before", it's a one-shot event, not a state change.
# A report's balances as logged, one total per currency (saldo_por_moneda,
# T55c). An earlier record only has total_saldo, a sum of every account
# whatever its currency: it is never shown as a figure.
.audit_saldo_por_moneda <- function(meta) {
  s <- meta$saldo_por_moneda
  if (is.null(s) || !length(s)) return(tr("comun.bitacora.saldo_no_disponible"))
  v <- suppressWarnings(as.numeric(unlist(s)))
  m <- names(unlist(s))
  if (is.null(m) || anyNA(v) || !all(nzchar(m))) return(tr("comun.bitacora.saldo_no_disponible"))
  montos_por_moneda(v, m)
}

.audit_detail_reporte_export <- function(meta) {
  empresas <- meta$empresas %||% character(0)
  tagList(
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.formato"), " ")), toupper(as.character(meta$formato %||% ""))),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.rango"), " ")),
             sprintf("%s — %s", meta$desde %||% "—", meta$hasta %||% "—")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.empresas"), " ")),
             if (length(empresas)) paste(empresas, collapse = ", ") else "—"),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.cuentas_incluidas"), " ")), as.character(meta$n_cuentas %||% "")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.saldo_total"), " ")), .audit_saldo_por_moneda(meta)),
    if (!is.null(meta$nota) && !is.na(meta$nota) && nzchar(meta$nota %||% ""))
      tags$div(class = "text-muted small mt-1", icon("circle-info"), " ", meta$nota)
    else NULL
  )
}

# Generic fallback -- covers every module/action this popup has no bespoke
# view for, as a plain key/value dump of its metadata. Same shape as
# pagos_audit_viewer_module.R's non-"pago_ppl" detail rendering.
# T156: a Requisiciones entry as its Historial tab tells it: who did what to
# which requisitions (folio), and for a decision the stage before and after
# and the comment; a refused attempt says so. Then what changed, field by
# field. Rows from before T156 (no folios) show their ids.
.REQ_DETALLE_CAMPOS_OCULTOS <- c("actualizado", "actualizado_por", "id")
.audit_detail_requisiciones <- function(meta, row = NULL) {
  accion <- as.character(row$action[1] %||% NA_character_)
  quien  <- as.character(row$user[1] %||% "")
  mapa <- get0(".REQ_ACCION_DE_LOG", ifnotfound = character())
  hist <- if (!is.na(accion) && accion %in% names(mapa)) unname(mapa[[accion]]) else NA_character_
  txt <- function(k, ...) tryCatch(tr(k, ...), warning = function(w) NA_character_, error = function(e) NA_character_)
  folios <- unlist(meta$folios %||% list())
  ids <- unlist(meta$ids %||% list())
  cuales <- if (length(folios)) folios else if (length(ids)) substr(ids, 1L, 8L) else character()
  frase <- if (identical(accion, "intento_rechazado_requisicion")) {
    txt("tablas.actividad.req.intento", accion = txt(paste0("requisiciones.log.verbo.", meta$decision %||% "")) %||% "")
  } else if (!is.na(hist)) txt(paste0("requisiciones.historial.", hist)) else NA_character_
  lineas <- list(
    if (!is.na(frase %||% NA_character_))
      tags$p(class = "mb-1", tags$strong(quien), " ", frase,
             if (length(cuales)) tagList(" \u2014 ", paste(cuales, collapse = ", "))),
    if (!is.null(meta$etapa_antes) && !is.null(meta$etapa_despues))
      tags$div(tags$strong(tr("tablas.actividad.req.etapa"), " "),
               tryCatch(requisiciones_etapa_nombre(meta$etapa_antes), error = function(e) meta$etapa_antes),
               " \u2192 ",
               tryCatch(requisiciones_etapa_nombre(meta$etapa_despues), error = function(e) meta$etapa_despues)),
    if (length(unlist(meta$comentario)) && !is.na(unlist(meta$comentario)[1]))
      tags$div(tags$strong(tr("tablas.actividad.req.comentario"), " "),
               tags$span(style = "white-space: pre-wrap;", unlist(meta$comentario)[1])),
    if (identical(accion, "intento_rechazado_requisicion"))
      tags$div(tags$strong(tr("tablas.actividad.req.resultado"), " "), tr("tablas.actividad.req.rechazado_sin_permiso",
               permiso = tryCatch(permiso_nombre(meta$permiso), error = function(e) meta$permiso %||% ""))),
    if (!is.null(meta$nombre) && !is.na(unlist(meta$nombre)[1]))
      tags$div(tags$strong(tr("tablas.actividad.req.archivo"), " "), unlist(meta$nombre)[1]))
  # Field by field, for the requisitions whose row changed.
  camb <- meta$cambio$cambiadas %||% list()
  filas <- list()
  for (rid in names(camb)) for (col in setdiff(names(camb[[rid]]), .REQ_DETALLE_CAMPOS_OCULTOS)) {
    v <- camb[[rid]][[col]]
    filas[[length(filas) + 1L]] <- tags$tr(tags$td(col),
      tags$td(paste(unlist(v$antes), collapse = ", ")), tags$td(paste(unlist(v$despues), collapse = ", ")))
  }
  tabla <- if (length(filas)) tags$table(class = "table table-sm small mt-2",
    tags$thead(tags$tr(tags$th(tr("tablas.actividad.req.campo")), tags$th(tr("tablas.actividad.req.antes")),
                       tags$th(tr("tablas.actividad.req.despues")))),
    tags$tbody(filas))
  lineas <- Filter(Negate(is.null), lineas)
  if (!length(lineas) && is.null(tabla)) return(.audit_detail_generic(meta))
  div(class = "small", lineas, tabla)
}

.audit_detail_generic <- function(meta) {
  if (!length(meta)) return(tags$p(class = "text-muted small", tr("tablas.actividad.detalle.sin_detalle")))
  tags$table(class = "table table-sm small",
    tags$tbody(
      lapply(names(meta), function(k)
        tags$tr(tags$td(class = "fw-semibold", k),
                tags$td(paste(unlist(meta[[k]]), collapse = ", "))))
    )
  )
}

# Assembles the full modal body for one raw audit row (a 1-row slice of
# read_audit_log_scoped()'s output -- NOT the formatted display data.frame).
# mode: "own_client" | "multi_client" -- multi_client also shows which client
# the row belongs to, since Bitácora Global spans several.
.audit_detail_modal_body <- function(row, mode = "own_client") {
  meta <- .audit_parse_metadata(row$metadata[1])
  if ("cuenta_texto" %in% names(row) && !is.na(row$cuenta_texto[1])) meta$.cuenta_texto <- row$cuenta_texto[1]   # T104
  kind <- .audit_detail_kind(row$module[1], row$action[1])
  target_id <- row$target_id[1]
  common <- div(class = "mb-3 small",
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.usuario"), " ")), row$user[1] %||% ""),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.fecha"), " ")), format(as.POSIXct(row$ts[1]), "%d/%m/%Y %H:%M:%S")),
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.modulo"), " ")), audit_modulo_nombre(row$module[1] %||% "")),   # T156
    tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.accion"), " ")), row$action[1] %||% ""),
    # Whole, as written: the table cuts a long one (T10). Not in the PDF's
    # inline blocks (.audit_detail_body_by_kind), whose row already shows it.
    if ("description" %in% names(row) && !is.na(row$description[1]) && nzchar(row$description[1]))
      tags$div(tags$strong(tr("tablas.actividad.detalle_descripcion"), " "),
               tags$span(style = "white-space: pre-wrap; word-break: break-word;", row$description[1])),
    if (identical(mode, "multi_client") && "client_id" %in% names(row))
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.cliente"), " ")), row$client_id[1] %||% ""),
    if (!is.na(target_id) && nzchar(target_id %||% ""))
      tags$div(tags$strong(paste0(tr("tablas.actividad.detalle.campo.id_destino"), " ")), target_id)
  )
  tagList(common, .audit_detail_body_by_kind(kind, meta, row))
}

# The type-specific body alone, without the "common" header (Usuario/Fecha/
# Módulo/Acción/Cliente/ID destino) -- factored out so Stage 3's PDF export
# can reuse the exact same bespoke/generic renderers for each entry's inline
# detail block without repeating fields the PDF's table row already shows.
.audit_detail_body_by_kind <- function(kind, meta, row = NULL) {
  switch(kind,
    requisiciones = .audit_detail_requisiciones(meta, row),
    payment_pago  = .audit_detail_payment(meta, "pagos",  tr("tablas.actividad.detalle.pagos")),
    payment_cobro = .audit_detail_payment(meta, "cobros", tr("tablas.actividad.detalle.cobros")),
    payment_file  = .audit_detail_payment_file(meta),
    payment_file_zip = .audit_detail_payment_file_zip(meta),
    cashflow_export = .audit_detail_cashflow_export(meta),
    policy        = .audit_detail_policy(meta),
    login         = .audit_detail_login(meta),
    logout        = .audit_detail_logout(meta),
    bancos_movimientos = .audit_detail_bancos_movimientos(meta),
    bancos_manual_edit  = .audit_detail_bancos_manual_edit(meta),
    pasivos_diff  = .audit_detail_generic_diff(meta),
    reporte_filtros = .audit_detail_generic_diff(meta),
    tiers_config_diff = .audit_detail_generic_diff(meta),
    reporte_export  = .audit_detail_reporte_export(meta),
    .audit_detail_generic(meta)
  )
}

# =============================================================================
# Stage 3 of the Actividad audit overhaul (2026-08-26): PDF export of the
# currently filtered log, segmented into one section per Módulo for
# readability, each containing BOTH a compact table (exactly what's on
# screen) AND, per entry, the same bespoke/generic detail body Stage 2's
# popup shows -- an auditor working from a printed/downloaded copy sees
# everything a live click would have shown, with nothing left one click
# away. Modeled on R/cashflow_export_module.R's generate_cashflow_html_doc()
# + pagedown::chrome_print() pattern (the proven "export button" this
# feature was asked to learn from), and on
# R/pagos_generados_persistence.R's "Generado automáticamente por HopDesk a
# partir de un registro permanente e inmutable" authenticity footer for the
# same "this is an official, untampered document" framing here. No image
# logo exists in the repo yet (confirmed while scoping this stage) -- Mouse's
# explicit call: a text wordmark header for now, swap in a real logo image
# later without changing this structure.
#
# generate_audit_log_html_doc() is a PLAIN function (no reactives/session) --
# same design as generate_cashflow_html_doc() -- so it's directly unit-
# testable (tests/test_activity_stage3_pdf_export.R) without pagedown/Chrome
# even being installed; only the downloadHandler wiring below needs those.
# =============================================================================

# TEMA 6-3: the colours are {{rol}} marks that tema_pintar() resolves for the
# theme of the session that exports (Clásico keeps today's values through its
# legacy tokens). Both PDFs (Actividad and Archivos de pago) paint it with
# tema_pintar(.AUDIT_PDF_CSS, tema).
.AUDIT_PDF_CSS <- "
  @page { size: A4 portrait; margin: 1.5cm 1.4cm; }
  body { font-family: 'Lato', system-ui, sans-serif; font-size: 9pt; margin: 0; color:{{leg-texto-222222}}; }
  .pb { page-break-before: always; }
  .cover { text-align:center; padding: 60px 50px 30px; }
  .cover .wordmark { font-size:30pt; font-weight:bold; letter-spacing:2px; color:{{encabezado}}; }
  .cover h1 { font-size:16pt; color:{{encabezado}}; font-weight:bold; margin:6px 0 4px; }
  .cover h2 { font-size:11pt; color:{{leg-texto-444444}}; font-weight:normal; margin:0 0 20px; }
  .meta-tbl { width:100%; border-collapse:collapse; font-size:9pt; margin:16px auto; max-width:520px; }
  .meta-tbl td { padding:3px 8px; border-bottom:1px solid {{leg-borde-e0e0e0}}; }
  .meta-tbl .k { text-align:right; font-weight:bold; color:{{leg-texto-333333}}; width:42%; }
  .meta-tbl .v { text-align:left; }
  .conf { font-size:8pt; font-style:italic; color:{{leg-texto-tenue-888888}}; margin-top:24px; }
  .sec-hdr { background:{{encabezado}}; color:{{encabezado-texto}}; font-weight:bold; font-size:10pt; padding:5px 10px; margin: 16px 0 6px; }
  table.audit-tbl { width:100%; border-collapse:collapse; font-size:8pt; margin-bottom:10px; table-layout:fixed; }
  table.audit-tbl th, table.audit-tbl td { border:1px solid {{borde-fuerte}}; padding:3px 5px; text-align:left;
                                           word-wrap:break-word; overflow-wrap:break-word; }
  table.audit-tbl th { background:{{leg-superficie-2-f2f2f2}}; }
  .entry-card { border:1px solid {{leg-borde-dddddd}}; border-radius:3px; padding:6px 8px; margin-bottom:6px; font-size:8.5pt; }
  .entry-card .ehdr { font-weight:bold; color:{{encabezado}}; margin-bottom:2px; }
  .entry-card .edesc { margin-bottom:4px; }
  .entry-card table { width:100%; border-collapse:collapse; font-size:8pt; margin-top:2px; }
  .entry-card table th, .entry-card table td { border:1px solid {{leg-borde-dddddd}}; padding:2px 4px; }
  .no-data { text-align:center; font-style:italic; color:{{leg-texto-tenue-888888}}; padding:10px; }
  .footer-note { font-size:7.5pt; color:{{leg-texto-tenue-888888}}; margin-top:6px; }
"

# Per-módulo entry counts, in alphabetical módulo order -- a stable,
# predictable order for a document meant to be compared run-over-run (unlike
# "most active first", which would reorder sections between two exports of
# overlapping ranges just because volume shifted).
.audit_module_summary <- function(df) {
  if (is.null(df) || !nrow(df)) return(data.frame(module = character(), n = integer()))
  mods <- ifelse(is.na(df$module) | !nzchar(df$module), tr("tablas.actividad.pdf.sin_modulo"), df$module)
  tab  <- sort(table(mods))
  data.frame(module = names(tab), n = as.integer(tab), stringsAsFactors = FALSE)[
    order(names(tab)), , drop = FALSE]
}

# One entry's "card": the same info its table row shows (Hora/Usuario/Acción/
# Descripción/ID destino) plus its Stage-2 detail body -- Módulo is omitted
# here since it's already this section's own header.
.audit_pdf_entry_card <- function(row) {
  meta <- .audit_parse_metadata(row$metadata[1])
  if ("cuenta_texto" %in% names(row) && !is.na(row$cuenta_texto[1])) meta$.cuenta_texto <- row$cuenta_texto[1]   # T104
  kind <- .audit_detail_kind(row$module[1], row$action[1])
  target_id <- row$target_id[1]
  tags$div(class = "entry-card",
    tags$div(class = "ehdr",
             sprintf("%s · %s · %s", format(as.POSIXct(row$ts[1]), "%d/%m/%Y %H:%M:%S"),
                     row$user[1] %||% "", row$action[1] %||% "")),
    tags$div(class = "edesc", row$description[1] %||% ""),
    if (!is.na(target_id) && nzchar(target_id %||% ""))
      tags$div(class = "edesc", tags$strong(paste0(tr("tablas.actividad.detalle.campo.id_destino"), " ")), target_id),
    .audit_detail_body_by_kind(kind, meta, row)
  )
}

# Builds the full printable HTML document for the currently filtered log and
# writes it to a temp file (same return convention as
# generate_cashflow_html_doc()). export_df: the RAW rows as returned by
# read_audit_log_scoped()/filtered() (ts/user/module/action/description/
# target_id/metadata/client_id) -- NOT the display-formatted data.frame.
# meta_info: list(generated_by, date_from, date_to, modulo_filter,
#   accion_filter, usuario_filter, client_label, mode).
generate_audit_log_html_doc <- function(export_df, meta_info = list(), tema = NULL) {
  df <- export_df
  if (is.null(df) || !is.data.frame(df)) df <- .APP_AUDIT_SCHEMA()
  df <- df[order(
    ifelse(is.na(df$module), "", df$module),
    df$ts, method = "radix", decreasing = c(FALSE, TRUE)
  ), , drop = FALSE]

  # "Todos" is the filters' value for all (never shown as is): its label is translated.
  todos <- tr("tablas.actividad.modulos.todos")
  fmt_filter <- function(x) if (is.null(x) || identical(x, "Todos") || !nzchar(x %||% "")) todos else x
  meta_rows <- list(
    c(tr("tablas.actividad.pdf.rango"), sprintf("%s — %s",
      format(as.POSIXct(meta_info$date_from %||% Sys.time()), "%d/%m/%Y %H:%M"),
      format(as.POSIXct(meta_info$date_to   %||% Sys.time()), "%d/%m/%Y %H:%M"))),
    c(tr("tablas.actividad.pdf.filtro_modulo"),  fmt_filter(meta_info$modulo_filter)),
    c(tr("tablas.actividad.pdf.filtro_accion"),  fmt_filter(meta_info$accion_filter)),
    c(tr("tablas.actividad.pdf.filtro_usuario"), if (nzchar(meta_info$usuario_filter %||% "")) meta_info$usuario_filter else todos),
    c(tr("tablas.actividad.cliente"),            meta_info$client_label %||% "—"),
    c(tr("tablas.actividad.pdf.generado_por"),   meta_info$generated_by %||% "—"),
    c(tr("tablas.actividad.pdf.fecha_generacion"), format(Sys.time(), "%d/%m/%Y %H:%M:%S")),
    c(tr("tablas.actividad.pdf.total_entradas"), as.character(nrow(df)))
  )
  meta_html <- tags$table(class = "meta-tbl",
    lapply(meta_rows, function(r) tags$tr(tags$td(class = "k", r[1]), tags$td(class = "v", r[2]))))

  summ <- .audit_module_summary(df)
  summary_html <- if (!nrow(summ)) NULL else
    tags$table(class = "audit-tbl", style = "max-width:520px; margin:10px auto;",
      tags$thead(tags$tr(tags$th(tr("tablas.actividad.modulo")), tags$th(tr("tablas.actividad.detalle.col.entradas")))),
      tags$tbody(lapply(seq_len(nrow(summ)), function(i)
        tags$tr(tags$td(summ$module[i]), tags$td(as.character(summ$n[i]))))))

  cover <- tags$div(class = "cover pb",
    tags$div(class = "wordmark", "HOPDESK"),
    tags$h1(tr("tablas.actividad.pdf.titulo")),
    tags$h2(tr("tablas.actividad.pdf.subtitulo")),
    meta_html,
    summary_html,
    tags$div(class = "conf",
      tr("tablas.actividad.pdf.nota"))
  )

  sin_modulo <- tr("tablas.actividad.pdf.sin_modulo")
  mods <- unique(ifelse(is.na(df$module) | !nzchar(df$module), sin_modulo, df$module))
  mods <- sort(mods)
  sections <- lapply(mods, function(m) {
    sub <- df[ifelse(is.na(df$module) | !nzchar(df$module), sin_modulo, df$module) == m, , drop = FALSE]
    quick_tbl <- tags$table(class = "audit-tbl",
      tags$colgroup(tags$col(style="width:15%"), tags$col(style="width:12%"),
                    tags$col(style="width:16%"), tags$col(style="width:42%"), tags$col(style="width:15%")),
      tags$thead(tags$tr(tags$th(tr("tablas.actividad.hora")), tags$th(tr("tablas.actividad.usuario")), tags$th(tr("tablas.actividad.accion")),
                         tags$th(tr("tablas.actividad.descripcion")), tags$th(tr("tablas.actividad.id_destino")))),
      tags$tbody(lapply(seq_len(nrow(sub)), function(i)
        tags$tr(
          tags$td(format(as.POSIXct(sub$ts[i]), "%d/%m/%Y %H:%M:%S")),
          tags$td(sub$user[i] %||% ""),
          tags$td(sub$action[i] %||% ""),
          tags$td(sub$description[i] %||% ""),
          tags$td(if (!is.na(sub$target_id[i])) sub$target_id[i] else "")
        )))
    )
    cards <- tagList(lapply(seq_len(nrow(sub)), function(i) .audit_pdf_entry_card(sub[i, , drop = FALSE])))
    tagList(
      tags$div(class = "pb"),
      tags$div(class = "sec-hdr", tr_n("tablas.actividad.pdf.seccion", nrow(sub), modulo = m)),
      quick_tbl,
      cards
    )
  })

  if (!nrow(df)) sections <- list(tagList(
    tags$div(class = "pb"),
    tags$div(class = "sec-hdr", tr("tablas.actividad.pdf.sin_entradas")),
    tags$div(class = "no-data", tr("tablas.actividad.pdf.sin_entradas_texto"))
  ))

  html_doc <- tags$html(
    tags$head(
      tags$meta(charset = "UTF-8"),
      tags$title(tr("tablas.actividad.pdf.titulo_doc")),
      tags$style(HTML(documento_fuentes_css())),   # T136: Lato embedded
      tags$style(HTML(tema_pintar(.AUDIT_PDF_CSS, tema)))
    ),
    tags$body(cover, sections)
  )

  tmp_html <- tempfile(fileext = ".html")
  htmltools::save_html(html_doc, tmp_html, background = "white")
  tmp_html
}

.resolve_param <- function(x) if (is.function(x)) x() else x

# The date-and-time range a register reads from S3 (Actividad here, and
# R/pagos_audit_viewer_module.R). The picker sets it when the user changes
# it; hasta_ahora() moves its end to now -- Actualizar and the live poll --
# and shows that in the picker. The range used to be only the picker's
# value, fixed when the panel was drawn, so Actualizar re-read S3 up to that
# moment and never brought anything newer.
# The picker answers every update with its new value: an answer within a
# minute of what the server wrote is that echo, not a choice, and doesn't
# set the range again (that would read S3 a second time).
# The picker (airDatepickerInput, timepicker) sends the browser's wall clock
# with no zone ("2026-11-20 10:00:00"), and shinyWidgets reads it in the
# SERVER's zone. Prod runs in UTC, so in Mexico the range ended 6 hours before
# now and Actividad hid everything recent -- the actions were in the log, the
# viewer did not show them (T72). The wall clock is read again in the
# browser's zone (input$client_tz, R/ui_components.R); with no zone known it
# stays as it came.
# ── T87 paso 3: what a client reads of its own log ──────────────────────────
# The client's view of its Actividad (table, detail and PDF read the same
# rows), by WHITELIST: a row the staff wrote shows only if its action is one a
# client user can do (C), the subscription (N) or the staff's access (A) --
# never S. A staff row shows "<first name> · HD Staff" (comun.staff.etiqueta),
# never a user name, a code or hd-admin; the subscription "HopDesk". The
# staff's entry and exit become ONE line, "Tuvo acceso del <desde> al
# <hasta>", in the browser's zone with the zone written (CM27). Rows written
# before T87 (the staff's user name, home_client in metadata, the hidden
# external_access) are shown the same way, at read: nothing stored is
# rewritten. Metadata keeps the module's own keys, without the log's internal
# ones (home_client, actor_code, actor_primer).
.T87_META_INTERNA <- c("home_client", "actor_code", "actor_primer")
.t87_leer_meta <- function(x) {
  m <- tryCatch(jsonlite::fromJSON(x %||% "{}", simplifyVector = FALSE), error = function(e) NULL)
  if (is.list(m)) m else list()
}
.t87_meta_json <- function(m) {
  m <- m[setdiff(names(m) %||% character(), .T87_META_INTERNA)]
  if (!length(m)) return("{}")
  tryCatch(as.character(jsonlite::toJSON(m, auto_unbox = TRUE, null = "null", na = "null")), error = function(e) "{}")
}
.t87_firma_texto <- function(primer) {
  et <- tr("comun.staff.etiqueta")
  if (is.null(primer) || is.na(primer) || !nzchar(primer)) et else paste0(primer, " \u00b7 ", et)
}
.t87_cuando <- function(t, tz) {
  t <- lubridate::with_tz(as.POSIXct(t), tz)
  paste(col_fecha_hora("t")$valores(t)$mostrar, format(t, "%Z"))
}

actividad_para_cliente <- function(df, tz = NULL) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  # No browser zone yet (or not a real one): Mexico's (R/zona.R); UTC only
  # where zona.R is not loaded (a test that loads this file by pieces).
  if (!is.character(tz) || length(tz) != 1L || is.na(tz) || !tz %in% OlsonNames())
    tz <- get0("ZONA_OMISION", ifnotfound = "UTC")
  user <- as.character(df$user); user[is.na(user)] <- ""
  meta <- lapply(as.character(df$metadata), .t87_leer_meta)
  casa <- vapply(meta, function(m) as.character(m$home_client %||% NA_character_)[1], "")
  nuevo <- startsWith(user, "hd-staff")
  viejo <- !nuevo & user != "hopdesk" & !is.na(casa) & nzchar(casa)
  staff <- nuevo | viejo
  accion <- as.character(df$action)
  clase <- vapply(accion, t87_clase_accion, "", USE.NAMES = FALSE)
  clase[accion == "external_access"] <- "A"          # the old hidden entry
  # Whitelist: a staff row shows only if it is not S. An old external_access
  # whose actor cannot be told (no home_client) is bookkeeping, not shown.
  queda <- !(staff & clase == "S") & !(!staff & accion == "external_access")
  # The staff's first name: stored on the row (T87), or from the directory.
  firma <- lapply(seq_len(nrow(df)), function(i) {
    if (!staff[i]) return(NULL)
    if (nuevo[i]) {
      p <- as.character(meta[[i]]$actor_primer %||% NA_character_)[1]
      if (is.na(p)) {
        f <- t87_staff_por_codigo(sub("^hd-staff:?", "", user[i]))
        p <- f$primer
      }
      return(list(code = NA_character_, primer = p, nombre = NA_character_))
    }
    tryCatch(t87_staff_firma(user[i]), error = function(e)
      list(code = NA_character_, primer = NA_character_, nombre = NA_character_))
  })
  out <- df
  for (i in which(staff)) {
    f <- firma[[i]]
    out$user[i] <- .t87_firma_texto(f$primer)
    if (viejo[i]) {
      out$description[i] <- .t87_limpiar(out$description[i], user[i], f)
      out$target_id[i]   <- .t87_limpiar(out$target_id[i], user[i], f)
    }
    out$metadata[i] <- .t87_limpiar(.t87_meta_json(meta[[i]]), user[i], f)
  }
  hop <- user == "hopdesk"
  out$user[hop] <- tr("comun.staff.hopdesk")
  out$metadata[hop] <- vapply(meta[hop], .t87_meta_json, "")
  # The staff's entry and exit: one line each visit.
  acceso <- staff & clase == "A"
  quitar <- !queda
  if (any(acceso)) {
    clave <- ifelse(nuevo, user, paste0("u:", user))
    ts <- as.POSIXct(df$ts)
    idx <- which(acceso)
    idx <- idx[order(clave[idx], ts[idx])]
    usada <- rep(FALSE, nrow(df))
    for (k in idx) {
      if (usada[k]) next
      es_entrada <- accion[k] %in% c("acceso_staff_entrada", "external_access")
      if (es_entrada) {
        sig <- idx[clave[idx] == clave[k] & ts[idx] >= ts[k] & !usada[idx] & idx != k]
        sal <- sig[accion[sig] == "acceso_staff_salida"]
        ent <- sig[accion[sig] %in% c("acceso_staff_entrada", "external_access")]
        # The exit counts only before this actor's next entry (integer(0)[TRUE]
        # would be NA, so only filter when both exist).
        if (length(ent) && length(sal)) sal <- sal[ts[sal] <= min(ts[ent])]
        out$action[k] <- "acceso_staff"
        if (length(sal)) {
          s <- sal[1]; usada[s] <- TRUE; quitar[s] <- TRUE
          out$description[k] <- tr("tablas.actividad.acceso.periodo",
                                   desde = .t87_cuando(ts[k], tz), hasta = .t87_cuando(ts[s], tz))
        } else {
          out$description[k] <- tr("tablas.actividad.acceso.abierto", desde = .t87_cuando(ts[k], tz))
        }
        out$metadata[k] <- "{}"
      } else {
        out$action[k] <- "acceso_staff"
        out$description[k] <- tr("tablas.actividad.acceso.hasta", hasta = .t87_cuando(ts[k], tz))
        out$metadata[k] <- "{}"
      }
      usada[k] <- TRUE
    }
  }
  out[!quitar, , drop = FALSE]
}

# Staff reading a log (Bitácora Global, or a client's Actividad inside a
# jump): a client row signed "hd-staff:<code>" shows the account behind it,
# "<code> · <full name>" -- the evidence Principal asked for. hd-admin's own
# rows already carry the real user and actor_code.
actividad_para_staff <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  user <- as.character(df$user); user[is.na(user)] <- ""
  firmadas <- which(startsWith(user, "hd-staff:"))
  for (i in firmadas) {
    code <- sub("^hd-staff:", "", user[i])
    f <- tryCatch(t87_staff_por_codigo(code), error = function(e) list(nombre = NA_character_))
    df$user[i] <- if (is.na(f$nombre)) user[i] else paste0(code, " \u00b7 ", f$nombre)
  }
  df
}

.audit_hora_navegador <- function(x, tz = NULL) {
  x <- as.POSIXct(x)
  if (is.null(tz) || length(tz) != 1L || is.na(tz) || !nzchar(tz) || !tz %in% OlsonNames())
    return(x)
  lubridate::force_tz(x, tzone = tz)   # same wall clock, the browser's zone (CM27)
}

.audit_rango <- function(input, session, id, dias) {
  rango    <- reactiveVal(c(Sys.time() - dias * 86400, Sys.time()))
  mostrado <- NULL
  mismo <- function(a, b) length(a) == 2L && length(b) == 2L &&
    isTRUE(all(abs(as.numeric(difftime(a, b, units = "secs"))) < 60))
  observeEvent(input[[id]], {
    rng <- input[[id]]
    if (is.null(rng) || length(rng) != 2L || anyNA(rng)) return()
    tz <- tryCatch(session$rootScope()$input$client_tz, error = function(e) NULL)
    nuevo <- .audit_hora_navegador(c(rng[[1]], rng[[2]]), tz)
    if (anyNA(nuevo) || mismo(nuevo, mostrado) || mismo(nuevo, rango())) return()
    rango(nuevo)
  }, ignoreInit = TRUE)
  list(
    rango = rango,
    hasta_ahora = function() {
      r <- c(isolate(rango())[1], Sys.time())
      mostrado <<- r
      rango(r)
      shinyWidgets::updateAirDateInput(session, id, value = r)
    }
  )
}

# T185: TRUE from the first time the module's hd_table `tabla` is seen (T102's
# hdt_vista, v = 1) to the end of the session -- here and in
# R/pagos_audit_viewer_module.R, the viewer's fetch() waits for it: both
# viewers are created in every session (tiers_module.R), and their
# observers asked for the whole log at every opening, Ajustes open or not
# (~0.65 s of S3 in series, PERF11, growing with the history). Without
# options(hdt.esperar_vista) (tests, fixtures) TRUE from the start: as before.
# Ahead of the table's own observer (priority): in the flush where the table
# is first seen, what it reads is already the log, not an empty table first.
# Being created first is not enough: Shiny runs an input's observers in the
# text order of their context ids ("1000" before "999").
.audit_visto <- function(input, tabla) {
  esperar <- isTRUE(getOption("hdt.esperar_vista"))
  visto <- reactiveVal(!esperar)
  if (!esperar) return(visto)
  clave <- paste0(tabla, "-hdt_vista")
  o <- observeEvent(input[[clave]], {
    v <- input[[clave]]
    if (is.list(v) && identical(as.integer(v$v), 1L)) { visto(TRUE); o$destroy() }
  }, priority = 10)
  visto
}

# Row ids for the register tables (hd_table), here and in
# R/pagos_audit_viewer_module.R: the stored id, or one made up for a row
# written without it, and never repeated -- the engine refuses both, and one
# old row must not take the whole log down.
# `clave`: what a made-up id is built from (the row's time, user, action...),
# so it stays the same when a filter or a refresh changes the rows around it.
.audit_ids <- function(x, clave = seq_along(x)) {
  x <- as.character(x)
  vacio <- is.na(x) | !nzchar(x)
  x[vacio] <- paste0("sin-id-", gsub("[^A-Za-z0-9_.-]+", "_", as.character(clave[vacio])))
  make.unique(x, sep = "#")
}

auditLogViewerUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("panel"))
}

# Resolve the *viewer's own* effective permissions: their tier default plus
# their own permisos override, looked up in their home client's usuarios.rds
# (never the jumped/effective client — a viewer's own permission grants live
# in their home folder regardless of where they're currently looking).
.audit_viewer_resolve_perms <- function(shared) {
  info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
  tier <- info$tier %||% ""
  home_cid <- tryCatch(shared$home_client_id(), error = function(e) NULL)
  home_cid <- home_cid %||% info$client_id %||% tolower(Sys.getenv("CLIENT_ID"))
  username <- tolower(trimws(info$user %||% ""))

  overrides_json <- "{}"
  if (nzchar(username)) {
    u <- tryCatch(auth_load_usuarios(client_id = home_cid), error = function(e) NULL)
    if (!is.null(u) && is.data.frame(u) && nrow(u)) {
      row <- u[tolower(trimws(u$username)) == username, , drop = FALSE]
      if (nrow(row)) overrides_json <- row$permisos[1] %||% "{}"
    }
  }
  auth_resolve_perms(tier, overrides_json)
}

auditLogViewerServer <- function(id, shared, mode,
                                 allowed_client_ids = NULL,
                                 include_staff_log = FALSE) {
  stopifnot(mode %in% c("own_client", "multi_client"))

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    viewer_perms <- reactive({ .audit_viewer_resolve_perms(shared) })

    viewer_home_cid <- reactive({
      info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
      cid  <- tryCatch(shared$home_client_id(), error = function(e) NULL)
      cid %||% info$client_id %||% tolower(Sys.getenv("CLIENT_ID"))
    })

    viewer_is_staff <- reactive({
      isTRUE(tryCatch(shared$current_user_info()$is_staff, error = function(e) FALSE))
    })

    # Named vector of selectable clients — multi_client mode only.
    client_choices <- reactive({
      if (!identical(mode, "multi_client")) return(NULL)
      base <- .resolve_param(allowed_client_ids)
      if (is.null(base)) base <- character(0)
      if (isTRUE(.resolve_param(include_staff_log)))
        base <- c(stats::setNames("hd-admin", tr("tablas.actividad.hopdesk_interno")), base)
      base
    })

    # NULL (not an error) while the multi_client selector hasn't rendered yet —
    # fetched() below treats that as "nothing to show", never a permission
    # denial, so a transient render-order gap can't masquerade as one.
    requested_client_id <- reactive({
      if (identical(mode, "own_client")) {
        tryCatch(shared$effective_client_id(), error = function(e) NULL) %||% viewer_home_cid()
      } else {
        input$audit_client_sel
      }
    })

    refresh_tick <- reactiveVal(0L)
    rango <- .audit_rango(input, session, "audit_range", dias = 7)
    observeEvent(input$audit_refresh, {
      rango$hasta_ahora()
      refresh_tick(refresh_tick() + 1L)
    }, ignoreInit = TRUE)
    # The caller's "just acted" signal (tiers_module.R's activity_refresh)
    # reads up to now too, or the action just taken would stay out.
    observe({
      s <- tryCatch(shared$refresh_signal(), error = function(e) NULL)
      if (!is.null(s)) isolate(rango$hasta_ahora())
    })

    # Live auto-refresh (the 20s poll below) is opt-in, default OFF. It used
    # to run unconditionally, which rebuilt the whole DT widget (and its own
    # client-side search box + page position) every 20 seconds regardless of
    # whether anyone was actively using the filters -- reported 2026-08-25 as
    # "the table seems to refresh or restart constantly" and filters
    # "randomly" resetting. The manual refresh button (audit_refresh, above)
    # already covers "show me what changed"; this toggle is for the rarer
    # case of wanting to watch the log update live while it's open.
    live_refresh_on <- reactiveVal(FALSE)
    observeEvent(input$audit_live_toggle, {
      live_refresh_on(!isTRUE(live_refresh_on()))
      msg <- if (isTRUE(live_refresh_on()))
        tr("tablas.actividad.vivo.activada") else tr("tablas.actividad.vivo.desactivada")
      shinyjs::html(id = "live_toggle_msg", html = msg)
      shinyjs::show("live_toggle_msg")
      shinyjs::delay(1800, shinyjs::hide("live_toggle_msg"))
    }, ignoreInit = TRUE)

    # Rendered as its own tiny uiOutput (not inside output$panel) so toggling
    # it never forces the surrounding toolbar/filters/table to re-render --
    # exactly the kind of unrelated full-rebuild this fix exists to avoid.
    output$live_toggle_btn <- renderUI({
      on <- isTRUE(live_refresh_on())
      actionButton(
        ns("audit_live_toggle"),
        icon(if (on) "toggle-on" else "toggle-off"),
        class = paste("btn btn-sm", if (on) "btn-outline-success" else "btn-outline-secondary"),
        title = if (on)
          tr("tablas.actividad.vivo.boton_activada")
        else
          tr("tablas.actividad.vivo.boton_desactivada")
      )
    })

    # Only poll for cross-session updates while live-refresh is explicitly
    # on (see live_refresh_on above) -- invalidateLater() must be called
    # unconditionally on the branch that wants it, not skipped via an early
    # return, so it correctly stops re-scheduling itself the instant the
    # toggle is switched off. Each poll reads up to now (it used to re-read
    # up to the moment the panel was drawn).
    observe({
      if (isTRUE(live_refresh_on())) invalidateLater(20000)
      if (isTRUE(live_refresh_on())) isolate(rango$hasta_ahora())
    })

    # ── Fetch — the only call site for read_audit_log_scoped() ────────────────
    # T185: nothing is read until the table has been seen (.audit_visto()).
    visto <- .audit_visto(input, "audit_t")
    fetched <- reactive({
      refresh_tick()
      if (!visto()) return(NULL)

      cid <- requested_client_id()
      if (is.null(cid) || !nzchar(cid)) return(NULL)

      since <- rango$rango()[1]
      until <- rango$rango()[2]

      tryCatch(
        read_audit_log_scoped(
          requested_client_id         = cid,
          viewer_is_staff             = viewer_is_staff(),
          viewer_can_view_client_logs = isTRUE(viewer_perms()$can_view_client_audit_logs),
          viewer_can_view_staff_log   = isTRUE(viewer_perms()$can_view_staff_audit_log),
          viewer_home_client_id       = viewer_home_cid(),
          since = since, until = until
        ),
        error = function(e) e
      )
    })

    # Hopdesk's own jump/context-switch bookkeeping rows (logged by app.R's
    # context-switch observer as module="clientes", action in
    # {client_access, external_access}) are dual-written into a client's own
    # folder so hd-admin's audit trail stays complete, but aren't meaningful
    # "activity" from that client's point of view — a native client viewer's
    # own Actividad shows substantive changes only. Staff/principal (and
    # Bitácora Global, always multi_client) still see every row.
    .JUMP_BOOKKEEPING_MODULE  <- "clientes"
    .JUMP_BOOKKEEPING_ACTIONS <- c("client_access")   # T87: external_access is the access line now

    # T87: Bitácora Global's reads are in the staff log -- which log was read,
    # by whom, at most once per client per minute (consulta_bitacora is S:
    # the log writes it to hd-admin only, never to the client read).
    if (identical(mode, "multi_client")) {
      .consultas <- new.env(parent = emptyenv())
      observeEvent(fetched(), {
        df  <- fetched()
        cid <- tryCatch(requested_client_id(), error = function(e) NULL)
        if (inherits(df, "error") || is.null(df) || is.null(cid) || !nzchar(cid)) return()
        ultima <- .consultas[[cid]]
        if (!is.null(ultima) && as.numeric(difftime(Sys.time(), ultima, units = "secs")) < 60) return()
        .consultas[[cid]] <- Sys.time()
        tryCatch(log_action(
          user        = tryCatch(shared$current_user(), error = function(e) NULL) %||% "unknown",
          module      = "auditoria",
          action      = "consulta_bitacora",
          description = sprintf("Bitácora consultada: %s", cid),
          target_id   = cid,
          metadata    = list(filas = nrow(df)),
          client_id             = cid,
          viewer_home_client_id = viewer_home_cid()),
          error = function(e) message("[T87] consulta_bitacora not logged: ", conditionMessage(e)))
      }, ignoreInit = FALSE)
    }

    visible_fetched <- reactive({
      df <- fetched()
      if (inherits(df, "error") || is.null(df) || !nrow(df)) return(df)
      if (identical(mode, "own_client") && !viewer_is_staff()) {
        hide <- !is.na(df$module) & df$module == .JUMP_BOOKKEEPING_MODULE &
                !is.na(df$action) & df$action %in% .JUMP_BOOKKEEPING_ACTIONS
        # T72-B: a write that came with no event ("sin_evento", R/persistence.R)
        # is staff's to chase, never a client's activity.
        hide <- hide | (!is.na(df$module) & df$module == "registro" & !is.na(df$action) & df$action == "sin_evento")
        # T72-E: the second write of an action ("<accion>/parte") is staff's
        # trace; the client sees the action's one row.
        hide <- hide | (!is.na(df$action) & grepl("/parte$", df$action))
        df <- df[!hide, , drop = FALSE]
        # T72-D: the write layer's technical detail is staff's too. An entry
        # with its mark (tabla + filas_antes + filas_despues in metadata) loses
        # those keys, diferencia and origen -- the detail and the PDF read this
        # same table -- and an old " [tabla=...]" suffix at the END of a
        # description is cut. A module's own metadata is left as it is.
        if (nrow(df) && "metadata" %in% names(df)) {
          js <- as.character(df$metadata)
          marca <- !is.na(js) & grepl('"tabla"', js, fixed = TRUE) &
                   grepl('"filas_antes"', js, fixed = TRUE) & grepl('"filas_despues"', js, fixed = TRUE)
          if (any(marca)) df$metadata[marca] <- vapply(js[marca], function(x) {
            m <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)
            if (!is.list(m) || is.null(names(m))) return(x)
            m <- m[setdiff(names(m), c("tabla", "filas_antes", "filas_despues", "diferencia", "origen"))]
            if (!length(m)) return(NA_character_)
            as.character(jsonlite::toJSON(m, auto_unbox = TRUE, null = "null"))
          }, "", USE.NAMES = FALSE)
        }
        if (nrow(df) && "description" %in% names(df))
          df$description <- sub(" \\[tabla=[^]]*\\]$", "", df$description)
        # T87 paso 3: what the staff did, by whitelist and signed by first name.
        # The browser's zone, read as .audit_rango() reads it (input$client_tz).
        df <- actividad_para_cliente(df, tz = tryCatch(session$rootScope()$input$client_tz, error = function(e) NULL))
      } else if (viewer_is_staff()) {
        # T87 paso 3: staff see the account behind a signed client row.
        df <- actividad_para_staff(df)
      }
      df
    })

    # Módulo / Acción / Usuario choices derived from whatever the current range
    # returned. Usuario is a list (it was free text): the PDF prints the
    # filters in its header, so they stay on the server until the table can
    # tell it what it shows (T10, P4/P5).
    # Also when the picker first reports (the panel is drawn): choices sent
    # before its selects exist are lost.
    observeEvent(list(visible_fetched(), !is.null(input$audit_range)), {
      df <- visible_fetched()
      if (inherits(df, "error") || is.null(df)) return()
      mods <- sort(unique(df$module[!is.na(df$module) & nzchar(df$module)]))
      accs <- sort(unique(df$action[!is.na(df$action) & nzchar(df$action)]))
      users <- sort(unique(df$user[!is.na(df$user) & nzchar(df$user)]))
      todos <- stats::setNames("Todos", tr("tablas.actividad.modulos.todos"))   # value "Todos": the filters' "all"
      updateSelectInput(session, "audit_user_sel",
                        choices = c(todos, users),
                        selected = if (isTRUE(input$audit_user_sel %in% users)) input$audit_user_sel else "Todos")
      updateSelectInput(session, "audit_mod_sel",
                        choices = audit_modulo_opciones(mods),   # T156: names, not codes
                        selected = if (isTRUE(input$audit_mod_sel %in% mods)) input$audit_mod_sel else "Todos")
      updateSelectInput(session, "audit_accion_sel",
                        choices = c(todos, accs),
                        selected = if (isTRUE(input$audit_accion_sel %in% accs)) input$audit_accion_sel else "Todos")
    })

    # The chosen user, "" for all.
    usuario_sel <- reactive({
      u <- input$audit_user_sel %||% "Todos"
      if (identical(u, "Todos")) "" else u
    })

    filtered <- reactive({
      df <- visible_fetched()
      if (inherits(df, "error") || is.null(df) || !nrow(df)) return(df)
      if (!is.null(input$audit_mod_sel) && !identical(input$audit_mod_sel, "Todos"))
        df <- df[!is.na(df$module) & df$module == input$audit_mod_sel, , drop = FALSE]
      if (!is.null(input$audit_accion_sel) && !identical(input$audit_accion_sel, "Todos"))
        df <- df[!is.na(df$action) & df$action == input$audit_accion_sel, , drop = FALSE]
      if (nzchar(usuario_sel()))
        df <- df[!is.na(df$user) & df$user == usuario_sel(), , drop = FALSE]
      df
    })
    # T104: each confirmation's account (masked) for the table, the detail
    # and the PDF -- the catalog of the row's client, read only for rows
    # that need it (from before T104). Nothing is written.
    .catalogo_cuentas <- function(cid) {
      propio <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
      if (!nzchar(cid %||% "")) cid <- propio
      ctas <- if (identical(cid, propio) && is.function(shared$ctas_cuentas)) shared$ctas_cuentas()
              else load_ctas_cuentas(client_id = cid)
      list(ctas = ctas, bancos = load_ctas_bancos(client_id = cid))
    }
    filtered_c <- reactive({
      df <- filtered()
      if (inherits(df, "error") || is.null(df) || !is.data.frame(df)) return(df)
      .audit_con_cuentas(df, .catalogo_cuentas)
    })

    # ── UI ──────────────────────────────────────────────────────────────────
    output$panel <- renderUI({
      if (identical(mode, "multi_client") && !isTRUE(viewer_perms()$can_view_client_audit_logs)) {
        return(div(class = "alert alert-warning mt-3", icon("lock"),
                   " ", tr("tablas.actividad.requiere_permiso"), " ", tags$code("can_view_client_audit_logs")))
      }

      choices <- client_choices()
      todos <- stats::setNames("Todos", tr("tablas.actividad.modulos.todos"))   # value "Todos": the filters' "all"

      tagList(
        tags$style(HTML(.AUDIT_STICKY_CSS)),
        div(
          id = ns("sticky_scope"),
          div(
            id = ns("sticky_toolbar"), class = "audit-sticky-toolbar",
            div(
              class = "d-flex align-items-end gap-2 flex-wrap",
              if (identical(mode, "multi_client"))
                div(style = "min-width:170px;",
                    tags$label(tr("tablas.actividad.cliente"), class = "form-label small fw-semibold mb-1"),
                    selectInput(ns("audit_client_sel"), NULL,
                               choices  = choices,
                               selected = if (length(choices)) choices[[1]] else NULL,
                               width    = "100%")),
              div(style = "min-width:330px;",
                  tags$label(tr("tablas.actividad.filtro.rango"), class = "form-label small fw-semibold mb-1"),
                  shinyWidgets::airDatepickerInput(
                    ns("audit_range"), label = NULL,
                    range = TRUE, timepicker = TRUE,
                    value = isolate(rango$rango()),
                    dateFormat = "dd/MM/yy HH:mm",
                    language = "es",
                    update_on = "close", width = "100%")),
              div(style = "min-width:130px;",
                  tags$label(tr("tablas.actividad.modulo"), class = "form-label small fw-semibold mb-1"),
                  selectInput(ns("audit_mod_sel"), NULL, choices = todos, width = "100%")),
              div(style = "min-width:130px;",
                  tags$label(tr("tablas.actividad.accion"), class = "form-label small fw-semibold mb-1"),
                  selectInput(ns("audit_accion_sel"), NULL, choices = todos, width = "100%")),
              div(style = "min-width:150px;",
                  tags$label(tr("tablas.actividad.usuario"), class = "form-label small fw-semibold mb-1"),
                  selectInput(ns("audit_user_sel"), NULL, choices = todos, width = "100%")),
              div(class = "d-flex gap-2 align-items-center",
                  actionButton(ns("audit_refresh"), icon("rotate"),
                              class = "btn btn-sm btn-outline-secondary", title = tr("tablas.actividad.actualizar")),
                  uiOutput(ns("live_toggle_btn"), inline = TRUE),
                  downloadButton(ns("audit_export_pdf"), paste0(" ", tr("tablas.actividad.exportar_pdf")),
                                class = "btn btn-sm btn-outline-primary",
                                icon = icon("file-pdf"),
                                title = tr("tablas.actividad.exportar_pdf_ayuda")),
                  # Bare text, no background/border/box -- a quick transient
                  # confirmation when the live-refresh toggle is clicked, shown
                  # briefly then auto-hidden. Not a showNotification() toast
                  # (those always render as a bordered card) and not styled as
                  # a button/badge -- literally just the message text.
                  shinyjs::hidden(
                    tags$span(id = ns("live_toggle_msg"),
                              style = "font-size:0.8rem; color:var(--hd-leg-texto-2-6c757d);")
                  ))
            )
          ),
          div(class = "audit-sticky-table", uiOutput(ns("audit_results")))
        ),
        audit_sticky_js(ns("sticky_scope"))
      )
    })

    # Swaps between the results table and a permission-denied alert. A plain
    # reactive() re-evaluates on every upstream invalidation regardless of
    # whether its RETURN VALUE actually changed -- Shiny does not dedupe by
    # value on its own. Reading fetched() directly here meant this whole
    # renderUI (and therefore the table container it returns) was torn down
    # and rebuilt on every date-range/filter interaction, even when the
    # error/no-error state never changed -- destroying the table's own
    # sort/search/scroll state each time (reported 2026-08-25/26 as "just
    # opening the [date range] clears everything"). error_state is a
    # reactiveVal, only ever updated when the boolean actually flips, so
    # this renderUI -- and the container it creates -- now only reruns
    # on a genuine permission-state change (e.g. a staff jump), never on an
    # ordinary data refresh.
    error_state <- reactiveVal(FALSE)
    observe({
      new_err <- inherits(fetched(), "error")
      if (!identical(new_err, isolate(error_state()))) error_state(new_err)
    })

    output$audit_results <- renderUI({
      if (isTRUE(error_state())) {
        return(div(class = "alert alert-warning mt-2", icon("lock"),
                   " ", tr("tablas.actividad.sin_permiso")))
      }
      hd_table_ui(ns("audit_t"))
    })

    # ── The table (hd_table, register) ───────────────────────────────────────
    # Newest first; new data (a refresh, the live poll) keeps the scroll,
    # sort and search -- the engine's rule, which is what the old
    # render-once + replaceData() was there for. ℹ or a double click on a
    # row opens its detail by the row's id (it was a click on the
    # Descripción cell, read by position).
    .audit_clave <- function(df) paste(format(as.POSIXct(df$ts), "%Y%m%d%H%M%OS3"), df$user, df$action)
    .audit_tabla <- reactive({
      df <- filtered_c()
      if (inherits(df, "error") || is.null(df)) df <- .APP_AUDIT_SCHEMA()
      df <- df[order(df$ts, decreasing = TRUE), , drop = FALSE]
      texto <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
      data.frame(
        id          = .audit_ids(df$id, .audit_clave(df)),
        ts          = as.POSIXct(df$ts),
        user        = texto(df$user),
        client_id   = texto(df$client_id),
        module      = texto(df$module),
        action      = texto(df$action),
        description = texto(df$description),
        target_id   = texto(df$target_id),
        .acciones   = rep("detalle", nrow(df)),
        stringsAsFactors = FALSE
      )
    })
    audit_t <- hd_table_server(
      "audit_t", tabla = "actividad", datos = .audit_tabla,
      columnas = c(
        list(col_fecha_hora("ts", "tablas.actividad.hora", segundos = TRUE),
             col_texto("user", "tablas.actividad.usuario", recorte = FALSE)),
        if (identical(mode, "multi_client"))
          list(col_texto("client_id", "tablas.actividad.cliente", recorte = FALSE)),
        list(col_texto("module",      "tablas.actividad.modulo", recorte = FALSE),
             col_texto("action",      "tablas.actividad.accion", recorte = FALSE),
             col_texto("description", "tablas.actividad.descripcion"),
             col_texto("target_id",   "tablas.actividad.id_destino"))
      ),
      # recorte: a long Descripción is cut, the bubble shows it whole (no
      # multilinea in the engine yet).
      piezas        = c("acc_fila", "recorte"),
      acciones_fila = "detalle",
      vacio         = "tablas.actividad.vacio"
    )

    observeEvent(audit_t$accion(), {
      a <- audit_t$accion()
      if (!identical(a$accion, "detalle") || !length(a$ids)) return()
      raw <- filtered_c()
      if (inherits(raw, "error") || is.null(raw) || !nrow(raw)) return()
      raw_sorted <- raw[order(raw$ts, decreasing = TRUE), , drop = FALSE]
      k <- match(a$ids[1], .audit_ids(raw_sorted$id, .audit_clave(raw_sorted)))
      if (is.na(k)) return()
      row_data <- raw_sorted[k, , drop = FALSE]
      showModal(modalDialog(
        title = tagList(icon("circle-info"), " ", tr("tablas.actividad.detalle.titulo")),
        size = "l", easyClose = TRUE,
        .audit_detail_modal_body(row_data, mode),
        footer = modalButton(tr("comun.cerrar"))
      ))
    })

    # ── Stage 3: PDF export of the currently filtered log ───────────────────
    # Same pattern as R/cashflow_export_module.R's btn_export_pdf: build a
    # self-contained HTML doc, print it with pagedown::chrome_print(), fall
    # back to raw HTML with a warning if pagedown/Chrome isn't available --
    # identical resilience to R/pagos_audit_viewer_module.R's dl_pago_pdf.
    output$audit_export_pdf <- downloadHandler(
      filename = function() {
        rng   <- rango$rango()
        from  <- format(rng[1], "%d%b%Y")
        to    <- format(rng[2], "%d%b%Y")
        label <- if (identical(mode, "multi_client"))
          (input$audit_client_sel %||% "grupo")
        else
          tryCatch(shared$effective_client_id(), error = function(e) NULL) %||% "hopdesk"
        label <- gsub("[^A-Za-z0-9]", "", label)
        paste0("Actividad_HopDesk_", if (nzchar(label)) label else "reporte", "_", from, "-", to, ".pdf")
      },
      content = function(file) {
        showNotification(
          tagList(tags$span(class = "spinner-border spinner-border-sm me-1"),
                  tr("tablas.actividad.generando_pdf")),
          id = "audit_export_notif", type = "message", duration = NULL)
        on.exit(removeNotification("audit_export_notif"), add = TRUE)

        export_df <- filtered_c()
        if (inherits(export_df, "error") || is.null(export_df)) export_df <- export_df[0, ]

        rng <- rango$rango()
        user_info <- tryCatch(shared$current_user_info(), error = function(e) NULL)
        client_label <- if (identical(mode, "multi_client"))
          (input$audit_client_sel %||% "—")
        else
          tryCatch(shared$effective_client_id(), error = function(e) NULL) %||% "—"

        html_path <- tryCatch(
          generate_audit_log_html_doc(export_df, list(
            generated_by   = user_info$name %||% user_info$user %||% "—",
            date_from      = rng[1],
            date_to        = rng[2],
            modulo_filter  = input$audit_mod_sel,
            accion_filter  = input$audit_accion_sel,
            usuario_filter = usuario_sel(),
            client_label   = client_label
          ), tema = tema_de_sesion()),   # TEMA 6-3: the exporting session's theme
          error = function(e) {
            showNotification(tr("tablas.actividad.aviso.error_documento", error = conditionMessage(e)),
                             type = "error", duration = 10); NULL
          })
        if (is.null(html_path)) stop("Error al generar el documento HTML.")

        if (!requireNamespace("pagedown", quietly = TRUE)) {
          file.copy(html_path, file, overwrite = TRUE)
          showNotification(
            tagList(tags$strong(tr("tablas.actividad.instala_pagedown")), tags$br(),
                   tags$code('install.packages("pagedown")'), tags$br(),
                   tags$small(tr("tablas.actividad.descargado_html"))),
            type = "warning", duration = 15)
          return(invisible(NULL))
        }

        chrome_extra <- if (.Platform$OS.type == "unix")
          c("--no-sandbox", "--disable-setuid-sandbox", "--disable-dev-shm-usage") else character(0)

        tryCatch({
          pagedown::chrome_print(
            input = html_path, output = file, timeout = 120,
            extra_args = chrome_extra,
            options = list(printBackground = TRUE, preferCSSPageSize = TRUE,
                          paperWidth = 8.27, paperHeight = 11.69,
                          marginTop = 0.59, marginBottom = 0.59, marginLeft = 0.55, marginRight = 0.55)
          )
        }, error = function(e) {
          file.copy(html_path, file, overwrite = TRUE)
          showNotification(
            tagList(tags$strong(tr("tablas.actividad.pdf_fallo")), tags$br(),
                   tags$code(conditionMessage(e)), tags$br(),
                   tags$small("Se descargó el reporte como HTML en su lugar.")),
            type = "warning", duration = 15)
        })

        log_action(
          user = tryCatch(shared$current_user(), error = function(e) NULL) %||% user_info$user %||% "unknown",
          module = "audit_export", action = "exportar_actividad_pdf",
          description = sprintf("Exportación de Actividad a PDF: %d entrada(s)", nrow(export_df)),
          target_id = client_label,
          metadata = list(n_entradas = nrow(export_df), modulo_filter = input$audit_mod_sel,
                          accion_filter = input$audit_accion_sel, usuario_filter = usuario_sel(),
                          mode = mode),
          client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
          viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
        )
      }
    )
  })
}
