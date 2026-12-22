# =============================================================================
# R/search_module.R
# The Calendario's invoice lupa (lupaServer(), opened from app.R by
# input$btn_search), the raw SAP viewer, and handle_invoice_action(), which
# runs the edit and stage actions of both the lupa and Vencidos.
#
# Deliberately NOT converted to a live-refreshing view (2026-07-30, part of
# the app-wide real-time-refresh effort): its data is taken once from
# df_combined_AR()/AP() -- now a picture refilled on open, on another month
# and after each action (see lupaServer() below). Those
# same reactives are shared with nearly every other dataset in the app
# (moves, deletes, tags, confirmations, abonos, SAP refreshes all invalidate
# them), so making this modal live would mean it recomputes and rebuilds its
# entire table on every one of those changes for as long as it stays open --
# a real, constant cost, not a one-time dependency add like the other views
# in this effort. A search result is also inherently more point-in-time than
# a shared calendar/ledger view -- the value of it updating live is lower
# while the cost is higher. Revisit if/when the app's render-cost story
# changes (client-side caching, or a non-Shiny frontend), not before.
# =============================================================================

# ── The lupa on the table engine ─────────────────────────────────────────────
# Table "facturas_lupa" of the registry: the same table as Vencidos (the
# facturas_*() functions in vencidos_module.R), over one month. It keeps the
# reason above: its data is a picture taken when it opens, when another
# month is chosen and after each action -- never df_combined_*() live.

# The month's invoices ("AAAA-MM"), AR and AP, as the old lupa took them:
# df_combined_*() (papelera, empresa and confirmed marks already applied),
# the intercompany filter by code, the amount column the app shows.
lupa_facturas <- function(shared, mes) {
  desde <- as.Date(paste0(mes, "-01"))
  hasta <- as.Date(lubridate::ceiling_date(desde, "month") - lubridate::days(1))
  amt   <- tryCatch(shared$amount_col(), error = function(e) "Importe")
  una <- function(ledger_name) {
    df <- if (ledger_name == "AR") shared$df_combined_AR() else shared$df_combined_AP()
    if (is.null(df) || !nrow(df)) return(NULL)
    df <- apply_ic_filter(df, mode = tryCatch(shared$ic_mode[[ledger_name]](), error = function(e) "exclude"),
                          code_col = if (ledger_name == "AR") "Código de cliente" else "Código de proveedor",
                          ic_codes = tryCatch(build_ic_fullcodes(shared$interco_v2(), ledger_name), error = function(e) character()),
                          ic_rfcs  = tryCatch({
                            r <- unique(toupper(trimws(unname(shared$interco_v2()$rfcs %||% character()))))
                            r[nzchar(r)]
                          }, error = function(e) character()),
                          cmap = shared$company_map(), empresas = ic_empresas_de(shared))
    if (is.null(df) || !nrow(df)) return(NULL)
    df <- df[!is.na(df$FechaEff) & as.Date(df$FechaEff) >= desde & as.Date(df$FechaEff) <= hasta, , drop = FALSE]
    if (!nrow(df)) return(NULL)
    imp <- if (amt %in% names(df)) df[[amt]] else if ("Importe" %in% names(df)) df[["Importe"]] else 0
    df$Importe <- abs(tidyr::replace_na(as.numeric(imp), 0))
    df$Ledger  <- ledger_name
    df$Fecha   <- as.Date(df$FechaEff)
    df$FechaOriginal <- if ("FechaVenc_Original" %in% names(df)) as.Date(df$FechaVenc_Original) else as.Date(NA)
    df
  }
  facturas_llenar_empresa(dplyr::bind_rows(una("AR"), una("AP")), shared)
}

# "Ver datos SAP": every raw SAP row due in the month, of the companies
# chosen -- not just the marked ones (Luis).
lupa_crudos <- function(shared, mes) {
  raw_list <- tryCatch(shared$sap_data(), error = function(e) NULL)
  if (is.null(raw_list)) return(NULL)
  desde <- as.Date(paste0(mes, "-01"))
  hasta <- as.Date(lubridate::ceiling_date(desde, "month") - lubridate::days(1))
  emp <- tryCatch(shared$empresa_sel(), error = function(e) character(0))
  dplyr::bind_rows(lapply(c("AR", "AP"), function(ldg) {
    r <- raw_list[[ldg]]
    if (is.null(r) || !nrow(r)) return(NULL)
    date_col <- if ("Fecha de vencimiento" %in% names(r)) "Fecha de vencimiento"
                else if ("FechaEff" %in% names(r)) "FechaEff" else NULL
    if (!is.null(date_col))
      r <- r[!is.na(r[[date_col]]) & as.Date(r[[date_col]]) >= desde & as.Date(r[[date_col]]) <= hasta, , drop = FALSE]
    if (length(emp) && "Empresa" %in% names(r)) r <- r[r[["Empresa"]] %in% emp, , drop = FALSE]
    if (nrow(r)) { r[["Ledger"]] <- ldg; r } else NULL
  }))
}

# abrir: the lupa button; mes: the Calendario's month, where the lupa opens
# each time. accion_factura: handle_invoice_action() in the app, a recorder
# in the tests (no S3).
lupaServer <- function(id, shared, abrir, mes, accion_factura = handle_invoice_action) {
  moduleServer(id, function(input, output, session) {
    datos   <- reactiveVal(NULL)   # the month's picture
    cargado <- reactiveVal(NULL)   # which month it is ("AAAA-MM")
    cargar <- function(m) {
      df <- tryCatch(isolate(lupa_facturas(shared, m)), error = function(e) {
        message("[LUPA] ", m, ": ", conditionMessage(e))
        showNotification(tr("tablas.lupa.error_carga", error = conditionMessage(e)), type = "error")
        NULL
      })
      datos(df)
      cargado(m)
    }

    ver_sap <- datos_sap_visor()
    t <- facturas_tabla_server(
      "tabla", tabla = "facturas_lupa", datos = datos, shared = shared,
      crudos  = function(ids, df) ver_sap(lupa_crudos(shared, isolate(cargado()))),
      accion_factura = accion_factura,
      vacio   = list(texto = "tablas.lupa.vacio"),
      textos  = list(contador = "tablas.contador.facturas", sin_bloqueadas = TRUE),
      periodo = list(campo = "Fecha"),
      despues = function() cargar(isolate(cargado())),
      visibles = "Documento")

    # "Facturas — octubre 2026": the month shown, the first thing people read.
    output$titulo <- renderText({
      m <- cargado()
      if (is.null(m)) return(tr("tablas.lupa.titulo"))
      tr("tablas.lupa.titulo_mes", mes = tr(paste0("tablas.periodo.mes_largo.", as.integer(substr(m, 6, 7)))),
         anio = substr(m, 1, 4))
    })

    observeEvent(abrir(), {
      m <- tryCatch(format(as.Date(isolate(mes()) %||% hoy_usuario()), "%Y-%m"), error = function(e) NA_character_)   # T131 B10
      if (is.na(m)) m <- format(hoy_usuario(), "%Y-%m")
      cargar(m)
      t$ir_mes(m)
      # The table's window (T09): almost the whole screen, no "Cerrar" footer.
      showModal(hd_modal(
        titulo = textOutput(session$ns("titulo"), inline = TRUE),
        div(class = "hd-lupa", facturas_tabla_ui(session$ns("tabla"), alto = "ventana"))
      ))
    }, ignoreInit = TRUE)

    # Another month in the bar: load that one (B5: every month has its data).
    observeEvent(t$periodo(), {
      m <- t$periodo()
      if (is.null(isolate(cargado())) || identical(m, isolate(cargado()))) return()
      cargar(m)
    }, ignoreInit = TRUE)
  })
}

# =============================================================================
# etiquetas_frescas -- the tags as S3 has them now, for a tag action to start
# from (Vencidos, the lupa and the Calendario), as the Agenda does with
# safe_load_pagar_hoy(). The session's copy may miss another session's change
# from the last few seconds (the sync bus polls every 8 s), and writing on it
# would undo that change. Read past the process's preload cache, which only
# this process's own writes refresh. If S3 can't be read, the session's copy:
# never an empty table, which would wipe every tag. (load_tags() turns a
# failed read into an empty table, so it isn't used here.)
# =============================================================================
etiquetas_frescas <- function(shared) {
  cid <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
  r <- tryCatch(.s3_read_raw_with_retry(.s3_key(S3_KEYS$tags, client_id = cid), .s3_bucket()),
                error = function(e) NULL)
  if (!isTRUE(r$ok)) return(shared$tags_db())
  dplyr::filter(.normalize(r$value, .schema_tags), tag %in% c("important", "urgent"))
}
# =============================================================================
# The raw SAP viewer (datos_sap, T21): every raw SAP column of the rows given,
# as SAP sends them (dates, text, numbers with their own decimals, no money
# format), Ledger / Empresa / Parte / Documento / Moneda first; search,
# filters by Ledger / Empresa / Moneda, Excel and copy. "Ver datos SAP" in the
# lupa, Vencidos and the Agenda (datos_sap_visor()); the day's two tables
# (ledger_module.R) use datos_sap_tabla() directly.
# =============================================================================
# The rows: list columns flattened to text; Ledger / Empresa / Moneda always
# there (the filters need them); hd_id = Ledger|Empresa|Documento|n, n the
# occurrence (installments repeat the Documento). Read only: nothing acts on a
# row, so the id only has to be unique.
.datos_sap_filas <- function(raw) {
  if (is.null(raw) || !is.data.frame(raw) || !nrow(raw))
    return(data.frame(hd_id = character(), Ledger = character(), Empresa = character(),
                      Moneda = character(), stringsAsFactors = FALSE))
  d <- as.data.frame(raw, stringsAsFactors = FALSE, check.names = FALSE)
  for (n in names(d)) if (is.list(d[[n]]))
    d[[n]] <- vapply(d[[n]], function(v) paste(as.character(unlist(v)), collapse = ", "), character(1))
  for (n in c("Ledger", "Empresa", "Moneda")) if (!n %in% names(d)) d[[n]] <- NA_character_
  pri <- intersect(c("Ledger", "Empresa", "Parte", "Documento", "Moneda"), names(d))
  d   <- d[, c(pri, setdiff(names(d), c(pri, "hd_id"))), drop = FALSE]
  base <- paste(d$Ledger, d$Empresa, if ("Documento" %in% names(d)) d$Documento else "", sep = "|")
  d$hd_id <- paste(base, stats::ave(seq_along(base), base, FUN = seq_along), sep = "|")
  d
}

# One column per field, by its type; the title is SAP's own name.
.datos_sap_columnas <- function(filas) {
  decimales <- function(x) {
    x <- x[is.finite(x)]
    if (!length(x)) return(0L)
    d <- nchar(sub("^[^.]*\\.?", "", format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)))
    as.integer(min(max(d), 6L))
  }
  lapply(setdiff(names(filas), "hd_id"), function(n) {
    x <- filas[[n]]
    if (inherits(x, "POSIXt")) col_fecha_hora(n, n)
    else if (inherits(x, "Date")) col_fecha(n, n)
    else if (is.numeric(x)) col_numero(n, n, decimales = decimales(x))
    else col_texto(n, n)
  })
}

# The engine table over a reactive of raw rows (one server per table, made
# once in its module).
datos_sap_tabla <- function(id, raw, nombre_excel = NULL) {
  filas <- shiny::reactive(.datos_sap_filas(raw()))
  hd_table_server(
    nombre_excel = nombre_excel,
    id, tabla = "datos_sap", id_col = "hd_id",
    datos = filas,
    columnas = shiny::reactive(.datos_sap_columnas(filas())),
    piezas = "buscar",
    filtros = list(list(campo = "Ledger"), list(campo = "Empresa"), list(campo = "Moneda")),
    vacio = "tablas.datos_sap.vacio"
  )
}

# "Ver datos SAP": made once in the caller's module; returns mostrar(raw),
# which opens the modal with those rows (or says there are none). titulo /
# encabezado replace the modal's own (Libro completo (SAP): the snapshot's
# date and the rows per ledger); nombre_excel names the Excel file.
datos_sap_visor <- function(id = "datos_sap_t", session = shiny::getDefaultReactiveDomain(), nombre_excel = NULL) {
  raw <- shiny::reactiveVal(NULL)
  datos_sap_tabla(id, raw, nombre_excel = nombre_excel)
  function(datos, titulo = NULL, encabezado = NULL) {
    if (is.null(datos) || !nrow(datos)) {
      showNotification(tr("tablas.datos_sap.vacio"), type = "warning")
      return(invisible(NULL))
    }
    raw(datos)
    showModal(hd_modal(
      titulo     = titulo %||% tr("tablas.datos_sap.titulo", n = nrow(datos)),
      encabezado = encabezado %||% tags$small(class = "text-muted",
                              tr("tablas.datos_sap.tamano", filas = nrow(datos), columnas = ncol(datos))),
      hd_table_ui(session$ns(id), alto = "ventana")
    ))
  }
}

# =============================================================================
# Confirmar siempre cierra (Luis, 2026-11-04): the Agenda rows for what
# Vencidos and the lupa send. An ERP invoice goes through
# agenda_filas_factura(), which carries its posting date (the close key) and
# refuses, on the server, one already confirmed (attr "rechazadas"). A manual
# row keeps the row built by hand: it leaves the views on its own path once
# confirmed. keys: handle_invoice_action()'s keys_df (from
# facturas_payload()); a_mano: the rows built by hand for them, same order.
facturas_filas_agenda <- function(keys, a_mano, usuario, confirmaciones) {
  erp   <- is_erp_sourced(a_mano$source)
  libro <- data.frame(ledger = keys$ledger, Empresa = keys$Empresa, Moneda = keys$Moneda,
                      Documento = keys$Documento, Parte = keys$Parte, Codigo = keys$Codigo,
                      Importe = keys$Importe, FechaEff = a_mano$FechaVenc, source = a_mano$source,
                      confirmed = keys$confirmed %||% FALSE, stringsAsFactors = FALSE)
  fecha <- as.character(keys$fecha_factura %||% rep("", nrow(keys)))
  libro[["Fecha de contabilización"]] <- as.Date(ifelse(!is.na(fecha) & nzchar(fecha), fecha, NA_character_))
  libro$parcialidad <- keys$parcialidad %||% rep(NA_character_, nrow(keys))   # its installment (agenda_filas_factura() reads it)
  filas_erp <- agenda_filas_factura(libro[erp, , drop = FALSE], usuario, confirmaciones = confirmaciones)
  out <- dplyr::bind_rows(filas_erp, a_mano[!erp, , drop = FALSE])
  attr(out, "rechazadas") <- unique(attr(filas_erp, "rechazadas"))
  out
}

# The invoice's posting date from the rows' keys (keys_df$fecha_factura, a
# "YYYY-MM-DD" string; "" or unreadable = NA), as Date (T52b).
.fecha_factura_de_llaves <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(trimws(x))] <- NA_character_
  d <- tryCatch(as.Date(x), error = function(e) NULL)
  if (is.null(d) || length(d) != length(x)) as.Date(rep(NA_character_, length(x))) else d
}

# handle_invoice_action — shared handler called by search and vencidos modules.
# payload: list with $action, $rows, optionally $move_to
# =============================================================================

handle_invoice_action <- function(payload, shared, session = NULL) {
  req(payload)

  action <- payload$action
  rows   <- payload$rows
  if (!length(rows)) return()

  keys_df <- data.frame(
    ledger    = vapply(rows, `[[`, character(1), "ledger"),
    Empresa   = vapply(rows, `[[`, character(1), "empresa"),
    Moneda    = vapply(rows, `[[`, character(1), "moneda"),
    Documento = vapply(rows, `[[`, character(1), "documento"),
    source    = vapply(rows, `[[`, character(1), "source"),
    inv_id       = vapply(rows, `[[`, character(1), "inv_id"),
    provision_id = vapply(rows, function(r) r[["provision_id"]] %||% "", character(1)),
    Parte     = vapply(rows, `[[`, character(1), "parte"),
    Codigo    = vapply(rows, function(r) r[["codigo"]] %||% "", character(1)),
    Importe   = vapply(rows, `[[`, numeric(1),   "importe"),
    Fecha     = vapply(rows, `[[`, character(1), "fecha"),
    tipo      = vapply(rows, function(r) r[["tipo"]] %||% "", character(1)),
    fecha_factura = vapply(rows, function(r) as.character(r[["fecha_factura"]] %||% ""), character(1)),
    parcialidad   = vapply(rows, function(r) as.character(r[["parcialidad"]] %||% ""), character(1)),
    confirmed = vapply(rows, function(r) isTRUE(r[["confirmed"]]), logical(1)),
    stringsAsFactors = FALSE
  )

  current_user <- tryCatch(shared$current_user(), error = function(e) "user")

  # Mirrors R/ledger_module.R's audit-logging for the same actions
  # (eliminar_facturas / mover_fecha / restaurar_fecha / etiquetar) so an
  # action taken from Vencidos or Search shows up in Gestión de Usuarios >
  # Actividad exactly like the same action taken from Calendario does
  # (found live 2026-07-29: deleting a manual invoice from Vencidos left no
  # log entry at all -- this shared handler never logged any action at all).
  # Split by ledger since a single call here can span AR and AP at once,
  # unlike Calendario's own handlers which only ever act on one ledger.
  # T72-G: the same entries as .log_ledger_action(), one per ledger, for
  # .save_moves_deferred(log_info =): written once the deferred write
  # worked, or as <action>_fallo_guardado if it never did.
  .ledger_log_info <- function(keys_df, action, describe) {
    cid      <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
    home_cid <- tryCatch(shared$home_client_id(),      error = function(e) NULL)
    lapply(unique(keys_df$ledger), function(lg) {
      sub <- keys_df[keys_df$ledger == lg, , drop = FALSE]
      list(user = current_user, module = paste0("ledger_", lg), action = action, description = describe(sub),
           target_id = paste(sub[["Documento"]][seq_len(min(5, nrow(sub)))], collapse = ", "),
           metadata = list(n = nrow(sub)), client_id = cid, viewer_home_client_id = home_cid)
    })
  }
  .log_ledger_action <- function(keys_df, action, describe) {
    cid      <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
    home_cid <- tryCatch(shared$home_client_id(),      error = function(e) NULL)
    for (lg in unique(keys_df$ledger)) {
      sub <- keys_df[keys_df$ledger == lg, , drop = FALSE]
      tryCatch(
        log_action(
          user        = current_user,
          module      = paste0("ledger_", lg),
          action      = action,
          description = describe(sub),
          target_id   = paste(sub[["Documento"]][seq_len(min(5, nrow(sub)))], collapse = ", "),
          metadata    = list(n = nrow(sub)),
          client_id             = cid,
          viewer_home_client_id = home_cid
        ),
        error = function(e) message("[VENCIDOS/SEARCH] log_action failed (", action, "): ", e$message)
      )
    }
  }

  # Kept in sync by hand with the identical helper in R/ledger_module.R's
  # .handle_tags_once(), so a tag applied from Calendario logs identically
  # to one applied from Vencidos or the Search modal.
  .tag_label_es <- function(new_tags) {
    if (!length(new_tags)) "sin etiqueta"
    else if (length(new_tags) == 2L) "urgente e importante"
    else if (identical(new_tags, "urgent")) "urgente"
    else "importante"
  }

  # Recover blank Empresa — happens when a row came from an old snapshot or
  # manual entry that didn't have Empresa set, so data-empresa="" in the JS.
  # Without a valid Empresa the row would be staged but invisible in Agenda de hoy
  # (pagar_hoy_module renders per-empresa and filters with Empresa == emp).
  #
  # NOTE: we do NOT try to look up raw SAP data here because the "Documento"
  # column only exists *after* build_ledger_df's ensure_documento() step.
  # The raw data still uses SAP's native column names.  We use empresa_sel()
  # as the reliable fallback instead.
  blank_emp <- !nzchar(keys_df$Empresa)
  if (any(blank_emp)) {
    emp_sel <- tryCatch(
      isolate(shared$empresa_sel()),
      error = function(e) character(0)
    )
    if (length(emp_sel) == 1L) {
      keys_df$Empresa[blank_emp] <- emp_sel[1L]
    }
  }

  if (action %in% c("tag_urgent","tag_important","tag_both","tag_clear")) {
    new_tags <- switch(action,
      tag_urgent    = "urgent",
      tag_important = "important",
      tag_both      = c("urgent","important"),
      tag_clear     = character(0)
    )
    tdb <- etiquetas_frescas(shared)   # not the session's copy: another session may have just tagged
    tdb_base <- tdb   # CM09: if that read failed this is the session's copy; save rebases on S3
    # Each invoice by its posting date, and the ledger's open invoices to
    # tell a reused number (T52d).
    facturas_de <- function(lg) {
      f <- shared[[paste0("df_combined_", lg)]]
      if (is.function(f)) tryCatch(isolate(f()), error = function(e) NULL) else NULL
    }
    facturas <- lapply(stats::setNames(nm = unique(keys_df$ledger)), facturas_de)
    for (i in seq_len(nrow(keys_df))) {
      tdb <- set_invoice_tags(tdb,
               ledger    = keys_df$ledger[i],
               empresa   = keys_df$Empresa[i],
               moneda    = keys_df$Moneda[i],
               documento = keys_df$Documento[i],
               new_tags  = new_tags,
               tagged_by = current_user,
               fecha_factura = if (nzchar(keys_df$fecha_factura[i])) keys_df$fecha_factura[i] else NA,
               facturas  = facturas[[keys_df$ledger[i]]])
    }
    # The session sees its own change now, as the Calendario's tag handler
    # does. Before (found 2026-10-31, Luis): only S3 got it, and the session
    # caught up at the next sync poll (8 s); a tag action inside that window
    # started from the stale tags and wrote back ones just removed.
    shared$tags_db(tdb)
    # BUG (found 2026-09-03, same class already fixed for
    # .save_moves_deferred() in R/ledger_module.R -- this is search_module.R's
    # own separate implementation of the identical action, reached from
    # Vencidos/the Search modal rather than Calendario): the save's error
    # handler only showed a transient warning toast, never gating the success
    # notification/log below -- a failed save still showed "tags updated" and
    # logged it as a fact. Now retries, and skips the false-success
    # notification/log if it still fails, showing a persistent error instead.
    tag_result <- s3_save_with_retry(function()
      save_tags(tdb, client_id = shared$effective_client_id(), base = tdb_base))
    if (isTRUE(tag_result$ok)) {
      bump_sync_version("tags_db", client_id = shared$effective_client_id())
      showNotification(tr("tablas.lupa.aviso.etiquetadas", n = as.character(nrow(keys_df))),
                       type = "message", duration = 2)
    } else {
      showNotification(
        tr("tablas.lupa.aviso.etiquetas_no_guardadas", error = tag_result$error$message %||% ""),
        type = "error", duration = NULL
      )
    }
    .log_ledger_action(keys_df, if (isTRUE(tag_result$ok)) "etiquetar" else "etiquetar_fallo_guardado", function(sub)
      if (isTRUE(tag_result$ok))
        sprintf("%d factura(s) etiquetada(s) como %s", nrow(sub), .tag_label_es(new_tags))
      else
        sprintf("FALLO AL GUARDAR (no se aplico realmente): %d factura(s) etiquetada(s) como %s -- error S3: %s",
                nrow(sub), .tag_label_es(new_tags), tag_result$error$message))

  } else if (action == "move") {
    new_date <- tryCatch(as.Date(payload$move_to), error = function(e) NULL)
    if (is.null(new_date) || is.na(new_date)) {
      showNotification(tr("tablas.lupa.aviso.fecha_invalida"), type = "warning"); return()
    }
    # Hotfix 2026-12-21: a provision moves on the provision, by its id
    # (pasivos_mover_provisiones()) -- never as an invoice_moves row keyed by
    # its Documento (its name), which reached every provision of that name.
    es_prov <- .llaves_provision(keys_df)
    if (any(es_prov)) {
      r <- tryCatch(pasivos_mover_provisiones(unique(as.character(keys_df$provision_id[es_prov])), new_date,
                                              current_user, shared$effective_client_id()),
                    error = function(e) e)
      if (inherits(r, "error")) {
        showNotification(tr("tablas.dia.aviso.error_mover", detalle = conditionMessage(r)), type = "error", duration = 8)
        return()
      }
      if (r$n) {
        shared$pasivos_provisions_db(r$provs)
        bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())
      }
      n_prov  <- r$n
      keys_df <- keys_df[!es_prov, , drop = FALSE]
      if (!nrow(keys_df)) {
        showNotification(tr("tablas.lupa.aviso.movidas", n = as.character(n_prov), fecha = format(new_date, "%d/%m/%Y")),
                         type = "message", duration = 2)
        return()
      }
    }
    # Only keep schema columns — extra columns from keys_df (Fecha string, source,
    # inv_id, Parte, Importe, tipo) must NOT enter moves_db or they corrupt the
    # left_join in build_ledger_df and wipe the calendar.
    new_rows <- dplyr::transmute(keys_df,
      ledger               = .data$ledger,
      Empresa              = .data$Empresa,
      Moneda               = .data$Moneda,
      Documento            = .data$Documento,
      # the invoice's posting date (T52b): the move is this invoice's only
      fecha_factura        = .fecha_factura_de_llaves(.data$fecha_factura),
      parcialidad          = .fecha_factura_de_llaves(.data$parcialidad),   # its installment
      FechaVenc_Proyectada = new_date,
      moved_by             = current_user,
      last_updated         = Sys.time()
    )
    facturas <- politica_facturas(tryCatch(shared$sap_data(), error = function(e) list()))
    updated <- mudanzas_mover(shared$moves_db(), new_rows, facturas)
    shared$moves_db(updated)
    # Rebased on S3 as it is now (CM28), as the Calendario's .apply_move():
    # without it this session's whole copy was written, erasing a date
    # another session moved after this one loaded.
    .save_moves_deferred(updated, client_id = shared$effective_client_id(), session = session,
                         rebase = function(fresh) mudanzas_mover(fresh, new_rows, facturas),
                         log_info = .ledger_log_info(keys_df, "mover_fecha", function(sub)
                           sprintf("%d factura(s) movida(s) a %s", nrow(sub), format(new_date, "%d/%m/%Y"))))
    showNotification(
      tr("tablas.lupa.aviso.movidas", n = as.character(nrow(keys_df)), fecha = format(new_date, "%d/%m/%Y")),
      type = "message", duration = 2)

  } else if (action == "restore") {
    # Remove move records for the selected invoices so they revert to their
    # original due date: each invoice's own row (T52b, mudanzas_restaurar()).
    # A provision has no move to remove (hotfix 2026-12-21): its key would
    # remove the undated move of every item of its name.
    keys_df <- keys_df[!.llaves_provision(keys_df), , drop = FALSE]
    if (!nrow(keys_df)) return()
    restore_keys <- dplyr::transmute(keys_df,
      ledger        = .data$ledger,
      Empresa       = .data$Empresa,
      Moneda        = .data$Moneda,
      Documento     = .data$Documento,
      fecha_factura = .fecha_factura_de_llaves(.data$fecha_factura),
      parcialidad   = .fecha_factura_de_llaves(.data$parcialidad)
    )
    facturas <- politica_facturas(tryCatch(shared$sap_data(), error = function(e) list()))
    updated <- mudanzas_restaurar(shared$moves_db(), restore_keys, facturas)
    shared$moves_db(updated)
    # Rebased on S3 as it is now (CM28), as the Calendario's .clear_moves():
    # only these invoices' rows leave, every other session's stay.
    .save_moves_deferred(updated, client_id = shared$effective_client_id(), session = session,
                         rebase = function(fresh) mudanzas_restaurar(fresh, restore_keys, facturas),
                         log_info = .ledger_log_info(keys_df, "restaurar_fecha", function(sub)
                           sprintf("%d factura(s) restaurada(s) a su fecha original", nrow(sub))))
    showNotification(
      tr("tablas.lupa.aviso.restauradas", n = as.character(nrow(keys_df))),
      type = "message", duration = 2)

  } else if (action == "delete") {
    # Provisions use lifecycle close, not papelera
    prov_rows <- keys_df[keys_df$source == "provision" & nzchar(keys_df$provision_id), ]
    item_rows <- keys_df[!(keys_df$source == "provision" & nzchar(keys_df$provision_id)), ]

    if (nrow(prov_rows)) {
      pids_cancel <- unique(prov_rows$provision_id)
      # T74: a failed cancel used to vanish (error = NULL) and the provision
      # was still shown "closed" and counted below. Only the ones that saved
      # are marked and counted; the rest get the error.
      pids_fallo <- character(0)
      for (pid in pids_cancel) {
        tryCatch(pasivos_provision_cancel(provision_id = pid, user = current_user,
                                          client_id = shared$effective_client_id()),
                 error = function(e) pids_fallo <<- c(pids_fallo, pid))
      }
      if (length(pids_fallo))
        showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)
      pids_cancel <- setdiff(pids_cancel, pids_fallo)
      prov_rows <- prov_rows[prov_rows$provision_id %in% pids_cancel, , drop = FALSE]
      provs_db <- tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL)
      tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
      if (!is.null(provs_db) && "id" %in% names(provs_db)) {
        mask <- !is.na(provs_db$id) & provs_db$id %in% pids_cancel
        if (any(mask)) provs_db$estado[mask] <- "closed"
        tryCatch(shared$pasivos_provisions_db(provs_db), error = function(e) NULL)
        tryCatch(bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id()), error = function(e) NULL)
      } else {
        tryCatch({ shared$pasivos_provisions_db(load_pasivos_provisions()) }, error = function(e) NULL)
      }
      if (nrow(prov_rows))
        showNotification(tr("tablas.lupa.aviso.provisiones_cerradas", n = as.character(nrow(prov_rows))),
                         type = "message", duration = 3)
    }

    # BUG (found 2026-09-03, same class already fixed for
    # .save_moves_deferred() in R/ledger_module.R -- this is search_module.R's
    # own separate implementation of the identical action, reached from
    # Vencidos/the Search modal rather than Calendario): both saves' error
    # handlers only showed a transient warning toast, never gating the
    # success notification or the log_action below -- either could silently
    # fail to persist while the user still saw "sent to papelera" and
    # Actividad still logged it as a fact. Now each retries, and the final
    # notification/log is honest about which piece (if any) never saved.
    item_save_failures <- character(0)
    if (nrow(item_rows)) {
      cid         <- tryCatch(shared$effective_client_id(), error = function(e) NULL)
      papelera_df <- tryCatch(load_papelera(client_id = cid), error = function(e) tibble::tibble())
      archive      <- item_rows
      archive$FechaEff   <- as.Date(NA)
      archive$deleted_by <- current_user
      archive$deleted_at <- Sys.time()
      papelera_df <- add_to_papelera(papelera_df, archive,
                                      ledger = "MIXED", deleted_by = current_user)
      papelera_result <- s3_save_with_retry(function()
        save_papelera(papelera_df, client_id = shared$effective_client_id()))
      if (isTRUE(papelera_result$ok)) {
        # Update shared reactive so calendars refresh without extra S3 read
        if (!is.null(shared$papelera_rv)) shared$papelera_rv(papelera_df)
      } else {
        item_save_failures <- c(item_save_failures, paste0("papelera (", papelera_result$error$message, ")"))
      }

      manual_rows <- item_rows[item_rows$source == "manual" & nzchar(item_rows$inv_id), ]
      if (nrow(manual_rows)) {
        # Read fresh from S3, same as papelera_df above -- this deletes
        # rows, so a stale in-memory read here can silently resurrect a row
        # another session already removed (found 2026-07-24, a real
        # incident).
        m <- tryCatch(load_manual(client_id = cid), error = function(e) NULL) %||% shared$manual_inv()
        m_base <- m   # what the deletes start from (CM09: applied on S3 as it is now)
        for (mid in manual_rows$inv_id) m <- delete_manual(m, mid)
        manual_result <- s3_save_with_retry(function()
          save_manual(m, client_id = shared$effective_client_id(), base = m_base, quita = manual_rows$inv_id))   # T85
        if (isTRUE(manual_result$ok)) {
          shared$manual_inv(m)
        } else {
          item_save_failures <- c(item_save_failures, paste0("manual_inv (", manual_result$error$message, ")"))
        }
      }
      if (length(item_save_failures)) {
        showNotification(
          tr("tablas.lupa.aviso.borrado_parcial", fallas = paste(item_save_failures, collapse = "; ")),
          type = "error", duration = NULL
        )
      } else {
        showNotification(tr("tablas.lupa.aviso.papelera", n = as.character(nrow(item_rows))),
                         type = "message", duration = 3)
      }
    }

    # One combined log entry per ledger for the whole deleted selection
    # (provisions + papelera items together), matching how Calendario's own
    # delete handler logs eliminar_facturas once for the full rows_to_delete
    # set regardless of source.
    .log_ledger_action(keys_df, if (!length(item_save_failures)) "eliminar_facturas" else "eliminar_facturas_fallo_guardado", function(sub)
      if (!length(item_save_failures))
        sprintf("%d factura(s) enviada(s) a papelera", nrow(sub))
      else
        sprintf("FALLO AL GUARDAR (estado parcial): %d factura(s) enviada(s) a papelera -- errores: %s",
                nrow(sub), paste(item_save_failures, collapse = "; ")))

  } else if (action %in% c("stage_all", "stage_selected")) {
    # Silently exclude provision rows — they cannot be staged as regular items.
    keys_df <- pasivos_filter_out_provisions(keys_df)
    if (!nrow(keys_df)) {
      showNotification(tr("tablas.lupa.aviso.sin_validas"),
                       type = "warning", duration = 3)
      return()
    }

    # Parse fecha from dd/mm/yyyy string
    parse_fecha <- function(s) {
      d <- tryCatch(as.Date(s, "%d/%m/%Y"), error = function(e) NA_real_)
      if (is.na(d)) tryCatch(as.Date(s), error = function(e) hoy_usuario())   # T131 A4
      else d
    }
    # Sending to the Agenda needs can_register_payments (Luis, 2026-11-03),
    # before anything is written; without it the buttons are hidden too
    # (facturas_tabla_server).
    if (!puede_o_avisa(shared, "can_register_payments", session %||% shiny::getDefaultReactiveDomain())) return()

    new_rows <- data.frame(
      id        = vapply(seq_len(nrow(keys_df)), function(x) uuid::UUIDgenerate(), character(1)),
      ledger    = keys_df$ledger,
      Empresa   = keys_df$Empresa,
      Moneda    = keys_df$Moneda,
      Documento = keys_df$Documento,
      Parte     = keys_df$Parte,
      Codigo    = trimws(keys_df$Codigo %||% ""),
      tipo_item = "factura",
      Importe   = keys_df$Importe,
      FechaVenc = as.Date(vapply(keys_df$Fecha, parse_fecha, numeric(1)),
                          origin = "1970-01-01"),
      staged_by = current_user,
      staged_at = Sys.time(),
      status    = "pending",
      # Without this, every row staged here loses its source at write time
      # and gets normalized to "sap" -- a manual entry confirmed later would
      # then never be archived out of manual_inv (found 2026-07-24, the same
      # bug as ledger_module.R's stage_all/stage_sel, in this shared
      # handler used by both Search and Vencidos' Agregar todo/selección).
      source    = ifelse(is.na(keys_df$source) | keys_df$source != "manual", SAP_B1_ERP_TYPE, "manual"),
      stringsAsFactors = FALSE
    )
    # Skip rows with blank Documento (can't key them)
    con_doc  <- nzchar(new_rows$Documento)
    new_rows <- new_rows[con_doc, , drop = FALSE]
    if (!nrow(new_rows)) {
      showNotification(tr("tablas.lupa.aviso.sin_documento"), type = "warning")
      return()
    }
    new_rows <- facturas_filas_agenda(keys_df[con_doc, , drop = FALSE], new_rows, current_user,
                                      tryCatch(shared$bancos_confirmados(), error = function(e) NULL))
    rechazadas <- attr(new_rows, "rechazadas")
    if (length(rechazadas))
      showNotification(tr("tablas.agenda.ya_confirmadas", documentos = paste(rechazadas, collapse = ", ")),
                       type = "warning", duration = 6)
    if (!nrow(new_rows)) return()
    # Read fresh from S3 first (safe_load_pagar_hoy -- mode-aware, found
    # 2026-07-25); a stale base here would silently drop another session's
    # concurrent stage/unstage. Regla 17 (T23): a failed read saves nothing
    # (it used to fall back to the session's copy); save, and only once it
    # is saved does the session show it and say so -- a failed save said
    # the error AND "✓ enviadas", with the session already showing them.
    ph_base <- tryCatch(safe_load_pagar_hoy(username = shared$current_user(),
                                            client_id = shared$effective_client_id()),
                        error = function(e) e)
    if (inherits(ph_base, "error")) {
      showNotification(tr("tablas.agenda.error_leer", error = conditionMessage(ph_base)), type = "error")
      return()
    }
    updated <- upsert_pagar_hoy(ph_base, new_rows)
    guardado <- tryCatch(save_pagar_hoy(updated, shared$current_user(), client_id = shared$effective_client_id(),
                                        base = ph_base), error = function(e) e)
    if (inherits(guardado, "error")) {
      showNotification(tr("tablas.agenda.error_guardar", error = conditionMessage(guardado)), type = "error")
      return()
    }
    shared$pagar_hoy_db(guardado)
    # Build a descriptive notification: count, companies, ledger type, total amount
    emp_str  <- paste(unique(new_rows$Empresa), collapse = ", ")
    # One total per currency, never added together (T55b: "MXN/USD" with
    # pesos and dollars summed into one figure).
    total    <- montos_por_moneda(new_rows$Importe, new_rows$Moneda)
    ledg_str <- if (all(new_rows$ledger == "AR")) tr("tablas.lupa.aviso.destino_cobros")
                else if (all(new_rows$ledger == "AP")) tr("tablas.lupa.aviso.destino_pagos")
                else tr("tablas.lupa.aviso.destino_agenda")
    showNotification(
      tr("tablas.lupa.aviso.enviadas", n = as.character(nrow(new_rows)), ledger = ledg_str, total = total),
      type = "message", duration = 4)
  }
}
