# =============================================================================
# R/pasivos_module.R
# Stage 2: Calendar integration — convert-to-item modal + manual provision
# creation from the existing Agregar Item modal.
#
# Call setup_pasivos_module(input, output, session, shared) once from app.R server.
# =============================================================================

# ── Modal UI ──────────────────────────────────────────────────────────────────

# Returns a modalDialog() pre-filled from the provision row.
# empresa_choices: character vector of Empresa options from shared$empresas_db().
pasivos_convert_modal_ui <- function(provision, liabilities, empresa_choices = character(),
                                     base = MONEDA_BASE_OMISION, primero = base) {
  p <- provision[1, , drop = FALSE]

  pago_amount <- tryCatch(pasivos_pago_amount(p),   error = function(e) NA_real_)
  pago_cur    <- tryCatch(pasivos_pago_currency(p), error = function(e) base)

  choices_emp <- sort(unique(c(p$empresa[1], empresa_choices)))
  choices_emp <- choices_emp[!is.na(choices_emp) & nzchar(choices_emp)]
  if (!length(choices_emp)) choices_emp <- p$empresa[1] %||% ""

  shiny::modalDialog(
    title     = tr("tablas.pasivos.convertir.titulo"),
    size      = "l",
    easyClose = FALSE,

    shiny::div(class = "alert alert-info mb-3",
               tr("tablas.pasivos.convertir.explica")),

    shiny::fluidRow(
      shiny::column(6,
        shiny::selectInput("pcm_empresa",   tr("tablas.pasivos.convertir.empresa"),
                           choices  = choices_emp,
                           selected = p$empresa[1] %||% choices_emp[1]),
        shiny::selectInput("pcm_moneda",    tr("tablas.pasivos.convertir.moneda"),
                           choices  = monedas_opciones(primero = primero, idioma = hd_idioma()),
                           selected = pago_cur %||% base),
        shiny::textInput("pcm_documento",   tr("tablas.pasivos.convertir.documento"),
                         value = p$documento[1] %||% ""),
        shiny::textInput("pcm_factura",     tr("comun.concepto"),
                         value = p$referencia[1] %||% "")
      ),
      shiny::column(6,
        shiny::textInput("pcm_parte",       tr("tablas.pasivos.convertir.parte_proveedor"),
                         value = p$parte[1] %||% ""),
        shiny::textInput("pcm_codigo",      tr("tablas.pasivos.convertir.codigo"),
                         value = p$codigo_parte[1] %||% ""),
        hd_numero_input("pcm_importe",  tr("tablas.pasivos.convertir.importe"),
                            formato = "monto", value = if (is.na(pago_amount)) 0 else pago_amount,
                            min   = 0)
      )
    ),
    shiny::fluidRow(
      shiny::column(6,
        shiny::dateInput("pcm_fecha", tr("tablas.pasivos.convertir.fecha_vencimiento"),
                         value     = tryCatch(as.Date(p$fecha_efectiva[1]), error = function(e) hoy_usuario()),
                         weekstart = 1, language = "es")
      ),
      shiny::column(6,
        shiny::textAreaInput("pcm_notas", tr("tablas.pasivos.convertir.notas"), rows = 3,
                             value = p$notas[1] %||% "")
      )
    ),

    footer = shiny::tagList(
      shiny::modalButton(tr("comun.cancelar")),
      shiny::actionButton("pcm_delete_provision", tr("tablas.pasivos.convertir.eliminar"),
                          class = "btn btn-outline-danger me-auto"),
      shiny::actionButton("pcm_save_provision",   tr("tablas.pasivos.convertir.guardar_provision"),
                          class = "btn btn-outline-secondary"),
      shiny::actionButton("pcm_save_only",        tr("tablas.pasivos.convertir.guardar_comprobante"),
                          class = "btn btn-default"),
      shiny::actionButton("pcm_save_and_stage",   tr("tablas.pasivos.convertir.guardar_y_agenda"),
                          class = "btn btn-primary")
    )
  )
}

# ── Manage-converted modal UI ─────────────────────────────────────────────────

# Returns a modalDialog for a provision that is already converted.
# The body is a uiOutput that the server renders reactively (inline confirm).
pasivos_manage_converted_modal_ui <- function() {
  shiny::modalDialog(
    title     = tr("tablas.pasivos.convertir.gestionar"),
    size      = "s",
    easyClose = TRUE,
    shiny::uiOutput("pcm_conv_body"),
    footer    = shiny::modalButton(tr("tablas.pasivos.convertir.cerrar"))
  )
}

# ── Shared conversion logic ────────────────────────────────────────────────────

# Is this provision's liability deleted ("Borrar", T18)? Read fresh from S3:
# another session may have deleted it while this one had the provision open.
# Since T18 a deleted liability keeps its provisional provisions (hidden with
# it), so converting one would turn a payment nobody will make into an item
# -- and, with "ingresar a Agenda", a payment in today's Agenda.
# TRUE: deleted. FALSE: checked on a table read well, and not deleted. NA:
# could not check (the read failed) -- it is money, so the callers refuse
# then too. The strict read tells "no table yet" (NULL) from "S3 did not
# answer" (an error); load_pasivos_liabilities() returns an empty table for
# both, so it can't be the one asked here.
pasivos_provision_de_borrado <- function(prov, client_id) {
  lid <- as.character(prov$liability_id[1] %||% NA_character_)
  if (is.na(lid) || !nzchar(lid)) return(FALSE)       # a manual provision has no liability
  liabs <- tryCatch(.s3_leer_para_escribir(S3_KEYS$pasivos_liabilities, client_id),
                    error = function(e) e)
  if (inherits(liabs, "error")) return(NA)
  if (is.null(liabs)) return(FALSE)                   # no liabilities table at all
  if (!is.data.frame(liabs) || !all(c("id", "estado") %in% names(liabs))) return(NA)
  any(liabs$id %in% lid & liabs$estado %in% "deleted")
}

# The notice for a conversion refused by pasivos_provision_de_borrado().
.pasivos_aviso_borrado <- function(r)
  if (is.na(r)) tr("tablas.pasivos.convertir_no_verificado") else tr("tablas.pasivos.convertir_borrado")

# Creates manual_inv row + optional pagar_hoy row + flips provision state.
# Returns list(ok, msg, manual_id, pagar_hoy_id).
.pasivos_perform_conversion <- function(input, shared, prov_id, stage_to_agenda, user) {
  # CM22: without a due date nothing is read or written -- the item would
  # never show anywhere and the provision would stay "converted". Both
  # buttons show res$msg and keep the modal open.
  if (!fecha_valida(input$pcm_fecha)) return(list(ok = FALSE, msg = tr("comun.aviso.fecha_requerida")))
  provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
  if (is.null(provs)) return(list(ok = FALSE, msg = tr("tablas.pasivos.convertir.error_tabla")))

  prov <- provs[provs$id == prov_id, , drop = FALSE]
  if (!nrow(prov) || prov$estado[1] != "provisional") {
    return(list(ok = FALSE, msg = tr("tablas.pasivos.convertir.no_disponible")))
  }
  borrado <- pasivos_provision_de_borrado(prov, shared$effective_client_id())
  if (!isFALSE(borrado))                              # deleted, or could not check
    return(list(ok = FALSE, msg = .pasivos_aviso_borrado(borrado)))
  # T66: the number field no longer stops a negative in the browser.
  if (isTRUE(as.numeric(input$pcm_importe %||% NA_real_) < 0))
    return(list(ok = FALSE, msg = tr("tablas.pasivos.manual.importe_negativo")))

  # 1. Create manual_inv row
  new_manual_id <- uuid::UUIDgenerate()
  now           <- Sys.time()

  # Provisions store empresa as initials (e.g. "NCS"); pagar_hoy and manual_inv
  # must store full company names so pagar_hoy_module and build_ledger_df match them.
  cmap         <- tryCatch(isolate(shared$company_map()), error = function(e) NULL)
  full_empresa <- {
    key <- input$pcm_empresa %||% ""
    if (!is.null(cmap) && length(cmap) && nzchar(key)) {
      # cmap is a named character vector (initials → full name).
      # Single [ never throws for missing keys; [[ throws "subscript out of bounds".
      looked_up <- unname(cmap[key])
      if (!is.na(looked_up)) looked_up else key
    } else {
      key
    }
  }

  # Field-by-field diff between the provision's original implied values and
  # what's actually being saved -- the review form lets the user edit
  # empresa/moneda/documento/parte/codigo/importe/fecha/notas before
  # finalizing, and "did they change anything" is exactly the "who approved
  # what, how" question this audit trail needs to answer, not just that a
  # conversion happened (2026-07-30).
  orig_documento <- {
    d <- trimws(prov$documento[1] %||% "")
    if (nzchar(d)) d else paste0("CONV_", prov_id)
  }
  .cmp <- function(a, b) !identical(as.character(a) %||% "", as.character(b) %||% "")
  content_diff <- Filter(Negate(is.null), list(
    if (.cmp(prov$empresa[1], input$pcm_empresa))
      list(field = "empresa",   before = prov$empresa[1],                  after = input$pcm_empresa),
    if (.cmp(prov$moneda_pago[1], input$pcm_moneda))
      list(field = "moneda",    before = prov$moneda_pago[1],              after = input$pcm_moneda),
    if (.cmp(orig_documento, trimws(input$pcm_documento %||% "")))
      list(field = "documento", before = orig_documento,                   after = trimws(input$pcm_documento %||% "")),
    if (.cmp(prov$parte[1], input$pcm_parte))
      list(field = "parte",     before = prov$parte[1],                    after = input$pcm_parte),
    if (.cmp(prov$codigo_parte[1], input$pcm_codigo))
      list(field = "codigo",    before = prov$codigo_parte[1],             after = input$pcm_codigo),
    if (.cmp(pasivos_pago_amount(prov), as.numeric(input$pcm_importe)))
      list(field = "importe",   before = pasivos_pago_amount(prov),        after = as.numeric(input$pcm_importe)),
    if (.cmp(as.character(prov$fecha_efectiva[1]), as.character(as.Date(input$pcm_fecha))))
      list(field = "fecha",     before = as.character(prov$fecha_efectiva[1]), after = as.character(as.Date(input$pcm_fecha))),
    if (.cmp(prov$notas[1], input$pcm_notas))
      list(field = "notas",     before = prov$notas[1],                    after = input$pcm_notas)
  ))

  new_manual <- tibble::tibble(
    id                     = new_manual_id,
    ledger                 = "AP",
    Empresa                = full_empresa,
    Moneda                 = input$pcm_moneda,
    Documento              = {
      doc_raw <- trimws(input$pcm_documento %||% "")
      if (nzchar(doc_raw)) doc_raw else paste0("CONV_", prov_id)
    },
    Factura                = input$pcm_factura,
    Parte                  = input$pcm_parte,
    Codigo                 = input$pcm_codigo,
    Importe                = as.numeric(input$pcm_importe),
    `Abono futuro`         = NA_real_,
    `Fecha de vencimiento` = as.Date(input$pcm_fecha),
    Notas                  = input$pcm_notas,
    created_by             = user,
    created_at             = now,
    updated_at             = now,
    provision_id           = prov_id,
    liability_id           = prov$liability_id[1],
    referencia             = prov$referencia[1] %||% ""
  )

  # Read fresh from S3 rather than trusting this session's possibly stale
  # in-memory copy (found 2026-07-24, a real incident) -- pure append with
  # a fresh UUID, so no batch-matching logic needs adjusting, just the
  # source of the read.
  manual_df <- tryCatch(load_manual(client_id = shared$effective_client_id()),
                        error = function(e) NULL) %||% shared$manual_inv()
  manual_base <- manual_df   # CM09: only the new row is applied on S3 as it is now
  manual_df <- dplyr::bind_rows(manual_df, new_manual)
  shared$manual_inv(manual_df)
  # T74: a failed save used to be a warning() and the conversion went on
  # over a row that was never written. Now it stops here, the screen goes
  # back to what S3 holds, and the caller shows the error.
  fallo_manual <- tryCatch({ save_manual(manual_df, client_id = shared$effective_client_id(), base = manual_base); NULL },
                           error = function(e) e)
  if (!is.null(fallo_manual)) {
    warning("[pasivos] save_manual failed: ", conditionMessage(fallo_manual))
    shared$manual_inv(manual_base)
    return(list(ok = FALSE, msg = tr("comun.error_guardar"),
                manual_id = NA_character_, pagar_hoy_id = NA_character_))
  }

  # 2. Optional: stage to pagar_hoy
  # Re-derive the staged row from the manual_inv row that now actually exists
  # (manual_df, just bound above) instead of rebuilding it from the modal's
  # raw input a second time -- keeps Agenda a mirror of the root write rather
  # than a second, independently-computed copy that can drift from it.
  new_pagar_hoy_id <- NA_character_
  if (stage_to_agenda) {
    new_pagar_hoy_id <- uuid::UUIDgenerate()
    manual_row <- manual_df[manual_df[["id"]] == new_manual_id, , drop = FALSE]
    new_ph_row <- stage_manual_row_to_agenda(manual_row, user)
    new_ph_row[["id"]] <- new_pagar_hoy_id
    # Read fresh from S3 first (safe_load_pagar_hoy -- mode-aware, found
    # 2026-07-25); a stale base here would silently drop another session's
    # concurrent stage/unstage.
    ph_base <- tryCatch(safe_load_pagar_hoy(username = user, client_id = shared$effective_client_id()),
                        error = function(e) NULL) %||% shared$pagar_hoy_db()
    ph_df <- upsert_pagar_hoy(
      ph_base,
      new_ph_row,
      keys = c("ledger", "Empresa", "Moneda", "Documento")
    )
    shared$pagar_hoy_db(ph_df)
    # T74: the manual row is already saved, so the conversion goes on; only
    # the Agenda step failed -- it is undone on screen and the user is told
    # (it used to be a warning() only).
    fallo_ph <- tryCatch({ save_pagar_hoy(ph_df, user, client_id = shared$effective_client_id(), base = ph_base); NULL },
                         error = function(e) e)
    if (!is.null(fallo_ph)) {
      warning("[pasivos] save_pagar_hoy failed: ", conditionMessage(fallo_ph))
      shared$pagar_hoy_db(ph_base)
      new_pagar_hoy_id <- NA_character_
      shiny::showNotification(tr("tablas.agenda.error_guardar", error = conditionMessage(fallo_ph)),
                              type = "error", duration = NULL)
    }
  }

  # 3. Flip provision state via engine (writes audit log)
  result <- tryCatch(
    pasivos_provision_convert(
      provision_id  = prov_id,
      manual_inv_id = new_manual_id,
      pagar_hoy_id  = new_pagar_hoy_id,
      user          = user,
      client_id     = shared$effective_client_id(),
      content_diff  = if (length(content_diff)) content_diff else NULL
    ),
    error = function(e) e
  )

  if (inherits(result, "error")) {
    return(list(ok    = FALSE,
                msg   = tr("tablas.pasivos.convertir.estado_fallo", error = conditionMessage(result)),
                manual_id    = new_manual_id,
                pagar_hoy_id = new_pagar_hoy_id))
  }

  list(ok = TRUE, manual_id = new_manual_id, pagar_hoy_id = new_pagar_hoy_id)
}

# ── Server observers ──────────────────────────────────────────────────────────

# Call once from app.R server.
# PV-2: TRUE when a session of `nivel` may run the provisions refresh: it may
# read both Pasivos tables (T69b, nivel_reactivo_permitido()). Compras, an
# unknown tier or no tier: FALSE.
pasivos_refresco_permitido <- function(nivel) {
  if (is.null(nivel) || !length(nivel) || is.na(nivel[1]) || !nzchar(nivel[1])) return(FALSE)
  isTRUE(tryCatch(nivel_reactivo_permitido(nivel[1], "pasivos_liabilities_db") &&
                    nivel_reactivo_permitido(nivel[1], "pasivos_provisions_db"),
                  error = function(e) FALSE))
}

setup_pasivos_module <- function(input, output, session, shared) {

  # The client's base currency (T33), read without a dependency: what a
  # selector starts on when nothing else says. Never a fixed code.
  base_moneda <- function() shiny::isolate(tryCatch(shared$moneda_base_cliente()$moneda,
                                                    error = function(e) NULL)) %||% MONEDA_BASE_OMISION
  # What a currency selector puts on top: the base, then the currencies of
  # this client's liabilities and provisions; the rest of the catalog below.
  monedas_primero <- function() monedas_en_datos(
    shiny::isolate(tryCatch(c(shared$pasivos_liabilities_db()$moneda_pago, shared$pasivos_provisions_db()$moneda_pago),
                            error = function(e) character())), base_moneda())

  # PV-2: the provisions brought up to date once a day per client (variable
  # rates with the index in force, recurring ones to their horizon), when the
  # session's client is known. A failure is logged and changes nothing.
  # Only in a session whose effective tier may read Pasivos
  # (pasivos_refresco_permitido): for Compras the T69b gate gives Pasivos'
  # data empty, and nothing here may ever start from that. An unknown tier
  # (not resolved yet) does not run it; it is asked again when the tier
  # changes. (A shared without effective_client_id -- a test's, a piece's --
  # never trips it: the client is then NULL and nothing runs.)
  cliente_sesion <- function() tryCatch(shared$effective_client_id(), error = function(e) NULL)
  nivel_sesion   <- function() tryCatch(as.character(session$userData$hd_nivel_efectivo())[1], error = function(e) NULL)
  shiny::observeEvent(list(cliente_sesion(), nivel_sesion()), ignoreNULL = FALSE, {
    cid <- cliente_sesion()
    if (is.null(cid) || !nzchar(cid)) return()
    if (!pasivos_refresco_permitido(nivel_sesion())) return()
    res <- tryCatch(pasivos_refrescar_provisiones(cid, hoy = hoy_cliente(shared)),
                    error = function(e) { message("[pasivos] refresco ", cid, " failed: ", conditionMessage(e)); NULL })
    if (!is.null(res) && identical(res$hecho, TRUE) && !is.null(res$cambios) && nrow(res$cambios) && !is.null(res$tabla)) {
      shared$pasivos_provisions_db(res$tabla)
      tryCatch(bump_sync_version("pasivos_provisions_db", client_id = cid), error = function(e) NULL)
    }
  })

  rv <- shiny::reactiveValues(
    pending_provision_id = NULL,
    conv_prov_id         = NULL,   # provision id being managed in convert-mgmt modal
    conv_mgmt_view       = "main"  # "main" | "confirm_undo" | "confirm_delete"
  )

  # ── Lightning-bolt click → open convert modal ─────────────────────────────
  shiny::observeEvent(input$pasivos_convert_request, ignoreInit = TRUE, {
    prov_id <- input$pasivos_convert_request
    if (is.null(prov_id) || !nzchar(prov_id %||% "")) return()

    user <- tryCatch(shared$current_user(), error = function(e) "")

    if (!has_capability(user, "pasivos.convert_to_item")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.sin_permiso_convertir"), type = "error")
      tryCatch(pasivos_log_audit(
        action_type = "capability.denied",
        user        = user,
        target_kind = "provision", target_id = prov_id,
        notes       = "convert_to_item",
        client_id   = shared$effective_client_id()
      ), error = function(e) NULL)
      return()
    }

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error")
      return()
    }
    prov <- provs[provs$id == prov_id, , drop = FALSE]
    if (!nrow(prov)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error")
      return()
    }
    if (prov$estado[1] %in% c("converted", "item_confirmed")) {
      rv$conv_prov_id   <- prov_id
      rv$conv_mgmt_view <- "main"
      shiny::showModal(pasivos_manage_converted_modal_ui())
      return()
    }
    if (identical(prov$estado[1], "provisional")) {
      borrado <- pasivos_provision_de_borrado(prov, shared$effective_client_id())
      if (!isFALSE(borrado)) {                        # deleted, or could not check
        shiny::showNotification(.pasivos_aviso_borrado(borrado), type = "warning")
        return()
      }
    }
    if (prov$estado[1] != "provisional") {
      shiny::showNotification(
        tr("tablas.pasivos.aviso.no_disponible_conversion"), type = "warning")
      return()
    }

    rv$pending_provision_id <- prov_id

    liabs          <- tryCatch(load_pasivos_liabilities(client_id = shared$effective_client_id()), error = function(e) NULL)
    empresa_choices <- tryCatch(sort(names(shared$company_map())),
                                error = function(e) character(0))

    shiny::showModal(pasivos_convert_modal_ui(prov, liabs, empresa_choices, base = base_moneda(), primero = monedas_primero()))
  })

  # ── pcm_delete_provision: Prompt confirmation before deleting ────────────
  shiny::observeEvent(input$pcm_delete_provision, ignoreInit = TRUE, {
    if (!pasivos_autoriza("pasivos.edit_provision")) return()
    prov_id <- rv$pending_provision_id
    if (is.null(prov_id)) return()
    shiny::showModal(shiny::modalDialog(
      title     = tr("tablas.pasivos.convertir.eliminar_pregunta"),
      size      = "s",
      easyClose = TRUE,
      shiny::p(tr("tablas.pasivos.convertir.eliminar_explica")),
      footer = shiny::tagList(
        shiny::modalButton(tr("comun.cancelar")),
        shiny::actionButton("pcm_delete_confirm", tr("tablas.pasivos.convertir.si_eliminar"),
                            class = "btn btn-danger")
      )
    ))
  })

  # ── pcm_delete_confirm: Actually remove the provision ─────────────────────
  shiny::observeEvent(input$pcm_delete_confirm, ignoreInit = TRUE, {
    if (!pasivos_autoriza("pasivos.edit_provision")) return()
    prov_id <- rv$pending_provision_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error"); return()
    }
    provs_base <- provs   # CM09: the save applies only this change on S3 as it is now
    idx <- which(provs$id == prov_id)
    if (!length(idx)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error")
      shiny::removeModal(); return()
    }
    if (provs$estado[idx[1]] != "provisional") {
      shiny::showNotification(
        tr("tablas.pasivos.aviso.solo_provisional"), type = "warning")
      shiny::removeModal(); return()
    }

    now      <- Sys.time()
    prov_row <- provs[idx[1], , drop = FALSE]
    amount_del <- if (!is.na(prov_row$amount_pago_override[1]))
      prov_row$amount_pago_override[1] else prov_row$amount_pago[1]

    # Soft-delete: mark estado, keep the row in S3 forever for compliance
    provs$estado[idx]          <- "deleted"
    provs$last_edited_by[idx]  <- user
    provs$last_edited_at[idx]  <- now

    ok <- tryCatch({ save_pasivos_provisions(provs, client_id = shared$effective_client_id(), base = provs_base); TRUE },
                   error = function(e) {
                     shiny::showNotification(tr("tablas.pasivos.aviso.error", error = conditionMessage(e)),
                                             type = "error"); FALSE
                   })
    if (!ok) return()
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    shared$pasivos_provisions_db(provs)
    bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())

    # Archive a copy to the unified papelera (same S3 store used by all modules)
    tryCatch({
      papelera_df <- tryCatch(load_papelera(client_id = shared$effective_client_id()), error = function(e) .schema_papelera())
      papelera_detail <- data.frame(
        id       = prov_row$id[1],
        source   = "provision",
        Empresa  = prov_row$empresa[1]    %||% "",
        Moneda   = prov_row$moneda_pago[1] %||% NA_character_,
        Documento = prov_row$documento[1] %||% "",
        Parte    = prov_row$parte[1]       %||% "",
        Importe  = amount_del              %||% 0,
        FechaEff = prov_row$fecha_efectiva[1],
        stringsAsFactors = FALSE
      )
      papelera_df <- add_to_papelera(papelera_df, papelera_detail,
                                     ledger = "AP", deleted_by = user)
      save_papelera(papelera_df, client_id = shared$effective_client_id())
      if (!is.null(shared$papelera_rv)) shared$papelera_rv(papelera_df)
    }, error = function(e) {
      message("[pasivos] papelera write failed: ", conditionMessage(e))
      shiny::showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)   # T74
    })

    tryCatch(pasivos_log_audit(
      action_type = "provision.deleted",
      user        = user,
      target_kind = "provision", target_id = prov_id,
      notes       = "soft-deleted via convert modal; archived to papelera",
      client_id   = shared$effective_client_id()
    ), error = function(e) NULL)

    rv$pending_provision_id <- NULL
    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.aviso.eliminada"), type = "message", duration = 3)
  })

  # ── pcm_save_provision: Save edits back to the provision without converting ─
  shiny::observeEvent(input$pcm_save_provision, ignoreInit = TRUE, {
    if (!pasivos_autoriza("pasivos.edit_provision")) return()
    prov_id <- rv$pending_provision_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")
    # CM22: a cleared date used to keep the old one and still say
    # "actualizada"; now it is said and nothing is saved.
    if (!fecha_valida(input$pcm_fecha)) {
      shiny::showNotification(tr("comun.aviso.fecha_requerida"), type = "error"); return()
    }
    # T66: the number field no longer stops a negative in the browser.
    if (isTRUE(as.numeric(input$pcm_importe %||% NA_real_) < 0)) {
      shiny::showNotification(tr("tablas.pasivos.manual.importe_negativo"), type = "error"); return()
    }

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error"); return()
    }
    provs_base <- provs   # CM09: the save applies only this change on S3 as it is now
    idx <- which(provs$id == prov_id)
    if (!length(idx)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error"); return()
    }

    # Snapshot before mutation -- same as pasivos_engine.R's convert/confirm/
    # cancel/revive handlers, which all capture `before` this way. This
    # handler previously logged only `after` (and only 3 of the ~7 editable
    # fields), so an inline provision edit had no recorded "changed from"
    # value at all -- found 2026-09-03 while extending Bancos/Pasivos
    # activity logging.
    before <- as.list(provs[idx, ])

    now       <- Sys.time()
    new_fecha <- tryCatch(as.Date(input$pcm_fecha), error = function(e) as.Date(NA))
    new_imp   <- as.numeric(input$pcm_importe %||% NA_real_)

    provs$empresa[idx]       <- input$pcm_empresa   %||% provs$empresa[idx]
    provs$moneda_pago[idx]   <- input$pcm_moneda    %||% provs$moneda_pago[idx]
    provs$parte[idx]         <- input$pcm_parte     %||% provs$parte[idx]
    provs$codigo_parte[idx]  <- input$pcm_codigo    %||% provs$codigo_parte[idx]
    provs$documento[idx]     <- input$pcm_documento %||% provs$documento[idx]
    provs$referencia[idx]    <- input$pcm_factura   %||% provs$referencia[idx]
    provs$notas[idx]         <- input$pcm_notas     %||% provs$notas[idx]
    if (!is.na(new_imp))
      provs$amount_pago_override[idx] <- new_imp
    if (!is.na(new_fecha)) {
      provs$fecha_efectiva[idx]          <- new_fecha
      provs$fecha_efectiva_override[idx] <- new_fecha
    }
    provs$last_edited_by[idx] <- user
    provs$last_edited_at[idx] <- now

    ok <- tryCatch({ save_pasivos_provisions(provs, client_id = shared$effective_client_id(), base = provs_base); TRUE },
                   error = function(e) {
                     shiny::showNotification(tr("tablas.pasivos.aviso.error", error = conditionMessage(e)),
                                             type = "error"); FALSE
                   })
    if (!ok) return()

    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    shared$pasivos_provisions_db(provs)
    bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())
    tryCatch(pasivos_log_audit(
      action_type = "provision.edited",
      user        = user,
      target_kind = "provision", target_id = prov_id,
      before      = before,
      after       = as.list(provs[idx, ]),
      notes       = "inline provision edit via convert modal",
      client_id   = shared$effective_client_id()
    ), error = function(e) NULL)

    rv$pending_provision_id <- NULL
    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.aviso.actualizada"), type = "message", duration = 3)
  })

  # ── pcm_save_only: Guardar como item (no agenda staging) ─────────────────
  shiny::observeEvent(input$pcm_save_only, ignoreInit = TRUE, {
    prov_id <- rv$pending_provision_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")

    if (!has_capability(user, "pasivos.convert_to_item")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.sin_permiso"), type = "error"); return()
    }

    res <- .pasivos_perform_conversion(input, shared, prov_id,
                                       stage_to_agenda = FALSE, user = user)
    if (!res$ok) {
      shiny::showNotification(res$msg, type = "error"); return()
    }
    rv$pending_provision_id <- NULL
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    tryCatch({
      shared$pasivos_provisions_db(load_pasivos_provisions(client_id = shared$effective_client_id()))
    }, error = function(e) NULL)
    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.aviso.convertida"), type = "message")
  })

  # ── pcm_save_and_stage: Guardar y agregar a Agenda de hoy ────────────────
  shiny::observeEvent(input$pcm_save_and_stage, ignoreInit = TRUE, {
    prov_id <- rv$pending_provision_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")

    if (!has_capability(user, "pasivos.convert_to_item")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.sin_permiso"), type = "error"); return()
    }

    res <- .pasivos_perform_conversion(input, shared, prov_id,
                                       stage_to_agenda = TRUE, user = user)
    if (!res$ok) {
      shiny::showNotification(res$msg, type = "error"); return()
    }
    rv$pending_provision_id <- NULL
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    tryCatch({
      shared$pasivos_provisions_db(load_pasivos_provisions(client_id = shared$effective_client_id()))
    }, error = function(e) NULL)
    shiny::removeModal()
    shiny::showNotification(
      tr("tablas.pasivos.aviso.convertida_agenda"), type = "message")
  })

  # ── me_save_as_provision: Create orphan provision from Agregar Item modal ─
  shiny::observeEvent(input$me_save_as_provision, ignoreInit = TRUE, {
    user <- tryCatch(shared$current_user(), error = function(e) "")

    if (!has_capability(user, "pasivos.create_provision_manual")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.sin_permiso_crear"), type = "error")
      return()
    }
    # CM22: a provision with no date never shows in the Tabla or Calendario.
    if (!fecha_valida(input$me_fecha)) {
      shiny::showNotification(tr("comun.aviso.fecha_requerida"), type = "error"); return()
    }
    # T66: me_importe is a hd_numero_input() (manual entry, E2): the browser no
    # longer stops a negative, and a text arrives as NA (it used to become 0).
    me_imp <- suppressWarnings(as.numeric(input$me_importe %||% NA_real_))
    if (length(me_imp) != 1L || is.na(me_imp) || me_imp < 0) {
      shiny::showNotification(tr("tablas.pasivos.manual.importe_invalido"), type = "error"); return()
    }

    shinyjs::disable("me_save_as_provision")
    on.exit(shinyjs::enable("me_save_as_provision"), add = TRUE)

    new_id  <- uuid::UUIDgenerate()
    now     <- Sys.time()
    empresa <- input$me_empresa %||% ""

    new_prov <- tibble::tibble(
      id                       = new_id,
      liability_id             = NA_character_,
      origin                   = "manual",
      occurrence_index         = NA_integer_,
      estado                   = "provisional",
      fecha_calculada          = as.Date(input$me_fecha),
      fecha_efectiva           = as.Date(input$me_fecha),
      policy_ids               = NA_character_,
      empresa                  = empresa,
      parte                    = input$me_parte %||% "",
      codigo_parte             = input$me_codigo %||% "",
      moneda_pago              = input$me_moneda %||% base_moneda(),
      cotizado_en              = NA_character_,
      amount_pago              = as.numeric(input$me_importe %||% 0),
      amount_cotizado          = NA_real_,
      fx_rate_used             = NA_real_,
      componente_capital       = NA_real_,
      componente_interes       = NA_real_,
      componente_fees          = NA_real_,
      componente_iva           = NA_real_,
      amount_pago_override     = NA_real_,
      amount_cotizado_override = NA_real_,
      fecha_efectiva_override  = as.Date(NA),
      documento                = input$me_documento %||% "",
      referencia               = input$me_factura %||% "",   # the modal's Concepto (T73: no input is me_referencia)
      notas                    = input$me_notas %||% "",
      manual_inv_id            = NA_character_,
      pagar_hoy_id             = NA_character_,
      bancos_conf_id           = NA_character_,
      reverted_count           = 0L,
      generated_by             = user,
      generated_at             = now,
      last_edited_by           = user,
      last_edited_at           = now
    )

    existing <- tryCatch(shared$pasivos_provisions_db(),
                         error = function(e) .schema_pasivos_provision())
    if (is.null(existing) || !is.data.frame(existing))
      existing <- .schema_pasivos_provision()

    provs <- dplyr::bind_rows(existing, new_prov)
    save_ok <- tryCatch({
      save_pasivos_provisions(provs, client_id = shared$effective_client_id(), base = existing)
      TRUE
    }, error = function(e) {
      shiny::showNotification(
        tr("tablas.pasivos.aviso.error_guardar", error = conditionMessage(e)),
        type = "error", duration = 15
      )
      FALSE
    })
    if (!save_ok) return()

    tryCatch(pasivos_log_audit(
      action_type = "provision.generated",
      user        = user,
      empresa     = empresa,
      target_kind = "provision",
      target_id   = new_id,
      after       = list(
        id = new_id, origin = "manual", estado = "provisional",
        empresa = empresa, moneda_pago = input$me_moneda %||% base_moneda(),
        amount_pago = input$me_importe %||% 0,
        fecha_efectiva = as.character(input$me_fecha),
        documento = input$me_documento %||% "", referencia = input$me_factura %||% ""
      ),
      notes     = "manual orphan provision via Agregar modal",
      client_id = shared$effective_client_id()
    ), error = function(e) NULL)
    # C (Alertas del equipo): only after the save; never throws.
    avisos_actividad(shared$effective_client_id(), "crear_provision", user, list(cuerpo = empresa))

    # Refresh the shared reactive so the AP calendar picks up the new provision.
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    tryCatch(shared$pasivos_provisions_db(provs), error = function(e) NULL)
    bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())

    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.manual_creada"), type = "message")
  })

  # ── Cell click → open the same convert/edit modal ────────────────────────
  # Replaces the old pasivos_cell_editor: clicking any provision cell now
  # opens the full panel (Guardar provisión / Convertir / Eliminar).
  shiny::observeEvent(input$pasivos_cell_click, ignoreInit = TRUE, {
    prov_id <- input$pasivos_cell_click %||% ""
    if (!nzchar(prov_id)) return()

    user <- tryCatch(shared$current_user(), error = function(e) "")

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error"); return()
    }
    prov <- provs[provs$id == prov_id, , drop = FALSE]
    if (!nrow(prov)) {
      shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error"); return()
    }
    if (prov$estado[1] %in% c("converted", "item_confirmed")) {
      rv$conv_prov_id   <- prov_id
      rv$conv_mgmt_view <- "main"
      shiny::showModal(pasivos_manage_converted_modal_ui())
      return()
    }
    if (!prov$estado[1] %in% c("provisional")) {
      shiny::showNotification(
        tr("tablas.pasivos.aviso.no_disponible_conversion"), type = "warning"); return()
    }

    if (!has_capability(user, "pasivos.convert_to_item")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.sin_permiso_convertir"), type = "error")
      return()
    }

    rv$pending_provision_id <- prov_id

    liabs           <- tryCatch(load_pasivos_liabilities(client_id = shared$effective_client_id()), error = function(e) NULL)
    empresa_choices <- tryCatch(sort(names(shared$company_map())),
                                error = function(e) character(0))

    shiny::showModal(pasivos_convert_modal_ui(prov, liabs, empresa_choices, base = base_moneda(), primero = monedas_primero()))
  })

  # ── Manage-converted modal body (rendered reactively inside the open modal) ──
  # Reads shared$pasivos_provisions_db()/shared$manual_inv() directly (not a
  # fresh load_*() S3 call) so this renderUI is a genuine reactive dependency,
  # not a one-time snapshot -- it now redraws live while open whenever either
  # changes, whether from THIS session's own action or (since both are
  # sync_bus-registered) another session's, same as R/ledger_module.R's day
  # modal and R/interco_module.R's own observe() block. The ~8s sync_bus
  # window this trades against an always-fresh S3 read is the right tradeoff
  # here -- the whole point is to catch a concurrent change while this
  # display-only management modal sits open, not to shave a few seconds off
  # a single read.
  output$pcm_conv_body <- shiny::renderUI({
    prov_id <- rv$conv_prov_id
    if (is.null(prov_id)) return(NULL)
    view <- rv$conv_mgmt_view %||% "main"

    provs <- tryCatch(shared$pasivos_provisions_db(), error = function(e) NULL)
    if (is.null(provs)) return(shiny::p(class = "text-danger", tr("tablas.pasivos.convertir.error_datos")))
    prov <- provs[provs$id == prov_id, , drop = FALSE]
    if (!nrow(prov)) return(shiny::p(class = "text-warning", tr("tablas.pasivos.convertir.no_encontrada")))

    amount   <- if (!is.na(prov$amount_pago_override[1])) prov$amount_pago_override[1] else prov$amount_pago[1]
    moneda   <- prov$moneda_pago[1] %||% base_moneda()
    estado   <- prov$estado[1]
    is_conf  <- estado == "item_confirmed"
    # banxico-fix: quoted in USD, paid in MXN -> today's FIX, "≈" (display only)
    fx_hoy   <- if (exists(".fx_para_mostrar", mode = "function")) .fx_para_mostrar() else NULL
    ax       <- if (exists("fx_monto_aprox", mode = "function")) fx_monto_aprox(prov$amount_cotizado[1], prov$cotizado_en[1],
                  prov$moneda_pago[1], prov$amount_pago_override[1], fx_hoy) else list(aprox = FALSE)
    importe_txt <- if (isTRUE(ax$aprox))
      shiny::span(title = fx_aprox_ayuda(fx_hoy), "≈ ", monto_moneda(ax$importe_aprox, moneda))
    else monto_moneda(amount, moneda)   # "1,234.56 MXN", the code after (T55b)

    manual_df <- tryCatch(shared$manual_inv(), error = function(e) NULL)
    man_row <- if (!is.null(manual_df) && "provision_id" %in% names(manual_df))
      manual_df[!is.na(manual_df$provision_id) & manual_df$provision_id == prov_id, , drop = FALSE]
    else data.frame()

    if (view == "main") {
      shiny::tagList(
        shiny::div(class = "mb-3 p-2 bg-light rounded border-start border-3 border-warning",
          shiny::tags$dl(class = "row mb-0 small",
            shiny::tags$dt(class = "col-5", tr("tablas.pasivos.convertir.empresa")),
            shiny::tags$dd(class = "col-7 mb-0", prov$empresa[1] %||% "—"),
            shiny::tags$dt(class = "col-5", tr("tablas.pasivos.convertir.parte")),
            shiny::tags$dd(class = "col-7 mb-0", prov$parte[1] %||% "—"),
            shiny::tags$dt(class = "col-5", tr("tablas.pasivos.convertir.importe")),
            shiny::tags$dd(class = "col-7 mb-0", importe_txt),
            shiny::tags$dt(class = "col-5", tr("tablas.pasivos.convertir.fecha")),
            shiny::tags$dd(class = "col-7 mb-0", format(as.Date(prov$fecha_efectiva[1]), "%d/%m/%Y")),
            if (nrow(man_row)) shiny::tagList(
              shiny::tags$dt(class = "col-5", tr("tablas.pasivos.convertir.documento")),
              shiny::tags$dd(class = "col-7 mb-0", man_row$Documento[1] %||% "—")
            )
          )
        ),
        if (is_conf)
          shiny::div(class = "alert alert-warning small py-2",
            hd_icono("triangle-exclamation", "ambar"), tr("tablas.pasivos.convertir.ya_confirmado"))
        else NULL,
        shiny::div(class = "d-flex gap-2 mt-2",
          if (!is_conf)
            shiny::actionButton("pcm_conv_want_undo",
                                tr("tablas.pasivos.convertir.deshacer"),
                                class = "btn btn-sm btn-outline-secondary")
          else NULL,
          shiny::actionButton("pcm_conv_want_delete",
                              tr("tablas.pasivos.convertir.eliminar_definitivo"), icon = hd_icono("trash"),
                              class = "btn btn-sm btn-outline-danger")
        )
      )

    } else if (view == "confirm_undo") {
      shiny::tagList(
        shiny::div(class = "alert alert-warning",
          shiny::tags$strong(hd_icono("triangle-exclamation", "ambar"), tr("tablas.pasivos.convertir.deshacer_pregunta")),
          shiny::tags$p(class = "mb-0 mt-1 small",
            tr("tablas.pasivos.convertir.deshacer_explica"))
        ),
        shiny::div(class = "d-flex gap-2",
          shiny::actionButton("pcm_conv_cancel_action", tr("comun.cancelar"),
                              class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton("pcm_do_undo_conversion", tr("tablas.pasivos.convertir.confirmar"),
                              class = "btn btn-sm btn-warning")
        )
      )

    } else if (view == "confirm_delete") {
      shiny::tagList(
        shiny::div(class = "alert alert-danger",
          shiny::tags$strong(hd_icono("triangle-exclamation", "rojo"), tr("tablas.pasivos.convertir.eliminar_definitivo_pregunta")),
          shiny::tags$p(class = "mb-0 mt-1 small",
            if (estado == "item_confirmed") tr("tablas.pasivos.convertir.eliminar_definitivo_explica_bancos")
            else tr("tablas.pasivos.convertir.eliminar_definitivo_explica"))
        ),
        shiny::div(class = "d-flex gap-2",
          shiny::actionButton("pcm_conv_cancel_action", tr("comun.cancelar"),
                              class = "btn btn-sm btn-outline-secondary"),
          shiny::actionButton("pcm_do_delete_converted", tr("tablas.pasivos.convertir.eliminar_icono"), icon = hd_icono("trash"),
                              class = "btn btn-sm btn-danger")
        )
      )
    }
  })

  # ── Inline-confirm state transitions ──────────────────────────────────────────
  shiny::observeEvent(input$pcm_conv_want_undo,   { rv$conv_mgmt_view <- "confirm_undo"   }, ignoreInit = TRUE)
  shiny::observeEvent(input$pcm_conv_want_delete, { rv$conv_mgmt_view <- "confirm_delete" }, ignoreInit = TRUE)
  shiny::observeEvent(input$pcm_conv_cancel_action, { rv$conv_mgmt_view <- "main"         }, ignoreInit = TRUE)

  # ── pcm_do_undo_conversion: revert converted provision ────────────────────────
  shiny::observeEvent(input$pcm_do_undo_conversion, ignoreInit = TRUE, {
    if (!pasivos_autoriza("pasivos.convert_to_item")) return()
    prov_id <- rv$conv_prov_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")
    now  <- Sys.time()

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) { shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error"); return() }
    provs_base <- provs   # CM09: the save applies only this change on S3 as it is now
    idx <- which(provs$id == prov_id)
    if (!length(idx)) { shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error"); return() }
    # Paid: the UI hides this button, but the server must refuse too, or the
    # Bancos confirmation is left with no provision (see PROVISION_PAGADA).
    if (length(provisiones_pagadas(provs[idx[1], , drop = FALSE], prov_id))) {
      shiny::showNotification(tr("pasivos.deshacer_pagada_bloqueado"), type = "warning")
      shiny::removeModal(); return()
    }
    if (!provs$estado[idx[1]] %in% c("converted", "item_confirmed")) {
      shiny::showNotification(tr("tablas.pasivos.aviso.no_revertible"), type = "warning")
      shiny::removeModal(); return()
    }

    manual_inv_id <- provs$manual_inv_id[idx[1]]
    pagar_hoy_id  <- provs$pagar_hoy_id[idx[1]]

    # 1. Remove manual_inv entry — capture details first for pagar_hoy cleanup below
    mi <- tryCatch(load_manual(client_id = shared$effective_client_id()), error = function(e) NULL)
    mi_details <- NULL
    if (!is.null(mi) && "id" %in% names(mi) && !is.na(manual_inv_id) && nzchar(manual_inv_id %||% "")) {
      mi_details <- mi[!is.na(mi$id) & mi$id == manual_inv_id, , drop = FALSE]
      if (!nrow(mi_details)) mi_details <- NULL
      mi_new <- mi[!(!is.na(mi$id) & mi$id == manual_inv_id), , drop = FALSE]
      tryCatch(save_manual(mi_new, client_id = shared$effective_client_id(), base = mi, quita = manual_inv_id), error = function(e)
        shiny::showNotification(tr("tablas.pasivos.aviso.error_manual_inv", error = e$message), type = "warning"))
      if (!is.null(shared$manual_inv)) shared$manual_inv(mi_new)
    }

    # 2. Remove pagar_hoy (pending only) — by FK id, by provision_id, and by
    #    business key so calendar-staged rows (no FK) are also cleaned up.
    # Read fresh from S3 first, not this session's possibly-stale in-memory
    # copy -- this removes rows, so a stale read can silently resurrect a
    # row another session already removed or drop one it just added (same
    # race class as the manual_inv incident fixed 2026-07-24).
    ph <- tryCatch(safe_load_pagar_hoy(username = user, client_id = shared$effective_client_id()), error = function(e) NULL) %||%
          (if (!is.null(shared$pagar_hoy_db)) shared$pagar_hoy_db() else NULL)
    if (!is.null(ph) && nrow(ph) > 0) {
      rm_mask <- rep(FALSE, nrow(ph))
      if (!is.na(pagar_hoy_id) && nzchar(pagar_hoy_id %||% ""))
        rm_mask <- rm_mask | (!is.na(ph$id) & ph$id == pagar_hoy_id)
      if ("provision_id" %in% names(ph))
        rm_mask <- rm_mask | (!is.na(ph$provision_id) & ph$provision_id == prov_id)
      if (!is.null(mi_details)) {
        emp_k <- mi_details$Empresa[1] %||% ""
        mon_k <- mi_details$Moneda[1]  %||% ""
        doc_k <- mi_details$Documento[1] %||% ""
        if (nzchar(emp_k) && nzchar(mon_k) && nzchar(doc_k))
          rm_mask <- rm_mask | (
            !is.na(ph$ledger)    & ph$ledger    == "AP" &
            !is.na(ph$Empresa)   & ph$Empresa   == emp_k &
            !is.na(ph$Moneda)    & ph$Moneda    == mon_k &
            !is.na(ph$Documento) & ph$Documento == doc_k)
      }
      rm_mask <- rm_mask & (is.na(ph$status) | ph$status != "confirmed")
      if (any(rm_mask)) {
        ph_new <- ph[!rm_mask, , drop = FALSE]
        tryCatch(save_pagar_hoy(ph_new, user, client_id = shared$effective_client_id(), base = ph), error = function(e)
          shiny::showNotification(tr("tablas.pasivos.aviso.error_agenda", error = e$message), type = "warning"))
        if (!is.null(shared$pagar_hoy_db)) shared$pagar_hoy_db(ph_new)
      }
    }

    # 3. Revert provision estado to "provisional"
    # before/after captured around the mutation (2026-07-30) -- this audit
    # call previously passed only a bare notes string, unlike conversion's
    # richer before/after. "Audit both directions": reverting a conversion
    # is exactly as much a "who approved what, when" moment as converting
    # one, and needs the same traceability.
    before <- as.list(provs[idx[1], ])
    provs$estado[idx]          <- "provisional"
    provs$manual_inv_id[idx]   <- NA_character_
    provs$pagar_hoy_id[idx]    <- NA_character_
    provs$bancos_conf_id[idx]  <- NA_character_
    provs$reverted_count[idx]  <- (as.integer(provs$reverted_count[idx[1]]) %||% 0L) + 1L
    provs$last_edited_by[idx]  <- user
    provs$last_edited_at[idx]  <- now
    after <- as.list(provs[idx[1], ])

    ok <- tryCatch({ save_pasivos_provisions(provs, client_id = shared$effective_client_id(), base = provs_base); TRUE }, error = function(e) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error", error = e$message), type = "error"); FALSE })
    if (!ok) return()
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    shared$pasivos_provisions_db(provs)
    bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())

    tryCatch(pasivos_log_audit(
      action_type = "provision.revived",
      user = user, target_kind = "provision", target_id = prov_id,
      before    = before,
      after     = after,
      notes     = "reverted from converted to provisional via UI",
      client_id = shared$effective_client_id()
    ), error = function(e) NULL)

    rv$conv_prov_id   <- NULL
    rv$conv_mgmt_view <- "main"
    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.aviso.conversion_deshecha"), type = "message", duration = 4)
  })

  # ── pcm_do_delete_converted: fully delete a converted provision ───────────────
  shiny::observeEvent(input$pcm_do_delete_converted, ignoreInit = TRUE, {
    if (!pasivos_autoriza("pasivos.convert_to_item")) return()
    prov_id <- rv$conv_prov_id
    if (is.null(prov_id)) return()
    user <- tryCatch(shared$current_user(), error = function(e) "system")
    now  <- Sys.time()

    provs <- tryCatch(load_pasivos_provisions(client_id = shared$effective_client_id()), error = function(e) NULL)
    if (is.null(provs)) { shiny::showNotification(tr("tablas.pasivos.aviso.error_cargar"), type = "error"); return() }
    provs_base <- provs   # CM09: the save applies only this change on S3 as it is now
    idx <- which(provs$id == prov_id)
    if (!length(idx)) { shiny::showNotification(tr("tablas.pasivos.aviso.no_encontrada"), type = "error"); return() }

    manual_inv_id <- provs$manual_inv_id[idx[1]]
    pagar_hoy_id  <- provs$pagar_hoy_id[idx[1]]
    prov_row      <- provs[idx[1], , drop = FALSE]
    amount_del    <- if (!is.na(prov_row$amount_pago_override[1])) prov_row$amount_pago_override[1] else prov_row$amount_pago[1]

    # 1. Remove manual_inv entry — capture details first for pagar_hoy cleanup below
    mi <- tryCatch(load_manual(client_id = shared$effective_client_id()), error = function(e) NULL)
    mi_details <- NULL
    if (!is.null(mi) && "id" %in% names(mi) && !is.na(manual_inv_id) && nzchar(manual_inv_id %||% "")) {
      mi_details <- mi[!is.na(mi$id) & mi$id == manual_inv_id, , drop = FALSE]
      if (!nrow(mi_details)) mi_details <- NULL
      mi_new <- mi[!(!is.na(mi$id) & mi$id == manual_inv_id), , drop = FALSE]
      tryCatch(save_manual(mi_new, client_id = shared$effective_client_id(), base = mi, quita = manual_inv_id), error = function(e)
        shiny::showNotification(tr("tablas.pasivos.aviso.error_manual_inv", error = e$message), type = "warning"))
      if (!is.null(shared$manual_inv)) shared$manual_inv(mi_new)
    }

    # 2. Remove pagar_hoy (pending only) — by FK id, by provision_id, and by
    #    business key so calendar-staged rows (no FK) are also cleaned up.
    # Read fresh from S3 first, not this session's possibly-stale in-memory
    # copy -- this removes rows, so a stale read can silently resurrect a
    # row another session already removed or drop one it just added (same
    # race class as the manual_inv incident fixed 2026-07-24).
    ph <- tryCatch(safe_load_pagar_hoy(username = user, client_id = shared$effective_client_id()), error = function(e) NULL) %||%
          (if (!is.null(shared$pagar_hoy_db)) shared$pagar_hoy_db() else NULL)
    if (!is.null(ph) && nrow(ph) > 0) {
      rm_mask <- rep(FALSE, nrow(ph))
      if (!is.na(pagar_hoy_id) && nzchar(pagar_hoy_id %||% ""))
        rm_mask <- rm_mask | (!is.na(ph$id) & ph$id == pagar_hoy_id)
      if ("provision_id" %in% names(ph))
        rm_mask <- rm_mask | (!is.na(ph$provision_id) & ph$provision_id == prov_id)
      if (!is.null(mi_details)) {
        emp_k <- mi_details$Empresa[1] %||% ""
        mon_k <- mi_details$Moneda[1]  %||% ""
        doc_k <- mi_details$Documento[1] %||% ""
        if (nzchar(emp_k) && nzchar(mon_k) && nzchar(doc_k))
          rm_mask <- rm_mask | (
            !is.na(ph$ledger)    & ph$ledger    == "AP" &
            !is.na(ph$Empresa)   & ph$Empresa   == emp_k &
            !is.na(ph$Moneda)    & ph$Moneda    == mon_k &
            !is.na(ph$Documento) & ph$Documento == doc_k)
      }
      rm_mask <- rm_mask & (is.na(ph$status) | ph$status != "confirmed")
      if (any(rm_mask)) {
        ph_new <- ph[!rm_mask, , drop = FALSE]
        tryCatch(save_pagar_hoy(ph_new, user, client_id = shared$effective_client_id(), base = ph), error = function(e)
          shiny::showNotification(tr("tablas.pasivos.aviso.error_agenda", error = e$message), type = "warning"))
        if (!is.null(shared$pagar_hoy_db)) shared$pagar_hoy_db(ph_new)
      }
    }

    # 2b. Paid: the confirm modal promises the Bancos record goes too. Until
    #     2026-10-31 it was left live, so the deleted provision still showed
    #     as paid. Soft-delete its live confirmations and their movements,
    #     as Bancos' own "Eliminar confirmación" does. Fresh reads.
    #     Strict read (review CM10/C2): a failed read used to look like "no
    #     payment" and the paid provision was deleted with its payment live.
    #     The confirmation goes first: if the movement save then fails, the
    #     payment is already gone, never a movement deleted under a live one.
    cid     <- shared$effective_client_id()
    mov_ids <- character()
    conf <- tryCatch(modificar_bancos_confirmados(cid, function(c) {
      vivas <- confirmaciones_vigentes(c)
      ids_c <- vivas$confirmacion_id[!is.na(vivas$provision_id) & vivas$provision_id == prov_id]
      idx_c <- which(c$confirmacion_id %in% ids_c)
      c$eliminado[idx_c]    <- TRUE
      c$eliminado_at[idx_c] <- now
      c$eliminado_por[idx_c] <- autor_registrable(user)   # CM35
      mov_ids <<- c$mov_id[idx_c][!is.na(c$mov_id[idx_c]) & nzchar(c$mov_id[idx_c])]
      c
    }), error = function(e) {
      message("[pasivos] delete converted, bancos: ", conditionMessage(e))
      NULL
    })
    # Stop before deleting the provision: a paid provision must never be
    # deleted while its payment may still be live.
    if (is.null(conf)) {
      shiny::showNotification(tr("comun.reintentar"), type = "error", duration = 8)
      return()
    }
    if (!is.null(shared$bancos_confirmados)) shared$bancos_confirmados(conf)
    bump_sync_version("bancos_confirmados_db", client_id = cid)
    if (length(mov_ids)) {
      tryCatch({
        movs  <- load_bancos_movimientos(include_deleted = TRUE, client_id = cid)
        movs_base <- movs   # CM09: only these deletes are applied on S3 as it is now
        idx_m <- which(movs$id %in% mov_ids)
        if (length(idx_m)) {
          movs$eliminado[idx_m]    <- TRUE
          movs$eliminado_at[idx_m] <- now
          save_bancos_movimientos(movs, client_id = cid, base = movs_base)
          if (!is.null(shared$bancos_movimientos)) shared$bancos_movimientos(movs)
          bump_sync_version("bancos_movimientos_db", client_id = cid)
        }
      }, error = function(e) {
        message("[pasivos] delete converted, movimientos: ", conditionMessage(e))
        shiny::showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)   # T74
      })
    }

    # 3. Soft-delete provision
    # before already captured above as prov_row (needed for the papelera
    # archive too); after captured post-mutation (2026-07-30, same "audit
    # both directions" fix as the revert handler above -- this call
    # previously passed only a bare notes string).
    before <- as.list(prov_row)
    provs$estado[idx]         <- "deleted"
    provs$last_edited_by[idx] <- user
    provs$last_edited_at[idx] <- now
    after <- as.list(provs[idx[1], ])

    ok <- tryCatch({ save_pasivos_provisions(provs, client_id = shared$effective_client_id(), base = provs_base); TRUE }, error = function(e) {
      shiny::showNotification(tr("tablas.pasivos.aviso.error", error = e$message), type = "error"); FALSE })
    if (!ok) return()
    tryCatch(shared$suppress_ledger_prov_refresh(TRUE), error = function(e) NULL)
    shared$pasivos_provisions_db(provs)
    bump_sync_version("pasivos_provisions_db", client_id = shared$effective_client_id())

    # 4. Archive to papelera
    tryCatch({
      pap <- tryCatch(load_papelera(client_id = shared$effective_client_id()), error = function(e) .schema_papelera())
      pap_detail <- data.frame(
        id = prov_row$id[1], source = "provision",
        Empresa = prov_row$empresa[1] %||% "", Moneda = prov_row$moneda_pago[1] %||% NA_character_,
        Documento = prov_row$documento[1] %||% "", Parte = prov_row$parte[1] %||% "",
        Importe = amount_del %||% 0, FechaEff = prov_row$fecha_efectiva[1],
        stringsAsFactors = FALSE
      )
      pap <- add_to_papelera(pap, pap_detail, ledger = "AP", deleted_by = user)
      save_papelera(pap, client_id = shared$effective_client_id())
      if (!is.null(shared$papelera_rv)) shared$papelera_rv(pap)
    }, error = function(e) {
      message("[pasivos] papelera write failed: ", e$message)
      shiny::showNotification(tr("comun.error_guardar"), type = "error", duration = NULL)   # T74
    })

    tryCatch(pasivos_log_audit(
      action_type = "provision.deleted",
      user = user, target_kind = "provision", target_id = prov_id,
      before    = before,
      after     = after,
      notes     = "hard-deleted converted provision via manage-converted UI",
      client_id = shared$effective_client_id()
    ), error = function(e) NULL)

    rv$conv_prov_id   <- NULL
    rv$conv_mgmt_view <- "main"
    shiny::removeModal()
    shiny::showNotification(tr("tablas.pasivos.aviso.eliminados_ambos"), type = "message", duration = 4)
  })

  invisible(NULL)
}


# =============================================================================
# Admin / diagnostic helpers (CLI only — NOT exposed in the UI)
#
# These are command-line / REPL tools for the app maintainer to inspect and
# clean the pasivos_provisions store.
#
# Usage from an R session connected to the same S3 environment:
#   pasivos_admin_inventory()                          # see what's in the store
#   pasivos_admin_purge_closed(client_id = "networks")                   # dry run — shows what WOULD be purged
#   pasivos_admin_purge_closed(client_id = "networks", dry_run = FALSE)  # actually purge
#   pasivos_admin_purge_closed(client_id = "networks", drop_estados = c("closed"), dry_run = FALSE, user = "luis")
#
# A backup is automatically written under a timestamped key before any destructive write.
# =============================================================================

# Returns a tibble summarising the current pasivos_provisions store by estado.
# Read-only — does not modify.
pasivos_admin_inventory <- function(client_id = NULL) {
  provs <- load_pasivos_provisions(client_id = client_id)
  if (!nrow(provs)) {
    message("pasivos_provisions store is empty.")
    return(invisible(NULL))
  }

  by_estado <- table(provs$estado, useNA = "ifany")
  message("Pasivos provisions inventory:")
  for (k in names(by_estado)) {
    label <- if (is.na(k) || k == "") "<NA / empty>" else k
    message(sprintf("  %-20s  %d rows", label, by_estado[[k]]))
  }
  message(sprintf("  %-20s  %d rows total", "TOTAL", nrow(provs)))

  invisible(provs)
}

# Removes rows where estado %in% drop_estados (default: "closed" only).
# Writes a backup snapshot to S3 BEFORE the destructive write, then performs
# the cleanup and logs an audit entry. Returns the count of removed rows.
# IMPORTANT: this is destructive. The backup is the only recovery path.
pasivos_admin_purge_closed <- function(drop_estados = "closed",
                                       user = "system",
                                       dry_run = TRUE,
                                       client_id) {
  # Required: the backup, the purge and the audit must all land in the same
  # client. The backup used to be written without it (found 2026-10-31, CM07),
  # which on the shared deployment fails and aborts, and elsewhere would land
  # in whichever client CLIENT_ID names.
  if (missing(client_id) || is.null(client_id) || !nzchar(client_id))
    stop("pasivos_admin_purge_closed(): pass client_id (e.g. \"networks\").", call. = FALSE)
  provs <- load_pasivos_provisions(client_id = client_id)
  if (!nrow(provs)) {
    message("Nothing to purge.")
    return(invisible(0L))
  }

  to_drop <- provs$estado %in% drop_estados
  n_drop  <- sum(to_drop)

  if (!n_drop) {
    message(sprintf("No rows match estado in {%s}.", paste(drop_estados, collapse = ", ")))
    return(invisible(0L))
  }

  if (isTRUE(dry_run)) {
    message(sprintf("[DRY RUN] Would purge %d row(s) with estado in {%s}. Pass dry_run = FALSE to execute.",
                    n_drop, paste(drop_estados, collapse = ", ")))
    print(provs[to_drop, c("id", "liability_id", "estado", "fecha_efectiva",
                            "amount_pago", "parte"), drop = FALSE])
    return(invisible(n_drop))
  }

  backup_key <- sprintf("pasivos_provisions_backup_%s.rds",
                        format(Sys.time(), "%Y%m%d_%H%M%S"))
  tryCatch({
    .s3_write(provs, backup_key, client_id = client_id)
    message(sprintf("Backup written: %s", backup_key))
  }, error = function(e) {
    stop("[pasivos] backup failed; aborting purge. Error: ", conditionMessage(e))
  })

  cleaned <- provs[!to_drop, , drop = FALSE]
  save_pasivos_provisions(cleaned, client_id = client_id, permitir_reduccion = TRUE)  # an intended purge (CM09 net)
  bump_sync_version("pasivos_provisions_db", client_id = client_id)

  # This scans the WHOLE client's provision history, not one liability or
  # session -- over years of data, to_drop can genuinely reach thousands of
  # rows. Cap the logged id list (same 300-row cap convention as Bancos'
  # .bancos_audit_rows_summary()) rather than writing an unbounded audit
  # entry -- the real recovery path for a purge is the backup file, not the
  # audit log, so truncating the id list here loses nothing (it's a
  # traceability pointer, not the only record of what was purged).
  .PURGE_AUDIT_ID_CAP <- 300L
  ids_all     <- provs$id[to_drop]
  ids_capped  <- utils::head(ids_all, .PURGE_AUDIT_ID_CAP)
  tryCatch(pasivos_log_audit(
    action_type = "bulk.purge_closed_provisions",
    user        = user,
    target_kind = "bulk",
    target_id   = NA_character_,
    before      = list(ids = ids_capped, n = n_drop, truncated = length(ids_all) > length(ids_capped),
                       estados = drop_estados),
    after       = list(backup_key = backup_key),
    notes       = sprintf("Purged %d rows with estado in {%s}; backup at %s",
                          n_drop, paste(drop_estados, collapse = ", "), backup_key),
    client_id   = client_id
  ), error = function(e) NULL)

  message(sprintf("Purged %d row(s). Backup: %s", n_drop, backup_key))
  invisible(n_drop)
}
