# =============================================================================
# R/pasivos_persistence.R
# load_*() / save_*() for all Pasivos S3 keys.
# Mirrors the conventions in persistence.R:
#   - load_*() returns the empty schema on missing/invalid data (never NULL)
#   - save_*() normalizes via schema before writing, returns invisible(TRUE)
# Schemas with list-columns use a custom loader (policy_catalog pattern,
# persistence.R:257) to preserve list columns through the round-trip.
# =============================================================================

# One stored column as the schema's class. POSIXct goes through
# as.POSIXct(): methods::as() with its two-class target (POSIXct, POSIXt)
# fails, and the tryCatch below left every created_at / updated_at as NA --
# which each save of the session's copy then wrote back to S3 for every
# liability (found 2026-11-06, T22).
.pasivos_como_columna <- function(x, destino) {
  if (inherits(destino, "POSIXct")) {
    if (inherits(x, "POSIXct")) return(x)
    if (is.logical(x)) return(as.POSIXct(rep(NA_real_, length(x))))
    return(as.POSIXct(x))
  }
  methods::as(x, class(destino))
}

# ── Internal list-column loader helper ────────────────────────────────────────
# For a schema with list columns, .normalize() cannot round-trip them correctly
# because methods::as() coerces lists to character. This helper applies the same
# fix as load_policy_catalog(): rebuild non-list cols via schema[NA] coercion,
# then ensure list cols are actual lists.
.pasivos_load_with_list_cols <- function(key, schema_fn, list_col_names, client_id = NULL) {
  obj <- tryCatch(.s3_read_with(key, client_id = client_id), error = function(e) NULL)
  .pasivos_con_list_cols(obj, schema_fn, list_col_names)
}

# What was read, as the schema (the loader's conversion; also the strict read
# of modificar_pasivos_liabilities()).
.pasivos_con_list_cols <- function(obj, schema_fn, list_col_names) {
  if (is.null(obj) || !is.data.frame(obj) || !nrow(obj)) return(schema_fn())

  schema <- schema_fn()
  for (col in setdiff(names(schema), list_col_names)) {
    if (!col %in% names(obj)) {
      obj[[col]] <- schema[[col]][NA_integer_]
    } else {
      obj[[col]] <- tryCatch(
        .pasivos_como_columna(obj[[col]], schema[[col]]),
        error = function(e) schema[[col]][NA_integer_]
      )
    }
  }
  for (col in list_col_names) {
    if (!col %in% names(obj)) {
      obj[[col]] <- vector("list", nrow(obj))
    } else if (!is.list(obj[[col]])) {
      obj[[col]] <- as.list(obj[[col]])
    }
  }
  dplyr::select(obj, dplyr::any_of(names(schema)))
}

# ── pasivos_liabilities ────────────────────────────────────────────────────────
# List columns: recurrence_params, schedule_imported, cargos_iniciales,
#               valor_residual, modifier_ids, impuestos (T63; a record
#               saved before it reads as NULL: no taxes)

.PASIVOS_LIABILITY_LIST_COLS <- c(
  "recurrence_params", "schedule_imported",
  "cargos_iniciales", "valor_residual", "modifier_ids", "impuestos"
)

load_pasivos_liabilities <- function(client_id = NULL) {
  obj <- tryCatch(.s3_read_with(S3_KEYS$pasivos_liabilities, client_id = client_id), error = function(e) NULL)
  pasivos_liabilities_como_se_leen(obj)
}

# T108: the liabilities exactly as a load returns them (the schema, the list
# columns, the back-compat below). The loader, the strict read and what a
# session keeps after saving all go through it: the saving session holds what
# every other session reads, so the sync bus sees no change in its own save.
pasivos_liabilities_como_se_leen <- function(obj)
  .pasivos_liabs_compat(.pasivos_con_list_cols(obj, .schema_pasivos_liability, .PASIVOS_LIABILITY_LIST_COLS))

# Backward-compat: pre-frecuencia_pago records load as NA → default to mensual
.pasivos_liabs_compat <- function(df) {
  if ("frecuencia_pago" %in% names(df))
    df$frecuencia_pago <- dplyr::coalesce(df$frecuencia_pago, "mensual")
  df
}

# CM29's net (iniciales_vigentes()) with the map a save already read (T108),
# or without it -- then the call is exactly the one it always was.
.pasivos_iniciales <- function(df, tabla, client_id, mapa = NULL)
  if (is.null(mapa)) iniciales_vigentes(df, tabla, client_id) else iniciales_vigentes(df, tabla, client_id, mapa = mapa)

# Returns (invisibly) the table written (T108: modificar_pasivos_liabilities()
# keeps exactly that, without reading the companies again).
save_pasivos_liabilities <- function(df, client_id = NULL, mapa = NULL) {
  escrito <- .pasivos_iniciales(df, "pasivos_liabilities", client_id, mapa)   # never earlier initials (CM29)
  .s3_write(escrito, S3_KEYS$pasivos_liabilities, client_id = client_id)
  invisible(escrito)
}

# EJD4: a liability's dates once S3 holds them. created_at never changes and
# updated_at never goes back to NA, whatever `cambio` did: T22 lost both for
# every liability (each save wrote NA). Only rows already in `fresco`, by id;
# never adds or removes a row; a column that comes back keeps S3's class.
# Each restored date: one stderr line (client, liability, field; never a
# name or an amount), with cat() so suppressMessages() cannot swallow it.
.pasivos_fechas_guardadas <- function(fresco, nuevo, client_id) {
  if (!is.data.frame(fresco) || !nrow(fresco) || !is.data.frame(nuevo) || !nrow(nuevo) ||
      !"id" %in% names(fresco) || !"id" %in% names(nuevo)) return(nuevo)
  ids <- as.character(nuevo$id)
  i <- match(ids, as.character(fresco$id), incomparables = NA)
  for (campo in intersect(c("created_at", "updated_at"), names(fresco))) {
    previo <- fresco[[campo]][i]
    v <- if (campo %in% names(nuevo)) nuevo[[campo]] else rep(NA, nrow(nuevo))
    if (!inherits(v, "POSIXct"))
      v <- tryCatch(.pasivos_como_columna(v, fresco[[campo]][0]),
                    error = function(e) as.POSIXct(rep(NA_real_, length(v))))
    mal <- !is.na(i) & !is.na(previo) &
      (is.na(v) | (campo == "created_at" & as.numeric(v) != as.numeric(previo)))
    mal[is.na(mal)] <- FALSE
    if (!any(mal)) next
    v[mal] <- previo[mal]
    nuevo[[campo]] <- v
    for (k in which(mal))
      cat(sprintf("[PASIVOS_FECHA_RESTAURADA] cliente=%s pasivo=%s campo=%s\n",
                  as.character(client_id %||% "?")[1], ids[k], campo), file = stderr())
  }
  nuevo
}

# Changes the liabilities on S3 as they are now (T22): a strict read (a read
# that fails stop()s, never an empty table), `cambio(fresco)` applied to it,
# and a write only if something changed. Returns the table now on S3, as a
# load returns it (T108: pasivos_liabilities_como_se_leen()). A
# failed read or write stop()s. The Lista and the wizard used to write the
# session's whole copy: a row another session had just changed went back to
# what this session held.
modificar_pasivos_liabilities <- function(client_id, cambio, mapa = NULL) {
  if (is.null(client_id) || !nzchar(client_id))
    stop("modificar_pasivos_liabilities: sin client_id", call. = FALSE)
  # AWS1: read, change and write again if someone wrote in between (412).
  reintentar <- get0(".s3_con_reintento", mode = "function", ifnotfound = function(f, ...) f())
  hecho <- reintentar(function() {
    fresco <- pasivos_liabilities_como_se_leen(.s3_leer_para_escribir(S3_KEYS$pasivos_liabilities, client_id))
    nuevo <- .pasivos_fechas_guardadas(fresco, cambio(fresco), client_id)   # EJD4: dates never lost
    if (identical(nuevo, fresco)) return(list(fresco = fresco, escrito = NULL))
    escrito <- if (is.null(mapa)) save_pasivos_liabilities(nuevo, client_id = client_id)
               else save_pasivos_liabilities(nuevo, client_id = client_id, mapa = mapa)
    if (!is.data.frame(escrito)) escrito <- nuevo   # a stand-in save (tests) that returns TRUE
    list(fresco = fresco, escrito = escrito)
  })
  fresco <- hecho$fresco
  if (is.null(hecho$escrito)) return(invisible(fresco))
  escrito <- hecho$escrito
  escrito <- pasivos_liabilities_como_se_leen(escrito)
  # T143: after the write worked, the Pasivos suppliers' last day seen
  # (R/pasivos_proveedores.R). Never takes the liability's save down: a
  # failure leaves a message (no data) and the read rule covers the gap.
  # get0(): fixtures that load this file by pieces do not have it;
  # tests/test_t143_vida.R checks the app (autoload and app.R) does.
  registrar <- get0("pasivos_proveedores_registrar", mode = "function")
  if (!is.null(registrar))
    tryCatch(registrar(client_id, antes = fresco, despues = escrito),
             error = function(e) message("[T143] pasivos_proveedores: no se pudo registrar (", class(e)[1], ")"))   # never conditionMessage(): an aws.s3 error carries the key id
  invisible(escrito)
}

# ── pasivos_provisions ────────────────────────────────────────────────────────

load_pasivos_provisions <- function(client_id = NULL) {
  pasivos_provisions_como_se_leen(.s3_read_with(S3_KEYS$pasivos_provisions, client_id = client_id))
}

# T108: the provisions exactly as a load returns them (see
# pasivos_liabilities_como_se_leen()).
pasivos_provisions_como_se_leen <- function(obj) .normalize(obj, .schema_pasivos_provision)

# `base`: the copy `df` was built from (often the session's). With it only
# this action's provisions are applied on S3's table as it is now (CM09), so
# a provision another session created, converted or paid meanwhile is kept.
# With `base`, it returns the table written (that rebase, as a load returns
# it): what the saving session keeps (T108). Without it, TRUE as always.
save_pasivos_provisions <- function(df, client_id = NULL, permitir_reduccion = FALSE, base = NULL, mapa = NULL) {
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    nuevo <- .normalize(df, .schema_pasivos_provision)
    base  <- .normalize(base, .schema_pasivos_provision)
    # CM29: never a company's earlier initials, translated after the rebase.
    escrito <- modificar_tabla(S3_KEYS$pasivos_provisions, client_id, .schema_pasivos_provision,
                    function(fresco) .pasivos_iniciales(rebase_por_id(nuevo, base, fresco, "id"),
                                                        "pasivos_provisions", client_id, mapa),
                    permitir_reduccion = permitir_reduccion)
    return(invisible(pasivos_provisions_como_se_leen(escrito)))
  }
  df <- .pasivos_iniciales(.normalize(df, .schema_pasivos_provision), "pasivos_provisions", client_id, mapa)   # CM29
  # The flag only when set: a normal save stays the exact call it always was.
  if (isTRUE(permitir_reduccion))
    .s3_write(df, S3_KEYS$pasivos_provisions, client_id = client_id,
              permitir_reduccion = TRUE)
  else
    .s3_write(df, S3_KEYS$pasivos_provisions, client_id = client_id)
  invisible(TRUE)
}

# Moves pending provisions to `fecha`, BY ID, on the provision itself
# (hotfix 2026-12-21): fecha_efectiva and fecha_efectiva_override, as the
# provision's own Guardar (pasivos_module.R, pcm_save_provision) does. The
# Calendar's and Buscar's «Mover» used to leave a provision out, or write an
# undated invoice_moves row keyed by its Documento -- its name, shared by
# every occurrence of a recurring liability -- which moved them all. Only
# "provisional" ones move (a converted or paid one is its item's). Saved on
# S3's table as it is now (base, CM09); a failed read or write stop()s.
# Returns list(n = how many moved, provs = the table as written, ids).
pasivos_mover_provisiones <- function(ids, fecha, user, client_id) {
  fecha <- as.Date(fecha)
  stopifnot(length(fecha) == 1L, !is.na(fecha))
  provs <- load_pasivos_provisions(client_id = client_id)
  base  <- provs
  i <- which(!is.na(provs$id) & provs$id %in% ids & provs$estado %in% "provisional")
  if (!length(i)) return(list(n = 0L, provs = provs, ids = character()))
  antes <- lapply(i, function(k) as.list(provs[k, , drop = FALSE]))
  provs$fecha_efectiva[i]          <- fecha
  provs$fecha_efectiva_override[i] <- fecha
  provs$last_edited_by[i]          <- user %||% "system"
  provs$last_edited_at[i]          <- Sys.time()
  escrito <- save_pasivos_provisions(provs, client_id = client_id, base = base)
  for (j in seq_along(i)) tryCatch(pasivos_log_audit(
    action_type = "provision.edited", user = user %||% "system",
    target_kind = "provision", target_id = provs$id[i[j]],
    before = antes[[j]], after = as.list(provs[i[j], , drop = FALSE]),
    notes = "moved from the Calendar (Mover)", client_id = client_id),
    error = function(e) message("[pasivos] audit of a provision move failed: ", conditionMessage(e)))
  list(n = length(i), provs = if (is.data.frame(escrito)) escrito else provs, ids = provs$id[i])
}

# A provision whose item was already confirmed in Bancos is paid. Calendario
# and undo-conversion must leave it alone: marking it "deleted" or
# "provisional" erased that it was paid while its Bancos row stayed, so the
# obligation could be paid twice (found 2026-10-31). Only Pasivos'
# "Eliminar definitivamente" removes a paid one, Bancos row included.
PROVISION_PAGADA <- c("item_confirmed", "closed")

provisiones_pagadas <- function(provs, prov_ids) {
  if (is.null(provs) || !nrow(provs) || !length(prov_ids)) return(character())
  hit <- !is.na(provs$id) & provs$id %in% prov_ids & provs$estado %in% PROVISION_PAGADA
  unique(provs$id[hit])
}

# Where each provision is, for other screens (Requisiciones): "provisionada",
# "en_pago" (converted to an item, not paid yet), "pagada" or "borrada"; NA
# for an id this client does not have. "pagada" comes ONLY from a live
# bancos_confirmados row carrying the provision_id -- never from `estado`,
# which has drifted from the payment before. Pure core + a fresh-read wrapper.
# liabs (optional, the liabilities table): since T18 a deleted liability
# keeps its provisional provisions, hidden with it -- a payment nobody will
# make, so each of those is "borrada", not "provisionada". One already
# converted or paid keeps its stage (its item or payment exists).
etapa_de_provision_en <- function(provs, conf, provision_id, liabs = NULL) {
  provision_id <- as.character(provision_id)
  vivas  <- confirmaciones_vigentes(conf)
  pagado <- if (!is.null(vivas) && nrow(vivas) && "provision_id" %in% names(vivas))
    unique(vivas$provision_id[!is.na(vivas$provision_id)]) else character()
  idx    <- match(provision_id, provs$id)
  estado <- provs$estado[idx]
  etapa  <- ifelse(estado %in% "deleted", "borrada",
            ifelse(provision_id %in% pagado, "pagada",
            ifelse(estado %in% c("converted", PROVISION_PAGADA), "en_pago",
            ifelse(estado %in% "provisional", "provisionada", NA_character_))))
  # A closed provision with no live payment was cancelled, not paid.
  etapa[estado %in% "closed" & !(provision_id %in% pagado)] <- "borrada"
  if (is.data.frame(liabs) && nrow(liabs) && all(c("id", "estado") %in% names(liabs)) &&
      "liability_id" %in% names(provs)) {
    borrados <- liabs$id[liabs$estado %in% "deleted"]
    etapa[provs$liability_id[idx] %in% borrados & etapa %in% "provisionada"] <- "borrada"
  }
  etapa[is.na(idx)] <- NA_character_
  unname(etapa)
}

etapa_de_provision <- function(client_id, provision_id) {
  if (is.null(client_id) || !nzchar(client_id)) stop("etapa_de_provision: sin client_id")
  etapa_de_provision_en(load_pasivos_provisions(client_id = client_id),
                        load_bancos_confirmados(client_id = client_id),
                        provision_id,
                        liabs = load_pasivos_liabilities(client_id = client_id))
}

# ── pasivos_modifiers ─────────────────────────────────────────────────────────
# No list columns — standard normalize works.

load_pasivos_modifiers <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$pasivos_modifiers, client_id = client_id), .schema_pasivos_modifier)
}

save_pasivos_modifiers <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_pasivos_modifier), S3_KEYS$pasivos_modifiers, client_id = client_id)
  invisible(TRUE)
}

# ── pasivos_estimates ─────────────────────────────────────────────────────────

# PERF21a: the estimates (rates, FX) read ONCE per daily refresh.
# The refresh asks for an estimate per quoted date and per variable-rate
# period (forecasting_get_estimate(): ~1,140 asks per computation on a
# client of prod's size), and each ask read and normalized the whole table:
# free only while the session's read-ahead or the preload held it, otherwise
# one S3 GET per ask -- always inside the refresh's write (modificar_tabla(),
# where the read-ahead is never used, rule 15). Prod, 2026-12-15, first cold
# opening after PERF20: load_pasivos_estimates 11.6 s of S3, .normalize 5.2 s.
#
# pasivos_estimaciones_fijar(client_id) reads the table once and, until the
# function it returns is called, every load_pasivos_estimates() of THAT
# client returns it (other clients read as always). The caller releases it
# with on.exit(), error included; the refresh is synchronous, so no other
# session runs while it holds it. Never kept:
#   - a read that failed (A2: a failed read is not an empty table): the asks
#     then read one by one, as before;
#   - across a save of the estimates (save_pasivos_estimates() drops it).
# Nested: inside a hold for the same client it returns a no-op release and
# the outer hold stays. The refresh writes the provisions, never the
# estimates: its conditional write (If-Match, rebase) is not touched.
.PASIVOS_ESTIMACIONES_FIJAS <- new.env(parent = emptyenv())
.pasivos_estimaciones_clave <- function(client_id)
  tryCatch(.s3_key(S3_KEYS$pasivos_estimates, client_id = client_id), error = function(e) NA_character_)
pasivos_estimaciones_fijar <- function(client_id) {
  nada <- function() invisible(NULL)
  clave <- .pasivos_estimaciones_clave(client_id)
  if (is.na(clave) || exists(clave, envir = .PASIVOS_ESTIMACIONES_FIJAS, inherits = FALSE)) return(nada)
  marca <- s3_fallos_marca()
  est <- tryCatch(load_pasivos_estimates(client_id = client_id), error = function(e) e)
  if (inherits(est, "error") || !is.data.frame(est) || attr(s3_fallos_desde(marca), "n") > 0L) return(nada)
  assign(clave, est, envir = .PASIVOS_ESTIMACIONES_FIJAS)
  function() {
    suppressWarnings(rm(list = clave, envir = .PASIVOS_ESTIMACIONES_FIJAS))
    invisible(NULL)
  }
}
.pasivos_estimaciones_soltar <- function(client_id) {
  clave <- .pasivos_estimaciones_clave(client_id)
  if (!is.na(clave)) suppressWarnings(rm(list = clave, envir = .PASIVOS_ESTIMACIONES_FIJAS))
  invisible(NULL)
}

load_pasivos_estimates <- function(client_id = NULL) {
  if (length(ls(.PASIVOS_ESTIMACIONES_FIJAS, all.names = TRUE))) {   # PERF21a: a refresh holds them
    clave <- .pasivos_estimaciones_clave(client_id)
    if (!is.na(clave) && exists(clave, envir = .PASIVOS_ESTIMACIONES_FIJAS, inherits = FALSE))
      return(get(clave, envir = .PASIVOS_ESTIMACIONES_FIJAS, inherits = FALSE))
  }
  .normalize(.s3_read_with(S3_KEYS$pasivos_estimates, client_id = client_id), .schema_pasivos_estimates)
}

save_pasivos_estimates <- function(df, client_id = NULL) {
  .pasivos_estimaciones_soltar(client_id)   # PERF21a: a held copy is old after this
  .s3_write(.normalize(df, .schema_pasivos_estimates), S3_KEYS$pasivos_estimates, client_id = client_id)
  invisible(TRUE)
}

# Changes the estimates on S3 as they are now (T26), like
# modificar_pasivos_liabilities(): a strict read (a read that fails stop()s,
# never an empty table), `cambio(fresco)` applied to it, and a write only if
# something changed. Returns the table now on S3. The estimates feed Pasivos'
# amounts: their writers used to read with error -> empty schema and save the
# whole table, so a failed read saved just the new row over every other
# metric's estimate.
modificar_pasivos_estimates <- function(client_id, cambio) {
  if (is.null(client_id) || !nzchar(client_id))
    stop("modificar_pasivos_estimates: sin client_id", call. = FALSE)
  en_escritura <- get0("s3_en_escritura", mode = "function", ifnotfound = function(f) f())   # AWS1b: read + change + write, one operation
  en_escritura(function() {
  fresco <- .normalize(.s3_leer_para_escribir(S3_KEYS$pasivos_estimates, client_id), .schema_pasivos_estimates)
  nuevo  <- cambio(fresco)
  if (identical(nuevo, fresco)) return(invisible(fresco))
  save_pasivos_estimates(nuevo, client_id = client_id)
  invisible(nuevo)
  })
}

# ── pasivos_card_expenses ─────────────────────────────────────────────────────

load_pasivos_card_expenses <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$pasivos_card_expenses, client_id = client_id), .schema_pasivos_card_expense)
}

save_pasivos_card_expenses <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_pasivos_card_expense), S3_KEYS$pasivos_card_expenses, client_id = client_id)
  invisible(TRUE)
}

# ── pasivos_audit ─────────────────────────────────────────────────────────────
# Append-only logically: load → bind_rows → save_pasivos_audit.
# The loader never deletes rows.

load_pasivos_audit <- function(client_id = NULL) {
  .normalize(.s3_read_with(S3_KEYS$pasivos_audit, client_id = client_id), .schema_pasivos_audit)
}

save_pasivos_audit <- function(df, client_id = NULL) {
  .s3_write(.normalize(df, .schema_pasivos_audit), S3_KEYS$pasivos_audit, client_id = client_id)
  invisible(TRUE)
}
