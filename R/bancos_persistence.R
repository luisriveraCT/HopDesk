# =============================================================================
# R/bancos_persistence.R
# S3 load/save for the three Bancos tables.
# Follows the EXACT same pattern as persistence.R:
#   load_*() → returns normalized tibble (never NULL, never errors to caller)
#   save_*() → writes full dataframe to S3, returns invisible(TRUE)
#
# IMPORTANT: save_bancos_movimientos() ALWAYS saves the FULL dataframe
# (including eliminado=TRUE rows) for permanent audit trail.
# load_bancos_movimientos() filters eliminado=FALSE by default.
# =============================================================================

# ── Schemas ───────────────────────────────────────────────────────────────────

.schema_bancos_cuentas <- function() tibble::tibble(
  cuenta_id         = character(),   # UUID
  empresa           = character(),   # initials: NCS, NTS, NG, NL, NRS
  banco             = character(),   # "BanBajío", "BBVA", "HSBC", etc.
  moneda            = character(),   # "MXN" | "USD"
  numero_cuenta     = character(),   # account number (e.g. "7354301")
  clabe             = character(),   # 18-digit CLABE
  alias             = character(),   # short display name: "NCS MXP"
  saldo_inicial     = numeric(),     # opening balance for running balance calc
  fecha_inicio      = as.Date(character()),
  tarjetas_retenido = numeric(),     # retained by corporate credit cards
  activa            = logical()
)

.schema_bancos_movimientos <- function() tibble::tibble(
  id              = character(),   # UUID — assigned on save
  cuenta_id       = character(),   # FK to bancos_cuentas; NA for "sin cuenta"
  fecha           = as.Date(character()),
  hora            = character(),   # "HH:MM:SS"
  recibo          = character(),   # dedup key part 1
  descripcion_raw = character(),
  tipo            = character(),   # spei_out|spei_in|comision|traspaso|nomina|
                                   # pos|domiciliacion|cambio|plazo|otro|manual_in
  parte           = character(),
  rfc             = character(),
  referencia      = character(),
  clave_rastreo   = character(),
  concepto        = character(),
  cargo           = numeric(),     # debit; 0 (not NA) when it's a credit
  abono           = numeric(),     # credit; 0 (not NA) when it's a debit
  saldo_banco     = numeric(),     # from TXT; NA for manual/agenda sources
  conciliado      = logical(),
  doc_vinculado   = character(),   # SAP document number
  agenda_id       = character(),   # FK to pagar_hoy item
  importado_at    = as.POSIXct(character()),
  fuente          = character(),   # "txt" | "manual" | "agenda"
  eliminado       = logical(),     # TRUE = soft-deleted; never physically removed
  eliminado_por   = character(),   # username who sent to papelera (audit)
  eliminado_at    = as.POSIXct(character()),  # timestamp of soft-delete
  notas           = character()
)

.schema_bancos_confirmados <- function() tibble::tibble(
  confirmacion_id = character(),   # UUID
  agenda_item_id  = character(),   # FK to pagar_hoy$id
  empresa         = character(),
  parte           = character(),
  documento       = character(),   # SAP document number
  codigo          = character(),   # SAP CardCode (for round-trip to calendar)
  importe         = numeric(),
  moneda          = character(),
  cuenta_id       = character(),   # which bank account was used
  fecha           = as.Date(character()),
  tipo            = character(),   # "pago" | "cobro"
  mov_id          = character(),   # FK to bancos_movimientos$id
  confirmado_at   = as.POSIXct(character()),
  eliminado       = logical(),
  eliminado_at    = as.POSIXct(character()),  # timestamp of soft-delete
  provision_id    = character(),   # mirrored from pagar_hoy at confirmation; NA otherwise
  # The invoice's posting date, mirrored from pagar_hoy: with empresa +
  # documento + moneda it is the invoice's identity, which the ERP never
  # changes when the balance moves (compute_confirmed_flags()). NA on
  # confirmations written before 2026-11-04, which match on importe.
  fecha_factura   = as.Date(character()),
  # The installment, mirrored from pagar_hoy (.parcialidad_filas()): the
  # confirmation closes that installment only. NA = the whole invoice.
  parcialidad     = as.Date(character()),
  # ── Ledger-integrity master plan, Stage 3: permanent event log ────────────
  # Additive only, same convention as .schema_papelera(). `eliminado`/
  # `eliminado_at` keep their existing meaning and existing readers (the
  # Historial de confirmaciones filter, `confirmados()`) unchanged — undoing
  # a confirmation still flips them on the ORIGINAL row, which is still
  # never physically removed. These two new fields exist purely to record
  # the recovery as its OWN permanent, separate row (recover_confirmacion()),
  # never mutating or removing anything already written. Pre-Stage-3 rows
  # normalize to action=NA/reverses_confirmacion_id=NA — treat NA action the
  # same as "confirmed" (every row ever written before this stage was one).
  action                    = character(),   # "confirmed" | "recovered"
  reverses_confirmacion_id  = character(),   # NA unless action=="recovered"
  recovered_at              = as.POSIXct(character()),  # NA unless action=="recovered"
  # ── Stage 4: link to the papelera event archiving the real manual_inv row
  # at confirmation time. NA for ERP-sourced confirmations (nothing archived
  # -- the ERP snapshot is never touched) and for provision-derived ones
  # (deferred to Stage 5). Lets undo_conf() find and restore the exact right
  # archived row instead of reconstructing an approximation.
  archive_event_id          = character(),
  # ── CM35: who. Forward only: NA on rows written before 2026-11-19, which
  # the requisition timeline shows as "por —" (never guessed from app_audit).
  #   confirmado_por: the user who confirmed (Agenda AP/AR; a "recovered" row:
  #                   the user who undid it).
  #   eliminado_por:  the user who soft-deleted it (Bancos "Eliminar", the
  #                   original row of a "Recuperar", Pasivos deleting a paid
  #                   provision).
  confirmado_por            = character(),
  eliminado_por             = character(),
  # ── T93: a confirmation that came from the bank's report (BajíoNet's
  # "Transferencias por archivo"). Additive: NA on every row written before
  # and on every confirmation made by hand in the Agenda.
  #   clave_rastreo: SPEI's tracking key (BB...), the key to the statement's
  #                  movement (bancos_movimientos.clave_rastreo)
  #   autorizacion:  the bank's authorisation number of the payment
  #   respuesta_id:  its row in respuestas_banco.rds
  clave_rastreo             = character(),
  autorizacion              = character(),
  respuesta_id              = character()
)

# ── Shared normalizer (reuses persistence.R's .normalize) ────────────────────
# .normalize() is already defined in persistence.R which is sourced first.

# ── bancos_cuentas ────────────────────────────────────────────────────────────

load_bancos_cuentas <- function(client_id = NULL) {
  raw <- .s3_read_with(S3_KEYS$bancos_cuentas, client_id = client_id)
  df  <- .normalize(raw, .schema_bancos_cuentas)
  # Default NAs
  df$saldo_inicial     <- ifelse(is.na(df$saldo_inicial),     0, df$saldo_inicial)
  df$tarjetas_retenido <- ifelse(is.na(df$tarjetas_retenido), 0, df$tarjetas_retenido)
  df$activa            <- ifelse(is.na(df$activa), TRUE, df$activa)
  df
}

# ── bancos_movimientos ────────────────────────────────────────────────────────

#' @param include_deleted If FALSE (default), filter out rows where eliminado=TRUE.
load_bancos_movimientos <- function(include_deleted = FALSE, client_id = NULL) {
  raw <- .s3_read_with(S3_KEYS$bancos_movimientos, client_id = client_id)
  df  <- .normalize(raw, .schema_bancos_movimientos)
  # Ensure numeric cols never have NA (spec: "NA not permitted — use 0")
  df$cargo  <- ifelse(is.na(df$cargo),  0, df$cargo)
  df$abono  <- ifelse(is.na(df$abono),  0, df$abono)
  df$conciliado <- ifelse(is.na(df$conciliado), FALSE, df$conciliado)
  df$eliminado  <- ifelse(is.na(df$eliminado),  FALSE, df$eliminado)
  if (!include_deleted) df <- dplyr::filter(df, !eliminado)
  df
}

#' Always saves the COMPLETE dataframe (eliminado rows included) for audit trail.
# `base`: the session's table this action started from (before its change).
# With it, only the rows the action added or changed are applied, on S3's
# table as it is now (rebase_por_id); rows other sessions added or changed
# meanwhile survive. Without it, the whole table is written (old behaviour).
# evento (T72-E): the action's log entry, written by the write layer once the
# save worked; without it the calls below are exactly the ones before.
save_bancos_movimientos <- function(df, client_id = NULL, base = NULL, evento = NULL) {
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    # Both normalised first: a column whose type changed in the session copy
    # (e.g. a time put into an all-NA logical) must not mark every row changed.
    cambio <- function(fresco) rebase_por_id(.normalize(df, .schema_bancos_movimientos),
                                             .normalize(base, .schema_bancos_movimientos), fresco, "id")
    if (is.null(evento))
      return(invisible(modificar_tabla(S3_KEYS$bancos_movimientos, client_id, .schema_bancos_movimientos, cambio)))
    return(invisible(modificar_tabla(S3_KEYS$bancos_movimientos, client_id, .schema_bancos_movimientos, cambio,
                                     evento = evento)))
  }
  if (is.null(evento)) .s3_write(.normalize(df, .schema_bancos_movimientos), S3_KEYS$bancos_movimientos, client_id = client_id)
  else .s3_write(.normalize(df, .schema_bancos_movimientos), S3_KEYS$bancos_movimientos, client_id = client_id, evento = evento)
}

# ── bancos_confirmados ────────────────────────────────────────────────────────

load_bancos_confirmados <- function(client_id = NULL) {
  raw <- .s3_read_with(S3_KEYS$bancos_confirmados, client_id = client_id)
  df  <- .normalize(raw, .schema_bancos_confirmados)
  df$eliminado <- ifelse(is.na(df$eliminado), FALSE, df$eliminado)
  df
}

# `base`: as in save_bancos_movimientos(). Bancos saved its session copy of
# the confirmations in six places (CM10/C5): an Agenda confirmation or an
# undo written by another session meanwhile was dropped -- and since this
# table only grows, the write net (CM09) would now refuse that save instead.
save_bancos_confirmados <- function(df, client_id = NULL, base = NULL, evento = NULL) {
  if (!is.null(base) && !is.null(client_id) && nzchar(client_id)) {
    cambio <- function(fresco) rebase_por_id(.normalize(df, .schema_bancos_confirmados),
                                             .normalize(base, .schema_bancos_confirmados), fresco, "confirmacion_id")
    if (is.null(evento)) return(invisible(modificar_bancos_confirmados(client_id, cambio)))
    return(invisible(modificar_bancos_confirmados(client_id, cambio, evento = evento)))
  }
  if (is.null(evento)) .s3_write(.normalize(df, .schema_bancos_confirmados), S3_KEYS$bancos_confirmados, client_id = client_id)
  else .s3_write(.normalize(df, .schema_bancos_confirmados), S3_KEYS$bancos_confirmados, client_id = client_id, evento = evento)
}

# Change bancos_confirmados starting from what S3 holds right now, never from
# a session's copy. Confirming in Agenda appended to the session's in-memory
# table and saved all of it, dropping any confirmation or undo another
# session wrote meanwhile (found 2026-11-01). `cambio(conf)` returns the new
# table, which is saved and returned. A failed read stop()s: nothing saved.
modificar_bancos_confirmados <- function(client_id, cambio, evento = NULL) {
  if (is.null(client_id) || !nzchar(client_id)) stop("modificar_bancos_confirmados: sin client_id")
  en_escritura <- get0("s3_en_escritura", mode = "function", ifnotfound = function(f) f())   # AWS1b: read + change + write, one operation
  en_escritura(function() {
  fresco <- .normalize(.s3_leer_para_escribir(S3_KEYS$bancos_confirmados, client_id),
                       .schema_bancos_confirmados)
  fresco$eliminado <- fresco$eliminado %in% TRUE
  nuevo <- cambio(fresco)
  if (is.null(evento)) save_bancos_confirmados(nuevo, client_id = client_id)
  else save_bancos_confirmados(nuevo, client_id = client_id, evento = evento)
  invisible(.normalize(nuevo, .schema_bancos_confirmados))
  })
}

# Link confirmations to the papelera event that archived their item, on S3's
# current table. `enlaces`: list of list(ids = agenda_item_id(s), event =
# event_id); the newest unlinked row among `ids` gets the event, as before.
enlazar_archivo_confirmaciones <- function(client_id, enlaces, evento = NULL) {
  if (!length(enlaces)) return(NULL)
  cambio <- function(c) {
    for (e in enlaces) {
      cidx <- which(c$agenda_item_id %in% e$ids & is.na(c$archive_event_id))
      if (length(cidx)) c$archive_event_id[cidx[length(cidx)]] <- e$event
    }
    c
  }
  if (is.null(evento)) modificar_bancos_confirmados(client_id, cambio)
  else modificar_bancos_confirmados(client_id, cambio, evento = evento)
}

# Undo a confirmation, recording the recovery as its own permanent row
# rather than only flipping `eliminado` in place. The original row is soft-
# deleted exactly as before (existing readers keep working); a NEW row is
# appended with action="recovered", reverses_confirmacion_id pointing back
# at the original confirmacion_id, so later audits can answer "how many
# times was this recovered" and "was it eventually confirmed again" by
# walking the chain instead of relying on a single mutable flag. Display
# fields (empresa/parte/documento/importe/moneda/tipo/provision_id) are
# copied from the original row for a self-contained recovery record.
# CM35: the user stored in confirmado_por / eliminado_por -- the login user
# (shared$current_user()), the same identifier requisiciones_historial.por,
# pagar_hoy.staged_by and pasivos_audit.user hold. A fallback that is no real
# user (empty, "anon", "unknown", "user", "system") is stored as NA, like a
# row written before CM35: an author is never invented.
autor_registrable <- function(x) {
  x <- if (is.null(x) || !length(x)) NA_character_ else trimws(as.character(x[[1]]))
  if (is.na(x) || !nzchar(x) || tolower(x) %in% c("anon", "unknown", "user", "system")) NA_character_ else x
}

recover_confirmacion <- function(conf_db, confirmacion_id, actor = "user") {
  idx <- which(conf_db[["confirmacion_id"]] == confirmacion_id)
  if (!length(idx)) {
    stop("[bancos_confirmados] confirmacion_id not found: ", confirmacion_id)
  }
  if (length(idx) > 1L) {
    stop("[bancos_confirmados] confirmacion_id is not unique (data integrity issue): ", confirmacion_id)
  }
  if (isTRUE(conf_db[["eliminado"]][idx])) {
    stop("[bancos_confirmados] confirmacion_id already recovered: ", confirmacion_id)
  }

  now <- Sys.time()
  for (col in c("confirmado_por", "eliminado_por"))   # a table read before CM35
    if (!col %in% names(conf_db)) conf_db[[col]] <- NA_character_
  conf_db[["eliminado"]][idx]    <- TRUE
  conf_db[["eliminado_at"]][idx] <- now
  conf_db[["eliminado_por"]][idx] <- autor_registrable(actor)   # CM35: `actor` was never stored

  original <- conf_db[idx, , drop = FALSE]
  recovery_row <- original
  recovery_row[["confirmacion_id"]]           <- uuid::UUIDgenerate()
  recovery_row[["action"]]                    <- "recovered"
  recovery_row[["reverses_confirmacion_id"]]  <- confirmacion_id
  recovery_row[["recovered_at"]]              <- now
  recovery_row[["eliminado"]]                 <- FALSE
  recovery_row[["eliminado_at"]]               <- as.POSIXct(NA)
  recovery_row[["eliminado_por"]]             <- NA_character_
  recovery_row[["confirmado_por"]]            <- autor_registrable(actor)

  dplyr::bind_rows(conf_db, recovery_row)
}

# ── bancos_papelera ───────────────────────────────────────────────────────────
# found 2026-08-03 (Stage 9, Issue C): Mouse asked for a dedicated, separate
# backend store for deleted bank movements, modeled on the item-level
# manual_inv + papelera.rds lifecycle (add_to_papelera()/restore_from_papelera()
# in R/persistence.R), rather than reusing that same machinery (which is
# scoped to invoice-shaped rows -- Empresa/Documento/Parte/Importe -- and
# shared across manual invoices, SAP ghosts, and provisions; a bank movement
# is a structurally different object: cargo/abono/cuenta_id, no Documento/
# Parte in the invoice sense).
#
# This table is intentionally ADDITIVE, not a replacement for the existing
# eliminado/eliminado_at flag on bancos_movimientos itself. Two things are
# both true and worth being explicit about (this file's own header already
# documents bancos_movimientos rows as "never physically removed" and always
# saved in full "for permanent audit trail" -- that part of the design
# already gave deleted movements a permanent record before this stage):
#   1. bancos_movimientos' own eliminado flag remains the mechanism that
#      hides a deleted row from the live "Libro de Banco" view
#      (load_bancos_movimientos(include_deleted=FALSE)) -- unchanged, still
#      the cheapest and already-correct way to do that.
#   2. This table is the genuinely separate, permanent, replay-able EVENT
#      log Mouse asked for -- action="archived"/"restored" pairs, mirroring
#      the enrichment .schema_papelera() itself gained in the ledger-integrity
#      master plan's Stage 3 (event_id/disposition/action/reverses_event_id),
#      adapted to bank-movement fields.
# Wired additively into do_eliminar_confirm/undo_mov_delete alongside the
# existing flag flip -- NOT yet wired as papelera_tbl's rows_mov display
# source (that still reads live off bancos_movimientos' own eliminado flag,
# unchanged). Whether rows_mov should be switched to read from this table
# instead is an open design question, flagged back rather than decided here
# -- see this stage's final report. bancos_confirmados' own deleted rows
# (rows_conf) and vinculado rows (rows_vin) already use the identical
# flag-on-the-live-table pattern this table's sibling data uses, so
# switching ONLY movimientos' display source would make Bancos' own three
# sibling "deleted record" patterns internally inconsistent with each other,
# not more consistent -- worth Mouse's explicit call, not a silent decision.
.schema_bancos_papelera <- function() tibble::tibble(
  id            = character(),   # permanent, unique id for THIS archive/restore event
  mov_id        = character(),   # original bancos_movimientos$id
  cuenta_id     = character(),
  fecha         = as.Date(character()),
  parte         = character(),
  concepto      = character(),
  cargo         = numeric(),
  abono         = numeric(),
  tipo          = character(),
  fuente        = character(),   # "txt" | "manual" | "agenda" -- copied from the movement at archive time
  disposition   = character(),   # "deleted" (the only disposition today; field kept for parity with .schema_papelera())
  action        = character(),  # "archived" | "restored"
  reverses_id   = character(),  # NA unless action == "restored"; points back at the archived row's own id
  actor         = character(),  # username who archived or restored this event
  event_at      = as.POSIXct(character()),
  original_data = list()        # full pre-delete movement row, for restore + audit
)

# Strict (CM19): a failed read stop()s. It came back as an empty table, and
# the archive saved over it held only the new event.
load_bancos_papelera <- function(client_id = NULL) {
  leer_tabla_para_escribir(S3_KEYS$bancos_papelera, client_id, .schema_bancos_papelera)
}

# cambio(papelera) -> papelera, on S3's current table (CM19): strict read,
# never from a copy. Archiving and restoring only add events, so the table
# only grows (.S3_SOLO_CRECEN).
modificar_bancos_papelera <- function(cambio, client_id, evento = NULL) {
  if (is.null(evento)) modificar_tabla(S3_KEYS$bancos_papelera, client_id, .schema_bancos_papelera, cambio)
  else modificar_tabla(S3_KEYS$bancos_papelera, client_id, .schema_bancos_papelera, cambio, evento = evento)
}

# Archive one or more just-deleted bancos_movimientos rows as their own
# permanent "archived" event. mov_rows is a plain data.frame/tibble slice of
# bancos_movimientos (the rows about to be/just soft-deleted via the
# eliminado flag) -- this does NOT flip that flag itself, callers already do
# that separately; this only writes the permanent archive record alongside it.
add_to_bancos_papelera <- function(papelera_df, mov_rows, actor = "user") {
  if (!nrow(mov_rows)) return(papelera_df)
  new_rows <- tibble::tibble(
    id            = vapply(seq_len(nrow(mov_rows)), function(i) uuid::UUIDgenerate(), character(1)),
    mov_id        = as.character(mov_rows[["id"]]),
    cuenta_id     = as.character(mov_rows[["cuenta_id"]] %||% NA_character_),
    fecha         = as.Date(mov_rows[["fecha"]]),
    parte         = as.character(mov_rows[["parte"]]    %||% ""),
    concepto      = as.character(mov_rows[["concepto"]] %||% ""),
    cargo         = as.numeric(mov_rows[["cargo"]] %||% 0),
    abono         = as.numeric(mov_rows[["abono"]] %||% 0),
    tipo          = as.character(mov_rows[["tipo"]]   %||% ""),
    fuente        = as.character(mov_rows[["fuente"]] %||% ""),
    disposition   = "deleted",
    action        = "archived",
    reverses_id   = NA_character_,
    actor         = actor,
    event_at      = Sys.time(),
    original_data = lapply(seq_len(nrow(mov_rows)), function(i) as.list(mov_rows[i, , drop = FALSE]))
  )
  dplyr::bind_rows(papelera_df, new_rows)
}

# Recover the most recent "archived" event for a given movement id, appending
# a NEW action="restored" row rather than mutating or removing the original
# (same permanent-event-log philosophy as recover_confirmacion() above and
# restore_from_papelera() in R/persistence.R). Returns list(papelera_df =
# updated archive table, original_data = the pre-delete movement row for the
# caller to use when un-flipping bancos_movimientos' own eliminado flag).
# Errors if no un-restored archived event exists for this movement.
restore_from_bancos_papelera <- function(papelera_df, mov_id, actor = "user") {
  candidates <- which(papelera_df[["mov_id"]] == mov_id & papelera_df[["action"]] == "archived")
  if (!length(candidates)) {
    stop("[bancos_papelera] no archived event found for mov_id: ", mov_id)
  }
  restored_ids <- papelera_df[["reverses_id"]][papelera_df[["action"]] == "restored"]
  still_archived <- candidates[!papelera_df[["id"]][candidates] %in% restored_ids]
  if (!length(still_archived)) {
    stop("[bancos_papelera] mov_id's archived event(s) already restored: ", mov_id)
  }
  # Most recent still-archived event for this movement.
  idx <- still_archived[which.max(papelera_df[["event_at"]][still_archived])]

  archived_row <- papelera_df[idx, , drop = FALSE]
  restore_row  <- archived_row
  restore_row[["id"]]          <- uuid::UUIDgenerate()
  restore_row[["action"]]      <- "restored"
  restore_row[["reverses_id"]] <- archived_row[["id"]][1]
  restore_row[["actor"]]       <- actor
  restore_row[["event_at"]]    <- Sys.time()

  list(
    papelera_df   = dplyr::bind_rows(papelera_df, restore_row),
    original_data = archived_row[["original_data"]][[1]]
  )
}

# ── Audit-log row summaries ──────────────────────────────────────────────────
# Pure helper: turns a slice of bancos_movimientos (or bancos_confirmados) into
# a compact list-of-lists suitable for log_action()'s metadata field (Stage 2
# of the Bancos/Pasivos activity-logging extension, 2026-09-03). Used by the
# bulk actions (import, delete, reassign) where a single scalar count in the
# Actividad tab isn't enough for someone auditing "which movements exactly" --
# but a raw JSON dump of the full movimiento row (20+ columns, including
# internal bookkeeping fields like agenda_id/importado_at) would be noise, not
# detail. Capped at .BANCOS_AUDIT_ROW_CAP rows so one bulk action (e.g.
# importing a full year of statements) can't inflate a single app_audit entry
# without bound; the caller is told via `truncated`/`n_total` so the popup can
# say "showing the first 300 of 812" instead of silently hiding the rest.
.BANCOS_AUDIT_ROW_CAP <- 300L

.bancos_audit_rows_summary <- function(df, max_rows = .BANCOS_AUDIT_ROW_CAP) {
  n_total <- if (is.null(df)) 0L else nrow(df)
  if (!n_total) return(list(n_total = 0L, truncated = FALSE, rows = list()))

  shown <- df[seq_len(min(n_total, max_rows)), , drop = FALSE]
  # Explicit is.na() checks rather than %||% here: the production %||%
  # (R/global.R) DOES coalesce a scalar NA the same as NULL, but this
  # codebase's own test harnesses (e.g. tests/_run_saas.R) define their own
  # simplified, NULL-only %||% for isolation -- code whose correctness
  # depends on the production %||%'s NA behavior passes in the real app but
  # is not reliably exercised by those harnesses. Explicit is.na() handling
  # is correct under either definition and isn't a redundant guard.
  rows  <- lapply(seq_len(nrow(shown)), function(i) list(
    fecha    = as.character(shown$fecha[i]),
    parte    = if (is.na(shown$parte[i]))    "" else as.character(shown$parte[i]),
    concepto = if (is.na(shown$concepto[i])) "" else as.character(shown$concepto[i]),
    tipo     = if (is.na(shown$tipo[i]))     "" else as.character(shown$tipo[i]),
    cargo    = if (is.na(shown$cargo[i]))    0  else as.numeric(shown$cargo[i]),
    abono    = if (is.na(shown$abono[i]))    0  else as.numeric(shown$abono[i])
  ))
  list(n_total = n_total, truncated = n_total > max_rows, rows = rows)
}
