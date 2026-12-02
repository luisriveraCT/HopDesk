# =============================================================================
# tests/test_pasivos_audit_completeness.R
#
# 2026-09-05: audit-compliance sweep requested directly -- "who approved
# what and when" must be traceable for every provision/liability creation,
# edit, conversion, and deletion path, not just the best-instrumented ones.
# A prior mapping pass (research only, no code) found the module was
# already well-instrumented for creation/edit/conversion via
# pasivos_log_audit() (R/pasivos_audit.R), but surfaced 4 concrete gaps,
# each confirmed directly rather than assumed:
#
#   1. A user could silently un-convert a provision (same end state as the
#      explicit "Deshacer conversión" button) just by clicking "Quitar" on
#      its staged item in Agenda de hoy -- zero audit trace. Fixed by
#      routing R/pagar_hoy_module.R's "Remove AP" handler through the same
#      pasivos_provision_revive() (R/pasivos_engine.R) the explicit button
#      already uses internally, instead of duplicating the mutation inline
#      with no log call.
#   2. Calendario's day-modal batch delete set a provision's estado to
#      "deleted" but only logged the generic ledger-wide activity entry,
#      never a structured provision.deleted record like the other 3
#      delete paths. Fixed in R/ledger_module.R by adding a per-provision
#      pasivos_log_audit() call, gated on the save actually succeeding.
#   3. "liability.restored" existed in PASIVOS_ACTION_TYPES with zero call
#      sites -- there was no way to un-archive a liability at all. Built a
#      restore button + handler in R/pasivos_list_module.R.
#   4. Pausing or archiving a liability silently dropped its future
#      provisional provisions with no individual log entry, only an
#      uncounted mention in the parent liability's log. Fixed by capturing
#      the dropped rows BEFORE filtering and logging each one individually.
#
# This is a structural/static test file (matches this codebase's existing
# convention for scanning production source rather than re-simulating a
# full Shiny session) plus one functional test of the drop_mask logic
# extracted verbatim from source, per the "extract and eval real code"
# convention used throughout this suite.
# =============================================================================

cat("── Pasivos audit-completeness sweep (2026-09-05) ──────────────────────\n")

.pass <- 0L
.fail <- 0L
.chk <- function(actual, expected, label) {
  ok <- isTRUE(all.equal(actual, expected, check.attributes = FALSE))
  if (ok) { cat(sprintf("  PASS  %s\n", label)); .pass <<- .pass + 1L }
  else {
    cat(sprintf("  FAIL  %s\n        expected: %s\n        got:      %s\n",
                label, deparse(expected), deparse(actual)))
    .fail <<- .fail + 1L
  }
}
.chk_true  <- function(cond, label) .chk(isTRUE(cond), TRUE, label)
.chk_false <- function(cond, label) .chk(isTRUE(cond), FALSE, label)

# =============================================================================
# Part A -- Gap 1: silent provision revert via Agenda "Quitar" now routed
# through pasivos_provision_revive() (R/pagar_hoy_module.R)
# =============================================================================
cat("\n-- Part A: Agenda 'Quitar' routes provision revert through the logged engine fn --\n")

ph_txt <- readLines("R/pagar_hoy_module.R", warn = FALSE)
rm_ap_start <- grep('observeEvent\\(input\\[\\[paste0\\("remove_ap_", emp\\)\\]\\],', ph_txt)
rm_ar_start <- grep('observeEvent\\(input\\[\\[paste0\\("remove_ar_", emp\\)\\]\\],', ph_txt)
.chk_true(length(rm_ap_start) == 1 && length(rm_ar_start) == 1,
     "found exactly one 'Remove AP' and one 'Remove AR' handler to scan")

if (length(rm_ap_start) == 1 && length(rm_ar_start) == 1) {
  ap_block <- paste(ph_txt[rm_ap_start[1]:(rm_ar_start[1] - 1)], collapse = "\n")

  .chk_true(grepl("pasivos_provision_revive\\(", ap_block),
       "Remove AP calls pasivos_provision_revive() -- the same logged engine fn the explicit undo button uses")
  .chk_false(grepl('provs\\$estado\\[idx_p\\]\\s*<-\\s*"provisional"', ap_block),
       "regression guard: the old silent inline mutation (no audit call) is gone")
  .chk_true(grepl("for \\(pid in unique\\(provs\\$id\\[idx_p\\]\\)\\)", ap_block),
       "reverts each linked provision individually (loop over unique ids), not a single bulk mutation")
  .chk_true(grepl("load_pasivos_provisions\\(client_id = shared\\$effective_client_id\\(\\)\\)", ap_block),
       "reloads provisions fresh from S3 after the revive loop (picks up what the engine actually persisted)")
  .chk_true(grepl("shared\\$pasivos_provisions_db\\(provs_fresh\\)", ap_block),
       "updates the reactive pasivos_provisions_db with the freshly-reloaded state")

  # Each revive call must be individually tryCatch-guarded so one bad id
  # (e.g. a provision already in a non-revivable state) can't abort the
  # whole batch and silently skip reverting the rest.
  .chk_true(grepl("tryCatch\\(\\s*\\n\\s*pasivos_provision_revive\\(", ap_block) ||
            grepl("tryCatch\\(\\s*pasivos_provision_revive\\(", ap_block),
       "each pasivos_provision_revive() call is individually tryCatch-guarded inside the loop")

  # manual_ids must still be captured BEFORE the revive loop runs (revive()
  # clears manual_inv_id on the provision row itself, so capturing it after
  # would find nothing left to clean up).
  manual_pos <- regexpr("manual_ids <- provs\\$manual_inv_id\\[idx_p\\]", ap_block)
  revive_pos <- regexpr("pasivos_provision_revive\\(", ap_block)
  .chk_true(manual_pos > 0 && revive_pos > 0 && manual_pos < revive_pos,
       "manual_ids is captured BEFORE the revive loop clears manual_inv_id on the provision rows")
}

# Confirm the explicit "Deshacer conversión" button (the other path to the
# same end state) is untouched and still logs provision.revived, so this
# fix doesn't accidentally create two DIFFERENT audit shapes for the same
# transition going forward.
mod_txt <- readLines("R/pasivos_module.R", warn = FALSE)
.chk_true(any(grepl('action_type = "provision.revived"', mod_txt)),
     "the explicit 'Deshacer conversión' button still logs provision.revived directly (unchanged reference behavior)")

# =============================================================================
# Part B -- Gap 2: Calendario day-modal batch delete now also logs a
# structured provision.deleted entry per provision (R/ledger_module.R)
# =============================================================================
cat("\n-- Part B: Calendario batch delete logs provision.deleted per provision --\n")

ledger_txt <- readLines("R/ledger_module.R", warn = FALSE)
del_start  <- grep('provs_db\\[del_idx, "estado"\\] <- "deleted"', ledger_txt)
.chk_true(length(del_start) == 1, "found the Calendario provision soft-delete mutation to scan")

if (length(del_start) == 1) {
  # Window: from just before the mutation through ~25 lines after, enough
  # to cover the save, the success gate, and the new per-row audit loop.
  win_start <- max(1, del_start[1] - 6)
  win_end   <- min(length(ledger_txt), del_start[1] + 25)
  del_block <- paste(ledger_txt[win_start:win_end], collapse = "\n")

  .chk_true(grepl("before_rows <- provs_db\\[del_idx, , drop = FALSE\\]", del_block),
       "captures before_rows BEFORE the estado mutation")
  .chk_true(grepl('pasivos_log_audit\\(', del_block) &&
            grepl('action_type = "provision.deleted"', del_block),
       "calls pasivos_log_audit(action_type = \"provision.deleted\") -- previously only the generic ledger log fired")
  .chk_true(grepl("before      = as\\.list\\(before_rows\\[i, , drop = FALSE\\]\\)", del_block),
       "passes a real before= (the pre-mutation row), not just a bare notes string")
  .chk_true(grepl("after       = as\\.list\\(after_row\\[1, , drop = FALSE\\]\\)", del_block),
       "passes a real after= (the post-mutation row)")

  # Ordering safety: the per-row audit loop must be nested INSIDE the
  # `if (isTRUE(prov_result$ok))` success branch, not run unconditionally --
  # a failed save must never produce a log claiming the provision was
  # deleted when it wasn't durably saved.
  ok_pos   <- regexpr("if \\(isTRUE\\(prov_result\\$ok\\)\\)", del_block)
  loop_pos <- regexpr("for \\(i in seq_len\\(nrow\\(before_rows\\)\\)\\)", del_block)
  audit_pos <- regexpr('action_type = "provision.deleted"', del_block)
  .chk_true(ok_pos > 0 && loop_pos > 0 && audit_pos > 0 &&
            ok_pos < loop_pos && loop_pos < audit_pos,
       "the provision.deleted audit loop is nested inside the successful-save branch, in that order (a failed save logs nothing)")
}

# Regression guard: my own explanatory comment near this code must not
# contain the literal substring "log_action(" -- that string is what
# tests/test_saas_log_action_scoping.R's static scanner keys off of to find
# EVERY log_action() call site in this file and verify it passes
# client_id=/viewer_home_client_id=; a comment merely describing the OLD
# generic call in prose would be misdetected as a new call site with a
# 16-line scan window that doesn't reach the real call's arguments,
# producing a false failure unrelated to this fix (hit and fixed once
# already while writing this same change).
comment_zone <- ledger_txt[max(1, del_start[1] - 10):(del_start[1] + 2)]
.chk_false(any(grepl("log_action\\(", comment_zone, fixed = TRUE)),
     "no comment near the new audit block literally contains the substring log_action( (would false-positive the log_action scoping scanner)")

# =============================================================================
# Part C -- Gap 3: liability restore feature built from scratch
# (R/pasivos_list_module.R)
# =============================================================================
cat("\n-- Part C: liability restore feature (previously unimplemented) --\n")

list_txt <- readLines("R/pasivos_list_module.R", warn = FALSE)

# Since T18 both tables are on hd_table: the Lista holds only active and
# paused liabilities (pause/resume and delete), the Papelera only deleted
# ones, whose one button is ↶ (the engine's undo). By behavior:
# tests/test_pasivos_lista_hd.R (L1) and tests/test_pasivos_papelera.R (R1).
.chk_true(any(grepl('estados = c\\("active", "paused"\\)', list_txt)),
     "the Lista's rows are the active and paused liabilities only (a deleted one is in the Papelera)")
.chk_true(any(grepl('estados = "deleted"', list_txt)) &&
            any(grepl('if \\(recupera\\) "deshacer" else ""', list_txt)),
     "the Papelera's rows are the deleted ones, and their one button is the undo (↶)")
.chk_true(any(grepl('acciones_fila = "deshacer"', list_txt)),
     "restore is its own action (the engine's undo), not reusing pause/resume")

# Since T18 the restore's body is pasivos_recuperar(), a function of the id
# (the Lista and the Papelera call it); its callers check the permission
# (tests/test_pasivos_papelera.R R2 checks it by behavior).
.chk_true(any(grepl('has_capability\\(user, "pasivos\\.delete_liability"\\)', list_txt)) &&
            any(grepl("pasivos_recuperar\\(shared, lid, user\\)", list_txt)),
     "restore is gated behind the same capability as archive/delete (un-archiving is at least as privileged)")
restore_start <- grep("^pasivos_recuperar <- function", list_txt)
.chk_true(length(restore_start) == 1, "found exactly one pasivos_recuperar() (the restore's body)")

if (length(restore_start) == 1) {
  restore_block <- paste(list_txt[restore_start[1]:min(restore_start[1] + 40, length(list_txt))], collapse = "\n")

  # Since T22 the change goes through .pasivos_cambiar_estado(): the row's
  # estado on S3 (not the session's copy) decides, only that row is written,
  # and a failed save stops before the audit. By behavior:
  # tests/test_pasivos_liabilities_seguro.R (B1, B4, B5).
  .chk_true(grepl('\\.pasivos_cambiar_estado\\(shared, lid, user, "active", desde = "deleted"\\)', restore_block),
       "guards against restoring a liability that isn't actually archived (on S3: desde = \"deleted\")")
  .chk_true(grepl('if \\(!isTRUE\\(r\\$cambio\\)\\) return\\(\\)', restore_block),
       "restore sets estado back to 'active', and goes on only if it was saved")
  .chk_true(any(grepl("modificar_pasivos_liabilities\\(cid,", list_txt)),
       "restore persists the liability change (on S3's table as it is now)")
  .chk_true(grepl('action_type = "liability.restored"', restore_block),
       "restore logs the (previously dead) liability.restored action type")
  .chk_true(grepl("before      = list\\(nombre = nombre, estado = old_estado\\)", restore_block),
       "restore's audit entry captures the real before-estado (was archived), not a placeholder")
  .chk_true(grepl('after       = list\\(nombre = nombre, estado = "active"\\)', restore_block),
       "restore's audit entry captures the real after-estado (active)")
}

# The pause handler must now refuse to run on an already-archived liability
# (previously it would silently flip estado -> "active" via the "Reanudar"
# label with no restore semantics, no matching capability check, and the
# wrong action-type/notes).
pause_start <- grep("\\.pedir_pausa <- function", list_txt)
.chk_true(length(pause_start) == 1, "found exactly one .pedir_pausa() (the Lista's pause/resume)")
if (length(pause_start) == 1) {
  pause_head <- paste(list_txt[pause_start[1]:min(pause_start[1] + 15, length(list_txt))], collapse = "\n")
  .chk_true(grepl('if \\(identical\\(old_estado, "deleted"\\)\\) return\\(\\)', pause_head),
       "pause/resume now refuses to act on an already-archived liability (must use restore instead)")
}

# liability.restored actually has a real call site now -- previously zero,
# anywhere in R/ (confirmed during the research pass before this fix).
all_r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE)
restored_hits <- vapply(all_r_files, function(f) {
  any(grepl('action_type\\s*=\\s*"liability\\.restored"', readLines(f, warn = FALSE)))
}, logical(1))
.chk_true(sum(restored_hits) >= 1,
     "liability.restored now has at least one real call site in R/ (was zero before this fix)")

# =============================================================================
# Part D -- Gap 4: side-effect provision drops (pause + archive) are now
# logged individually, not just an uncounted mention on the parent entry
# =============================================================================
cat("\n-- Part D: individual audit entries for provisions dropped by pause/archive --\n")

.chk_true(any(grepl('notes\\s*=\\s*sprintf\\("removed as future provisional provision when liability .* was paused"', list_txt)),
     "pause handler logs each dropped provision individually, naming the liability and the reason")
# Deleting ("Borrar", T18) no longer drops any provision: they stay on S3,
# hidden with the liability, and come back with it. So the archive handler
# has no per-provision drop to log any more.
.chk_false(any(grepl("removed as future provisional provision when liability .* was archived", list_txt)),
     "Borrar drops no provision, so it logs no provision.deleted (T18)")

# The pause handler must capture the full pre-removal row as `before`, not
# just an id -- an auditor reconstructing "what exactly was this provision"
# needs the row content, since the row itself no longer exists afterward
# (these are hard-removed from the table, not soft-deleted in place).
.chk (sum(grepl("before\\s*=\\s*as\\.list\\(dropped_rows\\[i, , drop = FALSE\\]\\)", list_txt)), 1L,
     "exactly 1 site (pause) captures the full dropped-provision row as before=")

# Borrar's liability-level entry counts the provisions kept with it and the
# payments left in the Agenda.
.chk_true(any(grepl('provisional provision\\(s\\) kept and hidden with the liability', list_txt)),
     "Borrar's liability.deleted entry counts the provisions kept with it (T18)")

# =============================================================================
# Part E -- functional: the drop_mask boolean logic, extracted verbatim from
# source and evaluated against synthetic data (both call sites use the
# identical 3-line expression -- extract once, treat as representative)
# =============================================================================
cat("\n-- Part E: drop_mask logic (extracted + evaluated against synthetic data) --\n")

dm_start <- grep("^\\s*drop_mask <- !is\\.na\\(provs\\$liability_id\\)", list_txt)
.chk_true(length(dm_start) == 1, "found exactly 1 occurrence of the drop_mask expression (pause; Borrar drops none since T18)")

if (length(dm_start) >= 1) {
  dm_code <- paste(list_txt[dm_start[1]:(dm_start[1] + 2)], collapse = "\n")
  compute_drop_mask <- tryCatch(
    eval(parse(text = paste0("function(provs, lid) { ", dm_code, " }"))),
    error = function(e) NULL
  )
  .chk_true(!is.null(compute_drop_mask), "drop_mask expression parses and evaluates as a standalone function")

  if (!is.null(compute_drop_mask)) {
    today <- Sys.Date()
    hoy   <- today   # T131 A7: the module's drop_mask reads `hoy` (hoy_cliente(shared))
    provs <- data.frame(
      id             = c("p1", "p2", "p3", "p4", "p5", "p6"),
      liability_id   = c("L1", "L1", "L1", NA_character_, "L2", "L1"),
      estado         = c("provisional", "converted", "provisional", "provisional", "provisional", NA_character_),
      fecha_efectiva = as.Date(c(today + 10, today + 10, today - 5, today + 10, today + 10, today + 10)),
      stringsAsFactors = FALSE
    )
    mask <- compute_drop_mask(provs, "L1")

    .chk_true(is.logical(mask) && !any(is.na(mask)),
         "drop_mask never returns NA (every row resolves to a clean TRUE/FALSE)")
    .chk_true(mask[1], "p1 (L1, provisional, future) is correctly flagged for removal")
    .chk_false(mask[2], "p2 (L1, but 'converted' not 'provisional') is correctly kept")
    .chk_false(mask[3], "p3 (L1, provisional, but in the PAST) is correctly kept")
    .chk_false(mask[4], "p4 (liability_id is NA) is correctly kept, not wrongly dropped")
    .chk_false(mask[5], "p5 (belongs to a DIFFERENT liability, L2) is correctly kept")
    .chk_false(mask[6], "p6 (estado is NA) is correctly kept, not wrongly dropped")
    .chk (sum(mask), 1L, "exactly 1 of 6 synthetic rows is flagged for removal")
  }
}

cat(sprintf("\n  Pasivos audit-completeness subtotal: %d passed, %d failed\n", .pass, .fail))
