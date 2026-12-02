# =============================================================================
# tests/_run_confirmed_logic.R
# Runner for the confirmed-invoice-logic unification test suite (see
# docs/CONFIRMED_INVOICE_LOGIC_AUDIT.md and the staged implementation plan).
# Run from project root: Rscript tests/_run_confirmed_logic.R
# No live S3/AWS/SAP credentials needed — Stage A's tests are a static
# source scan plus a synthetic-data logic simulation, no I/O at all.
# =============================================================================

options(warn = 1)
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(uuid)
})

# Extract a handful of small, dependency-free function definitions straight
# out of R/global.R by name, without sourcing the whole file (which would
# run its guarded S3 preload block and require live AWS credentials). Keeps
# tests exercising the REAL implementation rather than a hand-copied stand-in
# that could silently drift from it.
.extract_fn <- function(file, fn_name) {
  exprs <- parse(file, keep.source = FALSE)
  for (e in exprs) {
    if (is.call(e) && length(e) >= 2 &&
        identical(e[[1]], as.name("<-")) &&
        identical(e[[2]], as.name(fn_name))) {
      assign(fn_name, eval(e[[3]], envir = globalenv()), envir = globalenv())
      return(invisible(TRUE))
    }
  }
  stop(sprintf("%s not found in %s", fn_name, file))
}
.extract_fn("R/global.R", "%||%")
.extract_fn("R/global.R", "is_erp_sourced")
.extract_fn("R/persistence.R", ".schema_papelera")
.extract_fn("R/persistence.R", ".normalize")
.extract_fn("R/persistence.R", "add_to_papelera")
.extract_fn("R/persistence.R", "restore_from_papelera")
.extract_fn("R/bancos_persistence.R", ".schema_bancos_confirmados")
.extract_fn("R/bancos_persistence.R", "recover_confirmacion")
.extract_fn("R/bancos_persistence.R", "autor_registrable")   # CM35: recover_confirmacion() stores its actor
.extract_fn("R/bancos_persistence.R", ".schema_bancos_papelera")
.extract_fn("R/bancos_persistence.R", "add_to_bancos_papelera")
.extract_fn("R/bancos_persistence.R", "restore_from_bancos_papelera")
.extract_fn("R/data_pipeline.R", "stage_manual_row_to_agenda")
# CM43: the ERP type constant the extracted pipeline functions read
# (build_export_combined_df, compute_confirmed_flags...): without it five
# files errored with "object 'SAP_B1_ERP_TYPE' not found".
.extract_fn("R/erp_connector_registry.R", "SAP_B1_ERP_TYPE")
.extract_fn("R/erp_connector_registry.R", "es_fuente_sap")   # CM44: papelera ghosts
# A2: compute_confirmed_flags() and the export filter read only the live
# confirmations (not deleted, not recovered).
.extract_fn("R/persistence.R", "confirmaciones_vigentes")

.pass <- 0L
.fail <- 0L

# HD_RUNNER_SOLO=<tests/test_x.R> (EJD2): a module that is run on its own
# hands the run to this runner with the variable set, and every other module
# is skipped, so it gets this runner's setup and nothing else. Unset (the CI,
# a normal run) it changes nothing. A name that is not a module here fails.
.solo <- Sys.getenv("HD_RUNNER_SOLO")
.solo_corrio <- FALSE
if (nzchar(.solo)) cat(sprintf("  solo: %s (HD_RUNNER_SOLO)\n", .solo))
.solo_salta <- function(file) {
  if (!nzchar(.solo)) return(FALSE)
  if (!identical(normalizePath(file, winslash = "/", mustWork = FALSE),
                 normalizePath(.solo, winslash = "/", mustWork = FALSE))) return(TRUE)
  .solo_corrio <<- TRUE
  FALSE
}

.run_module <- function(file) {
  if (.solo_salta(file)) return(invisible())
  e <- new.env(parent = globalenv())
  e$.pass <- 0L
  e$.fail <- 0L
  tryCatch(source(file, local = e), error = function(err) {
    cat(sprintf("  ERROR loading %s: %s\n", basename(file), err$message))
    e$.fail <- e$.fail + 1L
  })
  .pass <<- .pass + e$.pass
  .fail <<- .fail + e$.fail
}

cat("\n====================================================\n")
cat("  Confirmed-Invoice-Logic Test Suite\n")
cat("====================================================\n\n")

.run_module("tests/test_confirmed_logic_stage_a.R")
.run_module("tests/test_is_erp_sourced.R")
.run_module("tests/test_archive_mechanism.R")
.run_module("tests/test_bancos_papelera_archive.R")
.run_module("tests/test_stage4_confirm_undo.R")
.run_module("tests/test_stage5_provision_confirm_undo.R")
.run_module("tests/test_stage6_agenda_derivation.R")
.run_module("tests/test_provision_no_direct_agenda.R")
# CM43: test_vencidos_confirm_bar_fixed_position.R was deleted in 71774bf
# (Vencidos moved onto the table engine, 2026-10-30).
.run_module("tests/test_vencidos_search_audit_logging.R")
.run_module("tests/test_sync_bus_coverage.R")
.run_module("tests/test_auth_keep_token.R")
.run_module("tests/test_live_refresh_observers.R")
.run_module("tests/test_bancos_vincular_retirement_and_manual_edit.R")
.run_module("tests/test_pasivos_audit_visibility.R")
.run_module("tests/test_pasivos_activity_richness.R")
.run_module("tests/test_pasivos_audit_completeness.R")
.run_module("tests/test_grupo_clients_scoping.R")
.run_module("tests/test_grupo_invites_logging.R")
.run_module("tests/test_grupo_hop_perms_visibility.R")
.run_module("tests/test_grupo_tier_config_scoping.R")
.run_module("tests/test_log_action_completeness_scan.R")
.run_module("tests/test_stage9_touched_files_parse.R")
.run_module("tests/test_calendario_stage_sel_provision_guard.R")
.run_module("tests/test_confirm_agenda_resilience.R")
.run_module("tests/test_confirm_agenda_resilience_sweep.R")
.run_module("tests/test_s3_read_retry_hardening.R")
.run_module("tests/test_offline_queue_stage1.R")
.run_module("tests/test_offline_queue_review_findings.R")
.run_module("tests/test_offline_queue_stage2.R")
.run_module("tests/test_offline_queue_stage2_audit.R")
.run_module("tests/test_tenant_prefix_fail_closed.R")
.run_module("tests/test_moves_concurrent_rebase.R")
.run_module("tests/test_stage_source_propagation.R")
.run_module("tests/test_stage14b_exhaustive_source_scan.R")
.run_module("tests/test_abono_parcial_audit.R")
.run_module("tests/test_pagar_hoy_db_stale_read_hardening.R")
.run_module("tests/test_cart_shared_documento_collision.R")
.run_module("tests/test_pagar_hoy_db_remaining_sites_hardening.R")
.run_module("tests/test_stage20_abono_followups.R")
.run_module("tests/test_manual_inv_sync_registration.R")
.run_module("tests/test_stage7_ghost_isolation.R")
.run_module("tests/test_stage9_compute_confirmed_flags.R")
.run_module("tests/test_stage10_amount_match_guard.R")
.run_module("tests/test_stage11_cashflow_export_confirmed.R")
.run_module("tests/test_stage12_reporte_pulse_confirmed.R")
.run_module("tests/test_stage13_intercompany_confirmed.R")

cat("\n====================================================\n")
cat(sprintf("  TOTAL: %d passed, %d failed\n", .pass, .fail))
cat("====================================================\n\n")

if (nzchar(.solo) && !.solo_corrio)
  stop(sprintf("HD_RUNNER_SOLO=%s is not a module of this runner", .solo))
if (.fail > 0L) stop(sprintf("%d test(s) failed", .fail))
invisible(.pass)
