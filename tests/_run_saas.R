# =============================================================================
# tests/_run_saas.R
# Runner for all HopDesk SaaS feature tests.
# Run from project root:  source("tests/_run_saas.R")
# No live S3 credentials needed — all S3 I/O is mocked in-memory.
#
# IMPORTANT: this patches the REAL aws.s3 package's namespace
# (utils::assignInNamespace) so every aws.s3::s3readRDS/s3saveRDS/get_bucket
# call hits the in-memory mock instead of real S3. That patch is
# process-global and OUTLIVES this script's own execution — if this file is
# ever source()'d into a persistent interactive session (e.g. VS Code's
# "R Interactive" terminal, an RStudio console) that is later reused to run
# the real app WITHOUT restarting R, the live app would silently read/write
# an in-memory mock store instead of real S3 (found 2026-08-04: exactly this
# happened — Intercompany settings and Pasivos data looked "gone"/wrong until
# the next fresh R process). Fixed here with a guaranteed tryCatch/finally
# restore, so the patch can never outlive this script even if a test fails
# or errors partway through. The safe habit regardless: only ever run this
# file as a fresh `Rscript` subprocess (`Rscript tests/_run_saas.R`), never
# source()'d into a terminal you plan to keep using afterward.
# =============================================================================

options(warn = 1)
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(jsonlite)
  library(uuid)
  library(aws.s3)    # must load before patching its namespace
  library(openssl)   # Stage 3: ERP secret encryption
  library(shiny)     # Stage 4: audit_log_viewer_module.R + testServer()
  library(bslib)
  library(DT)
  library(shinyWidgets)
})

# Capture the REAL functions before patching, so they can be restored no
# matter how this script exits (normal completion, a failed-test stop(), or
# an unexpected error partway through).
.orig_s3readRDS  <- aws.s3::s3readRDS
.orig_s3saveRDS  <- aws.s3::s3saveRDS
.orig_get_bucket <- aws.s3::get_bucket
.orig_object_exists <- aws.s3::object_exists

.restore_aws_s3_namespace <- function() {
  suppressWarnings({
    utils::assignInNamespace("s3readRDS",  .orig_s3readRDS,  "aws.s3")
    utils::assignInNamespace("s3saveRDS",  .orig_s3saveRDS,  "aws.s3")
    utils::assignInNamespace("get_bucket", .orig_get_bucket, "aws.s3")
    utils::assignInNamespace("object_exists", .orig_object_exists, "aws.s3")
  })
}

.total_pass <- 0L
.total_fail <- 0L

tryCatch({

  # ── In-memory S3 mock ───────────────────────────────────────────────────────
  # Each object stored by its full S3 key (e.g. "networks/usuarios.rds").
  .mock_s3_store <- new.env(parent = emptyenv())

  mock_s3readRDS <- function(object, bucket, ...) {
    obj <- .mock_s3_store[[object]]
    if (is.null(obj)) stop("NoSuchKey: ", object)
    obj
  }
  mock_s3saveRDS <- function(x, object, bucket, ...) {
    .mock_s3_store[[object]] <- x
    invisible(x)
  }
  mock_s3getbucket <- function(bucket, prefix = "", max = 200L, ...) {
    all_keys <- ls(.mock_s3_store)
    matched  <- all_keys[startsWith(all_keys, prefix)]
    lapply(matched, function(k) list(Key = k))
  }

  # Patch aws.s3 namespace so every aws.s3::s3readRDS / s3saveRDS / get_bucket
  # call (including those with :: inside sourced files) hits the mock.
  # Restored unconditionally in this tryCatch's finally block below.
  suppressWarnings({
    utils::assignInNamespace("s3readRDS",  mock_s3readRDS,   "aws.s3")
    utils::assignInNamespace("s3saveRDS",  mock_s3saveRDS,   "aws.s3")
    utils::assignInNamespace("get_bucket", mock_s3getbucket, "aws.s3")
    # Strict reads before a write (.s3_leer_para_escribir, CM13's hd-admin
    # tables) ask whether a missing object really does not exist.
    utils::assignInNamespace("object_exists",
                             function(object, bucket, ...) {   # as aws.s3's HEAD: the status in a message
                               if (!is.null(.mock_s3_store[[object]])) return(TRUE)
                               message("Client error: (404) Not Found"); FALSE
                             }, "aws.s3")
  })

  # ── Env vars ─────────────────────────────────────────────────────────────────
  Sys.setenv(CLIENT_ID     = "networks",
             S3_BUCKET     = "mock-bucket",
             AWS_ACCESS_KEY_ID     = "mock",
             AWS_SECRET_ACCESS_KEY = "mock",
             AWS_DEFAULT_REGION    = "us-east-1",
             RESEND_API_KEY        = "sandbox",
             RESEND_FROM_EMAIL     = "noreply@test.hopdesk.com",
             HOPDESK_SECRETS_KEY   = openssl::base64_encode(openssl::rand_bytes(32)))

  # ── S3 stubs for persistence.R internal helpers ────────────────────────────
  .s3_read  <- function(key)      mock_s3readRDS(paste0("networks/", key), "mock-bucket")
  .s3_write <- function(obj, key) mock_s3saveRDS(obj, paste0("networks/", key), "mock-bucket")

  # ── Minimal S3_KEYS (superset of all keys used by tested code) ────────────
  S3_KEYS <- list(
    usuarios           = "usuarios.rds",
    username_index     = "username_index.rds",
    pending_invites    = "pending_invites.rds",
    app_audit          = "app_audit.rds",
    sync_versions      = "sync_versions.rds",
    bancos             = "bancos.rds",
    bancos_cuentas     = "bancos_cuentas.rds",
    bancos_movimientos = "bancos_movimientos.rds",
    bancos_confirmados = "bancos_confirmados.rds",
    empresas           = "empresas.rds",
    grupos             = "grupos.rds",
    proveedores        = "proveedores.rds",
    proveedores_inactivos = "proveedores_inactivos.rds",
    moves              = "invoice_moves.rds",
    notes              = "notes.rds",
    tags               = "tags.rds",
    papelera           = "papelera.rds",
    ctas_cuentas       = "ctas_cuentas.rds",
    conciliacion       = "conciliacion.rds",
    parte_alias_map    = "parte_alias_map.rds",
    policy_catalog     = "policy_catalog.rds",
    partner_policies   = "partner_policies.rds",
    policy_moves       = "policy_moves.rds",
    holiday_overrides  = "holiday_overrides.rds",
    client_registry    = "hd-admin/client_registry.rds",
    pasivos_liabilities = "pasivos_liabilities.rds",
    pasivos_provisions  = "pasivos_provisions.rds",
    abonos             = "abonos.rds",
    sap_overrides      = "sap_overrides.rds",
    erp_connections    = "erp_connections.rds",
    manual             = "manual.rds",
    pagar_hoy          = "pagar_hoy.rds",
    pagar_hoy_sync     = "pagar_hoy_sync.rds",
    interco            = "interco.rds"
  )

  "%||%" <- function(a, b) if (!is.null(a)) a else b

  source("R/persistence.R",    local = FALSE)
  # T100b: the real tiersServer's files (and the payment-file viewer's, for
  # test_payment_audit_stage.R) come from the ONE shared list, loaded here,
  # BEFORE the stand-ins below -- never from a test module, which would load
  # them again over those stand-ins for every module after it.
  source("tests/helpers/server_usuarios_archivos.R", local = FALSE)
  cargar_server_usuarios()
  # What the other modules need beyond the server.
  source("R/sap_cache.R",      local = FALSE)
  source("R/jump_logic.R",     local = FALSE)
  source("R/bancos_persistence.R", local = FALSE)
  source("R/secrets_encryption.R",     local = FALSE)
  source("R/sap_api.R",                local = FALSE)

  # ── Override hd-admin direct-read helpers (they bypass .s3_key()) ─────────
  # Re-point them at the mock store so tests can plant data there.
  # (username_index runs the real strict read and write over the mock
  # aws.s3 since CM18.)
  # No lock file = nobody locked: an empty list, as the real one returns
  # (CM14: NULL now means "could not be verified" and denies the login).
  read_emergency_lock <- function() {
    tryCatch(mock_s3readRDS("hd-admin/emergency_lock.rds", "mock-bucket"),
             error = function(e) .schema_emergency_lock())
  }
  read_pending_invites <- function() {
    tryCatch(mock_s3readRDS("hd-admin/pending_invites.rds", "mock-bucket"),
             error = function(e) .schema_pending_invites())
  }
  # The app no longer has write_pending_invites() / write_client_registry()
  # (CM13: changes go through modificar_hd_admin()); tests still use these
  # two to plant data in the mock store.
  write_pending_invites <- function(df) {
    mock_s3saveRDS(df, "hd-admin/pending_invites.rds", "mock-bucket")
    invisible(TRUE)
  }
  read_client_registry <- function() {
    tryCatch(mock_s3readRDS("hd-admin/client_registry.rds", "mock-bucket"),
             error = function(e) .schema_client_registry())
  }
  write_client_registry <- function(df) {
    mock_s3saveRDS(df, "hd-admin/client_registry.rds", "mock-bucket")
    invisible(TRUE)
  }
  # Stashed before the stub below replaces it, so tests that specifically
  # need the REAL backfill/migration logic (e.g. test_minor_hardening.R's
  # lost-update race test) can still reach it via .real_auth_load_usuarios().
  .real_auth_load_usuarios <- auth_load_usuarios

  auth_load_usuarios <- function(client_id = NULL) {
    cid <- client_id %||% Sys.getenv("CLIENT_ID")
    tryCatch(mock_s3readRDS(paste0(tolower(cid), "/usuarios.rds"), "mock-bucket"),
             error = function(e) auth_schema_usuarios())
  }
  # base / alta_inicial are accepted like the real one (CM15) and ignored here.
  # evento (T72-G): as the real one, the write layer's entry once it wrote --
  # the action's row (crear_usuario, activacion_usuario) comes from it.
  auth_save_usuarios <- function(df, client_id = NULL, alta_inicial = FALSE, base = NULL, evento = NULL) {
    cid <- client_id %||% Sys.getenv("CLIENT_ID")
    mock_s3saveRDS(df, paste0(tolower(cid), "/usuarios.rds"), "mock-bucket")
    if (exists(".t72_entrada", mode = "function"))
      tryCatch(.t72_entrada("usuarios.rds", paste0(tolower(cid), "/usuarios.rds"), df, NA_integer_, evento = evento),
               error = function(e) message("[T72] write not logged: ", conditionMessage(e)))
    invisible(TRUE)
  }

  # ── Run all test modules ───────────────────────────────────────────────────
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
    # Defensive reset: log_action() defers its S3 write via an in-memory
    # pending-queue (R/app_audit.R's .audit_queue). Without this, an unflushed
    # entry from one test module could bleed into the next module's assertions.
    # Individual test files also flush explicitly where it matters, but resetting
    # here means a forgotten flush fails loudly in its own module instead of
    # silently corrupting an unrelated one.
    if (exists(".audit_pending"))         rm(list = ls(.audit_pending),         envir = .audit_pending)
    if (exists(".audit_flush_scheduled")) rm(list = ls(.audit_flush_scheduled), envir = .audit_flush_scheduled)
    if (exists(".audit_retry_count"))     rm(list = ls(.audit_retry_count),     envir = .audit_retry_count)
    if (exists("auth_invalidate_credentials")) auth_invalidate_credentials()
    if (exists(".s3_missing_cache"))      rm(list = ls(.s3_missing_cache),      envir = .s3_missing_cache)
    tryCatch(source(file, local = e), error = function(err) {
      cat(sprintf("  ERROR loading %s: %s\n", basename(file), err$message))
      e$.fail <- e$.fail + 1L
    })
    .total_pass <<- .total_pass + e$.pass
    .total_fail <<- .total_fail + e$.fail
  }

  cat("\n====================================================\n")
  cat("  HopDesk SaaS Test Suite\n")
  cat("====================================================\n\n")

  .run_module("tests/test_saas_isolation.R")
  .run_module("tests/test_saas_erp_secrets.R")
  .run_module("tests/test_saas_erp_isolation.R")
  .run_module("tests/test_saas_erp_tiers.R")
  .run_module("tests/test_saas_erp_fallback.R")
  .run_module("tests/test_saas_perms.R")
  .run_module("tests/test_saas_sap_cache.R")
  .run_module("tests/test_saas_home_jump.R")
  .run_module("tests/test_saas_stage2_tabs.R")
  .run_module("tests/test_saas_invites.R")
  .run_module("tests/test_saas_audit.R")
  .run_module("tests/test_saas_audit_viewer.R")
  .run_module("tests/test_activity_live_refresh_toggle.R")
  .run_module("tests/test_payment_audit_stage.R")
  .run_module("tests/test_activity_multiview_selector.R")
  .run_module("tests/test_bancos_activity_logging.R")
  .run_module("tests/test_reporte_activity_logging.R")
  .run_module("tests/test_activity_stage1_detail_capture.R")
  .run_module("tests/test_activity_stage2_detail_modal.R")
  .run_module("tests/test_activity_stage3_pdf_export.R")
  .run_module("tests/test_activity_stage4_payment_file_and_vincular_fix.R")
  .run_module("tests/test_stage5_cross_tenant_cache_isolation.R")
  .run_module("tests/test_activity_stage6_zip_bulk_aggregate_log.R")
  .run_module("tests/test_stage7_global_always_resourced.R")
  .run_module("tests/test_stage8_sticky_toolbar_ui.R")
  .run_module("tests/test_stage9_pagos_pdf_export.R")
  .run_module("tests/test_stage10_cashflow_export_log.R")
  .run_module("tests/test_stage11_sap_snapshot_isolation.R")
  .run_module("tests/test_moves_save_failure_visibility.R")
  .run_module("tests/test_hopdesk_single_instance_lock.R")
  .run_module("tests/test_hopdesk_dev_bucket_override.R")
  .run_module("tests/test_staff_perms_not_leaked.R")
  .run_module("tests/test_policy_apply_no_data_loss.R")
  .run_module("tests/test_hopdesk_dev_user_sync.R")
  .run_module("tests/test_refresh_variable_rates_client_scoping.R")
  .run_module("tests/test_calendar_save_failure_visibility.R")
  .run_module("tests/test_erp_generic_source_wiring.R")
  .run_module("tests/test_saas_log_action_scoping.R")
  .run_module("tests/test_email_service_live.R")
  .run_module("tests/test_invites_tenant_scoping.R")
  .run_module("tests/test_invite_activation_page.R")
  .run_module("tests/test_email_templates.R")
  .run_module("tests/test_saas_notifications.R")
  .run_module("tests/test_saas_limit_change.R")
  .run_module("tests/test_saas_password_hashing.R")
  .run_module("tests/test_fix_soon_hardening.R")
  .run_module("tests/test_lower_urgency_hardening.R")
  .run_module("tests/test_minor_hardening.R")
  .run_module("tests/test_saas_manual_entry_client_scoping.R")
  .run_module("tests/test_bancos_staging_company_map_session.R")   # EJD2: was in no runner, so not in the CI
  .run_module("tests/test_phase2_stale_preload_cache.R")

  cat("\n====================================================\n")
  cat(sprintf("  TOTAL: %d passed, %d failed\n", .total_pass, .total_fail))
  cat("====================================================\n\n")

  if (nzchar(.solo) && !.solo_corrio)
    stop(sprintf("HD_RUNNER_SOLO=%s is not a module of this runner", .solo))
  if (.total_fail > 0L) stop(sprintf("%d test(s) failed", .total_fail))

}, finally = {
  .restore_aws_s3_namespace()
})

invisible(.total_pass)
