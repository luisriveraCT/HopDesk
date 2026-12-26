# =============================================================================
# global.R
# Loaded once at startup. Libraries, constants, pure helper functions only.
# No reactives, no server logic, no side effects beyond data loading.
# =============================================================================

# The app's root, taken ONCE while this file loads -- it loads with the root
# as the working directory (its own source("R/...") calls rely on that). Code
# that runs later must use this, never getwd(): during a session the working
# directory has been seen in the R session's temp folder (T74 F1, 2026-11-22:
# the Flujo Excel's child then could not find R/i18n.R, locally and on the
# new host). Taken again on every load: a re-launch may be another checkout.
HD_APP_DIR <- normalizePath(getwd(), winslash = "/")

# Load project .Renviron before anything else — ensures CLIENT_ID, S3_BUCKET, and
# AWS_* vars are set even when R is started outside the project directory.
if (file.exists(".Renviron")) readRenviron(".Renviron")

# Uploads up to 12 MB: Requisiciones evidence allows 10 MB per file (Shiny's
# default is 5 MB). Each module still checks its own limit on the server.
options(shiny.maxRequestSize = 12 * 1024^2)

# ── Dev/staging S3 override (added 2026-09-02) ──────────────────────────────
# CRITICAL: this repo has one single .Renviron, pointed at the LIVE
# PRODUCTION S3 bucket -- there was no way to test locally without touching
# real client data, and the single-instance lock above cannot help here
# either: shinyapps.io (the real, day-to-day production) runs on entirely
# separate infrastructure that a local Windows file lock has no way to see.
#
# Fail-safe by design, not by convention: an optional, gitignored/rscignored
# (never committed, never deployed) .Renviron.local can override
# S3_BUCKET/AWS_*/CLIENT_ID for local work -- but ONLY when this process was
# NOT launched by hopdesk_start.bat, which is the one place allowed to assert
# HOPDESK_PRODUCTION=1. Any other way of starting this app on this machine --
# RStudio/VS Code "Run App", a stray Rscript, a forgotten terminal -- picks up
# the dev override automatically the moment .Renviron.local exists, with NO
# separate opt-in step to remember. The alternative (an opt-IN dev flag)
# would silently default back to production the instant someone forgets to
# set it -- exactly the failure mode this whole fix exists to close.
# Copies real user-account/auth data, plus each active client's own
# company metadata (empresas.rds), from the production bucket into the
# dev bucket, read-only against production (never writes there), so the
# dev sandbox always has working login credentials and a real company
# list instead of starting empty every time (added 2026-09-04, after
# "Usuario o contraseña incorrecto" against an unseeded dev bucket cost
# real debugging time twice in one day; empresas.rds added the same day
# after the missing company list silently emptied out the Calendario's
# company-toggle "bubbles" -- company_map_rv() (app.R) returns c() the
# instant empresas_db() comes back as a valid-but-empty table, which is
# exactly what an unsynced dev bucket produces, not a bug in that
# reactive itself). Deliberately still narrow: empresas.rds is company
# NAME/initials/RFC metadata, not financial data (no balances, no
# transactions) -- copying it doesn't undercut the sandbox's purpose the
# way ctas_cuentas.rds (real bank account numbers/CLABEs) or any
# SAP/bancos movement data would. Parameterized (not reading Sys.getenv()
# internally) so
# tests/test_hopdesk_dev_user_sync.R can exercise this against fake
# buckets with aws.s3 fully mocked, never real S3, the same "extract the
# real function" convention used throughout this codebase's test suite.
#
# prod_aws_* (found necessary 2026-09-04, via a real end-to-end run against
# actual S3 -- not caught by mocked tests alone): by the point this function
# actually runs in the real app, .Renviron.local has ALREADY overwritten
# AWS_ACCESS_KEY_ID/SECRET/REGION to the dev bucket's own IAM user
# ("hopdesk-dev"), which has ZERO read access to the production bucket at
# all (confirmed: a plain s3readRDS(bucket=prod_bucket) using the AMBIENT
# credentials at that point gets AccessDenied every time) -- by design,
# presumably, a real security boundary between the two IAM users, not
# something to route around by loosening it. So every READ from prod here
# must explicitly pass the PRODUCTION credentials (captured by the caller
# BEFORE .Renviron.local overwrote them), while every WRITE to dev
# continues to use the ambient (dev) credentials as before, unchanged.
.hopdesk_sync_dev_users_from_prod <- function(prod_bucket, dev_bucket,
                                              prod_aws_key = NULL, prod_aws_secret = NULL,
                                              prod_aws_region = NULL) {
  # No %||% here deliberately -- it isn't defined yet at the point in this
  # file where this function is actually CALLED (see below); %||% itself
  # is only defined later, under "Early utility definitions".
  if (is.null(prod_bucket) || !nzchar(prod_bucket) ||
      is.null(dev_bucket)  || !nzchar(dev_bucket) ||
      identical(prod_bucket, dev_bucket)) {
    return(invisible(FALSE))
  }

  message("[DEV SYNC] Copying user accounts + company metadata from prod bucket '", prod_bucket,
          "' into dev bucket '", dev_bucket, "'...")

  # Only overrides key/secret/region when actually supplied -- so tests can
  # still call this with prod_aws_* left NULL and rely on their own
  # ambient/mocked s3readRDS, without needing to fake real-looking
  # credential strings just to pass through do.call()'s arg list.
  read_prod <- function(key) {
    args <- list(object = key, bucket = prod_bucket)
    if (!is.null(prod_aws_key))    args$key    <- prod_aws_key
    if (!is.null(prod_aws_secret)) args$secret <- prod_aws_secret
    if (!is.null(prod_aws_region)) args$region <- prod_aws_region
    do.call(aws.s3::s3readRDS, args)
  }

  copy_one <- function(key) {
    obj <- tryCatch(
      suppressMessages(suppressWarnings(read_prod(key))),
      error = function(e) NULL
    )
    if (is.null(obj)) {
      message("[DEV SYNC]   skip '", key, "' (not found in production)")
      return(invisible(FALSE))
    }
    ok <- tryCatch({
      aws.s3::s3saveRDS(obj, object = key, bucket = dev_bucket)
      TRUE
    }, error = function(e) {
      message("[DEV SYNC]   FAILED to write '", key, "': ", e$message)
      FALSE
    })
    if (isTRUE(ok)) message("[DEV SYNC]   OK: ", key)
    invisible(ok)
  }

  copy_one("hd-admin/usuarios.rds")
  copy_one("hd-admin/username_index.rds")

  # Read once, use twice: copy_one() re-reads+re-writes from prod_bucket
  # (consistent with every other key), and the same in-memory copy also
  # drives the active-client-list lookup just below, avoiding a second,
  # redundant network read of the exact same object.
  registry <- tryCatch(
    suppressMessages(suppressWarnings(read_prod("hd-admin/client_registry.rds"))),
    error = function(e) NULL
  )
  if (!is.null(registry)) {
    ok <- tryCatch({ aws.s3::s3saveRDS(registry, object = "hd-admin/client_registry.rds", bucket = dev_bucket); TRUE },
                   error = function(e) { message("[DEV SYNC]   FAILED to write 'hd-admin/client_registry.rds': ", e$message); FALSE })
    if (isTRUE(ok)) message("[DEV SYNC]   OK: hd-admin/client_registry.rds")
  } else {
    message("[DEV SYNC]   skip 'hd-admin/client_registry.rds' (not found in production)")
  }

  # Every ACTIVE client's own usuarios.rds -- needed for the cross-client
  # credential merge (.load_or_init_credentials(), R/auth.R) to find a
  # non-staff account (e.g. a client's own "dev" user) when logging in via
  # the shared hd-admin deployment, exactly as production does. Also that
  # client's own empresas.rds -- needed for company_map_rv() (app.R) to
  # return anything at all instead of c(), which otherwise empties out
  # every company-scoped UI element (the Calendario company-toggle
  # bubbles being the one that surfaced this, but not the only consumer).
  if (!is.null(registry) && is.data.frame(registry) && "client_id" %in% names(registry)) {
    status_col <- if ("status" %in% names(registry)) registry$status else rep(NA_character_, nrow(registry))
    active <- unique(tolower(trimws(registry$client_id[!is.na(status_col) & status_col == "active"])))
    for (cid in setdiff(active, "hd-admin")) {
      copy_one(paste0(cid, "/usuarios.rds"))
      copy_one(paste0(cid, "/empresas.rds"))
    }
  }

  message("[DEV SYNC] Done.")
  invisible(TRUE)
}

if (Sys.getenv("HOPDESK_PRODUCTION") == "1") {
  # Also fires for hopdesk_start.bat's own launch, not just a manual local
  # assertion (scripts/enable_production_mode.R) -- extra visibility there is
  # harmless and desirable, not just tolerated.
  message("[ENV] PRODUCTION MODE ACTIVE -- HOPDESK_PRODUCTION=1 asserted, using bucket '",
          Sys.getenv("S3_BUCKET"), "'. This session can read/write real client data.")
} else if (file.exists(".Renviron.local")) {
  # Capture PRODUCTION's own bucket + AWS credentials before .Renviron.local
  # overwrites them -- the dev bucket's own IAM user has no read access to
  # production at all (see .hopdesk_sync_dev_users_from_prod()'s own notes
  # above), so these must be threaded through explicitly rather than relied
  # on as ambient state once the override below has run.
  .hopdesk_prod_bucket_before_override <- Sys.getenv("S3_BUCKET")
  .hopdesk_prod_aws_key_before_override    <- Sys.getenv("AWS_ACCESS_KEY_ID")
  .hopdesk_prod_aws_secret_before_override <- Sys.getenv("AWS_SECRET_ACCESS_KEY")
  .hopdesk_prod_aws_region_before_override <- Sys.getenv("AWS_DEFAULT_REGION")
  readRenviron(".Renviron.local")
  message("[ENV] Local dev override active from .Renviron.local -- using bucket '",
          Sys.getenv("S3_BUCKET"), "', NOT production.")
  # The copy itself no longer runs here: loading this file is not starting
  # the app (tests, scripts, autoload checks all load it). It runs from
  # shinyApp(onStart = .hopdesk_copia_dev_al_arrancar) in app.R -- only
  # runApp() fires that -- and only if this flag says so (DEVSYNC paso 0,
  # 2026-11-21). HOPDESK_SIN_COPIA_DEV=1 stays as a second brake for
  # harnesses that DO runApp() the real app (arranque_app.R; CM24).
  .hopdesk_copia_dev_pendiente <- TRUE
} else {
  .hopdesk_copia_dev_pendiente <- FALSE
}

# Run by app.R's shinyApp(onStart = ...) -- i.e. only when a server really
# starts -- the prod -> dev copy of accounts and companies, then drops the
# production credentials it was given from memory (they used to stay in
# .GlobalEnv for the whole process). Never on a hosted deploy, even one
# pointed at dev: HOPDESK_HOST=connect_cloud, or a Posit host (shinyapps.io /
# Connect set R_CONFIG_ACTIVE). Never throws. Returns TRUE if it copied.
.hopdesk_copia_dev_al_arrancar <- function() {
  vars_prod <- c(".hopdesk_prod_bucket_before_override", ".hopdesk_prod_aws_key_before_override",
                 ".hopdesk_prod_aws_secret_before_override", ".hopdesk_prod_aws_region_before_override")
  donde <- parent.env(environment())   # where this file was loaded (.GlobalEnv in the app)
  on.exit(suppressWarnings(rm(list = vars_prod, envir = donde)), add = TRUE)
  host   <- tolower(trimws(Sys.getenv("HOPDESK_HOST")))
  config <- Sys.getenv("R_CONFIG_ACTIVE")
  motivo <- if (!isTRUE(get0(".hopdesk_copia_dev_pendiente", envir = donde, inherits = FALSE)))
    "not a local dev start (production, or no .Renviron.local)"
  # HOST (AWS0): any declared host but "local" is a hosted deploy -- aws,
  # connect_cloud, or one that does not exist yet: fail closed, never a copy.
  else if (nzchar(host) && !identical(host, "local")) paste0("HOPDESK_HOST=", host)
  else if (nzchar(config) && !identical(config, "default")) "hosted deploy (R_CONFIG_ACTIVE set)"
  else if (identical(Sys.getenv("HOPDESK_SIN_COPIA_DEV"), "1")) "HOPDESK_SIN_COPIA_DEV=1"
  else NULL
  assign(".hopdesk_copia_dev_pendiente", FALSE, envir = donde)
  if (!is.null(motivo)) {
    message("[DEV SYNC] omitida (", motivo, ")")
    return(invisible(FALSE))
  }
  prod <- mget(vars_prod, envir = donde, ifnotfound = list(NULL, NULL, NULL, NULL))
  tryCatch({
    .hopdesk_sync_dev_users_from_prod(
      prod[[1]], Sys.getenv("S3_BUCKET"),
      prod_aws_key    = prod[[2]],
      prod_aws_secret = prod[[3]],
      prod_aws_region = prod[[4]])
    invisible(TRUE)
  }, error = function(e) {
    message("[DEV SYNC] Failed (non-fatal, dev bucket may be missing/stale accounts): ", conditionMessage(e))
    invisible(FALSE)
  })
}

# The process's clock, in one line of the startup log (CM27, 2026-11-17):
# every Sys.Date() in the app is the SERVER's day, nothing sets TZ, and
# shinyapps.io most likely runs on UTC -- from 18:00 to 23:59 in Mexico that
# "today" would already be tomorrow. This line shows it next to Mexico's day.
# No client data.
.hopdesk_linea_tz <- function(ahora = Sys.time())
  sprintf("[ENV] TZ: Sys.timezone()=%s TZ='%s' ahora=%s Sys.Date()=%s Mexico=%s",
          Sys.timezone(), Sys.getenv("TZ"), format(ahora, "%Y-%m-%d %H:%M %Z"),
          format(ahora, "%Y-%m-%d"),   # = Sys.Date(): the day on this process's clock
          format(ahora, "%Y-%m-%d %H:%M", tz = "America/Mexico_City"))
message(.hopdesk_linea_tz())

IS_ADMIN_DEPLOYMENT <- tolower(trimws(Sys.getenv("CLIENT_ID"))) == "hd-admin"

# ── Single-instance guard (added 2026-09-02) ────────────────────────────────
# CRITICAL: every save_*() in this app does "read the whole table -> mutate
# in R memory -> overwrite the whole table back to S3", with no locking or
# versioning at the S3 level. Two live processes pointed at the SAME S3
# bucket (e.g. this machine's production instance behind ngrok, and a second
# local test run of an updated version of the code -- both read the same
# single .Renviron, so both hit the identical production bucket today) can
# silently clobber each other's saves this way: both S3 writes succeed, no
# exception is raised anywhere, and whichever process wrote last simply wins
# -- indistinguishable from a client's action being silently undone.
#
# This is made worse by a separate, confirmed Windows/R quirk:
# hopdesk_start.bat's `start "" /B "Rscript.exe" ...` does not run as one
# process -- it relaunches through an internal cmd.exe wrapper into the real
# worker process, 2-3 layers deep. Verified empirically: closing that
# script's console window does NOT stop the real worker underneath it -- it
# survives as an invisible orphan (no window, still bound to its port, still
# connected to this same S3 bucket) until something kills it directly. So
# "I closed the window, then started it again" can produce a second live
# writer with no double-launch ever being intended.
#
# Fix: a real OS-level advisory file lock (the `filelock` package), held for
# the life of this process. Verified empirically before relying on it: (1) a
# second acquire attempt while this one is alive fails immediately, (2) the
# OS releases the lock instantly and automatically the moment this process
# exits by ANY means, including a hard `taskkill /F` with no cooperation from
# this process at all -- so an orphaned process keeps correctly blocking new
# starts (as it must) with no manual staleness-timeout to tune anywhere. This
# is what hopdesk_stop.bat / hopdesk_start.bat's own cleanup step key off of
# via the companion .info file below.
# Factored into a standalone function (rather than inline top-level code) so
# tests/test_hopdesk_single_instance_lock.R can extract and exercise this
# EXACT real logic against a throwaway temp directory, the same
# "extract-the-real-block" approach test_moves_save_failure_visibility.R uses
# for .save_moves_deferred() -- never hand-reimplement the logic under test.
.hopdesk_acquire_instance_lock <- function(lock_dir_base = Sys.getenv("LOCALAPPDATA"),
                                            client_id    = Sys.getenv("CLIENT_ID"),
                                            s3_bucket    = Sys.getenv("S3_BUCKET"),
                                            os_type      = .Platform$OS.type) {
  # PRODUCTION OUTAGE FIX (2026-09-04): this guard exists specifically for
  # the Windows/hopdesk_start.bat scenario described above -- two processes
  # on the SAME Windows machine, one an invisible orphan behind a closed
  # console window. On a non-Windows deployment (shinyapps.io/Posit Connect
  # runs each app in its own isolated Linux container -- there is no "second
  # process on this machine" to guard against, and LOCALAPPDATA doesn't
  # exist there at all) that failure mode is structurally impossible, while
  # the guard's own Windows-only lock_dir_base default resolves to "" on
  # Linux, making lock_dir = file.path("", "HopDesk") = "/HopDesk" --
  # dir.create() at the filesystem root silently fails under the unprivileged
  # container user, and the subsequent filelock::lock() call then throws an
  # UNCAUGHT error ("Directory of lock file does not exist: '/HopDesk'"),
  # crashing the whole app at startup before any Shiny session code ever
  # runs. Confirmed via the actual shinyapps.io deployment logs: this is
  # exactly what took production down today, the first time this guard (added
  # 2026-09-02) was deployed there. Skip entirely off Windows -- the
  # platform's own container isolation already prevents the failure mode
  # this guard exists for.
  if (!identical(os_type, "windows")) return(invisible(NULL))

  if (!requireNamespace("filelock", quietly = TRUE)) {
    stop(
      "HopDesk cannot start: the 'filelock' package (required for the single-",
      "instance safety guard) is not installed. Run install.packages('filelock') ",
      "once, then start HopDesk again. Refusing to start WITHOUT this guard would ",
      "risk two live processes silently corrupting production data -- see the ",
      "single-instance guard notes in R/global.R."
    )
  }

  lock_dir  <- file.path(lock_dir_base, "HopDesk")
  dir.create(lock_dir, recursive = TRUE, showWarnings = FALSE)
  lock_key  <- paste0(client_id, "_", s3_bucket)
  lock_path <- file.path(lock_dir, paste0("instance_", lock_key, ".lock"))
  pid_path  <- paste0(lock_path, ".info")

  # Release a lock held by an earlier source("R/global.R") in this SAME R
  # process (e.g. pressing "Run App" again in a kept-open RStudio/VS Code R
  # session, a pattern this file already re-supports unconditionally -- see
  # the CRITICAL FIX note above) before acquiring a fresh one, so a long dev
  # session doesn't leak OS lock handles across many re-sources.
  if (exists(".hopdesk_lock", envir = .GlobalEnv, inherits = FALSE) &&
      !is.null(.GlobalEnv$.hopdesk_lock))
    tryCatch(filelock::unlock(.GlobalEnv$.hopdesk_lock), error = function(e) NULL)

  lock <- filelock::lock(lock_path, timeout = 0)

  if (is.null(lock)) {
    prior_info <- tryCatch(readLines(pid_path, warn = FALSE), error = function(e) character())
    stop(
      "\n\n=====================================================================\n",
      "HOPDESK REFUSED TO START: another HopDesk process is already running\n",
      "against this exact S3 bucket ('", s3_bucket, "', client '", client_id, "').\n\n",
      "Starting a second one would risk two processes silently overwriting each\n",
      "other's saves in production. This can happen even if hopdesk_start.bat's\n",
      "window was already closed -- on Windows, closing that window does NOT\n",
      "reliably stop the real R process running underneath it.\n\n",
      if (length(prior_info))
        paste0("Last known running instance:\n  ", paste(prior_info, collapse = "\n  "), "\n\n")
      else "",
      "To resolve: run hopdesk_stop.bat, confirm in Task Manager's Details tab\n",
      "that no Rscript.exe remains, then start HopDesk again.\n",
      "====================================================================="
    )
  }

  writeLines(
    c(paste0("pid: ",        Sys.getpid()),
      paste0("host: ",       Sys.info()[["nodename"]]),
      paste0("started_at: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
      paste0("client_id: ",  client_id),
      paste0("s3_bucket: ",  s3_bucket)),
    pid_path
  )

  lock
}

.hopdesk_lock <- .hopdesk_acquire_instance_lock()

# Deliberately no Shiny stop-callback/cleanup hook here: global.R is
# unconditionally re-sourced on every app.R launch, including repeated ones in
# the same persistent R session (see the CRITICAL FIX note atop this file) --
# a registered stop callback would accumulate once per re-source instead of
# replacing, and R/global.R is required to stay free of exactly this kind of
# non-idempotent side effect (enforced by
# tests/test_stage7_global_always_resourced.R). Not needed anyway: the OS
# releases this lock immediately on ANY process exit, graceful or killed
# (verified empirically), and the next process to acquire it simply
# overwrites this stale .info file with its own -- also verified empirically.

# Reset the S3 preload guard on re-source so a fresh global.R source always
# re-runs the preload with the correct CLIENT_ID (needed after .Renviron changes).
if (exists(".s3_preload_done", envir = .GlobalEnv))
  suppressWarnings(rm(".s3_preload_done", envir = .GlobalEnv))

# ── Libraries ─────────────────────────────────────────────────────────────────
library(shiny)
library(shinyjs)
library(bslib)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(scales)
library(purrr)
library(DT)
library(shinyWidgets)
library(aws.s3)
library(httr)       # SAP Service Layer API calls
library(jsonlite)   # SAP response parsing
library(uuid)       # note / manual entry IDs
library(readxl)     # Excel import in proveedores module
library(openxlsx)   # Excel export in cashflow report
library(shinymanager)
library(callr)
library(openssl)    # Stage 3: ERP secret encryption (R/secrets_encryption.R)
library(scrypt)     # Stage 7: password hashing (R/auth.R)
# htmltools loaded transitively by Shiny; htmltools::HTML() used directly in calendar_html()

# ── Early utility definitions ─────────────────────────────────────────────────
# NULL, empty, or a single NA -> y (a vector or a list, as before). A function
# or an environment is returned as it is without asking is.na(), which warned
# "is.na() applied to ... 'closure'" for every reactive passed (T88-3c).
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && (is.atomic(x) || is.list(x)) && isTRUE(is.na(x)))) y else x
}

strip_accents <- function(x) {
  stringi::stri_trans_general(x %||% "", "Latin-ASCII")
}

# ── The three kinds of ledger row, and how they actually differ ────────────
#
# A ledger row's `source` column is either "manual", "provision", or an
# erp_type key from R/erp_connector_registry.R (e.g. "sap_b1_service_layer";
# NA/blank normalized to SAP_B1_ERP_TYPE on load, per .schema_pagar_hoy's own
# documentation — historical rows may still literally say "sap" from before
# erp_type-based values existed, see is_erp_sourced()'s own comment below for
# why that's harmless). This isn't just a label — it's the one thing that
# decides how far the app is allowed to go when touching a row:
#
# ERP-SOURCED (anything that isn't "manual"/"provision", including NA):
# owned by an external system HopDesk doesn't control — today only SAP, but
# is_erp_sourced() checks by exclusion specifically so a future second ERP
# integration is automatically recognized too, with no second copy of this
# check needed at any call site. An ERP row otherwise lives
# and moves through the app EXACTLY like a manual entry (staged, edited,
# viewed in Vencidos, confirmed, etc.) — the one hard rule is that no in-app
# action may ever remove it from Calendario; only the ERP's own next
# snapshot pull can make it disappear (because it was closed out there).
# Confirming an ERP row turns it into a ghost (crossed out, excluded from
# every calculation) rather than removing it. Agenda-level removal is
# always safe for an ERP row regardless — Agenda never holds the real data,
# so nothing is lost by unstaging it.
#
# MANUAL ("manual"): fully owned by HopDesk, no restrictions. Confirming or
# deleting one removes it from Calendario entirely (never ghosted) — the
# only trace that survives is a permanent, immutable archive record (see
# R/persistence.R's add_to_papelera()/restore_from_papelera()), which undo
# restores losslessly.
#
# PROVISION-DERIVED ("manual" with a non-NA provision_id, or historically
# "provision" for the raw, unconverted placeholder row): a provision itself
# is NEVER staged to Agenda and NEVER confirmed — it can't be, by
# construction (see R/pasivos_calendar_glue.R, which only ever surfaces
# provisions with estado=="provisional" into the ledger). What CAN be
# staged and confirmed is a real, separate item created by converting the
# provision (R/pasivos_module.R's .pasivos_perform_conversion()) — once
# that conversion happens, the derived item behaves exactly like any other
# manual entry for confirm/delete/undo purposes. `provision_id` on that
# item is lineage/traceability metadata only — it does not change how the
# item's own confirmation or recovery works. Recovering a CONFIRMED item
# always recovers the ITEM, regardless of whether it came from a provision.
# Recovering a DELETED, unconverted provision is a different operation
# entirely, at the Pasivos level, unrelated to Agenda or bancos_confirmados.
# Generalized 2026-09-14 for multi-ERP support: was `source == "sap"`, a
# literal that would have silently stopped recognizing ERP-sourced rows the
# moment a second connector (Odoo, Oracle, ...) started tagging rows with
# its own erp_type instead of the old hardcoded "sap". Checking by exclusion
# instead means any current or future erp_type value is automatically
# recognized with no code to touch when a new connector is registered --
# and is fully backward-compatible with every historical row already
# persisted (including papelera archives) still literally saying "sap",
# since "sap" is (and always was) neither "manual" nor "provision" either.
is_erp_sourced <- function(source) {
  is.na(source) | !(source %in% c("manual", "provision"))
}

# ── Source modules ────────────────────────────────────────────────────────────
source("R/i18n.R")
source("R/monedas.R")
source("R/zona.R")
source("R/hd_registro.R")
source("R/hd_piezas.R")
source("R/hd_columnas.R")
source("R/hd_table.R")
source("R/persistence.R")
source("R/pagos_generados_persistence.R")
source("R/email_service.R")
source("R/policy_engine.R")
source("R/catalogo_mercado.R")   # Forecasting F1: the one list of market series (before mercado.R, fx_banxico.R and the seed)
source("R/mercado_series.R")     # Forecasting F1: the shared store of market series (no reader yet)
source("R/mercado.R")   # T116 F2: countries + the staff's official calendar
source("R/tier_registry.R")
source("R/permisos.R")
source("R/sap_cache.R")
source("R/jump_logic.R")
source("R/tiers_tab_config.R")
source("R/auth.R")
source("R/avisos.R")
source("R/empresas_identidad.R")   # T47: shared by data_pipeline (IC filter) and bancos_detect
source("R/data_pipeline.R")
source("R/sap_api.R")
source("R/secrets_encryption.R")
source("R/erp_connector_registry.R")
source("R/ledger_module.R")
source("R/ui_components.R")
source("R/notes_handlers.R")
source("R/manual_entry_handlers.R")
# Settings — split across R/settings/ for session efficiency.
# MUST use local=TRUE so these files execute in sharedEnv (same as global.R).
# Without it they land in .GlobalEnv whose closure chain cannot reach S3_KEYS,
# strip_accents, or any symbol defined directly in global.R.
source("R/settings/settings_helpers.R",   local = TRUE)
source("R/settings/settings_bp.R",        local = TRUE)
source("R/settings/settings_proveedores.R", local = TRUE)
source("R/settings/settings_cuentas.R",   local = TRUE)
source("R/settings/settings_sincro.R",    local = TRUE)
source("R/settings/settings_policies.R",  local = TRUE)
source("R/settings/settings_companies.R", local = TRUE)
source("R/settings/settings_mercado.R",  local = TRUE)   # T116 F2
source("R/settings/settings_mercado_series.R", local = TRUE)   # market series by code (piece 3)
source("R/settings/settings_multifirma.R", local = TRUE)   # the Multifirma card (over R/multifirma.R)
source("R/settings/settings_asesor_contexto.R", local = TRUE)   # Asesor: notas de contexto
source("R/settings/settings_hub.R",       local = TRUE)
source("R/ppl_generator.R")
source("R/pagos_layouts.R")   # T84 B2: which layout writes a payment file (after ppl_generator)
source("R/bancos_parser.R")
source("R/bancos_detect.R")
source("R/bancos_importadores.R")   # T84 A2: which importer reads a statement (after parser and detector)
source("R/bancos_persistence.R")
source("R/bancos_respuesta.R")   # T93: BajíoNet's report -> confirmations (after ppl_generator and pagos_generados)
source("R/bancos_formatos.R")
source("R/bancos_module.R")
source("R/proveedores_match.R")
source("R/proveedores_excel.R")   # Excel import helpers (T08); proveedores_module.R uses them
source("R/proveedores_module.R")
source("R/pasivos_schemas.R")
source("R/pasivos_persistence.R")
source("R/pasivos_proveedores.R")   # T143: Pasivos' suppliers in Políticas de pago (modificar_pasivos_liabilities() records them)
# Requisiciones (front E): they use the pasivos schemas and etapa_de_provision_en().
source("R/adjuntos_s3.R")
source("R/adjuntos_registro.R")    # T106: the attachments layer -- what can have documents
source("R/adjuntos_almacen.R")     # T106: where their bytes live (S3 today)
source("R/adjuntos_documentos.R")  # T106: the documents table
source("R/adjuntos_cfdi.R")        # T106 2a: what a CFDI says (fiscal UUID), read when attached
source("R/adjuntos_pasivo_ui.R")   # T106: "Documentos" in a liability's detail
source("R/requisiciones_persistence.R")
source("R/pasivos_capabilities.R")
source("R/pasivos_audit.R")
source("R/app_audit.R")
source("R/forecasting_schemas.R")
source("R/forecasting_persistence.R")
source("R/forecasting_metric_registry.R")
source("R/forecasting_sources.R")
source("R/forecasting_source_banxico.R")
source("R/forecasting_source_fred.R")
source("R/forecasting_source_ecb.R")     # T116 F3 (Yahoo retired)
source("R/forecasting_source_nyfed.R")   # T116 F3
source("R/forecasting_source_bm.R")      # World Bank metals (mercado)
source("R/forecasting_methods.R")
source("R/forecasting_indicators.R")
source("R/forecasting_resolve.R")
source("R/forecasting_module.R")
source("R/pasivos_calendar_glue.R")
source("R/pasivos_observers.R")
source("R/pasivos_module.R")
source("R/sync_bus.R")
source("R/offline_queue.R")
# Idempotent starter (see its own header comment in R/offline_queue.R) --
# safe to call on every re-source of this file; only the first call in a
# given process actually schedules the offline-queue flush loop's recurring
# background callback. That scheduling primitive itself is deliberately not
# invoked directly here: tests/test_stage7_global_always_resourced.R scans
# this file's own text (comments included) for that call's fully-qualified
# name and forbids it appearing anywhere in this file at all, since
# global.R is re-sourced on every app.R launch, including repeated ones in
# the same persistent R session -- so even naming it directly in a comment,
# as an earlier version of this one did, is enough to trip that check.
.queue_start_flush_loop()
source("R/cashflow_export_module.R")

# ── Constants ─────────────────────────────────────────────────────────────────

# DO NOT USE. A session's companies are shared$company_map() (company_map_rv()
# in app.R); outside a session, build the map from that client's empresas.rds
# (.company_map_from_empresas(load_empresas(client_id))).
#
# This process-wide map used to be filled at startup and then rewritten by
# every session as its empresas loaded. Production is one process shared by
# every client, so it held whichever client loaded last -- and since c() is
# NULL, every `shared$company_map() %||% COMPANY_MAP` fell back to it exactly
# when the session's own map was empty (CM01, 2026-10-30). It stays declared,
# always empty, only so that a stale reference reads "no companies" instead of
# failing; tests/test_company_map_global_guard.R fails if code reads it again.
COMPANY_MAP <- setNames(character(0), character(0))

# Fetched synchronously at startup — must be ready before any session connects.
# empresas.rds is included so the first session's empresas load skips a round trip.
S3_KEYS_CRITICAL <- list(
  sap_snap_ar = "sap_snapshot_AR.rds",
  sap_snap_ap = "sap_snapshot_AP.rds",
  empresas    = "empresas.rds"
)

# All other keys — loaded lazily by .data_loaded observer via load_*() functions.
# Listed here so .s3_read() key lookups work correctly.
S3_KEYS <- list(
  moves                 = "invoice_moves.rds",
  notes                 = "calendar_notes.rds",
  tags                  = "invoice_tags.rds",
  manual                = "manual_invoices.rds",
  pagar_hoy             = "pagar_hoy.rds",
  conciliacion          = "conciliacion.rds",
  proveedores           = "proveedores.rds",
  proveedores_inactivos = "proveedores_inactivos.rds",
  interco               = "interco_settings.rds",
  interco_v2            = "interco_v2.rds",
  # Found missing 2026-07-29 while wiring abonos_db into sync_bus: this key
  # was never defined, so S3_KEYS$abonos was NULL and every save_abonos()/
  # load_abonos() call resolved through .s3_key() to the malformed literal
  # key "<client>/" (paste0(prefix, "/", NULL) == "networks/", confirmed live
  # against production S3 -- an object genuinely exists there, but it holds
  # unrelated stale interco_v2-shaped data, not abono records; load_abonos()
  # for the "networks" client currently returns 0 rows regardless, so this
  # fix cannot lose any abono data -- there was none reachable to lose).
  abonos                = "abonos.rds",
  papelera              = "papelera.rds",
  ctas_bancos           = "ctas_bancos.rds",
  ctas_cuentas          = "ctas_cuentas.rds",
  bancos_movimientos    = "bancos_movimientos.rds",
  bancos_cuentas        = "bancos_cuentas.rds",
  bancos_confirmados    = "bancos_confirmados.rds",
  bancos_papelera       = "bancos_papelera.rds",
  usuarios              = "usuarios.rds",
  empresas              = "empresas.rds",
  parte_alias_map       = "parte_alias_map.rds",  # Parte → alias overrides for AP matching
  pagar_hoy_sync        = "pagar_hoy_sync.rds",    # shared agenda when sync is ON
  agenda_sync_config    = "agenda_sync_config.rds", # sync enabled/disabled + metadata
  policy_catalog        = "policy_catalog.rds",    # payment policy definitions
  partner_policies      = "partner_policies.rds",  # parte → policy assignments
  policy_moves          = "policy_moves.rds",       # computed FechaVenc_Politica per invoice
  holiday_overrides     = "holiday_overrides.rds",  # add/remove specific holiday dates
  sap_overrides         = "sap_overrides.rds",       # field-level overrides for SAP invoices (Parte, Codigo, Factura, Notas)
  erp_connections       = "erp_connections.rds",     # Stage 3: per-client ERP credentials (encrypted)
  pasivos_liabilities   = "pasivos_liabilities.rds",
  pasivos_provisions    = "pasivos_provisions.rds",
  pasivos_modifiers     = "pasivos_modifiers.rds",
  pasivos_estimates     = "pasivos_estimates.rds",
  pasivos_card_expenses = "pasivos_card_expenses.rds",
  pasivos_audit         = "pasivos_audit.rds",
  pasivos_proveedores   = "pasivos_proveedores.rds",  # T143: last day each Pasivos parte had a live liability (only grows)
  app_audit             = "app_audit.rds",
  pagos_generados       = "pagos_generados.rds",  # structured payment-file audit trail (see R/pagos_generados_persistence.R)
  respuestas_banco      = "respuestas_banco.rds", # T93: what the bank's report said of each payment (append-only, R/bancos_respuesta.R)
  revisiones            = "revisiones.rds",       # T155: Panorama's Observaciones (resolving is a status; only grows)
  # Forecasting module (Stage 6.1)
  forecasting_series_observations = "forecasting_series_observations.rds",
  forecasting_metrics             = "forecasting_metrics.rds",
  forecasting_sources             = "forecasting_sources.rds",
  forecasting_methods             = "forecasting_methods.rds",
  forecasting_indicators          = "forecasting_indicators.rds",
  forecasting_subscriptions       = "forecasting_subscriptions.rds",
  forecasting_manual_curves       = "forecasting_manual_curves.rds",
  forecasting_fetch_log           = "forecasting_fetch_log.rds",
  group_config                    = "group_config.rds",
  # Multi-tenant: conglomerate / client groups — see R/persistence.R
  grupos                          = "grupos.rds",
  # Cross-process sync bus: tiny named-integer list written on every bump so
  # other R workers can detect version changes even across process boundaries.
  sync_versions                   = "sync_versions.rds",
  # Tier display configuration (labels, colors) — kept in S3_KEYS so the missing-key
  # cache does not blacklist it after the first failed read per session.
  tiers_config                    = "tiers_config.rds"
)

# Validate required env vars at startup. CLIENT_ID drives all credential
# lookups — see R/persistence.R for full convention.
# T74: fails CLOSED. On a host where the variables are typed in by hand
# (Connect Cloud: they do not travel in .Renviron), one forgotten variable
# used to give an app that opened "empty" with only a warning in the log;
# now it refuses to start (rule 16). The message names what is missing,
# never a value. A harness or script that loads this file without S3 on
# purpose says so with options(hopdesk.sin_s3 = TRUE): it then only warns.
HD_ENV_REQUERIDAS <- c("CLIENT_ID", "S3_BUCKET", "AWS_ACCESS_KEY_ID",
                       "AWS_SECRET_ACCESS_KEY", "AWS_DEFAULT_REGION")
.check_env_vars <- function() {
  missing <- HD_ENV_REQUERIDAS[!nzchar(Sys.getenv(HD_ENV_REQUERIDAS))]
  if (!length(missing)) return(invisible(TRUE))
  if (isTRUE(getOption("hopdesk.sin_s3"))) {
    warning("Missing env vars (options(hopdesk.sin_s3 = TRUE), so only a warning): ",
            paste(missing, collapse = ", "), "\nS3 persistence will not work.", call. = FALSE)
    return(invisible(FALSE))
  }
  stop("HopDesk will not start: missing env vars: ", paste(missing, collapse = ", "),
       ".\nSet them in .Renviron or in the host's variables (Connect Cloud: Settings > Variables).",
       "\nA test or script that runs without S3 on purpose sets options(hopdesk.sin_s3 = TRUE) first.",
       call. = FALSE)
}
.check_env_vars()

# Configure AWS credentials for this client — must run after persistence.R is sourced
# (s3_init is defined there). Called here so credentials are ready before any
# load_*() call in the server function.
s3_init()

# Cross-session SAP cache — populated after first live fetch, consumed by the
# subsequent app session to avoid the double SAP fetch that shinymanager causes
# by calling server() twice (auth session + app session after login redirect).
# Keyed by client id (see R/sap_cache.R) so one client's session can never seed
# a different client's session with its data. Reset on every runApp() so
# development restarts always get a fresh fetch.
.GlobalEnv$.sap_global_cache <- list()
.GlobalEnv$.session_count    <- 0L

# ── S3 pre-load (runs once at startup, before any session connects) ─────────────
# On Linux/macOS: mclapply (fork-based, zero overhead, true parallel).
# On Windows:     plain lapply — spawning R worker processes costs more than
#                 the network overlap saves for ~18 small RDS files.
# Guard prevents double-execution if global.R is sourced more than once.
if (!exists(".s3_preload_done", envir = globalenv())) {
  .s3_preload_done <- TRUE
  local({
    message("[LOAD] Fetching S3 objects...")
    t0     <- proc.time()
    keys   <- unlist(S3_KEYS_CRITICAL, use.names = TRUE)
    cid_lo <- tolower(toupper(trimws(Sys.getenv("CLIENT_ID"))))
    bucket <- Sys.getenv("S3_BUCKET")

    reader <- function(key_suffix) {
      tryCatch({
        out <- NULL
        suppressMessages(
          capture.output(
            out <- aws.s3::s3readRDS(
              object = paste0(cid_lo, "/", key_suffix),
              bucket = bucket
            ),
            type = "output"
          )
        )
        list(ok = TRUE, valor = out)
      }, error = function(e) list(ok = FALSE))
    }

    raw <- if (.Platform$OS.type != "windows") {
      parallel::mclapply(as.list(keys), reader, mc.cores = min(4L, length(keys)))
    } else {
      lapply(as.list(keys), reader)
    }

    # T171: only a read that worked is cached, as in Phase 2 (A2, PERF2). A
    # failed one stays out, so a later read goes to S3 with its retries; this
    # used to cache NULL here for the whole life of the process. (A forked
    # worker that died comes back as a try-error string or NULL: not cached.)
    for (i in seq_along(keys))
      if (is.list(raw[[i]]) && isTRUE(raw[[i]]$ok))
        assign(keys[[i]], raw[[i]]$valor, envir = .s3_preload_cache)

    message(sprintf("[LOAD] %d S3 objects fetched in %.1fs",
                    length(keys), (proc.time() - t0)[["elapsed"]]))

    # T166b: the sign-in's index, registry and hd-admin accounts (shared
    # deployment only; only reads that worked are kept). R/auth.R.
    tryCatch(auth_precargar_entrada(),
             error = function(e) message("[AUTH] sign-in preload skipped: ", conditionMessage(e)))
  })
}

# ── Runtime cache (populated on first session, shared across all sessions) ──────
# Nothing is loaded here at process start — S3 reads happen in the server's
# first observe() and are cached here so subsequent sessions pay nothing.
# .cache_get / .cache_set are used throughout the app.
#
# CRITICAL FIX (found 2026-08-27, investigating a treasurer's invoice-date
# moves appearing to vanish): this cache's keys used to be bare strings
# ("moves", "interco_v2", ...) with NO client_id in them at all. In this
# app's single-shared-deployment model (docs/saas_rebuild/ARCHITECTURE.md
# §3) one running worker process legitimately serves MULTIPLE different
# clients' sessions, each with its own client_id resolved from the logged-in
# user, not from a fixed per-deployment env var. A bare "moves" key means
# whichever client's session happens to populate the cache FIRST in a given
# process silently serves ITS data to every other client's session that
# calls load_moves()/load_interco_v2() afterward in that same process --
# load_moves() had no client_id-awareness in its cache read at all, so this
# was live and unconditional, not an edge case. This reproduces exactly the
# reported symptom (a client's own moved invoice dates appearing to revert
# to raw SAP dates) whenever an emptier/different client's cache entry wins
# the race, and is a real cross-tenant data exposure risk independent of
# that specific symptom -- the same "McDonald's employee must never see
# KFC's data" boundary every other persistence function in this file is
# built to respect. Fixed by scoping every cache key by client_id, using the
# exact same resolution convention as .s3_key() (R/persistence.R) --
# explicit client_id if given, else the CLIENT_ID env var -- so a cache
# lookup can never cross a client boundary regardless of call order.
.sap_snapshot_cache <- list(AR = NULL, AP = NULL)
.app_data_cache     <- list()

.cache_scoped_key <- function(key, client_id = NULL) {
  prefix <- if (!is.null(client_id) && nzchar(client_id))
              tolower(trimws(client_id))
            else
              tolower(.client_id())
  paste0(prefix, "/", key)
}
.cache_get <- function(key, client_id = NULL) .app_data_cache[[.cache_scoped_key(key, client_id)]]
.cache_set <- function(key, value, client_id = NULL) {
  .app_data_cache[[.cache_scoped_key(key, client_id)]] <<- value
}

# ── Formatting helpers ─────────────────────────────────────────────────────────

# Kept only for the activity log's text (pagar_hoy_module.R, saldo de
# apertura): what the log already says stays as it was. Any amount on screen
# goes through monto_moneda() (R/monedas.R) (T55b); a guardian forbids new
# calls (tests/test_t55b_montos.R).
fmt_money <- function(x) {
  paste0("$ ", scales::number(x, big.mark = ",", accuracy = 0.01))
}

# Month label in the session's language: "febrero 2026" (comun.mes_largo.*)
mes_es <- function(date) {
  paste0(tr(paste0("comun.mes_largo.", month(as.Date(date)))), " ", year(as.Date(date)))
}

# ── BP Reference No. column guesser ───────────────────────────────────────────
# SAP exports NumAtCard under different column names depending on UI language.
# Preferred names cover ES / EN / DE / FR / PT / IT / NL / PL.
# Falls back to a regex that matches any "ref + SN/BP/partner/tiers/GP" pattern.
guess_bp_ref_col <- function(df) {
  nms <- names(df)
  preferred <- c(
    # Spanish
    "N\u00famero de referencia del SN", "N\u00fam. ref. SN", "Ref. SN",
    "No. ref. SN", "N\u00ba ref. SN",
    # English
    "BP Ref. No.", "BP Reference No.", "Customer Ref. No.",
    "Vendor Ref. No.", "Ref. No.", "NumAtCard",
    # German
    "Referenz des GP", "GP-Referenz",
    # French
    "R\u00e9f. tiers", "No r\u00e9f. tiers",
    # Portuguese
    "No. ref. PN", "Ref. PN",
    # Italian
    "Rif. fornitore", "Rif. cliente",
    # Dutch
    "Ref.nr. relatie",
    # Polish
    "Nr ref. kontrahenta"
  )
  hit <- preferred[preferred %in% nms][1]
  if (!is.na(hit)) return(hit)
  # Regex fallback
  idx <- which(grepl(
    "(?i)(ref.*sn|sn.*ref|bp.*ref|ref.*bp|ref.*partner|partner.*ref|numatcard|ref.*tiers|ref.*gp|gp.*ref|ref.*pn|ref.*kontrah)",
    nms, perl = TRUE
  ))[1]
  if (length(idx) && !is.na(idx)) return(nms[idx])
  NULL
}

# ── Calendar grid helper ───────────────────────────────────────────────────────
# Returns a tibble with one row per day in the month, with week/wday coords
# Returns a tibble with one row per day in the month, with week/wday coords.

calendar_grid <- function(month_start) {
  ms  <- as.Date(floor_date(as.Date(month_start), "month"))
  me  <- as.Date(ceiling_date(ms, "month") - days(1))
  tibble(Fecha = seq.Date(ms, me, by = "day")) |>
    mutate(
      wday       = wday(Fecha, week_start = 1),
      start_wday = wday(ms, week_start = 1),
      week       = ((day(Fecha) + start_wday - 2L) %/% 7L) + 1L
    )
}

# ── Calendar HTML renderer ─────────────────────────────────────────────────────
# Pure function: data in, htmltools tag out. No reactives, no side effects.
# data_due columns: Fecha (Date), Moneda (chr), Parte (chr), Importe (num)
# tags_day: optional named list(date_string -> tag_type) for tile badges
#
# Clicking a day fires: Shiny.setInputValue(input_id, {date, ledger, nonce})

calendar_html <- function(
    data_due,
    month_start,
    currency,
    title_prefix = "Cobros esperados",
    ledger       = "AR",
    input_id     = "cal_click",
    max_rows     = 4,
    tags_day     = list(),     # named list: "2026-02-14" -> "urgent"|"important"|"both"
    staged_keys  = NULL,       # data.frame with cols Empresa, Moneda, Documento — staged invoices
    party_tags          = list(),     # named list: "2026-02-14|Parte" -> "urgent"|"important"|"both"|""
    available_currencies = character(0), # currencies active this month for inline selector
    monedas_orden        = NULL        # the client's colour order (monedas_orden_sesion(), T136)
) {

  ms    <- as.Date(floor_date(as.Date(month_start), "month"))
  me    <- as.Date(ceiling_date(ms, "month") - days(1))
  cur      <- toupper(trimws(currency))
  # The badge's colour: the currency's place in the client's order
  # (moneda_color(), R/monedas.R, T136) -- the same as Bancos, Pasivos and the
  # Reporte -- and its tint at 13 % (TEMA 6-1). With monedas_orden = NULL
  # every currency is moneda-otra (grey): the one caller (R/ledger_module.R)
  # passes it. A fixture that loads global.R by pieces may not have
  # R/monedas.R: then the text's own colour (currentColor), never a hex.
  cur_col  <- tryCatch(moneda_color(cur, monedas_orden), error = function(e) "currentColor")
  cur_tint <- tryCatch(moneda_color(cur, monedas_orden, pct = 13),
                       error = function(e) "color-mix(in srgb, currentColor 13%, transparent)")
  # T6-12: the user's day (CM27, R/zona.R, sourced above), never the
  # server's Sys.Date(). A fixture that loads this file by pieces sources
  # R/zona.R too.
  today <- hoy_usuario()
  # T55: the amounts in whole units as monto_moneda() writes them, the
  # currency's code from `currency` (the selector above names it, so a row
  # shows the number alone; the day's total carries it).
  monto_dia <- function(v, codigo) monto_moneda(v, cur, decimales = 0L, codigo = codigo)

  # ── Aggregate data ──────────────────────────────────────────────────────────
  dcur <- data_due |>
    mutate(Moneda = toupper(trimws(Moneda))) |>
    filter(Moneda == cur, Fecha >= ms, Fecha <= me, !is.na(Fecha)) |>
    mutate(Importe = abs(Importe))
  # fix-aprox-pantallas (integrator's permission, this function only): a party
  # whose amount includes one converted at today's FIX (aprox, from
  # to_calendar_data) and the day's total say "\u2248 " (≈), with the help on hover
  # (escaped as an attribute). Without the column, the HTML is today's.
  if (!"aprox" %in% names(dcur)) dcur$aprox <- rep(FALSE, nrow(dcur))
  ayuda_aprox <- tryCatch(if (exists("fx_ayuda_total", mode = "function") && exists(".fx_para_mostrar", mode = "function"))
    fx_ayuda_total(.fx_para_mostrar()) else "", error = function(e) "")
  if (!is.character(ayuda_aprox) || length(ayuda_aprox) != 1L || is.na(ayuda_aprox)) ayuda_aprox <- ""
  titulo_aprox <- if (nzchar(ayuda_aprox)) paste0(' title="', htmltools::htmlEscape(ayuda_aprox, attribute = TRUE), '"') else ""
  message("[CAL_HTML] cur=", cur, " data_due_rows=", nrow(data_due),
        " dcur_rows=", nrow(dcur),
        " monedas_in=", paste(unique(data_due$Moneda), collapse=","))

  # Tag priority weight helper — tagged rows float to the top, A, B, C
  # (HD_ETIQUETAS in R/hd_columnas.R)
  tag_weight <- function(tag) HD_ETIQUETAS[[tag]]$peso %||% 4L

  per_party_raw <- dcur |>
    group_by(Fecha, Parte) |>
    summarise(Importe = sum(Importe, na.rm = TRUE), aprox = any(aprox %in% TRUE), .groups = "drop")

  # Fast path: party_tags is almost always empty — avoid per-row list lookups
  per_party <- if (length(party_tags) == 0L) {
    per_party_raw |> arrange(Fecha, desc(Importe))
  } else {
    per_party_raw |>
      mutate(
        .tag_key    = paste0(as.character(Fecha), "|", Parte),
        .party_tag  = vapply(.tag_key, function(k) party_tags[[k]] %||% "", character(1)),
        .tag_weight = vapply(.party_tag, tag_weight, integer(1))
      ) |>
      arrange(Fecha, .tag_weight, desc(Importe)) |>
      select(-.tag_key, -.tag_weight)
  }

  # Urgent/important tags per day from tags_day argument.
  # Guard: only emit a tag badge when the day actually has visible items in the
  # current currency view.  tags_day_map_rv is currency-agnostic by design (to
  # avoid re-running on currency switches), so without this check a tagged item
  # in USD would leave a badge on an otherwise-empty day of the MXN calendar,
  # and moved/deleted items whose day became empty would still show a badge.
  tag_for_day <- function(d) {
    key <- as.character(d)
    if (!key %in% names(day_parties)) return("")
    tags_day[[key]] %||% ""
  }

  # ── Build day-level summary ──────────────────────────────────────────────────
  # Split per_party by Fecha into a named list for fast lookup
  day_parties <- split(per_party, per_party$Fecha)

  # ── Staged (en proceso) count per day ───────────────────────────────────────
  # staged_keys is a data.frame with Empresa, Moneda, Documento, FechaVenc.
  # Use FechaVenc directly so manual/custom entries also show on the calendar
  # without needing to match against SAP data_due rows.
  staged_dates <- character(0)
  staged_count_by_day <- list()
  if (!is.null(staged_keys) && nrow(staged_keys) > 0) {
    if ("FechaVenc" %in% names(staged_keys)) {
      # Primary path: date comes from pagar_hoy FechaVenc — works for all entry types
      sk_dated <- staged_keys |>
        dplyr::filter(!is.na(FechaVenc)) |>
        dplyr::mutate(Fecha = as.Date(FechaVenc))
      if (nrow(sk_dated) > 0) {
        day_staged <- sk_dated |>
          group_by(Fecha) |>
          summarise(n_staged = n(), .groups = "drop")
        staged_count_by_day <- setNames(
          as.list(day_staged$n_staged),
          as.character(day_staged$Fecha)
        )
        staged_dates <- names(staged_count_by_day)
      }
    } else if (nrow(dcur) > 0 && all(c("Empresa","Documento") %in% names(data_due))) {
      # Fallback: join against SAP data_due (for entries that lack FechaVenc)
      staged_in_view <- data_due |>
        mutate(Moneda = toupper(trimws(Moneda))) |>
        filter(Moneda == cur, !is.na(Fecha)) |>
        inner_join(
          staged_keys |> select(Empresa, Moneda, Documento) |>
            mutate(Moneda = toupper(trimws(Moneda))),
          by = c("Empresa", "Moneda", "Documento")
        )
      if (nrow(staged_in_view) > 0) {
        day_staged <- staged_in_view |>
          group_by(Fecha) |>
          summarise(n_staged = n(), .groups = "drop")
        staged_count_by_day <- setNames(
          as.list(day_staged$n_staged),
          as.character(day_staged$Fecha)
        )
        staged_dates <- names(staged_count_by_day)
      }
    }
  }

  # ── Calendar grid (Mon–Sun, weeks as rows) ──────────────────────────────────
  grid <- calendar_grid(ms)

  # Week rows needed
  n_weeks <- max(grid$week)

  # Day-of-week header
  # Monday first; 6 and 7 are the weekend (by position, in any language).
  dow_labels <- vapply(1:7, function(i) tr(paste0("comun.dia_corto.", i)), character(1))

  # ── Render one tile ─────────────────────────────────────────────────────────
  # is_weekend is precomputed from the grid column index (d >= 6) by the caller.
  render_tile <- function(fecha, is_weekend) {
    if (is.na(fecha)) {
      return('<div class="cal-tile cal-tile--empty"></div>')
    }

    date_str   <- as.character(fecha)
    is_today   <- fecha == today
    parties    <- day_parties[[date_str]]
    has_data   <- !is.null(parties) && nrow(parties) > 0
    day_tag    <- tag_for_day(fecha)
    n_staged   <- staged_count_by_day[[date_str]] %||% 0L
    # Never show the staged-count badge over a day with zero visible line
    # items -- staged_count_by_day is currency-agnostic and can carry a
    # stale/cross-filter entry for a day this view shows nothing for
    # (e.g. a staged item whose invoice no longer appears here at all).
    # Same guard already applied to tag_for_day() above, for the same reason.
    has_staged <- n_staged > 0 && has_data

    tile_class <- paste0(
      "cal-tile",
      if (is_today)   " cal-tile--today"   else "",
      if (is_weekend) " cal-tile--weekend" else "",
      if (has_data)   " cal-tile--has-data" else "",
      if (has_staged) " cal-tile--en-proceso" else "",
      if (day_tag == "urgent")    " cal-tile--urgent"    else "",
      if (day_tag == "important") " cal-tile--important" else "",
      if (day_tag == "both")      " cal-tile--both"      else ""
    )

    # Day number header row
    day_num_html <- paste0('<span class="cal-daynum"', if (is_today) paste0(' title="', htmltools::htmlEscape(tr("comun.calendario.hoy"), attribute = TRUE), '" aria-current="date"') else "", '>', day(fecha), '</span>')

    # Tag badge pills in the header
    tag_badge_html <- if (nzchar(day_tag)) {
      badge_class <- switch(day_tag,
        urgent    = "cal-badge cal-badge--urgent",
        important = "cal-badge cal-badge--important",
        both      = "cal-badge cal-badge--both",
        ""
      )
      badge_label <- switch(day_tag,
        urgent    = tr("comun.calendario.marca.urgente"),
        important = tr("comun.calendario.marca.importante"),
        both      = tr("comun.calendario.marca.ambas"),
        ""
      )
      paste0('<span class="', badge_class, '">', badge_label, '</span>')
    } else ""

    staged_pill_html <- if (has_staged) {
      paste0('<span class="cal-badge cal-badge--staged">', as.character(hd_icono("hourglass-half")), ' ', n_staged, '</span>')
    } else ""

    tile_header_html <- paste0(
      '<div class="cal-tile-header">',
        day_num_html,
        '<div class="d-flex gap-1 flex-wrap justify-content-end">',
          staged_pill_html,
          tag_badge_html,
        '</div>',
      '</div>'
    )

    # Invoice rows
    body_html <- if (has_data) {
      total   <- sum(parties$Importe, na.rm = TRUE)
      n_total <- nrow(parties)
      shown   <- head(parties, max_rows)
      hidden  <- n_total - nrow(shown)

      rows_html <- vapply(seq_len(nrow(shown)), function(i) {
        p <- shown[i, ]
        paste0(
          '<div class="cal-row">',
            '<span class="cal-party">', str_trunc(p$Parte, 18), '</span>',
            if (isTRUE(p$aprox)) paste0('<span class="cal-amount"', titulo_aprox, '>\u2248 ')
            else '<span class="cal-amount">',
            monto_dia(p$Importe, FALSE), '</span>',
          '</div>'
        )
      }, character(1))

      more_html <- if (hidden > 0) {
        paste0('<div class="cal-more">', htmltools::htmlEscape(tr("comun.calendario.mas", n = hidden)), '</div>')
      } else ""

      paste0(
        '<div class="cal-rows">', paste(rows_html, collapse = ""), more_html, '</div>',
        '<div class="cal-divider"></div>',
        '<div class="cal-total">',
          '<span>', htmltools::htmlEscape(tr("comun.calendario.total")), '</span>',
          if (any(parties$aprox %in% TRUE)) paste0('<span', titulo_aprox, '>\u2248 ') else '<span>',
          monto_dia(total, TRUE), '</span>',
        '</div>'
      )
    } else ""

    # Click target — fires Shiny input
    onclick_js <- sprintf(
      "Shiny.setInputValue('%s', {date: '%s', ledger: '%s', nonce: Math.random()}, {priority: 'event'});",
      input_id, date_str, ledger
    )

    paste0(
      '<div class="', tile_class, '"',
      ' onclick="', onclick_js, '"',
      if (has_data) ' style="cursor:pointer;"' else "",
      '>',
        tile_header_html,
        body_html,
      '</div>'
    )
  }

  # ── Assemble grid ────────────────────────────────────────────────────────────
  # Store Dates directly — avoids as.character() + as.Date() round-trip per tile.
  date_lookup <- setNames(grid$Fecha, paste(grid$week, grid$wday))

  week_rows_html <- vapply(seq_len(n_weeks), function(w) {
    cells_html <- vapply(1:7, function(d) {
      render_tile(date_lookup[paste(w, d)], is_weekend = d >= 6)
    }, character(1))
    paste0('<div class="cal-week">', paste(cells_html, collapse = ""), '</div>')
  }, character(1))

  # ── Title ────────────────────────────────────────────────────────────────────
  meses <- vapply(1:12, function(i) tr(paste0("comun.mes_largo.", i)), character(1))
  month_label <- paste0(meses[month(ms)], " ", year(ms))

  toggle_onclick_ar <- "Shiny.setInputValue('cal_ledger_toggle','AR',{priority:'event'})"
  toggle_onclick_ap <- "Shiny.setInputValue('cal_ledger_toggle','AP',{priority:'event'})"

  # Build interactive month picker label
  picker_id <- paste0("cal-mpicker-", ledger)
  yr_opts   <- (year(ms) - 2):(year(ms) + 2)
  yr_btns <- paste0(
    vapply(yr_opts, function(y)
      paste0('<button class="cal-mpy-btn', if (y == year(ms)) " cal-mpy-sel" else "",
             '" onclick="hopMPickYear(\'', picker_id, '\',', y, ');">',
             y, '</button>'),
      character(1)),
    collapse = "")
  mon_btns <- paste0(
    vapply(seq_along(meses), function(i) {
      paste0('<button class="cal-mpm-btn', if (i == month(ms)) " cal-mpm-sel" else "",
             '" onclick="hopMPickSel(\'', picker_id, '\',', i, ');">',
             htmltools::htmlEscape(tr(paste0("comun.mes.", i))), '</button>')
    }, character(1)),
    collapse = "")
  period_label_html <- paste0(
    '<span class="cal-period-label" onclick="hopMPick(this)" title="', htmltools::htmlEscape(tr("comun.calendario.cambiar_mes"), attribute = TRUE), '">',
    month_label,
    '<svg class="cal-pick-arr" viewBox="0 0 10 6"><path d="M1 1l4 4 4-4" stroke="currentColor" stroke-width="1.5" fill="none" stroke-linecap="round"/></svg>',
    '<div class="cal-mpicker" id="', picker_id, '" data-sel-year="', year(ms), '" onclick="event.stopPropagation()">',
    '<div class="cal-mp-nav">',
    '<button class="cal-mp-navbtn" onclick="hopMPickNav(\'', picker_id, '\',-1)">&#8249;</button>',
    '<span class="cal-mp-navlbl">', year(ms), '</span>',
    '<button class="cal-mp-navbtn" onclick="hopMPickNav(\'', picker_id, '\',1)">&#8250;</button>',
    '</div>',
    '<div class="cal-mp-months">', mon_btns, '</div>',
    '<div class="cal-mp-years">', yr_btns, '</div>',
    '</div>',
    '</span>')

  # Build interactive currency badge
  if (length(available_currencies) > 0) {
    cur_opts_html <- paste0(
      vapply(available_currencies, function(c_opt)
        paste0('<button class="cal-cur-opt', if (c_opt == cur) " cal-cur-sel" else "",
               '" onclick="hopCurPick(\'', ledger, '\',\'', c_opt, '\');">', c_opt, '</button>'),
        character(1)),
      collapse = "")
    cur_badge_html <- paste0(
      '<span class="cal-currency-badge cal-currency-interactive"',
      ' style="background:', cur_tint, ';color:', cur_col, ';"',
      ' onclick="hopCurPick(\'', ledger, '\',null,this)" title="Cambiar moneda">',
      cur,
      '<svg class="cal-pick-arr" viewBox="0 0 10 6"><path d="M1 1l4 4 4-4" stroke="currentColor" stroke-width="1.5" fill="none" stroke-linecap="round"/></svg>',
      '<div class="cal-cur-picker" id="cal-curpicker-', ledger, '" onclick="event.stopPropagation()">',
      cur_opts_html,
      '</div>',
      '</span>')
  } else {
    cur_badge_html <- paste0('<span class="cal-currency-badge" style="background:', cur_tint, ';color:', cur_col, ';">', cur, '</span>')
  }

  # Preview arrow fires btn_preview_open via Shiny.setInputValue so the server
  # observer in app.R (observeEvent(input$btn_preview_open, ...)) can toggle
  # cf_preview_open without the button needing to be a Shiny actionButton.
  preview_arrow_html <- paste0(
    '<button class="cf-preview-toggle-btn" ',
    'onclick="Shiny.setInputValue(\'btn_preview_open\',Math.random(),{priority:\'event\'})" ',
    'title="Ver flujo de caja" aria-label="Abrir vista de flujo de caja">',
    '&#8250;',   # \u203a right-pointing angle quotation \u2014 matches the chevron in the spec
    '</button>'
  )

  # T56: "Notas del mes" in the header, next to the month: it opens the
  # Notas side panel (R/panel_lateral.R), as its menu entry does.
  notes_btn_html <- paste0(
    '<button type="button" class="notes-bar-btn cal-notes-btn" ',
    'onclick="return hdPanel.alternar(\'notas\');">',
    as.character(shiny::icon("sticky-note")), ' ',
    htmltools::htmlEscape(tr("comun.calendario.notas")),
    '</button>'
  )

  title_bar_html <- paste0(
    '<div class="cal-title-bar">',
    '<div class="cal-title-left">',
    '<div class="cal-ledger-toggle" role="group">',
    '<button class="cal-toggle-btn', if (ledger == "AR") " cal-toggle-active" else "", '"',
    ' onclick="', toggle_onclick_ar, '">', htmltools::htmlEscape(tr("tablas.cobros")), '</button>',
    '<button class="cal-toggle-btn', if (ledger == "AP") " cal-toggle-active" else "", '"',
    ' onclick="', toggle_onclick_ap, '">', htmltools::htmlEscape(tr("tablas.pagos")), '</button>',
    '</div>',
    period_label_html,
    cur_badge_html,
    preview_arrow_html,
    notes_btn_html,
    '</div>',
    '<div class="cal-title-hint">', htmltools::htmlEscape(tr("comun.calendario.ayuda_clic")), '</div>',
    '</div>'
  )

  # Day-of-week header row
  dow_row_html <- paste0(
    '<div class="cal-dow-row">',
    paste(vapply(seq_along(dow_labels), function(i) {
      paste0('<div class="cal-dow',
             if (i >= 6L) " cal-dow--weekend" else "",
             '">', dow_labels[i], '</div>')
    }, character(1)), collapse = ""),
    '</div>'
  )

  theme_class <- paste0("cal-theme-", tolower(ledger))
  htmltools::HTML(paste0(
    '<div class="', theme_class, '">',
    title_bar_html,
    '<div class="cal-grid-wrapper">',
      dow_row_html,
      '<div class="cal-grid">', paste(week_rows_html, collapse = ""), '</div>',
    '</div>',
    '</div>'
  ))
}

# Bootstrap blocks removed — auto-seeding eliminated per CLAUDIO_SPEC Stage 0.
# Accounts are created via scripts/seed_hd_admin.R (admin) or the invite flow.

# Agenda sync state is per client and read from S3: see agenda_sync_activa()
# in R/persistence.R. There is deliberately no process-global copy.

