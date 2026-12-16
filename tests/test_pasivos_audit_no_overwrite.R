# =============================================================================
# tests/test_pasivos_audit_no_overwrite.R
# pasivos_log_audit() appended to pasivos_audit.rds with
#   existing <- tryCatch(load_pasivos_audit(...), error = function(e) <empty>)
#   save_pasivos_audit(bind_rows(existing, new_row))
# so a failed read -- or one that came back empty, since .s3_read_with()
# returns NULL for a failed read as well as for a missing object -- replaced
# the WHOLE Pasivos audit with a single row (found 2026-10-31, CM05/CM06).
# Now a failed or empty read of an object that exists skips this table and
# warns; app_audit (log_action) still records the action.
# T186: the append reads with the writers' strict read (leer_tabla_para_escribir,
# which stop()s on a failed read or an object that exists and did not read) in
# one write operation (.s3_con_reintento, the real one); the fakes are that
# read and the save.
#
# S3 is never touched: the read and the save are fakes in this test's own
# environment (nothing in aws.s3 or globalenv is patched).
#
# Run from project root:  Rscript tests/test_pasivos_audit_no_overwrite.R
# =============================================================================
cat("=== test_pasivos_audit_no_overwrite ===\n\n")
suppressMessages({ library(dplyr); library(tibble) })
`%||%` <- function(a, b) if (is.null(a)) b else a

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

env <- new.env()
for (e in parse("R/pasivos_schemas.R")) eval(e, env)
for (e in parse("R/pasivos_audit.R")) eval(e, env)
env$`%||%` <- `%||%`
env$S3_KEYS <- list(pasivos_audit = "pasivos_audit.rds")
env$.s3_key <- function(key, client_id = NULL) paste0(client_id, "/", key)
env$.s3_preload_cache <- new.env(); env$.s3_missing_cache <- new.env()
env$.s3_bucket <- function() "fake"
for (e in parse("R/persistence.R", keep.source = FALSE))   # T186: the append's write operation
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c(".s3_con_reintento", ".s3_escritura_op"))
    eval(e, env)

five <- tibble::tibble(id = paste0("a", 1:5), ts = Sys.time(), user = "u", empresa = "NCS",
                       action_type = "provision.generated", target_kind = "provision",
                       target_id = paste0("p", 1:5), payload_before = NA_character_,
                       payload_after = NA_character_, session_id = NA_character_, notes = NA_character_)
scenario <- function(read) {
  saved <- NULL; logged <- 0L
  env$leer_tabla_para_escribir <- function(key, client_id, schema) read(client_id)
  env$save_pasivos_audit <- function(df, client_id = NULL) saved <<- df
  env$log_action <- function(...) logged <<- logged + 1L
  w <- NULL
  withCallingHandlers(
    suppressMessages(env$pasivos_log_audit("provision.deleted", user = "dev", target_kind = "provision",
                                           target_id = "p9", client_id = "networks")),
    warning = function(cond) { w <<- conditionMessage(cond); invokeRestart("muffleWarning") })
  list(saved = saved, logged = logged, warning = w)
}

r <- scenario(function(client_id = NULL) five)
ok("a normal read appends: 5 rows become 6", !is.null(r$saved) && nrow(r$saved) == 6L)
ok("... and the action reaches app_audit", r$logged == 1L)

r <- scenario(function(client_id = NULL) stop("timeout"))
ok("a failed read does NOT write pasivos_audit (it used to overwrite it with 1 row)", is.null(r$saved))
ok("... it warns", !is.null(r$warning) && grepl("not written", r$warning))
ok("... and the action still reaches app_audit", r$logged == 1L)

# An existing file that read back as nothing (a failed S3 read looks like
# this): the strict read refuses it (R/persistence.R, .s3_leer_para_escribir).
r <- scenario(function(client_id = NULL)
  stop("[S3] could not read pasivos_audit.rds before writing it; nothing was saved", call. = FALSE))
ok("an existing file that did not read does NOT write (it is never rewritten from empty)", is.null(r$saved))
ok("... it warns that pasivos_audit was not written", !is.null(r$warning) && grepl("not written", r$warning))

r <- scenario(function(client_id = NULL) env$.schema_pasivos_audit())   # S3's 404: no file yet
ok("an empty read with no file yet starts the audit with 1 row", !is.null(r$saved) && nrow(r$saved) == 1L)

# T72 (A1): the WRITE of pasivos_audit.rds fails (S3, the safety net). It
# used to stop() before log_action, and every caller swallows errors: the
# action was in no log at all. Now app_audit gets it first, and nothing stops.
orden <- character(); logged <- 0L; w <- NULL
env$leer_tabla_para_escribir <- function(key, client_id, schema) five
env$save_pasivos_audit <- function(df, client_id = NULL) { orden <<- c(orden, "pasivos_audit"); stop("[S3_RED] refusing to write") }
env$log_action <- function(...) { orden <<- c(orden, "app_audit"); logged <<- logged + 1L }
res <- tryCatch(withCallingHandlers(
  suppressMessages(env$pasivos_log_audit("liability.created", user = "luis", target_kind = "liability",
                                         target_id = "l1", client_id = "networks")),
  warning = function(cond) { w <<- conditionMessage(cond); invokeRestart("muffleWarning") }),
  error = function(e) e)
ok("T72 a failed write of pasivos_audit no longer stops pasivos_log_audit (it threw, and callers swallowed it)",
   !inherits(res, "error"))
ok("T72 ...the action reaches app_audit, and BEFORE the pasivos_audit write", logged == 1L && identical(orden[1], "app_audit"))
ok("T72 ...and it warns that pasivos_audit was not written", !is.null(w) && grepl("not written", w))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
