# =============================================================================
# tests/test_t186_pasivos_audit_carrera.R
# T186 (2026-12-16, found by Velocidad in the PERF21d): pasivos_log_audit()
# appended its row to pasivos_audit.rds with a read that never notes the
# version (load_pasivos_audit -> .s3_read_with) and a write without If-Match:
# when another session wrote the audit in between, its row was lost, and
# nobody heard of it. Now one row and many (pasivos_log_audit_lote) go through
# .pasivos_audit_agregar(): the writers' strict read inside .s3_con_reintento,
# the write with If-Match, a fresh read and a retry on a conflict. A row that
# is still not written (a failed read, three conflicts in a row) leaves one
# line per row in the server's log -- [PASIVOS_AUDIT_NO_ESCRITA] with client,
# module, action and time, never an amount -- and never stops the caller.
# Over the real persistence on the in-memory S3 (pasivos_arnes.R); the one
# real pasivos_log_audit() of a single row, as its 27 callers call it.
#   1. A normal append.
#   2. Another session writes the audit in the middle: both rows kept
#      (the code before lost the other session's row).
#   3. No audit file yet: the append starts it.
#   4. A failed read: nothing written, the server-log line, Actividad kept.
#   5. Another session writes it three times in a row: gives up, says so
#      (motivo=conflicto), the other session's rows kept, the caller goes on.
#   6. The batch: one server-log line per row that was not written.
# Run: Rscript --vanilla tests/test_t186_pasivos_audit_carrera.R (repo root)
# =============================================================================
source("tests/helpers/pasivos_arnes.R")

pass <- 0L; fail <- 0L
ok <- function(label, cond, detalle = NULL) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat("  PASS ", label, "\n") }
  else {
    fail <<- fail + 1L; cat("  FAIL ", label, "\n")
    if (length(detalle)) cat("        ", paste(utils::head(detalle, 4), collapse = "\n         "), "\n")
  }
}

KA <- S3_KEYS$pasivos_audit
actividad <- list()
log_action <- function(user, module, action, description, ...) {
  actividad[[length(actividad) + 1L]] <<- list(module = module, action = action)
  invisible(TRUE)
}
fila <- function(id, user = "ana", target = "L0") {
  r <- .schema_pasivos_audit()[1, ]; r$id <- id; r$ts <- as.POSIXct("2026-12-01", tz = "UTC"); r$user <- user
  r$action_type <- "liability.created"; r$target_kind <- "liability"; r$target_id <- target; r
}
# One real call, as a caller makes it: the row's id, the audit after, the
# warnings, the server-log lines (stderr) and the Actividad entries.
llamar <- function(f) {
  actividad <<- list(); avisos <- character(); id <- NULL
  err <- capture.output(type = "message",
    id <- withCallingHandlers(suppressMessages(f()),
                              warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") }))
  list(id = id, audit = get0(KA, envir = .mem, ifnotfound = NULL), avisos = avisos,
       lineas = grep("^\\[PASIVOS_AUDIT_NO_ESCRITA\\]", err, value = TRUE), actividad = actividad)
}
una_fila <- function() pasivos_log_audit("liability.edited", user = "ana", empresa = "NLM", target_kind = "liability",
                                         target_id = "L-7", before = list(monto = 1234567), after = list(monto = 7654321),
                                         client_id = PASIVOS_CID)
preparar <- function(con_previa = TRUE) {
  .reset_mock(); .mem_antes_de_escribir <<- NULL; .mem_falla <<- character()
  if (con_previa) assign(KA, .normalize(fila("PREVIA"), .schema_pasivos_audit), envir = .mem)
}
# Another session appends its own row right before each of our writes, up to `veces` times.
otra_sesion <- function(veces) {
  n <- 0L
  .mem_antes_de_escribir <<- function(object) if (identical(object, KA) && n < veces) {
    n <<- n + 1L
    s3_memoria_escribir_otro(object, dplyr::bind_rows(get(object, envir = .mem), fila(sprintf("AJENA%d", n), user = "otra")))
  }
}
# The module's Actividad entries (the write layer adds its own "registro /
# sin_evento" entry per write that carries no event, T72: not counted here).
de_pasivos <- function(a) sum(vapply(a, function(x) identical(x$module, "pasivos"), logical(1)))
es_linea <- function(l, accion, motivo) grepl(sprintf(
  "^\\[PASIVOS_AUDIT_NO_ESCRITA\\] cliente=acme modulo=pasivos accion=%s objetivo=liability:\\S+ fila=\\S+ hora=\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ motivo=%s$",
  gsub(".", "\\.", accion, fixed = TRUE), motivo), l)

cat("1. A normal append\n")
preparar(); r <- llamar(una_fila)
ok("1. the audit gains the row: PREVIA and the new one", identical(r$audit$id, c("PREVIA", r$id)))
ok("1. one Actividad entry, no warning, no server-log line",
   de_pasivos(r$actividad) == 1L && !length(r$avisos) && !length(r$lineas))

cat("2. Another session writes the audit in the middle\n")
preparar(); otra_sesion(1L); r <- llamar(una_fila)
ok("2. the other session's row is kept, and ours is written", setequal(r$audit$id, c("PREVIA", "AJENA1", r$id)),
   sprintf("audit: %s", paste(r$audit$id, collapse = ", ")))
ok("2. one Actividad entry (the retry does not repeat it), no warning, no line",
   de_pasivos(r$actividad) == 1L && !length(r$avisos) && !length(r$lineas))

cat("3. No audit file yet\n")
preparar(con_previa = FALSE); r <- llamar(una_fila)
ok("3. the append starts the audit with the row", identical(r$audit$id, r$id))

cat("4. A failed read of the audit\n")
preparar(); .mem_falla <- KA; r <- llamar(una_fila); .mem_falla <- character()
ok("4. nothing written: the audit still holds only PREVIA", identical(r$audit$id, "PREVIA"))
ok("4. one server-log line for the row: client, module, action, target, row, time, motivo=falla_s3",
   length(r$lineas) == 1L && es_linea(r$lineas, "liability.edited", "falla_s3") && grepl(r$id, r$lineas, fixed = TRUE),
   r$lineas)
ok("4. the line holds no amount (before/after: 1234567, 7654321)", !any(grepl("1234567|7654321", r$lineas)))
ok("4. it warns, and the Actividad entry was written", any(grepl("pasivos_audit not written", r$avisos, fixed = TRUE)) &&
     de_pasivos(r$actividad) == 1L)

cat("5. Another session writes it three times in a row\n")
preparar(); otra_sesion(3L)
r <- llamar(una_fila)
ok("5. the caller goes on: pasivos_log_audit returns its row's id", is.character(r$id) && nzchar(r$id))
ok("5. the other session's rows are all kept; ours is not in the audit",
   setequal(r$audit$id, c("PREVIA", "AJENA1", "AJENA2", "AJENA3")), sprintf("audit: %s", paste(r$audit$id, collapse = ", ")))
ok("5. one server-log line for the row, motivo=conflicto", length(r$lineas) == 1L && es_linea(r$lineas, "liability.edited", "conflicto"),
   r$lineas)
ok("5. it warns", any(grepl("pasivos_audit not written", r$avisos, fixed = TRUE)))

cat("6. The batch\n")
registros <- lapply(1:2, function(i) list(action_type = "provision.generated", user = "sistema:pasivos_refresco",
                                          target_kind = "liability", target_id = sprintf("L-%d", i),
                                          after = list(nuevas = 3L)))
preparar(); otra_sesion(1L); r <- llamar(function() pasivos_log_audit_lote(registros, client_id = PASIVOS_CID))
ok("6. the batch keeps the other session's row and writes both of its rows",
   setequal(r$audit$id, c("PREVIA", "AJENA1", r$id)) && length(r$id) == 2L)
preparar(); .mem_falla <- KA; r <- llamar(function() pasivos_log_audit_lote(registros, client_id = PASIVOS_CID)); .mem_falla <- character()
ok("6. a failed read: one server-log line per row of the batch", length(r$lineas) == 2L &&
     all(es_linea(r$lineas, "provision.generated", "falla_s3")) &&
     all(vapply(r$id, function(i) any(grepl(i, r$lineas, fixed = TRUE)), logical(1))), r$lineas)

.mem_antes_de_escribir <- NULL
cat(sprintf("\n=== results: %d passed, %d failed ===\n", pass, fail))
if (fail > 0L) quit(status = 1L)
