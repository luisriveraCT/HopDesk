# =============================================================================
# tests/test_perf21d_audit_lote.R
# PERF21d (2026-12-16, hopdesk_coord/tablas/reportes/PERF21a_LISTO.md §4):
# the daily refresh writes its history lines (one per liability brought up to
# date) in ONE append of the Pasivos audit, not one full read + full write per
# line. Over the real persistence on the in-memory S3 (pasivos_arnes.R) and a
# synthetic client (pasivos_sintetico.R, no real data):
#   1. What is written is identical(): the audit table (ids fixed; the clock
#      apart), the Actividad entries (same calls, same order) and the
#      provisions, against the code before (one pasivos_log_audit() per line).
#   2. The reads and writes of the audit, counted: N -> 1 each.
#   3. Another session writes the audit in the middle: its row is kept and
#      all of the refresh's rows are written (a conflict, a fresh read, a
#      retry). The code before lost that row (its append wrote blind).
#   4. A read of the audit that fails writes nothing to it (never from
#      empty), says so, and the Actividad entries and provisions still go.
#   5. No audit file yet: the append starts it with the N rows.
#   6. A row that fails to build is skipped; the others are written.
#   7. Mutants.
# Run: Rscript --vanilla tests/test_perf21d_audit_lote.R (repo root)
# =============================================================================
source("tests/helpers/pasivos_arnes.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R", "R/catalogo_mercado.R", "R/fx_banxico.R")) suppressMessages(source(f))
source("tests/helpers/pasivos_sintetico.R")
iniciales_vigentes <- function(df, tabla, client_id) df   # CM29's translation: not under test here

pass <- 0L; fail <- 0L
ok <- function(label, cond) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat("  PASS ", label, "\n") }
  else { fail <<- fail + 1L; cat("  FAIL ", label, "\n") }
}

HOY <- as.Date("2026-12-15")
KA <- S3_KEYS$pasivos_audit
ESTIMACIONES <- local({
  f <- seq(as.Date("2025-01-01"), as.Date("2029-12-01"), by = "month")
  .normalize(tibble::tibble(metric = c(rep("tiie28", length(f)), rep("fx_usd_mxn", length(f))), fecha = c(f, f),
                            value = c(9 + seq_along(f) / 100, 17 + seq_along(f) / 50), source_method = "manual",
                            is_frozen = FALSE, updated_by = "t", updated_at = as.POSIXct("2026-12-01", tz = "UTC")),
             .schema_pasivos_estimates)
})
.reset_mock(); assign(S3_KEYS$pasivos_estimates, ESTIMACIONES, envir = .mem)
cli <- suppressWarnings(suppressMessages(ps_cliente(30L, HOY, seed = 7L)))

.uuid_n <- 0L
utils::assignInNamespace("UUIDgenerate", function(use.time = NA, n = 1L, output = c("string", "raw", "uid")) {
  .uuid_n <<- .uuid_n + 1L; sprintf("id%07d", .uuid_n)
}, "uuid")
# Counted: reads and writes of the audit, and the Actividad entries.
lecturas <- 0L; escrituras <- 0L; actividad <- list()
.leer_real <- .s3_read_with
.s3_read_with <- function(key, client_id = NULL) { if (identical(key, KA)) lecturas <<- lecturas + 1L; .leer_real(key, client_id) }
.guardar_real <- save_pasivos_audit
save_pasivos_audit <- function(df, client_id = NULL) { escrituras <<- escrituras + 1L; .guardar_real(df, client_id) }
log_action <- function(user, module, action, description, target_id = NULL, metadata = NULL, client_id = NULL, ...) {
  actividad[[length(actividad) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                               target_id = target_id, metadata = metadata, client_id = client_id)
  invisible(TRUE)
}
PREVIA <- local({   # the audit already holds a row
  r <- .schema_pasivos_audit()[1, ]; r$id <- "PREVIA"; r$ts <- as.POSIXct("2026-12-01", tz = "UTC")
  r$user <- "ana"; r$action_type <- "liability.created"; r$target_kind <- "liability"; r$target_id <- "L0"; r
})
fila_ajena <- function() {
  r <- .schema_pasivos_audit()[1, ]; r$id <- "AJENA"; r$ts <- Sys.time(); r$user <- "otra"
  r$action_type <- "liability.edited"; r$target_kind <- "liability"; r$target_id <- "LX"; r
}
# The code before PERF21d: one pasivos_log_audit() per line, each in its own tryCatch.
lote_viejo <- function(registros, client_id) {
  for (r in registros) tryCatch(do.call(pasivos_log_audit, c(r, list(client_id = client_id))),
                                error = function(e) message("[pasivos] refresco: history line failed: ", conditionMessage(e)))
  invisible(NULL)
}
refrescar <- function(viejo = FALSE, otra = FALSE, falla_audit = FALSE, sin_audit = FALSE) {
  .reset_mock(); assign(S3_KEYS$pasivos_estimates, ESTIMACIONES, envir = .mem)
  assign("pasivos_liabilities.rds", .normalize(cli$liabs, .schema_pasivos_liability), envir = .mem)
  assign("pasivos_provisions.rds", .normalize(cli$provs, .schema_pasivos_provision), envir = .mem)
  if (!sin_audit) assign(KA, .normalize(PREVIA, .schema_pasivos_audit), envir = .mem)
  escribio_otra <- FALSE
  if (otra) .mem_antes_de_escribir <<- function(object) if (!escribio_otra && identical(object, KA)) {
    escribio_otra <<- TRUE
    s3_memoria_escribir_otro(object, dplyr::bind_rows(get(object, envir = .mem), fila_ajena()))
  }
  if (falla_audit) .mem_falla <<- c(.mem_falla, KA)
  lote <- pasivos_log_audit_lote
  if (viejo) assign("pasivos_log_audit_lote", lote_viejo, envir = globalenv())
  on.exit({
    assign("pasivos_log_audit_lote", lote, envir = globalenv())
    .mem_antes_de_escribir <<- NULL; .mem_falla <<- setdiff(.mem_falla, KA)
  })
  .uuid_n <<- 0L; lecturas <<- 0L; escrituras <<- 0L; actividad <<- list()
  avisos <- character()
  r <- withCallingHandlers(suppressMessages(pasivos_refrescar_provisiones(PASIVOS_CID, hoy = HOY, forzar = TRUE)),
                           warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (falla_audit) .mem_falla <<- setdiff(.mem_falla, KA)
  list(r = r, audit = get0(KA, envir = .mem, ifnotfound = NULL), provs = get("pasivos_provisions.rds", envir = .mem),
       lecturas = lecturas, escrituras = escrituras, actividad = actividad, avisos = avisos, otra = escribio_otra)
}
sin_reloj <- function(d) { if (is.data.frame(d)) { d$ts <- NULL; d$generated_at <- NULL }; d }
# The write layer adds one "registro / sin_evento" entry per write that carries
# no event (T72) -- one per write of the audit: N before, 1 after. The
# module's entries are compared without them; those are counted apart.
es_capa <- function(x) identical(x$module, "registro") && identical(x$action, "sin_evento")
# The provisions' write event carries the write layer's row diff, whose new
# rows hold their generated_at (the clock): compared without it (the
# provisions themselves are compared above, clock apart).
del_modulo <- function(a) lapply(Filter(Negate(es_capa), a), function(x) { x$metadata$diferencia <- NULL; x })
de_la_capa <- function(a) sum(vapply(a, es_capa, logical(1)))
iguales <- function(a, b) identical(sin_reloj(a$audit), sin_reloj(b$audit)) &&
  identical(del_modulo(a$actividad), del_modulo(b$actividad)) &&
  identical(sin_reloj(a$provs), sin_reloj(b$provs)) && identical(a$r$cambios, b$r$cambios)

cat("1-2. Identical writes, and the reads and writes counted\n")
v <- refrescar(viejo = TRUE); n <- refrescar()
N <- nrow(n$r$cambios)
ok(sprintf("1. the refresh changed %d liabilities and wrote one history line each", N),
   N > 5L && nrow(n$audit) == N + 1L && length(n$actividad) >= N)
ok("1. audit table, Actividad entries and provisions identical() to the code before", iguales(v, n))
ok(sprintf("2. reads of the audit: %d before -> %d after", v$lecturas, n$lecturas), v$lecturas == N && n$lecturas == 1L)
ok(sprintf("2. writes of the audit: %d before -> %d after", v$escrituras, n$escrituras), v$escrituras == N && n$escrituras == 1L)
ok(sprintf("2. the write layer's no-event entries follow the writes: %d before -> %d after", de_la_capa(v$actividad), de_la_capa(n$actividad)),
   de_la_capa(v$actividad) == N && de_la_capa(n$actividad) == 1L)

cat("3. Another session writes the audit in the middle\n")
vo <- refrescar(viejo = TRUE, otra = TRUE); no <- refrescar(otra = TRUE)
ok("3. the other session wrote in the middle (both runs)", vo$otra && no$otra)
ok("3. its row is kept and all the refresh's rows are written",
   "AJENA" %in% no$audit$id && "PREVIA" %in% no$audit$id && all(n$audit$id %in% no$audit$id) && nrow(no$audit) == N + 2L)
cat(sprintf("       (the code before: other session's row %s)\n", if ("AJENA" %in% vo$audit$id) "kept" else "LOST -- its append wrote blind"))
ok("3. the rest identical to the run without the other session", identical(del_modulo(no$actividad), del_modulo(n$actividad)) &&
   identical(sin_reloj(no$provs), sin_reloj(n$provs)))

cat("4. A failed read of the audit\n")
f4 <- refrescar(falla_audit = TRUE)
ok("4. nothing written to the audit (still the 1 row it had), and it says so",
   identical(f4$audit$id, "PREVIA") && f4$escrituras == 0L && any(grepl("pasivos_audit not written", f4$avisos, fixed = TRUE)))
ok("4. the Actividad entries and the provisions still go", identical(del_modulo(f4$actividad), del_modulo(n$actividad)) &&
   identical(sin_reloj(f4$provs), sin_reloj(n$provs)))

cat("5. No audit file yet\n")
f5 <- refrescar(sin_audit = TRUE)
ok("5. the append starts the audit with the N rows", is.data.frame(f5$audit) && nrow(f5$audit) == N && f5$escrituras == 1L)

cat("6. A row that fails to build\n")
local({
  fila <- pasivos_log_audit; malo <- n$r$cambios$liability_id[2]
  assign("pasivos_log_audit", function(...) { a <- list(...); if (identical(a$target_id, malo)) stop("falla simulada"); fila(...) },
         envir = globalenv())
  on.exit(assign("pasivos_log_audit", fila, envir = globalenv()))
  f6 <- refrescar()
  ok("6. the others are written (N - 1 new rows)", nrow(f6$audit) == N && !(malo %in% f6$audit$target_id))
})

cat("7. Mutants\n")
fuente <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref"); t <- list()
  for (i in seq_along(ex)) { e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      t[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n") }
  t
}
# T186: the append (read, retry, write) moved to .pasivos_audit_agregar() and
# .pasivos_audit_leer_para_agregar(), shared by one row and the batch.
TXT <- c(fuente("R/pasivos_audit.R", c("pasivos_log_audit_lote", "pasivos_log_audit", ".pasivos_audit_agregar",
                                       ".pasivos_audit_leer_para_agregar")),
         fuente("R/pasivos_engine.R", "pasivos_refrescar_provisiones"))
ok("7. the five functions' source is found", length(TXT) == 5L)
mutar <- function(nombre, de, a, chequeo) {
  txt <- TXT[[nombre]]
  if (!grepl(de, txt, fixed = TRUE)) return(NA)
  eval(parse(text = sub(de, a, txt, fixed = TRUE)), globalenv())
  on.exit(eval(parse(text = txt), globalenv()))
  vivo <- tryCatch(chequeo(), error = function(e) FALSE)
  !isTRUE(vivo)
}
cuenta_ok  <- function() { x <- refrescar(); x$lecturas == 1L && x$escrituras == 1L && iguales(x, n) }
otra_ok    <- function() { x <- refrescar(otra = TRUE); "AJENA" %in% x$audit$id && nrow(x$audit) == N + 2L }
falla_ok   <- function() { x <- refrescar(falla_audit = TRUE); identical(x$audit$id, "PREVIA") }
actividad_ok <- function() { x <- refrescar(); length(del_modulo(x$actividad)) == length(del_modulo(n$actividad)) }
MUTANTES <- list(
  list("pasivos_refrescar_provisiones", "tryCatch(pasivos_log_audit_lote(registros, client_id = client_id),",
       "tryCatch(for (r in registros) do.call(pasivos_log_audit, c(r, list(client_id = client_id))),",
       cuenta_ok, "the refresh appends line by line again"),
  list(".pasivos_audit_agregar", ".s3_con_reintento(function() {", "(function(f) f())(function() {",
       otra_ok, "no retry on a conflict"),
  list(".pasivos_audit_leer_para_agregar", "leer_tabla_para_escribir(S3_KEYS$pasivos_audit, client_id, .schema_pasivos_audit)",
       "load_pasivos_audit(client_id)", function() otra_ok() && falla_ok(), "the read is not strict (no version, no stop)"),
  list(".pasivos_audit_agregar", "dplyr::bind_rows(existing, nuevas)", "dplyr::bind_rows(existing, nuevas[1, ])",
       cuenta_ok, "only the first row is appended"),
  list("pasivos_log_audit", "if (identical(agregar, FALSE)) return(new_row)", "if (identical(agregar, FALSE)) return(new_row[0, ])",
       cuenta_ok, "the batch's rows come back empty"),
  list("pasivos_log_audit", "    log_action(", "    list(", actividad_ok, "the rows skip the Actividad log"))
for (m in MUTANTES) ok(sprintf("7. mutant killed: %s (%s)", m[[5]], m[[1]]), isTRUE(mutar(m[[1]], m[[2]], m[[3]], m[[4]])))
ok("7. after the mutants the true code is back", isTRUE(cuenta_ok()) && isTRUE(otra_ok()))

s3_memoria_restaurar()
cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
