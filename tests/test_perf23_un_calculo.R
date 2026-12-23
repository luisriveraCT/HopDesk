# =============================================================================
# tests/test_perf23_un_calculo.R
# PERF23 (2026-12-16, hopdesk_coord/tablas/reportes/PERF23_paso0.md): on a
# day the daily refresh writes, modificar_tabla() re-reads the provisions and
# its cambio(fresco) used to compute everything again. When fresco is
# identical() to what the refresh read, the first computation is reused.
# Over the real persistence on the in-memory S3 (pasivos_arnes.R) and a
# synthetic client (pasivos_sintetico.R, no real data):
#   1. Same result and same writes: the refresh's result, the provisions
#      stored, the audit rows and the Actividad entries are identical() to
#      the code before (cambio always computing again).
#   2. Computations counted: 2 -> 1 when nobody wrote in between.
#   3. Another session writes the provisions in the middle (a 412, a retry):
#      its row is kept, the result is the code before's; 3 -> 2 computations.
#   4. Another session writes between the refresh's read and modificar_tabla's
#      (no 412: fresco differs): computes again, its row is kept.
#   5. A day with nothing to change: one computation, nothing written.
#   6. Mutants.
# Ids: every computation of one refresh starts the fixed ids from the same
# number, so the code before (whose written rows come from its second
# computation) and this one write the same ids -- with real uuids both are
# random and only the clock and ids of new rows would differ.
# Run: Rscript --vanilla tests/test_perf23_un_calculo.R (repo root)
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
KP <- "pasivos_provisions.rds"; KA <- S3_KEYS$pasivos_audit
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
# Computations counted; each one starts the fixed ids from the same number.
calculos <- 0L; uuid_inicio <- 0L
.calcular_real <- pasivos_refresco_calcular
pasivos_refresco_calcular <- function(...) { calculos <<- calculos + 1L; .uuid_n <<- uuid_inicio; .calcular_real(...) }
actividad <- list()
log_action <- function(user, module, action, description, target_id = NULL, metadata = NULL, client_id = NULL, ...) {
  if (!identical(module, "registro")) {   # the write layer's no-event entries: not this change's
    if (!is.null(metadata$diferencia)) metadata$diferencia <- NULL   # carries generated_at (the clock)
    actividad[[length(actividad) + 1L]] <<- list(module = module, action = action, description = description,
                                                 target_id = target_id, metadata = metadata)
  }
  invisible(TRUE)
}
AJENA <- local({
  a <- .schema_pasivos_provision()[1, ]
  a$id <- "AJENA-1"; a$liability_id <- NA_character_; a$estado <- "provisional"; a$origin <- "manual"
  a$fecha_calculada <- a$fecha_efectiva <- HOY + 20; a$empresa <- "NG"; a$parte <- "Otra sesión"
  a$moneda_pago <- "MXN"; a$amount_pago <- 123; a
})
ajena_en <- function(object) s3_memoria_escribir_otro(object, dplyr::bind_rows(get(object, envir = .mem), AJENA))
# Another session EDITS a row the refresh never touches (a converted provision): same row count.
EDITADA <- cli$provs$id[which(cli$provs$estado %in% "converted")[1]]
edita_en <- function(object) { d <- get(object, envir = .mem); d$notas[d$id == EDITADA] <- "editada por otra sesión"
  s3_memoria_escribir_otro(object, d) }

# The code before PERF23: the same function with cambio() always computing again.
fuente <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref"); t <- list()
  for (i in seq_along(ex)) { e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      t[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n") }
  t
}
TXT <- fuente("R/pasivos_engine.R", "pasivos_refrescar_provisiones")
ATAJO <- "r <- if (identical(fresco, provs)) previo else pasivos_refresco_calcular(liabs, fresco, hoy, client_id, politicas)"
ok("the shortcut is in pasivos_refrescar_provisiones()", grepl(ATAJO, TXT[[1]], fixed = TRUE))
con_texto <- function(txt, expr) {
  eval(parse(text = txt), globalenv())
  on.exit(eval(parse(text = TXT[[1]]), globalenv()))
  expr
}
viejo <- function(expr) con_texto(sub(ATAJO, "r <- pasivos_refresco_calcular(liabs, fresco, hoy, client_id, politicas)",
                                      TXT[[1]], fixed = TRUE), expr)

refrescar <- function(provs = cli$provs, otra_al_escribir = FALSE, otra_al_leer = FALSE, edita_al_leer = FALSE) {
  .reset_mock(); assign(S3_KEYS$pasivos_estimates, ESTIMACIONES, envir = .mem)
  assign("pasivos_liabilities.rds", .normalize(cli$liabs, .schema_pasivos_liability), envir = .mem)
  assign(KP, .normalize(provs, .schema_pasivos_provision), envir = .mem)
  hecho <- FALSE
  if (otra_al_escribir) .mem_antes_de_escribir <<- function(object) if (!hecho && identical(object, KP)) { hecho <<- TRUE; ajena_en(object) }
  ltpe <- leer_tabla_para_escribir; lecturas_p <- 0L
  if (otra_al_leer || edita_al_leer) assign("leer_tabla_para_escribir", function(key, client_id, schema) {
    if (identical(key, KP)) { lecturas_p <<- lecturas_p + 1L
      if (lecturas_p == 2L && !hecho) { hecho <<- TRUE; if (edita_al_leer) edita_en(KP) else ajena_en(KP) } }   # between the refresh's read and modificar_tabla's
    ltpe(key, client_id, schema)
  }, envir = globalenv())
  on.exit({ .mem_antes_de_escribir <<- NULL; assign("leer_tabla_para_escribir", ltpe, envir = globalenv()) })
  calculos <<- 0L; uuid_inicio <<- 0L; .uuid_n <<- 0L; actividad <<- list()
  r <- suppressWarnings(suppressMessages(pasivos_refrescar_provisiones(PASIVOS_CID, hoy = HOY, forzar = TRUE)))
  list(r = r, provs = get(KP, envir = .mem), audit = get0(KA, envir = .mem, ifnotfound = NULL),
       actividad = actividad, calculos = calculos, otra = hecho)
}
sin_reloj <- function(d) { if (is.data.frame(d)) { d$generated_at <- NULL; d$ts <- NULL }; d }
sin_reloj_r <- function(r) { r$tabla <- sin_reloj(r$tabla); r }
iguales <- function(a, b) identical(sin_reloj_r(a$r), sin_reloj_r(b$r)) && identical(sin_reloj(a$provs), sin_reloj(b$provs)) &&
  identical(sin_reloj(a$audit), sin_reloj(b$audit)) && identical(a$actividad, b$actividad)

cat("1-2. Same result and writes; computations counted\n")
v <- viejo(refrescar()); n <- refrescar()
ok(sprintf("1. the refresh wrote (%d liabilities changed)", nrow(n$r$cambios)), isTRUE(n$r$hecho) && nrow(n$r$cambios) > 0L)
ok("1. result, provisions stored, audit rows and Actividad entries identical() to the code before", iguales(v, n))
ok(sprintf("2. computations: %d before -> %d after", v$calculos, n$calculos), v$calculos == 2L && n$calculos == 1L)

cat("3. Another session writes the provisions in the middle (412, retry)\n")
v3 <- viejo(refrescar(otra_al_escribir = TRUE)); n3 <- refrescar(otra_al_escribir = TRUE)
ok("3. the other session wrote in the middle", v3$otra && n3$otra)
ok("3. its row is kept and the refresh's changes are stored", "AJENA-1" %in% n3$provs$id && nrow(n3$provs) == nrow(n$provs) + 1L)
ok("3. identical() to the code before", iguales(v3, n3))
ok(sprintf("3. computations: %d before -> %d after", v3$calculos, n3$calculos), v3$calculos == 3L && n3$calculos == 2L)

cat("4. Another session writes between the two reads (fresco differs, no 412)\n")
v4 <- viejo(refrescar(otra_al_leer = TRUE)); n4 <- refrescar(otra_al_leer = TRUE)
ok("4. it computes again on what S3 holds now, and the other session's row is kept",
   n4$otra && n4$calculos == 2L && "AJENA-1" %in% n4$provs$id && nrow(n4$provs) == nrow(n$provs) + 1L)
ok("4. identical() to the code before", iguales(v4, n4))

v4b <- viejo(refrescar(edita_al_leer = TRUE)); n4b <- refrescar(edita_al_leer = TRUE)
ok("4. an EDIT by another session (same row count) is kept: computes again", !is.na(EDITADA) && n4b$otra && n4b$calculos == 2L &&
   identical(n4b$provs$notas[n4b$provs$id == EDITADA], "editada por otra sesión") && iguales(v4b, n4b))

cat("5. A day with nothing to change\n")
n5 <- refrescar(provs = n$provs)
ok("5. one computation, nothing to write", n5$calculos == 1L && nrow(n5$r$cambios) == 0L && is.null(n5$r$tabla))

cat("6. Mutants\n")
mutar <- function(de, a, chequeo) {
  if (!grepl(de, TXT[[1]], fixed = TRUE)) return(NA)
  vivo <- tryCatch(con_texto(sub(de, a, TXT[[1]], fixed = TRUE), chequeo()), error = function(e) FALSE)
  !isTRUE(vivo)
}
MUTANTES <- list(
  list("identical(fresco, provs)", "TRUE", function() { x <- refrescar(otra_al_leer = TRUE); "AJENA-1" %in% x$provs$id },
       "always the first computation (another session's row overwritten)"),
  list("identical(fresco, provs)", "FALSE", function() refrescar()$calculos == 1L, "never the shortcut (2 computations)"),
  list("identical(fresco, provs)", "identical(nrow(fresco), nrow(provs))",
       function() { x <- refrescar(edita_al_leer = TRUE); identical(x$provs$notas[x$provs$id == EDITADA], "editada por otra sesión") },
       "compares row counts only"))
for (m in MUTANTES) ok(sprintf("6. mutant killed: %s", m[[4]]), isTRUE(mutar(m[[1]], m[[2]], m[[3]])))
ok("6. after the mutants the true code is back", iguales(refrescar(), n))

s3_memoria_restaurar()
cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
