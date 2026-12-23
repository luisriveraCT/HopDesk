# =============================================================================
# tests/test_perf21a_estimaciones.R
# PERF21a (2026-12-15, hopdesk_coord/tablas/reportes/PERF21_paso0.md): the
# daily refresh of Pasivos reads the estimates (rates, FX) ONCE, not once per
# ask. Over the real persistence on the in-memory S3 (pasivos_arnes.R) and a
# synthetic client (pasivos_sintetico.R, no real data):
#   1. Same result: pasivos_refresco_calcular() with the hold and without it
#      (the code before PERF21a) gives identical() changes and table, on a day
#      with changes and on a day without.
#   2. The reads, counted: one per ask before (hundreds), one after.
#   3. The whole refresh (both computations, the one inside modificar_tabla()
#      included) reads them once; with another session writing the provisions
#      in the middle (a 412, the rebase retries), nothing is lost and the
#      result is the same as before PERF21a.
#   4. A failed read is never held (A2): the asks read one by one, as before,
#      and the result is the normal one.
#   5. The hold is released at the end, also when the computation fails.
#   6. Two clients: a hold for one never answers for the other.
#   7. A save of the estimates drops the hold.
#   8. Nested holds: the inner release leaves the outer one.
#   9. Mutants: each guard above, undone, is caught.
# Run: Rscript --vanilla tests/test_perf21a_estimaciones.R (repo root)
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
CLAVE <- S3_KEYS$pasivos_estimates
ESTIMACIONES <- local({   # the index and the FX the synthetic client uses
  f <- seq(as.Date("2025-01-01"), as.Date("2029-12-01"), by = "month")
  .normalize(tibble::tibble(metric = c(rep("tiie28", length(f)), rep("fx_usd_mxn", length(f))), fecha = c(f, f),
                            value = c(9 + seq_along(f) / 100, 17 + seq_along(f) / 50), source_method = "manual",
                            is_frozen = FALSE, updated_by = "t", updated_at = as.POSIXct("2026-12-01", tz = "UTC")),
             .schema_pasivos_estimates)
})
.reset_mock(); assign(CLAVE, ESTIMACIONES, envir = .mem)

# Fixed ids (the same sequence on both sides) and the reads of the estimates, counted.
.uuid_n <- 0L
utils::assignInNamespace("UUIDgenerate", function(use.time = NA, n = 1L, output = c("string", "raw", "uid")) {
  .uuid_n <<- .uuid_n + 1L; sprintf("id%07d", .uuid_n)
}, "uuid")
lecturas <- 0L
.s3_read_with_real <- .s3_read_with
.s3_read_with <- function(key, client_id = NULL) {
  if (identical(key, CLAVE)) lecturas <<- lecturas + 1L
  .s3_read_with_real(key, client_id = client_id)
}
calculos <- 0L
.calcular_real <- pasivos_refresco_calcular
pasivos_refresco_calcular <- function(...) { calculos <<- calculos + 1L; .calcular_real(...) }

cli <- suppressWarnings(suppressMessages(ps_cliente(30L, HOY, seed = 7L)))
sin_reloj <- function(d) { d$generated_at <- NULL; d }
sin_hold <- function() !length(ls(.PASIVOS_ESTIMACIONES_FIJAS, all.names = TRUE))
# "Before PERF21a": no hold, so every ask reads (load_pasivos_estimates as it was).
con_codigo_viejo <- function(expr) {
  f <- pasivos_estimaciones_fijar
  assign("pasivos_estimaciones_fijar", function(client_id) function() invisible(NULL), envir = globalenv())
  on.exit(assign("pasivos_estimaciones_fijar", f, envir = globalenv()))
  expr
}
calcular <- function(provs, viejo = FALSE) {
  corre <- function() {
    .uuid_n <<- 0L; lecturas <<- 0L
    r <- suppressWarnings(suppressMessages(pasivos_refresco_calcular(cli$liabs, provs, HOY, PASIVOS_CID, politicas = NULL)))
    r$lecturas <- lecturas; r
  }
  if (viejo) con_codigo_viejo(corre()) else corre()
}
iguales <- function(a, b) identical(a$cambios, b$cambios) && identical(sin_reloj(a$tabla), sin_reloj(b$tabla))

cat("1-2. Same result, and the reads counted\n")
v1 <- calcular(cli$provs, viejo = TRUE); n1 <- calcular(cli$provs)
ok(sprintf("1. day with changes (%d liabilities change): identical() before and after", nrow(n1$cambios)),
   nrow(n1$cambios) > 0L && iguales(v1, n1))
AL_DIA <- n1$tabla
v2 <- calcular(AL_DIA, viejo = TRUE); n2 <- calcular(AL_DIA)
ok("1. day without changes: identical() before and after, and nothing to change", nrow(n2$cambios) == 0L && iguales(v2, n2))
ok(sprintf("2. reads of the estimates per computation: %d before -> %d after", v1$lecturas, n1$lecturas),
   v1$lecturas > 50L && n1$lecturas == 1L && v2$lecturas == v1$lecturas && n2$lecturas == 1L)
ok("5. the hold is released after each computation", sin_hold())

cat("3. The whole refresh, with another session writing the provisions in the middle\n")
AJENA <- local({
  a <- .schema_pasivos_provision()[1, ]
  a$id <- "AJENA-1"; a$liability_id <- NA_character_; a$estado <- "provisional"; a$origin <- "manual"
  a$fecha_calculada <- a$fecha_efectiva <- HOY + 20; a$empresa <- "NG"; a$parte <- "Otra sesión"
  a$moneda_pago <- "MXN"; a$amount_pago <- 123; a
})
refrescar_con_otra <- function(viejo = FALSE) {
  corre <- function() {
    .reset_mock(); assign(CLAVE, ESTIMACIONES, envir = .mem)
    assign("pasivos_liabilities.rds", .normalize(cli$liabs, .schema_pasivos_liability), envir = .mem)
    assign("pasivos_provisions.rds", .normalize(cli$provs, .schema_pasivos_provision), envir = .mem)
    primera <- TRUE
    .mem_antes_de_escribir <<- function(object) if (primera && grepl("pasivos_provisions", object, fixed = TRUE)) {
      primera <<- FALSE
      s3_memoria_escribir_otro(object, dplyr::bind_rows(get(object, envir = .mem), AJENA))
    }
    on.exit(.mem_antes_de_escribir <<- NULL)
    .uuid_n <<- 0L; lecturas <<- 0L; calculos <<- 0L
    r <- suppressWarnings(suppressMessages(pasivos_refrescar_provisiones(PASIVOS_CID, hoy = HOY, forzar = TRUE)))
    list(r = r, final = get("pasivos_provisions.rds", envir = .mem), lecturas = lecturas, calculos = calculos,
         otra = !primera)
  }
  if (viejo) con_codigo_viejo(corre()) else corre()
}
vr <- refrescar_con_otra(viejo = TRUE); nr <- refrescar_con_otra()
ok(sprintf("3. the other session wrote in the middle and the refresh retried (%d computations)", nr$calculos),
   nr$otra && nr$calculos >= 2L && vr$calculos == nr$calculos)   # PERF23: no third computation when fresco is what was read
ok("3. nothing lost: the other session's provision and the refresh's changes are both stored",
   "AJENA-1" %in% nr$final$id && nrow(nr$final) == nrow(AL_DIA) + 1L && isTRUE(nr$r$hecho) && nrow(nr$r$cambios) > 0L)
ok("3. the stored table is identical() to what the code before PERF21a stores",
   identical(sin_reloj(vr$final), sin_reloj(nr$final)) && identical(vr$r$cambios, nr$r$cambios))
ok(sprintf("3. reads of the estimates for the whole refresh: %d before -> %d after", vr$lecturas, nr$lecturas),
   vr$lecturas > 3L * 50L && nr$lecturas == 1L)
ok("5. the hold is released after the refresh", sin_hold())

cat("4. A failed read is never held\n")
fallida <- function() {
  .reset_mock(); assign(CLAVE, ESTIMACIONES, envir = .mem)
  .mem_falla_veces[CLAVE] <<- 3L   # the hold's read fails all its attempts; the asks after it read fine
  r <- calcular(cli$provs)
  .mem_falla_veces[CLAVE] <<- 0L
  r
}
f4 <- fallida()
ok(sprintf("4. after a failed read the asks read one by one (%d reads) and the result is the normal one", f4$lecturas),
   f4$lecturas == v1$lecturas + 1L && iguales(f4, n1) && sin_hold())

cat("5. Released also when the computation fails\n")
local({   # pasivos_ids_politicas() runs outside the per-liability tryCatch(): its error stops the computation
  ids <- pasivos_ids_politicas
  assign("pasivos_ids_politicas", function(...) stop("falla simulada"), envir = globalenv())
  on.exit(assign("pasivos_ids_politicas", ids, envir = globalenv()))
  e <- tryCatch(calcular(cli$provs), error = function(e) e)
  ok("5. the computation failed and the hold is gone", inherits(e, "error") && sin_hold())
})

cat("6. Two clients\n")
dos_clientes <- function() {
  k0 <- .s3_key
  assign(".s3_key", function(key, client_id = NULL) paste0(client_id %||% "acme", "/", key), envir = globalenv())
  on.exit(assign(".s3_key", k0, envir = globalenv()))
  .reset_mock()
  otra <- ESTIMACIONES; otra$value <- otra$value + 100
  assign(paste0("a/", CLAVE), ESTIMACIONES, envir = .mem); assign(paste0("b/", CLAVE), otra, envir = .mem)
  suelta <- pasivos_estimaciones_fijar("a"); on.exit(suelta(), add = TRUE)
  xa <- load_pasivos_estimates("a"); xb <- load_pasivos_estimates("b")
  max(xa$value) < 100 && min(xb$value) > 100
}
ok("6. a hold for client a never answers for client b", isTRUE(tryCatch(dos_clientes(), error = function(e) FALSE)) && sin_hold())

cat("7. A save drops the hold\n")
guardar <- function() {
  .reset_mock(); assign(CLAVE, ESTIMACIONES, envir = .mem)
  suelta <- pasivos_estimaciones_fijar(PASIVOS_CID); on.exit(suelta())
  nueva <- ESTIMACIONES; nueva$value <- nueva$value + 1000
  suppressMessages(save_pasivos_estimates(nueva, client_id = PASIVOS_CID))
  min(load_pasivos_estimates(PASIVOS_CID)$value) > 1000
}
ok("7. after save_pasivos_estimates() the next read sees the saved table", isTRUE(tryCatch(guardar(), error = function(e) FALSE)) && sin_hold())

cat("8. Nested holds\n")
anidadas <- function() {
  .reset_mock(); assign(CLAVE, ESTIMACIONES, envir = .mem); lecturas <<- 0L
  s1 <- pasivos_estimaciones_fijar(PASIVOS_CID); s2 <- pasivos_estimaciones_fijar(PASIVOS_CID)
  s2(); load_pasivos_estimates(PASIVOS_CID); sigue <- !sin_hold() && lecturas == 1L
  s1(); sigue && sin_hold()
}
ok("8. the inner release leaves the outer hold; the outer one releases it", isTRUE(anidadas()))

cat("9. Mutants\n")
fuente <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8"); src <- attr(ex, "srcref"); t <- list()
  for (i in seq_along(ex)) { e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      t[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n") }
  t
}
TXT <- c(fuente("R/pasivos_persistence.R", c("pasivos_estimaciones_fijar", ".pasivos_estimaciones_clave",
                                             "load_pasivos_estimates", "save_pasivos_estimates")),
         fuente("R/pasivos_engine.R", "pasivos_refrescar_provisiones"))
ok("9. the five functions' source is found", length(TXT) == 5L)
mutar <- function(nombre, de, a, chequeo) {
  txt <- TXT[[nombre]]
  if (!grepl(de, txt, fixed = TRUE)) return(NA)
  eval(parse(text = sub(de, a, txt, fixed = TRUE)), globalenv())
  on.exit({ eval(parse(text = txt), globalenv()); rm(list = ls(.PASIVOS_ESTIMACIONES_FIJAS, all.names = TRUE), envir = .PASIVOS_ESTIMACIONES_FIJAS) })
  vivo <- tryCatch(chequeo(), error = function(e) FALSE)
  !isTRUE(vivo)
}
cuenta_ok <- function() { r <- calcular(cli$provs); r$lecturas == 1L && iguales(r, n1) && sin_hold() }
refresco_ok <- function() { r <- refrescar_con_otra(); r$lecturas == 1L && identical(sin_reloj(r$final), sin_reloj(nr$final)) && sin_hold() }
MUTANTES <- list(
  list("load_pasivos_estimates", "if (length(ls(.PASIVOS_ESTIMACIONES_FIJAS, all.names = TRUE))) {", "if (FALSE) {",
       cuenta_ok, "the read ignores the hold"),
  list("pasivos_refrescar_provisiones", "suelta <- pasivos_estimaciones_fijar(client_id)", "suelta <- function() NULL",
       refresco_ok, "the refresh does not hold them (one read per computation)"),
  list("pasivos_estimaciones_fijar", " || attr(s3_fallos_desde(marca), \"n\") > 0L", "",
       function() { r <- fallida(); iguales(r, n1) && sin_hold() }, "a failed read is held"),
  list("pasivos_estimaciones_fijar", "suppressWarnings(rm(list = clave, envir = .PASIVOS_ESTIMACIONES_FIJAS))", "NULL",
       function() { calcular(cli$provs); sin_hold() }, "the hold is never released"),
  list(".pasivos_estimaciones_clave", ".s3_key(S3_KEYS$pasivos_estimates, client_id = client_id)", "S3_KEYS$pasivos_estimates",
       dos_clientes, "the hold is not per client"),
  list("save_pasivos_estimates", ".pasivos_estimaciones_soltar(client_id)", "NULL", guardar, "a save leaves the old hold"),
  list("pasivos_estimaciones_fijar", "if (is.na(clave) || exists(clave, envir = .PASIVOS_ESTIMACIONES_FIJAS, inherits = FALSE)) return(nada)",
       "if (is.na(clave)) return(nada)", anidadas, "a nested hold releases the outer one"))
for (m in MUTANTES) ok(sprintf("9. mutant killed: %s (%s)", m[[5]], m[[1]]), isTRUE(mutar(m[[1]], m[[2]], m[[3]], m[[4]])))
ok("9. after the mutants the true code is back", isTRUE(cuenta_ok()) && isTRUE(refresco_ok()))

s3_memoria_restaurar()
cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
