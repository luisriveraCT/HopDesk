# =============================================================================
# tests/test_forecasting_sofr_nyfed.R
# SOFR from the New York Fed first in the catalogs that already exist
# (.fcs_sofr_nyfed_tabla(), R/forecasting_metric_registry.R, used by
# scripts/forecasting_sofr_nyfed.R). In-memory S3.
#   1  the pure change: only a sofr row still as the old seed left it moves;
#      fetch_params and every other row stay; edited, already moved and
#      missing rows are not touched
#   2  through modificar_forecasting_metrics(): one write, then none
#
# Run from project root:  Rscript tests/test_forecasting_sofr_nyfed.R
# =============================================================================
cat("=== test_forecasting_sofr_nyfed ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")
for (f in c("R/forecasting_schemas.R", "R/forecasting_persistence.R", "R/catalogo_mercado.R",
            "R/forecasting_metric_registry.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
q <- function(expr) suppressWarnings(suppressMessages(expr))
CID <- "cli-sofr"

semilla <- .seed_forecasting_metrics()
fila <- function(m, id) which(m$metric_id == id)
fb_de <- function(m, id) as.character(unlist(m$fallback_source_ids[[fila(m, id)]], use.names = FALSE))
# The catalog as the seed before the change left it: sofr on fred, nyfed fallback.
vieja <- function() {
  m <- semilla; i <- fila(m, "sofr")
  m$primary_source_id[i] <- "fred"; m$fallback_source_ids[i] <- list(list("nyfed"))
  m
}

cat("== 1. El cambio ==\n")
ok("1.0 la semilla nombra a la Fed de NY primero y a FRED de respaldo",
   identical(semilla$primary_source_id[fila(semilla, "sofr")], "nyfed") && identical(fb_de(semilla, "sofr"), "fred"))
m0 <- vieja(); r <- .fcs_sofr_nyfed_tabla(m0, semilla)
ok("1.1 la fila de la semilla vieja se mueve", identical(r$estado, "movida") &&
   identical(r$m$primary_source_id[fila(r$m, "sofr")], "nyfed") && identical(fb_de(r$m, "sofr"), "fred"))
ok("1.2 fetch_params de sofr queda igual",
   identical(r$m$fetch_params[[fila(r$m, "sofr")]], m0$fetch_params[[fila(m0, "sofr")]]))
otras <- setdiff(seq_len(nrow(m0)), fila(m0, "sofr"))
ok("1.3 las demás filas quedan igual", identical(r$m[otras, ], m0[otras, ]))
r2 <- .fcs_sofr_nyfed_tabla(r$m, semilla)
ok("1.4 otra vez: ya_nyfed y la tabla idéntica", identical(r2$estado, "ya_nyfed") && identical(r2$m, r$m))
m3 <- vieja(); m3$fallback_source_ids[fila(m3, "sofr")] <- list(list())
r3 <- .fcs_sofr_nyfed_tabla(m3, semilla)
ok("1.5 sin respaldo con las llaves de las dos fuentes (editada): no se toca",
   identical(r3$estado, "editada") && identical(r3$m, m3))
# The first seed: fred, no fallback, fetch_params exactly list(serie = "SOFR").
mp <- vieja(); ip <- fila(mp, "sofr")
mp$fallback_source_ids[ip] <- list(list()); mp$fetch_params[ip] <- list(list(serie = "SOFR"))
rp <- .fcs_sofr_nyfed_tabla(mp, semilla)
ok("1.9 la fila de la primera semilla se mueve y toma los fetch_params de la semilla",
   identical(rp$estado, "movida") && identical(rp$m$primary_source_id[ip], "nyfed") && identical(fb_de(rp$m, "sofr"), "fred") &&
   identical(rp$m$fetch_params[[ip]], semilla$fetch_params[[fila(semilla, "sofr")]]) &&
   identical(rp$m[otras, ], mp[otras, ]))
mq <- mp; mq$fetch_params[ip] <- list(list(serie = "SOFR30DAYAVG"))
ok("1.10 primera semilla con otra serie (editada): no se toca",
   identical(.fcs_sofr_nyfed_tabla(mq, semilla)$estado, "editada"))
m4 <- vieja(); m4$primary_source_id[fila(m4, "sofr")] <- "banxico"
r4 <- .fcs_sofr_nyfed_tabla(m4, semilla)
ok("1.6 otra fuente principal (editada): no se toca", identical(r4$estado, "editada") && identical(r4$m, m4))
m5 <- vieja(); m5$fallback_source_ids[fila(m5, "sofr")] <- list(list("nyfed", "banxico"))
ok("1.7 respaldo con más fuentes (editada): no se toca", identical(.fcs_sofr_nyfed_tabla(m5, semilla)$estado, "editada"))
m6 <- vieja()[vieja()$metric_id != "sofr", ]
r6 <- .fcs_sofr_nyfed_tabla(m6, semilla)
ok("1.8 sin sofr: sin_sofr y la tabla idéntica", identical(r6$estado, "sin_sofr") && identical(r6$m, m6))

cat("\n== 2. Por modificar_forecasting_metrics() ==\n")
q(save_forecasting_metrics(vieja(), client_id = CID))
n0 <- .mem_escrituras
cambio <- function(m) .fcs_sofr_nyfed_tabla(m, semilla)$m
q(modificar_forecasting_metrics(CID, cambio))
m <- q(load_forecasting_metrics(client_id = CID))
ok("2.1 una escritura y sofr en nyfed/fred", .mem_escrituras == n0 + 1L &&
   identical(m$primary_source_id[fila(m, "sofr")], "nyfed") && identical(fb_de(m, "sofr"), "fred"))
n1 <- .mem_escrituras
q(modificar_forecasting_metrics(CID, cambio))
ok("2.2 otra vez: nada escrito", .mem_escrituras == n1)

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
