# PRIME en Pasivos (tablas/tareas/PRIME_paso0.md): la tasa PRIME de un pasivo
# variable_prime se quedaba en la del día de captura, porque el arranque y
# Refrescar copiaban a pasivos_estimates solo sofr y tiie28.
#   1. el lector del caché (arranque, T144) trae prime con su día
#   2. guardia: cada tasa variable que el asistente acepta tiene su métrica
#      en el lector del caché y en los jobs de .refresh_variable_rates()
#   3. motor: con la fila automática, los periodos de hoy en adelante toman
#      la PRIME vigente y los pasados no cambian
#   4. documenta lo que ya pasaba: capturar otro pasivo PRIME del mismo
#      cliente mueve las cifras de los PRIME viejos desde ese día
# Contra-prueba: en d518d675 fallan 1.1, 2.1 y 2.2.
# Run from the repo root: Rscript tests/test_prime_pasivos.R
cat("=== test_prime_pasivos ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages({ library(dplyr); library(tibble); library(lubridate); library(shiny); library(uuid) })
`%||%` <- function(a, b) if (!is.null(a) && !all(is.na(a))) a else b
source("R/monedas.R"); source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R", "R/pasivos_capabilities.R",
            "R/pasivos_audit.R", "R/forecasting_resolve.R", "R/policy_engine.R", "R/pasivos_engine.R", "R/pasivos_deuda.R",
            "R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R", "R/pasivos_wizard_steps.R", "R/i18n.R",
            "R/pasivos_rates.R"))
  suppressMessages(source(f))
has_capability <- function(...) TRUE

# ── 1. El lector del caché (arranque) ────────────────────────────────────────
cache <- data.frame(fecha = as.Date(c("2026-12-10", "2026-12-14", "2026-12-16", "2026-12-15")),
                    metric_id = c("prime", "prime", "sofr", "tiie28"), valor = c(7.25, 7.25, 3.65, 7.10))
v <- tasas_variables_desde_cache(cache)
ok("1.1 el caché trae prime con su valor y su día (no solo sofr y tiie28)",
   "prime" %in% names(v) && identical(v$prime, list(today = 7.25, date_today = as.Date("2026-12-14"))))
ok("1.2 sin prime en el caché: NA, no se escribe nada para ella",
   is.na(tasas_variables_desde_cache(cache[cache$metric_id != "prime", ])[["prime"]]$today %||% NA))

# ── 2. Guardia: cada tasa variable del asistente se refresca ─────────────────
# Las métricas salen de los tipos que el asistente acepta, así que un tipo
# nuevo (variable_x) sin refresco también falla aquí.
tipos <- eval(parse(text = regmatches(paste(deparse(body(pasivos_wizard_validate_terminos)), collapse = "\n"),
                                      regexpr("c\\(\"fija\"[^)]*\\)", paste(deparse(body(pasivos_wizard_validate_terminos)), collapse = "\n")))))
metricas <- vapply(tipos[startsWith(tipos, "variable_")], pasivos_metrica_tasa, character(1))
ok(sprintf("2.0 el asistente acepta las tasas variables %s", paste(metricas, collapse = ", ")),
   length(metricas) >= 3L && all(c("sofr", "tiie28", "prime") %in% metricas))
ok("2.1 el lector del caché trae, por omisión, todas esas métricas",
   all(metricas %in% eval(formals(tasas_variables_desde_cache)$metricas)))
src <- gsub("\r", "", paste(readLines("app.R", encoding = "UTF-8"), collapse = "\n"))
ini <- regexpr(".refresh_variable_rates <- function(desde_cache = FALSE) {", src, fixed = TRUE)
fin <- regexpr("cid <- tryCatch(effective_client_id()", substring(src, ini), fixed = TRUE)
jobs <- substring(src, ini, ini + fin)
ok("2.2 Refrescar pide a su fuente cada una de esas métricas (jobs de .refresh_variable_rates)",
   ini > 0 && fin > 0 && all(vapply(metricas, function(m)
     grepl(sprintf("fn = .fetch_%s, *metric = \"%s\"", m, m), jobs), logical(1))))

# ── 3 y 4. El motor ──────────────────────────────────────────────────────────
HOY <- as.Date("2026-12-17")
hoy_cliente <- function(...) HOY
EST <- NULL
load_pasivos_estimates <- function(...) EST
fila <- function(fecha, valor, metodo) tibble(metric = "prime", fecha = as.Date(fecha), value = valor,
  source_method = metodo, is_frozen = FALSE, updated_by = "x", updated_at = Sys.time())
credito <- function(inicio, tasa) {
  l <- pasivos_wizard_draft_to_liability(list(categoria = "financiero", flavor = "credito_simple", empresa = "NG",
    parte = "Banco US", moneda_pago = "USD", tasa_tipo = "variable_prime", tasa_spread = 200, plazo_meses = 36L,
    dia_pago = 15L, frecuencia_pago = "mensual", periodo_gracia = 0L, metodo_amortizacion = "francesa",
    principal_original = 1e6, nombre = "PRIME", fecha_inicio = as.Date(inicio), tasa_actual = tasa),
    mode = "create", user = "x")
  l$id <- "L1"; l
}
calendario <- function(l) suppressWarnings(pasivos_generate_schedule(l, today = HOY, client_id = "prueba"))
viejo   <- credito("2025-06-15", 7.50)                         # capturado a 7.50; hoy PRIME = 7.25
captura <- fila("2025-06-15", 7.50, "wizard_save")

EST <- captura;                                                  antes <- calendario(viejo)
EST <- bind_rows(captura, fila("2026-12-10", 7.25, "auto_refresh")); despues <- calendario(viejo)
pasado <- antes$fecha < as.Date("2026-12-10")
ok("3.1 con la fila automática, los periodos desde su día toman la PRIME vigente (menos interés que a 7.50)",
   sum(despues$interes[!pasado]) < sum(antes$interes[!pasado]) - 1)
ok("3.2 los periodos anteriores no cambian (corrige de hoy en adelante, no el pasado)",
   isTRUE(all.equal(antes$interes[pasado], despues$interes[pasado])))
ok("3.3 la tasa vigente hoy es la PRIME del caché + el spread",
   isTRUE(all.equal(pasivos_tasa_variable_vigente(viejo, HOY, client_id = "prueba")$nominal, 9.25)))

# 4. Ya pasaba sin este arreglo: una captura nueva de PRIME (otro pasivo del
# mismo cliente, guardado el 2026-01-15 a 6.75) es la fila más reciente para
# el pasivo viejo y le mueve las cifras desde ese día. Con el refresco, la
# siguiente fila automática vuelve a poner la tasa publicada.
EST <- bind_rows(captura, fila("2026-01-15", 6.75, "wizard_save")); otro <- calendario(viejo)
desde_otro <- antes$fecha >= as.Date("2026-01-15")
ok("4.1 capturar otro PRIME mueve el interés del viejo desde ese día (6.75 < 7.50)",
   sum(otro$interes[desde_otro]) < sum(antes$interes[desde_otro]) - 1 &&
     isTRUE(all.equal(otro$interes[!desde_otro], antes$interes[!desde_otro])))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
