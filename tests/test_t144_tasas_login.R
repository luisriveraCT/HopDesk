# T144 (prod OOM, 2026-12-02): signing in never asks Banxico or FRED in the
# app's process. The sign-in's variable rates come from the market cache the
# background child fills (tasas_variables_desde_cache(), R/pasivos_rates.R);
# only the Refrescar button (a person who asked) goes to the sources.
#   1. the pure reader: the newest value per metric with its day (T192),
#      NA when missing
#   2. app.R: the sign-in (session$onFlushed) calls it with desde_cache = TRUE,
#      and that branch has no network call (.fetch_*) in it
# Counter-test: on 4d50322d the sign-in calls .refresh_variable_rates() with
# no argument and the function asks .fetch_sofr() / .fetch_tiie28().
# Run from the repo root: Rscript tests/test_t144_tasas_login.R
cat("=== test_t144_tasas_login ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
for (e in parse("R/pasivos_rates.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "tasas_variables_desde_cache"))
    eval(e, globalenv())

# ── 1. The pure reader ───────────────────────────────────────────────────────
t <- data.frame(fecha = as.Date(c("2026-11-28", "2026-12-01", "2026-11-30", "2026-12-01")),
                metric_id = c("sofr", "sofr", "tiie28", "cetes28"), valor = c(4.31, 4.29, 7.52, 7.10))
v <- tryCatch(tasas_variables_desde_cache(t), error = function(e) NULL)   # on 4d50322d: missing -> the checks fail, not crash
# T192: each metric answers what .fetch_*() answers, list(today, date_today).
hoy_de <- function(x) vapply(x, function(r) r$today, numeric(1))
ok("1.1 la más reciente de cada métrica, con su nombre y su día (T192)", identical(names(v), c("sofr", "tiie28", "prime")) && is.na(v$prime$today) &&
     isTRUE(all.equal(unname(hoy_de(v[c("sofr", "tiie28")])), c(4.29, 7.52))) &&
     identical(v$sofr$date_today, as.Date("2026-12-01")) && identical(v$tiie28$date_today, as.Date("2026-11-30")))
ok("1.2 sin la métrica en el caché: NA (no se escribe nada para ella)",
   is.na(tasas_variables_desde_cache(t[t$metric_id != "tiie28", ])[["tiie28"]]$today))
ok("1.3 caché vacío, NULL o sin columnas: todo NA, sin error",
   all(is.na(hoy_de(tasas_variables_desde_cache(NULL)))) && all(is.na(hoy_de(tasas_variables_desde_cache(t[0, ])))) &&
     all(is.na(hoy_de(tasas_variables_desde_cache(data.frame(x = 1))))))
ok("1.4 un valor que no es número no gana (ni su día)",
   identical(tasas_variables_desde_cache(data.frame(fecha = as.Date(c("2026-12-01", "2026-11-30")),
     metric_id = "sofr", valor = c("n/d", "4.3")))[["sofr"]], list(today = 4.3, date_today = as.Date("2026-11-30"))))

# ── 2. app.R ─────────────────────────────────────────────────────────────────
src <- paste(readLines("app.R", encoding = "UTF-8"), collapse = "\n")
ok("2.1 el login pide las tasas del caché (desde_cache = TRUE)",
   grepl("session$onFlushed(function() .refresh_variable_rates(desde_cache = TRUE), once = TRUE)", src, fixed = TRUE))
ok("2.2 ninguna llamada a .refresh_variable_rates() sin argumento en un onFlushed",
   !grepl("onFlushed\\(function\\(\\) \\.refresh_variable_rates\\(\\)", src))
# The desde_cache branch, from its `if` to the shared loop: no .fetch_*.
ini <- regexpr("if (isTRUE(desde_cache)) {", src, fixed = TRUE)
fin <- regexpr("for (job in jobs) {", substring(src, ini), fixed = TRUE)
rama <- substring(src, ini, ini + fin)
ok("2.3 la rama del caché no va a la red (.fetch_*) y usa tasas_variables_desde_cache()",
   ini > 0 && fin > 0 && !grepl(".fetch_", rama, fixed = TRUE) && grepl("tasas_variables_desde_cache(mercado_cache()$tasas)", rama, fixed = TRUE))
ok("2.5 el caché y la red llegan al MISMO guardado (forecasting_set_estimate(job$metric, ...), uno solo: T131 A8, T192)",
   grepl("forecasting_set_estimate(job$metric, tasa_fecha_estimacion(res$date_today, hoy_cliente(shared)), rate", src, fixed = TRUE) &&
     !grepl("forecasting_set_estimate(m,", src, fixed = TRUE))
ok("2.4 el botón Refrescar sigue preguntando a las fuentes",
   grepl("observeEvent(input$btn_refresh, {\n    removeModal()\n    .refresh_variable_rates()", gsub("\r", "", src), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
