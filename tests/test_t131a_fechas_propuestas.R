# =============================================================================
# tests/test_t131a_fechas_propuestas.R
# T131 (frente a): dates the app proposes in a field, or saves, came from
# Sys.Date(), the server's day. On a UTC server from 18:00 to 23:59 in Mexico
# that is tomorrow. Now:
#   - proposed to the user (a field, a label): hoy_usuario() (CM27)
#       A1 the wizard's new cargo (pasivos_wizard_module.R)
#       A2/A3 the Flujo's FX date and its button (cashflow_preview_module.R)
#       A4 an unreadable date sent to the Agenda (search_module.R)
#       A5 an IC invoice without due date sent to the plan (treasury_map_module.R)
#   - saved and shared: the client's day, hoy_cliente(shared) / hoy_en() (CM27)
#       A6 a supplier's activo_hasta (proveedores_match.R, proveedores_module.R)
#       A8 rates dated in the wizard, the rates job (app.R) and freeze
#          (forecasting_resolve.R)
#       A9 the FX of the cotizado (pasivos_wizard_module.R)
# The server is simulated: Sys.time() reads 05:30 UTC on the 11th (23:30 on
# the 10th in Mexico City) and Sys.Date() the server's UTC day, the 11th.
# Each site is found in its module's source (parsed) and its date expression
# evaluated at that hour; parse_activo_hasta() and freeze run for real (freeze
# on the in-memory S3 of tests/helpers/s3_memoria.R, never a real bucket).
# Run from project root:  Rscript tests/test_t131a_fechas_propuestas.R
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
cat("=== test_t131a_fechas_propuestas ===\n\n")
source("tests/helpers/s3_memoria.R")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/zona.R")
for (f in c("R/pasivos_schemas.R", "R/bancos_persistence.R", "R/pasivos_persistence.R",
            "R/forecasting_resolve.R", "R/proveedores_match.R"))
  suppressMessages(source(f))
pasivos_log_audit <- function(...) invisible(NULL)
log_action <- function(...) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  r <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else           { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
callado <- function(expr) invisible(utils::capture.output(suppressMessages(expr)))

# ── The simulated server ─────────────────────────────────────────────────────
NOCHE <- as.POSIXct("2026-11-11 05:30:00", tz = "UTC")   # 23:30 on the 10th in Mexico City
DIA   <- as.Date("2026-11-10")
servidor_utc <- function() {
  assign("Sys.time", function() NOCHE, envir = globalenv())
  assign("Sys.Date", function() as.Date(format(NOCHE, "%Y-%m-%d", tz = "UTC")), envir = globalenv())
}
reloj_real <- function() suppressWarnings(rm("Sys.time", "Sys.Date", envir = globalenv()))
servidor_utc()
ok(identical(Sys.Date(), as.Date("2026-11-11")) && identical(hoy_en(), DIA),
   "0: the simulated server is on the 11th (UTC), Mexico on the 10th")

# A session with no browser zone and a client with none configured: both the
# user's and the client's day fall back to ZONA_OMISION (Mexico City).
shared <- list(zona_cliente = function() NULL)

# ── Sites in the modules' source ─────────────────────────────────────────────
# Every call to `fn` in `archivo`; `arg` picks the argument holding the date.
llamadas <- function(archivo, fn) {
  out <- list()
  visitar <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name(fn))) out[[length(out) + 1L]] <<- e
      for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
    }
  }
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  out
}
evaluar <- function(expr) eval(expr, list(shared = shared, rv = list(fx_dates = list()), cur = "USD"), globalenv())
el_dia <- function(x) identical(as.Date(x), DIA)

# A1: the new cargo's fecha, in the list wiz$cargos_list gets.
a1 <- Filter(function(e) "fecha" %in% names(e) && "moneda" %in% names(e) && identical(e$desc, ""),   # the new one, desc = ""
             llamadas("R/pasivos_wizard_module.R", "list"))
ok(length(a1) == 1L && el_dia(evaluar(a1[[1]]$fecha)),
   "A1: «Agregar cargo» proposes the 10th at 23:30 MX (the server's day would be the 11th)")

# A8 / A9 in the wizard.
a8w <- llamadas("R/pasivos_wizard_module.R", "forecasting_set_estimate")
ok(length(a8w) == 1L && el_dia(evaluar(a8w[[1]][[3]])),
   "A8: the rate captured in the wizard is dated the 10th")
a9 <- llamadas("R/pasivos_wizard_module.R", "pasivos_recompute_pago_from_cotizado")
ok(length(a9) == 1L && el_dia(evaluar(a9[[1]][[5]])),
   "A9: the cotizado's FX is asked for the 10th")

# A8 in app.R: the rates job. T192: under the observation's day, never after
# the client's -- an answer with no day of its own, or one after the 10th
# (the server's 11th), is dated the 10th.
source("R/pasivos_rates.R")
a8a <- llamadas("app.R", "forecasting_set_estimate")
fecha_a8 <- function(dato) eval(a8a[[1]][[3]], list(shared = shared, res = list(date_today = dato)), globalenv())
ok(length(a8a) == 1L && el_dia(fecha_a8(NULL)) && el_dia(fecha_a8(DIA + 1L)),
   "A8: the rates job (app.R) dates a rate with no day, or the server's 11th, the 10th")

# A2 / A3: the Flujo's FX date (the assignment and the button's label).
asignaciones <- Filter(function(e) identical(e[[2]], quote(rv$fx_dates[[cur_]])) && !length(all.vars(e[[3]])),   # the default, not the date picked
                       llamadas("R/cashflow_preview_module.R", "<-"))
ok(length(asignaciones) == 1L && el_dia(evaluar(asignaciones[[1]][[3]])),
   "A2: switching FX to «fecha» stores the 10th")
etiqueta <- Filter(function(e) identical(e[[3]], "%d %b"), llamadas("R/cashflow_preview_module.R", "format"))
ok(length(etiqueta) == 1L && identical(evaluar(etiqueta[[1]]), format(DIA, "%d %b")),
   "A3: the FX button reads the 10th")

# A4: search's parse_fecha() fallback.
pf <- Filter(function(e) identical(e[[2]], as.name("parse_fecha")), llamadas("R/search_module.R", "<-"))
ok(length(pf) == 1L && {
     parse_fecha <- eval(pf[[1]][[3]], globalenv())
     el_dia(parse_fecha("no es fecha"))
   }, "A4: an unreadable date sent to the Agenda is the 10th")

# A5: treasury's FechaVenc fallback.
a5 <- Filter(function(e) "FechaVenc" %in% names(e), llamadas("R/treasury_map_module.R", "list"))
ok(length(a5) == 1L && {
     fv <- a5[[1]]$FechaVenc
     el_dia(eval(fv, list(row = list(v = "sin-fecha"), due_col = "v"), globalenv()))
   }, "A5: an IC invoice without due date goes to the plan on the 10th")

# A6: activo_hasta, from the client's day.
ok(identical(parse_activo_hasta("48h"), "2026-11-12") && identical(parse_activo_hasta("1s"), "2026-11-17") &&
     identical(parse_activo_hasta("1m"), "2026-12-10") && identical(parse_activo_hasta("indefinido"), "indefinido"),
   "A6: «48h / 1s / 1m» count from the 10th")
ok(identical(parse_activo_hasta("48h", as.Date("2026-01-01")), "2026-01-03"),
   "A6: and from the day the caller passes")
a6 <- llamadas("R/proveedores_module.R", "parse_activo_hasta")
ok(length(a6) == 2L && all(vapply(a6, function(e) length(e) == 3L && identical(e[[3]], quote(hoy_cliente(shared))), logical(1))),
   "A6: both callers in the module pass hoy_cliente(shared)")

# A8: freeze, for real on the in-memory S3.
CID <- "acme"
s3_memoria_reset()
callado(forecasting_freeze_metric("sofr", 5, client_id = CID))
s <- get(paste0(CID, "/", S3_KEYS$pasivos_estimates), envir = .mem)
ok(identical(s$fecha[s$metric == "sofr" & s$is_frozen], DIA), "A8: a frozen metric is dated the 10th")

reloj_real()
ok(identical(parse_activo_hasta("48h"), as.character(hoy_en() + 2L)),
   "with the real clock: activo_hasta counts from today in Mexico")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
