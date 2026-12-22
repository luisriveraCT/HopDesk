# =============================================================================
# tests/test_t131b_hoy_visible.R
# T131 (frente b): what the app shows or counts as "today" came from
# Sys.Date(), the server's day. On a UTC server from 18:00 to 23:59 in Mexico
# that is tomorrow. Now the user's day (hoy_usuario(), CM27) in a session, and
# the client's (hoy_en()) as the default of the pure functions and where there
# is no session (the Agenda's page, shared supplier data, holidays' years).
#   B1 the Agenda's «Fecha:»                  B8 Bancos' periods and sparkline
#   B2/B3 the report's hasta and its weeks    B9 Requisiciones' first month
#   B4 vencidos                               B10 search's first month
#   B5 days overdue (IC, treasury map)        B11 abonos' window
#   B6 Pasivos' table (window, today, badges) B12 suppliers' active window
#   B7 the list's «Próxima provisión»         B13 policies' preview, holidays
# The server is simulated: Sys.time() reads 05:30 UTC on the 11th (23:30 on
# the 10th in Mexico City) and Sys.Date() the server's UTC day, the 11th.
# Pure functions run for real; the sites inside modules are found in their
# source (parsed) and their expression evaluated at that hour.
# Run from project root:  Rscript tests/test_t131b_hoy_visible.R
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
cat("=== test_t131b_hoy_visible ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/zona.R")
for (f in c("R/monedas.R", "R/pasivos_schemas.R", "R/policy_engine.R", "R/proveedores_match.R"))
  suppressMessages(source(f))

.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  r <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else           { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}

# ── Source helpers: a module's sites ─────────────────────────────────────────
arbol <- function(archivo) parse(archivo, keep.source = FALSE, encoding = "UTF-8")
llamadas <- function(archivo, fn) {
  out <- list()
  visitar <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name(fn))) out[[length(out) + 1L]] <<- e
      for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
    }
  }
  for (e in arbol(archivo)) visitar(e)
  out
}
# Right-hand sides of `nombre <- ...` in `archivo`.
lados <- function(archivo, nombre)
  lapply(Filter(function(e) identical(e[[2]], as.name(nombre)), llamadas(archivo, "<-")), function(e) e[[3]])
# One named function's definition, evaluated (only it, not its file).
funcion <- function(archivo, nombre) {
  rhs <- lados(archivo, nombre)
  stopifnot(length(rhs) == 1L)
  eval(rhs[[1]], globalenv())
}
evaluar <- function(expr, ...) eval(expr, list(...), globalenv())

# ── The simulated server ─────────────────────────────────────────────────────
NOCHE <- as.POSIXct("2026-11-11 05:30:00", tz = "UTC")   # 23:30 on the 10th in Mexico City
DIA   <- as.Date("2026-11-10")
reloj <- function(t) {
  assign("Sys.time", function() t, envir = globalenv())
  assign("Sys.Date", function() as.Date(format(t, "%Y-%m-%d", tz = "UTC")), envir = globalenv())
}
reloj(NOCHE)
ok(identical(Sys.Date(), as.Date("2026-11-11")) && identical(hoy_en(), DIA) && identical(hoy_usuario(), DIA),
   "0: the simulated server is on the 11th (UTC); the user and the client on the 10th")
el_dia <- function(x) identical(as.Date(x), DIA)

# B1: the Agenda's «Fecha:», in pagarHoyUI().
# MÓVIL F0: the date is spelled with the dictionary (comun.fecha_corta) from
# as.POSIXlt(hoy_en()); the day is that call's (was format(hoy_en(), "%d %b %Y")).
b1 <- Filter(function(e) length(e) == 2L && is.call(e[[2]]) && identical(e[[2]][[1]], as.name("hoy_en")),
             llamadas("R/pagar_hoy_module.R", "as.POSIXlt"))
ok(length(b1) >= 1L && el_dia(as.Date(evaluar(b1[[1]]))), "B1: the Agenda reads «Fecha: 10 nov»")

# B2 / B3: the report.
rv <- Filter(function(e) "hasta" %in% names(e), llamadas("R/reporte_module.R", "reactiveValues"))
ok(length(rv) == 1L && el_dia(evaluar(rv[[1]]$hasta)), "B2: the first report runs to the 10th, as its field")
t_rep <- Filter(function(x) !length(all.vars(x)), lados("R/reporte_module.R", "today"))   # not pulse$today
ok(length(t_rep) == 1L && el_dia(evaluar(t_rep[[1]])), "B3: the report's weeks count from the 10th")

# B4: vencidos -- its rows and its today.
libro_sap_crudos <- funcion("R/vencidos_module.R", "libro_sap_crudos")   # vencidos_crudos() calls it
crudos <- funcion("R/vencidos_module.R", "vencidos_crudos")
sh_v <- list(sap_data = function() list(
               AR = data.frame(`Fecha de vencimiento` = as.Date(c("2026-11-10", "2026-11-11")), Empresa = "NG",
                               check.names = FALSE),
               AP = NULL),
             empresa_sel = function() character(0))
ok(identical(nrow(crudos(sh_v)), 1L), "B4: at 23:30 MX on the 10th, what falls due on the 11th is not overdue")
t_ven <- lados("R/vencidos_module.R", "today")
ok(length(t_ven) == 1L && el_dia(evaluar(t_ven[[1]])), "B4: and the module's today is the 10th")

# B5: days overdue.
for (f in c("R/interco_module.R", "R/treasury_map_module.R")) {
  d <- lados(f, "dias")
  ok(length(d) == 1L && identical(evaluar(d[[1]], col = function(n) "2026-11-09", due_col = "x"), 1L),
     sprintf("B5 %s: an invoice due on the 9th is 1 day overdue on the 10th", basename(f)))
}

# B6: Pasivos' table.
ventana <- Filter(function(e) all(c("start", "end") %in% names(e)), llamadas("R/pasivos_table_module.R", "list"))
ok(length(ventana) == 1L && el_dia(evaluar(ventana[[1]]$start) + 7L) && el_dia(evaluar(ventana[[1]]$end) - 53L),
   "B6: the visible window starts a week before the 10th")
t_pt <- lados("R/pasivos_table_module.R", "today")
ok(length(t_pt) == 1L && el_dia(evaluar(t_pt[[1]])), "B6: the 7-day badges count from the 10th")
cols <- llamadas("R/pasivos_table_module.R", "pasivos_tabla_columnas")
ok(length(cols) == 1L && el_dia(evaluar(cols[[1]][[3]])), "B6: the shaded column is the 10th")
for (fn in c("pasivos_table_build_long", "pasivos_table_pivot_wide", "pasivos_tabla_lista_celda")) {
  cs <- Filter(function(e) !is.null(e$hoy), llamadas("R/pasivos_table_module.R", fn))
  ok(length(cs) >= 1L && all(vapply(cs, function(e) el_dia(evaluar(e$hoy)), logical(1))),
     sprintf("B6: the module passes the 10th to %s()", fn))
}
for (fn in c("pasivos_table_build_long", "pasivos_table_pivot_wide", "pasivos_tabla_lista_celda", "pasivos_tabla_columnas")) {
  f <- funcion("R/pasivos_table_pivot.R", fn)
  ok("hoy" %in% names(formals(f)) && identical(formals(f)$hoy, quote(hoy_en())),
     sprintf("B6: %s(hoy = hoy_en()): never the server's day by default", fn))
}

# B7: «Próxima provisión» of the list.
filas <- funcion("R/pasivos_list_module.R", "pasivos_lista_filas")
ok(identical(formals(filas)$hoy, quote(hoy_en())), "B7: pasivos_lista_filas(hoy = hoy_en())")
lf <- Filter(function(e) !is.null(e$hoy), llamadas("R/pasivos_list_module.R", "pasivos_lista_filas"))
ok(length(lf) == 1L && el_dia(evaluar(lf[[1]]$hoy)), "B7: the list passes the 10th")
fut <- lados("R/pasivos_list_module.R", "futura")
ok(length(fut) == 1L && identical(evaluar(fut[[1]], hoy = DIA,
     provs = data.frame(estado = "provisional", fecha_efectiva = DIA)), TRUE),
   "B7: the provision of the 10th is still «próxima» on the 10th")

# B8: Bancos.
fp <- funcion("R/bancos_module.R", ".filter_periodo")
movs <- data.frame(fecha = as.Date(c("2026-10-31", "2026-11-01", "2026-11-10", "2026-11-11")))
ok(identical(fp(movs, "mes_actual")$fecha, as.Date(c("2026-11-01", "2026-11-10"))),
   "B8: «mes actual» runs to the 10th (not the 11th)")
llam_fp <- Filter(function(e) !is.null(e$hoy), llamadas("R/bancos_module.R", ".filter_periodo"))
ok(length(llam_fp) == 1L && el_dia(evaluar(llam_fp[[1]]$hoy)), "B8: the module passes the 10th")
spark <- lados("R/bancos_module.R", "hoy")
ok(length(spark) == 1L && el_dia(evaluar(spark[[1]])), "B8: the 30-day sparkline ends on the 10th")

# B9: Requisiciones' first month (hd_table's own default stays, Tablas' piece).
per <- Filter(function(e) !is.null(e$inicial), llamadas("R/requisiciones_module.R", "list"))
ok(length(per) == 2L && all(vapply(per, function(e) el_dia(evaluar(e$inicial)), logical(1))),
   "B9: both tables open on the user's day")

# B10: search's first month; B11: abonos' window.
m <- Filter(function(x) any(grepl("%Y-%m", deparse(x), fixed = TRUE)), lados("R/search_module.R", "m"))
reloj(as.POSIXct("2026-12-01 05:30:00", tz = "UTC"))   # 23:30 on Nov 30th in Mexico
ok(length(m) == 2L &&
     all(vapply(m, function(x) identical(evaluar(x, mes = function() NULL, isolate = identity), "2026-11"), logical(1))),
   "B10: on Nov 30th at 23:30 MX search opens on November (the server's month is December)")
reloj(NOCHE)
ab <- Filter(function(e) all(c("desde", "hasta") %in% names(e)), llamadas("R/staging_browse_module.R", "abono_facturas"))
ok(length(ab) == 1L && el_dia(evaluar(ab[[1]]$desde, input = list()) + 15) && el_dia(evaluar(ab[[1]]$hasta, input = list()) - 15),
   "B11: abonos' window is the 10th ± 15")

# B12: suppliers' active window, from the client's day.
prov <- data.frame(id = c("a", "b"), nombre = c("Acme Uno", "Acme Dos"), activo = TRUE,
                   activo_hasta = c("2026-11-10", "2026-11-09"), stringsAsFactors = FALSE)
ok(!proveedor_expirado("2026-11-10") && proveedor_expirado("2026-11-09"),
   "B12: a supplier active until the 10th has not expired on the 10th")
ok(identical(formals(find_proveedor_matches)$hoy, quote(hoy_en())), "B12: find_proveedor_matches(hoy = hoy_en())")

# B13: the policies' preview and the holidays' default years.
prev <- funcion("R/settings/settings_policies.R", ".policy_cal_preview_render")
ok(identical(formals(prev)$hoy, quote(hoy_en())), "B13: the preview takes hoy, the client's day by default")
pc <- Filter(function(e) !is.null(e$hoy), llamadas("R/settings/settings_policies.R", ".policy_cal_preview_render"))
ok(length(pc) == 1L && el_dia(evaluar(pc[[1]]$hoy)), "B13: the settings pass the user's day")
reloj(as.POSIXct("2027-01-01 05:30:00", tz = "UTC"))   # 23:30 on Dec 31st in Mexico
h <- get_holidays("MX")
ok(min(as.integer(format(h, "%Y"))) == 2025L && max(as.integer(format(h, "%Y"))) == 2027L,
   "B13: on Dec 31st at 23:30 MX the default years are 2025-2027 (the server's would be 2026-2028)")

suppressWarnings(rm("Sys.time", "Sys.Date", envir = globalenv()))
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
