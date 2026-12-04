# =============================================================================
# tests/test_t136_moneda_pantallas.R
# T136 (TEMA 4b, point 4): Bancos and the Calendario paint a currency by its
# PLACE in the client's one order (moneda_color(), R/monedas.R), never by
# its code: the palette by code (.CURRENCY_COLORS / .currency_color) is gone.
#   S  monedas_orden_sesion(): SAP's currencies after the client's base, then
#      the screen's own; an unreadable part is left out alone, never NULL
#   K  calendar_html(): the pill's colour and tint from the order it is
#      given (USD second = moneda-2); with no order, moneda-otra
#   B  Bancos: the card's border and text by var(), the sparkline (SVG, no
#      var()) by the session theme's hex; one order for every card
#   M  the Calendario's caller passes the session's order
# Run from project root:  Rscript tests/test_t136_moneda_pantallas.R
# =============================================================================
cat("=== test_t136_moneda_pantallas ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(lubridate); library(stringr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
for (f in c("R/i18n.R", "R/monedas.R", "R/zona.R", "R/tema_registro.R")) suppressMessages(source(f))
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# ── S. The session's order ───────────────────────────────────────────────────
sap <- list(AR = data.frame(Moneda = c("USD", "USD", "MXN", "EUR")), AP = data.frame(Moneda = c("USD", "eur")))
sh  <- list(sap_data = function() sap, moneda_base_cliente = function() list(moneda = "MXN"))
ok("S: the base first, then SAP by documents, then the screen's own alphabetical",
   identical(monedas_orden_sesion(sh, c("JPY", "CAD", "MXN")), c("MXN", "USD", "EUR", "CAD", "JPY")))
ok("S: a client in USD: USD is moneda-1",
   identical(moneda_rol("USD", monedas_orden_sesion(list(sap_data = function() sap,
                                                          moneda_base_cliente = function() list(moneda = "USD")))), "moneda-1"))
ok("S: SAP unreadable: the base and the extra ones",
   identical(monedas_orden_sesion(list(sap_data = function() stop("x"), moneda_base_cliente = function() list(moneda = "MXN")), "USD"),
             c("MXN", "USD")))
ok("S: no base: SAP's order is kept",
   identical(monedas_orden_sesion(list(sap_data = function() sap), character()), c("USD", "EUR", "MXN")))
ok("S: an empty shared: the extra ones alone, never NULL",
   identical(monedas_orden_sesion(list(), c("MXN", "USD")), c("MXN", "USD")) &&
     identical(monedas_orden_sesion(NULL), character()))
ok("S: a malformed base (two codes) makes the order fail: the extra ones alone, never NULL",
   identical(monedas_orden_sesion(list(sap_data = function() sap, moneda_base_cliente = function() list(moneda = c("MXN", "USD"))),
                                  c("CAD", "MXN")), c("CAD", "MXN")))

# ── K. The Calendario's pill ─────────────────────────────────────────────────
es_funcion <- function(e) is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
for (e in parse("R/global.R", keep.source = FALSE, encoding = "UTF-8")) if (es_funcion(e)) eval(e, globalenv())
dd <- data.frame(Fecha = as.Date("2026-11-20"), Moneda = "USD", Parte = "ACEROS", Importe = 22000, stringsAsFactors = FALSE)
pastilla <- function(...) {
  h <- suppressMessages(as.character(calendar_html(dd, as.Date("2026-11-01"), "USD", title_prefix = "Pagos", ledger = "AP", ...)))
  regmatches(h, regexpr('<span class="cal-currency-badge[^>]*>', h))
}
p2 <- pastilla(monedas_orden = c("MXN", "USD"))
ok("K: USD second in the client's order: moneda-2 and its 13 % tint",
   length(p2) == 1L && grepl("color:var(--hd-moneda-2);", p2, fixed = TRUE) &&
     grepl("background:color-mix(in srgb, var(--hd-moneda-2) 13%, transparent);", p2, fixed = TRUE))
p1 <- pastilla(monedas_orden = c("USD", "MXN"))
ok("K: a client in USD: the same pill is moneda-1", length(p1) == 1L && grepl("color:var(--hd-moneda-1);", p1, fixed = TRUE))
p0 <- pastilla()
ok("K: with no order, moneda-otra (grey)", length(p0) == 1L && grepl("color:var(--hd-moneda-otra);", p0, fixed = TRUE))
pint <- pastilla(monedas_orden = c("MXN", "USD"), available_currencies = c("MXN", "USD"))
ok("K: the interactive pill (with the currency picker) too",
   length(pint) == 1L && grepl("cal-currency-interactive", pint, fixed = TRUE) && grepl("color:var(--hd-moneda-2);", pint, fixed = TRUE))

# ── B. Bancos ────────────────────────────────────────────────────────────────
b <- leer("R/bancos_module.R")
ok("B: the palette by code is gone", !grepl("CURRENCY_COLORS", b, fixed = TRUE) && !grepl(".currency_color", b, fixed = TRUE))
ok("B: one order for every card, from the session",
   grepl("orden_col <- monedas_orden_sesion(shared, cts$moneda)", b, fixed = TRUE))
ok("B: the card's border and text by moneda_color() (var())",
   grepl("color   <- moneda_color(ct$moneda, orden_col)", b, fixed = TRUE) &&
     grepl('style = paste0("border-left-color:", color, ";")', b, fixed = TRUE))
ok("B: the sparkline by the session theme's hex (SVG: no var())",
   grepl("make_spark_svg(spark_vals, tema_pintar(moneda_color(ct$moneda, orden_col, doc = TRUE), tema_svg))", b, fixed = TRUE))
ok("B: that hex is the theme's: USD second is Clásico's blue and Marca's cobro",
   identical(toupper(tema_pintar(moneda_color("USD", c("MXN", "USD"), doc = TRUE), "clasico")), "#185FA5") &&
     identical(toupper(tema_pintar(moneda_color("USD", c("MXN", "USD"), doc = TRUE), "marca")), "#24508F"))

# ── M. The Calendario's caller ───────────────────────────────────────────────
ok("M: R/ledger_module.R passes the session's order to calendar_html()",
   grepl("monedas_orden        = monedas_orden_sesion(shared, available)", leer("R/ledger_module.R"), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
