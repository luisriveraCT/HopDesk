# =============================================================================
# tests/test_t136_moneda_color.R
# T136 (TEMA 4b, point 3): one rule for a currency's colour -- its PLACE in
# the client's order, through the theme roles moneda-1/2/3/otra.
#   O  monedas_orden_colores(): the base, then SAP's currencies by documents,
#      then the extra ones alphabetical; NA/empty dropped
#   R  moneda_rol(): 1..3 by place, any other (or unknown) moneda-otra; a
#      client whose base is USD paints USD as moneda-1 (never by code)
#   C  moneda_color(): var(--hd-moneda-k), its tint by color-mix, and the
#      {{moneda-k}} mark a document paints with the theme (Clásico keeps
#      Bancos' colours: MXN terracota, USD blue, EUR indigo, grey)
#   T  both themes define the four roles; the generated CSS carries them
# Run from the repo root: Rscript tests/test_t136_moneda_color.R
# =============================================================================
suppressPackageStartupMessages(library(testthat))
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/monedas.R")
source("R/tema_registro.R")

sap <- c(rep("MXN", 5), rep("USD", 3), "EUR", "EUR", NA, "")

test_that("O: base first, then by documents, then the extra ones alphabetical", {
  expect_identical(monedas_orden_colores(sap, "MXN"), c("MXN", "USD", "EUR"))
  expect_identical(monedas_orden_colores(sap, "MXN", extra = c("jpy", "CAD", "USD", NA, "")), c("MXN", "USD", "EUR", "CAD", "JPY"))
  expect_identical(monedas_orden_colores(sap, "USD"), c("USD", "MXN", "EUR"))
  expect_identical(monedas_orden_colores(character(), "MXN", extra = "USD"), c("MXN", "USD"))
})

test_that("R: the role by place, never by code", {
  o <- monedas_orden_colores(c(sap, "GBP"), "MXN")
  expect_identical(vapply(c("MXN", "USD", "EUR", "GBP", "XYZ"), moneda_rol, character(1), orden = o, USE.NAMES = FALSE),
                   c("moneda-1", "moneda-2", "moneda-3", "moneda-otra", "moneda-otra"))
  expect_identical(moneda_rol(" usd ", o), "moneda-2")
  expect_identical(moneda_rol(NA, o), "moneda-otra")
  expect_identical(moneda_rol(NULL, o), "moneda-otra")
  # A client whose base is USD: USD is the base colour.
  expect_identical(moneda_rol("USD", monedas_orden_colores(sap, "USD")), "moneda-1")
})

test_that("C: screen, tint and document forms; the document paints with the theme", {
  o <- c("MXN", "USD", "EUR")
  expect_identical(moneda_color("USD", o), "var(--hd-moneda-2)")
  expect_identical(moneda_color("CHF", o), "var(--hd-moneda-otra)")
  expect_identical(moneda_color("MXN", o, pct = 13), "color-mix(in srgb, var(--hd-moneda-1) 13%, transparent)")
  expect_identical(moneda_color("EUR", o, doc = TRUE), "{{moneda-3}}")
  expect_identical(moneda_color("EUR", o, pct = 20, doc = TRUE), "{{moneda-3@20}}")
  pinta <- function(m, t) tema_pintar(moneda_color(m, o, doc = TRUE), t)
  expect_identical(toupper(vapply(c("MXN", "USD", "EUR", "CHF"), pinta, character(1), t = "clasico", USE.NAMES = FALSE)),
                   c("#C0674A", "#185FA5", "#3C3489", "#5F5E5A"))
  expect_identical(toupper(vapply(c("MXN", "USD", "EUR", "CHF"), pinta, character(1), t = "marca", USE.NAMES = FALSE)),
                   c("#9A4524", "#24508F", "#6B3358", "#5A6474"))
})

test_that("T: every theme defines the four roles, and the generated CSS carries them", {
  for (t in names(HD_TEMAS)) for (r in c("moneda-1", "moneda-2", "moneda-3", "moneda-otra"))
    expect_true(grepl("^#[0-9A-Fa-f]{6}$", tema_color(r, t)), info = paste(t, r))
  css <- paste(readLines("www/hd_temas.css", warn = FALSE), collapse = "\n")
  for (r in c("moneda-1", "moneda-2", "moneda-3", "moneda-otra"))
    expect_true(grepl(paste0("--hd-", r, ":"), css, fixed = TRUE), info = r)
})
