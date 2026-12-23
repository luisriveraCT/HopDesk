# moneda_de_texto() (R/monedas.R): the one reading of a currency written as
# text. The four readers that each had their own (prov_moneda,
# .prov_moneda_mostrar, ppl_moneda_cuenta, btr_moneda) only choose what
# happens to what it does not read.
# Run from the repo root:  Rscript tests/test_moneda_de_texto.R
suppressPackageStartupMessages(library(testthat))
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/monedas.R")

test_that("bank words, catalog codes in any case, legacy codes", {
  expect_identical(moneda_de_texto(c("Pesos", "M.N.", "Dólares", "DLLS", "usd", " EUR ", "MXP", "MXV", "cop")),
                   c("MXN", "MXN", "USD", "USD", "USD", "EUR", "MXN", "MXN", "COP"))
})

test_that("what it does not read is `otra` (NA by default), recycled", {
  expect_identical(moneda_de_texto(c("xyz", "", NA, "Euros")), rep(NA_character_, 4))
  expect_identical(moneda_de_texto(c("xyz", NA, "USD"), "MXN"), c("MXN", "MXN", "USD"))
  expect_identical(moneda_de_texto(c("xyz", "abc", "Pesos"), c("a", "b", "c")), c("a", "b", "MXN"))
  expect_identical(moneda_de_texto(character()), character())
})

test_that("only R/monedas.R reads the bank words", {
  usos <- system2("git", c("grep", "-l", "moneda_palabra_banco(", "--", "R/", "app.R"), stdout = TRUE)
  expect_identical(usos, "R/monedas.R")
})
