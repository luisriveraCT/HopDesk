# =============================================================================
# tests/test_t142_estado_pago.R
# T142 F1: the vendors' catalog and Inactivos say whether a vendor can be paid
# by the BanBajío file, with the Agenda's own rules (ppl_cuenta_pagable(),
# ppl_banco_en_catalogo()) -- before, "Completo" only meant four fields were
# filled, and a 16-digit card was "Completo" in green while the Agenda kept it
# out of every file (EJD3). Also: Inactivos shows the currency as its ISO code
# (CM49 had missed it) and the bank as "012 · BBVA".
#
# Run from project root:  Rscript tests/test_t142_estado_pago.R
# =============================================================================
suppressPackageStartupMessages(library(testthat))
source("tests/helpers/proveedores_testserver.R")

# A CLABE whose check digit holds: 17 digits + the digit (weights 3, 7, 1).
clabe <- function(d17) {
  d <- as.integer(strsplit(d17, "")[[1]])
  paste0(d17, (10L - sum((d * rep(c(3L, 7L, 1L), 6L)[1:17]) %% 10L) %% 10L) %% 10L)
}
buena_bbva  <- clabe("01218000111111111")
mala_bbva   <- paste0(substr(buena_bbva, 1, 17), (as.integer(substr(buena_bbva, 18, 18)) + 1L) %% 10L)
buena_603   <- clabe("60318000111111111")        # 603: a 6xx not in BanBajío's catalog (T94)
stopifnot(prov_clabe_valida(buena_bbva), !prov_clabe_valida(mala_bbva), prov_clabe_valida(buena_603))

estado <- function(cuenta, banco = "012", moneda = "MXN", nombre = "ACEROS SA")
  .prov_estado_pago(nombre, cuenta, banco, moneda)

test_that("each case says what the Agenda will do with it", {
  expect_identical(estado(buena_bbva), "listo")
  expect_identical(estado(buena_bbva, moneda = "USD"), "listo")
  expect_identical(estado(mala_bbva), "revisar_clabe")                 # SPEI refuses it: a warning
  expect_identical(estado("4152313412341234"), "falta_clabe")         # a debit card
  expect_identical(estado("01218000111111111"), "falta_clabe")        # 17 digits
  expect_identical(estado("1234567890", banco = ""), "falta_clabe")   # another bank's account
  expect_identical(estado("ABC123"), "falta_clabe")
  expect_identical(estado(buena_603, banco = "603"), "banco_fuera")
  expect_identical(estado("012345678901", banco = "030"), "listo")    # BanBajío, 12
  expect_identical(estado("12345678901", banco = "030"), "listo")     # BanBajío, lost its 0: the file pads it
  expect_identical(estado("012345678901", banco = "030", moneda = "Pesos"), "listo")
})

test_that("no name or no account is incompleto; an all-zeros account is never listo", {
  expect_identical(estado(""), "incompleto")
  expect_identical(estado(NA), "incompleto")
  expect_identical(estado("   "), "incompleto")
  expect_identical(estado("000000000000000000"), "incompleto")       # the file's "sin cuenta" line
  expect_identical(estado("000000000000000000", banco = "030"), "incompleto")
  expect_identical(estado(buena_bbva, nombre = ""), "incompleto")
  expect_identical(estado(buena_bbva, nombre = NA), "incompleto")
})

test_that("BanBajío goes by the bank, never by tipo_cuenta (as the Agenda)", {
  # A 12-digit BanBajío account whose bank was never written: the Agenda
  # blocks it, so the catalog can't say listo.
  expect_identical(estado("012345678901", banco = ""), "falta_clabe")
  expect_identical(estado("012345678901", banco = NA), "falta_clabe")
  expect_identical(estado("012345678901", banco = "BAJIO"), "listo")
})

test_that("it is the Agenda's rule: never listo where ppl_cuenta_pagable() says no", {
  cuentas <- c(buena_bbva, mala_bbva, "4152313412341234", "012345678901", "1234567890", buena_603, "ABC")
  bancos  <- c("012", "012", "002", "030", "", "603", "014")
  e <- .prov_estado_pago(rep("X", length(cuentas)), cuentas, bancos, rep("MXN", length(cuentas)))
  pagable <- ppl_cuenta_pagable(cuentas, bancos, ppl_medio_pago("MXN", bancos))
  expect_true(all(e[!pagable] == "falta_clabe"))
  expect_true(all(e[pagable] != "falta_clabe"))
})

# ── The tables, through the real proveedoresServer ──
a1 <- prov_fila("p-1", "ACEROS SA",  buena_bbva)
a2 <- prov_fila("p-2", "TARJETA SA", "4152313412341234", banco = "002")
a3 <- prov_fila("p-3", "BAJIO SA",   "012345678901", banco = "030", moneda = "Pesos")
a4 <- prov_fila("p-4", "MALA SA",    mala_bbva)
i1 <- prov_fila("p-9", "VIEJO SA",   "1234567890", banco = "", moneda = "Dólares", activo = FALSE)
i2 <- prov_fila("p-8", "OTRO SA",    buena_bbva, moneda = "Pesos", activo = FALSE)

tablas <- NULL
suppressMessages(shiny::testServer(proveedoresServer, args = list(shared = list(
  proveedores_db = reactiveVal(rbind(a1, a2, a3, a4)), proveedores_inactivos_db = reactiveVal(rbind(i1, i2)),
  company_map = reactive(c(NTS = "Networks Trucking")), effective_client_id = function() "prueba",
  home_client_id = function() "prueba", current_user = function() "prueba", usuario = function() "prueba")), {
  session$flushReact()
  tablas <<- list(cat = catalogo_datos(), ina = inactivos_datos())
}))

test_that("the catalog's Estado is the payment state, not the stored 'completo'", {
  cat <- tablas$cat
  expect_identical(cat$status[match(c("p-1", "p-2", "p-3", "p-4"), cat$id)],
                   c("listo", "falta_clabe", "listo", "revisar_clabe"))
  expect_identical(cat$banco[match(c("p-1", "p-3"), cat$id)], c("012 · BBVA", "030 · BAJIO"))
})

test_that("Inactivos: the payment state, the ISO currency (CM49) and the bank's name", {
  ina <- tablas$ina
  expect_identical(ina$status[match(c("p-9", "p-8"), ina$id)], c("falta_clabe", "listo"))
  expect_identical(ina$moneda[match(c("p-9", "p-8"), ina$id)], c("USD", "MXN"))
  expect_identical(ina$banco[match("p-8", ina$id)], "012 · BBVA")
})

test_that("every state has its badge text in both languages", {
  claves <- vapply(PROV_ESTADO_PAGO, `[[`, "", "texto")
  for (idioma in c("es", "en")) {
    dic <- jsonlite::fromJSON(file.path("www/i18n", paste0(idioma, ".json")))
    expect_true(all(claves %in% names(dic)), info = idioma)
  }
})
